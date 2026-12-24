#' Gradient Ascent Solver
#'
#' Creates a solver that uses gradient ascent (steepest ascent) to find the MLE.
#' Optionally uses backtracking line search for adaptive step sizes.
#'
#' @param learning_rate Base learning rate / maximum step size
#' @param line_search Use backtracking line search for adaptive step sizes
#' @param max_iter Maximum number of iterations
#' @param tol Tolerance. Iteration stops when the parameters change by less than
#'   this. For the result to count as converged, a Newton step must be predicted to
#'   raise the log-likelihood by no more than this. See \code{\link{is_converged}}.
#' @param backtrack_ratio Step size reduction factor for line search (0 < r < 1)
#' @param min_step Minimum step size before giving up
#' @param verbose Logical; if TRUE and the \pkg{cli} package is installed,
#'   display progress during optimization. Default is FALSE.
#' @return A solver function with signature (problem, theta0, trace) -> mle_result
#'
#' @details
#' Gradient ascent iteratively moves in the direction of the score (gradient
#' of log-likelihood). With line search enabled, the step size is adaptively
#' chosen to ensure the log-likelihood increases.
#'
#' The solver respects constraints defined in the problem via projection.
#'
#' With line search, no step is longer than \code{learning_rate}. An estimate that is
#' far from the start in the units of the parameters, such as a scale of 1e5, may
#' not be reached in \code{max_iter} steps. The result is then not converged.
#'
#' @examples
#' # Create a solver with default parameters
#' solver <- gradient_ascent()
#'
#' # Create a solver with custom parameters
#' solver <- gradient_ascent(
#'   learning_rate = 0.5,
#'   max_iter = 500,
#'   tol = 1e-10
#' )
#'
#' # Without line search (fixed step size)
#' solver <- gradient_ascent(learning_rate = 0.01, line_search = FALSE)
#'
#' @seealso \code{\link{newton_raphson}} for second-order optimization,
#'   \code{\link{bfgs}} for quasi-Newton, \code{\link{\%>>\%}} and
#'   \code{\link{\%|\%}} for solver composition
#' @export
gradient_ascent <- function(
  learning_rate = 1.0,
  line_search = TRUE,
  max_iter = 100L,
  tol = 1e-8,
  backtrack_ratio = 0.5,
  min_step = 1e-12,
  verbose = FALSE
) {
  # Validate parameters
  stopifnot(learning_rate > 0)
  stopifnot(is.logical(line_search))
  stopifnot(max_iter > 0)
  stopifnot(tol > 0)
  stopifnot(backtrack_ratio > 0, backtrack_ratio < 1)
  stopifnot(min_step > 0)
  stopifnot(is.logical(verbose), length(verbose) == 1)

  max_iter <- as.integer(max_iter)

  function(problem, theta0, trace = mle_trace()) {
    stopifnot(is_mle_problem(problem))
    stopifnot(is.numeric(theta0))

    loglike <- problem$loglike
    score <- get_score(problem)
    constraint <- problem$constraint

    theta0 <- .ensure_support(theta0, constraint)
    recorder <- new_trace_recorder(trace, length(theta0))

    progress <- .progress_handler(
      verbose = verbose,
      solver_name = "Gradient Ascent",
      max_iter = max_iter
    )
    progress$start()

    theta <- theta0

    for (iter in seq_len(max_iter)) {
      grad <- score(theta)
      grad_norm <- sqrt(sum(grad^2))
      ll_current <- loglike(theta)

      if (!is.null(recorder)) {
        record_iteration(recorder, theta,
                        value = ll_current,
                        gradient = grad)
      }

      progress$update(iter, ll_current, grad_norm)

      if (line_search) {
        step_result <- .backtracking_line_search(
          loglike = loglike,
          theta = theta,
          direction = grad,
          step_size = learning_rate / grad_norm,
          backtrack_ratio = backtrack_ratio,
          min_step = min_step,
          constraint = constraint
        )

        if (!step_result$success) break

        theta_new <- step_result$theta
      } else {
        theta_new <- theta + learning_rate * grad
        if (!constraint$support(theta_new)) {
          theta_new <- constraint$project(theta_new)
        }
      }

      step_length <- sqrt(sum((theta_new - theta)^2))
      theta <- theta_new
      if (step_length < tol) break
    }

    ll_final <- loglike(theta)
    fisher <- .observed_information(problem, theta)
    converged <- .at_maximum(problem, theta, tol, info = fisher)
    progress$finish(converged, iter, ll_final)

    hessian <- if (!is.null(fisher)) -fisher else NULL

    .build_result(problem, theta, ll_final, converged, hessian,
                  "gradient_ascent", iter, recorder)
  }
}

#' Backtracking line search
#'
#' Tries \code{theta + step_size * direction}, then ever shorter steps, until
#' the log-likelihood rises.
#'
#' @param step_size First multiple of \code{direction} to try
#' @keywords internal
.backtracking_line_search <- function(
  loglike,
  theta,
  direction,
  step_size,
  backtrack_ratio,
  min_step,
  constraint
) {
  if (!all(is.finite(direction)) || all(direction == 0)) {
    return(list(success = FALSE, theta = theta))
  }

  ll_current <- loglike(theta)

  while (step_size >= min_step) {
    theta_new <- theta + step_size * direction

    # Project if needed
    if (!constraint$support(theta_new)) {
      theta_new <- constraint$project(theta_new)
    }

    if (constraint$support(theta_new)) {
      ll_new <- loglike(theta_new)

      if (!is.na(ll_new) && !is.nan(ll_new) && ll_new > ll_current) {
        return(list(success = TRUE, theta = theta_new, step_size = step_size))
      }
    }

    step_size <- step_size * backtrack_ratio
  }

  list(success = FALSE, theta = theta)
}

# The Newton step: information^-1 * score. It is worked out in units of each
# parameter's own curvature, so badly scaled parameters lose no accuracy. Where
# the log-likelihood is not concave, the information has negative eigenvalues and
# the plain step can lead downhill. Their signs are flipped, which gives an uphill
# step of sensible length. Without a usable information matrix the result is the
# score, cut to length 1 at most.
.newton_direction <- function(fim, grad) {
  if (is.null(fim) || !all(is.finite(fim)) || all(fim == 0)) {
    return(grad / max(1, sqrt(sum(grad^2))))
  }
  fim <- as.matrix(fim)
  s <- sqrt(abs(diag(fim)))
  s[s == 0] <- 1
  e <- eigen(fim / outer(s, s), symmetric = TRUE)
  size <- abs(e$values)
  size <- pmax(size, 1e-12 * max(size))
  as.vector(e$vectors %*% (crossprod(e$vectors, grad / s) / size)) / s
}

# FALSE for the parameters that are on the edge of the support with the score
# pointing out of it. They stay there while the others move.
.free_to_move <- function(theta, grad, constraint) {
  size <- ifelse(theta == 0, 1, abs(theta))
  vapply(seq_along(theta), function(i) {
    if (!is.finite(grad[i]) || grad[i] == 0) return(TRUE)
    outward <- function(step) replace(theta, i, theta[i] + sign(grad[i]) * step)
    far <- outward(size[i])
    if (isTRUE(constraint$support(far))) return(TRUE)
    back <- constraint$project(far)
    if (isTRUE(constraint$support(back))) return(back[i] != theta[i])
    isTRUE(constraint$support(outward(1e-8 * size[i])))
  }, logical(1))
}

# TRUE if a full Newton step, projected into the support, is predicted to raise the
# log-likelihood by less than `tol` or by less than rounding error can show. This
# only ends the iteration. .at_maximum() decides whether the solver converged.
.is_stationary <- function(theta, grad, direction, ll, constraint, tol) {
  target <- theta + direction
  if (!isTRUE(constraint$support(target))) target <- constraint$project(target)
  gain <- abs(sum(grad * (target - theta))) / 2
  is.finite(gain) && gain <= max(tol, 100 * .Machine$double.eps * abs(ll))
}
