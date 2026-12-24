#' Newton-Raphson Solver
#'
#' Creates a solver that uses Newton-Raphson (second-order) optimization.
#' Uses the Fisher information matrix to scale the gradient for faster
#' convergence near the optimum.
#'
#' @param line_search Use backtracking line search for stability
#' @param max_iter Maximum number of iterations
#' @param tol Tolerance. Iteration stops when the parameters change by less than
#'   this. For the result to count as converged, a further step must be predicted to
#'   raise the log-likelihood by no more than this. See \code{\link{is_converged}}.
#' @param backtrack_ratio Step size reduction factor for line search
#' @param min_step Minimum step size before giving up
#' @param verbose Logical; if TRUE and the \pkg{cli} package is installed,
#'   display progress during optimization. Default is FALSE.
#' @return A solver function with signature (problem, theta0, trace) -> mle_result
#'
#' @details
#' Newton-Raphson computes the search direction as \eqn{I(\theta)^{-1} s(\theta)}
#' where \eqn{I} is the Fisher information and \eqn{s} is the score. This
#' accounts for parameter scaling and typically converges faster than gradient
#' ascent when near the optimum. With \code{line_search = TRUE} the full step is
#' tried first and shortened only if it does not raise the log-likelihood.
#'
#' Far from the optimum the log-likelihood may not be concave, and the plain
#' Newton step can lead downhill. The negative eigenvalues of \eqn{I} are then
#' replaced by their absolute values, so that every step leads uphill. A search that
#' starts exactly at a minimum or a saddle point stays there, because the score is
#' zero, and is reported as not converged.
#'
#' A parameter on the edge of the support stays there while the score points out of
#' the support, and the other parameters take a Newton step of their own. If the
#' estimate ends on the edge and you supplied no \code{fisher} function, the result
#' has no standard errors.
#'
#' @examples
#' \donttest{
#' set.seed(42)
#' x <- rnorm(50, 5, 2)
#' problem <- mle_problem(
#'   loglike = function(theta) sum(dnorm(x, theta[1], theta[2], log = TRUE)),
#'   constraint = mle_constraint(support = function(theta) theta[2] > 0,
#'                               project = function(theta) c(theta[1], max(theta[2], 1e-8)))
#' )
#' # Basic usage
#' solver <- newton_raphson()
#' result <- solver(problem, c(4, 1.5))
#'
#' # Often used after gradient ascent for refinement
#' strategy <- gradient_ascent(max_iter = 50) %>>% newton_raphson(max_iter = 20)
#' }
#'
#' @seealso \code{\link{gradient_ascent}} for first-order optimization,
#'   \code{\link{fisher_scoring}} for expected information, \code{\link{\%>>\%}} for chaining
#' @export
newton_raphson <- function(
  line_search = TRUE,
  max_iter = 50L,
  tol = 1e-8,
  backtrack_ratio = 0.5,
  min_step = 1e-12,
  verbose = FALSE
) {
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
    fisher <- get_fisher(problem)
    constraint <- problem$constraint

    if (!constraint$support(theta0)) {
      theta0 <- constraint$project(theta0)
    }

    recorder <- new_trace_recorder(trace, length(theta0))

    progress <- .progress_handler(
      verbose = verbose,
      solver_name = "Newton-Raphson",
      max_iter = max_iter
    )
    progress$start()

    # The Newton step of the parameters in `free`, with the others held
    step_of <- function(theta, free, grad) {
      direction <- numeric(length(theta))
      if (!any(free)) return(direction)
      information <- if (is.null(problem$.fisher)) {
        ll <- .bounded_loglike(problem)
        numerical_fim(function(z) ll(replace(theta, free, z)), theta[free])
      } else {
        as.matrix(fisher(theta))[free, free, drop = FALSE]
      }
      replace(direction, free, .newton_direction(information, grad[free]))
    }

    theta <- theta0

    for (iter in seq_len(max_iter)) {
      grad <- score(theta)
      grad_norm <- sqrt(sum(grad^2))
      ll_current <- loglike(theta)

      free <- .free_to_move(theta, grad, constraint)
      direction <- if (all(free)) {
        .newton_direction(fisher(theta), grad)
      } else {
        step_of(theta, free, grad)
      }
      settled <- .is_stationary(theta, grad, direction, ll_current,
                                constraint, tol)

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
          direction = direction,
          step_size = 1,
          backtrack_ratio = backtrack_ratio,
          min_step = min_step,
          constraint = constraint
        )

        if (!step_result$success) break

        theta_new <- step_result$theta
      } else {
        theta_new <- theta + direction
        if (!constraint$support(theta_new)) {
          theta_new <- constraint$project(theta_new)
        }
      }

      step_length <- sqrt(sum((theta_new - theta)^2))
      theta <- theta_new
      if (settled && step_length < tol) break
    }

    ll_final <- loglike(theta)
    observed <- .observed_information(problem, theta)
    converged <- .at_maximum(problem, theta, tol, info = observed)
    progress$finish(converged, iter, ll_final)

    fim_final <- if (is.null(problem$.fisher)) observed else fisher(theta)
    hessian <- if (!is.null(fim_final) && all(is.finite(fim_final))) -fim_final
    .build_result(problem, theta, ll_final, converged, hessian,
                  "newton_raphson", iter, recorder)
  }
}

#' Fisher Scoring Solver
#'
#' Newton-Raphson run with the information matrix that you supply as
#' \code{fisher} in \code{\link{mle_problem}}. This is Fisher scoring if that
#' function returns the expected information. Without a \code{fisher} function it is
#' Newton's method.
#'
#' @param ... Arguments passed to \code{\link{newton_raphson}}
#' @return A solver function with signature (problem, theta0, trace) ->
#'   mle_result
#'
#' @details
#' The package cannot work out expected information for you. If the problem has no
#' \code{fisher} function, the observed information is computed numerically, and
#' this solver does exactly what \code{\link{newton_raphson}} does, under the name
#' \code{fisher_scoring}. The same holds for a problem made from a
#' \code{likelihood_model}, whose \code{fisher} function is the observed
#' information.
#'
#' The expected and observed information agree for exponential families in their
#' natural parameters. For other models they differ. Scoring can then be steadier
#' far from the optimum, because the expected information is never negative.
#'
#' @examples
#' \donttest{
#' set.seed(42)
#' x <- rcauchy(50, location = 3)
#' # The expected information about a Cauchy location is n / 2
#' problem <- mle_problem(
#'   loglike = function(theta) sum(dcauchy(x, theta, log = TRUE)),
#'   fisher = function(theta) matrix(length(x) / 2)
#' )
#' result <- fisher_scoring()(problem, median(x))
#' }
#'
#' @export
fisher_scoring <- function(...) {
  solver <- newton_raphson(...)
  function(problem, theta0, trace = mle_trace()) {
    result <- solver(problem, theta0, trace)
    result$solver_info$name <- "fisher_scoring"
    result
  }
}
