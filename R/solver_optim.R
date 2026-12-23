# Hessian of the log-likelihood at an optim() solution, or NULL if unavailable
.optim_hessian <- function(par, loglike, constraint = NULL,
                           lower = -Inf, upper = Inf) {
  fisher <- .numerical_fisher(loglike, par, support = function(theta) {
    all(theta >= lower & theta <= upper) &&
      (is.null(constraint) || constraint$support(theta))
  })
  if (!is.null(fisher)) -fisher else NULL
}

# Central-difference gradient whose steps stay inside a box. They shrink with
# the parameter, so a rate of 1e-4 is differenced as accurately as a rate of 1.
.box_gradient <- function(fn, lower, upper) {
  function(theta) {
    h <- .Machine$double.eps^(1 / 3) * pmax(abs(theta), 1e-2)
    below <- pmax(theta - h, lower)
    above <- pmin(theta + h, upper)
    vapply(seq_along(theta), function(i) {
      lo <- replace(theta, i, below[i])
      hi <- replace(theta, i, above[i])
      (fn(hi) - fn(lo)) / (above[i] - below[i])
    }, numeric(1))
  }
}

# Convert optim() result (which minimizes) to mle_numerical (which maximizes)
.optim_to_mle <- function(problem, optim_result, solver_name, hessian = NULL,
                          recorder = NULL) {
  if (is.null(hessian) && !is.null(optim_result$hessian)) {
    h <- -optim_result$hessian
    if (is.matrix(h) && all(is.finite(h))) {
      hessian <- h
    }
  }
  # Only lbfgsb() can end outside: it follows its own box, not the constraint
  inside <- isTRUE(problem$constraint$support(optim_result$par))
  if (!inside) {
    warning(solver_name, ": the estimate is outside the constraint of the ",
            "problem. Set lower and upper to match it.", call. = FALSE)
  }
  .build_result(
    problem,
    theta = optim_result$par,
    ll = -optim_result$value,
    converged = optim_result$convergence == 0 && inside,
    hessian = hessian,
    solver_name = solver_name,
    iterations = optim_result$counts["function"],
    recorder = recorder,
    diagnostics = list(optim_result = optim_result)
  )
}

#' BFGS Solver
#'
#' Creates a solver using the BFGS quasi-Newton method via \code{optim()}.
#' BFGS approximates the Hessian from gradient information, providing
#' second-order-like convergence without computing the Hessian directly.
#'
#' @param max_iter Maximum number of iterations
#' @param tol Convergence tolerance (passed to optim's reltol)
#' @param report Reporting frequency (0 = no reporting)
#' @return A solver function with signature (problem, theta0, trace) -> mle_result
#'
#' @details
#' BFGS is often a good default choice: it's more robust than Newton-Raphson
#' (no matrix inversion issues) and faster than gradient ascent (uses
#' curvature information).
#'
#' The solver automatically uses the score function from the problem if
#' available, otherwise computes gradients numerically.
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
#' result <- bfgs()(problem, c(4, 1.5))
#'
#' # Race BFGS against gradient ascent
#' strategy <- bfgs() %|% gradient_ascent()
#' }
#'
#' @export
bfgs <- function(max_iter = 100L, tol = 1e-8, report = 0L) {
  max_iter <- as.integer(max_iter)
  report <- as.integer(report)

  function(problem, theta0, trace = mle_trace()) {
    stopifnot(is_mle_problem(problem))
    stopifnot(is.numeric(theta0))

    loglike <- problem$loglike
    score_fn <- get_score(problem)
    constraint <- problem$constraint

    if (!constraint$support(theta0)) {
      theta0 <- constraint$project(theta0)
    }

    best <- list(par = theta0, value = Inf)
    fn <- function(theta) {
      if (!constraint$support(theta)) return(Inf)
      value <- -loglike(theta)
      if (is.finite(value) && value < best$value) {
        best <<- list(par = theta, value = value)
      }
      value
    }

    gr <- function(theta) {
      if (!constraint$support(theta)) return(rep(NA, length(theta)))
      -score_fn(theta)
    }

    result <- optim(
      par = theta0,
      fn = fn,
      gr = gr,
      method = "BFGS",
      control = list(
        maxit = max_iter,
        reltol = tol,
        trace = report,
        REPORT = if (report > 0) report else 1
      ),
      hessian = FALSE
    )
    # optim() may move a rounding error past the last point it evaluated, which
    # can be just outside the support
    if (!constraint$support(result$par)) result[names(best)] <- best

    hessian <- .optim_hessian(result$par, loglike, constraint = constraint)
    .optim_to_mle(problem, result, "bfgs", hessian = hessian)
  }
}

#' L-BFGS-B Solver (Box Constrained)
#'
#' Creates a solver using L-BFGS-B, a limited-memory BFGS variant that
#' supports box constraints (lower and upper bounds on parameters).
#'
#' @param lower Lower bounds on parameters (can be -Inf)
#' @param upper Upper bounds on parameters (can be Inf)
#' @param max_iter Maximum number of iterations
#' @param tol Convergence tolerance
#' @return A solver function
#'
#' @details
#' Unlike the constraint system in mle_problem (which uses projection),
#' L-BFGS-B handles box constraints natively within the algorithm.
#' Use this when you have simple bound constraints.
#'
#' The search follows \code{lower} and \code{upper} only, so set them to match the
#' problem's constraint. An estimate that breaks the constraint gives a warning
#' and is reported as not converged.
#'
#' @examples
#' \donttest{
#' set.seed(42)
#' x <- rnorm(50, 5, 2)
#' problem <- mle_problem(
#'   loglike = function(theta) sum(dnorm(x, theta[1], theta[2], log = TRUE))
#' )
#' # Positive sigma via box constraint
#' solver <- lbfgsb(lower = c(-Inf, 0.01), upper = c(Inf, Inf))
#' result <- solver(problem, c(4, 1.5))
#' }
#'
#' @export
lbfgsb <- function(lower = -Inf, upper = Inf, max_iter = 100L, tol = 1e-8) {
  max_iter <- as.integer(max_iter)

  function(problem, theta0, trace = mle_trace()) {
    stopifnot(is_mle_problem(problem))
    stopifnot(is.numeric(theta0))

    loglike <- problem$loglike

    if (length(lower) == 1) lower <- rep(lower, length(theta0))
    if (length(upper) == 1) upper <- rep(upper, length(theta0))

    fn <- function(theta) -loglike(theta)
    gr <- if (is.null(problem$.score)) {
      .box_gradient(fn, lower, upper)
    } else {
      function(theta) -problem$.score(theta)
    }

    result <- optim(
      par = theta0,
      fn = fn,
      gr = gr,
      method = "L-BFGS-B",
      lower = lower,
      upper = upper,
      control = list(maxit = max_iter, factr = tol / .Machine$double.eps),
      hessian = FALSE
    )

    hessian <- .optim_hessian(
      result$par, loglike,
      constraint = problem$constraint, lower = lower, upper = upper
    )
    .optim_to_mle(problem, result, "lbfgsb", hessian = hessian)
  }
}

#' Nelder-Mead Solver (Derivative-Free)
#'
#' Creates a solver using the Nelder-Mead simplex method via \code{optim()}.
#' This is a derivative-free method useful when gradients are unavailable
#' or unreliable.
#'
#' @param max_iter Maximum number of iterations
#' @param tol Convergence tolerance
#' @return A solver function
#'
#' @details
#' Nelder-Mead doesn't use gradient information, making it robust but
#' potentially slower. It's useful as a fallback when gradient-based
#' methods fail, or for problems with non-smooth likelihoods.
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
#' # Use when gradients are problematic
#' result <- nelder_mead()(problem, c(4, 1.5))
#'
#' # Race against gradient methods
#' strategy <- gradient_ascent() %|% nelder_mead()
#' }
#'
#' @export
nelder_mead <- function(max_iter = 500L, tol = 1e-8) {
  max_iter <- as.integer(max_iter)

  function(problem, theta0, trace = mle_trace()) {
    stopifnot(is_mle_problem(problem))
    stopifnot(is.numeric(theta0))

    loglike <- problem$loglike
    constraint <- problem$constraint

    if (!constraint$support(theta0)) {
      theta0 <- constraint$project(theta0)
    }

    fn <- function(theta) {
      if (!constraint$support(theta)) return(Inf)
      -loglike(theta)
    }

    result <- optim(
      par = theta0,
      fn = fn,
      method = "Nelder-Mead",
      control = list(maxit = max_iter, reltol = tol),
      hessian = FALSE
    )

    hessian <- .optim_hessian(result$par, loglike, constraint = constraint)
    .optim_to_mle(problem, result, "nelder_mead", hessian = hessian)
  }
}
