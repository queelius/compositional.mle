# Maximize with optim(). If it stops by itself short of a maximum, its steps did not
# suit the size of some parameter: a Weibull scale of 1e6 next to a shape of 2, say.
# Go on from there in units of about one standard error of each parameter.
#
# `fn` is minus the log-likelihood and `gr(theta, unit)` its gradient, or NULL.
.maximize_by_optim <- function(problem, theta0, name, method, fn, gr, max_iter,
                               control, lower = -Inf, upper = Inf) {
  counts <- c(`function` = 0L, gradient = 0L)
  # optim() limits the iterations of BFGS and L-BFGS-B, each with one gradient,
  # but the function evaluations of Nelder-Mead
  used <- function() counts[[if (is.null(gr)) "function" else "gradient"]]

  # Search over z, where theta = origin + unit * z
  run <- function(theta, origin, unit, value0) {
    to_theta <- function(z) pmin(pmax(origin + unit * z, lower), upper)
    has_box <- method == "L-BFGS-B"
    best <- list(theta = theta, value = Inf)
    result <- optim(
      par = (theta - origin) / unit,
      fn = function(z) {
        here <- to_theta(z)
        value <- fn(here)
        if (is.finite(value) && value < best$value) {
          best <<- list(theta = here, value = value)
        }
        value - value0
      },
      gr = if (!is.null(gr)) function(z) gr(to_theta(z), unit) * unit,
      method = method,
      lower = if (has_box) (lower - origin) / unit else -Inf,
      upper = if (has_box) (upper - origin) / unit else Inf,
      control = c(control, maxit = max_iter - used())
    )
    result$par <- to_theta(result$par)
    result$value <- result$value + value0
    # BFGS may move a rounding error past the last point it evaluated, which can
    # be just outside the support
    if (method == "BFGS" && !problem$constraint$support(result$par)) {
      result$par <- best$theta
      result$value <- best$value
    }
    counts <<- counts + ifelse(is.na(result$counts), 0L, result$counts)
    result
  }

  result <- run(theta0, 0, .start_unit(theta0), 0)
  repeat {
    info <- .observed_information(problem, result$par, lower, upper)
    passed <- .at_maximum(problem, result$par, 0.005, lower, upper, info)
    cut_off <- result$convergence == 1 || used() >= max_iter
    if (passed || cut_off) break
    # Subtracting a value near the current one keeps the relative tolerance of
    # optim() meaningful where the log-likelihood is large
    candidate <- tryCatch(
      run(result$par, result$par,
          .curvature_unit(problem, result$par, lower, upper), result$value - 1),
      error = function(e) NULL
    )
    if (is.null(candidate) || !isTRUE(candidate$value < result$value - 1e-6)) break
    result <- candidate
  }
  result$counts <- counts

  # Only lbfgsb() can end outside: it follows its own box, not the constraint
  if (!isTRUE(problem$constraint$support(result$par))) {
    warning(name, ": the estimate is outside the constraint of the ",
            "problem. Set lower and upper to match it.", call. = FALSE)
  }
  .build_result(
    problem,
    theta = result$par,
    ll = -result$value,
    converged = passed && result$convergence != 1,
    hessian = if (!is.null(info)) -info,
    solver_name = name,
    iterations = counts[["function"]],
    recorder = NULL,
    diagnostics = list(optim_result = result)
  )
}

# Units for the first search. optim() takes its first steps as if every parameter
# were about 1. Starting values say how large the parameters are, so use them where
# one is far from 1. Zero says nothing: take the largest of the others.
.start_unit <- function(theta0) {
  size <- unname(abs(theta0))
  if (all(size == 0 | (size > 0.01 & size < 100))) return(rep(1, length(size)))
  ifelse(size == 0, max(size), size)
}

# About one standard error of each parameter with the others fixed. The size of the
# parameter where there is no measurable curvature.
.curvature_unit <- function(problem, theta, lower, upper) {
  ll <- .bounded_loglike(problem, lower, upper)
  vapply(seq_along(theta), function(i) {
    info <- numerical_fim(function(z) ll(replace(theta, i, z)), theta[i])
    if (!is.null(info) && info[1] != 0) return(1 / sqrt(abs(info[1])))
    if (theta[i] == 0) 1 else abs(theta[[i]])
  }, numeric(1))
}

# Central-difference gradient whose steps stay inside a box. They shrink with the
# parameter, so a rate of 1e-4 is differenced as accurately as a rate of 1, and
# stay small next to `unit`, the scale of the search.
.box_gradient <- function(fn, lower, upper) {
  function(theta, unit) {
    h <- .Machine$double.eps^(1 / 3) * pmax(abs(theta), 1e-2 * unit)
    h <- pmin(h, 1e-2 * unit)
    below <- pmax(theta - h, lower)
    above <- pmin(theta + h, upper)
    vapply(seq_along(theta), function(i) {
      lo <- replace(theta, i, below[i])
      hi <- replace(theta, i, above[i])
      (fn(hi) - fn(lo)) / (above[i] - below[i])
    }, numeric(1))
  }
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
#' If \code{optim} stops by itself short of a maximum, the search goes on from there
#' in units of about one standard error of each parameter. \code{max_iter} limits
#' the whole search. If a starting value other than 0 is below 0.01 or above 100 in
#' size, the first search measures each parameter in units of its starting value.
#' The result counts as converged only if the estimate passes the checks in
#' \code{\link{is_converged}}.
#'
#' The search treats the support as a wall. It can stop at the wall while the other
#' parameters are still short of their maximum, and then reports no convergence. If
#' an estimate may lie on a bound, use \code{\link{lbfgsb}}.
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

    .maximize_by_optim(
      problem, theta0, "bfgs", "BFGS",
      fn = function(theta) if (constraint$support(theta)) -loglike(theta) else Inf,
      gr = function(theta, unit) {
        if (constraint$support(theta)) -score_fn(theta) else rep(NA, length(theta))
      },
      max_iter = max_iter,
      control = list(reltol = tol, trace = report,
                     REPORT = if (report > 0) report else 1)
    )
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
#' If \code{optim} stops by itself short of a maximum, the search goes on from there
#' in units of about one standard error of each parameter. \code{max_iter} limits
#' the whole search. If a starting value other than 0 is below 0.01 or above 100 in
#' size, the first search measures each parameter in units of its starting value.
#' The result counts as converged only if the estimate passes the checks in
#' \code{\link{is_converged}}.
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
      function(theta, unit) -problem$.score(theta)
    }

    .maximize_by_optim(
      problem, theta0, "lbfgsb", "L-BFGS-B", fn, gr,
      max_iter = max_iter, control = list(factr = tol / .Machine$double.eps),
      lower = lower, upper = upper
    )
  }
}

#' Nelder-Mead Solver (Derivative-Free)
#'
#' Creates a solver using the Nelder-Mead simplex method via \code{optim()}.
#' This is a derivative-free method useful when gradients are unavailable
#' or unreliable.
#'
#' @param max_iter Maximum number of function evaluations
#' @param tol Convergence tolerance
#' @return A solver function
#'
#' @details
#' Nelder-Mead doesn't use gradient information, making it robust but
#' potentially slower. It's useful as a fallback when gradient-based
#' methods fail, or for problems with non-smooth likelihoods.
#'
#' If \code{optim} stops by itself short of a maximum, the search goes on from there
#' in units of about one standard error of each parameter. \code{max_iter} limits
#' the whole search. If a starting value other than 0 is below 0.01 or above 100 in
#' size, the first search measures each parameter in units of its starting value.
#' The result counts as converged only if the estimate passes the checks in
#' \code{\link{is_converged}}.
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

    .maximize_by_optim(
      problem, theta0, "nelder_mead", "Nelder-Mead",
      fn = function(theta) if (constraint$support(theta)) -loglike(theta) else Inf,
      gr = NULL, max_iter = max_iter, control = list(reltol = tol)
    )
  }
}
