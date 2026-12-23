#' Verbose Output Utilities
#'
#' Internal functions for progress reporting during optimization.
#'
#' @name verbose-utils
#' @keywords internal
NULL

#' Check if cli package is available
#' @keywords internal
.has_cli <- function() {
  requireNamespace("cli", quietly = TRUE)
}

#' Create a progress handler for optimization
#'
#' @param verbose Logical; whether to show progress
#' @param solver_name Name of the solver for display
#' @param max_iter Maximum iterations (for progress bar)
#' @param show_every Show progress every N iterations
#' @return A list with start(), update(), and finish() functions
#' @keywords internal
.progress_handler <- function(verbose = FALSE, solver_name = "Solver",
                              max_iter = NULL, show_every = 1L) {
  if (!verbose) {
    # Return no-op functions
    return(list(
      start = function() invisible(NULL),
      update = function(...) invisible(NULL),
      finish = function(...) invisible(NULL)
    ))
  }

  # start_time is updated in start() for potential future use with elapsed time

  start <- function() {
    if (.has_cli() && !is.null(max_iter)) {
      # Use cli progress bar
      cli::cli_progress_bar(
        name = solver_name,
        total = max_iter,
        format = paste0(
          "{cli::pb_name} | {cli::pb_current}/{cli::pb_total} | ",
          "LL: {.val {format(ll, digits = 4, nsmall = 2)}} | ",
          "|grad|: {.val {format(grad_norm, digits = 2, scientific = TRUE)}}"
        ),
        format_done = paste0(
          "{cli::pb_name} | Done in {cli::pb_elapsed} | ",
          "Final LL: {.val {format(ll, digits = 4, nsmall = 2)}}"
        ),
        .envir = parent.frame()
      )
    } else if (.has_cli()) {
      cli::cli_alert_info("Starting {solver_name}...")
    } else if (interactive()) {
      message(sprintf("Starting %s...", solver_name))
    }
  }

  update <- function(iter, loglike, grad_norm = NULL) {
    if (iter %% show_every != 0) return(invisible(NULL))

    grad_str <- if (!is.null(grad_norm)) sprintf(" |grad|=%.2e", grad_norm) else ""

    if (.has_cli() && !is.null(max_iter)) {
      ll <- loglike
      cli::cli_progress_update(set = iter)
    } else if (.has_cli()) {
      cli::cli_status(
        "{solver_name} iter {iter}: LL={format(loglike, digits=4)}{grad_str}"
      )
    } else if (interactive() && (iter %% 10 == 0 || iter == 1)) {
      message(sprintf("%s iter %d: LL=%.4f%s",
                      solver_name, iter, loglike, grad_str))
    }
  }

  finish <- function(converged, iterations, final_ll) {
    if (.has_cli() && !is.null(max_iter)) {
      ll <- final_ll
      cli::cli_progress_done()
    }

    status <- if (converged) "converged" else "max iterations"

    if (.has_cli()) {
      if (converged) {
        cli::cli_alert_success(
          "{solver_name} {status} in {iterations} iterations (LL={format(final_ll, digits=4)})"
        )
      } else {
        cli::cli_alert_warning(
          "{solver_name} stopped at {status} ({iterations} iterations, LL={format(final_ll, digits=4)})"
        )
      }
    } else if (interactive()) {
      message(sprintf("%s %s in %d iterations (LL=%.4f)",
                      solver_name, status, iterations, final_ll))
    }
  }

  list(start = start, update = update, finish = finish)
}

# Ensure theta0 is in the constraint support, projecting if needed.
# Stops with an error if projection also fails.
.ensure_support <- function(theta0, constraint) {
  if (!constraint$support(theta0)) {
    theta0 <- constraint$project(theta0)
    if (!constraint$support(theta0)) {
      stop("Initial point not in support and projection failed")
    }
  }
  theta0
}

# Observed information (minus the Hessian of the log-likelihood) by central
# differences, or NULL if it cannot be computed. `support` says which parameter
# values the log-likelihood may be evaluated at.
#
# Each step is the distance over which the log-likelihood changes by a set small
# amount, about a tenth of a standard error at the maximum. The result therefore
# does not depend on the units of the data or the size of the parameter, unlike
# numDeriv::hessian (steps relative to the parameter) and optimHess (fixed steps).
# This is a copy of algebraic.mle::numerical_fim(). Call that instead once a
# release of algebraic.mle includes it.
.numerical_fisher <- function(loglike, theta, support = function(theta) TRUE) {
  ll <- function(x) {
    value <- if (support(x)) {
      tryCatch(suppressWarnings(loglike(x)), error = function(e) NA_real_)
    } else {
      NA_real_
    }
    if (is.finite(value)) value else NA_real_
  }
  fim <- .fd_information(ll, theta)
  if (is.null(fim) || length(theta) == 1) return(fim)

  # When estimates are strongly correlated, the curvature in the weakest
  # direction is smaller than the differencing error above. Measure it again
  # along directions in which the estimates are nearly independent.
  s <- sqrt(abs(diag(fim)))
  if (any(s == 0)) return(fim)
  scaled <- eigen(fim / outer(s, s), symmetric = TRUE)
  if (min(scaled$values) > 1e-3) return(fim)
  size <- sqrt(pmax(abs(scaled$values), 1e-12))
  axes <- scaled$vectors %*% diag(1 / size) / s
  rotated <- .fd_information(function(z) ll(theta + drop(axes %*% z)),
                             numeric(length(theta)), allow_flat = TRUE)
  if (is.null(rotated)) return(fim)
  back <- diag(size) %*% t(scaled$vectors) %*% diag(s)
  fim <- t(back) %*% rotated %*% back
  (fim + t(fim)) / 2
}

.fd_information <- function(ll, theta, allow_flat = FALSE) {
  ll0 <- ll(theta)
  if (is.na(ll0)) return(NULL)

  steps <- vapply(seq_along(theta), .curvature_step, numeric(1),
                  ll = ll, theta = theta, ll0 = ll0, allow_flat = allow_flat)
  if (anyNA(steps)) return(NULL)

  # Smaller steps are only needed where a corner leaves the support
  for (shrink in c(1, 1 / 4, 1 / 16)) {
    coarse <- .second_differences(ll, theta, steps * shrink, ll0)
    fine <- .second_differences(ll, theta, steps * shrink / 2, ll0)
    fim <- -(4 * fine - coarse) / 3
    if (all(is.finite(fim))) return(fim)
  }
  NULL
}

# The step in coordinate i that changes the log-likelihood by about `target`,
# averaged over both directions. If the support ends first, NA, or with
# `allow_flat` the longest step inside it.
.curvature_step <- function(i, ll, theta, ll0, allow_flat, target = 0.005) {
  too_small <- 0
  too_big <- Inf
  h <- if (theta[i] == 0) 1e-3 else 1e-3 * abs(theta[i])
  for (attempt in 1:100) {
    e <- replace(numeric(length(theta)), i, h)
    change <- abs(ll(theta + e) + ll(theta - e) - 2 * ll0) / 2
    if (!is.na(change) && change > target / 2 && change < 2 * target) return(h)
    if (is.na(change) || change > target) too_big <- h else too_small <- h
    h <- if (too_small == 0) {
      h / 4
    } else if (is.infinite(too_big)) {
      h * 4
    } else {
      sqrt(too_small * too_big)
    }
  }
  if (allow_flat && too_small > 0) too_small else NA_real_
}

.second_differences <- function(ll, theta, steps, ll0) {
  p <- length(theta)
  e <- diag(steps, p)
  h <- matrix(0, p, p)
  for (i in seq_len(p)) {
    h[i, i] <- (ll(theta + e[, i]) + ll(theta - e[, i]) - 2 * ll0) / steps[i]^2
    for (j in seq_len(i - 1)) {
      h[i, j] <- h[j, i] <-
        (ll(theta + e[, i] + e[, j]) - ll(theta + e[, i] - e[, j]) -
           ll(theta - e[, i] + e[, j]) + ll(theta - e[, i] - e[, j])) /
        (4 * steps[i] * steps[j])
    }
  }
  h
}

# Build an mle_numerical result from iterative solver output. The parameter names
# and the number of observations come from the problem.
.build_result <- function(problem, theta, ll, converged, hessian, solver_name,
                          iterations, recorder, diagnostics = list()) {
  if (!is.null(problem$theta_names)) {
    if (length(problem$theta_names) == length(theta)) {
      names(theta) <- problem$theta_names
    } else {
      warning("theta_names has ", length(problem$theta_names),
              " names for ", length(theta), " parameters. They are not used.",
              call. = FALSE)
    }
  }
  ll <- unname(ll)
  sol <- list(
    par = theta,
    value = ll,
    convergence = if (converged) 0L else 1L,
    hessian = hessian
  )
  mle <- algebraic.mle::mle_numerical(
    sol = sol,
    options = list(nobs = problem$n_obs),
    superclasses = "solver_result"
  )
  mle$solver_info <- list(
    name = solver_name,
    iterations = as.integer(iterations),
    converged = converged,
    trace_data = finalize_trace(recorder),
    composition = NULL,
    diagnostics = if (length(diagnostics) > 0) diagnostics else NULL
  )
  mle
}
