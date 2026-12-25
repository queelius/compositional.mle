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

  bar <- NULL

  start <- function() {
    if (.has_cli() && !is.null(max_iter)) {
      # Use cli progress bar
      bar <<- cli::cli_progress_bar(
        name = solver_name,
        total = max_iter,
        extra = list(ll = NA_real_, grad_norm = NA_real_),
        format = paste0(
          "{cli::pb_name} | {cli::pb_current}/{cli::pb_total} | ",
          "LL: {.val {format(cli::pb_extra$ll, digits = 4, nsmall = 2)}} | ",
          "|grad|: {.val {format(cli::pb_extra$grad_norm, digits = 2, ",
          "scientific = TRUE)}}"
        ),
        format_done = paste0(
          "{cli::pb_name} | Done in {cli::pb_elapsed} | ",
          "Final LL: {.val {format(cli::pb_extra$ll, digits = 4, nsmall = 2)}}"
        ),
        auto_terminate = FALSE,  # finish() still has to set the final value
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
      cli::cli_progress_update(
        set = iter,
        extra = list(ll = loglike,
                     grad_norm = if (is.null(grad_norm)) NA_real_ else grad_norm),
        id = bar
      )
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
      cli::cli_progress_update(
        set = iterations, extra = list(ll = final_ll), id = bar
      )
      cli::cli_progress_done(id = bar)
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
  # algebraic.mle warns about parameters that the data cannot identify. Short of a
  # maximum the Hessian does not show which those are, and races, restarts and
  # chains discard most of such results.
  mle <- withCallingHandlers(
    algebraic.mle::mle_numerical(
      sol = sol,
      options = list(nobs = problem$n_obs),
      superclasses = "solver_result"
    ),
    unidentified_parameters = function(w) {
      if (!converged) invokeRestart("muffleWarning")
    }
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
