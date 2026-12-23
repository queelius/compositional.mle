#' Check if solver converged
#' @param x An mle result object
#' @param ... Additional arguments (unused)
#' @return Logical indicating convergence
#' @details
#' What \code{TRUE} means depends on the solver:
#' \itemize{
#'   \item \code{gradient_ascent}, \code{newton_raphson}, \code{fisher_scoring}: the
#'     estimate is a maximum to working precision. A further Newton step is
#'     predicted to raise the log-likelihood by less than \code{tol}, or by less
#'     than rounding error can show.
#'   \item \code{coordinate_ascent}: a full cycle raised the log-likelihood by less
#'     than \code{tol}.
#'   \item \code{bfgs}, \code{lbfgsb}, \code{nelder_mead}: \code{optim} returned
#'     convergence code 0.
#'   \item \code{sim_anneal}: the temperature reached \code{min_temp}. This says
#'     nothing about the estimate.
#'   \item \code{grid_search}, \code{random_search}: never \code{TRUE}.
#' }
#' @examples
#' \donttest{
#' problem <- mle_problem(
#'   loglike = function(theta) -sum((theta - c(1, 2))^2)
#' )
#' result <- gradient_ascent(max_iter = 50)(problem, c(0, 0))
#' is_converged(result)
#' }
#' @export
is_converged <- function(x, ...) {
  UseMethod("is_converged")
}

#' @export
is_converged.solver_result <- function(x, ...) {
  isTRUE(x$converged)
}

#' @export
is_converged.default <- function(x, ...) {
  if (!is.null(x$converged)) {
    isTRUE(x$converged)
  } else if (!is.null(x$convergence)) {
    x$convergence == 0
  } else {
    NA
  }
}

#' Check if object is a solver result
#' @param x Object to test
#' @return Logical indicating whether \code{x} inherits from \code{solver_result}.
#' @examples
#' \donttest{
#' problem <- mle_problem(
#'   loglike = function(theta) -sum((theta - c(1, 2))^2)
#' )
#' result <- gradient_ascent(max_iter = 20)(problem, c(0, 0))
#' is_solver_result(result)  # TRUE
#' is_solver_result(list())  # FALSE
#' }
#' @export
is_solver_result <- function(x) {
  inherits(x, "solver_result")
}

#' Get number of iterations
#' @param x An mle result object
#' @param ... Additional arguments (unused)
#' @return Number of iterations, or \code{NA_integer_} if not available. For
#'   \code{bfgs}, \code{lbfgsb}, \code{nelder_mead} and the two searches this is the
#'   number of function evaluations. For a chain it covers the last solver only.
#' @examples
#' \donttest{
#' problem <- mle_problem(
#'   loglike = function(theta) -sum((theta - c(1, 2))^2)
#' )
#' result <- gradient_ascent(max_iter = 50)(problem, c(0, 0))
#' num_iterations(result)
#' }
#' @export
num_iterations <- function(x, ...) {
  UseMethod("num_iterations")
}

#' @export
num_iterations.solver_result <- function(x, ...) {
  x$solver_info$iterations %||% NA_integer_
}

#' @export
num_iterations.default <- function(x, ...) {
  x$iterations %||% x$iter %||% NA_integer_
}

# Null coalescing operator (internal)
# @noRd
`%||%` <- function(x, y) if (is.null(x)) y else x
