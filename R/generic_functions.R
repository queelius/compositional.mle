#' Check if solver converged
#' @param x An mle result object
#' @param ... Additional arguments (unused)
#' @return Logical indicating convergence
#' @section Local solvers:
#' For \code{gradient_ascent}, \code{newton_raphson}, \code{fisher_scoring},
#' \code{coordinate_ascent}, \code{bfgs}, \code{lbfgsb} and \code{nelder_mead},
#' \code{TRUE} means that the estimate passed the same numerical checks for a local
#' maximum of the log-likelihood:
#' \itemize{
#'   \item It is inside the support of the problem or on its edge. For \code{lbfgsb}
#'     the same goes for \code{lower} and \code{upper}.
#'   \item The information matrix can be computed at the estimate, and a Newton step
#'     is predicted to raise the log-likelihood by no more than the limit below.
#'   \item Where the log-likelihood is flat or curves upwards in some direction, it
#'     does not rise by more than the limit when followed that way. A saddle point or
#'     a minimum fails here. A parameter that the data cannot identify does not. See
#'     \code{\link[algebraic.mle]{mle_numerical}} for its standard error.
#'   \item A parameter on the edge of the support, or one that the log-likelihood
#'     does not depend on, is left out of the information matrix. Instead, the
#'     log-likelihood must not rise by more than the limit when this parameter alone
#'     is moved, or two such parameters together. This finds the saddle point where
#'     both factors of a product are 0, but not one that needs three parameters to
#'     move at once.
#' }
#' The limit is \code{tol} for \code{gradient_ascent}, \code{newton_raphson} and
#' \code{fisher_scoring}. For the others it is 0.005, which puts the estimates
#' within about a tenth of a standard error of the maximum. They must also have
#' stopped by their own rule, not at the iteration limit. Differences that rounding
#' error could cause are ignored. The checks use only the log-likelihood, not a
#' score or information function that you supplied.
#'
#' \code{TRUE} does not mean that the maximum is the highest one. A search that is
#' thrown far from the data can also end where some parameter no longer affects the
#' log-likelihood. The checks cannot tell that from a parameter that the data cannot
#' identify. Try several starting points, for example with
#' \code{\link{with_restarts}}.
#'
#' If it is \code{FALSE}, do not use the standard errors. No warning says so.
#' \code{FALSE} can also mean that the checks could not be made. That is always so
#' for a maximum on an edge that depends on several parameters at once, such as a
#' limit on their sum or on their order. It can also happen where the
#' log-likelihood has a kink or is computed with an error larger than the limit.
#'
#' @section Other solvers:
#' \code{sim_anneal} reports \code{TRUE} when the temperature has reached
#' \code{min_temp}. This says nothing about the estimate. \code{grid_search} and
#' \code{random_search} never report \code{TRUE}.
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
