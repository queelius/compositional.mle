#' Create an MLE Problem Specification
#'
#' Encapsulates a maximum likelihood estimation problem, separating the
#' statistical specification from the optimization strategy.
#'
#' When passed a \code{likelihood_model} object (from the \pkg{likelihood.model}
#' package), automatically extracts log-likelihood, score, and Fisher information
#' functions.
#'
#' @param loglike Log-likelihood function taking parameter vector theta, or a
#'   \code{likelihood_model} object.
#' @param ... Additional arguments passed to methods
#' @return An mle_problem object
#'
#' @examples
#' # Direct specification
#' problem <- mle_problem(
#'   loglike = function(theta) -sum((theta - c(1, 2))^2)
#' )
#'
#' @seealso \code{\link{mle_constraint}} for constraint specification
#' @export
mle_problem <- function(loglike, ...) {
  UseMethod("mle_problem")
}

#' @rdname mle_problem
#' @param score Score function (gradient of log-likelihood). If NULL,
#'   computed numerically via numDeriv::grad when needed, with steps that suit the
#'   log-likelihood.
#' @param fisher Fisher information matrix function, observed or expected. If
#'   NULL, the observed information is computed numerically when needed, with
#'   steps scaled to the curvature.
#' @param constraint Domain constraints as mle_constraint object
#' @param theta_names Character vector of parameter names. Every solver puts them
#'   on the estimate, so \code{coef()} and \code{confint()} show them.
#' @param n_obs Number of observations. Every solver stores it in the result, where
#'   \code{nobs()} and \code{BIC()} find it.
#' @param cache_derivatives Logical; if TRUE and score/fisher are computed
#'   numerically, cache the most recent result to avoid redundant computation.
#'   This is particularly useful during line search where the same point may
#'   be evaluated multiple times. Default is FALSE.
#'
#' @details
#' The problem object provides lazy evaluation of derivatives. If you don't
#' provide analytic score or fisher functions, they will be computed
#' numerically when requested.
#'
#' When \code{cache_derivatives = TRUE}, numerical derivatives are cached
#' using a single-value cache (stores the most recent theta and result).
#' This is efficient for optimization where consecutive calls often evaluate
#' at the same point (e.g., during line search or convergence checking).
#' Use \code{\link{clear_cache}} to manually clear the cache if needed.
#'
#' @examples
#' # With analytic derivatives
#' problem <- mle_problem(
#'   loglike = function(theta) sum(dnorm(data, theta[1], theta[2], log = TRUE)),
#'   score = function(theta) {
#'     c(sum(data - theta[1]) / theta[2]^2,
#'       -length(data)/theta[2] + sum((data - theta[1])^2) / theta[2]^3)
#'   },
#'   constraint = mle_constraint(
#'     support = function(theta) theta[2] > 0,
#'     project = function(theta) c(theta[1], max(theta[2], 1e-8))
#'   ),
#'   theta_names = c("mu", "sigma")
#' )
#'
#' # Without analytic derivatives (computed numerically)
#' problem <- mle_problem(
#'   loglike = function(theta) sum(dnorm(data, theta[1], theta[2], log = TRUE)),
#'   constraint = mle_constraint(
#'     support = function(theta) theta[2] > 0
#'   )
#' )
#'
#' @export
mle_problem.default <- function(
  loglike,
  score = NULL,
  fisher = NULL,
  constraint = NULL,
  theta_names = NULL,
  n_obs = NULL,
  cache_derivatives = FALSE,
  ...
) {
  stopifnot(is.function(loglike))
  if (!is.null(score)) stopifnot(is.function(score))
  if (!is.null(fisher)) stopifnot(is.function(fisher))
  if (!is.null(constraint)) stopifnot(inherits(constraint, "mle_constraint"))
  if (!is.null(theta_names)) stopifnot(is.character(theta_names))
  if (!is.null(n_obs)) stopifnot(is.numeric(n_obs), n_obs > 0)
  stopifnot(is.logical(cache_derivatives), length(cache_derivatives) == 1)

  # Default constraint: no constraints
  if (is.null(constraint)) {
    constraint <- mle_constraint()
  }

  structure(
    list(
      loglike = loglike,
      .score = score,
      .fisher = fisher,
      constraint = constraint,
      theta_names = theta_names,
      n_obs = n_obs,
      cache_derivatives = cache_derivatives,
      .cache = new.env(parent = emptyenv())
    ),
    class = "mle_problem"
  )
}

#' @rdname mle_problem
#' @param data Data frame (or matrix/vector) of observations
#' @export
mle_problem.likelihood_model <- function(
  loglike,
  data,
  constraint = NULL,
  theta_names = NULL,
  cache_derivatives = FALSE,
  ...
) {
  if (!requireNamespace("likelihood.model", quietly = TRUE)) {
    stop("Package 'likelihood.model' is required for this method. ",
         "Install it with: install.packages('likelihood.model')",
         call. = FALSE)
  }
  model <- loglike
  ll_fn <- likelihood.model::loglik(model)
  sc_fn <- likelihood.model::score(model)
  hl_fn <- likelihood.model::hess_loglik(model)

  n_obs <- if (is.data.frame(data) || is.matrix(data)) nrow(data) else length(data)

  # hess_loglik returns Hessian of log-likelihood (negative semi-definite at MLE).
  # mle_problem$fisher expects Fisher info (positive definite) = -Hessian.
  mle_problem.default(
    loglike = function(theta) ll_fn(data, theta),
    score = function(theta) sc_fn(data, theta),
    fisher = function(theta) -hl_fn(data, theta),
    constraint = constraint,
    theta_names = theta_names,
    n_obs = n_obs,
    cache_derivatives = cache_derivatives
  )
}

#' @rdname mle_problem
#' @param x An mle_problem object.
#' @param ... Additional arguments (unused).
#' @return The input object, invisibly (for method chaining).
#' @export
print.mle_problem <- function(x, ...) {
  cat("MLE Problem\n")
  param_str <- if (!is.null(x$theta_names)) {
    paste(x$theta_names, collapse = ", ")
  } else {
    "unnamed"
  }
  cat("  Parameters:", param_str, "\n")
  score_type <- if (!is.null(x$.score)) "analytic" else "numerical"
  fisher_type <- if (!is.null(x$.fisher)) "analytic" else "numerical"
  if (isTRUE(x$cache_derivatives)) {
    if (is.null(x$.score)) score_type <- paste0(score_type, " (cached)")
    if (is.null(x$.fisher)) fisher_type <- paste0(fisher_type, " (cached)")
  }
  cat("  Score:", score_type, "\n")
  cat("  Fisher:", fisher_type, "\n")
  has_constraint <- !isTRUE(x$constraint$is_default)
  cat("  Constraints:", if (has_constraint) "yes" else "none", "\n")
  if (!is.null(x$n_obs)) cat("  Observations:", x$n_obs, "\n")
  invisible(x)
}

# Build a cached numerical derivative function
# @param problem An mle_problem object
# @param compute_fn Function(theta) that computes the derivative
# @param cache_key Prefix for cache entries in problem$.cache
# @return A function(theta) with optional single-value caching
# @noRd
make_cached_derivative <- function(problem, compute_fn, cache_key) {
  theta_key <- paste0(cache_key, "_theta")
  value_key <- paste0(cache_key, "_value")

  function(theta) {
    if (isTRUE(problem$cache_derivatives)) {
      cached_theta <- problem$.cache[[theta_key]]
      if (!is.null(cached_theta) && identical(theta, cached_theta)) {
        return(problem$.cache[[value_key]])
      }
    }

    result <- compute_fn(theta)

    if (isTRUE(problem$cache_derivatives)) {
      problem$.cache[[theta_key]] <- theta
      problem$.cache[[value_key]] <- result
    }

    result
  }
}

#' Get score function from problem
#'
#' Returns the score (gradient) function, computing numerically if not provided.
#' If \code{cache_derivatives = TRUE} was set in the problem and score is
#' computed numerically, results are cached using a single-value cache.
#'
#' @param problem An mle_problem object
#' @return Score function that takes a parameter vector and returns the
#'   gradient of the log-likelihood.
#' @examples
#' problem <- mle_problem(
#'   loglike = function(theta) -sum((theta - c(1, 2))^2)
#' )
#' score_fn <- get_score(problem)
#' score_fn(c(0, 0))  # Gradient at (0, 0)
#' @export
get_score <- function(problem) {
  if (!is.null(problem$.score)) {
    problem$.score
  } else {
    make_cached_derivative(
      problem,
      function(theta) {
        .numerical_score(.bounded_loglike(problem), theta)
      },
      "score"
    )
  }
}

# Gradient of `ll`, a log-likelihood that is NA outside the support, by numDeriv.
# Its step for a parameter is 1e-4 times the parameter, or 1e-4 for one near zero.
# That is too long for a very small parameter, or for one that is very large next to
# its standard error. The step is then reduced until the log-likelihood bends by at
# most 0.005 across it, about a tenth of a standard error. Near an edge of the
# support the difference is one-sided.
.numerical_score <- function(ll, theta) {
  ll0 <- ll(theta)
  if (is.na(ll0)) return(rep(NA_real_, length(theta)))
  max_bend <- max(0.005, 1e3 * .Machine$double.eps * abs(ll0))
  bends_little <- function(a, b, c) {
    bend <- abs(a + c - 2 * b) / 2
    !is.na(bend) && bend <= max_bend
  }

  first_step <- unname(1e-4 * abs(theta) + 1e-4 * (abs(theta) < 1.78e-5))
  vapply(seq_along(theta), function(i) {
    along <- function(z) ll(replace(theta, i, theta[i] + z))
    h <- first_step[i]
    for (attempt in 1:50) {
      up <- along(h)
      down <- along(-h)
      if (bends_little(up, ll0, down)) {
        # numDeriv's own step
        if (attempt == 1) {
          return(numDeriv::grad(function(z) ll(replace(theta, i, z)), theta[[i]]))
        }
        return(numDeriv::grad(function(z) along(z * h), 0,
                              method.args = list(eps = 1)) / h)
      }
      for (side in c(1, -1)[is.na(c(down, up)) & !is.na(c(up, down))]) {
        if (bends_little(ll0, along(side * h), along(side * 2 * h))) {
          h <- side * h / 64
          return((4 * along(h) - along(2 * h) - 3 * ll0) / (2 * h))
        }
      }
      h <- h / 4
      if (h < 1e-12 * abs(theta[i])) break
    }
    NA_real_
  }, numeric(1))
}

#' Get Fisher information function from problem
#'
#' Returns the Fisher information matrix function, computing numerically if not
#' provided. If \code{cache_derivatives = TRUE} was set in the problem and
#' Fisher is computed numerically, results are cached using a single-value
#' cache.
#'
#' @param problem An mle_problem object
#' @return Fisher information function that takes a parameter vector and
#'   returns the Fisher information matrix (negative Hessian of log-likelihood).
#' @examples
#' problem <- mle_problem(
#'   loglike = function(theta) -sum((theta - c(1, 2))^2)
#' )
#' fisher_fn <- get_fisher(problem)
#' fisher_fn(c(1, 2))  # Fisher information at the optimum
#' @export
get_fisher <- function(problem) {
  if (!is.null(problem$.fisher)) {
    problem$.fisher
  } else {
    make_cached_derivative(
      problem,
      function(theta) {
        fisher <- .observed_information(problem, theta)
        if (!is.null(fisher)) return(fisher)
        # On the edge of the support, or where the log-likelihood is flat
        tryCatch(-suppressWarnings(numDeriv::hessian(problem$loglike, theta)),
                 error = function(e) matrix(NA_real_, length(theta), length(theta)))
      },
      "fisher"
    )
  }
}

#' Check if object is an mle_problem
#'
#' @param x Object to test
#' @return Logical indicating whether \code{x} is an \code{mle_problem}.
#' @examples
#' problem <- mle_problem(
#'   loglike = function(theta) -sum((theta - c(1, 2))^2)
#' )
#' is_mle_problem(problem)  # TRUE
#' is_mle_problem(list())   # FALSE
#' @export
is_mle_problem <- function(x) {
  inherits(x, "mle_problem")
}

#' Clear derivative cache
#'
#' Clears the cached numerical derivatives (score and Fisher) from an mle_problem.
#' This is useful when you want to force recomputation, for example after
#' modifying data that the log-likelihood depends on.
#'
#' @param problem An mle_problem object
#' @return The problem object (invisibly), modified in place
#' @examples
#' \donttest{
#' loglike <- function(theta) -sum((theta - c(1, 2))^2)
#' problem <- mle_problem(loglike, cache_derivatives = TRUE)
#' # ... run some optimization ...
#' clear_cache(problem)  # Force fresh derivative computation
#' }
#' @export
clear_cache <- function(problem) {
  stopifnot(is_mle_problem(problem))
  rm(list = ls(problem$.cache), envir = problem$.cache)
  invisible(problem)
}

#' Update an mle_problem
#'
#' Create a new problem with some fields updated.
#'
#' @param object An mle_problem
#' @param ... Named arguments to update
#' @return New mle_problem
#' @export
update.mle_problem <- function(object, ...) {
  args <- list(...)
  current <- list(
    loglike = object$loglike,
    score = object$.score,
    fisher = object$.fisher,
    constraint = object$constraint,
    theta_names = object$theta_names,
    n_obs = object$n_obs,
    cache_derivatives = object$cache_derivatives
  )
  current[names(args)] <- args
  do.call(mle_problem, current)
}
