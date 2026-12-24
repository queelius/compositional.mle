# TRUE if `theta` passes the checks for a local maximum that `?is_converged`
# describes. Every local solver sets `converged` with this function, so the flag
# means the same everywhere and does not depend on the units of the parameters.
#
# It looks at the log-likelihood only, not at a score or information function that
# the user supplied, nor at how the solver came to stop. `lower` and `upper` are
# the extra bounds of lbfgsb(). `info` saves work if the caller has it already.
.at_maximum <- function(problem, theta, max_gain, lower = -Inf, upper = Inf,
                        info = .observed_information(problem, theta, lower, upper)) {
  ll <- .bounded_loglike(problem, lower, upper)
  ll0 <- ll(theta)
  if (is.na(ll0)) return(FALSE)
  # Rounding hides anything smaller
  max_gain <- max(max_gain, 100 * .Machine$double.eps * abs(ll0))

  free <- rep(TRUE, length(theta))
  if (is.null(info)) {
    # Some parameter is on an edge or does not matter at all. Check it by itself,
    # and measure the information about the others.
    free <- vapply(seq_along(theta), function(i) {
      !is.null(numerical_fim(function(z) ll(replace(theta, i, z)), theta[i]))
    }, logical(1))
    for (i in which(!free)) {
      if (!.held_at_edge(ll, theta, i, ll0, max_gain)) return(FALSE)
    }
    if (.rises_along_pair(ll, theta, which(!free), ll0, max_gain)) return(FALSE)
    if (!any(free)) return(TRUE)
    info <- numerical_fim(function(z) ll(replace(theta, free, z)), theta[free])
    if (is.null(info)) return(FALSE)
  }

  # Principal axes of the information, in units in which it has unit diagonal
  s <- sqrt(abs(diag(info)))
  s[s == 0] <- 1
  axes <- eigen(info / outer(s, s), symmetric = TRUE)
  for (k in seq_along(s)) {
    direction <- replace(numeric(length(theta)), free, axes$vectors[, k] / s)
    along <- function(t) ll(theta + t * direction)
    curvature <- axes$values[k]
    risen <- if (curvature > 1e-6) {
      # Half the squared slope over the curvature: what a Newton step would gain
      !isTRUE(.slope(along, 0.1 / max(1, sqrt(curvature)))^2 / (2 * curvature) <=
                max_gain)
    } else {
      # Flat, or curved upwards. Walking along it tells a saddle point, where the
      # log-likelihood rises, from a parameter that the data cannot identify.
      .walk(along, ll0, max_gain, 1e-3)$change > 0 ||
        .walk(function(t) along(-t), ll0, max_gain, 1e-3)$change > 0
    }
    if (risen) return(FALSE)
  }
  TRUE
}

# The log-likelihood where it may be evaluated and is finite, NA elsewhere
.bounded_loglike <- function(problem, lower = -Inf, upper = Inf) {
  function(theta) {
    if (!all(theta >= lower & theta <= upper) ||
        !isTRUE(problem$constraint$support(theta))) return(NA_real_)
    value <- tryCatch(suppressWarnings(problem$loglike(theta)),
                      error = function(e) NA_real_)
    if (isTRUE(is.finite(value))) as.vector(value) else NA_real_
  }
}

# Minus the numerical Hessian of the log-likelihood, or NULL if it cannot be found
.observed_information <- function(problem, theta, lower = -Inf, upper = Inf) {
  numerical_fim(.bounded_loglike(problem, lower, upper), theta)
}

# Derivative at 0 by central differences, NA if there is no room on both sides
.slope <- function(f, h) {
  central <- function(h) (f(h) - f(-h)) / (2 * h)
  for (shrink in c(1, 1 / 4, 1 / 16)) {
    slope <- (4 * central(h * shrink / 2) - central(h * shrink)) / 3
    if (is.finite(slope)) return(slope)
  }
  NA_real_
}

# Walk away from 0 with growing steps until `f` changes by more than `max_change`.
# If `f` ends (is NA) first, look closely before the end. Returns that change, 0 if
# there is none, and `end`, the shortest step found that is too long for `f`.
.walk <- function(f, f0, max_change, start) {
  inside <- 0
  end <- Inf
  h <- start
  for (attempt in 1:200) {
    change <- f(h) - f0
    if (is.na(change)) {
      end <- h
    } else if (abs(change) > max_change) {
      return(list(change = change, end = end))
    } else {
      inside <- h
    }
    h <- if (is.infinite(end)) 4 * h else (inside + end) / 2
    if (!is.finite(h) || h == inside || h == end) break
  }
  list(change = 0, end = end)
}

# Two parameters can each do nothing alone and still raise the log-likelihood
# together: the factors of a product do, when both are 0. TRUE if some pair of the
# parameters `flat` does.
.rises_along_pair <- function(ll, theta, flat, ll0, max_gain) {
  size <- ifelse(theta == 0, 1, abs(theta))
  for (i in flat) {
    for (j in flat[flat > i]) {
      for (side_i in c(-1, 1)) {
        for (side_j in c(-1, 1)) {
          by <- replace(numeric(length(theta)), c(i, j), c(side_i, side_j) * size[c(i, j)])
          if (.walk(function(h) ll(theta + h * by), ll0, max_gain, 1e-12)$change > 0) {
            return(TRUE)
          }
        }
      }
    }
  }
  FALSE
}

# For a parameter without measurable curvature: TRUE if the log-likelihood does not
# rise when this parameter alone moves either way. That is enough on the edge of a
# box, but not on an edge that depends on several parameters, such as a limit on
# their sum. There the log-likelihood could still rise along the edge, so FALSE.
.held_at_edge <- function(ll, theta, i, ll0, max_gain) {
  size <- ifelse(theta == 0, 1, abs(theta))
  move <- function(x, j, by) replace(x, j, x[j] + by)
  for (side in c(-1, 1)) {
    walk <- .walk(function(h) ll(move(theta, i, side * h)), ll0, max_gain,
                  1e-12 * size[i])
    if (walk$change > 0) return(FALSE)
    if (is.finite(walk$end)) {
      beyond <- move(theta, i, side * walk$end)
      for (j in seq_along(theta)[-i]) {
        for (by in size[j] * c(-1, 1) %o% 10^-c(2, 4, 6, 8)) {
          if (!is.na(ll(move(beyond, j, by)))) return(FALSE)
        }
      }
    }
  }
  TRUE
}
