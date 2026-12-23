# Tests for solver factories

test_that("gradient_ascent solves normal MLE", {
  problem <- make_normal_problem()
  solver <- gradient_ascent(max_iter = 200)

  result <- solver(problem, c(0, 1))

  expect_true(is_solver_result(result))
  expect_equal(result$theta.hat[["mu"]], 5, tolerance = 0.5)
  expect_equal(result$theta.hat[["sigma"]], 2, tolerance = 0.5)
})

test_that("newton_raphson solves normal MLE", {
  problem <- make_normal_problem()
  solver <- newton_raphson(max_iter = 50)

  result <- solver(problem, c(4, 1.5))

  expect_true(is_solver_result(result))
  expect_equal(result$theta.hat[["mu"]], 5, tolerance = 0.5)
  expect_equal(result$theta.hat[["sigma"]], 2, tolerance = 0.5)
})

test_that("bfgs solves normal MLE", {
  problem <- make_normal_problem()
  solver <- bfgs(max_iter = 100)

  # BFGS needs reasonable starting point to avoid overshooting
  result <- solver(problem, c(4, 1.5))

  expect_true(is_solver_result(result))
  expect_equal(result$theta.hat[["mu"]], 5, tolerance = 0.5)
  expect_equal(result$theta.hat[["sigma"]], 2, tolerance = 0.5)
})

test_that("nelder_mead solves normal MLE", {
  problem <- make_normal_problem()
  solver <- nelder_mead(max_iter = 500)

  result <- solver(problem, c(0, 1))

  expect_true(is_solver_result(result))
  expect_equal(result$theta.hat[["mu"]], 5, tolerance = 0.5)
  expect_equal(result$theta.hat[["sigma"]], 2, tolerance = 0.5)
})

test_that("grid_search finds reasonable starting point", {
  problem <- make_normal_problem()
  solver <- grid_search(lower = c(0, 0.5), upper = c(10, 4), n = 10)

  result <- solver(problem, c(0, 1))

  expect_true(is_solver_result(result))
  # Grid search won't be exact but should be in ballpark
  expect_true(abs(result$theta.hat[1] - 5) < 3)
  expect_true(abs(result$theta.hat[2] - 2) < 2)
})

test_that("random_search finds reasonable starting point", {
  problem <- make_normal_problem()
  sampler <- uniform_sampler(c(0, 0.5), c(10, 4))
  solver <- random_search(sampler, n = 100)

  result <- solver(problem, c(0, 1))

  expect_true(is_solver_result(result))
})

test_that("optim solvers handle solutions near constraint boundaries", {
  prob <- mle_problem(
    loglike = function(par) -sum(par^2),
    constraint = mle_constraint(
      support = function(par) all(par > 0),
      project = function(par) pmax(par, 1e-10)
    )
  )

  nm_res <- nelder_mead()(prob, c(1e-10, 1e-10))
  expect_true(is_solver_result(nm_res))
  expect_equal(nm_res$theta.hat, c(1e-10, 1e-10), tolerance = 1e-8)

  bfgs_res <- bfgs()(prob, c(1, 1))
  expect_true(is_solver_result(bfgs_res))
  expect_true(is.finite(bfgs_res$loglike))
  expect_true(prob$constraint$support(bfgs_res$theta.hat))
})

test_that("gradient_ascent and newton_raphson reach the maximum and say so", {
  normal <- function(x) {
    mle_problem(
      loglike = function(t) sum(dnorm(x, t[1], t[2], log = TRUE)),
      constraint = mle_constraint(function(t) t[2] > 0,
                                  function(t) c(t[1], max(t[2], 1e-8)))
    )
  }
  normal_mle <- function(x) c(mean(x), sqrt(mean((x - mean(x))^2)))
  near <- qnorm(ppoints(50), 5, 2)
  far <- qnorm(ppoints(50), 5000, 2)

  z <- qnorm(ppoints(60))
  y <- round(exp(3 + 0.5 * z)) + rep(0:2, 20)
  poisson <- mle_problem(function(b) sum(dpois(y, exp(b[1] + b[2] * z), log = TRUE)))

  # The log-likelihood is -Inf below zero, and the maximum is at zero
  edge <- mle_problem(
    loglike = function(t) if (t < 0) -Inf else -(t + 1)^2,
    constraint = mle_constraint(function(t) t >= 0, function(t) max(t, 0))
  )

  cases <- list(
    "newton, regression far from the start" = list(
      newton_raphson(), poisson, c(0, 0), unname(coef(glm(y ~ z, family = "poisson")))),
    "newton, start where the log-likelihood is not concave" = list(
      newton_raphson(), normal(near), c(0, 1), normal_mle(near)),
    "newton, location far from zero" = list(
      newton_raphson(), normal(far), c(0, 1), normal_mle(far)),
    "newton, maximum on the edge of the support" = list(
      newton_raphson(), edge, 2, 0),
    "gradient ascent" = list(
      gradient_ascent(), normal(near), c(4, 1.5), normal_mle(near)),
    "gradient ascent, maximum on the edge of the support" = list(
      gradient_ascent(), edge, 2, 0)
  )
  for (label in names(cases)) {
    case <- cases[[label]]
    fit <- case[[1]](case[[2]], case[[3]])
    expect_equal(fit$theta.hat, case[[4]], tolerance = 1e-6, label = label)
    expect_true(is_converged(fit), label = label)
  }

  # Steps too short to move anywhere are not convergence
  stuck <- gradient_ascent(learning_rate = 1e-12, line_search = FALSE)
  expect_false(is_converged(stuck(normal(near), c(4, 1.5))))
})

test_that("results carry the problem's parameter names and sample size", {
  problem <- make_normal_problem(n = 100)
  fit <- (grid_search(c(0, 0.5), c(10, 4), n = 5) %>>% newton_raphson())(problem, c(0, 1))

  expect_named(coef(fit), c("mu", "sigma"))
  expect_equal(rownames(confint(fit)), c("mu", "sigma"))
  expect_equal(BIC(fit), 2 * log(100) - 2 * problem$loglike(coef(fit)))

  unnamed <- update(problem, theta_names = NULL)
  expect_null(names(grid_search(c(0, 0.5), c(10, 4), n = 5)(unnamed, c(0, 1))$theta.hat))
})

test_that("optim solvers report standard errors that match theory", {
  positive <- mle_constraint(support = function(r) r > 0,
                             project = function(r) max(r, 1e-12))
  unit <- mle_constraint(support = function(p) p > 0 && p < 1,
                         project = function(p) min(max(p, 1e-8), 1 - 1e-8))
  near_bound <- qnorm(ppoints(200), 5.2, 1)
  far <- qlogis(ppoints(300), 1000, 1)
  slow <- qexp(ppoints(100), 5e-4)

  binomial <- mle_problem(function(p) 190 * log(p) + 10 * log(1 - p),
                          constraint = unit)
  cases <- list(
    "estimate close to a box bound" = list(
      solver = lbfgsb(lower = 5), start = 6, se = 1 / sqrt(200),
      problem = mle_problem(function(m) sum(dnorm(near_bound, m, 1, log = TRUE)))),
    "estimate close to the edge of the support, bfgs" = list(
      solver = bfgs(), start = 0.8, se = sqrt(0.95 * 0.05 / 200),
      problem = binomial),
    "estimate close to the edge of the support, nelder_mead" = list(
      solver = nelder_mead(), start = 0.8, se = sqrt(0.95 * 0.05 / 200),
      problem = binomial),
    "location far from zero" = list(
      solver = bfgs(), start = 999, se = 1 / sqrt(sum(2 * dlogis(far, 1000))),
      problem = mle_problem(function(m) sum(dlogis(far, m, 1, log = TRUE)))),
    "location far from zero, gradient_ascent" = list(
      solver = gradient_ascent(), start = 999.5,
      se = 1 / sqrt(sum(2 * dlogis(far, 1000))),
      problem = mle_problem(function(m) sum(dlogis(far, m, 1, log = TRUE)))),
    "location far from zero, newton_raphson" = list(
      solver = newton_raphson(), start = 999.5,
      se = 1 / sqrt(sum(2 * dlogis(far, 1000))),
      problem = mle_problem(function(m) sum(dlogis(far, m, 1, log = TRUE)))),
    "very small rate with a bound just above zero" = list(
      solver = lbfgsb(lower = 1e-12), start = 2e-5,
      se = 1 / (mean(slow) * 100 * sqrt(100)),
      problem = mle_problem(function(r) sum(dexp(100 * slow, r, log = TRUE)))),
    "rate smaller than optim's finite-difference step" = list(
      solver = nelder_mead(tol = 1e-14), start = 6e-4,
      se = 1 / (mean(slow) * sqrt(100)),
      problem = mle_problem(function(r) sum(dexp(slow, r, log = TRUE)),
                            constraint = positive))
  )

  for (case in names(cases)) {
    with(cases[[case]], {
      # optim() warns that Nelder-Mead is unreliable in one dimension
      fit <- suppressWarnings(solver(problem, start))
      expect_equal(as.numeric(algebraic.mle::se(fit)), se, tolerance = 0.01,
                   label = case)
    })
  }
})

test_that("lbfgsb copes with a search that touches a bound", {
  x <- qexp(ppoints(50), 0.5)
  problem <- mle_problem(function(rate) sum(dexp(x, rate, log = TRUE)))
  for (start in c(0.01, 1, 5, 50)) {
    fit <- lbfgsb(lower = 1e-10)(problem, start)
    expect_equal(as.numeric(coef(fit)), 1 / mean(x), tolerance = 1e-4,
                 label = paste("rate from start", start))
  }
})
