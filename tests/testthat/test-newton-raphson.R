## Tests for Newton-Raphson solver

test_that("newton_raphson works on simple quadratic problem", {
  problem <- mle_problem(
    loglike = function(theta) -(theta[1]^2 + theta[2]^2),
    score = function(theta) -2 * theta,
    fisher = function(theta) matrix(c(2, 0, 0, 2), nrow = 2)
  )

  solver <- newton_raphson(max_iter = 50, line_search = TRUE)
  result <- solver(problem, c(2, 2))

  expect_s3_class(result, "solver_result")
  expect_true(abs(result$theta.hat[1]) < 0.1)
  expect_true(abs(result$theta.hat[2]) < 0.1)
})

test_that("newton_raphson respects max_iter", {
  problem <- mle_problem(
    loglike = function(theta) -(theta[1]^2 + theta[2]^2),
    score = function(theta) -2 * theta,
    fisher = function(theta) matrix(c(0.001, 0, 0, 0.001), nrow = 2)  # Very small FIM
  )

  solver <- newton_raphson(max_iter = 3)
  result <- solver(problem, c(100, 100))

  expect_equal(result$solver_info$iterations, 3L)
})

test_that("newton_raphson works with constrained optimization", {
  constraint <- mle_constraint(
    support = function(theta) all(theta > 0),
    project = function(theta) pmax(theta, 0.01)
  )

  problem <- mle_problem(
    loglike = function(theta) -(theta[1]^2 + theta[2]^2),
    score = function(theta) -2 * theta,
    fisher = function(theta) matrix(c(2, 0, 0, 2), nrow = 2),
    constraint = constraint
  )

  solver <- newton_raphson(max_iter = 50, line_search = TRUE)
  result <- solver(problem, c(2, 2))

  expect_true(all(result$theta.hat > 0))
})

test_that("newton_raphson works on 1D problems", {
  problem <- mle_problem(
    loglike = function(theta) -(theta - 5)^2,
    score = function(theta) -2 * (theta - 5),
    fisher = function(theta) matrix(2, nrow = 1)
  )

  solver <- newton_raphson(max_iter = 50, line_search = TRUE)
  result <- solver(problem, 0)

  expect_true(abs(result$theta.hat - 5) < 0.5)
})

test_that("newton_raphson without line_search", {
  problem <- mle_problem(
    loglike = function(theta) -(theta[1]^2 + theta[2]^2),
    score = function(theta) -2 * theta,
    fisher = function(theta) matrix(c(2, 0, 0, 2), nrow = 2)
  )

  solver <- newton_raphson(max_iter = 50, line_search = FALSE)
  result <- solver(problem, c(1, 1))

  # Should still converge on this well-behaved problem
  expect_true(abs(result$theta.hat[1]) < 0.1)
  expect_true(abs(result$theta.hat[2]) < 0.1)
})

test_that("fisher_scoring works on normal MLE", {
  problem <- make_normal_problem(seed = 123, fisher = TRUE)

  solver <- fisher_scoring(max_iter = 50)
  result <- solver(problem, c(0, 1))

  # fisher_scoring now reports its own name
  expect_equal(result$solver_info$name, "fisher_scoring")
  expect_true(abs(result$theta.hat[1] - 5) < 0.5)
  expect_true(abs(result$theta.hat[2] - 2) < 0.5)
})

test_that("newton_raphson takes the full Newton step", {
  # One Newton step solves a quadratic exactly, however far the start is
  problem <- mle_problem(
    loglike = function(theta) -sum((theta - c(300, 400))^2) / 2,
    score = function(theta) c(300, 400) - theta,
    fisher = function(theta) diag(2)
  )

  result <- newton_raphson()(problem, c(0, 0))

  expect_equal(unname(result$theta.hat), c(300, 400))
  expect_true(result$converged)
})

test_that("newton_raphson recovers when the full step leaves the support", {
  # The full step from 30 is negative. The exponential MLE is 1 / mean(x)
  x <- c(0.5, 1.2, 0.3, 2.0, 0.9)
  problem <- mle_problem(
    loglike = function(rate) sum(dexp(x, rate, log = TRUE)),
    constraint = mle_constraint(
      support = function(rate) rate > 0,
      project = function(rate) max(rate, 1e-8)
    )
  )

  result <- newton_raphson()(problem, 30)

  expect_equal(unname(result$theta.hat), 1 / mean(x), tolerance = 1e-6)
})
