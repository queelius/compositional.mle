test_that("plot.solver_result works with trace data", {
  problem <- mle_problem(
    loglike = function(theta) -sum((theta - c(3, 2))^2),
    score = function(theta) -2 * (theta - c(3, 2))
  )

  # Solve with tracing
  trace_cfg <- mle_trace(values = TRUE, gradients = TRUE, path = TRUE)
  result <- gradient_ascent(max_iter = 20)(problem, c(0, 0), trace = trace_cfg)

  # Should not error when plotting
  expect_silent({
    pdf(NULL)  # Null device to suppress actual plotting
    on.exit(dev.off())
    plot(result)
  })

  # Check trace data is returned invisibly
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  trace_out <- plot(result)
  expect_s3_class(trace_out, "mle_trace_data")
})

test_that("plot.solver_result warns when no trace data", {
  problem <- mle_problem(
    loglike = function(theta) -sum((theta - c(3, 2))^2)
  )

  # Solve WITHOUT tracing
  result <- gradient_ascent(max_iter = 10)(problem, c(0, 0))

  # Should warn
  expect_warning(plot(result), "No trace data")
})

test_that("optimization_path extracts trace as data frame", {
  problem <- mle_problem(
    loglike = function(theta) -sum((theta - c(3, 2))^2),
    score = function(theta) -2 * (theta - c(3, 2))
  )

  # Solve with full tracing
  trace_cfg <- mle_trace(values = TRUE, gradients = TRUE, path = TRUE, timing = TRUE)
  result <- gradient_ascent(max_iter = 15)(problem, c(0, 0), trace = trace_cfg)

  # Extract path
  path_df <- optimization_path(result)

  # Should be a data frame
  expect_s3_class(path_df, "data.frame")

  # Should have expected columns
  expect_true("iteration" %in% names(path_df))
  expect_true("loglike" %in% names(path_df))
  expect_true("grad_norm" %in% names(path_df))
  expect_true("time" %in% names(path_df))
  expect_true("theta_1" %in% names(path_df))
  expect_true("theta_2" %in% names(path_df))

  # Should have reasonable values
  expect_true(nrow(path_df) > 0)
  expect_true(all(path_df$iteration == seq_len(nrow(path_df))))

  # Log-likelihood should generally increase
  expect_true(path_df$loglike[nrow(path_df)] > path_df$loglike[1])
})

test_that("optimization_path warns when no trace data", {
  problem <- mle_problem(
    loglike = function(theta) -sum((theta - c(3, 2))^2)
  )

  # Solve WITHOUT tracing
  result <- gradient_ascent(max_iter = 10)(problem, c(0, 0))

  # Should warn and return NULL
  expect_warning(path <- optimization_path(result), "No trace data")
  expect_null(path)
})

test_that("plot.mle_trace_data works directly", {
  problem <- mle_problem(
    loglike = function(theta) -sum((theta - c(3, 2))^2),
    score = function(theta) -2 * (theta - c(3, 2))
  )

  # Solve with tracing
  trace_cfg <- mle_trace(values = TRUE, path = TRUE)
  result <- gradient_ascent(max_iter = 20)(problem, c(0, 0), trace = trace_cfg)

  # Should be able to plot trace_data directly
  expect_silent({
    pdf(NULL)
    on.exit(dev.off())
    plot(result$solver_info$trace_data)
  })
})

test_that("optimization_path works on trace_data directly", {
  problem <- mle_problem(
    loglike = function(theta) -sum((theta - c(3, 2))^2)
  )

  # Solve with tracing
  trace_cfg <- mle_trace(values = TRUE, path = TRUE)
  result <- gradient_ascent(max_iter = 15)(problem, c(0, 0), trace = trace_cfg)

  # Should work on trace_data directly
  path_df <- optimization_path(result$solver_info$trace_data)

  expect_s3_class(path_df, "data.frame")
  expect_true(nrow(path_df) > 0)
})

test_that("a chain records no gradient norm for stages without gradients", {
  set.seed(1)
  problem <- mle_problem(function(theta) -sum((theta - c(3, 2))^2))
  strategy <- sim_anneal(max_iter = 51) %>>% gradient_ascent(max_iter = 5)
  fit <- strategy(problem, c(20, 0),
                  mle_trace(values = TRUE, path = TRUE, gradients = TRUE))
  path <- optimization_path(fit)

  expect_true(all(is.na(path$grad_norm[1:51])))
  refined <- as.matrix(path[-(1:51), c("theta_1", "theta_2")])
  expect_equal(path$grad_norm[-(1:51)],
               unname(apply(refined, 1, function(t) 2 * sqrt(sum((t - c(3, 2))^2)))),
               tolerance = 1e-6)
  expect_output(print(fit$solver_info$trace_data), "Gradient norm: [0-9]")

  pdf(NULL)
  on.exit(dev.off())
  expect_no_error(plot(fit))
})

test_that("optimization_path keeps the iteration numbers with every > 1", {
  problem <- mle_problem(loglike = function(theta) -sum((theta - c(3, 2))^4))
  trace <- mle_trace(values = TRUE, path = TRUE, every = 2)
  solver <- gradient_ascent(max_iter = 5, tol = 1e-12)

  result <- solver(problem, c(0, 0), trace = trace)
  expect_equal(optimization_path(result)$iteration, c(2, 4))

  # A second stage goes on counting after the 5 iterations of the first
  result <- (solver %>>% solver)(problem, c(0, 0), trace = trace)
  expect_equal(optimization_path(result)$iteration, c(2, 4, 7, 9))
})
