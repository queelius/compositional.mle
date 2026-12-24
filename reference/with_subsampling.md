# Create stochastic log-likelihood with subsampling (experimental)

Transforms a log-likelihood function to use only a random subsample of
observations. Every call draws a new subsample.

## Usage

``` r
with_subsampling(loglike, data, subsample_size, replace = FALSE)
```

## Arguments

- loglike:

  Base log-likelihood function. Should accept theta and data.

- data:

  Observations (vector, matrix, or data.frame)

- subsample_size:

  Number of observations to sample per evaluation

- replace:

  Sample with replacement (logical, default: FALSE)

## Value

Transformed log-likelihood function

## Experimental

This function is experimental, and it is known not to work with the
solvers in this package. Do not pass the result to
[`mle_problem`](https://queelius.github.io/compositional.mle/reference/mle_problem.md).
A line search compares log-likelihoods at different parameters, and
numerical derivatives are computed from such differences. With a new
subsample at every call, those differences mostly measure the change of
subsample, and the estimates are noise.

The value is the log-likelihood of the subsample. Multiply it by the
number of observations over `subsample_size` to estimate the full
log-likelihood.

## Examples

``` r
# \donttest{
# Original likelihood uses all data
data <- rnorm(10000, mean = 5, sd = 2)

loglike <- function(theta, obs = data) {
  sum(dnorm(obs, mean = theta[1], sd = theta[2], log = TRUE))
}

# Stochastic version uses random subsample
loglike_stoch <- with_subsampling(
  loglike,
  data = data,
  subsample_size = 100
)

# Each call uses different random subsample
loglike_stoch(c(5, 2))
#> [1] -196.4806
loglike_stoch(c(5, 2))  # Different value
#> [1] -214.4539
# }
```
