# The MLE Ecosystem

## Introduction

`compositional.mle` is part of an ecosystem of R packages that share a
single design principle from *Structure and Interpretation of Computer
Programs* (SICP): **closure**. The result of combining things is itself
the same kind of thing, ready to be combined again.

This principle appears at three levels:

| Level         | Package             | Closure property                         |
|---------------|---------------------|------------------------------------------|
| **Solvers**   | `compositional.mle` | Composing solvers yields a solver        |
| **Estimates** | `algebraic.mle`     | Combining MLEs yields an MLE             |
| **Tests**     | `hypothesize`       | Combining hypothesis tests yields a test |

This vignette walks through that story. All packages referenced below
are available on CRAN.

## Composing Solvers

The core idea of `compositional.mle` is that solvers are first-class
functions that compose via operators:

- `%>>%` (sequential chaining): pipe the result of one solver into the
  next
- `%|%` (racing): run several solvers, keep the best
- [`with_restarts()`](https://queelius.github.io/compositional.mle/reference/with_restarts.md):
  retry a solver from multiple starting points

Because each operator returns a solver, you can compose freely:

``` r

library(compositional.mle)
#> Loading required package: algebraic.mle

# Generate data
set.seed(42)
y <- rnorm(200, mean = 5, sd = 2)

# Define the log-likelihood (derivatives are numerical by default)
ll <- function(theta) {
  if (theta[2] <= 0) return(-Inf)
  sum(dnorm(y, mean = theta[1], sd = theta[2], log = TRUE))
}

problem <- mle_problem(
  loglike = ll,
  constraint = mle_constraint(
    support = function(theta) theta[2] > 0,
    project = function(theta) c(theta[1], max(theta[2], 1e-8))
  ),
  theta_names = c("mu", "sigma"),
  n_obs = length(y)
)

# Coarse-to-fine: grid search for a starting region, then L-BFGS-B
strategy <- grid_search(lower = c(0, 0.5), upper = c(10, 5), n = 5) %>>%
  lbfgsb(lower = c(-Inf, 1e-4), upper = c(Inf, Inf))

result <- strategy(problem, theta0 = c(0, 1))
result
#> Maximum likelihood estimator of type solver_result is normally distributed.
#> The estimates of the parameters are given by:
#>       mu    sigma 
#> 4.945031 1.944291 
#> The standard error is  0.1374822 0.09721457 .
#> The asymptotic 95% confidence interval of the parameters are given by:
#>           2.5%    97.5%
#> mu    4.675571 5.214491
#> sigma 1.753754 2.134828
#> The MSE of the individual components in a multivariate estimator is:
#>              [,1]         [,2]
#> [1,] 1.890134e-02 2.491737e-11
#> [2,] 2.491737e-11 9.450672e-03
#> The log-likelihood is  -416.7672 .
#> The AIC is  837.5344 .
is_converged(result)
#> [1] TRUE
```

You can race different approaches and let the best log-likelihood win:

``` r

racer <- bfgs() %|% nelder_mead() %|% gradient_ascent()
result_race <- racer(problem, theta0 = c(0, 1))
coef(result_race)
#>       mu    sigma 
#> 4.945031 1.944291
```

Or combine restarts with chaining:

``` r

robust <- with_restarts(
  gradient_ascent() %>>% bfgs(),
  n = 10,
  sampler = uniform_sampler(lower = c(-10, 0.1), upper = c(10, 10))
)
result_robust <- robust(problem, theta0 = c(0, 1))
coef(result_robust)
#>       mu    sigma 
#> 4.945031 1.944291
```

See
[`vignette("strategy-design")`](https://queelius.github.io/compositional.mle/articles/strategy-design.md)
for a thorough treatment of solver composition.

## The `mle` Result Object

Every solver returns an `mle` object (defined by `algebraic.mle`). This
is the shared currency of the ecosystem. Any package that produces or
consumes `mle` objects works with every other package.

The `mle` class provides a uniform interface:

``` r

library(algebraic.mle)

# Extract estimates and uncertainty
params(result)       # parameter estimates (theta-hat)
#>       mu    sigma 
#> 4.945031 1.944291
se(result)           # standard errors
#> [1] 0.13748216 0.09721457
vcov(result)         # variance-covariance matrix
#>              [,1]         [,2]
#> [1,] 1.890134e-02 2.491737e-11
#> [2,] 2.491737e-11 9.450672e-03
as.numeric(logLik(result))   # log-likelihood at the MLE
#> [1] -416.7672
confint(result)      # 95% confidence intervals
#>           2.5%    97.5%
#> mu    4.675571 5.214491
#> sigma 1.753754 2.134828
```

The key point: **results have the same interface** whether you used
Newton-Raphson, BFGS, or a composed pipeline. The exception is a grid or
random search on its own. It finds a starting point, not a maximum, so
it has no standard errors.

## Combining Independent MLEs

Suppose three independent labs each estimate the mean of a
Normal$`(\mu, \sigma)`$ population from their own data. Each produces an
`mle` object. `algebraic.mle` provides
[`combine()`](https://queelius.github.io/algebraic.mle/reference/combine.html)
to pool them via **inverse-variance weighting** using Fisher
information:

``` r

# Three independent datasets from the same population
set.seed(123)
y1 <- rnorm(50,  mean = 10, sd = 3)
y2 <- rnorm(100, mean = 10, sd = 3)
y3 <- rnorm(75,  mean = 10, sd = 3)

# Fit each independently
make_problem <- function(data) {
  mle_problem(
    loglike = function(theta) {
      sum(dnorm(data, mean = theta[1], sd = theta[2], log = TRUE))
    },
    theta_names = c("mu", "sigma"),
    n_obs = length(data)
  )
}

solver <- lbfgsb(lower = c(-Inf, 1e-4), upper = c(Inf, Inf))

fit1 <- solver(make_problem(y1), theta0 = c(0, 1))
fit2 <- solver(make_problem(y2), theta0 = c(0, 1))
fit3 <- solver(make_problem(y3), theta0 = c(0, 1))

# Combine: inverse-variance weighting via Fisher information
combined <- combine(fit1, fit2, fit3)
```

``` r

# Individual SEs vs combined
data.frame(
  Source   = c("Lab 1 (n=50)", "Lab 2 (n=100)", "Lab 3 (n=75)", "Combined"),
  Estimate = c(params(fit1)[1], params(fit2)[1],
               params(fit3)[1], params(combined)[1]),
  SE       = c(se(fit1)[1], se(fit2)[1], se(fit3)[1], se(combined)[1])
)
#>          Source  Estimate        SE
#> 1  Lab 1 (n=50) 10.103203 0.3888676
#> 2 Lab 2 (n=100)  9.838761 0.2879659
#> 3  Lab 3 (n=75) 10.185099 0.3235013
#> 4      Combined 10.017952 0.1882190
```

The combined estimate has a smaller standard error than any individual
estimate. This is the power of information pooling. And because
[`combine()`](https://queelius.github.io/algebraic.mle/reference/combine.html)
returns an `mle` object, you can pass it to any function that accepts
MLEs: [`confint()`](https://rdrr.io/r/stats/confint.html),
[`se()`](https://queelius.github.io/algebraic.mle/reference/se.html),
further combining, or hypothesis testing. **Combining MLEs yields an
MLE** (closure).

## Hypothesis Testing with `hypothesize`

The [`hypothesize`](https://CRAN.R-project.org/package=hypothesize)
package provides composable hypothesis tests. Like solvers and
estimates, **combining tests yields a test**.

### Creating tests from MLE results

[`wald_test()`](https://queelius.github.io/hypothesize/reference/wald_test.html)
tests whether a single parameter equals a hypothesised value.
[`lrt()`](https://queelius.github.io/hypothesize/reference/lrt.html)
compares nested models via the likelihood ratio:

``` r

library(hypothesize)

# Wald test: is mu = 10?
w <- wald_test(estimate = params(combined)[["mu"]],
               se = se(combined)[1],
               null_value = 10)
w
#> Hypothesis test (wald_test)
#> -----------------------------
#> Test statistic: 0.00909744325621388
#> P-value: 0.924012589729605
#> Degrees of freedom: 1
#> Significant at 5% level: FALSE
```

``` r

# Likelihood ratio test: does sigma differ from 3?
# Compare full model (mu, sigma free) vs restricted (mu free, sigma = 3).
# The best mu is the sample mean in both. Both log-likelihoods must keep the
# same constants, so both use dnorm(log = TRUE).
ll_full <- as.numeric(logLik(fit2))  # full model log-likelihood
ll_null <- sum(dnorm(y2, mean = params(fit2)[["mu"]], sd = 3, log = TRUE))

lr <- lrt(null_loglik = ll_null, alt_loglik = ll_full, dof = 1)
lr
#> Hypothesis test (likelihood_ratio_test)
#> -----------------------------
#> Test statistic: 0.32624145877611
#> P-value: 0.567880679920352
#> Degrees of freedom: 1
#> Significant at 5% level: FALSE
```

### Combining independent tests

When you have independent tests (e.g., each lab tests
$`H_0: \mu = 10`$),
[`fisher_combine()`](https://queelius.github.io/hypothesize/reference/fisher_combine.html)
merges them using Fisher’s method:

``` r

# Each lab tests H0: mu = 10
w1 <- wald_test(params(fit1)[["mu"]], se(fit1)[1], null_value = 10)
w2 <- wald_test(params(fit2)[["mu"]], se(fit2)[1], null_value = 10)
w3 <- wald_test(params(fit3)[["mu"]], se(fit3)[1], null_value = 10)

# Combine independent tests
combined_test <- fisher_combine(w1, w2, w3)
combined_test
#> Hypothesis test (fisher_combined_test)
#> -----------------------------
#> Test statistic: 2.70865427823108
#> P-value: 0.844424026232523
#> Degrees of freedom: 6
#> Significant at 5% level: FALSE
```

``` r

# Multiple testing correction
adjusted <- adjust_pval(list(w1, w2, w3), method = "BH")
sapply(adjusted, pval)
#> [1] 0.7907059 0.7907059 0.7907059
```

The combined test is itself a `hypothesis_test` object. You can extract
[`pval()`](https://queelius.github.io/hypothesize/reference/pval.html),
check
[`is_significant_at()`](https://queelius.github.io/hypothesize/reference/is_significant_at.html),
or combine it further. This is the closure property at work.

### The testing interface

All `hypothesis_test` objects share a uniform interface, mirroring how
all `mle` objects share
[`params()`](https://queelius.github.io/algebraic.dist/reference/params.html)
/ [`se()`](https://queelius.github.io/algebraic.mle/reference/se.html):

``` r

pval(w)                    # extract p-value
#> [1] 0.9240126
test_stat(w)               # extract test statistic
#> [1] 0.009097443
dof(w)                     # degrees of freedom
#> [1] 1
is_significant_at(w, 0.05) # check significance at alpha = 0.05
#> [1] FALSE
confint(w)                 # confidence interval (for Wald tests)
#>    lower    upper 
#>  9.64905 10.38685
```

## Automatic Differentiation

Derivatives are pluggable in
[`mle_problem()`](https://queelius.github.io/compositional.mle/reference/mle_problem.md).
The solver never knows (or cares) where they come from:

``` r

# Strategy 1: numerical (default), zero effort
p1 <- mle_problem(loglike = ll)

# Strategy 2: hand-coded analytic derivatives
p2 <- mle_problem(
  loglike = ll,
  score = function(theta) {
    mu <- theta[1]; sigma <- theta[2]; n <- length(y)
    c(sum(y - mu) / sigma^2,
      -n / sigma + sum((y - mu)^2) / sigma^3)
  },
  fisher = function(theta) {
    n <- length(y); sigma <- theta[2]
    matrix(c(n / sigma^2, 0, 0, 2 * n / sigma^2), 2, 2)
  }
)

# Strategy 3: automatic differentiation
# Any AD package that provides score(f, theta) and hessian(f, theta)
# can be plugged in here, e.g.:
# p3 <- mle_problem(
#   loglike = ll,
#   score   = function(theta) ad_pkg::score(ll, theta),
#   fisher  = function(theta) ad_pkg::hessian(ll, theta)
# )
```

Each strategy has trade-offs:

| Approach | Accuracy | Effort | Speed |
|----|----|----|----|
| Numerical (default) | Approximate, by finite differences | None | Slow (extra evaluations) |
| Hand-coded analytic | Exact | High (error-prone) | Fast |
| Automatic differentiation (AD package) | Exact (machine precision) | Low | Moderate |

The general recommendation: **start with the default** (no explicit
derivatives) during model development, then **switch to an AD package**
or hand-coded derivatives when you need accuracy or performance. For
derivative-free problems, use
[`nelder_mead()`](https://queelius.github.io/compositional.mle/reference/nelder_mead.md).

| Situation | Recommended | Reason |
|----|----|----|
| Quick prototyping | Numerical (default) | Zero effort, just write the log-likelihood |
| Production / accuracy-critical | AD package or hand-coded | Exact derivatives |
| Complex models (mixtures, hierarchical) | AD package | Hand-coding is error-prone and tedious |
| Non-differentiable objective | [`nelder_mead()`](https://queelius.github.io/compositional.mle/reference/nelder_mead.md) | Derivative-free simplex method |

## The `likelihood.model` Bridge

The
[`likelihood.model`](https://CRAN.R-project.org/package=likelihood.model)
package provides a Fisherian likelihood framework with generics
(`loglik`, `score`, `hess_loglik`, `fim`) and contribution-based models
for heterogeneous observation types.

`compositional.mle` provides a bridge: pass a `likelihood_model` object
and your data directly to
[`mle_problem()`](https://queelius.github.io/compositional.mle/reference/mle_problem.md),
and it will auto-extract the loglik, score, and Fisher information
functions:

``` r

# Exponential lifetimes, right-censored at 4
set.seed(1)
lifetime <- rexp(80, rate = 0.4)
censored <- data.frame(
  t = pmin(lifetime, 4),
  status = ifelse(lifetime <= 4, "exact", "right")
)
model <- likelihood.model::exponential_lifetime("t", censor_col = "status")

# Solve with any strategy
exp_problem <- mle_problem(model, data = censored)
exp_fit <- newton_raphson()(exp_problem, theta0 = 1)
coef(exp_fit)
#>    lambda 
#> 0.3841626

# The closed form: failures divided by total time
sum(censored$status == "exact") / sum(censored$t)
#> [1] 0.3841626
```

This means any model in the `likelihood.model` ecosystem can immediately
be optimized with the full suite of `compositional.mle` strategies, with
no glue code required.

## The Ecosystem at a Glance

The packages form a pipeline: **define** a model, **solve** for the MLE,
**combine** estimates, and **test** hypotheses, with closure at every
level.

| Package | Purpose |
|----|----|
| [`algebraic.mle`](https://CRAN.R-project.org/package=algebraic.mle) | MLE algebra: [`params()`](https://queelius.github.io/algebraic.dist/reference/params.html), [`se()`](https://queelius.github.io/algebraic.mle/reference/se.html), [`confint()`](https://rdrr.io/r/stats/confint.html), [`combine()`](https://queelius.github.io/algebraic.mle/reference/combine.html) |
| [`algebraic.dist`](https://CRAN.R-project.org/package=algebraic.dist) | Distribution algebra: convolution, mixture, truncation |
| [`compositional.mle`](https://CRAN.R-project.org/package=compositional.mle) | Solver composition: `%>>%`, `%|%`, [`with_restarts()`](https://queelius.github.io/compositional.mle/reference/with_restarts.md) |
| [`hypothesize`](https://CRAN.R-project.org/package=hypothesize) | Test composition: [`wald_test()`](https://queelius.github.io/hypothesize/reference/wald_test.html), [`lrt()`](https://queelius.github.io/hypothesize/reference/lrt.html), [`fisher_combine()`](https://queelius.github.io/hypothesize/reference/fisher_combine.html) |
| [`flexhaz`](https://CRAN.R-project.org/package=flexhaz) | Distributions via arbitrary hazard functions |
| [`likelihood.model`](https://CRAN.R-project.org/package=likelihood.model) | Fisherian likelihood framework; bridge via `mle_problem(model, data)` |

The typical workflow:

1.  **Define** your model as a log-likelihood and pass it to
    [`mle_problem()`](https://queelius.github.io/compositional.mle/reference/mle_problem.md)
2.  **Solve** with a composed solver strategy from `compositional.mle`
    to get an `mle` object
3.  **Combine** independent estimates with
    [`combine()`](https://queelius.github.io/algebraic.mle/reference/combine.html)
    from `algebraic.mle` to get a (better) `mle` object
4.  **Test** hypotheses with `hypothesize` to get a `hypothesis_test`
    object
5.  **Combine** tests with
    [`fisher_combine()`](https://queelius.github.io/hypothesize/reference/fisher_combine.html)
    to get a (stronger) `hypothesis_test` object

At every step, the result is the same type as the input. That is the
SICP closure property, and it is what makes the ecosystem composable.
