# Fisher Scoring Solver

Newton-Raphson run with the information matrix that you supply as
`fisher` in
[`mle_problem`](https://queelius.github.io/compositional.mle/reference/mle_problem.md).
This is Fisher scoring if that function returns the expected
information. Without a `fisher` function it is Newton's method.

## Usage

``` r
fisher_scoring(...)
```

## Arguments

- ...:

  Arguments passed to
  [`newton_raphson`](https://queelius.github.io/compositional.mle/reference/newton_raphson.md)

## Value

A solver function with signature (problem, theta0, trace) -\> mle_result

## Details

The package cannot work out expected information for you. If the problem
has no `fisher` function, the observed information is computed
numerically, and this solver does exactly what
[`newton_raphson`](https://queelius.github.io/compositional.mle/reference/newton_raphson.md)
does, under the name `fisher_scoring`. The same holds for a problem made
from a `likelihood_model`, whose `fisher` function is the observed
information.

The expected and observed information agree for exponential families in
their natural parameters. For other models they differ. Scoring can then
be steadier far from the optimum, because the expected information is
never negative.

## Examples

``` r
# \donttest{
set.seed(42)
x <- rcauchy(50, location = 3)
# The expected information about a Cauchy location is n / 2
problem <- mle_problem(
  loglike = function(theta) sum(dcauchy(x, theta, log = TRUE)),
  fisher = function(theta) matrix(length(x) / 2)
)
result <- fisher_scoring()(problem, median(x))
# }
```
