# Check if solver converged

Check if solver converged

## Usage

``` r
is_converged(x, ...)
```

## Arguments

- x:

  An mle result object

- ...:

  Additional arguments (unused)

## Value

Logical indicating convergence

## Local solvers

For `gradient_ascent`, `newton_raphson`, `fisher_scoring`,
`coordinate_ascent`, `bfgs`, `lbfgsb` and `nelder_mead`, `TRUE` means
that the estimate passed the same numerical checks for a local maximum
of the log-likelihood:

- It is inside the support of the problem or on its edge. For `lbfgsb`
  the same goes for `lower` and `upper`.

- The information matrix can be computed at the estimate, and a Newton
  step is predicted to raise the log-likelihood by no more than the
  limit below.

- Where the log-likelihood is flat or curves upwards in some direction,
  it does not rise by more than the limit when followed that way. A
  saddle point or a minimum fails here. A parameter that the data cannot
  identify does not. See
  [`mle_numerical`](https://queelius.github.io/algebraic.mle/reference/mle_numerical.html)
  for its standard error.

- A parameter on the edge of the support, or one that the log-likelihood
  does not depend on, is left out of the information matrix. Instead,
  the log-likelihood must not rise by more than the limit when this
  parameter alone is moved, or two such parameters together. This finds
  the saddle point where both factors of a product are 0, but not one
  that needs three parameters to move at once.

The limit is `tol` for `gradient_ascent`, `newton_raphson` and
`fisher_scoring`. For the others it is 0.005, which puts the estimates
within about a tenth of a standard error of the maximum. They must also
have stopped by their own rule, not at the iteration limit. Differences
that rounding error could cause are ignored. The checks use only the
log-likelihood, not a score or information function that you supplied.

`TRUE` does not mean that the maximum is the highest one. A search that
is thrown far from the data can also end where some parameter no longer
affects the log-likelihood. The checks cannot tell that from a parameter
that the data cannot identify. Try several starting points, for example
with
[`with_restarts`](https://queelius.github.io/compositional.mle/reference/with_restarts.md).

If it is `FALSE`, do not use the standard errors. No warning says so.
`FALSE` can also mean that the checks could not be made. That is always
so for a maximum on an edge that depends on several parameters at once,
such as a limit on their sum or on their order. It can also happen where
the log-likelihood has a kink or is computed with an error larger than
the limit.

## Other solvers

`sim_anneal` reports `TRUE` when the temperature has reached `min_temp`.
This says nothing about the estimate. `grid_search` and `random_search`
never report `TRUE`.

## Examples

``` r
# \donttest{
problem <- mle_problem(
  loglike = function(theta) -sum((theta - c(1, 2))^2)
)
result <- gradient_ascent(max_iter = 50)(problem, c(0, 0))
is_converged(result)
#> [1] TRUE
# }
```
