# Random Search Solver

Creates a solver that evaluates the log-likelihood at random points and
returns the best. Useful for high-dimensional problems where grid search
is infeasible.

## Usage

``` r
random_search(sampler, n = 100L)
```

## Arguments

- sampler:

  Function generating random parameter vectors

- n:

  Number of random points to evaluate

## Value

A solver function

## Details

Unlike grid search, random search scales better to high dimensions. The
sampler should generate points in a reasonable region; points outside
the problem's constraint support are skipped.

The best point visited is a place to start from, not a maximum, so the
result is always reported as not converged.
[`unless_converged`](https://queelius.github.io/compositional.mle/reference/unless_converged.md)
and early stopping in
[`chain`](https://queelius.github.io/compositional.mle/reference/chain.md)
therefore go on to the next solver.

## Examples

``` r
# Create a random search solver with uniform sampling
solver <- random_search(
  sampler = uniform_sampler(c(-10, 0.1), c(10, 5)),
  n = 100
)
```
