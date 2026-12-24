# L-BFGS-B Solver (Box Constrained)

Creates a solver using L-BFGS-B, a limited-memory BFGS variant that
supports box constraints (lower and upper bounds on parameters).

## Usage

``` r
lbfgsb(lower = -Inf, upper = Inf, max_iter = 100L, tol = 1e-08)
```

## Arguments

- lower:

  Lower bounds on parameters (can be -Inf)

- upper:

  Upper bounds on parameters (can be Inf)

- max_iter:

  Maximum number of iterations

- tol:

  Convergence tolerance

## Value

A solver function

## Details

Unlike the constraint system in mle_problem (which uses projection),
L-BFGS-B handles box constraints natively within the algorithm. Use this
when you have simple bound constraints.

The search follows `lower` and `upper` only, so set them to match the
problem's constraint. An estimate that breaks the constraint gives a
warning and is reported as not converged.

If `optim` stops by itself short of a maximum, the search goes on from
there in units of about one standard error of each parameter. `max_iter`
limits the whole search. If a starting value other than 0 is below 0.01
or above 100 in size, the first search measures each parameter in units
of its starting value. The result counts as converged only if the
estimate passes the checks in
[`is_converged`](https://queelius.github.io/compositional.mle/reference/is_converged.md).

## Examples

``` r
# \donttest{
set.seed(42)
x <- rnorm(50, 5, 2)
problem <- mle_problem(
  loglike = function(theta) sum(dnorm(x, theta[1], theta[2], log = TRUE))
)
# Positive sigma via box constraint
solver <- lbfgsb(lower = c(-Inf, 0.01), upper = c(Inf, Inf))
result <- solver(problem, c(4, 1.5))
# }
```
