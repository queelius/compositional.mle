# Newton-Raphson Solver

Creates a solver that uses Newton-Raphson (second-order) optimization.
Uses the Fisher information matrix to scale the gradient for faster
convergence near the optimum.

## Usage

``` r
newton_raphson(
  line_search = TRUE,
  max_iter = 50L,
  tol = 1e-08,
  backtrack_ratio = 0.5,
  min_step = 1e-12,
  verbose = FALSE
)
```

## Arguments

- line_search:

  Use backtracking line search for stability

- max_iter:

  Maximum number of iterations

- tol:

  Tolerance. Iteration stops when the parameters change by less than
  this. For the result to count as converged, a further step must be
  predicted to raise the log-likelihood by no more than this. See
  [`is_converged`](https://queelius.github.io/compositional.mle/reference/is_converged.md).

- backtrack_ratio:

  Step size reduction factor for line search

- min_step:

  Minimum step size before giving up

- verbose:

  Logical; if TRUE and the cli package is installed, display progress
  during optimization. Default is FALSE.

## Value

A solver function with signature (problem, theta0, trace) -\> mle_result

## Details

Newton-Raphson computes the search direction as \\I(\theta)^{-1}
s(\theta)\\ where \\I\\ is the Fisher information and \\s\\ is the
score. This accounts for parameter scaling and typically converges
faster than gradient ascent when near the optimum. With
`line_search = TRUE` the full step is tried first and shortened only if
it does not raise the log-likelihood.

Far from the optimum the log-likelihood may not be concave, and the
plain Newton step can lead downhill. The negative eigenvalues of \\I\\
are then replaced by their absolute values, so that every step leads
uphill. A search that starts exactly at a minimum or a saddle point
stays there, because the score is zero, and is reported as not
converged.

A parameter on the edge of the support stays there while the score
points out of the support, and the other parameters take a Newton step
of their own. If the estimate ends on the edge and you supplied no
`fisher` function, the result has no standard errors.

## See also

[`gradient_ascent`](https://queelius.github.io/compositional.mle/reference/gradient_ascent.md)
for first-order optimization,
[`fisher_scoring`](https://queelius.github.io/compositional.mle/reference/fisher_scoring.md)
for expected information, `%>>%` for chaining

## Examples

``` r
# \donttest{
set.seed(42)
x <- rnorm(50, 5, 2)
problem <- mle_problem(
  loglike = function(theta) sum(dnorm(x, theta[1], theta[2], log = TRUE)),
  constraint = mle_constraint(support = function(theta) theta[2] > 0,
                              project = function(theta) c(theta[1], max(theta[2], 1e-8)))
)
# Basic usage
solver <- newton_raphson()
result <- solver(problem, c(4, 1.5))

# Often used after gradient ascent for refinement
strategy <- gradient_ascent(max_iter = 50) %>>% newton_raphson(max_iter = 20)
# }
```
