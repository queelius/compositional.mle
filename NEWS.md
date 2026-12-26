# compositional.mle (development version)

* With `mle_trace(every = k)` for `k > 1`, `optimization_path()` and the trace
  plots now show the iteration numbers that were recorded (`k`, `2k`, ...).
  They showed 1, 2, 3, ...

# compositional.mle 2.1.1

Both fixes are by @M-Colley. Estimates and standard errors do not change.

* `gradient_ascent()`, `newton_raphson()`, `coordinate_ascent()` and `sim_anneal()`
  no longer stop with an error when `verbose = TRUE` and `cli` is installed (#4).
* Printing the trace of a chain now shows the gradient norms that were recorded.
  It showed `NA` when the first or last solver records none (#7).

# compositional.mle 2.1.0

This version corrects wrong estimates, wrong standard errors and wrong convergence
flags. It needs `algebraic.mle` 2.1.0 or later. With earlier versions the standard
errors of parameters of very different sizes are wrong.

* `is_converged()` now means the same for every local solver: the estimate passed
  numerical checks for a local maximum. `?is_converged` lists them, with their
  limits. They do not depend on the units of the parameters. Until now
  `gradient_ascent()`, `newton_raphson()` and `fisher_scoring()` said `FALSE` for
  most fits that were exact, and could say `TRUE` after a very small step far from
  the maximum. The others said `TRUE` whenever the search ended by itself, even
  short of the maximum, at a saddle point or at a minimum. Refit where the flag
  changes to `FALSE`. `TRUE` still does not mean that the maximum is the highest one.
* A fit that did not converge gives no warning about its standard errors. Check
  `is_converged()` before you use them.
* A maximum on an edge of the support that depends on several parameters at once,
  such as a limit on their sum, is always reported as not converged, because the
  checks cannot be made there.
* `bfgs()`, `lbfgsb()` and `nelder_mead()` could stop far from the maximum when a
  parameter was very large or very small. From a start at 1.5 times the scale,
  `bfgs()` and `lbfgsb()` left the scale of a Weibull fit where it was in units of
  1e6, and reported convergence. The search now takes its first units from the
  starting values if they are far from 1, and goes on if it ends short of a maximum.
  Fits that had reached the maximum change by no more than the tolerance of the
  search. Rerun fits made with these solvers: where the log-likelihood rises, the
  earlier estimate was wrong. Parameters above about 100 or below about 0.01 are
  most at risk.
* `newton_raphson()` and `fisher_scoring()` now try the full Newton step first.
  Every step used to be cut to length 1 or less, so the solver could stop far
  from the maximum: starting 1000 away, it was still 950 away after 50 iterations.
  Where the log-likelihood is not concave, the step now always leads uphill. If
  you used either with its default settings, check `is_converged()` and refit
  where it was `FALSE`.
* `newton_raphson()` and `fisher_scoring()` could stop short when one parameter was
  on the edge of the support. The others now take a Newton step of their own. The
  result has no standard errors if the estimate is on the edge and you supplied no
  `fisher` function, as for the other solvers. The numbers reported there before
  were not valid.
* Standard errors no longer depend on the units of the data. Every solver, and
  `get_fisher()`, now takes finite-difference steps sized by the curvature of the
  log-likelihood. Earlier versions could be badly wrong when a parameter was
  large relative to its standard error, or very small. For a logistic location
  near 1000 they reported 0.145 instead of 0.100. Refit any model like that if
  you relied on its standard errors.
* The numerical score, also from `get_score()`, stopped with an error for positive
  parameters below about 2e-5, such as a failure rate per hour. It was wrong for
  parameters that are very large next to their standard errors: for a logistic
  location near 1e6 it could be -9.7 instead of -32.3. Its steps now suit the
  log-likelihood.
* `bfgs()`, `lbfgsb()` and `nelder_mead()` no longer fail when the solution is
  at or near a constraint boundary. If no finite Hessian can be computed there,
  the fit is returned without one. This also fixes `with_restarts()` around a
  chained solver (#1, @M-Colley).
* `lbfgsb()` no longer stops with an error when its search touches a bound.
* Solvers no longer fail when the maximum is on the edge of the support and the
  score is numerical.
* `grid_search()` and `random_search()` no longer report convergence. With
  `chain(early_stop = )` or `unless_converged()`, the best grid point used to be
  returned as the final estimate. Refit if you used either that way.
* `coordinate_ascent()` could stop at the wrong place and report convergence when
  the support was narrow, as for probabilities, or with `line_search = FALSE`. It
  also could not reach estimates far from zero. Refit in those cases.
* `race()`, `%|%` and `with_restarts()` no longer return an estimate that breaks
  the problem's constraint. `lbfgsb()` follows only its own bounds. It now warns
  and reports no convergence if its estimate breaks the constraint. Refit if you
  raced `lbfgsb()` without bounds that match the constraint.
* `theta_names` and `n_obs` from `mle_problem()` now reach the result, so
  `coef()` and `confint()` show the names and `BIC()` works. Code that compares
  estimates with unnamed numbers may need `unname()`.
* `optimization_path()` and `plot()` no longer invent gradient norms for a chain
  that mixes solvers with and without gradients. The missing ones are `NA`.
* `with_subsampling()` is now marked as experimental. It was advertised for
  mini-batch fitting, which does not work with the solvers in this package. Do not
  rely on estimates obtained that way.
* Documentation: `fisher_scoring()` is Newton's method unless you supply a
  function for the expected information, and its help page now says so. The README
  example of a global search now finds the global maximum. The ecosystem vignette
  called `mle_weighted()`, which no longer exists, and its likelihood ratio
  example gave p = 6e-42 where the answer is 0.57. Its code now runs.

# compositional.mle 2.0.1

* Failed solvers retain their result slots in `race()` and `with_restarts()`.
  Successful restarts are now returned even when later attempts fail, and
  race alternatives preserve the original solver ordering. All-failure runs
  report the intended error instead of an out-of-bounds subscript.

# compositional.mle 2.0.0

## Breaking Changes

* All solvers now return `solver_result` objects (class vector:
  `c("solver_result", "mle_fit_numerical", "mle_fit")`). Per-solver subclasses
  (`mle_gradient_ascent`, `mle_bfgs`, etc.) are removed.
* Solver metadata moved to `$solver_info` nested list. Access solver name via
  `result$solver_info$name`, iterations via `result$solver_info$iterations`,
  trace data via `result$solver_info$trace_data`.
* Composition metadata moved to `$solver_info$composition`. Access strategy via
  `result$solver_info$composition$strategy`, chain results via
  `result$solver_info$composition$chain`, etc.
* Solver-specific diagnostics moved to `$solver_info$diagnostics` (e.g.,
  `$diagnostics$final_temp` for sim_anneal, `$diagnostics$cycles` for
  coordinate_ascent).
* `is_mle_numerical()` replaced by `is_solver_result()`.
* `compose()` is now internal, though still exported. Use `chain()` instead
  (superset with `early_stop`).
* `mle_problem()` is now an S3 generic dispatching on its first argument.
* Requires `algebraic.mle >= 2.0.0`.

## New Features

* `mle_problem.likelihood_model()`: Bridge to the `likelihood.model` package.
  Pass a `likelihood_model` object and data to auto-extract loglik/score/fisher.
* `fisher_scoring()` now correctly reports `"fisher_scoring"` as solver name
  (previously reported `"newton_raphson"`).
* `coordinate_ascent()` gains `learning_rate` parameter for non-line-search mode.
* `grid_search()` now errors if the grid would exceed 1 million points.
* `race()` warns when `parallel = TRUE` but `future` is not installed.

## Bug Fixes

* `sim_anneal()` now correctly reports convergence based on temperature cooling
  (previously always reported `converged = TRUE`).
* `coordinate_ascent()` non-line-search mode uses scaled gradient step instead
  of hardcoded 0.1 step.
* `print.mle_trace_data()` no longer accesses vector elements before null-check.
* `print.mle_problem()` correctly detects default (unconstrained) problems.

# compositional.mle 1.0.0

## CRAN Release

- First CRAN release
- Moved `algebraic.mle` from Imports to Depends so that generics
  (`params()`, `se()`, `confint()`, `loglik_val()`, `aic()`, `nparams()`,
  `vcov()`) are available immediately when the package is loaded
- Converted `\dontrun{}` to `\donttest{}` in examples (CRAN policy)
- Added `hypothesize` to Suggests
- Added CI via GitHub Actions

# compositional.mle 0.2.0

## New Features
- Simulated annealing solver (`sim_anneal()`)
- Coordinate ascent solver (`coordinate_ascent()`)
- `race()` function for explicit parallel solver racing with `future` support
- `chain()` function for sequential composition with early stopping
- Convergence diagnostics: `plot.mle_numerical()` and `optimization_path()`
- Derivative caching in `mle_problem()` to avoid redundant computation
- Verbose/progress output via `cli` for long-running solvers
- Trace aggregation with `merge_traces()` across composed solvers

## Documentation
- Four vignettes: getting-started, theory-and-intuition, case-studies, strategy-design
- pkgdown site at https://queelius.github.io/compositional.mle/

## Bug Fixes
- Fixed R CMD check issues (missing imports, example errors)
- Fixed LICENSE copyright holder

# compositional.mle 0.1.0

- Initial release with core solver factories and composition operators
- Solvers: gradient_ascent, newton_raphson, bfgs, lbfgsb, nelder_mead, grid_search, random_search
- Composition: %>>% (sequential), %|% (racing), with_restarts(), unless_converged()
- Problem specification with mle_problem() and constraint support
- Tracing system for optimization iteration recording
- Penalty/regularization transformers (L1, L2, elastic net)
