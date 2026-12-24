# Backtracking line search

Tries `theta + step_size * direction`, then ever shorter steps, until
the log-likelihood rises.

## Usage

``` r
.backtracking_line_search(
  loglike,
  theta,
  direction,
  step_size,
  backtrack_ratio,
  min_step,
  constraint
)
```

## Arguments

- step_size:

  First multiple of `direction` to try
