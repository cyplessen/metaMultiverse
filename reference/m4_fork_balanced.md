# M4 – Fork-balanced aggregation

Aggregates a statistic hierarchically (within option, across options,
across forks) so every decision node gets equal voice regardless of its
option count; the difference to the flat statistic flags option-count
artifacts.

## Usage

``` r
m4_fork_balanced(result, cell, stat = function(b) mean(b > 0.24))
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Estimand cell id.

- stat:

  Function of the b vector returning a scalar (default: MID exceedance
  at 0.24).

## Value

One-row data frame: flat, fork_balanced, delta.
