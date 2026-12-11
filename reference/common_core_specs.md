# Common-core (intersection) multiverse across domains

Identifies the analytic specification combinations (shared varying
forks, N forks excluded – cells are fixed by `cells`) that produced a
converged result in EVERY domain, enabling like-for-like comparison. The
gap between full-grid and common-core metrics quantifies how much
differential specification survival distorts cross-domain rankings (M6).

## Usage

``` r
common_core_specs(results, cells)
```

## Arguments

- results:

  Named list of `mv_grid_result`.

- cells:

  Named character vector: domain -\> cell_id designating the common
  estimand cell for that domain (e.g. the cau stratum).

## Value

List with `shared_forks`, `common_combos` (data frame of surviving
combinations), and `subsets`: named list of per-domain result rows
restricted to the common core.
