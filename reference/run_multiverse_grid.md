# Run every specification of a grid

Executes the inference and bias layers of an `mv_spec_grid`. Every loss
is recorded in the attrition ledger with a machine-readable stage and
reason – nothing is silently dropped. Results carry `spec_id` for full
traceability via
[`lookup_spec`](https://cyplessen.github.io/metaMultiverse/reference/lookup_spec.md).

## Usage

``` r
run_multiverse_grid(
  grid,
  within_study_correlation = 0.6,
  progress = TRUE,
  rho = NULL
)
```

## Arguments

- grid:

  An `mv_spec_grid` from
  [`build_specification_grid`](https://cyplessen.github.io/metaMultiverse/reference/build_specification_grid.md).

- within_study_correlation:

  Assumed correlation between effect sizes from the same study, used by
  the aggregate dependency strategy (default 0.6, the Metapsy
  convention).

- progress:

  Show a progress bar.

- rho:

  Legacy alias for `within_study_correlation`.

## Value

An object of class `"mv_grid_result"`: list with `results` (data frame:
spec columns + b, ci.lb, ci.ub, pval, se, tau2, i2, k, converged,
method_label, ma_method_used, dependency_used, k_studies), `attrition`
(ledger), `grid`, and `data`. `k_studies` is the number of studies in
the specification; `k` is what the estimator reports and can count
effect sizes. The spec columns `ma_method` and `dependency` are the
coordinates of the specification in the grid; `ma_method_used` and
`dependency_used` are the estimator and dependency strategy that were
run. The two differ where a fork's `overrides` replace the engine
settings, as in bias-layer rows.
