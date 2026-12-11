# Cross-domain fork availability matrix

Combines per-domain config validations into the domains x forks x levels
matrix distinguishing: fork varies / cannot vary (single level in the
data) / too few studies / not in data, at both fork and level resolution
– plus method inapplicability observed at run time (estimation failures
per ma_method) as an attribute.

## Usage

``` r
fork_availability_matrix(results)
```

## Arguments

- results:

  Named list of `mv_grid_result` objects (names = domains), or of
  `mv_config_validation` objects.

## Value

Data frame: domain, fork, level, decision, family, n_es, n_studies,
viable, status. Attributes: `fork_status` (domain x fork resolution) and
`method_failures` (domain, ma_method, n_failed; only when run results
are supplied).
