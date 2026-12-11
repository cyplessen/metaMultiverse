# All fragility metrics for one domain cell

Convenience wrapper computing M1-M5 on a designated estimand cell. M2
(specification-I2) is the provisional primary metric (decision D5); M1
is the effect-scale companion; M3-M5 are sensitivity/diagnostic layers.
M6 is cross-domain: see
[`m6_common_subgrid`](https://cyplessen.github.io/metaMultiverse/reference/m6_common_subgrid.md).

## Usage

``` r
fragility_metrics(result, cell, mid = 0.24)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Estimand cell id.

- mid:

  Minimally important difference for M3/M4 (default 0.24, a
  depression-psychotherapy convention; see
  [`m3_mid_consistency`](https://cyplessen.github.io/metaMultiverse/reference/m3_mid_consistency.md)).

## Value

List with elements m1, m2, m3, m4, m5.
