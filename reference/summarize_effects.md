# Per-cell effect summaries with the estimand pooling guard

Effect-size summaries are computed per estimand cell only. Requesting a
pooled effect summary across cells is refused with an explanation – the
two-layer rule: effects within cells, divergence between cells.

## Usage

``` r
summarize_effects(
  result,
  cells = NULL,
  measure = c("paths", "declared", "options")
)
```

## Arguments

- result:

  An `mv_grid_result`.

- cells:

  Optional character vector of cell ids to summarize (default all, each
  separately).

- measure:

  Weighting of the specifications within a cell, see
  [`spec_weights`](https://cyplessen.github.io/metaMultiverse/reference/spec_weights.md).
  The default `"paths"` counts every surviving specification once and
  returns exactly the unweighted summaries of earlier versions. With
  `"declared"` or `"options"` the median and quantiles are weighted
  (inverse of the weighted distribution function), `sign_consistency` is
  a weighted share, and a `measure` column is appended.

## Value

Data frame of per-cell summaries (inference layer only).
