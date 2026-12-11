# M3 – Clinically anchored consistency (MID exceedance)

Share of specifications whose estimate exceeds a minimally important
difference. Grid-size invariant in units and reframes fragility as
whether the conclusion that treatment is worthwhile survives. Reported
as a labeled descriptive frequency, never as inference.

## Usage

``` r
m3_mid_consistency(
  result,
  cell,
  mid = 0.24,
  measure = c("paths", "declared", "options")
)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Estimand cell id.

- mid:

  Minimally important difference on the effect-size scale. The default
  of 0.24 is the threshold for a clinically relevant effect in
  depression psychotherapy (Cuijpers et al., 2014,
  [doi:10.1002/da.22249](https://doi.org/10.1002/da.22249) ); it is
  domain-specific, so set it for your outcome.

- measure:

  Weighting of the specifications, see
  [`spec_weights`](https://cyplessen.github.io/metaMultiverse/reference/spec_weights.md).
  The default `"paths"` counts every surviving specification once (the
  behaviour of earlier versions).

## Value

One-row data frame: mid, prop_above_mid, n_specs.
