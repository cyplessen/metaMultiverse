# Worst-universe audit

Automatic per-universe diagnostics: convergence, fixed-effect under high
heterogeneity, small k, extreme leverage of the estimate relative to the
cell median. Failing universes are flagged for scrutiny (and shown
separately in reports), implementing the worst-universe evaluation
convention: the multiverse is judged by its worst universes, which must
therefore be visible.

## Usage

``` r
audit_universes(result, i2_high = 50)
```

## Arguments

- result:

  An `mv_grid_result`.

- i2_high:

  Threshold above which fixed-effect models are flagged. The default of
  50 percent follows the common rough guide for substantial
  heterogeneity; it is a convention, not a test.

## Value

Data frame: spec_id, flags (comma-joined), n_flags.
