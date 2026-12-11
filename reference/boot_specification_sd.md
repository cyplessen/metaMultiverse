# Noise-corrected spread of estimates within a cell, with interval

The headline fragility number: how far defensible analyses of one
clinical question disagree, as a standard deviation in effect-size
units, after removing the part of the disagreement that sampling noise
alone would produce.

## Usage

``` r
boot_specification_sd(
  boot,
  cell = NULL,
  measure = c("declared", "options", "paths"),
  level = 0.95
)
```

## Arguments

- boot:

  An `mv_boot`.

- cell:

  Estimand cell id (required when the result has several).

- measure:

  Passed to
  [`spec_weights`](https://cyplessen.github.io/metaMultiverse/reference/spec_weights.md).

- level:

  Confidence level.

## Value

One-row data frame: cell_id, sd_observed, sd_corrected, ci_low, ci_high,
noise_share (share of the observed variance attributed to sampling
noise, capped at 1), n_valid.

## Details

The correction and the interval are computed on the variance, where the
noise adds up, and then converted to a standard deviation. A corrected
variance below zero means the observed disagreement is no larger than
noise would produce; it is reported as zero.

## Examples

``` r
if (FALSE) { # \dontrun{
boot_specification_sd(boot, cell = "comparator=cau")
} # }
```
