# Interval and bias-corrected value for any summary of a multiverse

Applies `statistic` to the original result and to every bootstrap
replicate, and summarizes the replicate values.

## Usage

``` r
boot_interval(boot, statistic, level = 0.95, type = c("basic", "percentile"))
```

## Arguments

- boot:

  An `mv_boot` from
  [`bootstrap_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/bootstrap_multiverse.md).

- statistic:

  Function taking an `mv_grid_result` and returning a named numeric
  vector. A replicate in which it throws an error (for example because a
  cell vanished) contributes `NA`.

- level:

  Confidence level.

- type:

  `"basic"` or `"percentile"`.

## Value

Data frame with one row per element of the statistic: name, estimate,
boot_mean, bias, corrected, ci_low, ci_high, n_valid (number of
replicates in which the statistic could be computed).

## Details

Two things are reported beyond the plain estimate. The bias-corrected
value is `2 * estimate - mean(replicates)`. The interval is the basic
bootstrap interval, `2 * estimate` minus the upper and lower replicate
quantiles. Both rest on the same idea: the replicates differ from the
estimate the way the estimate differs from the truth. This matters for
measures of spread. Sampling noise makes specifications disagree more
than they truly do, so an observed spread is too large, and the spread
in the replicates is larger again by about the same amount. A percentile
interval would sit around the doubly inflated value; the basic interval
sits around the corrected one.

The alternative, the percentile interval, is available with
`type = "percentile"` and is the better choice for statistics that are
not inflated by noise, such as a weighted mean.

## Examples

``` r
if (FALSE) { # \dontrun{
boot_interval(boot, function(r) {
  c(between_share = partition_divergence(r)$between_share)
})
} # }
```
