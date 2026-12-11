# Axis limits for a specification curve that one wide interval cannot dominate

Returns limits that contain every point estimate and the central
`ci_coverage` share of the confidence limits, padded by 5% of their
range.

## Usage

``` r
compute_curve_axis_limits(b, ci_lb, ci_ub, ci_coverage = 0.95, padding = 0.05)
```

## Arguments

- b:

  Numeric vector of point estimates.

- ci_lb, ci_ub:

  Numeric vectors of lower and upper confidence limits.

- ci_coverage:

  Share of the confidence limits to contain (0 to 1). With 1 the limits
  contain every interval.

- padding:

  Share of the range added on each side. Default: 0.05.

## Value

Numeric vector of length 2: lower and upper axis limit.

## Details

Why this exists: with a shared y-axis, a single specification with a
very wide interval stretches the axis until all other estimates collapse
into a flat line. Point estimates are what the curve is read for, so
they are always inside the limits; only the most extreme interval ends
are allowed to leave the panel.

Fork: the cut-off could also be a multiple of the interquartile range of
the estimates. A quantile of the confidence limits was chosen because it
can be stated in one sentence in a figure caption.

## Examples

``` r
# 20 ordinary intervals and one very wide one
b <- seq(0.2, 0.6, length.out = 21)
ci_lb <- b - 0.1
ci_ub <- b + 0.1
ci_lb[1] <- -3
metaMultiverse:::compute_curve_axis_limits(b, ci_lb, ci_ub)
#> [1] -1.5465  0.7965
```
