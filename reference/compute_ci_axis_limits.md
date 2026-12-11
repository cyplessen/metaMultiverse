# Axis limits that contain every confidence interval

Returns the lowest and highest confidence limit, each moved outwards by
a share of the plotted range.

## Usage

``` r
compute_ci_axis_limits(ci_lb, ci_ub, padding = 0.05)
```

## Arguments

- ci_lb:

  Numeric vector of lower confidence limits.

- ci_ub:

  Numeric vector of upper confidence limits.

- padding:

  Share of the range added on each side. Default: 0.05.

## Value

Numeric vector of length 2: lower and upper axis limit.

## Details

Why this exists: the specification curve used to set its limits to
`min(ci.lb) * 1.1` and `max(ci.ub) * 1.1`. Multiplying moves a positive
lower limit upwards (and a negative upper limit downwards), so the
outermost intervals were cut off whenever all estimates had the same
sign. Padding by a share of the range always moves the limits outwards.

## Examples

``` r
# all intervals positive: the lower limit stays below the lowest interval
metaMultiverse:::compute_ci_axis_limits(c(0.2, 0.3), c(0.4, 0.6))
#> [1] 0.18 0.62
```
