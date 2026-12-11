# Breaks and labels of the p-value axis of the vibration plot

Powers of ten, every one when the axis spans up to five of them and
every second one beyond that, written as "1", "0.01", "10^-4". The
lowest label says "or less" when p-values were drawn at the floor.

## Usage

``` r
voe_p_axis(lowest_exponent, floor_exponent, any_floored, plain_text = FALSE)
```

## Arguments

- lowest_exponent:

  Power of ten of the lower end of the axis.

- floor_exponent:

  Power of ten of the floor.

- any_floored:

  Whether any p-value was drawn at the floor.

- plain_text:

  Return the labels as plain text ("1e-04") instead of mathematical
  notation. Default `FALSE`.

## Value

List with `breaks` (numeric) and `labels` (expressions, or character
when `plain_text = TRUE`).

## Examples

``` r
metaMultiverse:::voe_p_axis(-4, floor_exponent = -10, any_floored = FALSE)
#> $breaks
#> [1] 1e+00 1e-01 1e-02 1e-03 1e-04
#> 
#> $labels
#> expression(1, 0.1, 0.01, 10^-3, 10^-4)
#> 
```
