# Round a number to text for a table

Fixed number of decimals, and no "-0.00": a value that rounds to zero is
printed as zero without a sign. Missing values stay `NA`.

## Usage

``` r
format_number(x, digits = 2)
```

## Arguments

- x:

  Numeric vector.

- digits:

  Decimal places.

## Value

Character vector.

## Examples

``` r
metaMultiverse:::format_number(c(0.456, -0.001, NA), digits = 2)
#> [1] "0.46" "0.00" NA    
```
