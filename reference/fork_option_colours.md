# Colour-blind safe colours for the options of a fork

Returns the Okabe-Ito colours, which stay distinguishable under the
common forms of colour blindness and in greyscale print. They replace
the ggplot2 default hues, whose red and green are confused by about 1 in
12 men.

## Usage

``` r
fork_option_colours(n)
```

## Arguments

- n:

  Number of colours needed.

## Value

Character vector of `n` hex colours.

## Details

Fork: for more than eight options no qualitative palette stays readable,
so the function then falls back to the viridis scale, which is ordered
but still colour-blind safe.

## References

Okabe, M., & Ito, K. (2008). Color universal design: How to make figures
and presentations that are friendly to colorblind people.
<https://jfly.uni-koeln.de/color/>

## Examples

``` r
metaMultiverse:::fork_option_colours(3)
#> [1] "#0072B2" "#D55E00" "#009E73"
```
