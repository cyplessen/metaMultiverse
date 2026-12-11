# Point size for a specification curve

Few specifications get large points that survive print; with many
specifications large points would merge into a band, so they shrink.

## Usage

``` r
curve_point_size(n_specs_per_panel)
```

## Arguments

- n_specs_per_panel:

  Number of specifications in the fullest panel.

## Value

Point size for
[`ggplot2::geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html).

## Details

Fork: the thresholds (50 and 200 specifications in the fullest panel)
are a judgement from figures at 19 cm width, not a derived rule.
