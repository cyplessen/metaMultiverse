# Print theme for multiverse figures

A plain theme for figures that go into a manuscript: black axis text,
light horizontal gridlines only, bold facet labels without a grey box,
and the legend below the panel.
[`plot_grid_spec_curve`](https://cyplessen.github.io/metaMultiverse/reference/plot_grid_spec_curve.md)
and
[`plot_two_layer`](https://cyplessen.github.io/metaMultiverse/reference/plot_two_layer.md)
use it by default; add it to any other ggplot to give all figures of a
paper the same look.

## Usage

``` r
theme_multiverse(base_size = 11)
```

## Arguments

- base_size:

  Base font size in points. Default 11, which stays readable when a
  figure is placed at single-column width.

## Value

A ggplot2 theme object.

## Details

Why this exists: the ggplot2 defaults are made for the screen. In print
their grey axis text and small strips are hard to read, and every paper
script ended up carrying its own restyling code.

Fork: the theme could also drop the panel border (as
[`ggplot2::theme_minimal()`](https://ggplot2.tidyverse.org/reference/ggtheme.html)
does). The border is kept because it separates neighbouring facets,
which specification curves per estimand cell always have.

## Examples

``` r
library(ggplot2)
ggplot(mtcars, aes(wt, mpg)) +
  geom_point() +
  theme_multiverse()
```
