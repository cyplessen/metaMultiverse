# Specification curve with decision panel for a grid result

The drawing code behind
[`plot_spec_curve`](https://cyplessen.github.io/metaMultiverse/reference/plot_spec_curve.md)
for results of the fork pipeline. See the section "Results of the fork
pipeline" there.

## Usage

``` r
plot_decision_curve(
  result,
  cell = NULL,
  labels = NULL,
  ylim_lower = NULL,
  ylim_upper = NULL,
  interactive = FALSE,
  color_by = c("cell", "k")
)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Character vector of estimand cell ids, or `NULL` for all cells
  together.

- labels:

  `NULL` or a named character vector with the wording of forks and
  options.

- ylim_lower, ylim_upper:

  Limits of the effect axis, or `NULL`.

- interactive:

  Return a plotly object instead of a ggplot.

- color_by:

  `"k"` (number of studies) or `"cell"` (estimand cell).

## Value

A ggplot (two aligned panels) or a plotly object.

## Details

Design, and why:

- Colour encodes the estimand cell by default (`color_by = "cell"`),
  because that is the one distinction a reader must not miss when
  several cells are drawn together. With `color_by = "k"` colour encodes
  the number of studies, as in the classic plot and in published
  specification curves: dark for many, light for few. Unlike the classic
  plot there is a legend, and the palest yellow is left out because it
  disappears in print. The same colour marks the specification in the
  lower panel, so the eye can follow a column.

- The lower panel has one block per fork with the fork named once,
  instead of repeating the fork name on every row.

- The title of the effect axis sits above the upper panel. The two
  panels share their left edge, so a rotated axis title would be pushed
  far away from its axis by the long labels of the lower panel.

Fork: which of the two colourings is the default. The estimand cell was
chosen (Yves, December 2026): grouping by clinical question is what the
fork pipeline is about; the number of studies is one argument away and
is also reported by
[`table_effects`](https://cyplessen.github.io/metaMultiverse/reference/table_effects.md).
