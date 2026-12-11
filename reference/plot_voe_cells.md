# Vibration-of-effects plot for a grid result

The drawing code behind
[`plot_voe`](https://cyplessen.github.io/metaMultiverse/reference/plot_voe.md)
for results of the fork pipeline. See the section "Results of the fork
pipeline" there.

## Usage

``` r
plot_voe_cells(
  result,
  cell = NULL,
  cell_labels = NULL,
  cutoff = 5,
  x_limits = NULL,
  vertical_lines = c(0.1, 0.9),
  hline_value = 0.05,
  interactive = FALSE
)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Character vector of estimand cell ids, or `NULL` for all cells
  together.

- cell_labels:

  `NULL` or a named character vector of cell labels.

- cutoff:

  Minimum number of studies of a specification.

- x_limits:

  Limits of the effect axis, or `NULL`.

- vertical_lines:

  Percentiles of the estimates marked by dotted lines (single cell
  only).

- hline_value:

  P-value marked by the dashed line.

- interactive:

  Return a plotly object instead of a ggplot.

## Value

A ggplot or plotly object.

## Details

Design, and why:

- With several estimand cells the colour encodes the cell and no
  percentile lines are drawn: percentiles over all cells would be a
  pooled summary across clinical questions (two-layer rule).

- Density colouring, as in the classic plot, is not used. It is made for
  clouds of thousands of specifications; a principled multiverse has
  tens, where it only adds colours without meaning.

- P-values below `1e-10` are drawn at `1e-10` and the axis says so.
  Without a floor a few extreme p-values stretch the axis until the
  region around .05 is unreadable.
