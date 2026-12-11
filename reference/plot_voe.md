# Vibration of Effects Plot

Visualizes the distribution of effect sizes and p-values across
multiverse specifications. Points are colored by density to highlight
concentration areas. Automatically handles multiple multiverses when
non-equivalent factors are present.

## Usage

``` r
plot_voe(
  x,
  x_var = "b",
  y_var = "pval",
  colorblind_friendly = TRUE,
  cutoff = 5,
  x_breaks = NULL,
  y_breaks = c(1e-11, 1e-10, 1e-09, 1e-08, 1e-07, 1e-06, 1e-05, 1e-04, 0.001, 0.01, 0.05,
    0.1, 0.5, 1),
  x_limits = NULL,
  y_limits = c(1e-11, 1),
  vertical_lines = c(0.1, 0.9),
  hline_value = 0.05,
  title_template = "{k} meta-analyses with at least {cutoff} studies",
  interactive = TRUE,
  factors = NULL,
  cell = NULL,
  cell_labels = NULL
)
```

## Arguments

- x:

  A `multiverse_result` object from
  [`run_multiverse_analysis`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_analysis.md),
  a `pre_post_multiverse` object from
  [`run_pre_post_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md),
  an `mv_grid_result` from
  [`run_multiverse_grid`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_grid.md)
  (see the section on the fork pipeline), or a data frame of results
  with columns `x_var`, `y_var` and `k` (plus `set` and `multiverse_id`
  where available)

- x_var:

  Column name for x-axis values. Default: "b" (effect size)

- y_var:

  Column name for y-axis values. Default: "pval" (p-value)

- colorblind_friendly:

  Logical. Use colorblind-friendly palette. Default: TRUE

- cutoff:

  Minimum number of studies required for inclusion. Default: 5. Applied
  to the `k_studies` column when the results have one, and otherwise to
  `k` (which counts effect sizes, not studies).

- x_breaks:

  Numeric vector of x-axis break points. Default: NULL (auto-generated)

- y_breaks:

  Numeric vector of y-axis break points for log scale. Default: c(1e-11,
  1e-10, 1e-9, 1e-8, 1e-7, 1e-6, 1e-5, 1e-4, 0.001, 0.01, 0.05, 0.1,
  0.5, 1)

- x_limits:

  Numeric vector of length 2 for x-axis limits. Default: NULL
  (auto-calculated)

- y_limits:

  Numeric vector of length 2 for y-axis limits. Default: c(1e-11, 1)

- vertical_lines:

  Numeric vector of quantiles for vertical reference lines. Default:
  c(0.1, 0.9)

- hline_value:

  Y-value for horizontal reference line. Default: 0.05

- title_template:

  Character string with glue syntax for plot title. Available variables:
  k (number of analyses), cutoff.

- interactive:

  Logical. Return interactive plotly (TRUE) or static ggplot2 (FALSE).
  Default: TRUE

- factors:

  Optional character vector naming factor columns of the results whose
  levels are appended to the hover tooltip of interactive plots (names,
  where present, are used as labels). Default: `NULL`, no factor levels
  in the tooltip. For a `pre_post_multiverse` object,
  `factors = x$factors` shows the metric of each point.

- cell:

  For an `mv_grid_result`: which specifications to draw. `NULL`
  (default) draws all specifications of the inference layer together,
  coloured by estimand cell. A cell id (`"comparator=cau"`) draws that
  principled multiverse on its own; a vector of cell ids draws those
  multiverses together.

- cell_labels:

  For an `mv_grid_result`: optional named character vector with the
  legend label of each estimand cell, as in
  [`plot_grid_spec_curve`](https://cyplessen.github.io/metaMultiverse/reference/plot_grid_spec_curve.md).

## Value

A plotly object if interactive = TRUE, otherwise a ggplot2 object

## Details

The plot displays:

- Points colored by density (high-density areas highlighted)

- Log-scaled y-axis for p-values

- Vertical lines at specified quantiles of the effect size distribution

- Horizontal line at significance threshold (default: p = 0.05)

- Automatic faceting when multiple multiverses exist (from N-type
  factors)

## Results of the fork pipeline

For an `mv_grid_result` the figure is drawn for print: no title, named
axes, colour-blind safe colours. Only the inference layer is shown, and
specifications without a p-value are left out with a warning.

With `cell = NULL` the points are coloured by estimand cell. No
percentile lines are drawn, because they would summarise estimates
across different clinical questions. With `cell = "<cell id>"` the
dotted vertical lines mark the percentiles given in `vertical_lines`
within that cell.

With `interactive = TRUE` a click on a clinical question in the legend
hides or shows its specifications; a double click shows it alone.

`cutoff`, `x_limits`, `vertical_lines`, `hline_value` and `interactive`
apply as usual; the remaining arguments belong to the classic pipeline
and are ignored.

## See also

[`plot_spec_curve`](https://cyplessen.github.io/metaMultiverse/reference/plot_spec_curve.md)
for specification curve visualization
[`run_multiverse_analysis`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_analysis.md)
and
[`run_pre_post_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md)
for generating input data

## Examples

``` r
if (FALSE) { # \dontrun{
# Basic usage
multiverse %>% plot_voe()

# Customize significance threshold and quantiles
multiverse %>%
  plot_voe(hline_value = 0.01,
          vertical_lines = c(0.25, 0.75))

# Static plot with custom limits
multiverse %>%
  plot_voe(interactive = FALSE,
          x_limits = c(-0.5, 1.5),
          cutoff = 10)

# Stacked pre/post results, with the factor levels in the tooltip
# (d holds arm-level pre/post data, see ?run_pre_post_multiverse)
mv <- run_pre_post_multiverse(d, which_factors = list(rater = "rater|E"))
plot_voe(mv, cutoff = 3, factors = mv$factors)
} # }
```
