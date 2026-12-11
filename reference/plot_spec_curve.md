# Specification Curve Plot

Creates a two-panel visualization showing effect sizes with confidence
intervals (top) and the corresponding specification choices (bottom).
Effects are sorted by magnitude and colored by `k`, the number of effect
sizes included.

## Usage

``` r
plot_spec_curve(
  x,
  ylim_lower = NULL,
  ylim_upper = NULL,
  colorblind_friendly = TRUE,
  interactive = TRUE,
  factors = NULL,
  multiverse = NULL,
  cell = NULL,
  labels = NULL,
  color_by = c("cell", "k"),
  ...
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
  with columns `b`, `ci.lb`, `ci.ub`, `pval`, `k` and one column per
  factor (see `factors`)

- ylim_lower:

  Lower limit for effect size axis. Default: NULL (the lowest confidence
  limit, minus 5% of the plotted range)

- ylim_upper:

  Upper limit for effect size axis. Default: NULL (the highest
  confidence limit, plus 5% of the plotted range)

- colorblind_friendly:

  Logical. Use colorblind-friendly palette. Default: TRUE

- interactive:

  Logical. Return interactive plotly (TRUE) or static ggplot2 (FALSE).
  Default: TRUE

- factors:

  Character vector naming the columns of the results that hold the
  which/how factor levels, drawn top to bottom in the order given.
  Names, where present, are used as the display labels (e.g.
  `c("Rater" = "rater", "Metric" = "es_metric")`). Default: `NULL`,
  which uses the `wf_*`, `ma_method` and `dependency` columns for a
  `multiverse_result` or a data frame, and the `factors` element of a
  `pre_post_multiverse`.

- multiverse:

  Optional character vector of `multiverse_id` values to draw.
  Non-equivalent (type N) factors create separate multiverses that
  answer different questions; name one here to draw its curve on its
  own. Default: `NULL`, which draws all results in one curve and warns
  if they come from more than one multiverse.

- cell:

  For an `mv_grid_result`: which specifications to draw. `NULL`
  (default) draws all specifications of the inference layer together. A
  cell id (`"comparator=cau"`) draws that principled multiverse on its
  own. Several cell ids (`c("comparator=cau", "comparator=wl")`) draw
  those multiverses together, ranked among themselves.

- labels:

  For an `mv_grid_result`: optional named character vector with the
  wording of forks and options, for example
  `c(comparator = "Comparator", wl = "Waitlist")`. Common keys of the
  package (`reml`, `ma_method`, `aggregate`, ...) already have a
  wording; anything else is shown with underscores replaced by spaces.

- color_by:

  For an `mv_grid_result`: what colour stands for. `"cell"` (default) is
  the estimand cell (the clinical question). `"k"` is the number of
  studies of a specification, dark for many and light for few, as in the
  classic plot.

- ...:

  Additional arguments (currently unused)

## Value

A plotly object if interactive = TRUE, otherwise a ggplot2 object

## Details

The specification curve consists of two aligned panels:

**Top panel:** Forest plot showing:

- Effect sizes ordered by magnitude

- 95% confidence intervals

- Color coding by number of included effect sizes

- Horizontal reference line at zero

**Bottom panel:** Specification grid showing:

- Which factors (study inclusion criteria)

- How factors (analytical choices)

- Tiles colored by number of effect sizes

- "Combined" indicates all levels included

Factor labels are automatically extracted from the multiverse setup, or
taken from the names of `factors`; unlabelled columns are shown with a
title-cased version of the column name (`ma_method`, `dependency`,
`es_metric` and `imputed_post_sd` have built-in labels). A level
starting with `"total_"` is shown as "Combined". Interactive plots
include hover tooltips with detailed information for each specification.

For the stacked results of
[`run_pre_post_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md)
the effect-size metric and the imputed-post-SD rule are drawn as
additional how factors. Any data frame with the required columns can be
plotted by naming its factor columns in `factors`, e.g. results stacked
from several calls.

## Results of the fork pipeline

For an `mv_grid_result` the figure is drawn for print. Only the
inference layer is shown. The upper panel shows each pooled effect with
its 95% confidence interval, ordered by size. The lower panel has one
block per fork and one row per option; a mark says which option a
specification used.

Colour shows the estimand cell, or the number of studies behind each
estimate (`color_by`); either way with a legend.

With `cell = NULL` all specifications are drawn together. Colour and the
first block of the lower panel say which clinical question each estimate
answers. Estimates of different questions are shown side by side, but no
summary across them is drawn. With `cell = "<cell id>"` one principled
multiverse is drawn, with the forks that vary within it; a vector of
cell ids selects several.

With `interactive = TRUE` a click on a clinical question in the legend
hides or shows its specifications in both panels, and a double click
shows that question alone. The positions on the specification axis stay
as they are; to rank a selection among itself, pass it as `cell`.

`ylim_lower` and `ylim_upper` apply as usual. `colorblind_friendly`,
`factors` and `multiverse` belong to the classic pipeline and are
ignored; the colours are always colour-blind safe.

## See also

[`plot_voe`](https://cyplessen.github.io/metaMultiverse/reference/plot_voe.md)
for vibration of effects visualization
[`run_multiverse_analysis`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_analysis.md)
and
[`run_pre_post_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md)
for generating input data

## Examples

``` r
if (FALSE) { # \dontrun{
# Basic usage
multiverse %>% plot_spec_curve()

# Static plot with custom y-axis limits
multiverse %>%
  plot_spec_curve(interactive = FALSE,
                 ylim_lower = -0.5,
                 ylim_upper = 1.5)

# Non-colorblind-friendly palette (why would you?)
multiverse %>%
  plot_spec_curve(colorblind_friendly = FALSE)

# Stacked pre/post results: the metric is drawn as a how factor
# (d holds arm-level pre/post data, see ?run_pre_post_multiverse)
mv <- run_pre_post_multiverse(d, which_factors = list(rater = "rater|E"))
plot_spec_curve(mv, interactive = FALSE)

# Any results data frame, naming (and labelling) the factor columns
plot_spec_curve(mv$results, interactive = FALSE,
                factors = c("Rater" = "rater", "Metric" = "es_metric",
                            "Method" = "ma_method"))
} # }
```
