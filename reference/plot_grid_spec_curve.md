# Specification curve per estimand cell

Classic magnitude-ordered specification curve, faceted by estimand cell
so effect displays never mix estimands. Inference layer only.

## Usage

``` r
plot_grid_spec_curve(
  result,
  color_by = NULL,
  ci_coverage = 0.95,
  cell_labels = NULL,
  color_labels = NULL,
  color_title = NULL,
  title = NULL,
  effect_label = "Hedges' g"
)
```

## Arguments

- result:

  An `mv_grid_result`.

- color_by:

  Fork name to color points by (default dependency if present).

- ci_coverage:

  Share of the confidence limits that the y-axis must contain, between 0
  and 1 (default 0.95). The axis always contains every point estimate.
  Intervals that reach further are drawn up to the edge of the panel and
  counted in the caption; no specification is removed. Use
  `ci_coverage = 1` to show every interval in full, which is what
  versions up to 0.4.1 did.

- cell_labels:

  Optional named character vector with the facet label of each estimand
  cell. Names are either whole cell ids
  (`c("comparator=wl" = "Waitlist")`) or option keys
  (`c(wl = "Waitlist")`). Panels are drawn in the order of this vector;
  cells without a label follow.

- color_labels:

  Optional named character vector with the legend label of each option
  of the `color_by` fork (`c(aggregate = "Aggregated per study")`).

- color_title:

  Legend title. Default: the wording of the `color_by` fork.

- title:

  Optional title. Default `NULL`: no title.

- effect_label:

  Name of the effect size on the y axis. Default `"Hedges' g"`.

## Value

A ggplot object.

## Details

The figure is styled for print
([`theme_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/theme_multiverse.md)):
no title by default, because journals set the figure title in the
caption; colour-blind safe colours; points and intervals that stay
visible at column width; and readable labels instead of the keys used in
the code. Estimators, dependency strategies and the built-in forks have
a wording (`reml` is shown as "REML"). Other keys are shown with
underscores replaced by spaces (`all_controls` becomes "All controls");
pass `cell_labels` and `color_labels` for full wording.

## Examples

``` r
# \donttest{
dat <- simulate_multiverse_data(n_studies = 30, seed = 1)
cfg <- domain_config(
  domain = "example",
  forks = list(
    fork("comparator", type = "data", decision = "changes_question",
         family = "clinical", column = "comparator",
         levels = list(wl = "wl", cau = "cau"),
         justification = "Control condition changes the question"),
    fork("ma_method", type = "analysis", decision = "uncertain",
         family = "analytic", levels = c("reml", "pm"),
         justification = "Both estimators are defensible"),
    fork("dependency", type = "analysis", decision = "uncertain",
         family = "analytic", levels = c("aggregate", "select_max"),
         justification = "Both ways to handle dependent effects are defensible")
  ),
  estimand = list(population = "simulated adults",
                  intervention = "simulated treatment",
                  outcome = "symptoms", timepoint = "post-treatment")
)
result <- run_multiverse_grid(build_specification_grid(cfg, dat),
                              progress = FALSE)
plot_grid_spec_curve(
  result,
  color_by = "ma_method",
  cell_labels = c(wl = "Waitlist", cau = "Care as usual"),
  color_labels = c(reml = "REML", pm = "Paule-Mandel"),
  color_title = "Estimator"
)

# }
```
