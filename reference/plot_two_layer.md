# Two-layer uncertainty plot (p-box style)

Milliways-style display keeping the two uncertainty layers visually
distinct: the step ECDF of point estimates shows possibilistic
specification variation; the shaded envelope between the ECDFs of the
lower and upper confidence limits shows probabilistic estimation
uncertainty. Frequencies on the y axis are descriptive shares of
specifications, not probabilities of correctness.

## Usage

``` r
plot_two_layer(
  result,
  cell,
  title = NULL,
  effect_label = "Hedges' g",
  show_key = TRUE
)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Estimand cell id (one cell: effect displays never pool estimand
  cells).

- title:

  Optional title. Default `NULL`: no title.

- effect_label:

  Name of the effect size on the x axis. Default `"Hedges' g"`.

- show_key:

  Logical. Name the line and the band in a legend below the panel
  (default `TRUE`). Set to `FALSE` when the caption explains them.

## Value

A ggplot object.

## Details

The figure is styled for print
([`theme_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/theme_multiverse.md)):
no title by default, because journals set the figure title in the
caption.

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
plot_two_layer(result, "comparator=wl")

# }
```
