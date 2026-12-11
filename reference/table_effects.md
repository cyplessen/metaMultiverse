# Manuscript table of effect summaries per estimand cell

Formats
[`summarize_effects`](https://cyplessen.github.io/metaMultiverse/reference/summarize_effects.md)
for a manuscript: one row per estimand cell with readable cell labels,
the number of specifications, the number of studies they include, the
median effect, the 10th to 90th percentile and the range. Numbers are
rounded and written as text, so the table can go straight into
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) or
[`write.csv()`](https://rdrr.io/r/utils/write.table.html).

## Usage

``` r
table_effects(
  result,
  cells = NULL,
  measure = c("paths", "declared", "options"),
  cell_labels = NULL,
  digits = 2,
  effect_label = "g",
  cell_header = "Estimand cell"
)
```

## Arguments

- result:

  An `mv_grid_result`.

- cells:

  Optional character vector of cell ids to restrict to.

- measure:

  Passed to
  [`summarize_effects`](https://cyplessen.github.io/metaMultiverse/reference/summarize_effects.md).
  Default `"paths"`: every specification counts once.

- cell_labels:

  Optional named character vector with the label of each estimand cell,
  as in
  [`plot_grid_spec_curve`](https://cyplessen.github.io/metaMultiverse/reference/plot_grid_spec_curve.md).
  Rows follow the order of this vector; cells without a label follow.

- digits:

  Decimal places for effect sizes. Default 2.

- effect_label:

  Symbol of the effect size in the column header. Default `"g"`.

- cell_header:

  Header of the first column. Default `"Estimand cell"`; name the
  clinical question instead where the cells differ in one decision only,
  for example `"Comparator"`.

## Value

Data frame of character columns, one row per estimand cell: the cell
label, `Specifications`, `Studies per specification` (smallest to
largest), `Median <effect>`, `10th to 90th percentile` and `Range`.

## Details

Why this exists:
[`summarize_effects()`](https://cyplessen.github.io/metaMultiverse/reference/summarize_effects.md)
returns the numbers for further computation (full precision, code keys,
one column per quantile). Every paper script rebuilt the same printed
table from it by hand.

Fork: the spread could also be reported as an interquartile range. The
10th to 90th percentile is used because
[`summarize_effects()`](https://cyplessen.github.io/metaMultiverse/reference/summarize_effects.md)
and the grid report use it, so the table matches the other output of the
package.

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
table_effects(result,
              cell_labels = c(wl = "Waitlist", cau = "Care as usual"),
              cell_header = "Comparator")
#>      Comparator Specifications Studies per specification Median g
#> 1      Waitlist              4                        14     0.60
#> 2 Care as usual              4                         9     0.40
#>   10th to 90th percentile        Range
#> 1            0.58 to 0.63 0.58 to 0.63
#> 2            0.39 to 0.41 0.39 to 0.41
# }
```
