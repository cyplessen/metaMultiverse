# Manuscript table of the variance attribution per estimand cell

Runs
[`attribute_variance`](https://cyplessen.github.io/metaMultiverse/reference/attribute_variance.md)
in each estimand cell and formats the result for a manuscript: one row
per cell and decision, with the spread the decision produces on its own,
the spread including its interactions (both in effect-size units), and
its Shapley share of the variance between specifications in percent.

## Usage

``` r
table_attribution(
  result,
  cells = NULL,
  measure = c("declared", "options", "paths"),
  combine = NULL,
  fork_order = NULL,
  cell_labels = NULL,
  fork_labels = NULL,
  digits = 2,
  effect_label = "g",
  cell_header = "Estimand cell"
)
```

## Arguments

- result:

  An `mv_grid_result`.

- cells:

  Optional character vector of cell ids. Default: every cell of the
  inference layer.

- measure, combine, fork_order:

  Passed to
  [`attribute_variance`](https://cyplessen.github.io/metaMultiverse/reference/attribute_variance.md).

- cell_labels:

  Optional named character vector with the label of each estimand cell,
  as in
  [`plot_grid_spec_curve`](https://cyplessen.github.io/metaMultiverse/reference/plot_grid_spec_curve.md).
  Rows follow the order of this vector; cells without a label follow.

- fork_labels:

  Optional named character vector with the label of each decision
  (`c(ma_method = "Estimator")`), including names created by `combine`.
  Forks the package defines have a wording (`ma_method` is shown as
  "Estimator"); other decisions without a label are shown with
  underscores replaced by spaces.

- digits:

  Decimal places for the spread. Default 2. Shares are whole
  percentages.

- effect_label:

  Symbol of the effect size in the column headers. Default `"g"`.

- cell_header:

  Header of the first column. Default `"Estimand cell"`.

## Value

Data frame of character columns, one row per cell and decision: the cell
label, `Decision`, `Options`, `SD alone (<effect>)`,
`SD with interactions (<effect>)` and `Share of variance (%)`.

## Details

Warnings of
[`attribute_variance()`](https://cyplessen.github.io/metaMultiverse/reference/attribute_variance.md)
(decisions that cannot be told apart) are passed on, not hidden: they
say how far the shares can be trusted and belong in the table note.

Fork: the table could show first-order or total shares instead of
Shapley shares. Shapley shares are shown because they are the only ones
that add up to 100% within a cell when not every combination of options
exists.

## Examples

``` r
# \donttest{
dat <- simulate_multiverse_data(n_studies = 40, seed = 1)
cfg <- domain_config(
  domain = "example",
  forks = list(
    fork("comparator", type = "data", decision = "changes_question",
         family = "clinical", column = "comparator",
         levels = list(wl = "wl", cau = "cau"),
         justification = "Control condition changes the question"),
    fork("rob_exclusion", type = "data", decision = "uncertain",
         family = "analytic", column = "rob",
         levels = list(keep_all = c(0, 1), low_rob_only = 0),
         justification = "Both study sets are defensible"),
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
table_attribution(result,
                  fork_labels = c(rob_exclusion = "Risk of bias",
                                  ma_method = "Estimator"))
#>   Estimand cell               Decision Options SD alone (g)
#> 1           CAU           Risk of bias       2         0.00
#> 2           CAU              Estimator       2         0.00
#> 3           CAU Dependent effect sizes       2         0.01
#> 4            WL           Risk of bias       2         0.01
#> 5            WL              Estimator       2         0.00
#> 6            WL Dependent effect sizes       2         0.02
#>   SD with interactions (g) Share of variance (%)
#> 1                     0.00                     2
#> 2                     0.00                     0
#> 3                     0.01                    98
#> 4                     0.01                    29
#> 5                     0.00                     0
#> 6                     0.02                    71
# }
```
