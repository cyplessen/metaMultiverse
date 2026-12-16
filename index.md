# metaMultiverse

> **Principled multiverse meta-analysis in R**

A meta-analysis rests on many decisions: which studies to include, how
to handle several effect sizes from one study, which estimator to use.
`metaMultiverse` runs every defensible combination of these decisions
and shows how much the result depends on them.

The documentation, with tutorials and a reference for every function, is
at <https://cyplessen.github.io/metaMultiverse/>.

## What the package does

- **Declares decisions as forks.** Every decision gets a ruling
  (equivalent, uncertain, changes the question, indefensible) and a
  written justification.
- **Never pools across clinical questions.** Decisions that change the
  question (for example waitlist versus care as usual) define separate
  estimand cells, and summaries are reported per cell.
- **Runs many estimators.** Fixed effect, REML, Paule-Mandel,
  Knapp-Hartung intervals, PET-PEESE, p-uniform\*, UWLS, WAAP,
  three-level models, robust variance estimation and Bayesian
  meta-analysis. You can register your own.
- **Keeps a record.** Every specification that could not be estimated is
  listed with its reason in an attrition ledger.
- **Says where the spread comes from.** Variance attribution per fork,
  paired contrasts between two levels of a fork, and a study-level
  bootstrap that separates the spread between specifications from
  sampling noise.
- **Plots the result.** Specification curves, vibration-of-effects plots
  and a two-layer plot of sampling and specification uncertainty.
- **Computes effect sizes from pre/post data**, with the effect-size
  metric varied as one more decision.

## Installation

Install the current version from
[R-universe](https://cyplessen.r-universe.dev/metaMultiverse). This
needs no extra package, and on Windows and macOS it installs a
ready-built binary:

``` r

install.packages(
  "metaMultiverse",
  repos = c("https://cyplessen.r-universe.dev", "https://cloud.r-project.org")
)
```

Or install from GitHub:

``` r

# install.packages("remotes")
remotes::install_github("cyplessen/metaMultiverse")
```

For a paper, install a fixed release from GitHub, so that the analysis
can be repeated with exactly the same code:

``` r

remotes::install_github("cyplessen/metaMultiverse@v0.4.4")
```

## Two pipelines

The package has two ways to describe a multiverse. Both stay supported.

|  | Fork pipeline | Classic pipeline |
|----|----|----|
| Entry point | [`fork()`](https://cyplessen.github.io/metaMultiverse/reference/fork.md) and [`domain_config()`](https://cyplessen.github.io/metaMultiverse/reference/domain_config.md) | [`define_factors()`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md) |
| Decisions | Named forks with a ruling and a justification | Columns named `wf_1`, `wf_2`, … with a letter E, U or N |
| Runs with | [`build_specification_grid()`](https://cyplessen.github.io/metaMultiverse/reference/build_specification_grid.md), [`run_multiverse_grid()`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_grid.md) | [`create_multiverse_specifications()`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md), [`run_multiverse_analysis()`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_analysis.md) |
| Use it for | New analyses | Existing analyses and quick exploration |

New features go into the fork pipeline. The classic pipeline receives
bug fixes only.

## Quick start: fork pipeline

The example uses simulated data, so it runs as it stands.

``` r

library(metaMultiverse)

dat <- simulate_multiverse_data(n_studies = 40, es_per_study = 1:2, seed = 7)

cfg <- domain_config(
  domain = "simulated_demo",
  forks = list(
    # Waitlist and care as usual are different clinical questions,
    # so each one becomes its own estimand cell.
    fork("comparator", type = "data", decision = "changes_question",
         family = "clinical", column = "comparator",
         levels = list(wl = "wl", cau = "cau"),
         reference = "wl",
         justification = "The control condition changes the clinical question"),
    fork("ma_method", type = "analysis", decision = "uncertain",
         levels = c("reml", "pm", "pet-peese"), reference = "reml",
         justification = "Defensible estimators; ranking unresolved"),
    fork("dependency", type = "analysis", decision = "uncertain",
         levels = c("aggregate", "select_max"), reference = "aggregate",
         justification = "Both are defensible ways to handle dependent effect sizes"),
    # An indefensible option is kept out of the inference and only shown
    # in the bias layer, next to the reference specification.
    fork("model_type", type = "analysis", decision = "indefensible",
         levels = c("random_effects", "fixed_effect"),
         reference = "random_effects",
         overrides = list(fixed_effect = list(ma_method = "fe")),
         justification = "Fixed effect under heterogeneity; bias layer only")
  ),
  estimand = list(population = "simulated adults",
                  intervention = "simulated psychotherapy",
                  outcome = "symptoms", timepoint = "post-treatment")
)

grid   <- build_specification_grid(cfg, dat)
result <- run_multiverse_grid(grid, progress = FALSE)

summarize_effects(result)     # median and range of the estimates per cell
attrition_summary(result)     # how many specifications were planned, run, lost

# figures and tables come styled for a manuscript; labels replace code keys
comparator_labels <- c(wl = "Waitlist", cau = "Care as usual")
plot_grid_spec_curve(result, cell_labels = comparator_labels)
plot_two_layer(result, "comparator=cau")
table_effects(result, cell_labels = comparator_labels,
              cell_header = "Comparator")
```

A longer worked example, from simulated data to the figures and tables
of a manuscript, is installed with the package:
`source(system.file("examples", "use_case.R", package = "metaMultiverse"), echo = TRUE)`.

This gives 12 specifications for inference (2 cells x 3 estimators x 2
dependency strategies) and 4 for the bias layer. `result$results` has
one row per specification. The columns `ma_method_used` and
`dependency_used` state what was actually run, which matters in the bias
layer where a fork level can override the estimator.

### Where does the spread come from?

``` r

# Share of the spread within one cell that each fork accounts for
attribute_variance(result, cell = "comparator=cau")

# One estimator against the reference on identical trials: every
# specification is paired with the one that differs only in this fork
contrast <- fork_contrast(result, fork = "ma_method", level = "pet-peese")
contrast$summary

# Split the total spread into between questions and within questions
partition_divergence(result)
```

### How much of the spread is sampling noise?

Estimates from different specifications differ partly because each one
is estimated with error. The bootstrap draws studies with replacement,
reruns the whole grid and reports the spread that remains after this
noise is removed.

``` r

boot <- bootstrap_multiverse(result, n_replicates = 500, seed = 1)
boot_specification_sd(boot, cell = "comparator=cau")
```

Use `cores` to run replicates in parallel.
[`boot_interval()`](https://cyplessen.github.io/metaMultiverse/reference/boot_interval.md)
gives an interval for any other summary of a result.

### More options

- `fork(weights = , groups = )` declares how much weight each option
  gets.
  [`summarize_effects()`](https://cyplessen.github.io/metaMultiverse/reference/summarize_effects.md),
  [`attribute_variance()`](https://cyplessen.github.io/metaMultiverse/reference/attribute_variance.md)
  and others take `measure = "declared"`, `"options"` or `"paths"`. See
  [`?spec_weights`](https://cyplessen.github.io/metaMultiverse/reference/spec_weights.md).
- `domain_config(min_studies_by_method = c("pet-peese" = 10))` sets a
  higher minimum number of studies for single estimators. This
  unbalances the grid; for a primary analysis keep one minimum and use
  [`fork_contrast()`](https://cyplessen.github.io/metaMultiverse/reference/fork_contrast.md).
- `overrides = list(<level> = list(dependency = "ignore"))` in an
  indefensible fork shows, in the bias layer, what happens when the
  dependency between effect sizes is ignored.
- `plot_grid_spec_curve(ci_coverage = 0.95)` keeps the plot readable
  when one interval is very wide. `ci_coverage = 1` shows every interval
  in full.
- [`validate_domain_config()`](https://cyplessen.github.io/metaMultiverse/reference/validate_domain_config.md),
  [`warrant_table()`](https://cyplessen.github.io/metaMultiverse/reference/warrant_table.md),
  [`fragility_metrics()`](https://cyplessen.github.io/metaMultiverse/reference/fragility_metrics.md),
  [`lookup_spec()`](https://cyplessen.github.io/metaMultiverse/reference/lookup_spec.md)
  and
  [`report_grid_result()`](https://cyplessen.github.io/metaMultiverse/reference/report_grid_result.md)
  are shown in
  [`vignette("eunx-workflow")`](https://cyplessen.github.io/metaMultiverse/articles/eunx-workflow.md).

## Quick start: classic pipeline

``` r

library(metaMultiverse)
library(dplyr)

data("data_digDep")

results <- data_digDep %>%
  check_data_multiverse() %>%                    # 1. Validate data
  define_factors(                                # 2. Define the decisions
    Population = "wf_3|E",                       #    E = equivalent options
    Guidance = "wf_2|U"                          #    U = uncertain which is best
  ) %>%
  create_multiverse_specifications(              # 3. Generate all combinations
    ma_methods = c("fe", "reml", "pm"),
    dependencies = c("aggregate", "select_max")
  ) %>%
  run_multiverse_analysis()                      # 4. Run all analyses

plot_spec_curve(results)
plot_voe(results)
```

The run prints the factor setup and the size of the grid (180
specifications for this example). Of these, 108 are unique meta-analyses
with at least five studies; the others are skipped, and each skipped or
failed specification is listed with its reason in
`results$multiverse_warnings`.

In the classic pipeline a factor is typed with a letter:

| Type | Meaning | Effect |
|----|----|----|
| **E** (equivalent) | Options are interchangeable | Varied within one multiverse |
| **U** (uncertain) | Unclear which option is best | Varied within one multiverse |
| **N** (non-equivalent) | Options answer different questions | Separate multiverses |

Factor levels can be grouped:

``` r

results <- data_digDep %>%
  check_data_multiverse() %>%
  define_factors(
    Population = "wf_3|E",
    Guidance = list(
      column = "wf_2",
      decision = "U",
      groups = list(
        guided = "guided",
        minimal = c("minimal to no support", "automated encouragement"),
        human_support = "human encouragement"
      )
    )
  ) %>%
  create_multiverse_specifications(
    ma_methods = c("fe", "reml"),
    dependencies = "aggregate"
  ) %>%
  run_multiverse_analysis()
```

## Available methods

[`list_ma_methods()`](https://cyplessen.github.io/metaMultiverse/reference/list_ma_methods.md)
shows what is registered in the current session.

### Standard meta-analysis

- `fe` - Fixed effect
- `reml` - Restricted maximum likelihood with the Knapp-Hartung interval
  (never narrower than the normal-theory interval)
- `pm` - Paule-Mandel
- `hk-sj` - Hartung-Knapp interval with Sidik-Jonkman heterogeneity

### Publication bias correction

- `pet-peese` - PET-PEESE
- `pet-peese-corrected` - PET-PEESE with negative estimates set to 0
- `p-uniform` - p-uniform\*
- `uwls` - Unrestricted weighted least squares
- `waap` - Weighted average of adequately powered studies

### Dependency modelling

- `three-level` - Three-level meta-analysis
- `rve` - Robust variance estimation

### Bayesian

- `bayesmeta` - Bayesian meta-analysis (slow, optional)

### Registered on demand

Call
[`register_metafor_estimators()`](https://cyplessen.github.io/metaMultiverse/reference/register_metafor_estimators.md)
once per session to add:

- `dl` - DerSimonian-Laird
- `dl_hk`, `reml_hk`, `pm_hk` - DerSimonian-Laird, REML and Paule-Mandel
  with the Knapp-Hartung interval
  (`metafor::rma(method = ..., test = "knha")`)
- `reml_z` - REML with the normal-theory (z) interval, which is what
  `reml` computed up to version 0.4.1

They are not registered at load so that the default method set (all
registered methods) stays the same for existing analyses. Your own
estimator can be added with
[`register_ma_method()`](https://cyplessen.github.io/metaMultiverse/reference/register_ma_method.md).

**How the Knapp-Hartung (HK) interval works.** The pooled estimate stays
the same; only its standard error, interval and p-value change. The
variance of the pooled estimate is rescaled by how much the studies
actually scatter around it, and the interval uses a t-distribution with
k - 1 degrees of freedom instead of the normal distribution. This gives
honest intervals when there are few studies. When the studies agree very
closely the HK interval can become narrower than the standard one; the
built-in `reml` uses metafor’s `test = "adhoc"`, which rules that out by
never letting the adjustment shrink the standard error, so its interval
is never narrower than that of `reml_z`. The method is also known as
HKSJ because Sidik and Jonkman described the same interval; this does
not involve the Sidik-Jonkman heterogeneity estimator, which only
`hk-sj` uses. The former keys `dl_hksj`, `reml_hksj` and `pm_hksj` still
work with a warning. See
[`?register_metafor_estimators`](https://cyplessen.github.io/metaMultiverse/reference/register_metafor_estimators.md).

> **Changed in 0.4.2.** `reml` now reports the Knapp-Hartung interval.
> Point estimates are the same as in 0.4.1, but standard errors,
> confidence intervals and p-values of every `reml` specification
> differ. Use `reml_z` to reproduce earlier results. See the
> [changelog](https://cyplessen.github.io/metaMultiverse/NEWS.md).

## Pre/post (change-score) data

When trials report arm-level pre/post means and SDs rather than a
finished effect size, the effect-size metric is itself an analytical
decision.
[`run_pre_post_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md)
runs the classic pipeline once per metric and stacks the results:

``` r

d <- data.frame(
  study = paste("Study", 1:8),
  n_1 = c(30, 40, 25, 50, 20, 35, 45, 28), n_2 = c(32, 38, 27, 48, 22, 33, 44, 30),
  pre_1_m = c(24, 22, 25, 23, 26, 21, 24, 22), pre_1_sd = 6,
  pre_2_m = c(23, 23, 24, 23, 25, 22, 24, 23), pre_2_sd = 6,
  post_1_m = c(14, 12, 15, 13, 16, 11, 14, 12), post_1_sd = 8,
  post_2_m = c(13, 12, 12, 13, 14, 12, 13, 11), post_2_sd = 8,
  rater = rep(c("clinician", "self"), 4)
)

register_metafor_estimators()   # adds dl, dl_hk, reml_hk, pm_hk, reml_z

mv <- run_pre_post_multiverse(
  d,
  which_factors = list(rater = "rater|E"),
  es_grid = data.frame(
    es_metric = c("post_smd", "change_smd_r0.5", "smc_r0.5"),
    imputed_post_sd = "borrow"
  ),
  ma_methods = c("reml", "dl_hk"),
  dependencies = "aggregate",
  k_smallest_ma = 3
)

head(mv$results[, c("es_metric", "rater", "ma_method", "b", "ci.lb", "ci.ub", "k_studies")])

# The metric and imputed-post-SD rule are drawn as how factors
plot_spec_curve(mv, interactive = FALSE)
plot_voe(mv, cutoff = 3, factors = mv$factors)
```

Metrics: `post_smd` (post-test SMD), `change_smd_r<r>` (SMD of change
scores, change SD imputed under pre-post correlation `r` unless
reported), `smc_r<r>` (standardized mean change, Becker 1988) and
`adjusted_post_smd` (reported adjusted difference where available).
`imputed_post_sd` (`borrow`, `exclude`, `change_smd`) controls how
studies without a reported post SD enter the post-test metrics.
[`compute_pre_post_es()`](https://cyplessen.github.io/metaMultiverse/reference/compute_pre_post_es.md)
gives the per-study `yi`/`vi` for a single metric.

## Shiny app

A point-and-click interface for the classic pipeline, with data upload,
factor groupings, interactive plots and a results table:

``` r

shiny::runApp(system.file("shiny", package = "metaMultiverse"))
```

## Documentation

``` r

# Introduction to the classic pipeline
vignette("getting-started", package = "metaMultiverse")

# Theory and practice of multiverse meta-analysis
vignette("multiverse-theory-practice-IMPROVED", package = "metaMultiverse")

# Fork pipeline: rulings, estimand cells, attrition ledger, variance
# attribution, paired contrasts and the bootstrap
vignette("eunx-workflow", package = "metaMultiverse")
```

Changes between versions are listed in the
[changelog](https://cyplessen.github.io/metaMultiverse/NEWS.md).

## Citation

Please cite the package with the version you used.
`citation("metaMultiverse")` prints the entry for the installed version.

``` bibtex
@Manual{plessen_metamultiverse,
  title  = {{metaMultiverse}: Principled Multiverse Meta-Analysis in {R}},
  author = {Constantin Yves Plessen},
  year   = {2026},
  note   = {R package version 0.4.4},
  url    = {https://github.com/cyplessen/metaMultiverse},
  doi    = {10.5281/zenodo.22705834}
}
```

Related work:

> Plessen, C. Y., Panagiotopoulou, O. M., Tong, L., Ciharova, M., &
> Cuijpers, P. (2024). Digital mental health interventions for the
> treatment of depression: A multiverse meta-analysis. *Journal of
> Affective Disorders, 369*, 1031-1044.
> [doi:10.1016/j.jad.2024.10.018](https://doi.org/10.1016/j.jad.2024.10.018)

> Plessen, C. Y. (2024). *Exploring robustness in meta-analytic
> research: A multiverse approach* (Doctoral dissertation). Vrije
> Universiteit Amsterdam.

## Key references

- Del Giudice, M., & Gangestad, S. W. (2021). A traveler’s guide to the
  multiverse. *Advances in Methods and Practices in Psychological
  Science, 4*(1), 1-15.
- Steegen, S., et al. (2016). Increasing transparency through a
  multiverse analysis. *Perspectives on Psychological Science, 11*(5),
  702-712.
- Simonsohn, U., Simmons, J. P., & Nelson, L. D. (2020). Specification
  curve analysis. *Nature Human Behaviour, 4*(11), 1208-1214.
- Voracek, M., Kossmeier, M., & Tran, U. S. (2019). Which data to
  meta-analyze, and how? *Zeitschrift für Psychologie, 227*(1), 64-82.

## Contributing

Contributions are welcome. See the [contributing
guide](https://cyplessen.github.io/metaMultiverse/CONTRIBUTING.md) for
how to report problems, set up a development environment and propose
changes, and the [code of
conduct](https://cyplessen.github.io/metaMultiverse/CODE_OF_CONDUCT.md).

The package is maintained by Constantin Yves Plessen (University of
Graz). Questions, bug reports and feature requests go to the [issue
tracker](https://github.com/cyplessen/metaMultiverse/issues). Open
issues are reviewed at least once per quarter; bug reports are handled
sooner where possible. Design decisions are made by the maintainer and
discussed in the open in issues and pull requests. Releases follow
semantic versioning and are listed in the
[changelog](https://cyplessen.github.io/metaMultiverse/NEWS.md).

``` r

devtools::install_dev_deps()   # development dependencies
devtools::test()               # run the tests
devtools::document()           # rebuild the documentation
devtools::check()              # R CMD check
```

## License

MIT License, see the
[LICENSE](https://cyplessen.github.io/metaMultiverse/LICENSE.md) file.

## Contact

Constantin Yves Plessen,
[constantinyvesplessen.com](https://constantinyvesplessen.com),
[@cyplessen](https://github.com/cyplessen) on GitHub.
