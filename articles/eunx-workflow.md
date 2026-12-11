# Plain-language decision rulings: estimand-aware multiverse meta-analysis

``` r

library(metaMultiverse)
```

This vignette demonstrates the estimand-aware multiverse workflow on
simulated data: plain-language fork rulings (with E/U/N/X letter
aliases), per-domain configs with warrants, load-time validation, the
crossed estimand grid, execution with full traceability, plausibility
flagging, fragility metrics, and reporting.

## Decision rulings

Every analytic or clinical decision (“fork”) gets an individual
plain-language ruling (letter aliases from the source framework are
accepted everywhere):

``` r

knitr::kable(decision_crosswalk())
```

| ruling | alias | handling | lineage |
|:---|:---|:---|:---|
| equivalent | E | varies within the grid; movement checked against the equivalence_margin | their Type E (identical) |
| uncertain | U | varies within the grid; tracked as metadata, variance attributed | their Type U definition; handling differs (they split, we track) |
| changes_question | N | splits the analysis into estimand cells; effects never pooled across | their effect-nonequivalence; their ‘separate analyses’ formalized |
| indefensible | X | excluded from inference; bias layer only, distortion quantified | their/Simonsohn’s exclusion of inferior options, quantified |
| settled | (fixed_decisions) | not varied; warrant states why; alternatives go to the bias layer | their Type N quality case: fix to the best-justified option |

- **equivalent** (alias E): defensible alternatives expected to be
  interchangeable. Varied within the multiverse; movement beyond a
  declared equivalence margin is flagged for reclassification.
- **uncertain** (alias U): defensible alternatives that plausibly
  matter, but the literature cannot yet rank them. Varied within the
  multiverse and tracked as metadata.
- **changes_question** (alias N): levels answer *different clinical
  questions*. Crossing question-changing forks defines the **estimand
  cells** of the grid; effect summaries are never pooled across cells.
- **indefensible** (alias X): historically used but not defensible;
  excluded from inference, quantified separately in the
  bias-decomposition layer.

This adapts Del Giudice & Gangestad’s (2021) framework, in which N-type
decisions are fixed to the best option and U-type decisions split into
separate multiverses. Here the split criterion is the *estimand*: N
forks split because they change the clinical question; U forks vary
within because they do not. The reclassification pathway (groundwork
moves U forks to fixed decisions, their inferior alternatives to X) is
the same.

## A simulated domain

``` r

dat <- simulate_multiverse_data(n_studies = 40, es_per_study = 1:2, seed = 7)
head(dat)
#>      study es_id        yi         vi comparator format rob n_arm
#> 1 study_01     1 0.4867856 0.01919796        cau    grp   0   106
#> 2 study_02     2 0.6115312 0.05785008      other    grp   0    36
#> 3 study_03     3 0.5153353 0.04555043      other    grp   0    45
#> 4 study_04     4 0.6736333 0.01786242         wl    grp   1   116
#> 5 study_04     5 0.5223422 0.01786242         wl    grp   1   116
#> 6 study_05     6 0.9935358 0.04266886         wl    ind   1    50
```

Flag implausible effect sizes (Harrer et al. 2025). The reference
distribution is an explicit choice; missing risk-of-bias ratings count
as high risk by project convention:

``` r

dat <- add_plausibility_flags(dat, high_rob = dat$rob == 1, reference = "all")
table(dat$flag_profile)
#> 
#> 000 001 010 011 
#>  44  11   2   2
```

## Config with warrants

``` r

cfg <- domain_config(
  domain = "simulated_demo",
  forks = list(
    fork("comparator", type = "data", decision = "changes_question",
         family = "clinical",
         column = "comparator",
         levels = list(wl = "wl", cau = "cau",
                       all_controls = c("wl", "cau", "other")),
         reference = "all_controls",
         justification = list(
           basis = "citation",
           text = "Control condition changes the clinical question",
           citation = "Cuijpers et al. 2019")),
    plausibility_fork(),
    fork("ma_method", type = "analysis", decision = "uncertain",
         family = "analytic",
         levels = c("reml", "pm"), reference = "reml",
         justification = "Both defensible tau2 estimators; ranking unresolved"),
    fork("dependency", type = "analysis", decision = "uncertain",
         family = "analytic",
         levels = c("aggregate", "modeled"), reference = "aggregate",
         justification = "Both defensible dependency strategies"),
    fork("model_type", type = "analysis", decision = "indefensible",
         family = "analytic",
         levels = c("random_effects", "fixed_effect"),
         reference = "random_effects",
         overrides = list(fixed_effect = list(ma_method = "fe")),
         justification = list(
           basis = "citation",
           text = "Fixed-effect under clear heterogeneity is indefensible;
                   quantified in the bias layer only",
           citation = "Borenstein et al. 2010"))
  ),
  estimand = list(population = "simulated adults",
                  intervention = "simulated psychotherapy",
                  outcome = "symptoms", timepoint = "post-treatment"),
  fixed_decisions = list(
    effect_metric = list(
      value = "Hedges' g",
      justification = list(basis = "citation",
                           text = "Standard small-sample-corrected SMD",
                           citation = "Hedges 1981"))
  )
)
cfg
#> <domain_config> simulated_demo
#>   estimand: population = simulated adults; intervention = simulated psychotherapy; outcome = symptoms; timepoint = post-treatment
#>   - comparator [changes_question/clinical, data]
#>   - plausibility [uncertain/analytic, data]
#>   - ma_method [uncertain/analytic, analysis]
#>   - dependency [uncertain/analytic, analysis]
#>   - model_type [indefensible/analytic, analysis]
#>   min_studies: 5 (strict: 10)
```

The warrant table is generated automatically – no fork exists without a
machine-readable justification:

``` r

warrant_table(cfg)[, c("element", "name", "decision", "family", "basis")]
#>          element          name         decision   family                 basis
#> 1           fork    comparator changes_question clinical              citation
#> 2           fork  plausibility        uncertain analytic              citation
#> 3           fork     ma_method        uncertain analytic convention-unresolved
#> 4           fork    dependency        uncertain analytic convention-unresolved
#> 5           fork    model_type     indefensible analytic              citation
#> 6 fixed_decision effect_metric            fixed     <NA>              citation
```

A preregisterable, time-stamped export of configs + warrants + estimand
declarations is available via `export_prereg_config(cfg, "prereg.qmd")`.

## Validation and the availability matrix

Configs are validated against the data at load time; absent levels are
informative errors, small strata are set aside as too_few_studies
(min_studies = 5, strict rerun at 10), and levels with identical
realized subsets are marked as duplicates rather than pretending to
vary:

``` r

v <- validate_domain_config(cfg, dat)
v$fork_status
#>           fork         decision   family n_levels_requested n_levels_viable
#> 1   comparator changes_question clinical                  3               3
#> 2   dependency        uncertain analytic                  2               2
#> 3    ma_method        uncertain analytic                  2               2
#> 4   model_type     indefensible analytic                  2               2
#> 5 plausibility        uncertain analytic                  7               5
#>   status
#> 1 varies
#> 2 varies
#> 3 varies
#> 4 varies
#> 5 varies
```

## The crossed estimand grid

One grid per domain: question-changing fork levels define estimand
cells; equivalent/uncertain and analysis forks vary within cells;
indefensible forks run only in the bias layer against the reference
specification:

``` r

grid <- build_specification_grid(cfg, dat)
summary(grid)
#> <specification grid> simulated_demo
#>   estimand cells: 3
#>   inference specs (defined): 30  [planned before viability/compatibility: 84]
#>   bias-layer specs: 6
```

## Execution with full traceability

``` r

res <- run_multiverse_grid(grid, rho = 0.6, progress = FALSE)
attrition_summary(res)
#>                   stage  n
#> 1               planned 84
#> 2               defined 30
#> 3 lost: too few studies  0
#> 4      lost: estimation  0
#> 5             converged 30
```

Every estimate is traceable: `lookup_spec(res, spec_id)` returns the
spec definition, estimand declaration, fork warrants, result, audit
flags, and attrition entries.

## Effect summaries respect the two-layer rule

``` r

summarize_effects(res)
#>                   cell_id n_specs  median_b       q10       q90     min_b
#> 1 comparator=all_controls      10 0.5056056 0.4999799 0.5162193 0.4990374
#> 2          comparator=cau      10 0.4315811 0.4182708 0.4605428 0.4175834
#> 3           comparator=wl      10 0.5894770 0.5454001 0.6051429 0.5448526
#>       max_b sign_consistency
#> 1 0.5162715                1
#> 2 0.4605428                1
#> 3 0.6055400                1
```

Pooling effects across estimand cells is refused at runtime:

``` r

assert_single_estimand(res$results, "a pooled median")
#> Error:
#> ! Refusing to compute a pooled median across 3 estimand cells (comparator=wl; comparator=cau; comparator=all_controls): pooled effect summaries across different estimands are not defensible (two-layer rule). Summarize per cell, or use summarize_divergence() for labeled between-estimand comparisons.
```

Divergence between cells is its own labeled quantity:

``` r

str(summarize_divergence(res), max.level = 1)
#> List of 3
#>  $ cell_summaries          :'data.frame':    3 obs. of  8 variables:
#>  $ between_cell_differences:'data.frame':    3 obs. of  3 variables:
#>  $ variance_between_share  : num 0.922
```

## Fragility metrics (within a fixed clinical question)

``` r

fragility_metrics(res, cell = "comparator=cau")
#> $m1
#>           fork n_options      sigma_g n_specs
#> 1 plausibility         5 0.0189910883      10
#> 2    ma_method         2 0.0003774302      10
#> 
#> $m2
#>         v_spec     med_se2    spec_i2 range_in_se n_specs
#> 1 0.0003206901 0.005101551 0.05914346   0.6004977      10
#> 
#> $m3
#>    mid prop_above_mid n_specs
#> 1 0.24              1      10
#> 
#> $m4
#>   flat fork_balanced delta
#> 1    1             1     0
#> 
#> $m5
#>     fixed_fork    spec_i2 n_specs
#> 1         none 0.05914346      10
#> 2 plausibility         NA       2
#> 3    ma_method 0.06681905       5
```

M2 (specification-I^2) is the provisional primary metric: it expresses
analytic divergence relative to sampling uncertainty, so “fragile”
cannot be an artifact of a small, noisy database. Equivalent-ruled forks
that move estimates beyond their equivalence margin – and any fork
dominating the variance – are escalated for reclassification:

``` r

check_fork_tolerances(res, cell = "comparator=cau")
#>           fork  decision      sigma_g equivalence_margin exceeds_margin
#> 1 plausibility uncertain 0.0189910883                 NA          FALSE
#> 2    ma_method uncertain 0.0003774302                 NA          FALSE
#>   dominates escalate
#> 1      TRUE     TRUE
#> 2     FALSE    FALSE
```

## Where the spread comes from

[`attribute_variance()`](https://cyplessen.github.io/metaMultiverse/reference/attribute_variance.md)
splits the spread of the estimates within one cell among the forks. The
shares add up to the total variance, so they can be read as “this much
of the disagreement between specifications is due to this decision”:

``` r

attribute_variance(res, cell = "comparator=cau")[
  , c("fork", "n_options", "sd_total", "share_shapley")]
#>           fork n_options    sd_total share_shapley
#> 1 plausibility         5 0.016986756  0.9997173036
#> 2    ma_method         2 0.000303245  0.0002826964
```

[`fork_contrast()`](https://cyplessen.github.io/metaMultiverse/reference/fork_contrast.md)
compares one level of a fork with its reference level. Each
specification is paired with the one that is identical on every other
fork in the same cell, so the two estimators are compared on the same
trials:

``` r

contrast <- fork_contrast(res, fork = "ma_method", level = "pm")
contrast$summary
#>                   cell_id n_pairs n_unpaired_level n_unpaired_reference
#> 1           comparator=wl       5                0                    0
#> 2          comparator=cau       5                0                    0
#> 3 comparator=all_controls       5                0                    0
#>   median_difference min_difference max_difference
#> 1      4.913311e-05  -0.0002532870   6.083412e-04
#> 2     -7.637239e-04  -0.0007714536  -1.811016e-04
#> 3     -5.484934e-05  -0.0016116748   5.791636e-05
```

[`partition_divergence()`](https://cyplessen.github.io/metaMultiverse/reference/partition_divergence.md)
splits the total spread into a part between clinical questions and a
part within them. Cells that overlap (here `all_controls` contains the
other two) are left out, because their estimates share trials:

``` r

partition_divergence(res)[c("sd_between", "sd_within", "between_share")]
#> $sd_between
#> [1] 0.06917065
#> 
#> $sd_within
#> [1] 0.01968221
#> 
#> $between_share
#> [1] 0.9250983
```

## How much of the spread is sampling noise

Two specifications differ partly because each estimate carries sampling
error.
[`bootstrap_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/bootstrap_multiverse.md)
draws studies with replacement, rebuilds the grid and reruns every
specification.
[`boot_specification_sd()`](https://cyplessen.github.io/metaMultiverse/reference/boot_specification_sd.md)
then reports the spread between specifications that remains once the
noise is removed. The example uses few replicates to keep the vignette
fast; use 500 or more in an analysis:

``` r

boot <- bootstrap_multiverse(res, n_replicates = 30, seed = 1)
boot_specification_sd(boot, cell = "comparator=cau")
#>          cell_id sd_observed sd_corrected ci_low    ci_high noise_share n_valid
#> 1 comparator=cau  0.01698885            0      0 0.02402545           1      30
```

## Report

``` r

report <- report_grid_result(res)
```

The report leads with the justified specification count, labels all
frequencies as descriptive, includes the worst-universe audit, the bias
layer, the attrition table, and the warrant table.

## Figures and tables for a manuscript

Figures come out styled for print: no title (journals put it in the
caption), colour-blind safe colours and a plain theme,
[`theme_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/theme_multiverse.md).
Keys the package defines are shown as words (`reml` as “REML”,
`ma_method` as “Estimator”). Your own keys (`wl`, `all_controls`) get
their wording from labels that are written once and passed to every
figure and table; their order is the order of the panels and of the
table rows.

``` r

comparator_labels <- c(wl = "Waitlist",
                       cau = "Care as usual",
                       all_controls = "Any control")
```

### One panel per clinical question

[`plot_grid_spec_curve()`](https://cyplessen.github.io/metaMultiverse/reference/plot_grid_spec_curve.md)
draws the estimates of each estimand cell in its own panel, ordered by
size:

``` r

plot_grid_spec_curve(res, cell_labels = comparator_labels)
```

![](eunx-workflow_files/figure-html/grid-curve-1.png)

[`plot_two_layer()`](https://cyplessen.github.io/metaMultiverse/reference/plot_two_layer.md)
keeps the two kinds of uncertainty apart within one cell: the line shows
how the point estimates vary between specifications, the band shows the
confidence limits around them.

``` r

plot_two_layer(res, "comparator=cau")
```

![](eunx-workflow_files/figure-html/two-layer-1.png)

### Specification curve with its decisions

[`plot_spec_curve()`](https://cyplessen.github.io/metaMultiverse/reference/plot_spec_curve.md)
adds a lower panel that shows which options produced each estimate.
Which specifications are drawn is chosen with `cell`. Without it, all
specifications are drawn together; colour and the first block of the
lower panel say which clinical question an estimate answers. Nothing is
pooled across questions: the plot shows the estimates side by side and
draws no overall summary.

``` r

curve_labels <- c(comparator_labels, comparator = "Comparator")
plot_spec_curve(res, interactive = FALSE, labels = curve_labels)
```

![](eunx-workflow_files/figure-html/spec-curve-all-1.png)

With one cell id, that principled multiverse is drawn on its own, with
the forks that vary within it:

``` r

plot_spec_curve(res, cell = "comparator=cau", interactive = FALSE,
                labels = curve_labels)
```

![](eunx-workflow_files/figure-html/spec-curve-cell-1.png)

Several cell ids draw a selection together, ranked among themselves:

``` r

plot_spec_curve(res, cell = c("comparator=wl", "comparator=cau"),
                interactive = FALSE, labels = curve_labels)
```

![](eunx-workflow_files/figure-html/spec-curve-two-1.png)

Colour can instead show the number of studies behind each estimate, dark
for many and light for few. This is the heat colouring of the classic
plot and of published specification curves:

``` r

plot_spec_curve(res, interactive = FALSE, labels = curve_labels,
                color_by = "k")
```

![](eunx-workflow_files/figure-html/spec-curve-heat-1.png)

With `interactive = TRUE` (the default) the figure is a plotly widget
for exploring results on screen. A click on a clinical question in the
legend hides or shows its specifications in both panels; a double click
shows it alone. The positions on the specification axis stay as they
are, so use `cell` when a selection should be ranked among itself.

``` r

plot_spec_curve(res, labels = curve_labels)
```

### Vibration of effects

[`plot_voe()`](https://cyplessen.github.io/metaMultiverse/reference/plot_voe.md)
plots each estimate against its p-value, in the same two views. With all
specifications together the points are coloured by clinical question,
and no percentile lines are drawn, because they would summarise across
questions:

``` r

plot_voe(res, interactive = FALSE, cell_labels = comparator_labels)
```

![](eunx-workflow_files/figure-html/voe-all-1.png)

For one cell the dotted vertical lines mark the 10th and 90th percentile
of the estimates in that cell:

``` r

plot_voe(res, cell = "comparator=cau", interactive = FALSE)
```

![](eunx-workflow_files/figure-html/voe-cell-1.png)

`cell` takes several cell ids here as well, and with
`interactive = TRUE` (the default) the clinical questions can be
switched on and off in the legend.

### Tables

[`table_effects()`](https://cyplessen.github.io/metaMultiverse/reference/table_effects.md)
and
[`table_attribution()`](https://cyplessen.github.io/metaMultiverse/reference/table_attribution.md)
format the summaries shown earlier as manuscript tables: rounded,
labelled, and returned as text that goes straight into
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) or
[`write.csv()`](https://rdrr.io/r/utils/write.table.html).

``` r

knitr::kable(table_effects(res, cell_labels = comparator_labels,
                           cell_header = "Comparator"))
```

| Comparator | Specifications | Studies per specification | Median g | 10th to 90th percentile | Range |
|:---|:---|:---|:---|:---|:---|
| Waitlist | 10 | 12 to 18 | 0.59 | 0.55 to 0.61 | 0.54 to 0.61 |
| Care as usual | 10 | 11 to 13 | 0.43 | 0.42 to 0.46 | 0.42 to 0.46 |
| Any control | 10 | 30 to 40 | 0.51 | 0.50 to 0.52 | 0.50 to 0.52 |

``` r

knitr::kable(table_attribution(
  res,
  cell_labels = comparator_labels,
  cell_header = "Comparator"
))
```

| Comparator | Decision | Options | SD alone (g) | SD with interactions (g) | Share of variance (%) |
|:---|:---|:---|:---|:---|:---|
| Waitlist | Implausible effect sizes | 5 | 0.02 | 0.02 | 100 |
| Waitlist | Estimator | 2 | 0.00 | 0.00 | 0 |
| Care as usual | Implausible effect sizes | 5 | 0.02 | 0.02 | 100 |
| Care as usual | Estimator | 2 | 0.00 | 0.00 | 0 |
| Any control | Implausible effect sizes | 5 | 0.01 | 0.01 | 100 |
| Any control | Estimator | 2 | 0.00 | 0.00 | 0 |

A complete script, from simulated data to saved figures and tables, is
installed with the package:

``` r

source(system.file("examples", "use_case.R", package = "metaMultiverse"),
       echo = TRUE)
```
