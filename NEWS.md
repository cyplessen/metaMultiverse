# metaMultiverse (development version)

Preparation for a CRAN submission. No estimate changes.

* The package is much smaller (about 2 MB instead of 14 MB): two unused
  photos were removed from the Shiny app folder.
* The summary printed by `create_multiverse_specifications()` is now a
  message, so `suppressMessages()` silences it.
* Help pages: all examples now run on simulated data
  (`simulate_multiverse_data()`) instead of being wrapped in `\dontrun{}`;
  `fork()`, `domain_config()`, `validate_domain_config()`,
  `build_specification_grid()`, `run_multiverse_grid()`,
  `attrition_summary()`, `summarize_effects()`,
  `simulate_multiverse_data()` and `list_ma_methods()` gain examples;
  `list_ma_methods()` and `general_multiverse_enhanced()` document their
  return value. Eight internal helpers no longer have a help page.
* The long tutorial "Multiverse Meta-Analysis: Theory and Practice" is now an
  article on the package website and no longer an installed vignette,
  because it takes about two minutes to run. Its file name lost the
  `-IMPROVED` suffix.
* The bootstrap example in the fork-pipeline vignette uses 10 replicates
  instead of 30, which brings the vignette from about a minute to about
  half a minute.
* Tests that take several seconds are skipped on CRAN and still run on
  GitHub.
* `DESCRIPTION`: method references added to the description; the unused
  suggested packages `quarto`, `KernSmooth`, `kableExtra` and `jsonlite`
  were removed.
* `data_digDep` names its source.

# metaMultiverse 0.4.4 (2026-12-11)

Figures and tables of the fork pipeline are now ready for a manuscript
without restyling. The look of `plot_grid_spec_curve()` and `plot_two_layer()`
changes; estimates, the classic `wf_` pipeline and its plots do not.

## Changed defaults: figures of the fork pipeline

* `plot_grid_spec_curve()` and `plot_two_layer()` use the new print theme
  `theme_multiverse()`: black axis text, light horizontal gridlines, bold
  facet labels, a legend that sits close below the panel.
* No title by default, because journals set the figure title in the caption.
  Both functions gain `title =` to add one.
* `plot_grid_spec_curve()`: larger points with a white ring and confidence
  intervals at full strength (point size shrinks when a panel holds more
  than 50 specifications); colour-blind safe Okabe-Ito colours instead of the
  ggplot2 default hues; whole-number breaks on the specification axis; a
  short axis title that names the quantity ("Hedges' g (95% CI)").
* Labels are words, not code keys. Keys the package defines have a built-in
  wording (`reml` is shown as "REML", `ma_method` as "Estimator",
  `aggregate` as "Aggregated per study"). Other keys are shown with
  underscores replaced by spaces, and keys of up to three letters in
  capitals. New arguments `cell_labels`, `color_labels` and `color_title` set
  the full wording, and the order of `cell_labels` sets the order of the
  panels.
* `plot_two_layer()`: the explanation of line and band was a subtitle that was
  cut off at ordinary figure widths. Line and band are now named in a legend
  (`show_key = FALSE` removes it), and the y axis is in percent.
* Both functions gain `effect_label =` for effect sizes other than Hedges' g.
* What does not change: the data behind the plots, the axis limits
  (`ci_coverage`), and every existing argument.

## New Features

* `plot_spec_curve()` and `plot_voe()` accept the result of
  `run_multiverse_grid()`, in two views chosen with the new argument `cell`.
  `cell = NULL` (default) draws all specifications of the inference layer
  together; `cell = "<cell id>"` draws one principled multiverse on its own.
  Figures for these results are drawn for print. Nothing changes for results
  of the classic pipeline.
    * `cell` also takes several cell ids, to draw a selection of principled
      multiverses together, ranked among themselves.
    * With `interactive = TRUE` a click on a clinical question in the legend
      hides or shows its specifications (in both panels of the specification
      curve); a double click shows it alone.
    * `plot_spec_curve()`: colour shows the clinical question by default
      (`color_by = "cell"`). `color_by = "k"` gives the heat colouring of the
      classic plot and of published specification curves, by number of
      studies (dark for many, light for few), now with a colour bar and
      without the palest yellow. The lower panel has one block per fork, named
      once, with one row per option in the order the options were declared.
      The new argument `labels` sets the wording of forks and options.
    * `plot_voe()`: points are coloured by estimand cell (`cell_labels` sets
      the legend text). With all cells together no percentile lines are
      drawn, so estimates of different clinical questions are shown side by
      side but never summarised together. For one cell the percentile lines
      are drawn and named. P-values below 1e-10 are drawn at 1e-10 and the
      axis says so; specifications without a p-value are left out with a
      warning.
* A complete use case ships with the package:
  `system.file("examples", "use_case.R", package = "metaMultiverse")`. It
  runs a small multiverse on simulated data from the fork configuration to
  the figures and tables of a manuscript, using only package defaults.
* `table_effects()` formats `summarize_effects()` as a manuscript table: one
  row per estimand cell with readable labels, number of specifications,
  studies per specification, median, 10th to 90th percentile and range,
  rounded and returned as text for `knitr::kable()` or `write.csv()`.
* `table_attribution()` does the same for `attribute_variance()`: one row per
  estimand cell and decision with the spread in effect-size units and the
  Shapley share in percent.
* The vignette "Plain-language decision rulings" gains a section "Figures
  and tables for a manuscript" that shows all of the above on simulated data.
* `theme_multiverse()` is exported so that other figures of a paper can share
  the look.
* Results of `run_multiverse_grid()` gain the column `k_studies` (number of
  studies in the specification) at the end. `k` is unchanged; it is what the
  estimator reports and can count effect sizes.

## Bug Fixes

* `plot_spec_curve()` stopped with "'breaks' are not unique" when the results
  had more than nine different values of `k` and many specifications shared
  one of them. Plots that worked before are unchanged.

# metaMultiverse 0.4.3 (2026-12-09)

Patch release with one bug fix in the classic pipeline. Nothing else changes.

## Bug Fixes

* `run_multiverse_analysis()` removed duplicated specifications across all
  multiverses together. When two multiverses selected the same studies (for
  example "one subgroup" and "all studies" on one N-type factor, where a
  second factor then leaves the same studies in both), the multiverse later
  in the grid silently lost every specification it shared with an earlier
  one. Duplicates are now removed within each `multiverse_id` only, so every
  multiverse keeps its full set of specifications and gives the same rows
  whether it is run jointly with others or on its own. What changes: results
  with overlapping multiverses gain the rows that were dropped, and `n_final`
  rises accordingly. What does not change: estimates, column names and order,
  and any analysis with a single multiverse or with multiverses that do not
  share study sets.

# metaMultiverse 0.4.2 (2026-12-09)

One default changes: `reml` now reports the Knapp-Hartung interval, so its
standard errors, confidence intervals and p-values differ from 0.4.1. Point
estimates are the same. Everything else in this release is additive: new
functions and new optional arguments for the fork pipeline, and bug fixes.

## Changed default: `reml` now uses the Knapp-Hartung interval

* **Intervals and p-values of `reml` change.** `reml` now reports the
  Knapp-Hartung interval (variance rescaled by the observed scatter of the
  studies, t-distribution with k - 1 degrees of freedom) in the variant that
  is never narrower than the normal-theory interval (metafor's
  `test = "adhoc"`). The normal-theory interval treats the estimated
  heterogeneity as known and is too narrow with few studies. What changes in
  existing analyses: for every `reml` specification, in both pipelines, `se`,
  `ci.lb`, `ci.ub` and `pval`; intervals get wider, most clearly with few
  studies, so some specifications are no longer significant. What does not
  change: point estimates, `tau2`, `i2`, `k`, the specification grid and the
  `method_label` ("REML"). Other estimators are untouched.
* To reproduce results from 0.4.1 or earlier, call
  `register_metafor_estimators()` and use `reml_z`, which is REML with the
  normal-theory interval exactly as `reml` computed it before.

## Renamed estimator keys

* The on-demand keys from `register_metafor_estimators()` are now `dl_hk`,
  `reml_hk` and `pm_hk` (before: `dl_hksj`, `reml_hksj`, `pm_hksj`), with
  the labels "DL + HK", "REML + HK" and "PM + HK". They are, and always
  were, exactly `metafor::rma(method = ..., test = "knha")`; the old names
  suggested the Sidik-Jonkman heterogeneity estimator, which only the
  built-in `hk-sj` uses. The estimates are identical.
  `create_multiverse_specifications()` and `run_pre_post_multiverse()` still
  accept the old keys, replace them by the new ones and warn; result tables
  then carry the new key.
* `?register_metafor_estimators` explains how the Knapp-Hartung interval
  works and how the "never narrower" variant differs.

## Summaries under a declared measure and variance attribution

Apart from the `reml` interval above, all defaults are unchanged: without
the new arguments every existing function returns what it returned in 0.4.1.

## New Features

* Declared measure. `fork()` gains `weights` (a weight per level) and
  `groups` (levels that share one option's mass, so adding a near-duplicate
  level inside a group does not shift the summaries). `spec_weights()` turns
  these into one weight per specification within each estimand cell, with
  three measures: `"declared"`, `"options"` (uniform over options) and
  `"paths"` (every surviving specification counts once, the previous
  behaviour). Where a combination of options does not exist, its mass goes to
  the surviving sibling options, and the drift from the declared weights is
  reported.
* `attribute_variance()` splits the spread of estimates within an estimand
  cell among forks exactly, without a model: first-order and total effects
  and Shapley effects that add up to the total variance, in effect-size units
  and as shares. Forks that cannot be told apart (an estimator that only runs
  with one dependency strategy) trigger a warning and can be merged with
  `combine`.
* `partition_divergence()` splits a domain's spread into a between-question
  and a within-question part by the law of total variance. It refuses
  overlapping cells such as "any control" next to "waitlist";
  `disjoint_cells()` returns the non-overlapping ones.
* `summarize_effects()` and `m3_mid_consistency()` gain a `measure` argument
  (default `"paths"`, unchanged output).
* Study-level bootstrap. `bootstrap_multiverse()` draws studies with
  replacement, rebuilds the grid and reruns every specification, so the
  dependence between specifications that share studies is kept.
  `boot_interval()` gives an interval and a bias-corrected value for any
  summary of a result (a share, a spread, a between-question split), and
  `boot_specification_sd()` gives the headline number: the spread of
  estimates within a cell after removing what sampling noise alone would
  produce. The base package `parallel` is now imported for `cores > 1`.
* `disjoint_cells()` now keeps a pooled cell when no more specific cell
  exists inside it (for example care-as-usual with any intervention, when no
  single intervention has enough care-as-usual trials). Before, every cell on
  a pooled level was dropped, which left some domains with one cell.
* `attribute_variance()`: the warning about entangled forks names the tied
  options and their number of specifications, and the result carries a
  `complete_crossing` attribute. The documentation explains why first-order
  shares can exceed 100% in an incomplete crossing.
* `fork_contrast()` compares one level of a fork with its reference level as
  a paired contrast: each specification is paired with the one that is
  identical on every other fork within the same estimand cell, so an
  estimator contrast (for example PET-PEESE minus REML) is taken on
  identical trials. It returns the pairs, a per-cell summary (number of
  pairs, median and range of the difference) and the specifications without
  a partner. Forks that change the question are refused. The documentation
  of `min_studies_by_method` now says that it unbalances the grid and points
  here.

## Documentation

* The README is rewritten around the two pipelines, with a runnable example
  of the fork pipeline, the functions added in this release and the package
  citation with its DOI.
* `vignette("eunx-workflow")` shows `attribute_variance()`,
  `fork_contrast()`, `partition_divergence()` and the study-level bootstrap.

## Bug Fixes

* `run_multiverse_grid()`: rows whose fork level overrides the estimator (for
  example a bias-layer `fixed_effect` level with `ma_method = "fe"`) showed
  the reference method in `ma_method`, so a fixed-effect estimate looked like
  a REML one. The results gain `ma_method_used` and `dependency_used`, which
  state what was run. `ma_method` and `dependency` stay the grid coordinates,
  and no estimate changes.
* `build_specification_grid()` stopped with "names do not match previous
  names" when a configuration held two or more indefensible forks. Each
  indefensible fork is now varied alone in the bias layer, with the other
  ones left unset in those rows.

## Plots

* `plot_grid_spec_curve()`: one very wide confidence interval (typically a
  PET-PEESE fit on few studies) no longer flattens every panel. The y-axis
  now covers every point estimate and the central 95% of the interval
  bounds; intervals that reach further are drawn to the edge and the caption
  says how many were cut. The new argument `ci_coverage` controls this;
  `ci_coverage = 1` shows every interval in full, as before. Only the axis
  changes, no specification is dropped and no number changes.

## Grid pipeline

* `domain_config()` gains `min_studies_by_method`, an optional named vector
  with a higher minimum number of studies for single estimators, for example
  `c("pet-peese" = 10)`. `run_multiverse_grid()` does not run a specification
  that falls below its estimator's minimum and records it in the attrition
  ledger under `too_few_studies`. In the bias layer the rule follows the
  estimator that actually runs. Without the argument nothing changes.

## Bias layer

* Bias layer: an indefensible analysis fork can now show what happens when
  the dependency between effect sizes is ignored, with
  `overrides = list(<level> = list(dependency = "ignore"))` in `fork()`.
  Every effect size then enters the estimator as if independent. This works
  for estimators that run on a plain table of effect sizes (for example
  `fe`, `reml`), not for `three-level` or `rve`. It is in no default,
  `"ignore"` is refused as a level of the `dependency` fork, and `fork()`
  warns when such an override sits in a fork that is not ruled indefensible.

---

# metaMultiverse 0.4.1 (2026-12-01)

Bug fixes from a code review. No estimate, confidence interval or p-value
changes: the results of the classic pipeline (753 specifications on
`data_digDep`) and of the `eunx-workflow` vignette were compared before and
after and are identical.

## Bug Fixes

* `run_multiverse_analysis()`: a specification that ran but produced no usable
  estimate (for example a failed fit) used to disappear from the results and
  was still counted as successful. It is now listed with its reason in
  `multiverse_warnings`, counted in the new element `n_no_estimate`, and no
  longer counted in `n_successful`.
* Results of the classic pipeline gain `k_studies` (unique studies) and `n_es`
  (effect sizes), appended as the last columns. `k` is unchanged; it has
  always counted effect sizes, although plots and documentation called it
  the number of studies. The wording is corrected.
* The results table no longer has a duplicated `multiverse_id.1` column.
* `plot_spec_curve()`: the default axis limits contain every confidence
  interval. The earlier rule cut off the lowest intervals when all lower
  limits were positive. Ties are ranked in table order, so the same results
  always give the same plot.
* `plot_spec_curve()` gains `multiverse` to draw a single multiverse, and
  warns when results from several multiverses (type N factors) are drawn in
  one curve.
* `plot_voe()`: `cutoff` is applied to `k_studies` when the results have that
  column, as the documentation and the plot title say. Results without it
  are filtered on `k` as before.
* `check_data_multiverse()` converts numeric or factor `study` identifiers to
  character, with a message, instead of stopping with a type error.
* `general_multiverse_enhanced()` (deprecated) failed on every call with
  `object 'mod' not found`. It now delegates to `general_multiverse()`.
* `create_multiverse_specifications()`: when `ma_methods = NULL` selects all
  methods, a message says that `bayesmeta` is included and slow, and how to
  leave it out. The default set itself is unchanged.
* `rve` stops with a message naming the missing package when `clubSandwich`
  is not installed.
* `pet-peese-corrected`: when a negative estimate is set to 0, the result
  carries a note with the uncorrected value. The interval and p-value are
  still those of the uncorrected estimate, as before.

## Infrastructure

* `shinydashboard` is declared in `Suggests`; the Shiny app in `inst/shiny`
  loads it but the package did not list it.
* A full MIT license text is in `LICENSE.md`, so that GitHub and JOSS detect
  the license. The two-line `LICENSE` file that `R CMD check` expects stays.
* `CITATION.cff` carries the Zenodo DOI that `inst/CITATION` already had.

## Not reproduced

* A reported hang of `create_multiverse_specifications()` with a
  single-level factor could not be reproduced on 0.4.0. A test now pins that
  single-level factors run for decisions E, U and N.

---

# metaMultiverse 0.4.0 (2026-09-18)

This release adds an estimand-aware architecture for declaring decisions as
forks. Everything from 0.3.0 and 0.3.1 is kept, and the existing
`define_factors()` pipeline is unchanged.

## New Features

* Decisions as forks. `fork()` declares a named decision with a
  plain-language ruling (`equivalent`, `uncertain`, `changes_question`,
  `indefensible`; letter aliases E/U/N/X), a clinical or analytic family and
  a required machine-readable justification. `domain_config()` and
  `validate_domain_config()` bundle forks, eligibility rules and the estimand
  declaration, and validate them against the data at load time
  (`fork_availability_matrix()`).
* Estimand cells. `build_specification_grid()` and `run_multiverse_grid()`
  cross the forks into a grid in which question-changing forks define
  estimand cells. Effects are summarized per cell only
  (`summarize_effects()`, guarded by `assert_single_estimand()`); across
  cells there is labeled divergence (`summarize_divergence()`), never a
  pooled effect. Indefensible options run in a separate bias layer.
* Nothing is lost silently. An attrition ledger records every specification
  that was not estimated, with a machine-readable reason
  (`attrition_report()`, `attrition_summary()`); `audit_universes()` and
  `lookup_spec()` give per-specification diagnostics and traceability.
* Plausibility flags (`flag_effect_sizes()`, `add_plausibility_flags()`,
  `plausibility_fork()`), fragility metrics (`fragility_metrics()`, `m1` to
  `m6`, `check_fork_tolerances()`), comparability helpers
  (`common_core_specs()`), reporting (`report_grid_result()`,
  `warrant_table()`, `export_prereg_config()`), plots
  (`plot_grid_spec_curve()`, `plot_two_layer()`) and
  `simulate_multiverse_data()` for prototyping.
* New vignette `eunx-workflow` walks through the fork workflow on simulated
  data.

## Improvements

* Estimator results carry `se`, `tau2`, `i2`, `k`, `convergence` and `notes`
  in addition to the estimate, interval and p-value, including the four
  estimators from `register_metafor_estimators()`.
* The defaults `min_studies = 5`, `mid = 0.24`, `i2_high = 50`,
  `dominance_share = 0.5` and `within_study_correlation = 0.6` are
  documented as domain conventions rather than universals.

## Infrastructure

* The package now declares `R (>= 4.1.0)`: the code has used the native
  pipe since 0.2.x, so the previous `R (>= 3.5)` was wrong.
* GitHub Actions workflow running `R CMD check` on macOS, Windows and
  Ubuntu (release, devel, oldrel).
* New tests assert that every registered estimator fills `se`, `tau2`,
  `i2`, `k` and `convergence`, checked against metafor and meta.

## Bug Fixes

* `run_multiverse_analysis()`: `full_set` was computed against row order and
  was wrong whenever `es_id` was not `1..n`; it now compares against the
  actual ids.
* `create_multiverse_specifications()` warns when a requested method drops
  out of the grid because none of the requested dependencies is compatible
  with it, instead of dropping it silently.
* `check_data_multiverse()` only treats columns matching `wf_<number>` as
  which factors, not every column starting with `wf`.
* `generate_multiverse_report()`: the share of significant analyses uses all
  analyses as the denominator and reports how many carry a p-value; removed
  deprecated ggplot2 usage.
* `generate_multiverse_report_text()`: publication-bias and consistency
  bullets appear only when their statistics were supplied; two quoting
  errors fixed.

---

