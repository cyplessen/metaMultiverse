# Package index

## Declare decisions as forks

The fork pipeline. Every decision is a fork with a ruling and a written
justification; a domain config collects the forks for one dataset.

- [`fork()`](https://cyplessen.github.io/metaMultiverse/reference/fork.md)
  : Define a fork (decision node) for a multiverse analysis
- [`plausibility_fork()`](https://cyplessen.github.io/metaMultiverse/reference/plausibility_fork.md)
  : Plausibility handling-strategy fork
- [`domain_config()`](https://cyplessen.github.io/metaMultiverse/reference/domain_config.md)
  : Define a per-domain multiverse configuration
- [`validate_domain_config()`](https://cyplessen.github.io/metaMultiverse/reference/validate_domain_config.md)
  : Validate a domain config against its data
- [`decision_crosswalk()`](https://cyplessen.github.io/metaMultiverse/reference/decision_crosswalk.md)
  : The decision-ruling crosswalk
- [`warrant_table()`](https://cyplessen.github.io/metaMultiverse/reference/warrant_table.md)
  : Auto-generated warrant table for a domain config
- [`export_prereg_config()`](https://cyplessen.github.io/metaMultiverse/reference/export_prereg_config.md)
  : Export a preregisterable configuration document

## Build and run the specification grid

Cross the forks into a grid of specifications and estimate every one.

- [`build_specification_grid()`](https://cyplessen.github.io/metaMultiverse/reference/build_specification_grid.md)
  : Build the crossed specification grid for a domain
- [`summary(`*`<mv_spec_grid>`*`)`](https://cyplessen.github.io/metaMultiverse/reference/summary.mv_spec_grid.md)
  : Summarize a specification grid
- [`run_multiverse_grid()`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_grid.md)
  : Run every specification of a grid
- [`apply_eligibility()`](https://cyplessen.github.io/metaMultiverse/reference/apply_eligibility.md)
  : Apply a config's eligibility filters to the data
- [`lookup_spec()`](https://cyplessen.github.io/metaMultiverse/reference/lookup_spec.md)
  : Trace a specification id back to its configuration and result

## Summarise per estimand cell

Effect summaries are reported per estimand cell and are never pooled
across decisions that change the question.

- [`summarize_effects()`](https://cyplessen.github.io/metaMultiverse/reference/summarize_effects.md)
  : Per-cell effect summaries with the estimand pooling guard
- [`summarize_divergence()`](https://cyplessen.github.io/metaMultiverse/reference/summarize_divergence.md)
  : Between-cell divergence summary (labeled between-estimand layer)
- [`partition_divergence()`](https://cyplessen.github.io/metaMultiverse/reference/partition_divergence.md)
  : Split a domain's divergence into between-question and
  within-question
- [`assert_single_estimand()`](https://cyplessen.github.io/metaMultiverse/reference/assert_single_estimand.md)
  : Refuse pooled effect summaries across estimand cells
- [`disjoint_cells()`](https://cyplessen.github.io/metaMultiverse/reference/disjoint_cells.md)
  : Estimand cells that do not share studies
- [`spec_weights()`](https://cyplessen.github.io/metaMultiverse/reference/spec_weights.md)
  : Specification weights under a declared measure
- [`shorten_cell_label()`](https://cyplessen.github.io/metaMultiverse/reference/shorten_cell_label.md)
  : Compact display form of a cell id

## Where the spread comes from

Variance attribution per fork, paired contrasts between two levels of a
fork, and fragility metrics.

- [`attribute_variance()`](https://cyplessen.github.io/metaMultiverse/reference/attribute_variance.md)
  : Attribute the spread of estimates within a cell to forks
- [`fork_contrast()`](https://cyplessen.github.io/metaMultiverse/reference/fork_contrast.md)
  : Paired contrast of one fork level against the reference level
- [`fragility_metrics()`](https://cyplessen.github.io/metaMultiverse/reference/fragility_metrics.md)
  : All fragility metrics for one domain cell
- [`m1_fork_impact()`](https://cyplessen.github.io/metaMultiverse/reference/m1_fork_impact.md)
  : M1 – Marginal fork impact in effect-size units
- [`m2_spec_i2()`](https://cyplessen.github.io/metaMultiverse/reference/m2_spec_i2.md)
  : M2 – Specification-I2: fragility relative to sampling uncertainty
- [`m3_mid_consistency()`](https://cyplessen.github.io/metaMultiverse/reference/m3_mid_consistency.md)
  : M3 – Clinically anchored consistency (MID exceedance)
- [`m4_fork_balanced()`](https://cyplessen.github.io/metaMultiverse/reference/m4_fork_balanced.md)
  : M4 – Fork-balanced aggregation
- [`m5_lofo()`](https://cyplessen.github.io/metaMultiverse/reference/m5_lofo.md)
  : M5 – Leave-one-fork-out influence analysis of the grid itself
- [`m6_common_subgrid()`](https://cyplessen.github.io/metaMultiverse/reference/m6_common_subgrid.md)
  : M6 – Common surviving subgrid comparison
- [`check_fork_tolerances()`](https://cyplessen.github.io/metaMultiverse/reference/check_fork_tolerances.md)
  : Equivalence-margin check
- [`audit_universes()`](https://cyplessen.github.io/metaMultiverse/reference/audit_universes.md)
  : Worst-universe audit

## Sampling noise

A study-level bootstrap that separates the spread between specifications
from sampling noise.

- [`bootstrap_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/bootstrap_multiverse.md)
  : Bootstrap a multiverse by resampling studies
- [`boot_interval()`](https://cyplessen.github.io/metaMultiverse/reference/boot_interval.md)
  : Interval and bias-corrected value for any summary of a multiverse
- [`boot_specification_sd()`](https://cyplessen.github.io/metaMultiverse/reference/boot_specification_sd.md)
  : Noise-corrected spread of estimates within a cell, with interval

## Attrition and comparison across domains

Which specifications could not be estimated and why, and which forks and
specifications are available in several domains.

- [`attrition_summary()`](https://cyplessen.github.io/metaMultiverse/reference/attrition_summary.md)
  : Planned vs executed vs converged specification counts
- [`attrition_report()`](https://cyplessen.github.io/metaMultiverse/reference/attrition_report.md)
  : Combined specification attrition report across domains
- [`fork_availability_matrix()`](https://cyplessen.github.io/metaMultiverse/reference/fork_availability_matrix.md)
  : Cross-domain fork availability matrix
- [`common_core_specs()`](https://cyplessen.github.io/metaMultiverse/reference/common_core_specs.md)
  : Common-core (intersection) multiverse across domains

## Estimators

The meta-analytic methods a specification can use, and how to register
your own.

- [`list_ma_methods()`](https://cyplessen.github.io/metaMultiverse/reference/list_ma_methods.md)
  : List available estimators
- [`register_metafor_estimators()`](https://cyplessen.github.io/metaMultiverse/reference/register_metafor_estimators.md)
  : Register DerSimonian-Laird and Knapp-Hartung estimators

## Plots

Specification curves, vibration-of-effects plots and the two-layer
uncertainty plot.

- [`plot_grid_spec_curve()`](https://cyplessen.github.io/metaMultiverse/reference/plot_grid_spec_curve.md)
  : Specification curve per estimand cell
- [`plot_spec_curve()`](https://cyplessen.github.io/metaMultiverse/reference/plot_spec_curve.md)
  : Specification Curve Plot
- [`plot_two_layer()`](https://cyplessen.github.io/metaMultiverse/reference/plot_two_layer.md)
  : Two-layer uncertainty plot (p-box style)
- [`plot_voe()`](https://cyplessen.github.io/metaMultiverse/reference/plot_voe.md)
  : Vibration of Effects Plot
- [`theme_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/theme_multiverse.md)
  : Print theme for multiverse figures
- [`create_interactive_multiverse_plots()`](https://cyplessen.github.io/metaMultiverse/reference/create_interactive_multiverse_plots.md)
  : Create Interactive Plotly Versions of Multiverse Plots

## Tables and reports

- [`table_attribution()`](https://cyplessen.github.io/metaMultiverse/reference/table_attribution.md)
  : Manuscript table of the variance attribution per estimand cell
- [`table_effects()`](https://cyplessen.github.io/metaMultiverse/reference/table_effects.md)
  : Manuscript table of effect summaries per estimand cell
- [`report_grid_result()`](https://cyplessen.github.io/metaMultiverse/reference/report_grid_result.md)
  : Generate the multiverse report for a grid result
- [`generate_multiverse_report()`](https://cyplessen.github.io/metaMultiverse/reference/generate_multiverse_report.md)
  : Generate Comprehensive Multiverse Analysis Report
- [`generate_multiverse_report_text()`](https://cyplessen.github.io/metaMultiverse/reference/generate_multiverse_report_text.md)
  : Generate Comprehensive Multiverse Analysis Text Report

## Effect sizes and data checks

Compute effect sizes from arm-level pre/post data and flag implausible
values before the analysis.

- [`compute_pre_post_es()`](https://cyplessen.github.io/metaMultiverse/reference/compute_pre_post_es.md)
  : Compute effect sizes from arm-level pre/post data
- [`run_pre_post_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md)
  : Multiverse meta-analysis from arm-level pre/post data
- [`flag_effect_sizes()`](https://cyplessen.github.io/metaMultiverse/reference/flag_effect_sizes.md)
  : Flag implausible effect sizes (Harrer et al. 2025)
- [`add_plausibility_flags()`](https://cyplessen.github.io/metaMultiverse/reference/add_plausibility_flags.md)
  : Attach plausibility flags to a dataset
- [`check_data_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/check_data_multiverse.md)
  : Validate Data for Multiverse Meta-Analysis

## Classic pipeline

The original interface with positional `wf_` columns. It is kept until
version 1.0 and receives bug fixes only; new analyses should use the
fork pipeline above.

- [`define_factors()`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
  : Define Which Factors for Multiverse Analysis
- [`create_multiverse_specifications()`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md)
  : Create Multiverse Specifications
- [`run_multiverse_analysis()`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_analysis.md)
  : Run Multiverse Meta-Analysis
- [`general_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/general_multiverse.md)
  : General Multiverse Meta-Analysis Handler

## Data

- [`data_digDep`](https://cyplessen.github.io/metaMultiverse/reference/data_digDep.md)
  : Digital Depression Intervention Meta-Analysis Dataset
- [`simulate_multiverse_data()`](https://cyplessen.github.io/metaMultiverse/reference/simulate_multiverse_data.md)
  : Simulate a meta-analytic dataset for multiverse prototyping
