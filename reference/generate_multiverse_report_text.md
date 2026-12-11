# Generate Comprehensive Multiverse Analysis Text Report

Creates a dynamic narrative summarizing multiverse meta-analysis
results.

## Usage

``` r
generate_multiverse_report_text(
  results,
  original_data,
  min_k = 10,
  clin_g = 0.24,
  heterogeneity_stats = NULL,
  pubbias_stats = NULL,
  moderator_stats = NULL,
  var_explained = NULL,
  extremes = NULL,
  consistency = NULL
)
```

## Arguments

- results:

  Data frame of analysis results (must include b, ci.lb, ci.ub, pval, k,
  multiverse_id)

- original_data:

  Original dataset used for multiverse (used for k thresholds)

- min_k:

  Integer. Minimum k for main analyses (e.g., 10).

- clin_g:

  Numeric. Clinically relevant effect size threshold (e.g., 0.24).

- heterogeneity_stats:

  Optional list with heterogeneity statistics (mean_I2, min_I2, max_I2,
  mean_tau2).

- pubbias_stats:

  Optional list with publication bias statistics (pct_asym, median_ppe,
  median_uncorrected).

- moderator_stats:

  Optional list with moderator statistics (mean_beta, sd_beta,
  pct_sig_regs).

- var_explained:

  Optional list with variance explained statistics.

- extremes:

  Optional list with extreme case statistics.

- consistency:

  Optional list with consistency thresholds.

## Value

Character vector: a multi-paragraph report ready for markdown.
