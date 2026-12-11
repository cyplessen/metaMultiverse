# Random Effects Meta-Analysis (REML with the Knapp-Hartung interval)

Conducts random effects meta-analysis using Restricted Maximum
Likelihood (REML) for between-study variance estimation, with the
Knapp-Hartung confidence interval. Accounts for heterogeneity between
studies.

## Usage

``` r
fit_reml(data)
```

## Arguments

- data:

  Data frame containing yi (effect sizes) and vi (variances)

## Value

A universe_result object with estimate, confidence interval, and p-value

## Details

Uses REML estimation with adjusted step size (0.5) and increased
iterations (2000) for improved convergence. REML is generally preferred
over method-of-moments estimators as it produces less biased estimates
of \\\tau^2\\.

The standard error, interval and p-value use the Knapp-Hartung method in
the variant that is never narrower than the normal-theory interval
(metafor's `test = "adhoc"`); see
[`register_metafor_estimators`](https://cyplessen.github.io/metaMultiverse/reference/register_metafor_estimators.md)
for how it works. The point estimate, \\\tau^2\\ and \\I^2\\ are those
of plain REML. Up to version 0.4.1 this estimator used the normal-theory
(z) interval, which is still available as `"reml_z"` after
[`register_metafor_estimators()`](https://cyplessen.github.io/metaMultiverse/reference/register_metafor_estimators.md).

## References

Harrer, M., Cuijpers, P., Furukawa, T.A., & Ebert, D.D. (2021). Doing
Meta-Analysis with R: A Hands-On Guide. Chapter 4.2.1.
https://bookdown.org/MathiasHarrer/Doing_Meta_Analysis_in_R/pooling-es.html#reml
