# Bayesian Meta-Analysis

Implements Bayesian meta-analysis using default priors for effect size
and between-study heterogeneity.

## Usage

``` r
fit_bayesmeta(data)
```

## Arguments

- data:

  Data frame containing yi (effect sizes) and vi (variances)

## Value

A universe_result object with Bayesian posterior estimates

## Details

Uses the bayesmeta package with default priors:

- Effect size: Improper uniform prior

- Heterogeneity (\\\tau\\): Half-Cauchy(0, 0.5) prior

Returns posterior median as point estimate with 95 No p-value is
provided as this is not typically meaningful in Bayesian analysis.

## References

Röver, C. (2020). Bayesian random-effects meta-analysis using the
bayesmeta R package. Journal of Statistical Software, 93(6), 1-51.
