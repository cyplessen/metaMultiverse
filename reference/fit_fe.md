# Fixed Effects Meta-Analysis

Conducts fixed effects meta-analysis using the inverse variance method.
Assumes all studies estimate the same true effect size and that observed
differences are due to sampling error only.

## Usage

``` r
fit_fe(data)
```

## Arguments

- data:

  Data frame containing yi (effect sizes) and vi (variances)

## Value

A universe_result object with estimate, confidence interval, and p-value

## Details

Uses the metafor package with method = "FE". This method weights studies
by the inverse of their variance, giving more weight to precise studies.
Appropriate when heterogeneity is minimal or when testing for average
effect under the assumption of a common true effect.

## References

Harrer, M., Cuijpers, P., Furukawa, T.A., & Ebert, D.D. (2021). Doing
Meta-Analysis with R: A Hands-On Guide. Boca Raton, FL and London:
Chapmann & Hall/CRC Press.
https://bookdown.org/MathiasHarrer/Doing_Meta_Analysis_in_R/
