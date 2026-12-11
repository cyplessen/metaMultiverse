# PET-PEESE Analysis

Implements the Precision-Effect Test and Precision-Effect Estimate with
Standard Error (PET-PEESE) procedure for publication bias correction.

## Usage

``` r
fit_pet.peese(data)
```

## Arguments

- data:

  Data frame containing yi (effect sizes) and vi (variances)

## Value

A universe_result object with bias-corrected estimate

## Details

PET-PEESE uses a two-stage procedure:

1.  PET: Regresses effect sizes on standard errors to test for bias

2.  If PET p-value \>= 0.10, use PET estimate (more conservative)

3.  If PET p-value \< 0.10, switch to PEESE (regress on variances)

The method assumes small-study effects are due to publication bias and
estimates the bias-corrected effect as the regression intercept.

## References

Harrer, M., Cuijpers, P., Furukawa, T.A., & Ebert, D.D. (2021). Doing
Meta-Analysis with R: A Hands-On Guide. Chapter 9.3.
https://bookdown.org/MathiasHarrer/Doing_Meta_Analysis_in_R/pub-bias.html#pet-peese
