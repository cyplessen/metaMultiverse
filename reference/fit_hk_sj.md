# Hartung-Knapp with Sidik-Jonkman

Implements random effects meta-analysis with Hartung-Knapp confidence
intervals and Sidik-Jonkman variance estimation.

## Usage

``` r
fit_hk_sj(data)
```

## Arguments

- data:

  Data frame containing yi (effect sizes) and vi (variances)

## Value

A universe_result object with HK/SJ estimate

## Details

The Hartung-Knapp method provides improved confidence interval coverage
by using a t-distribution instead of normal distribution. Combined with
Sidik-Jonkman \\\tau^2\\ estimation, this can provide better
small-sample properties.

## References

Knapp, G., & Hartung, J. (2003). Improved tests for a random effects
meta-regression with a single covariate. Statistics in Medicine, 22(17),
2693-2710. https://doi.org/10.1002/sim.1482

Sidik, K., & Jonkman, J. N. (2005). Simple heterogeneity variance
estimation for meta-analysis. Journal of the Royal Statistical Society,
Series C, 54(2), 367-384.
https://doi.org/10.1111/j.1467-9876.2005.00489.x
