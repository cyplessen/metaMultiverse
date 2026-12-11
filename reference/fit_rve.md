# Robust Variance Estimation (RVE)

Implements robust variance estimation with cluster-robust standard
errors to handle dependency between effect sizes.

## Usage

``` r
fit_rve(data)
```

## Arguments

- data:

  Data frame containing yi, vi, es_id, and study

## Value

A universe_result object with RVE estimate

## Details

RVE uses sandwich-type variance estimators that are robust to model
misspecification. The clubSandwich package provides bias-corrected
standard errors that perform well even with small numbers of clusters.

Studies are used as clusters, making this approach suitable when
multiple effect sizes come from the same study.

## References

Tipton, E. (2015). Small sample adjustments for robust variance
estimation with meta-regression. Psychological Methods, 20(3), 375-393.
https://doi.org/10.1037/met0000011

Tipton, E., & Pustejovsky, J. E. (2015). Small-sample adjustments for
tests of moderators and model fit using robust variance estimation in
meta-regression. Journal of Educational and Behavioral Statistics,
40(6), 604-634. https://doi.org/10.3102/1076998615606099
