# Paule-Mandel Random Effects

Implements random effects meta-analysis using the Paule-Mandel method
for between-study variance estimation.

## Usage

``` r
fit_pm(data)
```

## Arguments

- data:

  Data frame containing yi (effect sizes) and vi (variances)

## Value

A universe_result object with Paule-Mandel estimate

## Details

The Paule-Mandel method estimates \\\tau^2\\ by equating the weighted
sum of squares to its expected value. It can perform better than
DerSimonian-Laird in certain conditions and provides an exact solution.

## References

Paule, R. C., & Mandel, J. (1982). Consensus values and weighting
factors. Journal of Research of the National Bureau of Standards, 87(5),
377-385. https://doi.org/10.6028/jres.087.022
