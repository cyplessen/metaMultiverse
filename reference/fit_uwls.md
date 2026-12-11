# Unweighted Least Squares (UWLS)

Implements the Unweighted Least Squares approach for meta-analysis,
which gives equal weight to all studies regardless of precision.

## Usage

``` r
fit_uwls(data)
```

## Arguments

- data:

  Data frame containing yi (effect sizes) and vi (variances)

## Value

A universe_result object with UWLS estimate

## Details

UWLS can be more robust to publication bias than inverse-variance
weighting when small studies are systematically biased. The method
regresses standardized effect sizes on precision (1/SE).

## References

Stanley, T. D., Doucouliagos, H., & Ioannidis, J. P. A. (2022). Beyond
random effects: When small-study findings are more heterogeneous.
Advances in Methods and Practices in Psychological Science, 5(4).
https://doi.org/10.1177/25152459221120427
