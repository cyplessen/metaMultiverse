# Weighted Average of Adequately Powered Studies (WAAP)

Implements WAAP, which restricts analysis to studies with adequate
statistical power, potentially reducing publication bias effects.

## Usage

``` r
fit_waap(data, power_threshold = 2.8)
```

## Arguments

- data:

  Data frame containing yi (effect sizes) and vi (variances)

- power_threshold:

  Numeric. The divisor for power calculation (default: 2.8)

## Value

A universe_result object with WAAP estimate

## Details

WAAP first estimates effect size using UWLS, then identifies "adequately
powered" studies as those with SE \< \|UWLS estimate\|/2.8. The final
estimate uses only these powered studies. Requires at least 2 powered
studies for estimation.

The power threshold of 2.8 corresponds to approximately 80 the UWLS
estimate at \\\alpha\\ = 0.05.

## References

Stanley, T. D., Doucouliagos, H., & Ioannidis, J. P. A. (2022). Beyond
random effects: When small-study findings are more heterogeneous.
Advances in Methods and Practices in Psychological Science, 5(4).
https://doi.org/10.1177/25152459221120427
