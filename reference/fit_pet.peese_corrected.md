# PET-PEESE with Negative Effect Correction

Implements PET-PEESE with the constraint that negative bias-corrected
effects are set to zero, as recommended by Stanley & Doucouliagos
(2014).

## Usage

``` r
fit_pet.peese_corrected(data)
```

## Arguments

- data:

  Data frame containing yi (effect sizes) and vi (variances)

## Value

A universe_result object with corrected estimate (minimum of 0)

## Details

When PET-PEESE produces a negative estimate, this suggests that the
entire observed effect may be due to publication bias. The corrected
version sets such estimates to zero as a conservative approach.

## References

Stanley, T. D., & Doucouliagos, H. (2014). Meta-regression
approximations to reduce publication selection bias. Research Synthesis
Methods, 5(1), 60-78.
