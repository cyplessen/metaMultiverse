# Is a universe result a valid estimate?

A fit counts as estimated only if it produced a finite point estimate
AND finite confidence limits. Optimizers that fail without erroring
(e.g. p-uniform\* non-convergence returning an absurd estimate with NA
limits) are thereby routed to the attrition ledger as estimation
failures. The criterion is value-agnostic: it tests estimability, not
magnitude.

## Usage

``` r
is_valid_universe(fit)
```

## Arguments

- fit:

  A `universe_result`.

## Value

Logical.
