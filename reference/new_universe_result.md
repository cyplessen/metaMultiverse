# Build a universe result (internal helper)

Build a universe result (internal helper)

## Usage

``` r
new_universe_result(
  b,
  ci.lb,
  ci.ub,
  pval,
  se = NA_real_,
  tau2 = NA_real_,
  i2 = NA_real_,
  k = NA_integer_,
  convergence = TRUE,
  notes = NULL
)
```

## Arguments

- b, ci.lb, ci.ub, pval:

  Numeric scalars.

- se:

  Standard error of the pooled estimate (NA if the method does not
  provide one).

- tau2:

  Between-study variance estimate. Named tau2 – never tau – so the
  historical tau/tau-squared mislabeling cannot recur.

- i2:

  I-squared in percent (0-100).

- k:

  Number of units (studies/effects) contributing to the fit.

- convergence:

  Logical; FALSE when the fit failed or hit limits.

- notes:

  Optional character notes from the fitting function.

## Value

An object of class `c("universe_result","list")`.
