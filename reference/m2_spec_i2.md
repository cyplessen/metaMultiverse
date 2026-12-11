# M2 – Specification-I2: fragility relative to sampling uncertainty

Variance of the curve estimates relative to median squared standard
error across specifications (Higgins-Thompson logic at the specification
level), plus the more readable curve range in SE units. Near 0: analytic
wobble within sampling noise (answers the objection that variation may
be a power artifact); near 1: analytic choices move the estimate far
beyond sampling uncertainty. Provisional primary metric (decision D5).

## Usage

``` r
m2_spec_i2(result, cell)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Estimand cell id.

## Value

One-row data frame: v_spec, med_se2, spec_i2, range_in_se, n_specs.
