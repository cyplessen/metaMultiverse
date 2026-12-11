# Trace a specification id back to its configuration and result

Implements the traceability requirement: every estimate carries a
`spec_id`; this returns spec definition, fork warrants, estimand
declaration, result row, diagnostics, and any attrition entries.

## Usage

``` r
lookup_spec(result, spec_id)
```

## Arguments

- result:

  An `mv_grid_result`.

- spec_id:

  A specification id.

## Value

A list with elements `spec`, `estimand`, `forks`
(decision/family/justification per fork), `result`, `audit`,
`attrition`.
