# Build the crossed specification grid for a domain

Implements the two-layer estimand architecture: every combination of
N-fork levels defines an estimand cell; E/U which-forks and how-forks
vary within cells; X forks are excluded from the inference grid and
populate a separate bias-decomposition layer in which all other forks
sit at their reference levels. The grid is built once; summaries are
views of it.

## Usage

``` r
build_specification_grid(config, data, strict = TRUE)
```

## Arguments

- config:

  An `mv_domain_config`.

- data:

  Data frame for this domain.

- strict:

  Passed to
  [`validate_domain_config`](https://cyplessen.github.io/metaMultiverse/reference/validate_domain_config.md).

## Value

A data frame of class `"mv_spec_grid"` with one column per fork (keyed
by fork NAME – no positional slots), plus `domain`, `cell_id`, `layer`
("inference" or "bias"), `spec_id`, `row_id`. Attributes: `config`,
`validation`, `estimand_cells`, `fixed_forks`, `dropped_forks`,
`decision_map`, `family_map`, `attrition`.

## Details

Forks whose validation status is not `"varies"` do not vary: their
single viable level (if any) is fixed and recorded in
`attr(grid, "fixed_forks")`; forks with no viable level are dropped and
recorded in `attr(grid, "dropped_forks")`. Nothing is silently lost:
planned vs defined specification counts are in `attr(grid, "attrition")`
and suppressed levels in the validation object's availability table.
