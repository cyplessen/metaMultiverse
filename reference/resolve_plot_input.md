# Resolve the results table and factor columns for a plot (internal helper)

Resolve the results table and factor columns for a plot (internal
helper)

## Usage

``` r
resolve_plot_input(
  x,
  factors = NULL,
  required = c("b", "ci.lb", "ci.ub", "pval", "k"),
  use_default = TRUE,
  require_factors = TRUE
)
```

## Arguments

- x:

  A `multiverse_result`, a `pre_post_multiverse` or a data frame of
  results.

- factors:

  `NULL` or a character vector of factor column names, optionally named
  with display labels.

- required:

  Character vector of result columns that must be present.

- use_default:

  Logical. When `factors` is `NULL`, use the input's own factor columns
  (`TRUE`) or no factors at all (`FALSE`).

- require_factors:

  Logical. Error when no factor column can be found.

## Value

A list with `data` (the results data frame, factor columns coerced to
character), `factors` (character vector of factor column names),
`labels` (named list of display labels, one per factor) and
`factor_groups` (custom group definitions, or `NULL`).
