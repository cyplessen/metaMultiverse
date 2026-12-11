# Refuse pooled effect summaries across estimand cells

Runtime guard used by summary and plotting code: throws if the supplied
specification results span more than one estimand cell.

## Usage

``` r
assert_single_estimand(df, what = "an effect summary")
```

## Arguments

- df:

  Data frame of results with a `cell_id` column.

- what:

  Label for the refused quantity (used in the error message).

## Value

Invisibly TRUE if a single cell.
