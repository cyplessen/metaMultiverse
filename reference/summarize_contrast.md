# Summarise a paired contrast per estimand cell

Summarise a paired contrast per estimand cell

## Usage

``` r
summarize_contrast(pairs, unpaired, cell_ids)
```

## Arguments

- pairs:

  The `pairs` table of
  [`fork_contrast`](https://cyplessen.github.io/metaMultiverse/reference/fork_contrast.md).

- unpaired:

  The `unpaired` table.

- cell_ids:

  Cells to report, also those without any pair.

## Value

Data frame with one row per cell.
