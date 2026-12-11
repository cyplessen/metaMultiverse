# Between-cell divergence summary (labeled between-estimand layer)

Compares estimand cells without pooling them into an effect estimate:
per-cell medians, pairwise median differences, and the share of total
specification variance lying between cells. This layer compares
estimands; it never averages them.

## Usage

``` r
summarize_divergence(result)
```

## Arguments

- result:

  An `mv_grid_result`.

## Value

List with `cell_summaries`, `between_cell_differences`,
`variance_between_share`.
