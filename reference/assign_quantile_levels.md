# Assign Quantile Levels

Assigns quantile-based levels to a specified column for visualization.

## Usage

``` r
assign_quantile_levels(data, k_column, num_levels = 9)
```

## Arguments

- data:

  A data frame containing the specification data.

- k_column:

  A string specifying the column for quantile calculation (e.g., "k").

- num_levels:

  An integer specifying the number of quantile levels (default: 9).

## Value

The input data frame with an additional \`fill_levels\` column.
