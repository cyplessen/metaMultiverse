# Generate Dynamic Labels

Dynamically maps column names to human-readable labels using a lookup
table.

## Usage

``` r
generate_dynamic_labels(data, lookup_table)
```

## Arguments

- data:

  A data frame containing the specification data.

- lookup_table:

  A named list mapping column names to human-readable labels.

## Value

A named vector of human-readable labels for each relevant column.
