# Generate Tooltip

Dynamically generates tooltip text for specification curve plots,
combining human-readable labels and row-level information.

## Usage

``` r
generate_tooltip(data, factor_label_lookup)
```

## Arguments

- data:

  A data frame containing the specification data.

- factor_label_lookup:

  A named list mapping column names to human-readable labels.

## Value

The input data frame with an additional \`tooltip\` column.
