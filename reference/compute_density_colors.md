# Compute Density-Based Coloring

Adds a \`density\` column to the dataset based on the relationship
between two variables.

## Usage

``` r
compute_density_colors(data, x, y, colorblind_friendly = TRUE)
```

## Arguments

- data:

  Data frame containing the input data.

- x:

  Character. Name of the x-variable column.

- y:

  Character. Name of the y-variable column.

- colorblind_friendly:

  Logical. Use a colorblind-friendly palette (default: TRUE).

## Value

A data frame with an additional \`density\` column for coloring points.
