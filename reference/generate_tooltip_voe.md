# Generate Tooltips for Vibration of Effects Plot

Creates a \`tooltip\` column for interactive plots by dynamically
summarizing key information.

## Usage

``` r
generate_tooltip_voe(
  data,
  x,
  y,
  k_col = "k",
  set_col = "set",
  factors = character(0),
  factor_labels = list()
)
```

## Arguments

- data:

  Data frame containing the input data.

- x:

  Character. Name of the x-variable column for the effect size

- y:

  Character. Name of the y-variable column for the pvalue.

- k_col:

  Character. Name of the column with the count shown in the tooltip.
  `"k"` (the default) is labelled as effect sizes, any other column as
  studies.

- set_col:

  Character. Name of the column containing the study set IDs (default:
  "set"). Omitted from the tooltip when the column is absent.

- factors:

  Character vector of factor columns whose values are appended to the
  tooltip, one line each (default: none).

- factor_labels:

  Named list of display labels for `factors`; a factor without a label
  is shown under its column name.

## Value

A data frame with an additional \`tooltip\` column.
