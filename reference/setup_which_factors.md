# Create Which-Factor Mapping (DEPRECATED)

\*\*Deprecated:\*\* This function is deprecated. Please use
[`define_factors`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
instead, which provides more functionality including decision type
specification (E/U/N) and custom factor groupings.

## Usage

``` r
setup_which_factors(data, which_factors = NULL, auto_detect = TRUE)
```

## Arguments

- data:

  Data frame containing the dataset

- which_factors:

  Named character vector mapping display labels to column names, e.g.,
  c("Population Type" = "pop_type", "Study Design" = "design")

- auto_detect:

  Logical. If TRUE, automatically detects existing wf\_\* columns

## Value

A list containing the prepared data and mapping information
