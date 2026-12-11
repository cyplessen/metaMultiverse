# Enhanced General Multiverse Function (DEPRECATED)

\*\*Deprecated:\*\* This function is deprecated. Please use
[`general_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/general_multiverse.md)
instead, which now includes all enhanced functionality.

## Usage

``` r
general_multiverse_enhanced(
  i,
  data_multiverse,
  specifications,
  k_smallest_ma = getOption("metaMultiverse.k_smallest_ma", 5)
)
```

## Arguments

- i:

  Integer. The row index in the `specifications` data frame,
  representing a single specification to be applied to the data.

- data_multiverse:

  Data frame. The dataset containing all potential studies and factors
  for the multiverse analysis.

- specifications:

  Data frame. Contains all specifications generated using
  [`create_multiverse_specifications`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md).
  Includes columns for "Which" and "How" factors. May contain custom
  group names that require mapping to actual data levels.

- k_smallest_ma:

  Integer. The smallest number of unique studies required for a valid
  meta-analysis. Defaults to 5.
