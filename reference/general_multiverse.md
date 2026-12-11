# General Multiverse Meta-Analysis Handler

A core function for dynamically applying multiverse meta-analysis
specifications to subsets of data, applying "Which" factors and "How"
factors based on user-specified configurations. Supports both simple
factor levels and custom factor groupings.

## Usage

``` r
general_multiverse(
  i,
  data_multiverse,
  specifications,
  factor_groups = NULL,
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

- factor_groups:

  Optional list of custom factor groupings. When provided, enables
  mapping from group names in specifications to actual data levels.
  Structure:
  `list(wf_1 = list(group_name = c(level1, level2), ...), ...)`.

- k_smallest_ma:

  Integer. The smallest number of unique studies required for a valid
  meta-analysis. Defaults to 5.

## Value

A data frame containing the results of the specified meta-analysis,
including the: - Effect size estimate (`b`), - Confidence intervals
(`ci.lb` and `ci.ub`), - P-value (`pval`), - Number of effect sizes in
the subset (`k`; the same number is also returned as `n_es`), - Set of
effect size IDs included in the analysis (`set`), - Number of unique
studies in the subset (`k_studies`), - The corresponding specification
parameters. Returns `NULL` if insufficient studies remain after
filtering.

## Details

This function dynamically filters the input data based on "Which"
factors (e.g., `wf_1`, `wf_2`, etc.) and applies "How" factors
(`ma_method` and `dependency`). The analysis only proceeds if the subset
contains at least `k_smallest_ma` unique studies. Supports both
`aggregate` and `modeled` dependencies.

When custom factor groupings are provided, the function maps group names
in specifications to actual data levels before filtering. For example,
if a specification contains "conservative" for `wf_1`, and the factor
groups define `conservative = "low risk"`, the function filters for
studies where `wf_1 == "low risk"`.

## Custom Factor Group Processing

When custom factor groupings are provided:

1.  Function examines each "Which factor" column in the specification

2.  If a value matches a custom group name, maps it to corresponding
    data levels

3.  Filters data to include only studies matching the mapped levels

4.  Falls back to direct matching for non-grouped factors

5.  Handles "total\_\*" values by including all levels (no filtering)

## Examples

``` r
# Standard usage without custom groupings
data_multiverse <- data.frame(
  study = rep(paste0("S", 1:5), each = 2),
  es_id = 1:10,
  yi = rnorm(10, mean = 0.5),
  vi = runif(10, min = 0.01, max = 0.1),
  wf_1 = rep(c("A", "B"), times = 5)
)
specifications <- data.frame(
  multiverse_id = 1:2,
  wf_1 = c("A", "B"),
  dependency = "aggregate",
  ma_method = "reml"
)
result <- general_multiverse(1, data_multiverse, specifications)

# Usage with custom factor groupings
factor_groups <- list(
  wf_1 = list(
    "low_risk" = "low risk",
    "exclude_high" = c("low risk", "some concerns")
  )
)
specifications <- data.frame(
  multiverse_id = 1,
  wf_1 = "exclude_high",  # This will map to c("low risk", "some concerns")
  dependency = "aggregate",
  ma_method = "reml"
)
result <- general_multiverse(1, data_multiverse, specifications, factor_groups)
#> Warning: Specification 1 skipped: only 0 unique studies found (threshold = 5).
```
