# Run Multiverse Meta-Analysis

Executes meta-analyses across all specifications from a multiverse
setup. Handles specification failures gracefully and captures warnings
for review.

## Usage

``` r
run_multiverse_analysis(spec_output, verbose = FALSE, progress = TRUE)
```

## Arguments

- spec_output:

  Output from
  [`create_multiverse_specifications`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md)
  containing specifications and metadata. Legacy support for direct
  specifications data frame (deprecated).

- verbose:

  Logical. Print progress messages and summary. Default: FALSE

- progress:

  Logical. Display progress bar. Default: TRUE

## Value

Object of class `multiverse_result` containing:

- results:

  Data frame with one row per unique meta-analysis, including:

  - `b`: Effect size estimate

  - `ci.lb`, `ci.ub`: 95% confidence interval

  - `pval`: P-value (NA for Bayesian methods)

  - `k`: Number of effect sizes in the subset (kept for backward
    compatibility; identical to `n_es`)

  - `k_studies`: Number of unique studies in the subset

  - `n_es`: Number of effect sizes in the subset

  - `set`: Effect size IDs included

  - `full_set`: Binary (1 = all studies, 0 = subset)

  - All which/how factor columns

  - `multiverse_id`: Identifier for separate multiverses

- multiverse_warnings:

  Character vector of warnings/errors

- n_warnings:

  Total warning count

- n_attempted:

  Specifications attempted

- n_successful:

  Specifications that produced an estimate

- n_no_estimate:

  Specifications that ran but produced no usable estimate (for example a
  failed fit). Each one is listed with its reason in
  `multiverse_warnings`.

- n_final:

  Unique results after deduplication. Duplicates are removed within each
  multiverse, never across multiverses.

- factor_groups:

  Custom grouping definitions

- specifications:

  Original specification grid

- data:

  Original dataset

## Details

For each specification, the function:

1.  Filters data based on which factors

2.  Handles dependencies (aggregate/model/select)

3.  Applies the meta-analytic method

4.  Captures results or errors

Specifications that pool the same effect sizes with the same method and
dependency handling give the same result and are kept once. This is done
within each `multiverse_id`: multiverses that overlap (for example "one
subgroup" and "all studies" on one N-type factor, when a second factor
then selects the same studies in both) each keep their full set of
specifications.

Failed specifications don't stop execution. Access warnings via
`result$multiverse_warnings` for debugging.

## See also

[`define_factors`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
for factor setup
[`create_multiverse_specifications`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md)
for specification generation
[`plot_spec_curve`](https://cyplessen.github.io/metaMultiverse/reference/plot_spec_curve.md),
[`plot_voe`](https://cyplessen.github.io/metaMultiverse/reference/plot_voe.md)
for visualization

## Examples

``` r
if (FALSE) { # \dontrun{
# Complete pipeline
results <- data %>%
  check_data_multiverse() %>%
  define_factors(
    Population = "pop_type",
    Quality = list("quality",
                  decision = "U",
                  groups = list(
                    high = c("A", "B"),
                    all = c("A", "B", "C")
                  ))
  ) %>%
  create_multiverse_specifications() %>%
  run_multiverse_analysis(verbose = TRUE)

# Check warnings
results$multiverse_warnings
} # }
```
