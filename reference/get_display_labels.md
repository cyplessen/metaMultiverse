# Get Original Variable Names for Display (DEPRECATED)

\*\*Deprecated:\*\* This function is deprecated. Factor labels are now
automatically managed by the
[`define_factors`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
pipeline and stored in factor_setup objects.

## Usage

``` r
get_display_labels(wf_mapping, wf_internal = NULL)
```

## Arguments

- wf_mapping:

  Data frame created by setup_which_factors

- wf_internal:

  Character vector of internal wf\_\* column names

## Value

Named character vector for display purposes
