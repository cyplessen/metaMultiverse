# Get Original Column Names (DEPRECATED)

\*\*Deprecated:\*\* This function is deprecated. Factor column
information is now automatically managed by the
[`define_factors`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
pipeline.

## Usage

``` r
get_original_names(wf_mapping, wf_internal = NULL)
```

## Arguments

- wf_mapping:

  Data frame created by setup_which_factors

- wf_internal:

  Character vector of internal wf\_\* column names

## Value

Named character vector of original column names
