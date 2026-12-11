# Check the per-estimator minimum number of studies

Stops with a message that says what to change when the argument
`min_studies_by_method` of
[`domain_config`](https://cyplessen.github.io/metaMultiverse/reference/domain_config.md)
is malformed.

## Usage

``` r
validate_min_studies_by_method(min_studies_by_method, min_studies)
```

## Arguments

- min_studies_by_method:

  `NULL` or a named numeric vector.

- min_studies:

  The general minimum the per-estimator values build on.

## Value

`NULL`, invisibly; called for its checks.
