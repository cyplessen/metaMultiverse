# Apply a config's eligibility filters to the data

Apply a config's eligibility filters to the data

## Usage

``` r
apply_eligibility(config, data)
```

## Arguments

- config:

  An `mv_domain_config`.

- data:

  Data frame.

## Value

The filtered data with an attribute `"eligibility_log"`: a data frame of
filter name, expression, rows before/after.
