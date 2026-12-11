# Attach plausibility flags to a dataset

Convenience wrapper: runs
[`flag_effect_sizes`](https://cyplessen.github.io/metaMultiverse/reference/flag_effect_sizes.md)
and binds `flag_effect`, `flag_power`, `flag_rob`, `flag_score`,
`flag_profile`, `flagged` onto the data by position (no bind_cols
alignment risk: inputs are taken from the same data frame).

## Usage

``` r
add_plausibility_flags(data, smd_col = "yi", se_col = NULL, high_rob, ...)
```

## Arguments

- data:

  Data frame.

- smd_col, se_col:

  Column names for the standardized mean difference and its standard
  error.

- high_rob:

  Logical vector (TRUE = not low RoB) or the name of a logical column in
  `data`.

- ...:

  Passed to
  [`flag_effect_sizes`](https://cyplessen.github.io/metaMultiverse/reference/flag_effect_sizes.md)
  (`reference` is required).

## Value

`data` with the six flag columns appended and the thresholds stored in
`attr(, "flag_thresholds")`.
