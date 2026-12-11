# Select One Effect Size Per Study

Reduces dependencies by selecting a single effect size from each study
based on specified criteria (largest or smallest absolute magnitude).

## Usage

``` r
collapse_one(dat, rule = c("max", "min"), abs_cols = "yi")
```

## Arguments

- dat:

  Data frame containing effect sizes

- rule:

  Character string: "max" (largest absolute effect) or "min" (smallest
  absolute effect)

- abs_cols:

  Character vector of column names to use for selection criteria
  (default: "yi")

## Value

Data frame with one row per study (the selected effect size)

## Details

This function implements a selection strategy where only one effect size
per study is retained, eliminating dependencies entirely.

**Selection rules:**

- `"max"`: Selects the effect size with the largest absolute value

- `"min"`: Selects the effect size with the smallest absolute value

**When to use:**

- `"select_max"`: When you want to focus on the strongest effects,
  assuming larger effects are more reliable or theoretically important

- `"select_min"`: When you want conservative estimates, or when smaller
  effects might be less biased
