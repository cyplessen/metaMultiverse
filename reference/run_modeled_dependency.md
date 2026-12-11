# Handle Dependencies by Modeling Hierarchical Structure

Explicitly models the hierarchical structure of effect sizes nested
within studies using multilevel meta-analysis or robust variance
estimation.

## Usage

``` r
run_modeled_dependency(dat, ma_method)
```

## Arguments

- dat:

  Data frame with `yi`, `vi`, `es_id`, and `study` columns

- ma_method:

  Character string specifying the multilevel method ("three-level" or
  "rve")

## Value

A `universe_result` object with results, or `universe_NA` if
inappropriate/failed

## Details

This approach directly models the dependency structure without
aggregation:

1.  Checks if multiple studies contribute multiple effect sizes

2.  Validates that the method supports dependency modeling

3.  Applies multilevel modeling (3-level) or robust variance estimation
    (RVE)

**Available methods:**

- `"three-level"`: Three-level meta-analysis with random effects for
  studies and effect sizes within studies

- `"rve"`: Robust variance estimation with cluster-robust standard
  errors

**When to use:** When you want to model the dependency structure
explicitly and have sufficient studies with multiple effect sizes.
Particularly useful when the dependency structure is complex or
heterogeneous across studies.

**Requirements:**

- At least some studies must contribute multiple effect sizes

- Sufficient number of studies for stable estimation (typically \>=10)

- Proper study and effect size identifiers (`study`, `es_id`)
