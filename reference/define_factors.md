# Define Which Factors for Multiverse Analysis

Defines study selection criteria ("which factors") with automatic
detection of simple vs. custom factor specifications. Creates the
foundation for multiverse analysis by mapping data columns to analytical
choices.

## Usage

``` r
define_factors(data, ...)
```

## Arguments

- data:

  Data frame containing meta-analysis data with which factor columns

- ...:

  Factor definitions using either simple or custom syntax (see Details)

## Value

Object of class `multiverse_factor_setup` containing:

- data:

  Original data with added wf\_\* columns

- factors:

  Data frame describing each factor:

  - `label`: User-provided factor name

  - `column`: Original data column

  - `decision`: Decision type (E/U/N)

  - `wf_internal`: Internal wf\_\* column name

  - `grouping_type`: "simple" or "custom"

- decision_map:

  Named vector mapping wf\_\* columns to decision types

- factor_groups:

  List of custom group definitions (if any)

## Details

**Simple factors** (string):

- `"column_name"` - Uses each unique level + "all combined"

- `"column_name|E"` - Adds decision type (E/U/N)

**Custom factors** (list):

    list(
      "column_name",
      decision = "U",  # Optional, default: "U"
      groups = list(
        group_name = c("level1", "level2"),
        ...
      )
    )

**Decision types:**

- `E` (Equivalent): All options theoretically equivalent

- `U` (Uncertain): Unclear which option is best (default)

- `N` (Non-equivalent): Options represent different research questions

Type N factors create separate multiverses; types E and U vary within
multiverses.

## See also

[`create_multiverse_specifications`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md)
for next pipeline step
[`check_data_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/check_data_multiverse.md)
for data validation

## Examples

``` r
if (FALSE) { # \dontrun{
# Simple factors
setup <- define_factors(
  data,
  Population = "population_type",      # Default: U
  Measure = "outcome_measure|E"        # Explicit: E
)

# Mixed simple and custom
setup <- define_factors(
  data,
  Population = "population_type|E",
  Risk_of_Bias = list(
    "rob_rating",
    decision = "U",
    groups = list(
      low_only = "low",
      low_moderate = c("low", "moderate"),
      all_studies = c("low", "moderate", "high")
    )
  ),
  Study_Design = "design_type|N"  # Creates separate multiverses
)
} # }
```
