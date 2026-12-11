# Create Multiverse Specifications

Generates a grid of analysis specifications from factor definitions.
Each specification represents one unique combination of study selection
criteria, meta-analytic method, and dependency handling approach.

## Usage

``` r
create_multiverse_specifications(
  factor_setup,
  ma_methods = NULL,
  dependencies = c("aggregate", "modeled")
)
```

## Arguments

- factor_setup:

  Output from
  [`define_factors`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
  containing factor definitions, decision types, and optional custom
  groupings

- ma_methods:

  Character vector of meta-analytic methods. Default: NULL (uses all
  available methods)

- dependencies:

  Character vector of dependency handling strategies. Default:
  c("aggregate", "modeled")

## Value

List containing:

- specifications:

  Data frame where each row is one analysis specification with:

  - Which factor columns (wf\_\*) with levels or group names

  - `ma_method`: Meta-analytic method to apply

  - `dependency`: Dependency handling strategy

  - `multiverse_id`: Identifier for separate multiverses (from N-type
    factors)

  - `row_id`: Unique specification identifier

- number_specs:

  Total number of specifications generated

- factor_setup:

  Original factor setup (preserved for downstream use)

## Details

Specification generation follows these rules:

- **E/U factors**: Create options for each level plus "total\_\*" (all
  combined)

- **N factors**: Create separate multiverses for each level (no
  combinations)

- **Custom groups**: Use group names instead of raw data levels

- **Valid combinations**: Only includes method-dependency pairs that are
  compatible

Available methods retrieved via
[`list_ma_methods`](https://cyplessen.github.io/metaMultiverse/reference/list_ma_methods.md).
Invalid method-dependency combinations are automatically filtered out.

## See also

[`define_factors`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
for factor setup
[`list_ma_methods`](https://cyplessen.github.io/metaMultiverse/reference/list_ma_methods.md)
for available methods
[`run_multiverse_analysis`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_analysis.md)
for executing specifications

## Examples

``` r
if (FALSE) { # \dontrun{
# Basic usage with defaults
specs <- setup %>%
  create_multiverse_specifications()

# Specific methods only
specs <- setup %>%
  create_multiverse_specifications(
    ma_methods = c("reml", "fe", "pet-peese"),
    dependencies = "aggregate"
  )

# Pipeline usage
results <- data %>%
  check_data_multiverse() %>%
  define_factors(
    Population = "pop_type|E",
    Quality = "quality|N"
  ) %>%
  create_multiverse_specifications() %>%
  run_multiverse_analysis()
} # }
```
