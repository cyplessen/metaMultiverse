# Validate Data for Multiverse Meta-Analysis

Validates dataset structure and content for multiverse analysis
compatibility. Checks required columns, data types, unique identifiers,
and data quality.

## Usage

``` r
check_data_multiverse(data)
```

## Arguments

- data:

  Data frame to validate. Must contain study-level and effect size data
  in either metafor format (yi/vi) or metaPsyTools format (.g/.g_se).

## Value

The input data frame (invisibly) with validation attributes added.
Compatible with pipe operations. Data will contain both yi/vi (metafor
format) and .g/.g_se (metaPsyTools format) for cross-package
compatibility.

## Details

Performs comprehensive validation:

**Required columns (in either format):**

- `study`: Study identifier (character)

- `es_id`: Unique effect size ID (numeric) - auto-generated if missing

- **Either** `yi`/`vi` (metafor) **or** `.g`/`.g_se` (metaPsyTools)

- `wf_*`: Which factor columns (character)

**Data quality checks:**

- Unique `es_id` values

- Positive variances

- Finite numeric values

- Reasonable effect size ranges

- Consistency between `vi` and `sei` (if present)

**Warnings issued for:**

- Missing values in required columns

- Extreme effect sizes (\|d\| \> 10)

- Unreasonably large Cohen's d (\|d\| \> 2.5)

- Very large variances (\> 100)

- Fewer than 3 studies

**Automatic Enhancements:**

- **es_id auto-generation**: If missing, creates unique IDs using row
  numbers

- **Bidirectional format conversion**:

  - If data has `yi`/`vi`: creates `.g` and `.g_se`

  - If data has `.g`/`.g_se`: creates `yi` and `vi`

  - If data has both: preserves both formats as-is

After validation, all data will have both formats for cross-package
compatibility.

## See also

[`define_factors`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
for next step in pipeline

## Examples

``` r
if (FALSE) { # \dontrun{
# Direct validation
validated_data <- check_data_multiverse(meta_data)

# Pipeline usage
results <- meta_data %>%
  check_data_multiverse() %>%
  define_factors(Population = "wf_1") %>%
  create_multiverse_specifications() %>%
  run_multiverse_analysis()
} # }
```
