# Digital Depression Intervention Meta-Analysis Dataset

A dataset containing standardized mean differences (SMD) from depression
digital intervention studies for use in demonstrating multiverse
meta-analysis.

## Usage

``` r
data_digDep
```

## Format

A data frame with rows representing effect sizes and 12 variables:

- study:

  Character. Study identifier (e.g., "Addington, 2019").

- es_id:

  Numeric. Unique effect size identifier.

- yi:

  Numeric. Effect size (standardized mean difference).

- vi:

  Numeric. Variance of the effect size.

- sei:

  Numeric. Standard error of the effect size.

- wf_1:

  Character. Technology type (website, mobile, etc.).

- wf_2:

  Character. Guidance level (guided, minimal to no support, etc.).

- wf_3:

  Character. Population type (adult, etc.).

- wf_4:

  Character. Therapy type (cbt-based, not-cbt-based, etc.).

- wf_5:

  Character. Control group type (wl = waitlist, other ctr = other
  control).

- wf_6:

  Character. Diagnostic status (cut = cutoff for diagnosis).

- wf_7:

  Character. Risk of bias (some concerns, high risk, etc.).

- wf_8:

  Character. Time point (post, follow-up).

- condition_arm1:

  Character. Description of intervention arm (cbt, other psy).

- condition_arm2:

  Character. Description of control arm (wl, other ctr).

## Source

Depression digital intervention studies compiled for multiverse
meta-analysis.

## Details

This dataset contains effect size information for digital depression
interventions. Each row represents one effect size from a study, with
multiple effect sizes possible per study. The "wf\_" columns represent
"which factors" that can be used for analytical choices in multiverse
meta-analysis.

Abbreviations:

- wl: waitlist control

- cbt: cognitive behavioral therapy

- other psy: other psychological intervention

- other ctr: other control condition

## Examples

``` r
data(data_digDep)
head(data_digDep)
#> # A tibble: 6 × 15
#>   study es_id    yi     vi   sei wf_1  wf_2  wf_3  wf_4  wf_5  wf_6  wf_7  wf_8 
#>   <chr> <dbl> <dbl>  <dbl> <dbl> <chr> <chr> <chr> <chr> <chr> <chr> <chr> <chr>
#> 1 Addi…     1 0.223 0.106  0.325 webs… mini… adul  not-… wl    cut   some… post 
#> 2 Addi…     2 0.273 0.0982 0.313 webs… mini… adul  not-… othe… cut   some… post 
#> 3 Addi…     3 0.321 0.106  0.326 webs… mini… adul  not-… wl    cut   some… post 
#> 4 Addi…     4 0.213 0.0978 0.313 webs… mini… adul  not-… othe… cut   some… post 
#> 5 Alav…     5 1.29  0.0522 0.228 webs… guid… adul  cbt-… wl    cut   high… post 
#> 6 Alav…     6 1.37  0.0533 0.231 webs… guid… adul  cbt-… wl    cut   high… foll…
#> # ℹ 2 more variables: condition_arm1 <chr>, condition_arm2 <chr>
check_data_multiverse(data_digDep)
#> Warning: Found 6 unreasonably large d detected (|d| > 2.5). Check if SD and SE were confused when calculating SMD.
#> 54 studies contribute only one effect size, 72 studies contribute multiple effect sizes.
#> Added .g and .g_se columns for metaPsyTools compatibility.
#> Data validation passed. Dataset is ready for multiverse analysis.
```
