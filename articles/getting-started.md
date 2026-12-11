# Getting Started with metaMultiverse

## Introduction ![metaMultiverse hex logo](../reference/figures/logo.svg)

Meta-analysis requires making many analytical decisions: Which studies
to include? How to handle dependencies? Which statistical model? The
**multiverse approach** systematically explores how these choices affect
your conclusions.

This vignette shows you how to conduct a multiverse meta-analysis in 5
simple steps.

**Want more depth?** See `vignette("multiverse-theory-practice")` for
comprehensive theoretical background and advanced usage.

### Installation

``` r

# From GitHub
# devtools::install_github("yourname/metaMultiverse")

# Load package
library(metaMultiverse)
library(dplyr)  # For pipe operations
```

### The Basic Pipeline

Every multiverse meta-analysis follows this pattern:

``` r

results <- your_data %>%
  check_data_multiverse() %>%           # Step 1: Validate data
  define_factors(...) %>%                # Step 2: Define analytical choices
  create_multiverse_specifications() %>% # Step 3: Generate all combinations
  run_multiverse_analysis()              # Step 4: Run all analyses
```

Let’s walk through each step with a real example.

------------------------------------------------------------------------

## Example: Digital Depression Interventions

We’ll analyze the effectiveness of digital interventions for depression
using the built-in `data_digDep` dataset.

### Load and Inspect Data

``` r

# Load example data
data("data_digDep")

# Quick look
cat("Dataset dimensions:", nrow(data_digDep), "effect sizes from",
    length(unique(data_digDep$study)), "studies\n")
#> Dataset dimensions: 263 effect sizes from 126 studies

# View first few rows
head(data_digDep[, c("study", "es_id", "yi", "vi", "wf_1", "wf_2", "wf_3")])
#> # A tibble: 6 × 7
#>   study           es_id    yi     vi wf_1    wf_2                  wf_3 
#>   <chr>           <dbl> <dbl>  <dbl> <chr>   <chr>                 <chr>
#> 1 Addington, 2019     1 0.223 0.106  website minimal to no support adul 
#> 2 Addington, 2019     2 0.273 0.0982 website minimal to no support adul 
#> 3 Addington, 2019     3 0.321 0.106  website minimal to no support adul 
#> 4 Addington, 2019     4 0.213 0.0978 website minimal to no support adul 
#> 5 Alavi, 2016         5 1.29  0.0522 website guided                adul 
#> 6 Alavi, 2016         6 1.37  0.0533 website guided                adul
```

The dataset contains: - `study`: Study identifier - `es_id`: Effect size
ID (unique for each effect) - `yi`: Effect size (Hedges’ g) - `vi`:
Variance of effect size - `wf_1` through `wf_8`: “Which factors”
(analytical choice variables)

------------------------------------------------------------------------

## Step 1: Validate Your Data

The first step ensures your data is properly formatted:

``` r

data_validated <- data_digDep %>%
  check_data_multiverse()
```

**What this checks:** - Required columns exist (`study`, `es_id`, `yi`,
`vi`) - Data types are correct - No non-finite values (Inf, NaN) -
Positive variances - Unique effect size IDs - Reasonable effect size
ranges

The function returns your data (invisibly) with validation attributes,
so you can pipe it directly to the next step.

------------------------------------------------------------------------

## Step 2: Define Your Analytical Choices

This is where you specify the “forking paths” in your analysis. There
are three types of decisions:

- **E (Equivalent)**: Options are theoretically interchangeable
- **U (Uncertain)**: Unclear which option is best
- **N (Non-equivalent)**: Different research questions (creates separate
  multiverses)

For detailed theoretical background on the E/U/N framework, see
`vignette("multiverse-theory-practice")`.

### Simple Example: One Factor

``` r

factor_setup_simple <- data_validated %>%
  define_factors(
    Population = "wf_3|E"  # Population type (Equivalent decision)
  )
#> 
#> [OK] Factor setup complete
#> ========================================================
#> [*] Population (simple)
#>    Column: wf_3 | Decision: E (Equivalent - will include multiverse options)
#>    Levels: adul, med, other group, ppd, young (+ all combined)
#> 
#> ========================================================
#> Total: 1 factors (1 simple, 0 custom)

# View the setup
print(factor_setup_simple$factors)
#>        label column decision wf_internal grouping_type
#> 1 Population   wf_3        E        wf_1        simple
```

This creates options for: - Each individual level (e.g., “adult”) - All
levels combined (“total_wf_3”)

### Realistic Example: Multiple Factors

``` r

factor_setup <- data_validated %>%
  define_factors(
    Population = "wf_3|E",      # Adults, mixed, etc.
    Guidance = "wf_2|U",         # Guided vs. self-help (uncertain which is best)
    TimePoint = "wf_8|N"         # Post vs. follow-up (different questions!)
  )
#> 
#> [OK] Factor setup complete
#> ========================================================
#> [*] Population (simple)
#>    Column: wf_3 | Decision: E (Equivalent - will include multiverse options)
#>    Levels: post, follow-up (+ all combined)
#> 
#> [*] Guidance (simple)
#>    Column: wf_2 | Decision: U (Uncertain - will create multiverse options)
#>    Levels: minimal to no support, guided, automated encouragement, human encouragement (+ all combined)
#> 
#> [*] TimePoint (simple)
#>    Column: wf_8 | Decision: N (Non-equivalent - will create separate analyses)
#>    Levels: post, follow-up (+ all combined)
#> 
#> ========================================================
#> Total: 3 factors (3 simple, 0 custom)

# Summary
cat("\nFactor summary:\n")
#> 
#> Factor summary:
print(factor_setup$factors)
#>        label column decision wf_internal grouping_type
#> 1 Population   wf_3        E        wf_1        simple
#> 2   Guidance   wf_2        U        wf_2        simple
#> 3  TimePoint   wf_8        N        wf_3        simple

cat("\nDecision types:\n")
#> 
#> Decision types:
print(table(factor_setup$factors$type))
#> < table of extent 0 >
```

**Important:** Type N factors create **separate multiverses**. Here,
post-treatment and follow-up are analyzed separately because they answer
different research questions.

### Advanced: Custom Groupings

Instead of analyzing each level individually, you can create custom
groupings:

``` r

factor_setup_custom <- data_validated %>%
  define_factors(
    # Simple factor
    Population = "wf_3|E",

    # Custom grouped factor
    Guidance = "wf_2|U|guided={guided}|minimal={unguided,minimal_guidance,no_guidance}"
  )
#> 
#> [OK] Factor setup complete
#> ========================================================
#> [*] Population (simple)
#>    Column: wf_3 | Decision: E (Equivalent - will include multiverse options)
#>    Levels: adul, med, other group, ppd, young (+ all combined)
#> 
#> [*] Guidance (simple)
#>    Column: wf_2 | Decision: U (Uncertain - will create multiverse options)
#>    Levels: minimal to no support, guided, automated encouragement, human encouragement (+ all combined)
#> 
#> ========================================================
#> Total: 2 factors (2 simple, 0 custom)

cat("\nCustom groupings:\n")
#> 
#> Custom groupings:
print(factor_setup_custom$factor_groups)
#> list()
```

**Syntax:** `"column|Type|group_name={level1,level2}"`

This is useful for: - Combining rare categories - Testing theoretically
motivated groupings - Sensitivity analyses with different thresholds

### N-Type Custom Factors: Separate Multiverses

Custom factors can also use Type N decisions to create separate
multiverses (new in v0.2.3):

``` r

factor_setup_n <- data_validated %>%
  define_factors(
    Population = "wf_3|U",

    # N-type custom factor creates separate multiverses
    RiskOfBias = list(
      column = "wf_7",
      decision = "N",
      groups = list(
        low_only = "low risk",
        low_moderate = c("low risk", "some concerns"),
        all_studies = c("low risk", "some concerns", "high risk")
      )
    )
  )
```

This creates **three separate multiverses** (one per risk level), not
one combined multiverse. Each is analyzed independently because they
represent different research questions about study quality.

------------------------------------------------------------------------

## Step 3: Create All Specifications

Now generate every combination of your choices:

``` r

specs <- factor_setup %>%
  create_multiverse_specifications(
    ma_methods = c("fe", "reml", "pm"),               # 3 methods
    dependencies = c("aggregate", "select_max")        # 2 dependency strategies
  )
#> 
#> [*] Multiverse Specifications Created
#> ========================================================
#>   360 specifications
#>   2 multiverse(s)
#>   3 factors included
#>   3 methods x 2 dependencies
#> 
#> [!] Non-equivalent factors creating separate analyses:
#>    - TimePoint

cat("Specifications created:\n")
#> Specifications created:
cat("  Total:", specs$number_specs, "\n")
#>   Total: 360
cat("  Unique multiverses:",
    length(unique(specs$specifications$multiverse_id)), "\n")
#>   Unique multiverses: 2
```

**What just happened?**

The function created all valid combinations: - 3 factors (Population,
Guidance, TimePoint) - Each E/U factor has multiple levels + “total” - 3
meta-analytic methods - 2 dependency handling strategies

**Type N factor effect:** Since TimePoint is Type N, we have separate
multiverses for post-treatment and follow-up.

#### Available Methods

``` r

# See all available methods
cat("Available MA methods:\n")
#> Available MA methods:
print(list_ma_methods())
#>  [1] "bayesmeta"           "uwls"                "pet-peese"          
#>  [4] "waap"                "pet-peese-corrected" "p-uniform"          
#>  [7] "pm"                  "fe"                  "three-level"        
#> [10] "hk-sj"               "rve"                 "reml"
```

Methods include: - **Standard**: FE, REML (with the Knapp-Hartung
interval, never narrower than the normal-theory interval), Paule-Mandel,
Hartung-Knapp/Sidik-Jonkman - **Bias correction**: PET-PEESE,
p-uniform\*, UWLS, WAAP - **Dependency modeling**: Three-level, RVE -
**Bayesian**: bayesmeta (optional, slow) - **On demand**:
[`register_metafor_estimators()`](https://cyplessen.github.io/metaMultiverse/reference/register_metafor_estimators.md)
adds DerSimonian-Laird (`dl`) and the Knapp-Hartung variants `dl_hk`,
`reml_hk`, `pm_hk` and REML with the normal-theory interval (`reml_z`)
(how the interval works:
[`?register_metafor_estimators`](https://cyplessen.github.io/metaMultiverse/reference/register_metafor_estimators.md))

#### Dependency Strategies

Three ways to handle multiple effect sizes per study:

1.  **aggregate**: Combine effects within studies (default)
2.  **select_max**: Pick largest effect per study
3.  **select_min**: Pick smallest effect per study
4.  **modeled**: Model dependencies explicitly (3-level, RVE only)

------------------------------------------------------------------------

## Step 4: Run All Analyses

Execute every specification:

``` r

results <- specs %>%
  run_multiverse_analysis(
    verbose = FALSE,  # Set TRUE to see progress details
    progress = TRUE   # Show progress bar
  )
#>   |                                                                    |                                                            |   0%  |                                                                    |                                                            |   1%  |                                                                    |=                                                           |   1%  |                                                                    |=                                                           |   2%  |                                                                    |==                                                          |   2%  |                                                                    |==                                                          |   3%  |                                                                    |==                                                          |   4%  |                                                                    |===                                                         |   4%  |                                                                    |===                                                         |   5%  |                                                                    |===                                                         |   6%  |                                                                    |====                                                        |   6%  |                                                                    |====                                                        |   7%  |                                                                    |====                                                        |   8%  |                                                                    |=====                                                       |   8%  |                                                                    |=====                                                       |   9%  |                                                                    |======                                                      |   9%  |                                                                    |======                                                      |  10%  |                                                                    |======                                                      |  11%  |                                                                    |=======                                                     |  11%  |                                                                    |=======                                                     |  12%  |                                                                    |========                                                    |  12%  |                                                                    |========                                                    |  13%  |                                                                    |========                                                    |  14%  |                                                                    |=========                                                   |  14%  |                                                                    |=========                                                   |  15%  |                                                                    |=========                                                   |  16%  |                                                                    |==========                                                  |  16%  |                                                                    |==========                                                  |  17%  |                                                                    |==========                                                  |  18%  |                                                                    |===========                                                 |  18%  |                                                                    |===========                                                 |  19%  |                                                                    |============                                                |  19%  |                                                                    |============                                                |  20%  |                                                                    |============                                                |  21%  |                                                                    |=============                                               |  21%  |                                                                    |=============                                               |  22%  |                                                                    |==============                                              |  22%  |                                                                    |==============                                              |  23%  |                                                                    |==============                                              |  24%  |                                                                    |===============                                             |  24%  |                                                                    |===============                                             |  25%  |                                                                    |===============                                             |  26%  |                                                                    |================                                            |  26%  |                                                                    |================                                            |  27%  |                                                                    |================                                            |  28%  |                                                                    |=================                                           |  28%  |                                                                    |=================                                           |  29%  |                                                                    |==================                                          |  29%  |                                                                    |==================                                          |  30%  |                                                                    |==================                                          |  31%  |                                                                    |===================                                         |  31%  |                                                                    |===================                                         |  32%  |                                                                    |====================                                        |  32%  |                                                                    |====================                                        |  33%  |                                                                    |====================                                        |  34%  |                                                                    |=====================                                       |  34%  |                                                                    |=====================                                       |  35%  |                                                                    |=====================                                       |  36%  |                                                                    |======================                                      |  36%  |                                                                    |======================                                      |  37%  |                                                                    |======================                                      |  38%  |                                                                    |=======================                                     |  38%  |                                                                    |=======================                                     |  39%  |                                                                    |========================                                    |  39%  |                                                                    |========================                                    |  40%  |                                                                    |========================                                    |  41%  |                                                                    |=========================                                   |  41%  |                                                                    |=========================                                   |  42%  |                                                                    |==========================                                  |  42%  |                                                                    |==========================                                  |  43%  |                                                                    |==========================                                  |  44%  |                                                                    |===========================                                 |  44%  |                                                                    |===========================                                 |  45%  |                                                                    |===========================                                 |  46%  |                                                                    |============================                                |  46%  |                                                                    |============================                                |  47%  |                                                                    |============================                                |  48%  |                                                                    |=============================                               |  48%  |                                                                    |=============================                               |  49%  |                                                                    |==============================                              |  49%  |                                                                    |==============================                              |  50%  |                                                                    |==============================                              |  51%  |                                                                    |===============================                             |  51%  |                                                                    |===============================                             |  52%  |                                                                    |================================                            |  52%  |                                                                    |================================                            |  53%  |                                                                    |================================                            |  54%  |                                                                    |=================================                           |  54%  |                                                                    |=================================                           |  55%  |                                                                    |=================================                           |  56%  |                                                                    |==================================                          |  56%  |                                                                    |==================================                          |  57%  |                                                                    |==================================                          |  58%  |                                                                    |===================================                         |  58%  |                                                                    |===================================                         |  59%  |                                                                    |====================================                        |  59%  |                                                                    |====================================                        |  60%  |                                                                    |====================================                        |  61%  |                                                                    |=====================================                       |  61%  |                                                                    |=====================================                       |  62%  |                                                                    |======================================                      |  62%  |                                                                    |======================================                      |  63%  |                                                                    |======================================                      |  64%  |                                                                    |=======================================                     |  64%  |                                                                    |=======================================                     |  65%  |                                                                    |=======================================                     |  66%  |                                                                    |========================================                    |  66%  |                                                                    |========================================                    |  67%  |                                                                    |========================================                    |  68%  |                                                                    |=========================================                   |  68%  |                                                                    |=========================================                   |  69%  |                                                                    |==========================================                  |  69%  |                                                                    |==========================================                  |  70%  |                                                                    |==========================================                  |  71%  |                                                                    |===========================================                 |  71%  |                                                                    |===========================================                 |  72%  |                                                                    |============================================                |  72%  |                                                                    |============================================                |  73%  |                                                                    |============================================                |  74%  |                                                                    |=============================================               |  74%  |                                                                    |=============================================               |  75%  |                                                                    |=============================================               |  76%  |                                                                    |==============================================              |  76%  |                                                                    |==============================================              |  77%  |                                                                    |==============================================              |  78%  |                                                                    |===============================================             |  78%  |                                                                    |===============================================             |  79%  |                                                                    |================================================            |  79%  |                                                                    |================================================            |  80%  |                                                                    |================================================            |  81%  |                                                                    |=================================================           |  81%  |                                                                    |=================================================           |  82%  |                                                                    |==================================================          |  82%  |                                                                    |==================================================          |  83%  |                                                                    |==================================================          |  84%  |                                                                    |===================================================         |  84%  |                                                                    |===================================================         |  85%  |                                                                    |===================================================         |  86%  |                                                                    |====================================================        |  86%  |                                                                    |====================================================        |  87%  |                                                                    |====================================================        |  88%  |                                                                    |=====================================================       |  88%  |                                                                    |=====================================================       |  89%  |                                                                    |======================================================      |  89%  |                                                                    |======================================================      |  90%  |                                                                    |======================================================      |  91%  |                                                                    |=======================================================     |  91%  |                                                                    |=======================================================     |  92%  |                                                                    |========================================================    |  92%  |                                                                    |========================================================    |  93%  |                                                                    |========================================================    |  94%  |                                                                    |=========================================================   |  94%  |                                                                    |=========================================================   |  95%  |                                                                    |=========================================================   |  96%  |                                                                    |==========================================================  |  96%  |                                                                    |==========================================================  |  97%  |                                                                    |==========================================================  |  98%  |                                                                    |=========================================================== |  98%  |                                                                    |=========================================================== |  99%  |                                                                    |============================================================|  99%  |                                                                    |============================================================| 100%
```

**What happens:** - Each specification is analyzed - Failed
specifications are logged (but don’t stop the process) - Results are
combined into a clean data frame

#### Examine Results

``` r

cat("Analysis summary:\n")
#> Analysis summary:
cat("  Attempted:", results$n_attempted, "\n")
#>   Attempted: 360
cat("  Successful:", results$n_successful, "\n")
#>   Successful: 156
cat("  Success rate:",
    round(100 * results$n_successful / results$n_attempted, 1), "%\n")
#>   Success rate: 43.3 %

# Effect size summary
cat("\nEffect sizes:\n")
#> 
#> Effect sizes:
summary(results$results$b)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>  0.1700  0.3124  0.4368  0.4359  0.5416  0.8331

# Sample of results
cat("\nFirst few results:\n")
#> 
#> First few results:
head(results$results[, c("b", "ci.lb", "ci.ub", "pval", "k",
                        "ma_method", "dependency")])
#>            b     ci.lb     ci.ub          pval  k ma_method dependency
#> 1  0.2403946 0.1937875 0.2870018  5.025217e-24 26        fe  aggregate
#> 6  0.2689269 0.2309756 0.3068783  7.439126e-44 40        fe  aggregate
#> 7  0.6511588 0.5997562 0.7025614 4.418970e-136 69        fe  aggregate
#> 8  0.4373438 0.3651997 0.5094878  1.477235e-32 21        fe  aggregate
#> 9  0.3413810 0.2240996 0.4586623  1.163174e-08  9        fe  aggregate
#> 10 0.4254303 0.2832608 0.5675998  4.490561e-09 10        fe  aggregate
```

------------------------------------------------------------------------

## Step 5: Visualize Results

The package provides two main visualizations:

### Specification Curve

Shows all effect sizes sorted by magnitude, with specification details
below:

``` r

plot_spec_curve(results, interactive = FALSE)
```

![](getting-started_files/figure-html/spec-curve-1.png)

**How to read this:** - **Top panel**: Effect sizes sorted from smallest
to largest - **Bottom panels**: Which specification choices produced
each result - **Colors**: Number of studies (k) in each analysis

### Vibration of Effects (VoE)

Explores the relationship between effect size and p-value:

``` r

plot_voe(results, interactive = FALSE)
```

![](getting-started_files/figure-html/voe-plot-1.png)

**How to read this:** - **X-axis**: Effect size - **Y-axis**: P-value
(log scale) - **Density**: Color indicates concentration of results -
**Red line**: p = 0.05 threshold

------------------------------------------------------------------------

## Interpreting Your Multiverse

### Key Questions

#### 1. Are results consistent?

``` r

# Proportion of positive effects
cat("Positive effects:",
    round(100 * mean(results$results$b > 0, na.rm = TRUE), 1), "%\n")
#> Positive effects: 100 %

# Proportion significant
cat("Significant (p < .05):",
    round(100 * mean(results$results$pval < 0.05, na.rm = TRUE), 1), "%\n")
#> Significant (p < .05): 93.6 %

# Effect size range
cat("Effect size range: [",
    round(min(results$results$b, na.rm = TRUE), 3), ", ",
    round(max(results$results$b, na.rm = TRUE), 3), "]\n", sep = "")
#> Effect size range: [0.17, 0.833]
```

#### 2. Which choices matter most?

``` r

# Effect sizes by method
results$results %>%
  group_by(ma_method) %>%
  summarise(
    n = n(),
    mean_b = mean(b, na.rm = TRUE),
    sd_b = sd(b, na.rm = TRUE)
  ) %>%
  arrange(desc(mean_b))
#> # A tibble: 3 × 4
#>   ma_method     n mean_b  sd_b
#>   <chr>     <int>  <dbl> <dbl>
#> 1 pm           52  0.486 0.141
#> 2 reml         52  0.474 0.151
#> 3 fe           52  0.347 0.120
```

``` r

# Effect sizes by dependency strategy
results$results %>%
  group_by(dependency) %>%
  summarise(
    n = n(),
    mean_b = mean(b, na.rm = TRUE),
    sd_b = sd(b, na.rm = TRUE)
  ) %>%
  arrange(desc(mean_b))
#> # A tibble: 2 × 4
#>   dependency     n mean_b  sd_b
#>   <chr>      <int>  <dbl> <dbl>
#> 1 select_max    78  0.445 0.162
#> 2 aggregate     78  0.426 0.140
```

#### 3. How do multiverses differ?

``` r

# Compare separate multiverses (from Type N factors)
results$results %>%
  group_by(multiverse_id) %>%
  summarise(
    n_specs = n(),
    mean_b = mean(b, na.rm = TRUE),
    median_b = median(b, na.rm = TRUE),
    min_b = min(b, na.rm = TRUE),
    max_b = max(b, na.rm = TRUE)
  )
#> # A tibble: 2 × 6
#>   multiverse_id n_specs mean_b median_b min_b max_b
#>   <chr>           <int>  <dbl>    <dbl> <dbl> <dbl>
#> 1 follow-up          48  0.323    0.277 0.170 0.592
#> 2 post              108  0.486    0.489 0.240 0.833
```

------------------------------------------------------------------------

## Advanced Topics

### Setting Minimum Studies

Control the minimum number of studies required:

``` r

# Set globally (default is 5)
options(metaMultiverse.k_smallest_ma = 10)

# Then run analysis
results <- specs %>%
  run_multiverse_analysis()
```

### Pre/Post Data: The Effect-Size Metric as a Factor

The pipeline above starts from precomputed `yi`/`vi`. When trials report
arm-level pre/post means and SDs, the effect-size metric is itself an
analytical decision: post-test SMD, SMD of change scores (with an
assumed pre-post correlation for the change SD), standardized mean
change, or a reported adjusted difference.
[`run_pre_post_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md)
runs the standard pipeline once per metric and stacks the results, so
the metric enters the multiverse as a “how” factor next to `ma_method`
and `dependency`.

``` r

d <- data.frame(
  study = paste("Study", 1:8),
  n_1 = c(30, 40, 25, 50, 20, 35, 45, 28), n_2 = c(32, 38, 27, 48, 22, 33, 44, 30),
  pre_1_m = c(24, 22, 25, 23, 26, 21, 24, 22), pre_1_sd = 6,
  pre_2_m = c(23, 23, 24, 23, 25, 22, 24, 23), pre_2_sd = 6,
  post_1_m = c(14, 12, 15, 13, 16, 11, 14, 12), post_1_sd = 8,
  post_2_m = c(13, 12, 12, 13, 14, 12, 13, 11), post_2_sd = 8,
  rater = rep(c("clinician", "self"), 4)
)

# Effect sizes for one metric
head(compute_pre_post_es(d, "change_smd_r0.5")[, c("study", "yi", "vi")], 3)
#>     study        yi         vi
#> 1 Study 1 0.0000000 0.06458333
#> 2 Study 2 0.1373013 0.05143663
#> 3 Study 3 0.2731654 0.07775453

# The metric as a factor: one run per row of es_grid, results stacked
register_metafor_estimators()   # adds dl, dl_hk, reml_hk, pm_hk, reml_z
mv <- run_pre_post_multiverse(
  d,
  which_factors = list(rater = "rater|E"),
  es_grid = data.frame(
    es_metric = c("post_smd", "change_smd_r0.5", "smc_r0.5"),
    imputed_post_sd = "borrow"
  ),
  ma_methods = c("reml", "dl_hk"),
  dependencies = "aggregate",
  k_smallest_ma = 3,
  verbose = FALSE
)
#> 
#> [OK] Factor setup complete
#> ========================================================
#> [*] rater (simple)
#>    Column: rater | Decision: E (Equivalent - will include multiverse options)
#>    Levels: clinician, self (+ all combined)
#> 
#> ========================================================
#> Total: 1 factors (1 simple, 0 custom)
#> 
#> 
#> [*] Multiverse Specifications Created
#> ========================================================
#>   6 specifications
#>   1 multiverse(s)
#>   1 factors included
#>   2 methods x 1 dependencies
#> 
#> [OK] Factor setup complete
#> ========================================================
#> [*] rater (simple)
#>    Column: rater | Decision: E (Equivalent - will include multiverse options)
#>    Levels: clinician, self (+ all combined)
#> 
#> ========================================================
#> Total: 1 factors (1 simple, 0 custom)
#> 
#> 
#> [*] Multiverse Specifications Created
#> ========================================================
#>   6 specifications
#>   1 multiverse(s)
#>   1 factors included
#>   2 methods x 1 dependencies
#> 
#> [OK] Factor setup complete
#> ========================================================
#> [*] rater (simple)
#>    Column: rater | Decision: E (Equivalent - will include multiverse options)
#>    Levels: clinician, self (+ all combined)
#> 
#> ========================================================
#> Total: 1 factors (1 simple, 0 custom)
#> 
#> 
#> [*] Multiverse Specifications Created
#> ========================================================
#>   6 specifications
#>   1 multiverse(s)
#>   1 factors included
#>   2 methods x 1 dependencies

mv$results %>%
  group_by(es_metric) %>%
  summarise(n_analyses = n(), median_g = round(median(b), 3), .groups = "drop")
#> # A tibble: 3 × 3
#>   es_metric       n_analyses median_g
#>   <chr>                <int>    <dbl>
#> 1 change_smd_r0.5          6    0.107
#> 2 post_smd                 6    0.085
#> 3 smc_r0.5                 6    0.123

# The metric and imputed-post-SD rule appear as how factors in the plot
plot_spec_curve(mv, interactive = FALSE)
```

![](getting-started_files/figure-html/pre-post-1.png)

Columns 1 and 2 are the two arms; positive means arm 1 scored higher at
post-test (or improved less). `k_studies` counts distinct studies per
analysis, `studies_in_set` names them. Studies without a reported post
SD are flagged with `post_sd_imputed = TRUE`, and `imputed_post_sd`
(`"borrow"`, `"exclude"`, `"change_smd"`) decides how they enter the
post-test metrics. See
[`?compute_pre_post_es`](https://cyplessen.github.io/metaMultiverse/reference/compute_pre_post_es.md)
for all metrics and columns.

### Interactive Plots

For exploration, use interactive versions:

``` r

# Interactive specification curve
plot_spec_curve(results, interactive = TRUE)

# Interactive VoE plot
plot_voe(results, interactive = TRUE)
```

These allow you to: - Hover for details - Zoom and pan - Filter results
interactively

### Filtering Results

Focus on specific subsets:

``` r

# Only REML results
reml_only <- results$results %>%
  filter(ma_method == "reml")

# Only well-powered analyses (k >= 20)
well_powered <- results$results %>%
  filter(k >= 20)

# Only one multiverse
post_only <- results$results %>%
  filter(multiverse_id == "post")
```

------------------------------------------------------------------------

## Principled Multiverse Analysis

The E/U/N framework helps distinguish:

- **Principled multiverse** (E + U): Variations within your research
  question
- **Full multiverse** (E + U + N): Including different research
  questions

**Example interpretation:**

``` r

# If you only want to report E+U variations:
cat("Type N factors create separate analyses:\n")
#> Type N factors create separate analyses:
cat("  Post-treatment:",
    sum(results$results$multiverse_id == "post"), "specifications\n")
#>   Post-treatment: 108 specifications
cat("  Follow-up:",
    sum(results$results$multiverse_id == "fu"), "specifications\n")
#>   Follow-up: 0 specifications
cat("\nYou might report these separately in your paper,\n")
#> 
#> You might report these separately in your paper,
cat("rather than combining them into one analysis.\n")
#> rather than combining them into one analysis.
```

------------------------------------------------------------------------

## Reporting Your Multiverse

### Essential Elements

1.  **Justify decisions**: Why each choice was included
2.  **Specify types**: Label each as E, U, or N
3.  **Show results**: Specification curve + summary statistics
4.  **Interpret**: Which specifications drive variation?

### Example Summary

> “We conducted a multiverse meta-analysis with 3 analytical factors:
> Population (E), Guidance level (U), and Time point (N). Across 156
> specifications, effect sizes ranged from g = 0.17 to g = 0.83 (median
> = 0.44). Results were significant (p \< .05) in 94% of specifications,
> suggesting robust evidence for effectiveness.”

------------------------------------------------------------------------

## Common Issues

### Not enough studies

If many specifications fail:

``` r

# Lower the threshold
options(metaMultiverse.k_smallest_ma = 3)

# Or check which specs are failing
results$multiverse_warnings
```

### Methods not compatible

Some methods only work with certain dependencies:

    #> Method compatibility:
    #>   Standard methods (fe, reml, pm): aggregate, select_max, select_min
    #>   Three-level/RVE: modeled only
    #>   p-uniform*: select_max or select_min only (not aggregate)

### Too many specifications

Reduce by being more selective:

``` r

# Fewer methods
create_multiverse_specifications(
  setup,
  ma_methods = c("reml"),  # Just one method
  dependencies = "aggregate"  # Just one strategy
)
```

------------------------------------------------------------------------

## Next Steps

### Learn More

- See
  [`?define_factors`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
  for advanced factor definition
- See
  [`?create_multiverse_specifications`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md)
  for all options
- See
  [`?plot_spec_curve`](https://cyplessen.github.io/metaMultiverse/reference/plot_spec_curve.md)
  for customization

### Extend the Package

Add your own meta-analytic method (advanced):

``` r

# Define your method
my_method <- function(data) {
  # Your meta-analysis code here
  # Must return: list(b, ci.lb, ci.ub, pval)
}

# Register it (this functionality needs to be documented)
# metaMultiverse:::register_ma_method("my_method", my_method)
```

------------------------------------------------------------------------

## Conclusion

Multiverse meta-analysis transforms analytical flexibility from a source
of concern into a tool for understanding robustness. The
`metaMultiverse` package makes this approach accessible through a clean,
pipeable workflow.

**Key takeaways:**

1.  ✅ Use
    [`check_data_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/check_data_multiverse.md)
    to validate data
2.  ✅ Use
    [`define_factors()`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
    with E/U/N types to specify choices
3.  ✅ Use
    [`create_multiverse_specifications()`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md)
    to generate combinations
4.  ✅ Use
    [`run_multiverse_analysis()`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_analysis.md)
    to execute all analyses
5.  ✅ Use
    [`plot_spec_curve()`](https://cyplessen.github.io/metaMultiverse/reference/plot_spec_curve.md)
    and
    [`plot_voe()`](https://cyplessen.github.io/metaMultiverse/reference/plot_voe.md)
    to visualize results

------------------------------------------------------------------------

## Further Reading

**For theoretical depth:** See `vignette("multiverse-theory-practice")`
for comprehensive coverage of the E/U/N framework, advanced
interpretation, and reporting guidelines.

**For hands-on tutorial with real data:** See the [blog post
tutorial](https://constantinyvesplessen.com/posts/metamultiverse-tutorial.html)
for a step-by-step walkthrough using Metapsy API data.

------------------------------------------------------------------------

## References

Voracek, M., Kossmeier, M., & Tran, U. S. (2019). Which data to
meta-analyze, and how? A specification-curve and multiverse-analysis
approach to meta-analysis. *Zeitschrift für Psychologie*, 227(1), 64-82.

Steegen, S., Tuerlinckx, F., Gelman, A., & Vanpaemel, W. (2016).
Increasing transparency through a multiverse analysis. *Perspectives on
Psychological Science*, 11(5), 702-712.

Del Giudice, M., & Gangestad, S. W. (2021). A traveler’s guide to the
multiverse: Promises, pitfalls, and a framework for the evaluation of
analytic decisions. *Advances in Methods and Practices in Psychological
Science*, 4(1), 1-15.

------------------------------------------------------------------------

## Session Info

``` r

sessionInfo()
#> R version 4.6.2 (2026-10-29)
#> Platform: x86_64-pc-linux-gnu
#> Running under: Ubuntu 26.04.1 LTS
#> 
#> Matrix products: default
#> BLAS:   /usr/lib/x86_64-linux-gnu/openblas-pthread/libblas.so.3 
#> LAPACK: /usr/lib/x86_64-linux-gnu/openblas-pthread/libopenblasp-r0.3.32.so;  LAPACK version 3.12.0
#> 
#> locale:
#>  [1] LC_CTYPE=C.UTF-8       LC_NUMERIC=C           LC_TIME=C.UTF-8       
#>  [4] LC_COLLATE=C.UTF-8     LC_MONETARY=C.UTF-8    LC_MESSAGES=C.UTF-8   
#>  [7] LC_PAPER=C.UTF-8       LC_NAME=C              LC_ADDRESS=C          
#> [10] LC_TELEPHONE=C         LC_MEASUREMENT=C.UTF-8 LC_IDENTIFICATION=C   
#> 
#> time zone: UTC
#> tzcode source: system (glibc)
#> 
#> attached base packages:
#> [1] stats     graphics  grDevices utils     datasets  methods   base     
#> 
#> other attached packages:
#> [1] dplyr_1.2.1          metaMultiverse_0.4.4
#> 
#> loaded via a namespace (and not attached):
#>  [1] viridis_0.6.5       plotly_4.12.1       sass_0.5.0         
#>  [4] utf8_1.2.6          generics_0.1.4      tidyr_1.3.2        
#>  [7] KernSmooth_2.23-27  lattice_0.23-1      stringi_1.8.9      
#> [10] digest_0.6.39       magrittr_2.0.5      evaluate_1.0.5     
#> [13] grid_4.6.2          RColorBrewer_1.1-3  fastmap_1.2.0      
#> [16] Matrix_1.7-6        jsonlite_2.0.0      gridExtra_2.3.1    
#> [19] httr_1.4.9          purrr_1.2.2         viridisLite_0.4.3  
#> [22] scales_1.4.0        codetools_0.2-20    numDeriv_2016.8-1.1
#> [25] textshaping_1.1.0   jquerylib_0.1.4     cli_3.6.6          
#> [28] rlang_1.3.0         cowplot_1.2.0       withr_3.0.3        
#> [31] cachem_1.1.0        yaml_2.3.12         otel_0.3.0         
#> [34] tools_4.6.2         metafor_5.2-1       ggplot2_4.0.5      
#> [37] mathjaxr_2.0-0      vctrs_0.7.4         R6_2.6.1           
#> [40] lifecycle_1.0.5     stringr_1.6.0       fs_2.1.0           
#> [43] htmlwidgets_1.6.4   ragg_1.6.0          pkgconfig_2.0.3    
#> [46] desc_1.4.3          pkgdown_2.2.1       pillar_1.11.1      
#> [49] bslib_0.12.0        gtable_0.3.6        glue_1.8.1         
#> [52] data.table_1.18.6.1 systemfonts_1.3.6   xfun_0.63          
#> [55] tibble_3.3.1        tidyselect_1.2.1    knitr_1.52         
#> [58] farver_2.1.2        nlme_3.1-171        htmltools_0.5.9    
#> [61] labeling_0.4.3      rmarkdown_2.32      compiler_4.6.2     
#> [64] S7_1.0.1            metadat_1.6-0
```
