# Multiverse Meta-Analysis: Theory and Practice

## Introduction ![metaMultiverse hex logo](../reference/figures/logo.svg)

Meta-analysis synthesizes research findings but requires many analytical
decisions. Which studies to include? How to handle multiple effect
sizes? Which statistical model? These **researcher degrees of freedom**
can substantially impact conclusions.

The **multiverse approach** (Steegen et al., 2016; Voracek et al., 2019)
addresses this by systematically exploring the “garden of forking
paths”—all reasonable analytical combinations—to assess robustness and
identify influential choices.

This vignette covers:

1.  **Theoretical framework**: The E/U/N decision typology
2.  **Practical implementation**: Complete workflow with examples
3.  **Interpretation**: Making sense of multiverse results
4.  **Reporting**: Communicating findings transparently

**Want a quick start?** See
[`vignette("getting-started")`](https://cyplessen.github.io/metaMultiverse/articles/getting-started.md)
for a streamlined introduction to the package.

------------------------------------------------------------------------

## Theoretical Framework

### The Decision Space

Meta-analytic decisions fall into two categories:

#### 1. “Which” Decisions: Data Inclusion Criteria

- Study quality thresholds (e.g., only RCTs vs. all designs)
- Population characteristics (adults vs. mixed ages)
- Measurement approaches (self-report vs. clinical interview)
- Time points (post-treatment vs. follow-up)
- Publication status (published only vs. including grey literature)

#### 2. “How” Decisions: Analytical Methods

- Statistical models (fixed vs. random effects, robust methods)
- Dependency handling (aggregate, select one, model structure)
- Publication bias correction (PET-PEESE, p-uniform\*, trim-and-fill)
- Effect size metric (when multiple options available; for arm-level
  pre/post data see
  [`run_pre_post_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md),
  which varies post-test SMD, change-score SMD, standardized mean change
  and adjusted differences as a factor)

### The E/U/N Typology

Not all decisions are equivalent. Del Giudice & Gangestad (2021)
distinguish three types:

#### Type E: Equivalent Decisions

**Definition:** Options are theoretically interchangeable for the
research question.

**Example:** Including studies from USA vs. Europe when studying a
universal psychological phenomenon.

**Implication:** Create variations *within* a single multiverse. All
options included in the analysis space.

**When to use:**

- Arbitrary thresholds (e.g., cutoff for “large” sample size)
- Geographic boundaries for universal phenomena
- Different but equally valid measurements of the same construct

#### Type U: Uncertain Decisions

**Definition:** Unclear which option is “correct” or best.

**Example:** Quality threshold for inclusion—should we exclude only
high-risk studies, or also those with “some concerns”?

**Implication:** Create variations *within* a multiverse. Exploring
uncertainty.

**When to use:**

- Debated methodological standards
- Subjective quality judgments
- Unclear optimal thresholds
- When literature provides no clear guidance

#### Type N: Non-equivalent Decisions

**Definition:** Options address *different* research questions.

**Example:** Children vs. adults—if developmental differences are
expected, these are distinct questions.

**Implication:** Create *separate* multiverses. Should be analyzed and
reported separately.

**When to use:**

- Theoretically distinct populations
- Fundamentally different interventions
- Different outcomes that shouldn’t be pooled
- Different time points that represent different constructs

### Principled vs. Full Multiverse

- **Principled multiverse** (E + U only): Variations in how you answer
  *one* research question
- **Full multiverse** (E + U + N): Including different research
  questions

Most papers should report principled multiverses, with Type N creating
separate analyses.

------------------------------------------------------------------------

## Implementation

### The metaMultiverse Pipeline

Every analysis follows this pattern:

``` r

results <- your_data %>%
  check_data_multiverse() %>%
  define_factors(...) %>%
  create_multiverse_specifications(...) %>%
  run_multiverse_analysis()
```

Let’s walk through each step.

------------------------------------------------------------------------

## Example: Digital Mental Health Interventions

We’ll analyze the `data_digDep` dataset: technology-assisted
interventions for depression.

### Load and Explore Data

``` r

data("data_digDep")

cat("Dataset overview:\n")
#> Dataset overview:
cat("  Effect sizes:", nrow(data_digDep), "\n")
#>   Effect sizes: 263
cat("  Studies:", length(unique(data_digDep$study)), "\n")
#>   Studies: 126
cat("  Mean effect size:", round(mean(data_digDep$yi), 3), "\n")
#>   Mean effect size: 0.581

# Available factors
wf_cols <- grep("^wf_", names(data_digDep), value = TRUE)
cat("\nWhich factors available:", length(wf_cols), "\n")
#> 
#> Which factors available: 8

# Show what each factor represents
cat("\nFactor descriptions:\n")
#> 
#> Factor descriptions:
cat("  wf_1: Technology type (website, mobile app, etc.)\n")
#>   wf_1: Technology type (website, mobile app, etc.)
cat("  wf_2: Guidance level (guided, unguided, etc.)\n")
#>   wf_2: Guidance level (guided, unguided, etc.)
cat("  wf_3: Population (adult, mixed, etc.)\n")
#>   wf_3: Population (adult, mixed, etc.)
cat("  wf_4: Therapy type (CBT-based, other)\n")
#>   wf_4: Therapy type (CBT-based, other)
cat("  wf_5: Control group type (waitlist, other)\n")
#>   wf_5: Control group type (waitlist, other)
cat("  wf_6: Diagnosis (cut-off based, diagnosed)\n")
#>   wf_6: Diagnosis (cut-off based, diagnosed)
cat("  wf_7: Risk of bias (low, some concerns, high)\n")
#>   wf_7: Risk of bias (low, some concerns, high)
cat("  wf_8: Time point (post-treatment, follow-up)\n")
#>   wf_8: Time point (post-treatment, follow-up)
```

### Step 1: Validate Data

``` r

data_validated <- data_digDep %>%
  check_data_multiverse()
```

The validation checks:

- ✅ Required columns present
- ✅ Correct data types
- ✅ No non-finite values
- ✅ Positive variances
- ✅ Unique effect size IDs

------------------------------------------------------------------------

### Step 2: Define Analytical Choices

Now we specify our multiverse. Let’s consider decisions a researcher
faces:

#### Research Questions

1.  **Primary:** What is the effectiveness of digital interventions for
    depression?
2.  **Secondary:** Does this differ at follow-up vs. post-treatment?

#### Analytical Decisions

``` r

factor_setup <- data_validated %>%
  define_factors(
    # TYPE E: Theoretically equivalent for our question
    Population = "wf_3|E",
    Technology = "wf_1|E",

    # TYPE U: Uncertain which threshold is best
    Quality = "wf_7|U",
    Guidance = "wf_2|U",

    # TYPE N: Different research questions (timing)
    TimePoint = "wf_8|N"
  )
#> 
#> [OK] Factor setup complete
#> ========================================================
#> [*] Population (simple)
#>    Column: wf_3 | Decision: E (Equivalent - will include multiverse options)
#>    Levels: some concerns, high risk, low risk (+ all combined)
#> 
#> [*] Technology (simple)
#>    Column: wf_1 | Decision: E (Equivalent - will include multiverse options)
#>    Levels: adul, med, other group, ppd, young (+ all combined)
#> 
#> [*] Quality (simple)
#>    Column: wf_7 | Decision: U (Uncertain - will create multiverse options)
#>    Levels: some concerns, high risk, low risk (+ all combined)
#> 
#> [*] Guidance (simple)
#>    Column: wf_2 | Decision: U (Uncertain - will create multiverse options)
#>    Levels: website, mobile, both (+ all combined)
#> 
#> [*] TimePoint (simple)
#>    Column: wf_8 | Decision: N (Non-equivalent - will create separate analyses)
#>    Levels: post, follow-up (+ all combined)
#> 
#> ========================================================
#> Total: 5 factors (5 simple, 0 custom)

# Examine the setup
cat("\nFactor configuration:\n")
#> 
#> Factor configuration:
print(factor_setup$factors)
#>        label column decision wf_internal grouping_type
#> 1 Population   wf_3        E        wf_1        simple
#> 2 Technology   wf_1        E        wf_2        simple
#> 3    Quality   wf_7        U        wf_3        simple
#> 4   Guidance   wf_2        U        wf_4        simple
#> 5  TimePoint   wf_8        N        wf_5        simple

cat("\n\nDecision type distribution:\n")
#> 
#> 
#> Decision type distribution:
print(table(factor_setup$factors$type))
#> < table of extent 0 >
```

**Interpretation:**

- **Type E factors** (Population, Technology): All levels will be
  explored, plus “total” (all combined)
- **Type U factors** (Quality, Guidance): Exploring uncertainty about
  optimal thresholds
- **Type N factor** (TimePoint): Creates separate multiverses for post
  vs. follow-up

#### Advanced: Custom Groupings

Instead of treating each level separately, we can create theoretically
motivated groups:

``` r

factor_setup_custom <- data_validated %>%
  define_factors(
    # Simple factors
    Population = "wf_3|E",

    # Custom grouped factor: Combine related levels
    Guidance = "wf_2|U|high={guided}|low={unguided,minimal_guidance,no_guidance}",

    # Custom quality groupings
    Quality = list(
      column = "wf_7",
      decision_type = "U",
      groups = list(
        strict = "low risk",
        moderate = c("low risk", "some concerns"),
        permissive = c("low risk", "some concerns", "high risk")
      )
    ),

    # Type N (separate multiverses)
    TimePoint = "wf_8|N"
  )
#> 
#> [OK] Factor setup complete
#> ========================================================
#> [*] Population (simple)
#>    Column: wf_3 | Decision: E (Equivalent - will include multiverse options)
#>    Levels: some concerns, high risk, low risk (+ all combined)
#> 
#> [*] Guidance (simple)
#>    Column: wf_2 | Decision: U (Uncertain - will create multiverse options)
#>    Levels: minimal to no support, guided, automated encouragement, human encouragement (+ all combined)
#> 
#> [*] Quality (custom)
#>    Column: wf_7 | Decision: U (Uncertain - will create multiverse options)
#>    Groups:
#>      - strict: low risk
#>      - moderate: low risk, some concerns
#>      - permissive: low risk, some concerns, high risk
#> 
#> [*] TimePoint (simple)
#>    Column: wf_8 | Decision: N (Non-equivalent - will create separate analyses)
#>    Levels: post, follow-up (+ all combined)
#> 
#> ========================================================
#> Total: 4 factors (3 simple, 1 custom)

cat("\nCustom groupings created:\n")
#> 
#> Custom groupings created:
print(factor_setup_custom$factor_groups)
#> $wf_3
#> $wf_3$strict
#> [1] "low risk"
#> 
#> $wf_3$moderate
#> [1] "low risk"      "some concerns"
#> 
#> $wf_3$permissive
#> [1] "low risk"      "some concerns" "high risk"
```

**Use cases for custom groupings:**

- Combining rare categories for statistical power
- Testing sensitivity to different quality thresholds
- Creating theory-driven comparisons

#### N-Type Custom Factors: Separate Multiverses (v0.2.3+)

Custom factors can also be designated as Type N to create separate
multiverses:

``` r

factor_setup_n <- data_validated %>%
  define_factors(
    Population = "wf_3|U",

    # N-type custom factor: Each group becomes a separate multiverse
    RiskOfBias = list(
      column = "wf_7",
      decision = "N",  # Non-equivalent: different research questions
      groups = list(
        low_only = "low risk",
        low_moderate = c("low risk", "some concerns"),
        all_studies = c("low risk", "some concerns", "high risk")
      )
    )
  )
```

This creates **three separate multiverses**: 1. Low-risk studies only 2.
Low + moderate risk studies 3. All studies regardless of risk

Each multiverse is analyzed independently because they represent
fundamentally different research questions about study quality. Type N
prevents the “total\_” aggregation option from being added, ensuring
clean separation between research questions.

**When to use N-type custom factors:**

- Different quality standards represent different research questions
- Distinct population groups (e.g., clinical vs. subclinical)
- Conceptually different intervention types that shouldn’t be pooled

------------------------------------------------------------------------

### Step 3: Generate All Specifications

Now we create the full specification grid:

``` r

specs <- factor_setup %>%
  create_multiverse_specifications(
    # Meta-analytic methods to compare
    ma_methods = c(
      "fe",           # Fixed effects
      "reml",         # Random effects (REML)
      "pm",           # Paule-Mandel
      "pet-peese",    # Publication bias correction
      "uwls"          # Unweighted least squares
    ),

    # Dependency handling strategies
    dependencies = c(
      "aggregate",    # Aggregate within studies
      "select_max",   # Select largest effect per study
      "select_min"    # Select smallest effect per study
    )
  )
#> 
#> [*] Multiverse Specifications Created
#> ========================================================
#>   14400 specifications
#>   2 multiverse(s)
#>   5 factors included
#>   5 methods x 3 dependencies
#> 
#> [!] Non-equivalent factors creating separate analyses:
#>    - TimePoint

cat("\nSpecification grid created:\n")
#> 
#> Specification grid created:
cat("  Total specifications:", specs$number_specs, "\n")
#>   Total specifications: 14400
cat("  Unique multiverses:",
    length(unique(specs$specifications$multiverse_id)), "\n")
#>   Unique multiverses: 2

# Show first few specifications
cat("\nExample specifications:\n")
#> 
#> Example specifications:
print(head(specs$specifications[, 1:8]))
#>          wf_1    wf_2          wf_3                  wf_4 wf_5 dependency
#> 1        adul website some concerns minimal to no support post  aggregate
#> 2         med website some concerns minimal to no support post  aggregate
#> 3 other group website some concerns minimal to no support post  aggregate
#> 4         ppd website some concerns minimal to no support post  aggregate
#> 5       young website some concerns minimal to no support post  aggregate
#> 6  total_wf_1 website some concerns minimal to no support post  aggregate
#>   ma_method multiverse_id
#> 1        fe          post
#> 2        fe          post
#> 3        fe          post
#> 4        fe          post
#> 5        fe          post
#> 6        fe          post
```

**What happened:**

- Each E/U factor creates N levels + 1 “total” option
- Type N factor creates separate multiverse_id values
- Methods × dependencies × factors = full grid
- Invalid combinations automatically filtered (e.g., some methods don’t
  work with some dependencies)

#### Check Available Methods

``` r

cat("All available meta-analytic methods:\n")
#> All available meta-analytic methods:
methods <- list_ma_methods()
for (method in methods) {
  cat("  -", method, "\n")
}
#>   - bayesmeta 
#>   - uwls 
#>   - pet-peese 
#>   - waap 
#>   - pet-peese-corrected 
#>   - p-uniform 
#>   - pm 
#>   - fe 
#>   - three-level 
#>   - hk-sj 
#>   - rve 
#>   - reml
```

`reml` is REML with the Knapp-Hartung interval: the variance of the
pooled estimate is rescaled by the observed scatter of the studies and
the interval uses a t-distribution, with the restriction that it is
never narrower than the normal-theory interval. DerSimonian-Laird, the
unrestricted Knapp-Hartung variants of DL, REML and Paule-Mandel, and
REML with the normal-theory interval are available on demand:
[`register_metafor_estimators()`](https://cyplessen.github.io/metaMultiverse/reference/register_metafor_estimators.md)
adds `dl`, `dl_hk`, `reml_hk`, `pm_hk` and `reml_z` to this list for the
current session.

------------------------------------------------------------------------

### Step 4: Run All Analyses

Now we execute every specification:

``` r

results <- specs %>%
  run_multiverse_analysis(
    verbose = FALSE,  # Set TRUE for detailed progress
    progress = TRUE   # Show progress bar
  )
#>   |                                                                    |                                                            |   0%  |                                                                    |                                                            |   1%  |                                                                    |=                                                           |   1%  |                                                                    |=                                                           |   2%  |                                                                    |==                                                          |   2%  |                                                                    |==                                                          |   3%  |                                                                    |==                                                          |   4%  |                                                                    |===                                                         |   4%  |                                                                    |===                                                         |   5%  |                                                                    |===                                                         |   6%  |                                                                    |====                                                        |   6%  |                                                                    |====                                                        |   7%  |                                                                    |====                                                        |   8%  |                                                                    |=====                                                       |   8%  |                                                                    |=====                                                       |   9%  |                                                                    |======                                                      |   9%  |                                                                    |======                                                      |  10%  |                                                                    |======                                                      |  11%  |                                                                    |=======                                                     |  11%  |                                                                    |=======                                                     |  12%  |                                                                    |========                                                    |  12%  |                                                                    |========                                                    |  13%  |                                                                    |========                                                    |  14%  |                                                                    |=========                                                   |  14%  |                                                                    |=========                                                   |  15%  |                                                                    |=========                                                   |  16%  |                                                                    |==========                                                  |  16%  |                                                                    |==========                                                  |  17%  |                                                                    |==========                                                  |  18%  |                                                                    |===========                                                 |  18%  |                                                                    |===========                                                 |  19%  |                                                                    |============                                                |  19%  |                                                                    |============                                                |  20%  |                                                                    |============                                                |  21%  |                                                                    |=============                                               |  21%  |                                                                    |=============                                               |  22%  |                                                                    |==============                                              |  22%  |                                                                    |==============                                              |  23%  |                                                                    |==============                                              |  24%  |                                                                    |===============                                             |  24%  |                                                                    |===============                                             |  25%  |                                                                    |===============                                             |  26%  |                                                                    |================                                            |  26%  |                                                                    |================                                            |  27%  |                                                                    |================                                            |  28%  |                                                                    |=================                                           |  28%  |                                                                    |=================                                           |  29%  |                                                                    |==================                                          |  29%  |                                                                    |==================                                          |  30%  |                                                                    |==================                                          |  31%  |                                                                    |===================                                         |  31%  |                                                                    |===================                                         |  32%  |                                                                    |====================                                        |  32%  |                                                                    |====================                                        |  33%  |                                                                    |====================                                        |  34%  |                                                                    |=====================                                       |  34%  |                                                                    |=====================                                       |  35%  |                                                                    |=====================                                       |  36%  |                                                                    |======================                                      |  36%  |                                                                    |======================                                      |  37%  |                                                                    |======================                                      |  38%  |                                                                    |=======================                                     |  38%  |                                                                    |=======================                                     |  39%  |                                                                    |========================                                    |  39%  |                                                                    |========================                                    |  40%  |                                                                    |========================                                    |  41%  |                                                                    |=========================                                   |  41%  |                                                                    |=========================                                   |  42%  |                                                                    |==========================                                  |  42%  |                                                                    |==========================                                  |  43%  |                                                                    |==========================                                  |  44%  |                                                                    |===========================                                 |  44%  |                                                                    |===========================                                 |  45%  |                                                                    |===========================                                 |  46%  |                                                                    |============================                                |  46%  |                                                                    |============================                                |  47%  |                                                                    |============================                                |  48%  |                                                                    |=============================                               |  48%  |                                                                    |=============================                               |  49%  |                                                                    |==============================                              |  49%  |                                                                    |==============================                              |  50%  |                                                                    |==============================                              |  51%  |                                                                    |===============================                             |  51%  |                                                                    |===============================                             |  52%  |                                                                    |================================                            |  52%  |                                                                    |================================                            |  53%  |                                                                    |================================                            |  54%  |                                                                    |=================================                           |  54%  |                                                                    |=================================                           |  55%  |                                                                    |=================================                           |  56%  |                                                                    |==================================                          |  56%  |                                                                    |==================================                          |  57%  |                                                                    |==================================                          |  58%  |                                                                    |===================================                         |  58%  |                                                                    |===================================                         |  59%  |                                                                    |====================================                        |  59%  |                                                                    |====================================                        |  60%  |                                                                    |====================================                        |  61%  |                                                                    |=====================================                       |  61%  |                                                                    |=====================================                       |  62%  |                                                                    |======================================                      |  62%  |                                                                    |======================================                      |  63%  |                                                                    |======================================                      |  64%  |                                                                    |=======================================                     |  64%  |                                                                    |=======================================                     |  65%  |                                                                    |=======================================                     |  66%  |                                                                    |========================================                    |  66%  |                                                                    |========================================                    |  67%  |                                                                    |========================================                    |  68%  |                                                                    |=========================================                   |  68%  |                                                                    |=========================================                   |  69%  |                                                                    |==========================================                  |  69%  |                                                                    |==========================================                  |  70%  |                                                                    |==========================================                  |  71%  |                                                                    |===========================================                 |  71%  |                                                                    |===========================================                 |  72%  |                                                                    |============================================                |  72%  |                                                                    |============================================                |  73%  |                                                                    |============================================                |  74%  |                                                                    |=============================================               |  74%  |                                                                    |=============================================               |  75%  |                                                                    |=============================================               |  76%  |                                                                    |==============================================              |  76%  |                                                                    |==============================================              |  77%  |                                                                    |==============================================              |  78%  |                                                                    |===============================================             |  78%  |                                                                    |===============================================             |  79%  |                                                                    |================================================            |  79%  |                                                                    |================================================            |  80%  |                                                                    |================================================            |  81%  |                                                                    |=================================================           |  81%  |                                                                    |=================================================           |  82%  |                                                                    |==================================================          |  82%  |                                                                    |==================================================          |  83%  |                                                                    |==================================================          |  84%  |                                                                    |===================================================         |  84%  |                                                                    |===================================================         |  85%  |                                                                    |===================================================         |  86%  |                                                                    |====================================================        |  86%  |                                                                    |====================================================        |  87%  |                                                                    |====================================================        |  88%  |                                                                    |=====================================================       |  88%  |                                                                    |=====================================================       |  89%  |                                                                    |======================================================      |  89%  |                                                                    |======================================================      |  90%  |                                                                    |======================================================      |  91%  |                                                                    |=======================================================     |  91%  |                                                                    |=======================================================     |  92%  |                                                                    |========================================================    |  92%  |                                                                    |========================================================    |  93%  |                                                                    |========================================================    |  94%  |                                                                    |=========================================================   |  94%  |                                                                    |=========================================================   |  95%  |                                                                    |=========================================================   |  96%  |                                                                    |==========================================================  |  96%  |                                                                    |==========================================================  |  97%  |                                                                    |==========================================================  |  98%  |                                                                    |=========================================================== |  98%  |                                                                    |=========================================================== |  99%  |                                                                    |============================================================|  99%  |                                                                    |============================================================| 100%

# Summary
cat("\nMultiverse analysis complete!\n")
#> 
#> Multiverse analysis complete!
cat("  Specifications attempted:", results$n_attempted, "\n")
#>   Specifications attempted: 14400
cat("  Successful analyses:", results$n_successful, "\n")
#>   Successful analyses: 1875
cat("  Failed analyses:", results$n_attempted - results$n_successful, "\n")
#>   Failed analyses: 12525
cat("  Success rate:",
    round(100 * results$n_successful / results$n_attempted, 1), "%\n")
#>   Success rate: 13 %

# Effect size distribution
cat("\nEffect size summary:\n")
#> 
#> Effect size summary:
print(summary(results$results$b))
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#> -0.8924  0.2321  0.3750  0.3689  0.5058  1.5932

cat("\nStudies per analysis (k):\n")
#> 
#> Studies per analysis (k):
print(summary(results$results$k))
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>    5.00   10.00   15.00   28.54   35.00  197.00
```

#### Examine Results Table

``` r

# Show structure
cat("Results columns:\n")
#> Results columns:
cat(" ", paste(names(results$results), collapse = ", "), "\n")
#>   multiverse_id, wf_1, wf_2, wf_3, wf_4, wf_5, dependency, ma_method, row_id, b, ci.lb, ci.ub, pval, k, set, full_set, k_studies, n_es

# Sample results
cat("\nSample results (first 10 specifications):\n")
#> 
#> Sample results (first 10 specifications):
print(head(results$results[, c("b", "ci.lb", "ci.ub", "pval", "k",
                               "ma_method", "dependency", "multiverse_id")], 10))
#>            b      ci.lb     ci.ub         pval  k ma_method dependency
#> 1  0.1420575 0.02789007 0.2562250 1.473754e-02 11        fe  aggregate
#> 6  0.2547161 0.19319563 0.3162367 4.860803e-16 19        fe  aggregate
#> 19 0.1550791 0.04704505 0.2631132 4.901158e-03 12        fe  aggregate
#> 24 0.2838921 0.22444192 0.3433423 8.018723e-21 22        fe  aggregate
#> 25 0.2769897 0.22073610 0.3332432 4.879139e-22  8        fe  aggregate
#> 30 0.2818392 0.22586182 0.3378167 5.719841e-23  9        fe  aggregate
#> 43 0.2801082 0.22422558 0.3359907 8.856934e-23 11        fe  aggregate
#> 48 0.2875248 0.23212044 0.3429291 2.661262e-24 14        fe  aggregate
#> 73 0.2432377 0.19499114 0.2914843 5.019509e-23 20        fe  aggregate
#> 78 0.2584621 0.21927959 0.2976446 3.102864e-38 30        fe  aggregate
#>    multiverse_id
#> 1           post
#> 6           post
#> 19          post
#> 24          post
#> 25          post
#> 30          post
#> 43          post
#> 48          post
#> 73          post
#> 78          post
```

------------------------------------------------------------------------

### Step 5: Visualize the Multiverse

#### Specification Curve

The specification curve shows all results sorted by effect size:

``` r

plot_spec_curve(results, interactive = FALSE)
```

![](multiverse-theory-practice-IMPROVED_files/figure-html/spec-curve-1.png)

**How to read this:**

- **Top panel**: Effect sizes (dots) with 95% CIs (vertical lines),
  sorted by magnitude
- **Bottom panels**: Specification choices for each result
  - Each row shows which level was used for that factor
  - Colors indicate number of studies (darker = more studies)
- **Horizontal line**: Zero effect

**What to look for:**

- Consistency across specifications
- Influential factors (which choices cause big shifts?)
- Outlier specifications

#### Vibration of Effects Plot

Shows relationship between effect size and statistical significance:

``` r

plot_voe(results, interactive = FALSE)
```

![](multiverse-theory-practice-IMPROVED_files/figure-html/voe-plot-1.png)

**How to read this:**

- **X-axis**: Effect size
- **Y-axis**: P-value (log scale)
- **Color density**: Concentration of results
- **Red line**: p = 0.05 threshold

**What to look for:**

- Clustering of results
- Results near the significance boundary (potential fragility)
- Outliers in either direction

------------------------------------------------------------------------

## Interpreting the Multiverse

### Consistency Analysis

#### Overall Robustness

``` r

cat("=== ROBUSTNESS ANALYSIS ===\n\n")
#> === ROBUSTNESS ANALYSIS ===

# Direction consistency
pos_prop <- mean(results$results$b > 0, na.rm = TRUE)
cat("Positive effects:",
    round(100 * pos_prop, 1), "%\n")
#> Positive effects: 94.3 %

# Statistical significance
sig_prop <- mean(results$results$pval < 0.05, na.rm = TRUE)
cat("Significant (p < .05):",
    round(100 * sig_prop, 1), "%\n")
#> Significant (p < .05): 73.7 %

# Clinically meaningful (e.g., g > 0.2)
clin_prop <- mean(results$results$b > 0.2, na.rm = TRUE)
cat("Clinically meaningful (g > 0.2):",
    round(100 * clin_prop, 1), "%\n")
#> Clinically meaningful (g > 0.2): 81.3 %

# Effect size stability
cat("\nEffect size range:\n")
#> 
#> Effect size range:
cat("  Min:", round(min(results$results$b, na.rm = TRUE), 3), "\n")
#>   Min: -0.892
cat("  Q1:", round(quantile(results$results$b, 0.25, na.rm = TRUE), 3), "\n")
#>   Q1: 0.232
cat("  Median:", round(median(results$results$b, na.rm = TRUE), 3), "\n")
#>   Median: 0.375
cat("  Q3:", round(quantile(results$results$b, 0.75, na.rm = TRUE), 3), "\n")
#>   Q3: 0.506
cat("  Max:", round(max(results$results$b, na.rm = TRUE), 3), "\n")
#>   Max: 1.593
```

#### Variability by Choice

Which analytical decisions matter most?

``` r

cat("\n=== VARIABILITY BY METHOD ===\n")
#> 
#> === VARIABILITY BY METHOD ===
results$results %>%
  group_by(ma_method) %>%
  summarise(
    n = n(),
    mean_g = mean(b, na.rm = TRUE),
    sd_g = sd(b, na.rm = TRUE),
    median_g = median(b, na.rm = TRUE),
    prop_sig = mean(pval < 0.05, na.rm = TRUE)
  ) %>%
  arrange(desc(mean_g)) %>%
  print()
#> # A tibble: 5 × 6
#>   ma_method     n mean_g  sd_g median_g prop_sig
#>   <chr>     <int>  <dbl> <dbl>    <dbl>    <dbl>
#> 1 pm          342  0.491 0.171    0.471    0.901
#> 2 reml        342  0.488 0.172    0.470    0.792
#> 3 fe          342  0.368 0.162    0.346    0.985
#> 4 uwls        342  0.368 0.162    0.346    0.798
#> 5 pet-peese   342  0.130 0.290    0.116    0.208
```

``` r

cat("\n=== VARIABILITY BY DEPENDENCY STRATEGY ===\n")
#> 
#> === VARIABILITY BY DEPENDENCY STRATEGY ===
results$results %>%
  group_by(dependency) %>%
  summarise(
    n = n(),
    mean_g = mean(b, na.rm = TRUE),
    sd_g = sd(b, na.rm = TRUE),
    range_g = paste0("[",
                     round(min(b, na.rm = TRUE), 3), ", ",
                     round(max(b, na.rm = TRUE), 3), "]")
  ) %>%
  arrange(desc(mean_g)) %>%
  print()
#> # A tibble: 3 × 5
#>   dependency     n mean_g  sd_g range_g        
#>   <chr>      <int>  <dbl> <dbl> <chr>          
#> 1 select_max   570  0.387 0.256 [-0.526, 1.101]
#> 2 aggregate    570  0.376 0.235 [-0.442, 1.593]
#> 3 select_min   570  0.344 0.218 [-0.892, 1.237]
```

**Interpretation guide:**

- Large differences between methods → method choice is influential
- Small standard deviations → robust to that choice
- Different `prop_sig` rates → decisions affect inference

### Comparing Multiverses (Type N)

Remember TimePoint was Type N, creating separate multiverses:

``` r

cat("\n=== MULTIVERSE COMPARISON ===\n")
#> 
#> === MULTIVERSE COMPARISON ===
cat("(Post-treatment vs. Follow-up)\n\n")
#> (Post-treatment vs. Follow-up)

multiverse_comparison <- results$results %>%
  group_by(multiverse_id) %>%
  summarise(
    n_specs = n(),
    mean_g = mean(b, na.rm = TRUE),
    median_g = median(b, na.rm = TRUE),
    sd_g = sd(b, na.rm = TRUE),
    min_g = min(b, na.rm = TRUE),
    max_g = max(b, na.rm = TRUE),
    prop_sig = mean(pval < 0.05, na.rm = TRUE),
    mean_k = mean(k, na.rm = TRUE)
  )

print(multiverse_comparison)
#> # A tibble: 2 × 9
#>   multiverse_id n_specs mean_g median_g  sd_g  min_g max_g prop_sig mean_k
#>   <chr>           <int>  <dbl>    <dbl> <dbl>  <dbl> <dbl>    <dbl>  <dbl>
#> 1 follow-up         360  0.240    0.228 0.168 -0.510 0.902    0.631   24.2
#> 2 post             1350  0.403    0.413 0.241 -0.892 1.59     0.765   29.7

cat("\nInterpretation:\n")
#> 
#> Interpretation:
cat("These should be reported as SEPARATE findings,\n")
#> These should be reported as SEPARATE findings,
cat("not combined, because they answer different questions.\n")
#> not combined, because they answer different questions.
```

### Visualizing Variability

``` r

# Effect sizes by method
p1 <- ggplot(results$results, aes(x = ma_method, y = b, fill = ma_method)) +
  geom_violin(alpha = 0.6) +
  geom_boxplot(width = 0.2, outlier.shape = NA) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Effect Size Distribution by Meta-Analytic Method",
    x = "Method",
    y = "Hedges' g",
    subtitle = paste0("N = ", results$n_successful, " specifications")
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  coord_flip()

print(p1)
```

![](multiverse-theory-practice-IMPROVED_files/figure-html/variability-plots-1.png)

``` r

# Effect sizes by dependency strategy
p2 <- ggplot(results$results, aes(x = dependency, y = b, fill = dependency)) +
  geom_violin(alpha = 0.6) +
  geom_boxplot(width = 0.2, outlier.shape = NA) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Effect Size Distribution by Dependency Handling",
    x = "Dependency Strategy",
    y = "Hedges' g"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p2)
```

![](multiverse-theory-practice-IMPROVED_files/figure-html/dependency-plot-1.png)

------------------------------------------------------------------------

## Reporting Your Multiverse

### Essential Components

#### 1. Decision Justification

**Example text:**

> We conducted a multiverse meta-analysis to assess robustness across
> analytical decisions. We specified five factors:
>
> - **Population** (Type E): Adult vs. mixed age samples—considered
>   equivalent for our research question about general effectiveness.
> - **Technology** (Type E): Website, mobile app, computer program—all
>   valid digital delivery modes.
> - **Quality** (Type U): Risk of bias thresholds—uncertain whether to
>   exclude high-risk studies only, or also those with “some concerns.”
> - **Guidance** (Type U): Therapist guidance level—unclear optimal
>   threshold.
> - **Time Point** (Type N): Post-treatment vs. follow-up—fundamentally
>   different questions about immediate vs. sustained effects.

#### 2. Specification Summary

``` r

cat("MULTIVERSE SUMMARY FOR PAPER:\n\n")
#> MULTIVERSE SUMMARY FOR PAPER:
cat("Total specifications:", results$n_successful, "\n")
#> Total specifications: 1875
cat("Multiverses analyzed:", length(unique(results$results$multiverse_id)), "\n")
#> Multiverses analyzed: 2
cat("Meta-analytic methods:", length(unique(results$results$ma_method)), "\n")
#> Meta-analytic methods: 5
cat("Dependency strategies:", length(unique(results$results$dependency)), "\n")
#> Dependency strategies: 3
cat("\nEffect size summary:\n")
#> 
#> Effect size summary:
cat("  Range: g = ", round(min(results$results$b), 2), " to ",
    round(max(results$results$b), 2), "\n", sep = "")
#>   Range: g = -0.89 to 1.59
cat("  Median: g = ", round(median(results$results$b), 2), "\n", sep = "")
#>   Median: g = 0.38
cat("  IQR: [", round(quantile(results$results$b, 0.25), 2), ", ",
    round(quantile(results$results$b, 0.75), 2), "]\n", sep = "")
#>   IQR: [0.23, 0.51]
cat("\nInferential statistics:\n")
#> 
#> Inferential statistics:
cat("  Significant (p < .05): ",
    round(100 * mean(results$results$pval < 0.05), 0), "%\n", sep = "")
#>   Significant (p < .05): 74%
cat("  Positive direction: ",
    round(100 * mean(results$results$b > 0), 0), "%\n", sep = "")
#>   Positive direction: 94%
```

#### 3. Key Findings

**Example paragraph:**

> Across 1875 specifications, effect sizes ranged from g = -0.89 to g =
> 1.59 (Mdn = 0.38, IQR = \[0.23, 0.51\]). Results were statistically
> significant (p \< .05) in 74% of specifications, and all effect sizes
> were positive, suggesting robust evidence for effectiveness. The
> choice of dependency handling strategy had the largest impact on
> results, with aggregated analyses (M = 0.38) yielding larger effects
> than max-selection (M = 0.39) or min-selection (M = 0.34) approaches.

#### 4. Specification Curve Figure

Include the specification curve plot in your paper with caption:

> **Figure X.** Specification curve showing effect sizes (top) and
> analytical choices (bottom) across all 1875 specifications. Each point
> represents one unique combination of meta-analytic method, dependency
> handling, and inclusion criteria. Vertical lines show 95% confidence
> intervals. Bottom panels indicate which levels of each factor were
> used for each specification. Color indicates number of studies
> included. All specifications yielded positive effects, with effect
> sizes ranging from g = -0.89 to g = 1.59.

------------------------------------------------------------------------

## Best Practices

### Do’s ✅

1.  **Pre-register your multiverse** when possible
2.  **Justify all decisions** - why each choice was included
3.  **Use E/U/N typology** - helps readers understand your reasoning
4.  **Report full range** - don’t just report the median
5.  **Identify influential choices** - which decisions matter most?
6.  **Separate Type N** - different questions = different reports
7.  **Show specification curve** - transparency about all results

### Don’ts ❌

1.  **Don’t cherry-pick** - report the full multiverse, not just
    favorable specs
2.  **Don’t ignore Type N** - these are separate research questions
3.  **Don’t overinterpret** - multiverse shows robustness, not “truth”
4.  **Don’t include obviously invalid choices** - only defensible
    options
5.  **Don’t use multiverse to hide p-hacking** - be transparent about
    choices
6.  **Don’t forget to discuss** - what do the results mean?

------------------------------------------------------------------------

## Advanced: Extending the Package

### Custom Meta-Analytic Methods

You can add your own methods (requires understanding the internals):

``` r

# Your custom method
my_custom_method <- function(data) {
  # Must return a list with: b, ci.lb, ci.ub, pval
  # Example: trimmed mean
  trimmed_yi <- mean(data$yi, trim = 0.1)
  se <- sd(data$yi) / sqrt(nrow(data))

  list(
    b = trimmed_yi,
    ci.lb = trimmed_yi - 1.96 * se,
    ci.ub = trimmed_yi + 1.96 * se,
    pval = 2 * pnorm(-abs(trimmed_yi / se))
  )
}

# Register it (advanced - requires package internals)
# metaMultiverse:::register_ma_method("my_method", my_custom_method)
```

### Filtering Specifications Post-Hoc

Sometimes you want to subset results:

``` r

# Only well-powered analyses
well_powered <- results$results %>%
  filter(k >= 20)

cat("Well-powered specs (k >= 20):", nrow(well_powered), "\n")
#> Well-powered specs (k >= 20): 705
cat("Effect size range:", round(range(well_powered$b), 2), "\n")
#> Effect size range: -0.17 1.05

# Only standard methods (no bias correction)
standard_methods <- results$results %>%
  filter(ma_method %in% c("fe", "reml", "pm"))

cat("\nStandard methods only:", nrow(standard_methods), "\n")
#> 
#> Standard methods only: 1026
cat("Effect size range:", round(range(standard_methods$b), 2), "\n")
#> Effect size range: 0.01 1.05
```

------------------------------------------------------------------------

## Conclusion

Multiverse meta-analysis transforms analytical flexibility from a threat
to validity into a tool for understanding robustness. Key principles:

1.  **Transparency**: Show all reasonable paths, not just one
2.  **Theory**: Use E/U/N framework to guide choices
3.  **Interpretation**: Focus on consistency and influential factors
4.  **Reporting**: Full disclosure builds credibility

The `metaMultiverse` package makes this approach accessible through a
clean, pipeable workflow that handles computational complexity while
preserving theoretical clarity.

------------------------------------------------------------------------

## Further Reading

**For quick start:** See
[`vignette("getting-started")`](https://cyplessen.github.io/metaMultiverse/articles/getting-started.md)
for a streamlined introduction to the package with essential workflow
steps.

**For hands-on tutorial with real data:** See the [blog post
tutorial](https://constantinyvesplessen.com/posts/metamultiverse-tutorial.html)
for a comprehensive walkthrough using Metapsy API data.

------------------------------------------------------------------------

## References

**Core papers on multiverse analysis:**

Steegen, S., Tuerlinckx, F., Gelman, A., & Vanpaemel, W. (2016).
Increasing transparency through a multiverse analysis. *Perspectives on
Psychological Science*, 11(5), 702-712.
<https://doi.org/10.1177/1745691616658637>

Voracek, M., Kossmeier, M., & Tran, U. S. (2019). Which data to
meta-analyze, and how? A specification-curve and multiverse-analysis
approach to meta-analysis. *Zeitschrift für Psychologie*, 227(1), 64-82.
<https://doi.org/10.1027/2151-2604/a000357>

Del Giudice, M., & Gangestad, S. W. (2021). A traveler’s guide to the
multiverse: Promises, pitfalls, and a framework for the evaluation of
analytic decisions. *Advances in Methods and Practices in Psychological
Science*, 4(1), 1-15. <https://doi.org/10.1177/2515245920954925>

**Meta-analysis methodology:**

Harrer, M., Cuijpers, P., Furukawa, T.A., & Ebert, D.D. (2021). *Doing
Meta-Analysis with R: A Hands-On Guide*. Chapman & Hall/CRC Press.
<https://bookdown.org/MathiasHarrer/Doing_Meta_Analysis_in_R/>

Viechtbauer, W. (2010). Conducting meta-analyses in R with the metafor
package. *Journal of Statistical Software*, 36(3), 1-48.
<https://doi.org/10.18637/jss.v036.i03>

------------------------------------------------------------------------

## Session Information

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
#> [1] ggplot2_4.0.5        dplyr_1.2.1          metaMultiverse_0.4.4
#> 
#> loaded via a namespace (and not attached):
#>  [1] viridis_0.6.5       utf8_1.2.6          plotly_4.12.1      
#>  [4] sass_0.5.0          generics_0.1.4      tidyr_1.3.2        
#>  [7] KernSmooth_2.23-27  lattice_0.23-1      stringi_1.8.9      
#> [10] digest_0.6.39       magrittr_2.0.5      evaluate_1.0.5     
#> [13] grid_4.6.2          RColorBrewer_1.1-3  fastmap_1.2.0      
#> [16] Matrix_1.7-6        jsonlite_2.0.0      gridExtra_2.3.1    
#> [19] httr_1.4.9          purrr_1.2.2         viridisLite_0.4.3  
#> [22] scales_1.4.0        numDeriv_2016.8-1.1 codetools_0.2-20   
#> [25] textshaping_1.1.0   jquerylib_0.1.4     cli_3.6.6          
#> [28] rlang_1.3.0         cowplot_1.2.0       withr_3.0.3        
#> [31] cachem_1.1.0        yaml_2.3.12         otel_0.3.0         
#> [34] tools_4.6.2         metafor_5.2-1       mathjaxr_2.0-0     
#> [37] vctrs_0.7.4         R6_2.6.1            lifecycle_1.0.5    
#> [40] stringr_1.6.0       fs_2.1.0            htmlwidgets_1.6.4  
#> [43] ragg_1.6.0          pkgconfig_2.0.3     desc_1.4.3         
#> [46] pkgdown_2.2.1       pillar_1.11.1       bslib_0.12.0       
#> [49] gtable_0.3.6        glue_1.8.1          data.table_1.18.6.1
#> [52] systemfonts_1.3.6   xfun_0.63           tibble_3.3.1       
#> [55] tidyselect_1.2.1    knitr_1.52          farver_2.1.2       
#> [58] nlme_3.1-171        htmltools_0.5.9     labeling_0.4.3     
#> [61] rmarkdown_2.32      compiler_4.6.2      S7_1.0.1           
#> [64] metadat_1.6-0
```
