# Handle Dependencies by Selecting One Effect Per Study

Applies selection-based dependency handling followed by meta-analysis.

## Usage

``` r
run_select_dependency(dat, ma_method, dependency)
```

## Arguments

- dat:

  Data frame containing effect sizes

- ma_method:

  Character string specifying the meta-analytic method

- dependency:

  Character string: "select_max" or "select_min"

## Value

A `universe_result` object with results, or `universe_NA` if failed

## Details

This approach eliminates dependencies by selecting only one effect size
per study, then applies standard meta-analysis methods to the reduced
dataset.

**Strategy comparison:**

- **select_max**: May introduce optimistic bias but captures strongest
  evidence. Useful when effect heterogeneity within studies reflects
  meaningful variation you want to capture.

- **select_min**: More conservative, may underestimate true effects but
  could be less susceptible to selection bias. Useful for robustness
  checks.

**Advantages:** Simple, eliminates dependencies completely, compatible
with all meta-analytic methods.

**Disadvantages:** Discards information, selection may introduce bias,
studies contributing multiple effects may not be comparable to those
contributing single effects.
