# Handle Dependencies by Aggregating Effect Sizes

Combines multiple effect sizes from the same study into a single
composite effect size using a compound symmetry correlation structure.

## Usage

``` r
run_aggregate_dependency(dat, ma_method, rho = 0.5)
```

## Arguments

- dat:

  Data frame containing effect sizes with `yi`, `vi`, and `study`
  columns

- ma_method:

  Character string specifying the meta-analytic method to apply

- rho:

  Numeric. Assumed correlation between effect sizes within studies
  (default: 0.5)

## Value

A `universe_result` object with the meta-analysis results, or
`universe_NA` if failed

## Details

This approach assumes that multiple effect sizes from the same study are
correlated with a compound symmetry structure (constant correlation
`rho`). The method:

1.  Uses
    [`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)
    to ensure proper effect size formatting

2.  Applies
    [`metafor::aggregate.escalc()`](https://wviechtb.github.io/metafor/reference/aggregate.escalc.html)
    with compound symmetry structure

3.  Executes the specified meta-analytic method on the aggregated data

**When to use:** When studies contribute multiple related effect sizes
and you want to preserve information from all effects while avoiding
dependencies. Common in educational and psychological meta-analyses.

**Assumptions:**

- Effect sizes within studies are correlated at level `rho`

- The correlation structure is compound symmetry (constant correlation)

- Studies contributing multiple effects are substantively similar to
  studies contributing single effects
