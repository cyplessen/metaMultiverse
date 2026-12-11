# Ignore Dependencies Between Effect Sizes

Fits the estimator to every effect size as if all were independent, also
when several come from the same study. This is the analysis many older
meta-analyses ran. It is not a defensible choice (standard errors are
too small when effect sizes within a study are correlated), so it exists
only to show in the bias layer how far that practice moves the result.

## Usage

``` r
run_ignore_dependency(dat, ma_method)
```

## Arguments

- dat:

  Data frame with `yi`, `vi` and `study`.

- ma_method:

  Name of a registered estimator. It must be one that runs on a plain
  table of effect sizes, which is the same requirement as for the
  aggregate strategy.

## Value

A `universe_result`, or `universe_NA` when the estimator cannot run on a
plain table of effect sizes or fails.

## Details

Not part of any default and not accepted as a level of a `dependency`
fork. It is reached through the `overrides` of an indefensible analysis
fork, for example
`overrides = list(ignored = list(dependency = "ignore"))`. In the
result, `k` counts effect sizes, not studies.
