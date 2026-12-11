# Three-Level Meta-Analysis

Implements three-level meta-analysis to model dependency between effect
sizes from the same study using multilevel modeling.

## Usage

``` r
fit_three_level(data)
```

## Arguments

- data:

  Data frame containing yi, vi, es_id (effect size ID), and study

## Value

A universe_result object with three-level estimate

## Details

Three-level models account for:

1.  Level 1: Sampling variance within effect sizes

2.  Level 2: Variance between effect sizes within studies

3.  Level 3: Variance between studies

Uses sparse matrix methods for computational efficiency with large
datasets.

## References

Harrer, M., Cuijpers, P., Furukawa, T.A., & Ebert, D.D. (2021). Doing
Meta-Analysis with R: A Hands-On Guide. Chapter 10.
https://bookdown.org/MathiasHarrer/Doing_Meta_Analysis_in_R/multilevel-ma.html
