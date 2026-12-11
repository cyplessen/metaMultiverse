# Compute effect sizes from arm-level pre/post data

Turns a data frame of arm-level pre/post summary statistics into
`yi`/`vi` under a chosen effect-size metric, so that the metric can be
varied as a "how" factor in a multiverse (see
[`run_pre_post_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md)).

## Usage

``` r
compute_pre_post_es(
  data,
  metric = "post_smd",
  imputed_post_sd = c("borrow", "exclude", "change_smd")
)
```

## Arguments

- data:

  Data frame with one row per study (or study x outcome). Required
  columns: `study`, `n_1`, `n_2`, `pre_1_m`, `pre_1_sd`, `pre_2_m`,
  `pre_2_sd`, `post_1_m`, `post_1_sd`, `post_2_m`, `post_2_sd` (means
  and SDs of group 1 and group 2 at pre and post). Optional columns:

  - `n_1_post`, `n_2_post`: analysed n at post, used for the post-test
    SMD when present (otherwise `n_1`, `n_2`).

  - `change_1_m`, `change_1_sd`, `change_2_m`, `change_2_sd`: reported
    change scores (pre minus post, so that a positive change is an
    improvement on a symptom scale). Used by the `"change_smd"` rule for
    `imputed_post_sd` and, where present, by the `"change_smd_r<r>"`
    metric.

  - `adj_diff`, `adj_diff_lb`, `adj_diff_ub`, `adj_ci_level`: a reported
    adjusted between-group difference at post (group 1 minus group 2,
    raw units) with its confidence interval and the interval's level
    (e.g. 0.95). Used by `"adjusted_post_smd"`.

  - `post_sd_imputed`: logical, `TRUE` when the post SD was not reported
    and has been filled in (e.g. borrowed from the change-score SD).
    Governs how the row enters the post-test metrics; see
    `imputed_post_sd`.

- metric:

  Effect-size metric, one of:

  `"post_smd"`

  :   Post-test standardized mean difference (Hedges' g via
      `metafor::escalc("SMD")`), group 1 minus group 2.

  `"change_smd_r<r>"`

  :   Standardized mean difference of the pre-to-post change scores,
      e.g. `"change_smd_r0.5"`. The change mean is `pre - post` (or the
      reported change mean where present) and the change SD is the
      reported change SD where present, otherwise imputed from the pre
      and post SDs under pre-post correlation `r` as
      `sqrt(sd_pre^2 + sd_post^2 - 2 r sd_pre sd_post)` (Cochrane
      Handbook, section 6.5.2.8). Group 2 change minus group 1 change,
      so the sign matches `"post_smd"` on a symptom scale.

  `"smc_r<r>"`

  :   Difference in standardized mean change, `(post - pre) / sd_pre`
      per arm with Becker's (1988) variance under pre-post correlation
      `r`, e.g. `"smc_r0.5"`; group 1 minus group 2 (Morris, 2008).

  `"adjusted_post_smd"`

  :   The reported adjusted between-group difference at post divided by
      the pooled post SD, with the standard error taken from the
      reported confidence interval, for rows where `adj_diff` is
      available; the post-test SMD (`"post_smd"`) for all other rows.

- imputed_post_sd:

  How rows flagged `post_sd_imputed = TRUE` enter the post-test metrics
  (`"post_smd"`, `"adjusted_post_smd"`): `"borrow"` (default) uses the
  imputed post SD as given, `"exclude"` drops those rows, `"change_smd"`
  replaces the post-test SMD by the SMD of the reported change scores
  for those rows only. Ignored for the `"change_smd_r<r>"` and
  `"smc_r<r>"` metrics, which do not use the post SD in that way; the
  output column then reads `"not_applicable"`.

## Value

`data` with columns `yi`, `vi`, `es_metric` and `imputed_post_sd`
appended, sorted by `study`. Rows for which the metric cannot be
computed (missing inputs, non-positive variance) are dropped.

## Details

Sign convention: positive means group 1 scored higher at post-test (or
improved less) than group 2. For symptom scales, positive favours group
2.

For a trial that reports only baseline and change scores, the post-test
and change-score metrics can differ in sign when the groups differ at
baseline; varying `metric` and `imputed_post_sd` across the multiverse
makes that dependence visible.

## References

Becker, B. J. (1988). Synthesizing standardized mean-change measures.
British Journal of Mathematical and Statistical Psychology, 41(2),
257-278.
[doi:10.1111/j.2044-8317.1988.tb00901.x](https://doi.org/10.1111/j.2044-8317.1988.tb00901.x)

Higgins, J. P. T., Li, T., & Deeks, J. J. (2023). Choosing effect
measures and computing estimates of effect. In: Cochrane Handbook for
Systematic Reviews of Interventions, version 6.4, section 6.5.2.8.

Morris, S. B. (2008). Estimating effect sizes from
pretest-posttest-control group designs. Organizational Research Methods,
11(2), 364-386.
[doi:10.1177/1094428106291059](https://doi.org/10.1177/1094428106291059)

## See also

[`run_pre_post_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md)
to vary the metric across a multiverse;
[`register_metafor_estimators`](https://cyplessen.github.io/metaMultiverse/reference/register_metafor_estimators.md)
for the DerSimonian-Laird and Hartung-Knapp estimators.

## Examples

``` r
d <- data.frame(
  study = c("A", "B", "C"),
  n_1 = c(30, 40, 25), n_2 = c(32, 38, 27),
  pre_1_m = c(24, 22, 25), pre_1_sd = c(6, 5, 7),
  pre_2_m = c(23, 23, 24), pre_2_sd = c(6, 5, 6),
  post_1_m = c(14, 12, 15), post_1_sd = c(8, 7, 9),
  post_2_m = c(13, 12, 12), post_2_sd = c(8, 7, 8)
)
compute_pre_post_es(d, "post_smd")[, c("study", "yi", "vi")]
#>   study        yi         vi
#> 1     A 0.1234299 0.06470620
#> 2     B 0.0000000 0.05131579
#> 3     C 0.3478327 0.07820038
compute_pre_post_es(d, "change_smd_r0.5")[, c("study", "yi", "vi")]
#>   study        yi         vi
#> 1     A 0.0000000 0.06458333
#> 2     B 0.1585419 0.05147691
#> 3     C 0.2560157 0.07766727
compute_pre_post_es(d, "smc_r0.5")[, c("study", "yi", "vi")]
#>   study          yi        vi
#> 1     A 0.002835854 0.1498008
#> 2     B 0.193802376 0.1605055
#> 3     C 0.558273733 0.1851269
```
