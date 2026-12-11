# Multiverse meta-analysis from arm-level pre/post data

Runs the standard
[`define_factors()`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
-\>
[`create_multiverse_specifications()`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md)
-\>
[`run_multiverse_analysis()`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_analysis.md)
pipeline once for every effect-size variant in `es_grid`, and stacks the
results. The effect-size metric and the handling of imputed post SDs
thereby become "how" factors alongside `ma_method` and `dependency`.

## Usage

``` r
run_pre_post_multiverse(
  data,
  which_factors,
  es_grid = NULL,
  ma_methods = c("reml", "pm"),
  dependencies = c("aggregate", "modeled"),
  spec_filter = NULL,
  k_smallest_ma = 5,
  verbose = TRUE
)
```

## Arguments

- data:

  Arm-level data as described in
  [`compute_pre_post_es`](https://cyplessen.github.io/metaMultiverse/reference/compute_pre_post_es.md),
  plus any columns used as which factors.

- which_factors:

  Either a named list of factor definitions, passed as the `...`
  arguments of
  [`define_factors`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md),
  or a function of the per-variant effect-size data (the output of
  [`compute_pre_post_es()`](https://cyplessen.github.io/metaMultiverse/reference/compute_pre_post_es.md)
  for that variant) returning such a list. Use the function form when
  custom groups name levels that may be absent in some variants, because
  [`define_factors()`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md)
  validates group levels against the data it is given; see Examples.

- es_grid:

  Data frame with columns `es_metric` and `imputed_post_sd`, one row per
  effect-size variant (see
  [`compute_pre_post_es`](https://cyplessen.github.io/metaMultiverse/reference/compute_pre_post_es.md)
  for the admissible values). Defaults to post-test SMD and SMC at r =
  0.3, 0.5, 0.7, with imputed post SDs borrowed. Additional columns are
  ignored by the pipeline but are passed to `spec_filter`.

- ma_methods, dependencies:

  Passed to
  [`create_multiverse_specifications`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md).
  Methods registered by
  [`register_metafor_estimators`](https://cyplessen.github.io/metaMultiverse/reference/register_metafor_estimators.md)
  can be named here once that function has been called.

- spec_filter:

  Optional function `(specs, es_row, factor_info)` returning a filtered
  specification grid, applied before running each variant (e.g. to
  restrict modeled dependencies to the "all outcomes" level of an
  instrument factor). `specs` is the `specifications` data frame from
  [`create_multiverse_specifications()`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md),
  `es_row` the current row of `es_grid`, and `factor_info` the `factors`
  table from
  [`define_factors()`](https://cyplessen.github.io/metaMultiverse/reference/define_factors.md),
  which maps factor labels to `wf_*` columns.

- k_smallest_ma:

  Minimum number of unique studies per meta-analysis (sets the
  `metaMultiverse.k_smallest_ma` option for the duration of the call).

- verbose:

  Print one progress line per effect-size variant.

## Value

A list of class `pre_post_multiverse` with:

- results:

  Data frame with one row per unique meta-analysis across all variants:
  the columns of `run_multiverse_analysis()$results` with the `wf_*`
  columns renamed to the factor labels, plus `es_metric`,
  `imputed_post_sd`, `k_studies` (number of distinct studies in the set;
  `k` counts effect sizes) and `studies_in_set` (their names,
  `"; "`-separated). `NULL` if no specification produced a result.

- specifications:

  The stacked specification grids, with the same renaming and the
  `es_metric` and `imputed_post_sd` columns.

- factors:

  Character vector naming the factor columns of `results`: the
  which-factor labels, then `ma_method`, `dependency`, `es_metric` and
  `imputed_post_sd`. This is what
  [`plot_spec_curve`](https://cyplessen.github.io/metaMultiverse/reference/plot_spec_curve.md)
  draws by default.

- n_attempted:

  Number of specifications attempted across variants.

- warnings:

  Character vector of warnings and failures collected from
  [`run_multiverse_analysis()`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_analysis.md).

## Details

Each variant is computed with
[`compute_pre_post_es()`](https://cyplessen.github.io/metaMultiverse/reference/compute_pre_post_es.md),
given a fresh `es_id` (row number), validated with
[`check_data_multiverse()`](https://cyplessen.github.io/metaMultiverse/reference/check_data_multiverse.md)
and run through the standard pipeline. Because rows can be dropped by a
metric (e.g. `imputed_post_sd = "exclude"`), `es_id` values are not
comparable across variants; use `studies_in_set` to compare sets.

Study-specific alternatives such as a different follow-up time point are
not a built-in factor: swap the rows in `data` and call the function
again, then stack the results.

The return value can be passed straight to
[`plot_spec_curve`](https://cyplessen.github.io/metaMultiverse/reference/plot_spec_curve.md)
and
[`plot_voe`](https://cyplessen.github.io/metaMultiverse/reference/plot_voe.md).
The specification curve draws the columns named in `factors`, so the
effect-size metric and the imputed-post-SD rule appear as how factors
next to `ma_method` and `dependency`; pass `factors` to either plot
function to choose or relabel the rows (see their documentation).
Results stacked from several calls (e.g. different follow-up time
points, with an extra column identifying the call) can be plotted the
same way by giving the stacked data frame and `factors` to
[`plot_spec_curve()`](https://cyplessen.github.io/metaMultiverse/reference/plot_spec_curve.md).

## Examples

``` r
# \donttest{
d <- data.frame(
  study = paste("Study", 1:8),
  n_1 = c(30, 40, 25, 50, 20, 35, 45, 28), n_2 = c(32, 38, 27, 48, 22, 33, 44, 30),
  pre_1_m = c(24, 22, 25, 23, 26, 21, 24, 22), pre_1_sd = 6,
  pre_2_m = c(23, 23, 24, 23, 25, 22, 24, 23), pre_2_sd = 6,
  post_1_m = c(14, 12, 15, 13, 16, 11, 14, 12), post_1_sd = 8,
  post_2_m = c(13, 12, 12, 13, 14, 12, 13, 11), post_2_sd = 8,
  rater = rep(c("clinician", "self"), 4)
)
register_metafor_estimators()
mv <- run_pre_post_multiverse(
  d, which_factors = list(rater = "rater|E"),
  ma_methods = c("reml", "dl_hk"), dependencies = "aggregate",
  k_smallest_ma = 3, verbose = FALSE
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
head(mv$results[, c("es_metric", "rater", "ma_method", "b", "k_studies")])
#>   es_metric      rater ma_method            b k_studies
#> 1  post_smd  clinician      reml  0.196045676         4
#> 2  post_smd       self      reml -0.004143314         4
#> 3  post_smd total_wf_1      reml  0.085248017         8
#> 4  post_smd  clinician     dl_hk  0.196045676         4
#> 5  post_smd       self     dl_hk -0.004143314         4
#> 6  post_smd total_wf_1     dl_hk  0.085248017         8
mv$factors
#> [1] "rater"           "ma_method"       "dependency"      "es_metric"      
#> [5] "imputed_post_sd"
plot_spec_curve(mv, interactive = FALSE)

plot_voe(mv, cutoff = 3, interactive = FALSE)


# which_factors as a function: custom groups may only name levels that are
# present in the variant's data, so build them from that data
wf_fun <- function(dat) {
  present <- unique(dat$study)
  list(
    rater = "rater|E",
    inclusion = list("study", decision = "U", groups = list(
      all = present,
      no_study_1 = setdiff(present, "Study 1")
    ))
  )
}
mv2 <- run_pre_post_multiverse(
  d, which_factors = wf_fun,
  es_grid = data.frame(es_metric = c("post_smd", "change_smd_r0.5"),
                       imputed_post_sd = "borrow"),
  ma_methods = "dl", dependencies = "aggregate",
  k_smallest_ma = 3, verbose = FALSE
)
#> 
#> [OK] Factor setup complete
#> ========================================================
#> [*] rater (simple)
#>    Column: rater | Decision: E (Equivalent - will include multiverse options)
#>    Levels: clinician, self (+ all combined)
#> 
#> [*] inclusion (custom)
#>    Column: study | Decision: U (Uncertain - will create multiverse options)
#>    Groups:
#>      - all: Study 1, Study 2, Study 3, Study 4, Study 5, Study 6, Study 7, Study 8
#>      - no_study_1: Study 2, Study 3, Study 4, Study 5, Study 6, Study 7, Study 8
#> 
#> ========================================================
#> Total: 2 factors (1 simple, 1 custom)
#> 
#> 
#> [*] Multiverse Specifications Created
#> ========================================================
#>   9 specifications
#>   1 multiverse(s)
#>   2 factors included
#>   1 methods x 1 dependencies
#> 
#> [OK] Factor setup complete
#> ========================================================
#> [*] rater (simple)
#>    Column: rater | Decision: E (Equivalent - will include multiverse options)
#>    Levels: clinician, self (+ all combined)
#> 
#> [*] inclusion (custom)
#>    Column: study | Decision: U (Uncertain - will create multiverse options)
#>    Groups:
#>      - all: Study 1, Study 2, Study 3, Study 4, Study 5, Study 6, Study 7, Study 8
#>      - no_study_1: Study 2, Study 3, Study 4, Study 5, Study 6, Study 7, Study 8
#> 
#> ========================================================
#> Total: 2 factors (1 simple, 1 custom)
#> 
#> 
#> [*] Multiverse Specifications Created
#> ========================================================
#>   9 specifications
#>   1 multiverse(s)
#>   2 factors included
#>   1 methods x 1 dependencies
table(mv2$results$es_metric, mv2$results$inclusion)
#>                  
#>                   all no_study_1
#>   change_smd_r0.5   3          2
#>   post_smd          3          2
# }
```
