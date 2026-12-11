# Validate a domain config against its data

Materializes adaptive fork levels, checks columns and level values,
counts effect sizes and studies per level, and classifies every fork for
the availability matrix: `"varies"` (\>= 2 viable levels),
`"cannot_vary"` (only one distinct level exists in the data),
`"too_few_studies"` (\< 2 viable levels under the min_studies rule).
Hard structural problems (missing column, level whose values never
occur) raise informative errors unless `strict = FALSE`, in which case
they are recorded with status `"not_in_data"`.

## Usage

``` r
validate_domain_config(config, data, strict = TRUE)
```

## Arguments

- config:

  An `mv_domain_config`.

- data:

  Data frame (after
  [`apply_eligibility`](https://cyplessen.github.io/metaMultiverse/reference/apply_eligibility.md);
  the function applies the filters itself if the attribute is missing).

- strict:

  Error on structural problems (default TRUE).

## Value

An object of class `"mv_config_validation"`: list with `availability`
(data frame: fork, level, decision, family, n_es, n_studies, viable,
status), `fork_status` (per-fork summary), `levels` (materialized levels
per fork), `problems` (character vector), and `data` (the filtered
data).

## Details

A level is viable iff its largest planned universe reaches
`config$min_studies` unique studies (user decision D3).
