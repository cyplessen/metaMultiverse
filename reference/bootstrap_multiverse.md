# Bootstrap a multiverse by resampling studies

Every number computed from a multiverse (a spread, a share, a rank) is
computed from one set of studies. This function asks how much those
numbers would move with another set: it draws studies with replacement,
rebuilds the specification grid on the drawn studies, reruns every
specification, and stores the estimates.

## Usage

``` r
bootstrap_multiverse(result, n_replicates = 500, seed = NULL, cores = 1, ...)
```

## Arguments

- result:

  An `mv_grid_result`. Its config and data are reused.

- n_replicates:

  Number of bootstrap replicates. A few hundred is enough for a 95%
  interval; use more for stable interval endpoints.

- seed:

  Integer seed. The study draws are generated up front from this seed,
  so results are the same for any number of `cores`.

- cores:

  Number of processes. More than one uses forked processes and is not
  available on Windows, where it falls back to one.

- ...:

  Passed to
  [`run_multiverse_grid`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_grid.md)
  (for example `within_study_correlation`). Use the same values as in
  the original run.

## Value

An object of class `"mv_boot"`: list with `estimates` (matrix,
replicates in rows, the original inference specifications in columns,
`NA` where a specification was not estimated), `survival` (named
numeric), `n_failed` (replicates in which the grid could not be built at
all), `n_studies`, `seed`, and `result` (the original result).

## Details

Studies are resampled, not specifications and not effect sizes.
Specifications share studies, so they are not independent pieces of
evidence, and effect sizes from one study belong together. Resampling
whole studies and rerunning everything keeps both dependencies intact.

The whole pipeline is rerun in each replicate, including the validation
of the config against the data: eligibility filters, effect-size flags
and the minimum number of studies. A specification can therefore be
missing in a replicate (too few studies drawn, or the fit failed). That
is recorded, not hidden: the estimate is `NA` for that replicate and
`survival` gives the share of replicates in which each specification was
estimated.

With few studies the bootstrap is unreliable: with under about ten
studies in a cell the replicates repeat the same few studies and the
intervals are too narrow. Intervals are still returned; judge them by
the number of studies and by `survival`.

## Examples

``` r
if (FALSE) { # \dontrun{
boot <- bootstrap_multiverse(result, n_replicates = 500, seed = 1)
boot_specification_sd(boot, cell = "comparator=cau")
} # }
```
