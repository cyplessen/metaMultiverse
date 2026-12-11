# Paired contrast of one fork level against the reference level

Answers "how much does this one choice move the estimate, everything
else held equal?". Each specification at `level` is paired with the
specification at the reference level that sits in the same estimand cell
and has the same option on every other fork. For an analysis fork (for
example the estimator) the two specifications of a pair therefore use
exactly the same trials.

## Usage

``` r
fork_contrast(result, fork, level, reference = NULL, cells = NULL)
```

## Arguments

- result:

  An `mv_grid_result` from
  [`run_multiverse_grid`](https://cyplessen.github.io/metaMultiverse/reference/run_multiverse_grid.md).

- fork:

  Name of the fork to contrast. Works for analysis forks (estimator,
  dependency strategy) and for data forks (for example guided only
  against all formats).

- level:

  The level to compare with the reference.

- reference:

  The level to compare against. Defaults to the reference level declared
  in
  [`fork`](https://cyplessen.github.io/metaMultiverse/reference/fork.md).

- cells:

  Optional character vector of estimand cell ids. Default: all cells.

## Value

An object of class `"mv_fork_contrast"`, a list with

- pairs:

  One row per pair: `cell_id`, the options on the other forks, `k_level`
  and `k_reference` (studies in each fit; equal for an analysis fork),
  `b_level`, `b_reference`, `difference` (level minus reference) and the
  two `spec_id`s.

- summary:

  One row per cell: number of pairs, number of unpaired specifications
  on each side, and median, minimum and maximum of the difference.

- unpaired:

  The specifications without a partner, with the side they are on.
  Nothing is dropped silently.

## Details

Comparing the marginal means of two levels is misleading when the grid
is unbalanced, for example when one estimator did not run on small
subsets: the level means are then taken over different data. The paired
contrast only uses specifications that exist at both levels and reports
how many do not.

Only the inference layer is used. A fork that changes the question is
refused: its levels are different estimands, and a difference between
them is not the effect of an analytic choice (see
[`summarize_divergence`](https://cyplessen.github.io/metaMultiverse/reference/summarize_divergence.md)
for that comparison). Pairs are never formed across estimand cells.

## Examples

``` r
if (FALSE) { # \dontrun{
contrast <- fork_contrast(result, fork = "ma_method", level = "pet-peese")
contrast$summary
# difference against the number of studies, on identical trials
plot(contrast$pairs$k_level, contrast$pairs$difference)
} # }
```
