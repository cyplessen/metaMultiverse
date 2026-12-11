# Specification weights under a declared measure

Every summary of a multiverse (a median, a spread, a share above a
threshold) is a summary under some weighting of the specifications.
Counting each surviving specification once is one such weighting, but an
accidental one: an option that can be combined with more other options,
or that loses fewer specifications to attrition, gets more say. This
function makes the weighting explicit and swappable.

## Usage

``` r
spec_weights(
  result,
  measure = c("declared", "options", "paths"),
  cell = NULL,
  fork_order = NULL
)
```

## Arguments

- result:

  An `mv_grid_result`.

- measure:

  `"declared"`, `"options"`, or `"paths"`.

- cell:

  Optional estimand cell id; default all cells, each weighted
  separately.

- fork_order:

  Optional character vector of fork names fixing the order in which the
  mass is split. Default: data forks first, then analysis forks, each in
  config order (data are selected before they are analyzed). The order
  only matters where combinations are missing.

## Value

The inference-layer result rows with an added `weight` column (sums to 1
within each cell). Attributes: `measure`, `fork_order`, and `marginals`,
a data frame with columns cell_id, fork, option, declared, realized,
n_specs.

## Details

Weights are computed within each estimand cell and sum to 1 per cell, so
they never pool across clinical questions (two-layer rule).

Three measures are available:

- `"declared"`:

  Uses the `weights` and `groups` declared in
  [`fork`](https://cyplessen.github.io/metaMultiverse/reference/fork.md);
  forks without a declaration are uniform over their options.

- `"options"`:

  Uniform over the options of every fork, ignoring declarations.

- `"paths"`:

  Every surviving specification counts once. This reproduces the
  unweighted summaries.

For `"declared"` and `"options"` the weight of a specification is built
fork by fork, in the order given by `fork_order`: the mass is split
among the options of the first fork, then, within each option, among the
options of the next fork that actually occur together with it, and so
on. When every combination exists this is simply the product of the
option weights. When some combinations do not exist (an estimator that
cannot be paired with a dependency strategy, or a specification lost to
too few studies), the mass of the missing option goes to its surviving
siblings rather than vanishing. How far the realized weights drift from
the declared ones is reported in the `"marginals"` attribute, so the
redistribution is visible.

The alternative would be to rake the weights until every fork's realized
marginals match the declared ones. That was not chosen because a nearly
extinct option (one surviving specification) would then carry its full
declared weight on a single estimate.

## Examples

``` r
if (FALSE) { # \dontrun{
weighted <- spec_weights(result, measure = "declared")
attr(weighted, "marginals")
} # }
```
