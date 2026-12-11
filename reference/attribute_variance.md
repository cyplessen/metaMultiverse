# Attribute the spread of estimates within a cell to forks

Answers "which decisions drive the disagreement between defensible
analyses of one clinical question" without fitting a model. The grid is
fully enumerated, so the quantities are computed exactly from the
specification estimates and their weights
([`spec_weights`](https://cyplessen.github.io/metaMultiverse/reference/spec_weights.md)).

## Usage

``` r
attribute_variance(
  result,
  cell = NULL,
  measure = c("declared", "options", "paths"),
  combine = NULL,
  fork_order = NULL
)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Estimand cell id (required when the result has several cells; variance
  is never attributed across clinical questions here).

- measure:

  Passed to
  [`spec_weights`](https://cyplessen.github.io/metaMultiverse/reference/spec_weights.md).

- combine:

  Optional named list merging forks into one decision before
  attribution, e.g. `list(pooling = c("ma_method", "dependency"))`.

- fork_order:

  Passed to
  [`spec_weights`](https://cyplessen.github.io/metaMultiverse/reference/spec_weights.md).

## Value

Data frame with one row per fork: fork, n_options, sd_first, sd_total
(both in effect-size units), var_first, var_shapley, var_total,
share_first, share_shapley, share_total. Attributes: `mean`, `sd`,
`variance` (weighted, in the cell), `n_specs`, `measure`, `cell`,
`crossing` (per pair of forks: combinations present vs possible, and the
tied options), and `complete_crossing` (TRUE when every pair of forks is
fully crossed).

## Details

For a set of forks S, the explained variance is the weighted variance of
the mean estimate within each combination of options of S. From these
explained variances three numbers are reported per fork:

- first-order:

  The spread that remains when everything except this fork is averaged
  out: the fork on its own.

- total:

  The spread that disappears when this fork is fixed: the fork together
  with all its interactions.

- Shapley effect:

  The fork's average contribution over all orders in which forks could
  be added (Song, Nelson & Staum, 2016). Shapley effects are
  non-negative, split interactions evenly among the forks involved, and
  add up to the total variance. They remain defined when not every
  combination of options exists (Owen & Prieur, 2017), which is the
  usual case here.

A fork whose total is far above its first-order value acts mainly
through interactions with other forks.

When not every combination of options exists, the forks are no longer
independent of each other under the measure: knowing the option of one
tells you something about the option of another. First-order and total
effects then overlap. First-order shares can add up to more than 100%,
and a fork's total can fall below its first-order value, because part of
what the fork explains on its own is also explained by the forks it is
entangled with. This is a property of incomplete crossings, not an
error. In that case report the Shapley effects, which still add up to
the total variance, and read first-order and total as a range. The
attribute `complete_crossing` says which situation applies.

A random-effects decomposition (forks as variance components) was the
earlier approach and is deliberately not used: with two to seven
hand-picked options per fork its components are unstable and often
collapse to zero, and its residual cannot be read as "interactions".

Some forks cannot be told apart. If one estimator only ever runs with
one dependency strategy, no arithmetic can say which of the two moved
the estimate. Such pairs trigger a warning that names the tied options
and how many specifications each has. Where the tie is built into the
analysis (an estimator that requires a dependency strategy), merge the
forks with `combine`. Where it comes from attrition (an option that
survived in a single specification), merging is usually not what you
want; the warning then tells you that the shares of those two forks rest
on very few specifications.

## References

Song, E., Nelson, B. L., & Staum, J. (2016). Shapley effects for global
sensitivity analysis: Theory and computation. SIAM/ASA Journal on
Uncertainty Quantification, 4(1), 1060-1083.
[doi:10.1137/15M1048070](https://doi.org/10.1137/15M1048070)

Owen, A. B., & Prieur, C. (2017). On Shapley value for measuring
importance of dependent inputs. SIAM/ASA Journal on Uncertainty
Quantification. arXiv:1610.02080

## Examples

``` r
if (FALSE) { # \dontrun{
attribute_variance(result, cell = "comparator=cau",
                   combine = list(pooling = c("ma_method", "dependency")))
} # }
```
