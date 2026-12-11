# Define a fork (decision node) for a multiverse analysis

A fork is one analytic or clinical decision with two or more options
("levels"). Every fork carries a stable name (results are keyed by it –
there are no positional slots), a plain-language decision ruling, a fork
family, and a machine-readable justification (warrant).

## Usage

``` r
fork(
  name,
  type = "data",
  decision = "uncertain",
  family = c("analytic", "clinical"),
  justification,
  column = NULL,
  levels = NULL,
  adaptive = NULL,
  reference = NULL,
  estimand_field = NULL,
  equivalence_margin = NULL,
  overrides = NULL,
  tolerance = NULL,
  weights = NULL,
  groups = NULL
)
```

## Arguments

- name:

  Stable snake_case identifier (e.g. `"comparator"`).

- type:

  `"data"` (subsets the data via `column`; alias `"which"`) or
  `"analysis"` (selects an analysis option, e.g. estimator; alias
  `"how"`).

- decision:

  One of `"equivalent"`, `"uncertain"`, `"changes_question"`,
  `"indefensible"` (letter aliases `"E"`, `"U"`, `"N"`, `"X"` accepted).

- family:

  `"clinical"` or `"analytic"` (second taxonomy axis when attributing
  divergence to groups of forks).

- justification:

  A list with elements `basis` (one of `"citation"`, `"empirical"`,
  `"convention-unresolved"`), `text` (non-empty explanation), and
  optionally `citation`. Rendered into the auto-generated warrant table.

- column:

  Data column the fork operates on (required for `type = "data"`).

- levels:

  Named list mapping level label -\> character vector of values in
  `column` (data forks), or named list/character vector of options
  (analysis forks). Omit if `adaptive` is supplied.

- adaptive:

  Optional `function(data)` returning the named `levels` list at
  validation time. Permitted only for data-dependent level sets (e.g.
  plausibility flag profiles); the menu of levels must still be
  hardcoded inside the function, and levels empty in a given domain are
  reported via the fork availability matrix, never silently dropped.

- reference:

  Label of the reference level (defaults to the first level). Used by
  the bias layer (indefensible forks run against the reference
  specification) and by leave-one-fork-out diagnostics.

- estimand_field:

  For question-changing forks: name of the estimand-declaration field
  this fork fills (defaults to `name`).

- equivalence_margin:

  For equivalent forks: absolute effect-size movement (Hedges' g units)
  above which the fork is flagged post-run as moving estimates more than
  an equivalent fork should (escalated for re-ruling). Default 0.1.
  (Alias: `tolerance`.)

- overrides:

  For analysis forks other than `ma_method`/ `dependency`: named list
  mapping level label -\> list of engine settings (`ma_method`,
  `dependency`) that this level imposes. Used chiefly by indefensible
  forks in the bias layer (e.g. a fixed-effect level overriding
  `ma_method = "fe"`). `dependency = "ignore"` treats every effect size
  as independent; it is meant for indefensible forks only and gives a
  warning elsewhere.

- tolerance:

  Deprecated alias for `equivalence_margin`.

- weights:

  Optional named numeric vector giving the declared weight of each level
  (names = level labels, values positive). This is the fork's part of
  the declared measure over specifications used by
  [`spec_weights`](https://cyplessen.github.io/metaMultiverse/reference/spec_weights.md):
  summaries are then weighted by these declared weights rather than by
  how many specification paths happen to exist. Default `NULL` means
  uniform over levels (or over `groups`, if given).

- groups:

  Optional named list mapping a group label to the level labels it
  contains, e.g.
  `list(uncorrected = c("reml", "rve"), bias_adjusted = c("p-uniform", "waap"))`.
  Groups share the mass equally and split it equally among their levels,
  so adding a near-duplicate level inside a group does not shift the
  summaries. Levels not named in any group form a group of their own.
  Ignored for weighting when `weights` is given.

## Value

An object of class `"mv_fork"`.

## Details

Decision rulings (two-layer rule; see
[`decision_crosswalk`](https://cyplessen.github.io/metaMultiverse/reference/decision_crosswalk.md)
for the mapping to the Del Giudice & Gangestad, 2021, letters):

- equivalent (alias E):

  Alternatives defensibly interchangeable. Varied within the multiverse;
  expected to move estimates less than the `equivalence_margin` (flagged
  post-run if it moves more).

- uncertain (alias U):

  Defensible alternatives with no settled ranking. Varied within the
  multiverse and tracked via metadata; never triggers separate analyses.

- changes_question (alias N):

  Levels answer different clinical questions (different estimands).
  Crossing question-changing forks defines the estimand cells of the
  grid; effect summaries are never pooled across cells.

- indefensible (alias X):

  Historically used but not defensible. Excluded from all inference
  summaries; runs only in the separate bias-decomposition layer against
  the reference specification.

A fifth disposition, *settled*, applies to decisions deliberately not
varied: they are declared as `fixed_decisions` in
[`domain_config`](https://cyplessen.github.io/metaMultiverse/reference/domain_config.md),
not as forks.

The classification criteria (measurement, effect, and power/precision
nonequivalence) come from Del Giudice & Gangestad (2021); the rulings
adapt their prescriptions to a divergence target quantity. See
[`decision_crosswalk`](https://cyplessen.github.io/metaMultiverse/reference/decision_crosswalk.md)
and the vignette.
