# Define a per-domain multiverse configuration

Subgroup viability and fork menus are deliberately NOT abstracted into a
universal grid: every domain gets an explicit config holding its forks,
eligibility filters (with warrants), estimand declaration, and
thresholds. Adaptive logic is permitted only inside individual forks for
data-dependent level sets (see
[`fork`](https://cyplessen.github.io/metaMultiverse/reference/fork.md)).

## Usage

``` r
domain_config(
  domain,
  forks,
  estimand,
  eligibility = NULL,
  data_source = NULL,
  flag_reference = NULL,
  min_studies = 5,
  min_studies_strict = 10,
  fixed_decisions = NULL,
  notes = NULL,
  min_k = NULL,
  min_k_sensitivity = NULL,
  min_studies_by_method = NULL
)
```

## Arguments

- domain:

  Domain identifier (snake_case, e.g. `"depression"`).

- forks:

  List of
  [`fork`](https://cyplessen.github.io/metaMultiverse/reference/fork.md)
  objects with unique names.

- estimand:

  Named list of static estimand fields (e.g.
  `list(population = "adults with MDD", intervention = "psychotherapy", outcome = "depressive symptoms", timepoint = "post-treatment")`).
  N forks add their own field per cell at grid-build time.

- eligibility:

  Optional named list of eligibility filters, each a list with `expr` (a
  string parsed and evaluated in the data) and `justification` (see
  [`fork`](https://cyplessen.github.io/metaMultiverse/reference/fork.md)
  for the warrant format). Filters run before validation and grid
  building.

- data_source:

  Free-text description or file name of the data snapshot.

- flag_reference:

  Reference distribution key for effect-size plausibility flagging
  (`"all"`, `"dep"`, `"psy"`, `"ptsd"`; Phase 3).

- min_studies:

  Minimum number of unique studies per universe. The default of 5 is a
  convention, not a universal rule; set it for your domain. (Alias:
  `min_k`.)

- min_studies_strict:

  Stricter threshold for the sensitivity rerun (default 10). (Alias:
  `min_k_sensitivity`.)

- fixed_decisions:

  Optional named list of decisions deliberately NOT varied
  (warrant-based fixing): each a list with `value` and `justification`.
  Rendered as the fixed-decision table in reports so robustness claims
  are visibly conditional on the fixed core (empirically settled choices
  are fixed, not forked; their alternatives belong in the X/D layer).

- notes:

  Optional character vector of analyst concerns / structured reflection
  notes, carried into reports.

- min_k, min_k_sensitivity:

  Legacy aliases.

- min_studies_by_method:

  Optional named numeric vector with a higher minimum number of unique
  studies for single estimators, for example
  `c("pet-peese" = 10, "p-uniform" = 10)`. Regression-based bias
  corrections are unstable on few studies, so they can be held to a
  stricter rule than `min_studies` without shrinking the rest of the
  multiverse. Names must be registered estimators (see
  [`list_ma_methods`](https://cyplessen.github.io/metaMultiverse/reference/list_ma_methods.md));
  values must be at least `min_studies`. A specification that falls
  below its estimator's minimum is not run and is recorded in the
  attrition ledger under `"too_few_studies"`. Default `NULL`: every
  estimator uses `min_studies`. Note that this makes the grid
  unbalanced: small subsets then hold every estimator except the
  restricted one, so the estimator fork is confounded with the data
  forks and marginal comparisons between estimators mix the two. It
  therefore suits a sensitivity analysis more than a primary one. To
  measure what an estimator does on identical trials, use
  [`fork_contrast`](https://cyplessen.github.io/metaMultiverse/reference/fork_contrast.md).

## Value

An object of class `"mv_domain_config"`.
