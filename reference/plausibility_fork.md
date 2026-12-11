# Plausibility handling-strategy fork

Builds the U-type analytic fork encoding the defensible handling
strategies for flagged effect sizes as levels over the composite
`flag_profile` column (created by
[`flag_effect_sizes`](https://cyplessen.github.io/metaMultiverse/reference/flag_effect_sizes.md)).
The seven-level menu is hardcoded; which levels are non-empty in a given
domain is data-dependent and resolved at validation time, where empty or
subset-identical levels are recorded in the availability matrix (never
silently dropped).

## Usage

``` r
plausibility_fork(reference_level = "keep_all", include_levels = NULL)
```

## Arguments

- reference_level:

  Level used as reference (default `"keep_all"`).

- include_levels:

  Optional character vector restricting the menu (e.g. for domains where
  an indicator is unavailable); must be a subset of the seven menu
  levels.

## Value

An adaptive U-type
[`fork`](https://cyplessen.github.io/metaMultiverse/reference/fork.md)
over `flag_profile`.

## Details

Levels and their warrants (legacy names in parentheses are accepted as
aliases):

- keep_all (all_studies):

  Include everything (ignore flags). Reference level; the conventional
  naive analysis.

- drop_triple_flagged (exclude_all_flagged):

  Exclude score-3 effects – the Harrer et al. (2025) prespecifiable
  default: never exclude on magnitude alone.

- drop_two_plus_flagged (exclude_2plus_flags):

  Looser sensitivity tier (removes more evidence; Harrer et al. treat as
  exploratory).

- drop_any_flagged (exclude_1plus_flags):

  Loosest tier; documented as aggressive.

- drop_extreme_effects (exclude_effect_flag):

  Exclude by extreme-effect indicator alone (single-indicator
  sensitivity).

- drop_underpowered (exclude_power_flag):

  Exclude severely underpowered trials (single-indicator sensitivity).

- drop_high_rob (exclude_rob_flag):

  Exclude not-low-RoB trials (single-indicator sensitivity; kept a
  SEPARATE family from any standalone RoB fork – see Details).

Plausibility flags and risk-of-bias flags are related but distinct
quality signals: if a domain config also carries a standalone RoB
exclusion fork, both are analytic-family forks but keep separate names
so the decomposition can attribute variance to each. None of these
levels changes the clinical estimand (they alter the evidence base, not
the question), which is why the fork is U, not N; ad hoc post-hoc
exclusions to reach a desired result are X-layer material and are not
part of this menu.
