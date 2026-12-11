# Simulate a meta-analytic dataset for multiverse prototyping

Generates a study-level dataset with a known true effect, optional
between-study heterogeneity, clustered effect sizes, and categorical
study features usable as fork columns (comparator, format, risk of
bias).

## Usage

``` r
simulate_multiverse_data(
  n_studies = 30,
  true_effect = 0.4,
  tau = 0.1,
  es_per_study = 1:2,
  comparator_levels = c("wl", "cau", "other"),
  comparator_shift = c(wl = 0.2, cau = 0, other = 0.1),
  prop_high_rob = 0.3,
  seed = 1
)
```

## Arguments

- n_studies:

  Number of studies.

- true_effect:

  True mean Hedges' g.

- tau:

  Between-study SD of true effects.

- es_per_study:

  Integer vector sampled from for the number of effect sizes per study
  (dependency structure).

- comparator_levels:

  Character vector of comparator values to sample.

- comparator_shift:

  Named numeric vector: additive shift of the true effect per comparator
  level (makes comparator a genuine N fork).

- prop_high_rob:

  Proportion of studies rated high risk of bias.

- seed:

  Seed for reproducibility.

## Value

Data frame with columns study, es_id, yi, vi, comparator, format, rob (1
= high risk), n_arm.
