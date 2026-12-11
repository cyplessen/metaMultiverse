# M1 – Marginal fork impact in effect-size units

SD of the option-level marginal means per fork, in Hedges' g units.
Comparable across domains under approximate additivity regardless of
what else is in the grid; computed only over forks that actually vary
within the cell, and only over specifications where the fork is
observed.

## Usage

``` r
m1_fork_impact(result, cell)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Estimand cell id.

## Value

Data frame: fork, n_options, sigma_g, n_specs.

## Details

Note: `sigma_g` is the sample SD (divisor k - 1) of unweighted option
means, which overstates the spread for forks with few options (by a
factor of 1.41 for two options). `sd_first` from
[`attribute_variance`](https://cyplessen.github.io/metaMultiverse/reference/attribute_variance.md)
is the same quantity under a declared measure with the population
divisor; M1 is kept unchanged so earlier results stay reproducible.
