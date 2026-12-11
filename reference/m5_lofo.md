# M5 – Leave-one-fork-out influence analysis of the grid itself

Recomputes the specification-I2 with each varying fork held at its
reference level; large drops localize the fragility to that decision
node. Rankings stable across all leave-one-out grids are trustworthy.

## Usage

``` r
m5_lofo(result, cell)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Estimand cell id.

## Value

Data frame: fixed_fork ("none" first), spec_i2, n_specs.
