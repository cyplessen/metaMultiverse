# Inference-layer results of a grid result, for plotting

Why this exists: for a grid result only the inference layer may enter a
plot of estimates (the bias layer holds indefensible specifications),
and the caller chooses between all estimand cells together and one cell
on its own.

## Usage

``` r
grid_cell_for_plot(result, cell = NULL)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Character vector of estimand cell ids, or `NULL` for all cells.

## Value

Data frame of converged inference specifications.
