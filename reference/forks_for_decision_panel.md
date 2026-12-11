# Forks shown in the decision panel of a grid result

Forks that define the clinical question come first: with all cells in
one plot they tell the specifications of different questions apart.
Within a single cell they are constant and drop out. Then the decisions
that vary within a question, in the order they were declared.

## Usage

``` r
forks_for_decision_panel(result, data)
```

## Arguments

- result:

  An `mv_grid_result`.

- data:

  The rows to be plotted, from
  [`grid_cell_for_plot()`](https://cyplessen.github.io/metaMultiverse/reference/grid_cell_for_plot.md).

## Value

Character vector of fork names.
