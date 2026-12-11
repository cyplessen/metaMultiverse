# Order of estimand cells in a figure or table

Cells named in `cell_labels` come first, in the order they are named
there, so the analyst decides the order of panels and rows by the order
of the labels. The remaining cells follow in alphabetical order.

## Usage

``` r
order_cells(cell_ids, cell_labels = NULL)
```

## Arguments

- cell_ids:

  Character vector of cell ids (duplicates allowed).

- cell_labels:

  `NULL` or a named character vector of labels, see
  [`label_cells()`](https://cyplessen.github.io/metaMultiverse/reference/label_cells.md).

## Value

Character vector of the unique cell ids, in display order.
