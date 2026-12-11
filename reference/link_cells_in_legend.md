# One legend entry per estimand cell that switches both panels

The interactive figure is made of many pieces (intervals, points and one
set of marks per block of the lower panel). plotly already groups them
by estimand cell; this function gives each group one legend entry with
the readable cell label. A click on the entry then hides or shows the
cell in both panels, and a double click shows it alone.

## Usage

``` r
link_cells_in_legend(built, cell_text)
```

## Arguments

- built:

  A built plotly object (from
  [`plotly::plotly_build()`](https://rdrr.io/pkg/plotly/man/plotly_build.html)).

- cell_text:

  Named character vector: cell id = label.

## Value

The plotly object with its legend entries set.

## Details

The positions on the specification axis do not change when a cell is
hidden, so the hidden specifications leave gaps. To rank a selection of
cells among itself, pass the selection as `cell`.
