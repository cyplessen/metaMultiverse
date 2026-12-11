# Compact display form of a cell id

Strips the fork-name prefixes from a cell id so facet strips stay
readable: `"comparator=wl|intervention_type=cbt"` becomes `"wl / cbt"`.

## Usage

``` r
shorten_cell_label(x)
```

## Arguments

- x:

  Character vector of cell ids.

## Value

Character vector of shortened labels.
