# Display labels for estimand cells

Translates cell ids such as `"comparator=wl|format=grp"` into the text
shown on facet strips and in tables.

## Usage

``` r
label_cells(cell_ids, cell_labels = NULL)
```

## Arguments

- cell_ids:

  Character vector of cell ids.

- cell_labels:

  `NULL` or a named character vector of labels.

## Value

Character vector of labels, one per cell id.

## Details

A label can be given for a whole cell id
(`c("comparator=wl" = "Waitlist")`) or for a single option key
(`c(wl = "Waitlist")`); the second form is shorter when cells combine
several forks, because each option is labelled once. Whatever has no
label is made readable with
[`humanize_key()`](https://cyplessen.github.io/metaMultiverse/reference/humanize_key.md).
Options of different forks are joined by `" / "`.

## Examples

``` r
metaMultiverse:::label_cells(
  c("comparator=wl", "comparator=all_controls"),
  cell_labels = c(wl = "Waitlist")
)
#> [1] "Waitlist"     "All controls"
```
