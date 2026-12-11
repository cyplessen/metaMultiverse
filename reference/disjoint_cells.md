# Estimand cells that do not share studies

A cell such as "any control" pools the studies of the waitlist and
care-as-usual cells. A pooled cell is dropped when a more specific cell
inside it exists: one whose studies are a subset of the pooled cell's on
every question-changing fork. A pooled cell with nothing more specific
inside it is kept, because it is then the only answer to its question
(e.g. care-as-usual with any intervention, when no single intervention
has enough care-as-usual trials).

## Usage

``` r
disjoint_cells(result)
```

## Arguments

- result:

  An `mv_grid_result`.

## Value

Character vector of cell ids (those with converged inference
specifications).

## Details

The cells returned can still overlap partially without one containing
the other;
[`partition_divergence`](https://cyplessen.github.io/metaMultiverse/reference/partition_divergence.md)
checks for that and refuses. A domain may also be left with a single
cell, in which case it has only one separable clinical question and no
between-question spread to report.

## Examples

``` r
if (FALSE) { # \dontrun{
disjoint_cells(result)
} # }
```
