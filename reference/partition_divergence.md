# Split a domain's divergence into between-question and within-question

Uses the law of total variance under a declared measure: the spread of
estimates across a domain is the spread of the cell means (different
clinical questions give different answers) plus the average spread
within cells (different defensible analyses of the same question give
different answers). Both parts are reported as standard deviations in
effect-size units; the share is secondary. This compares spreads; it
never averages effects across cells.

## Usage

``` r
partition_divergence(
  result,
  cells = NULL,
  cell_weights = NULL,
  measure = c("declared", "options", "paths")
)
```

## Arguments

- result:

  An `mv_grid_result`.

- cells:

  Character vector of cell ids to compare. Default:
  `disjoint_cells(result)`.

- cell_weights:

  Optional named numeric vector (names = cell ids) giving the weight of
  each clinical question. Default: equal. The number of specifications
  in a cell is deliberately not used.

- measure:

  Passed to
  [`spec_weights`](https://cyplessen.github.io/metaMultiverse/reference/spec_weights.md)
  for the within-cell weights.

## Value

List with `cells` (cell_id, weight, mean, sd_within, n_specs),
`sd_between`, `sd_within`, `sd_total`, `between_share`, and `measure`.

## Details

The cells must not overlap. A cell such as "any control" contains the
same studies as the waitlist and care-as-usual cells, so it sits near
their middle by construction and would shrink the between-question
spread. Overlapping cells are refused.
[`disjoint_cells`](https://cyplessen.github.io/metaMultiverse/reference/disjoint_cells.md)
drops the pooled cells that contain a more specific one; if the
remaining cells still overlap partly, choose among them with `cells`.

## Examples

``` r
if (FALSE) { # \dontrun{
partition_divergence(result)
} # }
```
