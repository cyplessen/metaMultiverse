# Generate the multiverse report for a grid result

Markdown report implementing the reporting constraints: purpose
declaration up front; the JUSTIFIED specification count as the headline
number (never raw combinatorial size); per-cell effect summaries only;
between-estimand divergence labeled as such; descriptive frequencies
labeled descriptive; worst-universe audit section; warrant and
fixed-decision tables; full attrition. Returns a character vector of
markdown lines (Quarto-renderable).

## Usage

``` r
report_grid_result(
  result,
  purpose = paste("Diagnostic-inferential about divergence",
    "among defensible specifications;", "explicitly not persuasion toward a pooled",
    "effect estimate."),
  mid = 0.24
)
```

## Arguments

- result:

  An `mv_grid_result`.

- purpose:

  Purpose declaration (default: the project stance).

- mid:

  Minimally important difference for the labeled MID descriptive
  (default 0.24, a depression-psychotherapy convention; see
  [`m3_mid_consistency`](https://cyplessen.github.io/metaMultiverse/reference/m3_mid_consistency.md)).

## Value

Character vector of markdown lines.
