# Export a preregisterable configuration document

Writes a time-stamped Quarto document containing the purpose
declaration, full warrant tables, estimand declarations, thresholds and
menu of every supplied domain config – generated BEFORE the pipeline
touches data, so the fork configuration is preregisterable.

## Usage

``` r
export_prereg_config(
  configs,
  file,
  purpose = paste("Diagnostic-inferential about divergence",
    "among defensible specifications;", "explicitly not persuasion toward a",
    "pooled effect estimate.")
)
```

## Arguments

- configs:

  List of `mv_domain_config` objects (or one).

- file:

  Output path (.qmd).

- purpose:

  Purpose declaration text.

## Value

The file path, invisibly.
