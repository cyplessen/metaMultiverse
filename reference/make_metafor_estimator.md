# Build a metafor random-effects estimator for the registry

One place that turns a tau-squared estimator and a kind of confidence
interval into a registry function, so that the Knapp-Hartung keys
registered at load and on demand cannot drift apart.

## Usage

``` r
make_metafor_estimator(method, test, label)
```

## Arguments

- method:

  tau-squared estimator passed to
  [`metafor::rma`](https://wviechtb.github.io/metafor/reference/rma.uni.html)
  (`"DL"`, `"REML"`, `"PM"`).

- test:

  `"z"` (normal interval), `"knha"` (Knapp-Hartung) or `"adhoc"`
  (Knapp-Hartung that is never narrower than the normal interval).

- label:

  Label stored in the result's `method` attribute.

## Value

A function of `data` (columns `yi`, `vi`) that returns a
`universe_result`.
