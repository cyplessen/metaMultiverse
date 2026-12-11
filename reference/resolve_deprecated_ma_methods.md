# Replace deprecated estimator keys by their current names

The keys `"dl_hksj"`, `"reml_hksj"` and `"pm_hksj"` were renamed to
`"dl_hk"`, `"reml_hk"` and `"pm_hk"`. Old scripts keep working: the old
key is swapped for the new one with a warning, and the results carry the
new key.

## Usage

``` r
resolve_deprecated_ma_methods(ma_methods)
```

## Arguments

- ma_methods:

  Character vector of estimator keys.

## Value

`ma_methods` with deprecated keys replaced (duplicates removed).
