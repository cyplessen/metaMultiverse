# M6 – Common surviving subgrid comparison

Specification-I2 per domain on the full designated cell versus on the
cross-domain common core (specifications converged in every domain). The
gap quantifies how much differential specification survival distorts the
cross-domain ranking.

## Usage

``` r
m6_common_subgrid(results, cells)
```

## Arguments

- results:

  Named list of `mv_grid_result`.

- cells:

  Named character vector domain -\> designated cell id.

## Value

Data frame: domain, spec_i2_full, spec_i2_common, n_full, n_common.
Attribute `common_core`: the
[`common_core_specs`](https://cyplessen.github.io/metaMultiverse/reference/common_core_specs.md)
output.
