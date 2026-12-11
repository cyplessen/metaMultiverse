# List the specifications that have no partner

List the specifications that have no partner

## Usage

``` r
list_unpaired(rows, shared_keys, side)
```

## Arguments

- rows:

  Result rows at one of the two levels, with `pair_key`.

- shared_keys:

  Keys present at both levels.

- side:

  `"level"` or `"reference"`.

## Value

Data frame: spec_id, cell_id, side, k, b.
