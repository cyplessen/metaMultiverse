# Options of a fork in the order they were declared

The decision panel lists options in the order the analyst wrote them in
[`fork()`](https://cyplessen.github.io/metaMultiverse/reference/fork.md),
which usually puts the reference first. Alphabetical order would scatter
related options.

## Usage

``` r
declared_option_order(result, fork_name, observed)
```

## Arguments

- result:

  An `mv_grid_result`.

- fork_name:

  Name of the fork.

- observed:

  Option keys present in the plotted rows.

## Value

Character vector: the observed option keys, in declared order.
