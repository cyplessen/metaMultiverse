# Register a meta-analysis estimator

Register a meta-analysis estimator

## Usage

``` r
register_ma_method(
  name,
  fun,
  dependencies = c("select_min", "select_max", "aggregate", "modeled")
)
```

## Arguments

- name:

  Character scalar (key used in \`ma_methods\`)

- fun:

  Function(dat) -\> list(b, ci.lb, ci.ub, pval)

- dependencies:

  Character vector: "select_min", "select_max", "aggregate", "modeled"
