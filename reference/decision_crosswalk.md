# The decision-ruling crosswalk

Canonical plain-language decision rulings, their accepted letter
aliases, the handling each ruling triggers, and the lineage to the Del
Giudice & Gangestad (2021) framework the classification criteria come
from. This table is rendered in the vignette, the reports, and the
papers directly from this function, so the published crosswalk can never
drift from the code.

## Usage

``` r
decision_crosswalk()
```

## Value

Data frame: ruling, alias, handling, lineage.

## Details

`settled` names the fifth disposition – decisions deliberately not
varied (`fixed_decisions` in
[`domain_config`](https://cyplessen.github.io/metaMultiverse/reference/domain_config.md));
it is not a
[`fork`](https://cyplessen.github.io/metaMultiverse/reference/fork.md)
ruling.
