# Display labels for forks and fork options

The wording is looked up in three places, in this order: the labels
given by the analyst, the wording the package has for its own keys
([`default_display_labels()`](https://cyplessen.github.io/metaMultiverse/reference/default_display_labels.md)),
and
[`humanize_key()`](https://cyplessen.github.io/metaMultiverse/reference/humanize_key.md).

## Usage

``` r
label_options(option_keys, option_labels = NULL)
```

## Arguments

- option_keys:

  Character vector of fork names or option keys.

- option_labels:

  `NULL` or a named character vector (key = label).

## Value

Character vector of labels, one per key.

## Examples

``` r
metaMultiverse:::label_options(c("reml", "wl", "all_controls"),
                               c(wl = "Waitlist"))
#> [1] "REML"         "Waitlist"     "All controls"
```
