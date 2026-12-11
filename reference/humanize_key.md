# Readable text for a key used in the code

Turns `"all_controls"` into `"All controls"`: underscores become spaces
and the first letter is capitalised. Keys of up to three letters are
abbreviations (`"cau"`, `"wl"`) and are written in capitals, because
"Cau" reads like a word that does not exist. Keys are written for the
code; a figure or table needs words.

## Usage

``` r
humanize_key(x)
```

## Arguments

- x:

  Character vector of keys.

## Value

Character vector of the same length.

## Examples

``` r
metaMultiverse:::humanize_key(c("all_controls", "ma_method", "cau"))
#> [1] "All controls" "Ma method"    "CAU"         
```
