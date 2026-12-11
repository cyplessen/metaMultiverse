# Register DerSimonian-Laird and Knapp-Hartung estimators

Adds five metafor-based random-effects estimators to the estimator
registry so that they can be named in `ma_methods`:

- `"dl"`:

  DerSimonian-Laird with the usual normal-theory (z) confidence
  interval.

- `"dl_hk"`:

  DerSimonian-Laird tau-squared with the Knapp-Hartung interval:
  `metafor::rma(method = "DL", test = "knha")`.

- `"reml_hk"`:

  REML tau-squared with the Knapp-Hartung interval:
  `metafor::rma(method = "REML", test = "knha")`.

- `"pm_hk"`:

  Paule-Mandel tau-squared with the Knapp-Hartung interval:
  `metafor::rma(method = "PM", test = "knha")`.

- `"reml_z"`:

  REML tau-squared with the normal-theory (z) interval:
  `metafor::rma(method = "REML", test = "z")`. This is what `"reml"`
  computed up to version 0.4.1.

All five accept the `"aggregate"`, `"select_min"` and `"select_max"`
dependency strategies.

## Usage

``` r
register_metafor_estimators()
```

## Value

Invisibly,
[`list_ma_methods()`](https://cyplessen.github.io/metaMultiverse/reference/list_ma_methods.md)
after registration.

## Details

These five are *not* registered when the package loads, so that the
default method set used by
[`create_multiverse_specifications`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md)
(all registered methods) does not fill up with near-identical
estimators. Call this function once per session before naming any of the
five keys in `ma_methods`; calling it again is harmless. The built-in
`"reml"` already uses a Knapp-Hartung interval (see below).

## How the Knapp-Hartung interval works

The point estimate is the ordinary random-effects estimate; only the
standard error, the interval and the p-value change. The usual interval
treats the estimated tau-squared as if it were known and uses a normal
distribution, which makes it too narrow when there are few studies. The
Knapp-Hartung interval does two things instead:

1.  It rescales the variance of the pooled estimate by \\q = \sum w_i
    (y_i - \hat\mu)^2 / (k - 1)\\, with the random-effects weights \\w_i
    = 1 / (v_i + \hat\tau^2)\\. \\q\\ measures how much the studies
    actually scatter around the pooled estimate relative to what the
    model expects.

2.  It uses a t-distribution with \\k - 1\\ degrees of freedom instead
    of the normal distribution.

The method is often called HKSJ (Hartung-Knapp-Sidik-Jonkman) because
Sidik and Jonkman described the same interval. That name does not mean
that the Sidik-Jonkman tau-squared estimator is used, which is why the
keys here end in `_hk`.

When the studies happen to agree closely, \\q\\ falls below 1 and the
Knapp-Hartung interval can be *narrower* than the usual one, which few
people intend. The built-in `"reml"` therefore uses metafor's
`test = "adhoc"`, which takes \\\max(1, q)\\: the adjustment may widen
the standard error but never shrink it, and with the t-distribution the
interval is never narrower than the normal-theory interval (`"reml_z"`).
`"reml_hk"` is the unrestricted version.

The built-in `"hk-sj"` method is a different estimator: the
Knapp-Hartung interval with a Sidik-Jonkman tau-squared estimate (via
the meta package).

## Renamed keys

Up to version 0.4.1 the keys were `"dl_hksj"`, `"reml_hksj"` and
`"pm_hksj"`. The estimators are unchanged.
[`create_multiverse_specifications`](https://cyplessen.github.io/metaMultiverse/reference/create_multiverse_specifications.md)
and
[`run_pre_post_multiverse`](https://cyplessen.github.io/metaMultiverse/reference/run_pre_post_multiverse.md)
still accept the old keys, replace them by the new ones and warn.

## References

Knapp, G., & Hartung, J. (2003). Improved tests for a random effects
meta-regression with a single covariate. Statistics in Medicine, 22(17),
2693-2710. [doi:10.1002/sim.1482](https://doi.org/10.1002/sim.1482)

IntHout, J., Ioannidis, J. P. A., & Borm, G. F. (2014). The
Hartung-Knapp-Sidik-Jonkman method for random effects meta-analysis is
straightforward and considerably outperforms the standard
DerSimonian-Laird method. BMC Medical Research Methodology, 14, 25.
[doi:10.1186/1471-2288-14-25](https://doi.org/10.1186/1471-2288-14-25)

Jackson, D., Law, M., Ruecker, G., & Schwarzer, G. (2017). The
Hartung-Knapp modification for random-effects meta-analysis: A useful
refinement but are there any residual concerns? Statistics in Medicine,
36(25), 3923-3934.
[doi:10.1002/sim.7411](https://doi.org/10.1002/sim.7411)

## Examples

``` r
register_metafor_estimators()
all(c("dl", "dl_hk", "reml_hk", "pm_hk", "reml_z") %in% list_ma_methods())
#> [1] TRUE
```
