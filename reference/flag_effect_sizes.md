# Flag implausible effect sizes (Harrer et al. 2025)

Computes the three binary risk indicators of the Harrer et al. (2025)
flagging tool: (1) extreme effect size relative to a reference
distribution fitted to low risk-of-bias evidence, cut at Shannon
surprisal S = -log2(p) with p = `pval` (default .05, i.e. 4.32 bits);
(2) severe lack of statistical power to detect the low-RoB reference
effect (below the first empirical quartile of achieved power by
default); (3) not judged low risk of bias. The tool's operative flag is
the CONJUNCTION of all three (score 3): an effect is never flagged on
magnitude alone.

## Usage

``` r
flag_effect_sizes(
  smd,
  se,
  high_rob,
  reference,
  pval = 0.05,
  power = "q1",
  verbose = FALSE
)
```

## Arguments

- smd:

  Numeric vector of standardized mean differences (Hedges' g).

- se:

  Numeric vector of standard errors.

- high_rob:

  Logical vector: TRUE if the study is NOT judged low risk of bias.
  Missing values are treated as HIGH risk with a message (project
  convention, user decision D2 2026-07-20: missing RoB ratings count as
  high risk).

- reference:

  Reference distribution: one of `"all"`, `"dep"`, `"gad"`, `"psy"`,
  `"ptsd"`, or a list with elements `distname`, `params` (named list for
  the q-function), `mu_fe`, `q1_pwr`. There is NO default: the choice is
  an explicit per-domain decision recorded in the config.

- pval:

  Upper-tail probability defining the extreme-effect cutoff (default
  0.05, equivalent to an S-value of 4.32 bits).

- power:

  `"q1"` (default: the reference's first empirical power quartile) or a
  numeric power in (0, 1).

- verbose:

  Print threshold messages.

## Value

Object of class `"mv_flags"`: list with per-effect logicals
`flag_effect`, `flag_power`, `flag_rob`, integer `score` (0-3),
`flag_profile` (3-character binary string: effect, power, rob),
`flagged` (score == 3, the paper's operative definition), and
`thresholds`.

## Details

Calibration scope: the reference values are estimated for psychological
intervention trials against inactive or weak control conditions. Do not
apply them to head-to-head comparisons; condition the plausibility fork
on comparator type in the domain config.

## References

Harrer, M., et al. (2025). Implausible effects of psychological
interventions. medRxiv, doi 10.1101/2025.11.12.25340062.
