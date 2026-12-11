# Equivalence-margin check

Flags equivalent-ruled forks whose marginal impact (M1 sigma per fork)
exceeds their declared equivalence_margin: an "equivalent" decision that
moves estimates more than expected is auto-escalated for
reclassification scrutiny (is it really equivalent – or uncertain,
question-changing, or indefensible?). The same escalation fires for any
fork dominating within-cell variance.

## Usage

``` r
check_fork_tolerances(result, cell, dominance_share = 0.5)
```

## Arguments

- result:

  An `mv_grid_result`.

- cell:

  Estimand cell id.

- dominance_share:

  Share of summed sigma_g above which any fork is escalated regardless
  of decision type. The default of 0.5 is a working convention with no
  external source; treat it as a tuning choice.

## Value

Data frame: fork, decision, sigma_g, equivalence_margin, exceeds_margin,
dominates, escalate.
