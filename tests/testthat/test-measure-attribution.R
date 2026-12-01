# Declared measure (spec_weights) and exact variance attribution
# (attribute_variance, partition_divergence). The estimates in a simulated
# result are overwritten with made-up values whose decomposition is known by
# hand, so every expected number below can be checked on paper.

warrant_m <- function() {
  list(basis = "convention-unresolved", text = "prototype warrant")
}

make_measure_result <- function(method_groups = NULL, method_weights = NULL) {
  dat <- simulate_multiverse_data(n_studies = 40, es_per_study = 1:2,
                                  seed = 21)
  cfg <- domain_config(
    domain = "measure_domain",
    forks = list(
      fork("comparator", "data", "changes_question", "clinical", warrant_m(),
           column = "comparator",
           levels = list(wl = "wl", cau = "cau",
                         all_controls = c("wl", "cau", "other")),
           reference = "all_controls"),
      fork("ma_method", "analysis", "uncertain", "analytic", warrant_m(),
           levels = c("reml", "pm", "uwls"), reference = "reml",
           groups = method_groups, weights = method_weights),
      fork("dependency", "analysis", "uncertain", "analytic", warrant_m(),
           levels = c("aggregate", "select_max"), reference = "aggregate")
    ),
    estimand = list(population = "sim", intervention = "tx",
                    outcome = "y", timepoint = "post")
  )
  grid <- build_specification_grid(cfg, dat)
  run_multiverse_grid(grid, progress = FALSE)
}

# Overwrite the estimates of one cell with a function of the fork options.
set_estimates <- function(result, cell, value_of) {
  rows <- which(result$results$layer == "inference" &
                  result$results$cell_id == cell)
  for (i in rows) {
    result$results$b[i] <- value_of(result$results$ma_method[i],
                                    result$results$dependency[i])
  }
  result
}

# Keep only two methods so the cell is a full 2 x 2 crossing.
drop_method <- function(result, method) {
  result$results <- result$results[
    is.na(result$results$ma_method) | result$results$ma_method != method, ,
    drop = FALSE]
  result
}

res_full <- make_measure_result()
cell_cau <- "comparator=cau"

test_that("the simulated cell is the full 3 x 2 crossing the tests assume", {
  d <- res_full$results[res_full$results$layer == "inference" &
                          res_full$results$cell_id == cell_cau, ]
  expect_equal(nrow(d), 6)
  expect_equal(nrow(unique(d[, c("ma_method", "dependency")])), 6)
})

test_that("fork() validates declared weights and groups", {
  expect_error(
    fork("ma_method", "analysis", "uncertain", "analytic", warrant_m(),
         levels = c("reml", "pm"), weights = c(reml = 1)),
    "must name every level")
  expect_error(
    fork("ma_method", "analysis", "uncertain", "analytic", warrant_m(),
         levels = c("reml", "pm"), weights = c(reml = 1, pm = -1)),
    "positive")
  expect_error(
    fork("ma_method", "analysis", "uncertain", "analytic", warrant_m(),
         levels = c("reml", "pm"), groups = list(a = c("reml", "nope"))),
    "unknown level")
  f <- fork("ma_method", "analysis", "uncertain", "analytic", warrant_m(),
            levels = c("reml", "pm"), weights = c(reml = 3, pm = 1))
  expect_equal(f$weights, c(reml = 3, pm = 1))
})

test_that("weights sum to 1 within every cell under every measure", {
  for (m in c("declared", "options", "paths")) {
    w <- spec_weights(res_full, measure = m)
    sums <- tapply(w$weight, w$cell_id, sum)
    expect_equal(as.numeric(sums), rep(1, length(sums)))
  }
})

test_that("in a full crossing, uniform options equals counting paths", {
  by_options <- spec_weights(res_full, measure = "options", cell = cell_cau)
  by_paths <- spec_weights(res_full, measure = "paths", cell = cell_cau)
  expect_equal(by_options$weight, by_paths$weight)
  expect_equal(by_options$weight, rep(1 / 6, 6))
})

test_that("declared weights are the product of option weights", {
  res_w <- make_measure_result(method_weights = c(reml = 2, pm = 1, uwls = 1))
  w <- spec_weights(res_w, measure = "declared", cell = cell_cau)
  # reml has half the mass, split over two dependency options
  expect_equal(w$weight[w$ma_method == "reml"], c(0.25, 0.25))
  expect_equal(w$weight[w$ma_method == "pm"], c(0.125, 0.125))
  marg <- attr(w, "marginals")
  reml_row <- marg[marg$fork == "ma_method" & marg$option == "reml", ]
  expect_equal(reml_row$declared, 0.5)
  expect_equal(reml_row$realized, 0.5)
})

test_that("a missing combination hands its mass to the surviving sibling", {
  res_gap <- res_full
  gone <- res_gap$results$layer == "inference" &
    res_gap$results$cell_id == cell_cau &
    res_gap$results$ma_method == "uwls" &
    res_gap$results$dependency == "select_max"
  res_gap$results <- res_gap$results[!gone, , drop = FALSE]

  w <- spec_weights(res_gap, measure = "options", cell = cell_cau)
  expect_equal(sum(w$weight), 1)
  # uwls keeps its third of the mass, now carried by one specification
  expect_equal(w$weight[w$ma_method == "uwls"], 1 / 3)
  expect_equal(w$weight[w$ma_method == "reml"], c(1 / 6, 1 / 6))
  # ... so the dependency marginal drifts from uniform, and says so
  marg <- attr(w, "marginals")
  agg <- marg[marg$fork == "dependency" & marg$option == "aggregate", ]
  expect_equal(agg$declared, 0.5)
  expect_equal(agg$realized, 2 / 3)
})

test_that("additive estimates: first-order = Shapley = total, shares sum to 1", {
  res_add <- set_estimates(res_full, cell_cau, function(method, dep) {
    c(reml = 0, pm = 0.3, uwls = 0.6)[[method]] +
      c(aggregate = 0, select_max = 0.2)[[dep]]
  })
  av <- attribute_variance(res_add, cell = cell_cau, measure = "options")
  method <- av[av$fork == "ma_method", ]
  dep <- av[av$fork == "dependency", ]
  # population variances by hand: var(0, .3, .6) = 0.06; var(0, .2) = 0.01
  expect_equal(method$var_first, 0.06)
  expect_equal(method$var_shapley, 0.06)
  expect_equal(method$var_total, 0.06)
  expect_equal(dep$var_first, 0.01)
  expect_equal(dep$sd_first, 0.1)
  expect_equal(attr(av, "variance"), 0.07)
  expect_equal(sum(av$share_shapley), 1)
})

test_that("pure interaction: Shapley splits it evenly (hand-computed 2 x 2)", {
  res_2x2 <- drop_method(res_full, "uwls")
  # b = 1 only when both forks are at their second option, else 0
  res_2x2 <- set_estimates(res_2x2, cell_cau, function(method, dep) {
    as.numeric(method == "pm" && dep == "select_max")
  })
  av <- attribute_variance(res_2x2, cell = cell_cau, measure = "options")
  # values 0, 0, 0, 1 with equal weights: total variance 3/16;
  # each fork alone: means 0 and 0.5 -> 1/16; total effect 3/16 - 1/16
  expect_equal(attr(av, "variance"), 3 / 16)
  expect_equal(av$var_first, c(1 / 16, 1 / 16))
  expect_equal(av$var_total, c(2 / 16, 2 / 16))
  expect_equal(av$var_shapley, c(1.5 / 16, 1.5 / 16))
  expect_equal(sum(av$var_shapley), attr(av, "variance"))
})

test_that("cloning an option inside a group does not move the summaries", {
  groups <- list(random_effects = c("reml", "pm"))
  res_clone <- make_measure_result(method_groups = groups)
  # pm is made an exact copy of reml: a clone, not a new analysis
  res_clone <- set_estimates(res_clone, cell_cau, function(method, dep) {
    c(reml = 0.2, pm = 0.2, uwls = 0.8)[[method]] +
      c(aggregate = 0, select_max = 0.1)[[dep]]
  })
  res_no_clone <- drop_method(res_clone, "pm")

  with_clone <- attribute_variance(res_clone, cell = cell_cau,
                                   measure = "declared")
  without_clone <- attribute_variance(res_no_clone, cell = cell_cau,
                                      measure = "declared")
  expect_equal(attr(with_clone, "mean"), attr(without_clone, "mean"))
  expect_equal(attr(with_clone, "sd"), attr(without_clone, "sd"))
  expect_equal(with_clone$var_shapley, without_clone$var_shapley)

  # counting paths is NOT invariant: the clone pulls the mean toward reml
  by_paths <- attribute_variance(res_clone, cell = cell_cau,
                                 measure = "paths")
  expect_lt(attr(by_paths, "mean"), attr(with_clone, "mean"))
})

test_that("tied forks trigger a warning; combine merges them", {
  res_tied <- res_full
  # uwls now only ever runs with aggregate: the two forks are entangled
  gone <- res_tied$results$layer == "inference" &
    res_tied$results$ma_method == "uwls" &
    res_tied$results$dependency == "select_max"
  res_tied$results <- res_tied$results[!gone, , drop = FALSE]

  expect_warning(
    tied <- attribute_variance(res_tied, cell = cell_cau,
                               measure = "options"),
    "ma_method = uwls: 1 spec")
  expect_false(attr(tied, "complete_crossing"))
  # entangled forks: first-order shares may overlap, Shapley still adds up
  expect_equal(sum(tied$var_shapley), attr(tied, "variance"))
  merged <- expect_no_warning(
    attribute_variance(res_tied, cell = cell_cau, measure = "options",
                       combine = list(pooling = c("ma_method",
                                                  "dependency"))))
  expect_equal(merged$fork, "pooling")
  expect_equal(merged$n_options, 5)
  expect_equal(merged$share_shapley, 1)
})

test_that("variance is never attributed across estimand cells", {
  expect_error(attribute_variance(res_full, measure = "options"),
               "estimand cells")
})

test_that("disjoint_cells drops the pooled 'all controls' cell", {
  cells <- disjoint_cells(res_full)
  expect_setequal(cells, c("comparator=wl", "comparator=cau"))
})

test_that("partition_divergence refuses overlapping cells", {
  expect_error(
    partition_divergence(res_full,
                         cells = c("comparator=wl",
                                   "comparator=all_controls")),
    "share studies")
})

test_that("between/within split matches the law of total variance by hand", {
  res_bw <- set_estimates(res_full, "comparator=wl", function(method, dep) {
    1 + c(aggregate = -0.1, select_max = 0.1)[[dep]]
  })
  res_bw <- set_estimates(res_bw, "comparator=cau", function(method, dep) {
    0.4 + c(aggregate = -0.3, select_max = 0.3)[[dep]]
  })
  pd <- partition_divergence(res_bw, measure = "options")
  # cell means 1 and 0.4 -> between variance 0.09;
  # within variances 0.01 and 0.09 -> mean 0.05
  expect_equal(pd$sd_between, 0.3)
  expect_equal(pd$sd_within, sqrt(0.05))
  expect_equal(pd$between_share, 0.09 / 0.14)

  # weighting the questions 3:1 moves the split in the expected direction
  pd_w <- partition_divergence(
    res_bw, measure = "options",
    cell_weights = c("comparator=wl" = 3, "comparator=cau" = 1))
  expect_equal(pd_w$sd_within^2, 0.75 * 0.01 + 0.25 * 0.09)
})

test_that("default summaries are unchanged; weighted ones are labeled", {
  unweighted <- summarize_effects(res_full)
  d <- res_full$results[res_full$results$layer == "inference" &
                          res_full$results$cell_id == cell_cau, ]
  expect_equal(unweighted$median_b[unweighted$cell_id == cell_cau],
               stats::median(d$b))
  expect_false("measure" %in% names(unweighted))

  weighted <- summarize_effects(res_full, measure = "options")
  expect_equal(weighted$measure, rep("options", nrow(weighted)))
  expect_equal(names(weighted)[seq_along(names(unweighted))],
               names(unweighted))
})

test_that("M3 default counts paths; a declared measure reweights it", {
  res_w <- make_measure_result(method_weights = c(reml = 2, pm = 1, uwls = 1))
  res_w <- set_estimates(res_w, cell_cau, function(method, dep) {
    c(reml = 0.5, pm = 0.1, uwls = 0.1)[[method]]
  })
  expect_equal(m3_mid_consistency(res_w, cell_cau)$prop_above_mid, 1 / 3)
  expect_equal(
    m3_mid_consistency(res_w, cell_cau, measure = "declared")$prop_above_mid,
    0.5)
})

test_that("weighted quantile is the inverse weighted distribution function", {
  expect_equal(weighted_quantile(c(1, 2, 3), c(0.2, 0.3, 0.5), 0.5), 2)
  expect_equal(weighted_quantile(c(3, 1, 2), c(0.5, 0.2, 0.3), 0.6), 3)
  expect_equal(weighted_quantile(c(1, 2), c(0.5, 0.5), 0.5), 1)
})

test_that("a full crossing is reported as complete", {
  av <- attribute_variance(res_full, cell = cell_cau, measure = "options")
  expect_true(attr(av, "complete_crossing"))
  expect_equal(attr(av, "crossing")$tied_options, "")
})

test_that("a pooled cell is kept when nothing more specific exists in it", {
  dat <- simulate_multiverse_data(n_studies = 150, es_per_study = 1:2,
                                  seed = 5)
  formats <- unique(dat$format)
  cfg <- domain_config(
    domain = "two_question_forks",
    forks = list(
      fork("comparator", "data", "changes_question", "clinical", warrant_m(),
           column = "comparator",
           levels = list(wl = "wl", cau = "cau",
                         all_controls = c("wl", "cau", "other")),
           reference = "all_controls"),
      fork("format", "data", "changes_question", "clinical", warrant_m(),
           column = "format",
           levels = list(ind = "ind", grp = "grp", any_format = formats),
           reference = "any_format"),
      fork("ma_method", "analysis", "uncertain", "analytic", warrant_m(),
           levels = c("reml", "pm"), reference = "reml"),
      fork("dependency", "analysis", "uncertain", "analytic", warrant_m(),
           levels = c("aggregate", "select_max"), reference = "aggregate")
    ),
    estimand = list(population = "sim", intervention = "tx",
                    outcome = "y", timepoint = "post")
  )
  res <- run_multiverse_grid(build_specification_grid(cfg, dat),
                             progress = FALSE)
  all_cells <- unique(res$results$cell_id[res$results$layer == "inference"])
  expect_true(all(c("comparator=cau|format=ind", "comparator=cau|format=grp",
                    "comparator=cau|format=any_format",
                    "comparator=wl|format=ind") %in% all_cells))

  # with everything present, only the fully specific cells remain
  expect_setequal(disjoint_cells(res),
                  grep("all_controls|any_format", all_cells, value = TRUE,
                       invert = TRUE))

  # now the specific care-as-usual cells are lost (too few trials): the
  # pooled care-as-usual cell is the only answer to that question and stays
  lost <- res$results$cell_id %in% c("comparator=cau|format=ind",
                                     "comparator=cau|format=grp")
  res_thin <- res
  res_thin$results <- res_thin$results[!lost, , drop = FALSE]
  kept <- disjoint_cells(res_thin)
  expect_true("comparator=cau|format=any_format" %in% kept)
  expect_false("comparator=wl|format=any_format" %in% kept)
  expect_false(any(grepl("all_controls", kept)))
  # and the kept cells can be compared without an overlap error
  expect_no_error(partition_divergence(res_thin, measure = "options"))
})

test_that("cell sets: every maximal non-overlapping set, none with one cell", {
  # res_full has wl, cau and all_controls; all_controls overlaps both, so the
  # only set with two or more cells is {wl, cau}
  sets <- disjoint_cell_sets(res_full)
  expect_length(sets, 1)
  expect_setequal(sets[[1]], c("comparator=wl", "comparator=cau"))
})

test_that("cell sets treat the choice among overlapping cells as a fork", {
  # Emulate a thin domain: keep three cells of which two overlap partly
  # (wl with any format; cau with individual; all controls with group).
  dat <- simulate_multiverse_data(n_studies = 150, es_per_study = 1:2,
                                  seed = 5)
  cfg <- domain_config(
    domain = "cell_sets",
    forks = list(
      fork("comparator", "data", "changes_question", "clinical", warrant_m(),
           column = "comparator",
           levels = list(wl = "wl", cau = "cau",
                         all_controls = c("wl", "cau", "other")),
           reference = "all_controls"),
      fork("format", "data", "changes_question", "clinical", warrant_m(),
           column = "format",
           levels = list(ind = "ind", grp = "grp",
                         any_format = unique(dat$format)),
           reference = "any_format"),
      fork("ma_method", "analysis", "uncertain", "analytic", warrant_m(),
           levels = c("reml", "pm"), reference = "reml"),
      fork("dependency", "analysis", "uncertain", "analytic", warrant_m(),
           levels = c("aggregate", "select_max"), reference = "aggregate")
    ),
    estimand = list(population = "sim", intervention = "tx",
                    outcome = "y", timepoint = "post")
  )
  res <- run_multiverse_grid(build_specification_grid(cfg, dat),
                             progress = FALSE)
  kept <- c("comparator=cau|format=ind",
            "comparator=wl|format=any_format",
            "comparator=all_controls|format=grp")
  res$results <- res$results[res$results$cell_id %in% kept, , drop = FALSE]

  # wl|any and all|grp share the waitlist group trials; cau|ind is disjoint
  # from both. So there are exactly two ways to carve the domain.
  sets <- disjoint_cell_sets(res)
  expect_length(sets, 2)
  as_keys <- vapply(sets, function(s) paste(sort(s), collapse = " + "),
                    character(1))
  expect_setequal(as_keys, c(
    paste(sort(kept[c(1, 2)]), collapse = " + "),
    paste(sort(kept[c(1, 3)]), collapse = " + ")))

  # known cell means make the two splits differ by construction
  for (i in seq_along(kept)) {
    rows <- res$results$cell_id == kept[i]
    res$results$b[rows] <- c(0.2, 0.2, 0.8)[i]
  }
  splits <- partition_divergence_sets(res, measure = "options")
  expect_equal(nrow(splits), 2)
  # cells 1 and 2 have the same mean; cells 1 and 3 differ by 0.6
  expect_equal(sort(splits$sd_between), c(0, 0.3))
  rng <- attr(splits, "range")
  between <- rng[rng$quantity == "sd_between", ]
  expect_equal(between$min, 0)
  expect_equal(between$max, 0.3)
  expect_equal(between$n_sets, 2)

  # each row equals a direct call with that set
  direct <- partition_divergence(res, cells = sets[[1]], measure = "options")
  expect_equal(splits$between_share[1], direct$between_share)
})

test_that("a single separable question has no sets and says so", {
  one_cell <- res_full
  one_cell$results <- one_cell$results[
    one_cell$results$cell_id == "comparator=all_controls", , drop = FALSE]
  expect_length(disjoint_cell_sets(one_cell), 0)
  expect_error(partition_divergence_sets(one_cell), "single separable")
})

test_that("a set with a cell that cannot be evaluated is NA, not shrunk", {
  splits <- partition_divergence_sets(
    res_full, measure = "options",
    cell_sets = list(c("comparator=wl", "comparator=cau"),
                     c("comparator=wl", "comparator=cau", "comparator=gone")))
  expect_false(is.na(splits$between_share[1]))
  expect_true(is.na(splits$between_share[2]))
  expect_equal(attr(splits, "range")$n_sets, rep(1, 4))
})
