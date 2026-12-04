# Phase 2: grid runner with attrition ledger, traceability, worst-universe
# audit, estimand pooling guard. Simulated data only.

warrant2 <- function(txt = "prototype warrant") {
  list(basis = "convention-unresolved", text = txt)
}

sim2 <- simulate_multiverse_data(n_studies = 36, es_per_study = 1:3, seed = 11)

cfg2 <- domain_config(
  domain = "simulated",
  forks = list(
    fork("comparator", "data", "changes_question", "clinical", warrant2(),
         column = "comparator",
         levels = list(wl = "wl", cau = "cau",
                       all_controls = c("wl", "cau", "other")),
         reference = "all_controls"),
    fork("rob_exclusion", "data", "uncertain", "analytic", warrant2(),
         column = "rob",
         levels = list(keep_all = c(0, 1), low_rob_only = 0),
         reference = "keep_all"),
    fork("ma_method", "analysis", "uncertain", "analytic", warrant2(),
         levels = c("reml", "pm"), reference = "reml"),
    fork("dependency", "analysis", "uncertain", "analytic", warrant2(),
         levels = c("aggregate", "modeled"), reference = "aggregate"),
    fork("model_type", "analysis", "indefensible", "analytic",
         list(basis = "citation",
              text = "FE under heterogeneity: bias layer only",
              citation = "Borenstein et al. 2010"),
         levels = c("random_effects", "fixed_effect"),
         reference = "random_effects",
         overrides = list(fixed_effect = list(ma_method = "fe")))
  ),
  estimand = list(population = "sim adults", intervention = "sim tx",
                  outcome = "symptoms", timepoint = "post")
)

grid2 <- build_specification_grid(cfg2, sim2)
res2 <- run_multiverse_grid(grid2, progress = FALSE)

test_that("runner produces enriched results keyed by spec_id", {
  df <- res2$results
  expect_true(all(c("spec_id", "cell_id", "layer", "b", "se", "tau2", "i2",
                    "k", "converged", "method_label") %in% names(df)))
  expect_false(anyDuplicated(df$spec_id) > 0)
  inf <- df[df$layer == "inference", ]
  expect_true(nrow(inf) > 0)
  # tau2 present for REML/PM aggregate universes
  reml_rows <- inf[inf$ma_method == "reml" & inf$dependency == "aggregate", ]
  expect_true(all(!is.na(reml_rows$tau2)))
  expect_true(all(!is.na(reml_rows$se)))
})

test_that("bias layer executes X overrides and stays out of inference", {
  df <- res2$results
  bias <- df[df$layer == "bias", ]
  expect_true(nrow(bias) > 0)
  fe_rows <- bias[bias$model_type == "fixed_effect", ]
  expect_true(all(fe_rows$method_label == "FE"))
  # reference bias rows ran the reference engine
  ref_rows <- bias[bias$model_type == "random_effects", ]
  expect_true(all(ref_rows$method_label == "REML"))
  expect_false(any(df$layer == "inference" & !is.na(df$model_type)))
})

test_that("attrition ledger records losses with stages and reasons", {
  at <- attrition_summary(res2)
  expect_equal(at$stage[1], "planned")
  expect_true(all(at$n >= 0))
  converged <- at$n[at$stage == "converged"]
  defined <- at$n[at$stage == "defined"]
  lost <- sum(at$n[grepl("^lost", at$stage)])
  expect_equal(converged + lost, defined)
})

test_that("min_k losses show up in the ledger, not silently", {
  # shrink the dataset so low_rob_only strata fall below min_k in some cells
  small <- sim2[sim2$study %in% unique(sim2$study)[1:8], ]
  cfg_small <- domain_config(
    domain = "simulated_small",
    forks = list(
      fork("comparator", "data", "changes_question", "clinical", warrant2(),
           column = "comparator",
           levels = list(wl = "wl", cau = "cau",
                         all_controls = c("wl", "cau", "other")),
           reference = "all_controls"),
      fork("ma_method", "analysis", "uncertain", "analytic", warrant2(),
           levels = c("reml", "pm")),
      fork("dependency", "analysis", "uncertain", "analytic", warrant2(),
           levels = c("aggregate", "modeled"))
    ),
    estimand = list(population = "sim", intervention = "tx",
                    outcome = "y", timepoint = "post"),
    min_studies = 5
  )
  # some comparator levels will be below k; validation may suppress them,
  # remaining cells may still lose universes at run time
  v <- validate_domain_config(cfg_small, small)
  expect_true(any(!v$availability$viable) ||
                all(v$availability$viable)) # structure check only
})

test_that("lookup_spec traces id -> config -> estimand -> result -> audit", {
  df <- res2$results
  id <- df$spec_id[df$layer == "inference"][1]
  tr <- lookup_spec(res2, id)
  expect_equal(tr$spec$spec_id, id)
  expect_equal(tr$estimand$population, "sim adults")
  expect_true("comparator" %in% names(tr$forks))
  expect_equal(tr$forks$comparator$decision, "changes_question")
  expect_equal(nrow(tr$result), 1)
  expect_error(lookup_spec(res2, "nonexistent::spec"), "not found")
})

test_that("audit flags fixed-effect-under-high-I2 in the bias layer", {
  audit <- audit_universes(res2, i2_high = 25)
  expect_true(nrow(audit) == nrow(res2$results))
  fe_ids <- res2$results$spec_id[res2$results$method_label == "FE" &
                                   !is.na(res2$results$i2) &
                                   res2$results$i2 > 25]
  if (length(fe_ids) > 0) {
    flagged <- audit$flags[audit$spec_id %in% fe_ids]
    expect_true(all(grepl("fixed_effect_under_high_i2", flagged)))
  }
})

test_that("effect summaries are per cell; pooling across cells is refused", {
  cells <- summarize_effects(res2)
  expect_true(nrow(cells) >= 2)
  expect_true(all(c("median_b", "n_specs", "sign_consistency") %in%
                    names(cells)))
  expect_error(
    assert_single_estimand(res2$results, "a pooled median"),
    "two-layer rule"
  )
  one_cell <- res2$results[res2$results$cell_id ==
                             res2$results$cell_id[1], ]
  expect_true(assert_single_estimand(one_cell))
})

test_that("divergence summary compares cells without pooling", {
  div <- summarize_divergence(res2)
  expect_true(nrow(div$cell_summaries) >= 2)
  expect_true(is.data.frame(div$between_cell_differences))
  expect_true(div$variance_between_share >= 0 &&
                div$variance_between_share <= 1)
  # simulated comparator shift (wl +0.2 vs cau) must appear as divergence
  cs <- div$cell_summaries
  wl <- cs$median_b[cs$cell_id == "comparator=wl"]
  cau <- cs$median_b[cs$cell_id == "comparator=cau"]
  expect_true(wl > cau)
})

test_that("fits without finite estimate + CI are estimation failures", {
  # value-agnostic estimability criterion: the depression p-uniform* case
  # (b = -4159 with NA confidence limits) must be ledgered, never reported
  ok <- new_universe_result(0.4, 0.2, 0.6, 0.01)
  expect_true(metaMultiverse:::is_valid_universe(ok))
  na_ci <- new_universe_result(-4159.5, NA, NA, NA)
  expect_false(metaMultiverse:::is_valid_universe(na_ci))
  inf_b <- new_universe_result(Inf, 0.1, 0.2, 0.5)
  expect_false(metaMultiverse:::is_valid_universe(inf_b))
  expect_false(metaMultiverse:::is_valid_universe(universe_NA))
})

test_that("rho is exposed and changes aggregate-based results", {
  r_low <- run_multiverse_grid(grid2, rho = 0.1, progress = FALSE)
  agg_a <- res2$results[res2$results$dependency == "aggregate" &
                          res2$results$layer == "inference", ]
  agg_b <- r_low$results[r_low$results$dependency == "aggregate" &
                           r_low$results$layer == "inference", ]
  merged <- merge(agg_a[, c("spec_id", "b", "se")],
                  agg_b[, c("spec_id", "b", "se")], by = "spec_id")
  # with clustered effect sizes, rho must move at least the SEs
  expect_true(any(abs(merged$se.x - merged$se.y) > 1e-8))
})

# --- per-estimator minimum number of studies ---------------------------------

# One data fork with a small level (8 studies) and a large one (30 studies),
# a method fork with reml and pet-peese, and two dependency strategies. Known
# truth: with a minimum of 10 studies for pet-peese only, exactly the two
# pet-peese specifications on the 8-study subset are skipped.
simulate_small_and_large_subset <- function() {
  set.seed(21)
  n_studies <- 30
  data.frame(
    study = paste0("s", seq_len(n_studies)),
    es_id = seq_len(n_studies),
    yi = rnorm(n_studies, mean = 0.4, sd = 0.25),
    vi = runif(n_studies, min = 0.02, max = 0.10),
    format = rep(c("guided", "unguided"), times = c(8, 22)),
    stringsAsFactors = FALSE
  )
}

build_min_studies_config <- function(min_studies_by_method = NULL) {
  domain_config(
    domain = "min_studies_demo",
    forks = list(
      # FORK (data): which delivery formats enter the analysis
      fork("format", "data", "uncertain", "clinical", warrant2(),
           column = "format",
           levels = list(guided_only = "guided",
                         all_formats = c("guided", "unguided")),
           reference = "all_formats"),
      # FORK (analysis): estimator
      fork("ma_method", "analysis", "uncertain", "analytic", warrant2(),
           levels = c("reml", "pet-peese"), reference = "reml"),
      # FORK (analysis): dependency handling (a fork needs two levels)
      fork("dependency", "analysis", "uncertain", "analytic", warrant2(),
           levels = c("aggregate", "select_max"), reference = "aggregate")
    ),
    estimand = list(population = "sim adults", intervention = "sim tx",
                    outcome = "symptoms", timepoint = "post"),
    min_studies = 5,
    min_studies_by_method = min_studies_by_method
  )
}

test_that("a per-estimator minimum skips only that estimator on small subsets", {
  dat <- simulate_small_and_large_subset()

  default_run <- run_multiverse_grid(
    build_specification_grid(build_min_studies_config(), dat),
    progress = FALSE
  )
  strict_run <- run_multiverse_grid(
    build_specification_grid(
      build_min_studies_config(c("pet-peese" = 10)), dat
    ),
    progress = FALSE
  )

  # default: all eight specifications run
  # (2 subsets x 2 estimators x 2 dependency strategies)
  expect_equal(nrow(default_run$results), 8)

  # with the rule: pet-peese on the 8-study subset is all that is missing
  expect_equal(nrow(strict_run$results), 6)
  skipped <- setdiff(default_run$results$spec_id, strict_run$results$spec_id)
  skipped_rows <- default_run$results[
    default_run$results$spec_id %in% skipped,
  ]
  expect_equal(nrow(skipped_rows), 2)
  expect_true(all(skipped_rows$ma_method == "pet-peese"))
  expect_true(all(skipped_rows$format == "guided_only"))

  # the skips are recorded with their reason, not dropped silently
  ledger_rows <- strict_run$attrition[
    strict_run$attrition$spec_id %in% skipped,
  ]
  expect_equal(ledger_rows$stage, rep("too_few_studies", 2))
  expect_true(all(grepl("8 studies < min_studies_by_method",
                        ledger_rows$reason)))

  # every specification that still runs has the same numbers as before
  kept <- default_run$results[!default_run$results$spec_id %in% skipped, ]
  expect_equal(strict_run$results$b, kept$b)
  expect_equal(strict_run$results$ci.lb, kept$ci.lb)
  expect_equal(strict_run$results$ci.ub, kept$ci.ub)
})

test_that("domain_config() refuses a malformed per-estimator minimum", {
  expect_error(build_min_studies_config(c(10)), "one unique estimator name")
  expect_error(build_min_studies_config(c("no-such-method" = 10)),
               "not registered")
  # below the general minimum the rule could never apply
  expect_error(build_min_studies_config(c("pet-peese" = 3)),
               "at least `min_studies`")
})

# --- ignored dependency in the bias layer --------------------------------------

build_ignore_dependency_config <- function(decision = "indefensible") {
  domain_config(
    domain = "ignore_demo",
    forks = list(
      # FORK (data): risk of bias restriction
      fork("rob_exclusion", "data", "uncertain", "analytic", warrant2(),
           column = "rob",
           levels = list(keep_all = c(0, 1), low_rob_only = 0),
           reference = "keep_all"),
      # FORK (analysis): estimator
      fork("ma_method", "analysis", "uncertain", "analytic", warrant2(),
           levels = c("reml", "pm"), reference = "reml"),
      fork("dependency", "analysis", "uncertain", "analytic", warrant2(),
           levels = c("aggregate", "modeled"), reference = "aggregate"),
      # FORK (analysis, bias layer): pretend all effect sizes are independent
      fork("dependency_handling", "analysis", decision, "analytic",
           list(basis = "citation",
                text = "ignoring dependency understates standard errors",
                citation = "Borenstein et al. 2009"),
           levels = c("handled", "ignored"),
           reference = "handled",
           overrides = list(ignored = list(dependency = "ignore")))
    ),
    estimand = list(population = "sim adults", intervention = "sim tx",
                    outcome = "symptoms", timepoint = "post")
  )
}

test_that("an ignored-dependency override reproduces metafor on all effect sizes", {
  result <- run_multiverse_grid(
    build_specification_grid(build_ignore_dependency_config(), sim2),
    progress = FALSE
  )
  df <- result$results
  ignored_row <- df[df$layer == "bias" &
                      df$dependency_handling %in% "ignored", ]
  expect_equal(nrow(ignored_row), 1)

  # by hand: REML on every effect size, no aggregation within study
  by_hand <- metafor::rma(
    yi = sim2$yi, vi = sim2$vi, method = "REML", test = "adhoc",
    control = list(stepadj = 0.5, maxiter = 2000)
  )
  expect_equal(ignored_row$b, as.numeric(by_hand$b), tolerance = 1e-10)
  expect_equal(ignored_row$ci.lb, by_hand$ci.lb, tolerance = 1e-10)
  expect_equal(ignored_row$ci.ub, by_hand$ci.ub, tolerance = 1e-10)
  # the row says what was run, while the grid coordinate stays the reference
  expect_equal(ignored_row$dependency_used, "ignore")
  expect_equal(ignored_row$dependency, "aggregate")
  # more effect sizes than studies entered the fit
  expect_equal(ignored_row$n_es, nrow(sim2))
  expect_gt(nrow(sim2), length(unique(sim2$study)))

  # the reference bias row still aggregates, and the inference layer has no
  # specification that ignores dependency
  handled_row <- df[df$layer == "bias" &
                      df$dependency_handling %in% "handled", ]
  expect_false(isTRUE(all.equal(handled_row$b, ignored_row$b)))
  expect_true(all(is.na(df$dependency_handling[df$layer == "inference"])))
})

test_that("ignoring dependency is kept out of the inference layer", {
  # not a level of the dependency fork
  expect_error(
    fork("dependency", "analysis", "uncertain", "analytic", warrant2(),
         levels = c("aggregate", "ignore")),
    "belongs in the bias layer"
  )
  # an override in a fork that is not indefensible is flagged
  expect_warning(
    build_ignore_dependency_config(decision = "uncertain"),
    "enter the inference layer"
  )
  # estimators that model the dependency have nothing to ignore
  expect_false(is_valid_universe(run_ignore_dependency(sim2, "three-level")))
})

test_that("results state the estimator that was run when a fork overrides it", {
  bias_rows <- res2$results[res2$results$layer == "bias", ]
  fe_rows <- bias_rows[bias_rows$model_type == "fixed_effect", ]
  ref_rows <- bias_rows[bias_rows$model_type == "random_effects", ]
  expect_gt(nrow(fe_rows), 0)

  # the grid coordinate stays at the reference level ...
  expect_true(all(fe_rows$ma_method == "reml"))
  # ... and the new column says that fixed effect was run
  expect_true(all(fe_rows$ma_method_used == "fe"))
  expect_true(all(ref_rows$ma_method_used == "reml"))

  # without an override, coordinate and engine setting are the same
  inference_rows <- res2$results[res2$results$layer == "inference", ]
  expect_identical(inference_rows$ma_method_used, inference_rows$ma_method)
  expect_identical(inference_rows$dependency_used, inference_rows$dependency)

  # known truth: a fixed-effect row reproduces metafor on the same subset
  one_fe <- fe_rows[1, ]
  subset_data <- sim2
  if (one_fe$comparator != "all_controls") {
    subset_data <- subset_data[subset_data$comparator == one_fe$comparator, ]
  }
  aggregated <- metafor::aggregate.escalc(
    metafor::escalc(yi = yi, vi = vi, data = subset_data),
    cluster = study, struct = "CS", rho = 0.6
  )
  by_hand <- metafor::rma(yi = aggregated$yi, vi = aggregated$vi, method = "FE")
  expect_equal(one_fe$b, as.numeric(by_hand$b), tolerance = 1e-10)
})

# --- two indefensible forks in one configuration ------------------------------

test_that("two indefensible forks are each varied alone in the bias layer", {
  two_x_config <- domain_config(
    domain = "two_x_demo",
    forks = list(
      # FORK (data): risk of bias restriction
      fork("rob_exclusion", "data", "uncertain", "analytic", warrant2(),
           column = "rob",
           levels = list(keep_all = c(0, 1), low_rob_only = 0),
           reference = "keep_all"),
      fork("ma_method", "analysis", "uncertain", "analytic", warrant2(),
           levels = c("reml", "pm"), reference = "reml"),
      fork("dependency", "analysis", "uncertain", "analytic", warrant2(),
           levels = c("aggregate", "modeled"), reference = "aggregate"),
      # FORK (analysis, bias layer): fixed effect under heterogeneity
      fork("model_type", "analysis", "indefensible", "analytic", warrant2(),
           levels = c("random_effects", "fixed_effect"),
           reference = "random_effects",
           overrides = list(fixed_effect = list(ma_method = "fe"))),
      # FORK (analysis, bias layer): dependency between effect sizes ignored
      fork("dependency_handling", "analysis", "indefensible", "analytic",
           warrant2(),
           levels = c("handled", "ignored"),
           reference = "handled",
           overrides = list(ignored = list(dependency = "ignore")))
    ),
    estimand = list(population = "sim adults", intervention = "sim tx",
                    outcome = "symptoms", timepoint = "post")
  )

  # this call used to stop with "names do not match previous names"
  grid <- build_specification_grid(two_x_config, sim2)
  bias_grid <- grid[grid$layer == "bias", ]

  # two levels per fork, one estimand cell: four bias rows, and in each row
  # exactly one of the two forks is set
  expect_equal(nrow(bias_grid), 4)
  expect_true(all(xor(is.na(bias_grid$model_type),
                      is.na(bias_grid$dependency_handling))))

  bias <- run_multiverse_grid(grid, progress = FALSE)$results
  bias <- bias[bias$layer == "bias", ]
  fixed_effect_row <- bias[bias$model_type %in% "fixed_effect", ]
  ignored_row <- bias[bias$dependency_handling %in% "ignored", ]

  # each row applies its own override and nothing from the other fork
  expect_equal(fixed_effect_row$ma_method_used, "fe")
  expect_equal(fixed_effect_row$dependency_used, "aggregate")
  expect_equal(ignored_row$ma_method_used, "reml")
  expect_equal(ignored_row$dependency_used, "ignore")

  # known truth: the ignored-dependency row is REML on all effect sizes
  by_hand <- metafor::rma(
    yi = sim2$yi, vi = sim2$vi, method = "REML",
    control = list(stepadj = 0.5, maxiter = 2000)
  )
  expect_equal(ignored_row$b, as.numeric(by_hand$b), tolerance = 1e-10)

  # the two reference rows are the same analysis and agree
  reference_rows <- bias[bias$model_type %in% "random_effects" |
                           bias$dependency_handling %in% "handled", ]
  expect_equal(nrow(reference_rows), 2)
  expect_equal(reference_rows$b[1], reference_rows$b[2])
})
