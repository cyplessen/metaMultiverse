# Regression tests for the bugs fixed in 0.4.1 (review of 2026-12-01).
# Each test pins one bug on small simulated data where the right answer is
# known, so the bug cannot come back unnoticed.

# Small simulated dataset: 12 studies, two effect sizes each, true effect 0.3.
# Two effect sizes per study make "number of studies" and "number of effect
# sizes" differ, which is what several of the tests below rely on.
simulate_two_per_study <- function(n_studies = 12, seed = 1) {
  set.seed(seed)
  data.frame(
    study = rep(paste0("s", seq_len(n_studies)), each = 2),
    es_id = seq_len(2 * n_studies),
    yi = rnorm(2 * n_studies, mean = 0.3, sd = 0.2),
    vi = runif(2 * n_studies, min = 0.02, max = 0.08),
    grp = rep(c("a", "b"), times = n_studies),
    stringsAsFactors = FALSE
  )
}

# Runs the classic pipeline quietly and returns the multiverse_result.
run_classic_quietly <- function(data, ..., ma_methods, dependencies) {
  utils::capture.output(
    res <- suppressWarnings(suppressMessages({
      setup <- define_factors(check_data_multiverse(data), ...)
      specs <- create_multiverse_specifications(
        setup,
        ma_methods = ma_methods,
        dependencies = dependencies
      )
      run_multiverse_analysis(specs, progress = FALSE)
    }))
  )
  res
}

# --- failed estimations are recorded, not silently dropped -------------------

test_that("a specification without an estimate is counted and listed with its reason", {
  # An estimator that always fails the way the built-in ones do: it reports
  # the problem with message() and returns the all-NA result.
  always_fails <- function(data) {
    safe_call(stop("planted failure"), method_name = "always_fails")
  }
  register_ma_method("always_fails", always_fails, dependencies = "aggregate")
  withr::defer(rm("always_fails", envir = .ma_method_registry))

  res <- run_classic_quietly(
    simulate_two_per_study(),
    Group = "grp|E",
    ma_methods = c("reml", "always_fails"),
    dependencies = "aggregate"
  )

  # 3 subsets (a, b, all) x 2 methods; the 3 failing ones must not count as
  # successful and must each leave a record
  expect_equal(res$n_attempted, 6)
  expect_equal(res$n_no_estimate, 3)
  expect_equal(res$n_successful, 3)
  expect_equal(nrow(res$results), 3)
  expect_true(all(res$results$ma_method == "reml"))

  failure_records <- grep("no estimate", res$multiverse_warnings, value = TRUE)
  expect_length(failure_records, 3)
  expect_true(all(grepl("method=always_fails", failure_records)))
  expect_true(all(grepl("planted failure", failure_records)))
})

# --- study and effect-size counts ---------------------------------------------

test_that("results report studies and effect sizes separately and keep k unchanged", {
  dat <- simulate_two_per_study()
  res <- run_classic_quietly(
    dat,
    Group = "grp|E",
    ma_methods = "reml",
    dependencies = "aggregate"
  )
  all_row <- res$results[grepl("^total_", res$results$wf_1), ]

  # known truth: 12 studies, 24 effect sizes in the full set
  expect_equal(all_row$k_studies, 12)
  expect_equal(all_row$n_es, 24)
  # k keeps its old meaning (effect sizes) so existing scripts are unaffected
  expect_equal(all_row$k, 24)
})

test_that("results have no duplicated multiverse_id column and new columns come last", {
  res <- run_classic_quietly(
    simulate_two_per_study(),
    Group = "grp|E",
    ma_methods = "reml",
    dependencies = "aggregate"
  )
  result_names <- names(res$results)
  expect_false("multiverse_id.1" %in% result_names)
  expect_equal(sum(result_names == "multiverse_id"), 1)
  expect_equal(utils::tail(result_names, 2), c("k_studies", "n_es"))
})

# --- estimates agree with metafor computed by hand ----------------------------

test_that("the full-set REML specification reproduces metafor on aggregated data", {
  dat <- simulate_two_per_study()
  res <- run_classic_quietly(
    dat,
    Group = "grp|E",
    ma_methods = "reml",
    dependencies = "aggregate"
  )
  all_row <- res$results[grepl("^total_", res$results$wf_1), ]

  # by hand: aggregate within study (compound symmetry, rho = 0.5), then REML
  by_hand_data <- metafor::escalc(yi = yi, vi = vi, data = dat)
  by_hand_data <- metafor::aggregate.escalc(
    by_hand_data,
    cluster = study,
    struct = "CS",
    rho = 0.5
  )
  by_hand <- metafor::rma(
    yi = by_hand_data$yi,
    vi = by_hand_data$vi,
    method = "REML",
    test = "adhoc",
    control = list(stepadj = 0.5, maxiter = 2000)
  )

  expect_equal(all_row$b, as.numeric(by_hand$b), tolerance = 1e-10)
  expect_equal(all_row$ci.lb, by_hand$ci.lb, tolerance = 1e-10)
  expect_equal(all_row$ci.ub, by_hand$ci.ub, tolerance = 1e-10)
})

# --- deprecated function runs again --------------------------------------------

test_that("general_multiverse_enhanced() returns the same estimate as general_multiverse()", {
  dat <- simulate_two_per_study()
  dat$wf_1 <- dat$grp
  specifications <- data.frame(
    multiverse_id = "main",
    wf_1 = "a",
    dependency = "aggregate",
    ma_method = "reml",
    stringsAsFactors = FALSE
  )

  current <- general_multiverse(1, dat, specifications, k_smallest_ma = 3)
  deprecated <- suppressWarnings(
    general_multiverse_enhanced(1, dat, specifications, k_smallest_ma = 3)
  )

  expect_equal(deprecated$b, current$b)
  expect_equal(deprecated$ci.lb, current$ci.lb)
  expect_equal(deprecated$ci.ub, current$ci.ub)
})

# --- single-group factors -------------------------------------------------------

test_that("a factor with a single level runs and does not hang", {
  dat <- simulate_two_per_study()
  dat$comparator <- "cau" # only one level in the data

  for (decision in c("E", "U", "N")) {
    res <- run_classic_quietly(
      dat,
      Comparator = paste0("comparator|", decision),
      ma_methods = "reml",
      dependencies = "aggregate"
    )
    # one distinct subset (all studies), so exactly one unique meta-analysis
    expect_equal(nrow(res$results), 1)
    expect_equal(res$results$k_studies, 12)
  }
})

# --- PET-PEESE corrected ---------------------------------------------------------

test_that("pet-peese-corrected notes the truncation and leaves interval and p-value alone", {
  # strong small-study effect: the bias-corrected estimate is negative (-0.033)
  dat <- data.frame(
    yi = c(-0.02, 0.01, 0.25, 0.55, 0.85, 1.10),
    vi = c(0.005, 0.01, 0.05, 0.12, 0.20, 0.30)
  )
  uncorrected <- suppressMessages(fit_pet.peese(dat))
  corrected <- suppressMessages(fit_pet.peese_corrected(dat))

  expect_lt(uncorrected$b, 0)
  expect_equal(corrected$b, 0)
  expect_equal(corrected$ci.lb, uncorrected$ci.lb)
  expect_equal(corrected$ci.ub, uncorrected$ci.ub)
  expect_equal(corrected$pval, uncorrected$pval)
  expect_match(corrected$notes, "truncated to 0")
})

# --- slow default ---------------------------------------------------------------

test_that("the default method set says that bayesmeta is slow", {
  skip_if_not("bayesmeta" %in% list_ma_methods())
  setup <- suppressMessages(
    utils::capture.output(
      factor_setup <- define_factors(
        suppressMessages(check_data_multiverse(simulate_two_per_study())),
        Group = "grp|E"
      )
    )
  )
  # (the warning about methods that do not fit the requested dependency is
  # expected here and not the subject of this test)
  utils::capture.output(
    expect_message(
      suppressWarnings(
        create_multiverse_specifications(factor_setup, dependencies = "aggregate")
      ),
      regexp = "'bayesmeta' is included and is slow"
    )
  )
})

# --- specification curve ---------------------------------------------------------

test_that("default axis limits of the specification curve contain every confidence interval", {
  # all intervals positive: the old rule (min * 1.1) gave a lower limit of
  # 0.22, above the lowest interval at 0.20
  positive <- compute_ci_axis_limits(ci_lb = c(0.20, 0.28), ci_ub = c(0.40, 0.60))
  expect_equal(positive, c(0.18, 0.62))

  # all intervals negative: the old rule cut the highest interval instead
  negative <- compute_ci_axis_limits(ci_lb = c(-0.60, -0.40), ci_ub = c(-0.28, -0.20))
  expect_equal(negative, c(-0.62, -0.18))

  # the plot itself still builds with all-positive results
  results <- data.frame(
    wf_1 = c("a", "b", "total_wf_1"),
    ma_method = "reml",
    dependency = "aggregate",
    b = c(0.30, 0.40, 0.35),
    ci.lb = c(0.20, 0.28, 0.27),
    ci.ub = c(0.40, 0.52, 0.43),
    pval = c(0.001, 0.001, 0.001),
    k = c(10, 12, 22),
    stringsAsFactors = FALSE
  )
  expect_s3_class(plot_spec_curve(results, interactive = FALSE), "ggplot")
})

test_that("the specification curve warns about mixed multiverses and can draw one", {
  results <- data.frame(
    multiverse_id = rep(c("young", "adult"), each = 3),
    wf_1 = rep(c("young", "adult"), each = 3),
    wf_2 = rep(c("x", "y", "total_wf_2"), times = 2),
    ma_method = "reml",
    dependency = "aggregate",
    b = c(0.10, 0.20, 0.15, 0.50, 0.60, 0.55),
    ci.lb = c(0.00, 0.10, 0.05, 0.40, 0.50, 0.45),
    ci.ub = c(0.20, 0.30, 0.25, 0.60, 0.70, 0.65),
    pval = 0.01,
    k = 10,
    stringsAsFactors = FALSE
  )

  expect_warning(
    plot_spec_curve(results, interactive = FALSE),
    regexp = "2 separate multiverses"
  )
  expect_no_warning(
    plot_spec_curve(results, interactive = FALSE, multiverse = "young")
  )
  expect_error(
    plot_spec_curve(results, interactive = FALSE, multiverse = "elderly"),
    regexp = "not present in the results"
  )
})

# --- vibration of effects --------------------------------------------------------

test_that("plot_voe() applies the cutoff to studies when the study count is available", {
  # 8 analyses with many effect sizes (k = 30) but 3 to 11 studies; two of
  # them have fewer than 5 studies
  results <- data.frame(
    b = seq(0.1, 0.8, by = 0.1),
    pval = seq(0.01, 0.08, by = 0.01),
    k = 30,
    k_studies = c(3, 4, 6, 7, 8, 9, 10, 11),
    multiverse_id = "main",
    stringsAsFactors = FALSE
  )

  kept <- plot_voe(results, cutoff = 5, interactive = FALSE)
  expect_equal(nrow(kept$data), 6)

  # without k_studies the old behaviour (cutoff on k) is kept
  kept_legacy <- plot_voe(results[, names(results) != "k_studies"],
                          cutoff = 5, interactive = FALSE)
  expect_equal(nrow(kept_legacy$data), 8)
})
