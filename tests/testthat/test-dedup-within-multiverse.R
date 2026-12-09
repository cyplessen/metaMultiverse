# Regression tests: run_multiverse_analysis() removes duplicated
# specifications within each multiverse, never across multiverses.
#
# Before the fix the duplicate key had no multiverse_id. When two multiverses
# selected the same studies, the one later in the grid lost every
# specification it shared with the earlier one, without a warning.

# Simulated data with a known overlap: 24 studies, one effect size each, true
# effect 0.4. Every study of population "a" has control "x", so "population a
# against control x" and "population a against any control" select exactly
# the same studies. Quality is balanced within every population-by-control
# combination, so no subset is too small to analyse.
simulate_overlapping_multiverses <- function(seed = 1) {
  set.seed(seed)
  n_studies <- 24
  data.frame(
    study = paste0("s", seq_len(n_studies)),
    es_id = seq_len(n_studies),
    yi = rnorm(n_studies, mean = 0.4, sd = 0.3),
    vi = runif(n_studies, min = 0.02, max = 0.08),
    wf_1 = rep(c("a", "b"), each = 12),
    wf_2 = c(rep("x", 12), rep(c("x", "y"), each = 6)),
    wf_3 = rep(c("low", "high"), times = 12),
    stringsAsFactors = FALSE
  )
}

# Runs the classic pipeline with population and control as N-type factors
# (each combination of their groups is its own multiverse) and quality as a
# U-type factor that varies within every multiverse.
run_overlap_pipeline <- function(dat, population_groups, control_groups) {
  dat <- suppressMessages(check_data_multiverse(dat))
  utils::capture.output({
    setup <- define_factors(
      dat,
      Population = list("wf_1", decision = "N", groups = population_groups),
      Control = list("wf_2", decision = "N", groups = control_groups),
      Quality = "wf_3|U"
    )
    specs <- create_multiverse_specifications(
      setup,
      ma_methods = c("reml", "fe"),
      dependencies = "aggregate"
    )
  })
  suppressWarnings(
    run_multiverse_analysis(specs, progress = FALSE, verbose = FALSE)
  )
}

test_that("overlapping multiverses each keep their full set of specifications", {
  dat <- simulate_overlapping_multiverses()
  res <- run_overlap_pipeline(
    dat,
    population_groups = list(only_a = "a", everyone = c("a", "b")),
    control_groups = list(only_x = "x", any = c("x", "y"))
  )

  # 4 multiverses, each with 3 quality options (low, high, total) x 2 methods.
  # Before the fix "only_a|any" was missing entirely (18 rows instead of 24),
  # because it selects the same studies as "only_a|only_x".
  per_multiverse <- table(res$results$multiverse_id)
  expect_setequal(
    names(per_multiverse),
    c("only_a|only_x", "everyone|only_x", "only_a|any", "everyone|any")
  )
  expect_true(all(per_multiverse == 6))
  expect_equal(res$n_final, 24)
  expect_equal(nrow(res$results), 24)

  # The two overlapping multiverses hold the same estimates, row for row.
  shared_cols <- c("wf_3", "ma_method", "dependency", "b", "ci.lb", "ci.ub",
                   "k", "set")
  first <- res$results[res$results$multiverse_id == "only_a|only_x", shared_cols]
  second <- res$results[res$results$multiverse_id == "only_a|any", shared_cols]
  expect_equal(first, second, ignore_attr = TRUE)
})

test_that("a multiverse gives the same rows run jointly or on its own", {
  dat <- simulate_overlapping_multiverses()
  joint <- run_overlap_pipeline(
    dat,
    population_groups = list(only_a = "a", everyone = c("a", "b")),
    control_groups = list(only_x = "x", any = c("x", "y"))
  )
  alone <- run_overlap_pipeline(
    dat,
    population_groups = list(only_a = "a"),
    control_groups = list(any = c("x", "y"))
  )

  # row_id numbers the rows of the whole grid, so it differs by construction.
  compare_cols <- setdiff(names(alone$results), "row_id")
  from_joint <- joint$results[joint$results$multiverse_id == "only_a|any",
                              compare_cols]
  expect_equal(from_joint, alone$results[, compare_cols], ignore_attr = TRUE)
})

test_that("duplicates inside one multiverse are still removed", {
  dat <- simulate_overlapping_multiverses()
  dat <- suppressMessages(check_data_multiverse(dat))

  # The custom group "both" and the automatic "total_wf_3" select the same
  # studies, so one of the two is a duplicate within the single multiverse.
  utils::capture.output({
    setup <- define_factors(
      dat,
      Quality = list("wf_3", decision = "U",
                     groups = list(low = "low", both = c("low", "high")))
    )
    specs <- create_multiverse_specifications(
      setup,
      ma_methods = "reml",
      dependencies = "aggregate"
    )
  })
  res <- suppressWarnings(
    run_multiverse_analysis(specs, progress = FALSE, verbose = FALSE)
  )

  expect_equal(nrow(specs$specifications), 3)
  expect_equal(nrow(res$results), 2)
  expect_equal(sum(res$results$full_set), 1)
})
