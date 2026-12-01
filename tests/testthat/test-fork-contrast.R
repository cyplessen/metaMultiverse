# fork_contrast(): paired contrast of one fork level against its reference.
# Simulated data only, with a by-hand check against metafor.

contrast_warrant <- list(basis = "convention-unresolved", text = "test warrant")

contrast_data <- simulate_multiverse_data(n_studies = 36, es_per_study = 1:3,
                                          seed = 11)

contrast_config <- domain_config(
  domain = "contrast_demo",
  forks = list(
    # FORK (data, changes the question): comparator defines the estimand
    fork("comparator", "data", "changes_question", "clinical",
         contrast_warrant, column = "comparator",
         levels = list(wl = "wl", cau = "cau"), reference = "wl"),
    # FORK (data): risk of bias restriction
    fork("rob_exclusion", "data", "uncertain", "analytic", contrast_warrant,
         column = "rob",
         levels = list(keep_all = c(0, 1), low_rob_only = 0),
         reference = "keep_all"),
    # FORK (analysis): estimator
    fork("ma_method", "analysis", "uncertain", "analytic", contrast_warrant,
         levels = c("reml", "pm"), reference = "reml"),
    # FORK (analysis): dependency handling
    fork("dependency", "analysis", "uncertain", "analytic", contrast_warrant,
         levels = c("aggregate", "select_max"), reference = "aggregate"),
    # FORK (analysis, bias layer): fixed effect
    fork("model_type", "analysis", "indefensible", "analytic",
         contrast_warrant,
         levels = c("random_effects", "fixed_effect"),
         reference = "random_effects",
         overrides = list(fixed_effect = list(ma_method = "fe")))
  ),
  estimand = list(population = "sim adults", intervention = "sim tx",
                  outcome = "symptoms", timepoint = "post"),
  min_studies = 3
)

contrast_result <- run_multiverse_grid(
  build_specification_grid(contrast_config, contrast_data),
  progress = FALSE
)

test_that("an estimator contrast pairs specifications on identical trials", {
  contrast <- fork_contrast(contrast_result, fork = "ma_method", level = "pm")
  pairs <- contrast$pairs

  # 2 cells x 2 rob options x 2 dependency options = 8 pairs, none unpaired
  expect_equal(nrow(pairs), 8)
  expect_equal(nrow(contrast$unpaired), 0)
  expect_equal(contrast$reference, "reml")

  # same trials on both sides, and the difference is level minus reference
  expect_equal(pairs$k_level, pairs$k_reference)
  expect_equal(pairs$difference, pairs$b_level - pairs$b_reference)

  # known truth: one pair recomputed by hand with metafor on the same subset
  one_pair <- pairs[pairs$cell_id == "comparator=wl" &
                      pairs$rob_exclusion == "keep_all" &
                      pairs$dependency == "aggregate", ]
  expect_equal(nrow(one_pair), 1)
  subset_data <- contrast_data[contrast_data$comparator == "wl", ]
  aggregated <- metafor::aggregate.escalc(
    metafor::escalc(yi = yi, vi = vi, data = subset_data),
    cluster = study, struct = "CS", rho = 0.6
  )
  fit_by_hand <- function(method) {
    as.numeric(metafor::rma(
      yi = aggregated$yi, vi = aggregated$vi, method = method,
      control = list(stepadj = 0.5, maxiter = 2000)
    )$b)
  }
  expect_equal(one_pair$difference,
               fit_by_hand("PM") - fit_by_hand("REML"),
               tolerance = 1e-8)
})

test_that("pairs never span two estimand cells", {
  contrast <- fork_contrast(contrast_result, fork = "ma_method", level = "pm")
  results <- contrast_result$results
  cell_of <- function(ids) results$cell_id[match(ids, results$spec_id)]

  expect_equal(cell_of(contrast$pairs$spec_id_level),
               cell_of(contrast$pairs$spec_id_reference))
  # one summary row per cell, four pairs each
  expect_equal(sort(contrast$summary$cell_id),
               c("comparator=cau", "comparator=wl"))
  expect_equal(contrast$summary$n_pairs, c(4, 4))

  # the cells argument restricts the contrast
  one_cell <- fork_contrast(contrast_result, "ma_method", "pm",
                            cells = "comparator=wl")
  expect_equal(nrow(one_cell$pairs), 4)
  expect_error(
    fork_contrast(contrast_result, "ma_method", "pm", cells = "no_such_cell"),
    "No inference results in cell"
  )
})

test_that("specifications without a partner are counted, not dropped", {
  # planted truth: remove one pm specification, as if it had not run
  unbalanced <- contrast_result
  removed <- which(unbalanced$results$layer == "inference" &
                     unbalanced$results$ma_method == "pm" &
                     unbalanced$results$cell_id == "comparator=wl")[1]
  unbalanced$results <- unbalanced$results[-removed, ]

  contrast <- fork_contrast(unbalanced, fork = "ma_method", level = "pm")

  expect_equal(nrow(contrast$pairs), 7)
  expect_equal(nrow(contrast$unpaired), 1)
  expect_equal(contrast$unpaired$side, "reference")
  expect_equal(contrast$unpaired$cell_id, "comparator=wl")

  wl_summary <- contrast$summary[contrast$summary$cell_id == "comparator=wl", ]
  expect_equal(wl_summary$n_pairs, 3)
  expect_equal(wl_summary$n_unpaired_reference, 1)
  expect_equal(wl_summary$n_unpaired_level, 0)

  # the summary is the median and range of the pair differences
  wl_differences <- contrast$pairs$difference[
    contrast$pairs$cell_id == "comparator=wl"
  ]
  expect_equal(wl_summary$median_difference, stats::median(wl_differences))
  expect_equal(wl_summary$min_difference, min(wl_differences))
  expect_equal(wl_summary$max_difference, max(wl_differences))
})

test_that("a data fork can be contrasted and reports the studies on each side", {
  contrast <- fork_contrast(contrast_result, fork = "rob_exclusion",
                            level = "low_rob_only")
  expect_equal(nrow(contrast$pairs), 8)
  # the restricted subset cannot hold more studies than the full one
  expect_true(all(contrast$pairs$k_level <= contrast$pairs$k_reference))
  expect_true(any(contrast$pairs$k_level < contrast$pairs$k_reference))
})

test_that("forks that cannot be contrasted are refused with a reason", {
  expect_error(fork_contrast(contrast_result, "comparator", "cau"),
               "changes the question")
  expect_error(fork_contrast(contrast_result, "model_type", "fixed_effect"),
               "bias layer")
  expect_error(fork_contrast(contrast_result, "no_such_fork", "x"),
               "must be the name of one fork")
  expect_error(fork_contrast(contrast_result, "ma_method", "reml"),
               "two different levels")
  expect_error(fork_contrast(contrast_result, "ma_method", "hk-sj"),
               "no inference results at level")
})
