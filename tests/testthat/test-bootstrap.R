# Study-level bootstrap. The arithmetic of the intervals and of the noise
# correction is tested on hand-made replicates with known answers; the
# resampling itself is tested on a small simulated multiverse.

warrant_b <- function() {
  list(basis = "convention-unresolved", text = "prototype warrant")
}

make_boot_result <- function() {
  dat <- simulate_multiverse_data(n_studies = 40, es_per_study = 1:2,
                                  seed = 21)
  cfg <- domain_config(
    domain = "boot_domain",
    forks = list(
      fork("comparator", "data", "changes_question", "clinical", warrant_b(),
           column = "comparator",
           levels = list(wl = "wl", cau = "cau",
                         all_controls = c("wl", "cau", "other")),
           reference = "all_controls"),
      fork("ma_method", "analysis", "uncertain", "analytic", warrant_b(),
           levels = c("reml", "uwls"), reference = "reml"),
      fork("dependency", "analysis", "uncertain", "analytic", warrant_b(),
           levels = c("aggregate", "select_max"), reference = "aggregate")
    ),
    estimand = list(population = "sim", intervention = "tx",
                    outcome = "y", timepoint = "post")
  )
  run_multiverse_grid(build_specification_grid(cfg, dat), progress = FALSE)
}

res_boot <- make_boot_result()
cell_all <- "comparator=all_controls"

# An mv_boot whose replicates are written by hand instead of rerun.
fake_boot <- function(result, replicate_estimates) {
  ids <- result$results$spec_id[result$results$layer == "inference"]
  colnames(replicate_estimates) <- ids
  structure(
    list(estimates = replicate_estimates,
         survival = colMeans(!is.na(replicate_estimates)),
         n_failed = 0L, n_studies = length(unique(result$data$study)),
         seed = NULL, result = result),
    class = "mv_boot")
}

original_b <- function(result) {
  result$results$b[result$results$layer == "inference"]
}

test_that("a study drawn twice becomes two studies with unique ids", {
  dat <- res_boot$data
  studies <- unique(dat$study)
  drawn <- c(studies[1], studies[1], studies[2])
  boot_data <- resample_studies(dat, drawn)
  expect_equal(length(unique(boot_data$study)), 3)
  expect_equal(nrow(boot_data),
               2 * sum(dat$study == studies[1]) + sum(dat$study == studies[2]))
  expect_false(anyDuplicated(boot_data$es_id) > 0)
})

test_that("rerunning on every study once reproduces the original estimates", {
  dat <- res_boot$data
  same_data <- resample_studies(dat, unique(dat$study))
  config <- attr(res_boot$grid, "config")
  rerun <- run_multiverse_grid(
    build_specification_grid(config, same_data, strict = FALSE),
    progress = FALSE)
  original <- res_boot$results[res_boot$results$layer == "inference", ]
  again <- rerun$results[rerun$results$layer == "inference", ]
  expect_equal(again$b[match(original$spec_id, again$spec_id)], original$b)
})

test_that("bootstrap is reproducible by seed and shaped by the grid", {
  boot_a <- bootstrap_multiverse(res_boot, n_replicates = 4, seed = 11)
  boot_b <- bootstrap_multiverse(res_boot, n_replicates = 4, seed = 11)
  boot_c <- bootstrap_multiverse(res_boot, n_replicates = 4, seed = 12)
  expect_s3_class(boot_a, "mv_boot")
  expect_equal(boot_a$estimates, boot_b$estimates)
  expect_false(isTRUE(all.equal(boot_a$estimates, boot_c$estimates)))
  n_inference <- sum(res_boot$results$layer == "inference")
  expect_equal(dim(boot_a$estimates), c(4, n_inference))
  # replicates are real reruns: they differ from the original estimates
  expect_false(isTRUE(all.equal(unname(boot_a$estimates[1, ]),
                                original_b(res_boot))))
  expect_output(print(boot_a), "replicates: 4")
})

test_that("several cores give the same replicates as one", {
  skip_on_os("windows")
  one <- bootstrap_multiverse(res_boot, n_replicates = 3, seed = 5)
  two <- bootstrap_multiverse(res_boot, n_replicates = 3, seed = 5,
                              cores = 2)
  expect_equal(one$estimates, two$estimates)
})

test_that("boot_interval: bias, correction and both interval types by hand", {
  b <- original_b(res_boot)
  # three replicates: every estimate shifted by -0.1, +0.1 and +0.3
  shifts <- c(-0.1, 0.1, 0.3)
  boot <- fake_boot(res_boot, t(vapply(shifts, function(s) b + s,
                                       numeric(length(b)))))
  cell_mean <- function(result) {
    d <- result$results[result$results$cell_id == cell_all, ]
    c(mean_b = mean(d$b))
  }
  est <- cell_mean(res_boot)[["mean_b"]]

  basic <- boot_interval(boot, cell_mean, level = 0.5, type = "basic")
  expect_equal(basic$estimate, est)
  expect_equal(basic$boot_mean, est + 0.1)
  expect_equal(basic$bias, 0.1)
  expect_equal(basic$corrected, est - 0.1)
  # 25% and 75% quantiles of the shifts are 0 and 0.2
  expect_equal(basic$ci_low, est - 0.2)
  expect_equal(basic$ci_high, est)
  expect_equal(basic$n_valid, 3)

  percentile <- boot_interval(boot, cell_mean, level = 0.5,
                              type = "percentile")
  expect_equal(percentile$ci_low, est)
  expect_equal(percentile$ci_high, est + 0.2)
})

test_that("spread twice as large in the replicates means all of it is noise", {
  b <- original_b(res_boot)
  cells <- res_boot$results$cell_id[res_boot$results$layer == "inference"]
  # stretch every cell's estimates around the cell mean so that the
  # variance doubles in each replicate
  cell_means <- stats::ave(b, cells)
  stretched <- cell_means + sqrt(2) * (b - cell_means)
  boot <- fake_boot(res_boot, rbind(stretched, stretched, stretched))
  out <- boot_specification_sd(boot, cell = cell_all, measure = "paths")
  d <- res_boot$results[res_boot$results$cell_id == cell_all &
                          res_boot$results$layer == "inference", ]
  expect_equal(out$sd_observed, sqrt(mean((d$b - mean(d$b))^2)))
  expect_equal(out$sd_corrected, 0)
  expect_equal(out$noise_share, 1)
})

test_that("replicates with the same spread leave it uncorrected", {
  b <- original_b(res_boot)
  boot <- fake_boot(res_boot, rbind(b + 0.2, b - 0.2, b))
  out <- boot_specification_sd(boot, cell = cell_all, measure = "paths")
  expect_equal(out$sd_corrected, out$sd_observed)
  expect_equal(out$noise_share, 0)
  expect_equal(out$ci_low, out$sd_observed)
  expect_equal(out$ci_high, out$sd_observed)
})

test_that("a specification missing in a replicate is recorded, not fatal", {
  b <- original_b(res_boot)
  with_gap <- rbind(b, b, b)
  with_gap[1, 1] <- NA
  boot <- fake_boot(res_boot, with_gap)
  expect_equal(unname(boot$survival[1]), 2 / 3)
  n_specs <- function(result) c(n = nrow(result$results))
  out <- boot_interval(boot, n_specs, type = "percentile")
  expect_equal(out$n_valid, 3)
  expect_equal(out$boot_mean, length(b) - 1 / 3)
})

test_that("any summary can be bootstrapped, including the between share", {
  boot <- bootstrap_multiverse(res_boot, n_replicates = 6, seed = 3)
  out <- boot_interval(boot, function(r) {
    c(between_share = partition_divergence(r, measure = "options")$between_share)
  })
  expect_equal(out$name, "between_share")
  expect_true(out$n_valid >= 2)
  expect_true(out$ci_low <= out$ci_high)
})

test_that("statistic must return a named numeric vector", {
  boot <- fake_boot(res_boot, rbind(original_b(res_boot),
                                    original_b(res_boot)))
  expect_error(boot_interval(boot, function(r) 1), "named numeric")
})

test_that("bounds cut the interval and the corrected value at the possible range", {
  b <- original_b(res_boot)
  # a statistic that is 0.9 on the original and 0.5, 0.7, 0.9 in replicates:
  # replicate mean 0.7, bias -0.2, corrected 1.1; 50% basic interval
  # 2 * 0.9 - (0.8, 0.6) = (1.0, 1.2)
  boot <- fake_boot(res_boot, rbind(b + 1, b + 2, b + 3))
  share <- function(result) {
    shift <- round(result$results$b[1] - b[1])
    c(share = c(0.9, 0.5, 0.7, 0.9)[shift + 1])
  }
  free <- boot_interval(boot, share, level = 0.5)
  expect_equal(free$corrected, 1.1)
  expect_equal(c(free$ci_low, free$ci_high), c(1.0, 1.2))

  cut <- boot_interval(boot, share, level = 0.5, bounds = c(0, 1))
  expect_equal(cut$corrected, 1)
  expect_equal(c(cut$ci_low, cut$ci_high), c(1, 1))
  expect_equal(cut$estimate, 0.9)

  expect_error(boot_interval(boot, share, bounds = c(1, 0)), "lower one first")
})

test_that("center = 'median' takes the bias from the median replicate", {
  b <- original_b(res_boot)
  # the statistic is 1 on the original and 1, 1, 10 in the replicates:
  # mean 4 (bias 3, corrected -2), median 1 (bias 0, corrected 1)
  boot <- fake_boot(res_boot, rbind(b + 1, b + 1, b + 10))
  shift <- function(result) {
    d <- result$results$b[1] - b[1]
    c(value = if (d == 0) 1 else d)
  }
  by_mean <- boot_interval(boot, shift)
  expect_equal(by_mean$estimate, 1)
  expect_equal(by_mean$boot_mean, 4)
  expect_equal(by_mean$boot_median, 1)
  expect_equal(by_mean$corrected, -2)
  by_median <- boot_interval(boot, shift, center = "median")
  expect_equal(by_median$bias, 0)
  expect_equal(by_median$corrected, 1)
})

test_that("a statistic missing in many replicates triggers a warning", {
  b <- original_b(res_boot)
  boot <- fake_boot(res_boot, rbind(b, b + 1, b + 2, b + 3))
  # fails in the two replicates shifted by 2 and 3
  fragile <- function(result) {
    if (result$results$b[1] - b[1] > 1.5) stop("cell vanished")
    c(value = result$results$b[1])
  }
  expect_warning(out <- boot_interval(boot, fragile), "2 of 4")
  expect_equal(out$n_valid, 2)
  expect_equal(out$n_replicates, 4)
  expect_silent(boot_interval(boot, fragile, min_valid = 0.5))
})
