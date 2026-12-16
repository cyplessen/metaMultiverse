# ABOUTME: Study-level bootstrap of a whole multiverse. Resamples studies,
# ABOUTME: reruns the grid, and turns any summary of the result into an
# ABOUTME: interval and a noise-corrected value.

#' Bootstrap a multiverse by resampling studies
#'
#' Every number computed from a multiverse (a spread, a share, a rank) is
#' computed from one set of studies. This function asks how much those
#' numbers would move with another set: it draws studies with replacement,
#' rebuilds the specification grid on the drawn studies, reruns every
#' specification, and stores the estimates.
#'
#' Studies are resampled, not specifications and not effect sizes.
#' Specifications share studies, so they are not independent pieces of
#' evidence, and effect sizes from one study belong together. Resampling
#' whole studies and rerunning everything keeps both dependencies intact.
#'
#' The whole pipeline is rerun in each replicate, including the validation
#' of the config against the data: eligibility filters, effect-size flags
#' and the minimum number of studies. A specification can therefore be
#' missing in a replicate (too few studies drawn, or the fit failed). That
#' is recorded, not hidden: the estimate is \code{NA} for that replicate and
#' \code{survival} gives the share of replicates in which each
#' specification was estimated.
#'
#' With few studies the bootstrap is unreliable: with under about ten
#' studies in a cell the replicates repeat the same few studies and the
#' intervals are too narrow. Intervals are still returned; judge them by
#' the number of studies and by \code{survival}.
#'
#' @param result An \code{mv_grid_result}. Its config and data are reused.
#' @param n_replicates Number of bootstrap replicates. A few hundred is
#'   enough for a 95\% interval; use more for stable interval endpoints.
#' @param seed Integer seed. The study draws are generated up front from
#'   this seed, so results are the same for any number of \code{cores}.
#' @param cores Number of processes. More than one uses forked processes
#'   and is not available on Windows, where it falls back to one.
#' @param ... Passed to \code{\link{run_multiverse_grid}} (for example
#'   \code{within_study_correlation}). Use the same values as in the
#'   original run.
#' @return An object of class \code{"mv_boot"}: list with \code{estimates}
#'   (matrix, replicates in rows, the original inference specifications in
#'   columns, \code{NA} where a specification was not estimated),
#'   \code{survival} (named numeric), \code{n_failed} (replicates in which
#'   the grid could not be built at all), \code{n_studies}, \code{seed},
#'   and \code{result} (the original result).
#' @examples
#' dat <- simulate_multiverse_data(n_studies = 30, seed = 1)
#' cfg <- domain_config(
#'   domain = "example",
#'   forks = list(
#'     fork("comparator", type = "data", decision = "changes_question",
#'          family = "clinical", column = "comparator",
#'          levels = list(wl = "wl", cau = "cau"),
#'          justification = "Control condition changes the question"),
#'     fork("ma_method", type = "analysis", decision = "uncertain",
#'          family = "analytic", levels = c("reml", "pm"),
#'          justification = "Both estimators are defensible"),
#'     fork("dependency", type = "analysis", decision = "uncertain",
#'          family = "analytic", levels = c("aggregate", "select_max"),
#'          justification = "Both ways to handle dependent effects are defensible")
#'   ),
#'   estimand = list(population = "simulated adults",
#'                   intervention = "simulated treatment",
#'                   outcome = "symptoms", timepoint = "post-treatment")
#' )
#' result <- run_multiverse_grid(build_specification_grid(cfg, dat),
#'                               progress = FALSE)
#' # 5 replicates keep the example fast; use 500 or more in practice
#' boot <- bootstrap_multiverse(result, n_replicates = 5, seed = 1)
#' boot_specification_sd(boot, cell = "comparator=cau")
#' @export
bootstrap_multiverse <- function(result,
                                 n_replicates = 500,
                                 seed = NULL,
                                 cores = 1,
                                 ...) {
  stopifnot(inherits(result, "mv_grid_result"))
  if (!is.numeric(n_replicates) || length(n_replicates) != 1 ||
      n_replicates < 2) {
    stop("`n_replicates` must be a single number of at least 2.",
         call. = FALSE)
  }
  if (cores > 1 && .Platform$OS.type == "windows") {
    message("Forked processes are not available on Windows; using 1 core.")
    cores <- 1
  }

  config <- attr(result$grid, "config")
  data <- result$data
  studies <- unique(data$study)

  spec_ids <- result$results$spec_id[result$results$layer == "inference"]

  # all draws are made here, before any fitting, so that the same seed gives
  # the same replicates whether they run on one core or several
  if (!is.null(seed)) set.seed(seed)
  draws <- lapply(seq_len(n_replicates), function(i) {
    sample(studies, size = length(studies), replace = TRUE)
  })

  run_replicate <- function(drawn_studies) {
    boot_data <- resample_studies(data, drawn_studies)
    # a replicate may lose a fork level entirely; that is a legitimate
    # outcome of the draw, so validation is not strict here and a replicate
    # whose grid cannot be built is counted as failed, not fatal
    rerun <- tryCatch({
      grid <- suppressWarnings(suppressMessages(
        build_specification_grid(config, boot_data, strict = FALSE)))
      suppressWarnings(suppressMessages(
        run_multiverse_grid(grid, progress = FALSE, ...)))
    }, error = function(e) NULL)

    b <- stats::setNames(rep(NA_real_, length(spec_ids)), spec_ids)
    if (is.null(rerun) || is.null(rerun$results)) {
      return(list(b = b, failed = TRUE))
    }
    found <- rerun$results[rerun$results$layer == "inference", , drop = FALSE]
    matched <- intersect(spec_ids, found$spec_id)
    b[matched] <- found$b[match(matched, found$spec_id)]
    list(b = b, failed = FALSE)
  }

  replicates <- if (cores > 1) {
    parallel::mclapply(draws, run_replicate, mc.cores = cores)
  } else {
    lapply(draws, run_replicate)
  }

  estimates <- do.call(rbind, lapply(replicates, `[[`, "b"))
  colnames(estimates) <- spec_ids

  structure(
    list(
      estimates = estimates,
      survival = colMeans(!is.na(estimates)),
      n_failed = sum(vapply(replicates, `[[`, logical(1), "failed")),
      n_studies = length(studies),
      seed = seed,
      result = result
    ),
    class = "mv_boot"
  )
}

# Build the data set for one draw. A study drawn twice must count as two
# studies, otherwise the dependency handling would merge the copies into
# one cluster; so every copy gets its own study id and effect-size ids.
resample_studies <- function(data, drawn_studies) {
  copy_number <- stats::ave(seq_along(drawn_studies), drawn_studies,
                            FUN = seq_along)
  pieces <- lapply(seq_along(drawn_studies), function(i) {
    rows <- data[data$study == drawn_studies[i], , drop = FALSE]
    if (copy_number[i] > 1) {
      rows$study <- paste0(rows$study, "__copy", copy_number[i])
    }
    rows
  })
  boot_data <- do.call(rbind, pieces)
  rownames(boot_data) <- NULL
  if ("es_id" %in% names(boot_data)) {
    # effect-size ids must stay unique across copies
    boot_data$es_id <- if (is.numeric(boot_data$es_id)) {
      seq_len(nrow(boot_data))
    } else {
      make.unique(as.character(boot_data$es_id), sep = "__copy")
    }
  }
  boot_data
}

#' @export
print.mv_boot <- function(x, ...) {
  cat("<multiverse bootstrap> ",
      attr(x$result$grid, "config")$domain, "\n", sep = "")
  cat("  replicates: ", nrow(x$estimates),
      " (", x$n_failed, " could not be built)\n", sep = "")
  cat("  studies resampled: ", x$n_studies, "\n", sep = "")
  cat("  specifications: ", ncol(x$estimates),
      "; estimated in ", round(100 * min(x$survival)), "% to ",
      round(100 * max(x$survival)), "% of replicates\n", sep = "")
  invisible(x)
}

# The original result with the estimates of one replicate put in, and the
# specifications that were not estimated in that replicate removed. This
# lets every existing summary function run on a replicate unchanged.
replicate_result <- function(boot, i) {
  result <- boot$result
  b <- boot$estimates[i, ]
  keep_ids <- names(b)[!is.na(b)]
  rows <- result$results
  inference <- rows[rows$layer == "inference" & rows$spec_id %in% keep_ids, ,
                    drop = FALSE]
  inference$b <- unname(b[inference$spec_id])
  # only the point estimate is replaced; standard errors and intervals of a
  # replicate are not stored, so they are blanked rather than left stale
  for (column in intersect(c("se", "ci.lb", "ci.ub", "pval"),
                           names(inference))) {
    inference[[column]] <- NA_real_
  }
  result$results <- inference
  result
}

#' Interval and bias-corrected value for any summary of a multiverse
#'
#' Applies \code{statistic} to the original result and to every bootstrap
#' replicate, and summarizes the replicate values.
#'
#' Two things are reported beyond the plain estimate. The bias-corrected
#' value is \code{2 * estimate - mean(replicates)}. The interval is the
#' basic bootstrap interval, \code{2 * estimate} minus the upper and lower
#' replicate quantiles. Both rest on the same idea: the replicates differ
#' from the estimate the way the estimate differs from the truth. This
#' matters for measures of spread. Sampling noise makes specifications
#' disagree more than they truly do, so an observed spread is too large,
#' and the spread in the replicates is larger again by about the same
#' amount. A percentile interval would sit around the doubly inflated
#' value; the basic interval sits around the corrected one.
#'
#' The alternative, the percentile interval, is available with
#' \code{type = "percentile"} and is the better choice for statistics that
#' are not inflated by noise, such as a weighted mean.
#'
#' @param boot An \code{mv_boot} from \code{\link{bootstrap_multiverse}}.
#' @param statistic Function taking an \code{mv_grid_result} and returning a
#'   named numeric vector. A replicate in which it throws an error (for
#'   example because a cell vanished) contributes \code{NA}.
#' @param level Confidence level.
#' @param type \code{"basic"} or \code{"percentile"}.
#' @return Data frame with one row per element of the statistic: name,
#'   estimate, boot_mean, bias, corrected, ci_low, ci_high, n_valid (number
#'   of replicates in which the statistic could be computed).
#' @examples
#' dat <- simulate_multiverse_data(n_studies = 30, seed = 1)
#' cfg <- domain_config(
#'   domain = "example",
#'   forks = list(
#'     fork("comparator", type = "data", decision = "changes_question",
#'          family = "clinical", column = "comparator",
#'          levels = list(wl = "wl", cau = "cau"),
#'          justification = "Control condition changes the question"),
#'     fork("ma_method", type = "analysis", decision = "uncertain",
#'          family = "analytic", levels = c("reml", "pm"),
#'          justification = "Both estimators are defensible"),
#'     fork("dependency", type = "analysis", decision = "uncertain",
#'          family = "analytic", levels = c("aggregate", "select_max"),
#'          justification = "Both ways to handle dependent effects are defensible")
#'   ),
#'   estimand = list(population = "simulated adults",
#'                   intervention = "simulated treatment",
#'                   outcome = "symptoms", timepoint = "post-treatment")
#' )
#' result <- run_multiverse_grid(build_specification_grid(cfg, dat),
#'                               progress = FALSE)
#' # 5 replicates keep the example fast; use 500 or more in practice
#' boot <- bootstrap_multiverse(result, n_replicates = 5, seed = 1)
#' boot_interval(boot, function(r) {
#'   c(between_share = partition_divergence(r)$between_share)
#' })
#' @export
boot_interval <- function(boot, statistic, level = 0.95,
                          type = c("basic", "percentile")) {
  stopifnot(inherits(boot, "mv_boot"), is.function(statistic))
  type <- match.arg(type)

  estimate <- statistic(boot$result)
  if (!is.numeric(estimate) || is.null(names(estimate))) {
    stop("`statistic` must return a named numeric vector.", call. = FALSE)
  }

  n_replicates <- nrow(boot$estimates)
  values <- matrix(NA_real_, nrow = n_replicates, ncol = length(estimate),
                   dimnames = list(NULL, names(estimate)))
  for (i in seq_len(n_replicates)) {
    value <- tryCatch(
      suppressWarnings(statistic(replicate_result(boot, i))),
      error = function(e) NULL)
    if (is.null(value)) next
    shared <- intersect(names(estimate), names(value))
    values[i, shared] <- value[shared]
  }

  alpha <- 1 - level
  rows <- lapply(names(estimate), function(nm) {
    v <- values[, nm]
    v <- v[!is.na(v)]
    if (length(v) < 2) {
      return(data.frame(name = nm, estimate = estimate[[nm]],
                        boot_mean = NA_real_, bias = NA_real_,
                        corrected = NA_real_, ci_low = NA_real_,
                        ci_high = NA_real_, n_valid = length(v),
                        stringsAsFactors = FALSE))
    }
    q <- stats::quantile(v, c(alpha / 2, 1 - alpha / 2), names = FALSE)
    bias <- mean(v) - estimate[[nm]]
    interval <- if (type == "basic") {
      c(2 * estimate[[nm]] - q[2], 2 * estimate[[nm]] - q[1])
    } else {
      q
    }
    data.frame(name = nm, estimate = estimate[[nm]],
               boot_mean = mean(v), bias = bias,
               corrected = estimate[[nm]] - bias,
               ci_low = interval[1], ci_high = interval[2],
               n_valid = length(v), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Noise-corrected spread of estimates within a cell, with interval
#'
#' The headline fragility number: how far defensible analyses of one
#' clinical question disagree, as a standard deviation in effect-size
#' units, after removing the part of the disagreement that sampling noise
#' alone would produce.
#'
#' The correction and the interval are computed on the variance, where the
#' noise adds up, and then converted to a standard deviation. A corrected
#' variance below zero means the observed disagreement is no larger than
#' noise would produce; it is reported as zero.
#'
#' @param boot An \code{mv_boot}.
#' @param cell Estimand cell id (required when the result has several).
#' @param measure Passed to \code{\link{spec_weights}}.
#' @param level Confidence level.
#' @return One-row data frame: cell_id, sd_observed, sd_corrected, ci_low,
#'   ci_high, noise_share (share of the observed variance attributed to
#'   sampling noise, capped at 1), n_valid.
#' @examples
#' dat <- simulate_multiverse_data(n_studies = 30, seed = 1)
#' cfg <- domain_config(
#'   domain = "example",
#'   forks = list(
#'     fork("comparator", type = "data", decision = "changes_question",
#'          family = "clinical", column = "comparator",
#'          levels = list(wl = "wl", cau = "cau"),
#'          justification = "Control condition changes the question"),
#'     fork("ma_method", type = "analysis", decision = "uncertain",
#'          family = "analytic", levels = c("reml", "pm"),
#'          justification = "Both estimators are defensible"),
#'     fork("dependency", type = "analysis", decision = "uncertain",
#'          family = "analytic", levels = c("aggregate", "select_max"),
#'          justification = "Both ways to handle dependent effects are defensible")
#'   ),
#'   estimand = list(population = "simulated adults",
#'                   intervention = "simulated treatment",
#'                   outcome = "symptoms", timepoint = "post-treatment")
#' )
#' result <- run_multiverse_grid(build_specification_grid(cfg, dat),
#'                               progress = FALSE)
#' # 5 replicates keep the example fast; use 500 or more in practice
#' boot <- bootstrap_multiverse(result, n_replicates = 5, seed = 1)
#' boot_specification_sd(boot, cell = "comparator=cau")
#' @export
boot_specification_sd <- function(boot, cell = NULL,
                                  measure = c("declared", "options", "paths"),
                                  level = 0.95) {
  stopifnot(inherits(boot, "mv_boot"))
  measure <- match.arg(measure)

  cell_variance <- function(result) {
    weighted <- spec_weights(result, measure = measure, cell = cell)
    assert_single_estimand(weighted, what = "a specification spread")
    c(variance = weighted_variance(weighted$b, weighted$weight))
  }
  interval <- boot_interval(boot, cell_variance, level = level,
                            type = "basic")

  floor_sqrt <- function(v) sqrt(max(v, 0))
  observed <- interval$estimate
  noise_share <- if (observed > 0) {
    min(max(interval$bias / observed, 0), 1)
  } else {
    NA_real_
  }
  weighted <- spec_weights(boot$result, measure = measure, cell = cell)
  data.frame(
    cell_id = weighted$cell_id[1],
    sd_observed = sqrt(observed),
    sd_corrected = floor_sqrt(interval$corrected),
    ci_low = floor_sqrt(interval$ci_low),
    ci_high = floor_sqrt(interval$ci_high),
    noise_share = noise_share,
    n_valid = interval$n_valid,
    stringsAsFactors = FALSE
  )
}
