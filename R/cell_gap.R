# ABOUTME: Gap between two clinical questions (estimand cells) in effect-size
# ABOUTME: units, next to the spread of analyses inside each, with an optional
# ABOUTME: study-level bootstrap interval.

#' Gap between two clinical questions, in effect-size units
#'
#' Answers "how far apart are the answers to these two questions?" for two
#' named estimand cells, for example waitlist against care as usual. The
#' gap is the difference between the two cell means. It is reported next to
#' the spread of analyses inside each cell, so the two can be read side by
#' side: how far the answer moves when the question changes, and how far it
#' moves when only the analysis changes.
#'
#' This exists because a single between-question share for a whole domain
#' depends on which cells are compared (see
#' \code{\link{partition_divergence}}). A gap between two named cells does
#' not: it needs no choice beyond the two cells themselves.
#'
#' The two cells must not share studies. A cell such as "any control"
#' contains the waitlist studies, so the gap between those two would
#' compare a set of studies partly with itself; such pairs are refused.
#'
#' A gap between small cells can be chance. Pass an \code{mv_boot} from
#' \code{\link{bootstrap_multiverse}} to get an interval: the gap is then
#' recomputed in every bootstrap replicate. The percentile interval is
#' used, because a difference of means is not inflated by sampling noise
#' the way a spread is (see \code{\link{boot_interval}}).
#'
#' @param result An \code{mv_grid_result}, or an \code{mv_boot} built from
#'   one. With an \code{mv_boot} the output gains an interval.
#' @param cell_a,cell_b Ids of the two estimand cells. The gap is the mean
#'   of \code{cell_a} minus the mean of \code{cell_b}.
#' @param measure Passed to \code{\link{spec_weights}} for the weights of
#'   the specifications inside each cell.
#' @param level Confidence level of the bootstrap interval.
#' @return One-row data frame: cell_a, cell_b, mean_a, mean_b, gap,
#'   sd_within_a, sd_within_b (spread of analyses inside each cell),
#'   n_specs_a, n_specs_b, measure. With an \code{mv_boot} also ci_low,
#'   ci_high and n_valid (replicates in which both cells were estimated).
#' @seealso \code{\link{partition_divergence}},
#'   \code{\link{boot_specification_sd}}
#' @examples
#' \dontrun{
#' cell_gap(result, "comparator=wl", "comparator=cau")
#'
#' boot <- bootstrap_multiverse(result, n_replicates = 500, seed = 1)
#' cell_gap(boot, "comparator=wl", "comparator=cau")
#' }
#' @export
cell_gap <- function(result,
                     cell_a,
                     cell_b,
                     measure = c("declared", "options", "paths"),
                     level = 0.95) {
  measure <- match.arg(measure)

  # an mv_boot carries the original result; the gap itself always comes
  # from that original, the replicates only supply the interval
  boot <- NULL
  if (inherits(result, "mv_boot")) {
    boot <- result
    result <- boot$result
  }
  stopifnot(inherits(result, "mv_grid_result"))

  check_gap_cells(result, cell_a, cell_b)

  summary_a <- summarize_gap_cell(result, cell_a, measure)
  summary_b <- summarize_gap_cell(result, cell_b, measure)

  out <- data.frame(
    cell_a = cell_a,
    cell_b = cell_b,
    mean_a = summary_a$mean,
    mean_b = summary_b$mean,
    gap = summary_a$mean - summary_b$mean,
    sd_within_a = summary_a$sd_within,
    sd_within_b = summary_b$sd_within,
    n_specs_a = summary_a$n_specs,
    n_specs_b = summary_b$n_specs,
    measure = measure,
    stringsAsFactors = FALSE
  )
  if (is.null(boot)) return(out)

  gap_in <- function(replicate) {
    mean_a <- summarize_gap_cell(replicate, cell_a, measure)$mean
    mean_b <- summarize_gap_cell(replicate, cell_b, measure)$mean
    c(gap = mean_a - mean_b)
  }
  interval <- boot_interval(boot, gap_in, level = level, type = "percentile")
  out$ci_low <- interval$ci_low
  out$ci_high <- interval$ci_high
  out$n_valid <- interval$n_valid
  out
}

# Stop with a message that says what to do when the two cells cannot be
# compared: not two distinct ids, not in the result, or sharing studies.
check_gap_cells <- function(result, cell_a, cell_b) {
  is_one_id <- function(x) is.character(x) && length(x) == 1 && !is.na(x)
  if (!is_one_id(cell_a) || !is_one_id(cell_b)) {
    stop("`cell_a` and `cell_b` must each be one cell id.", call. = FALSE)
  }
  if (identical(cell_a, cell_b)) {
    stop("`cell_a` and `cell_b` are the same cell; a gap needs two ",
         "different questions.", call. = FALSE)
  }

  rows <- result$results
  available <- unique(rows$cell_id[rows$layer == "inference"])
  unknown <- setdiff(c(cell_a, cell_b), available)
  if (length(unknown) > 0) {
    stop("No converged specifications for: ",
         paste(unknown, collapse = ", "),
         ". Cells in this result: ", paste(available, collapse = ", "),
         call. = FALSE)
  }

  overlapping <- overlapping_cell_pairs(result, c(cell_a, cell_b))
  if (nrow(overlapping) > 0) {
    stop("These cells share studies, so their means are not separate ",
         "answers: ", cell_a, " / ", cell_b,
         ". Choose two cells that do not contain the same studies.",
         call. = FALSE)
  }
  invisible(TRUE)
}

# Weighted mean and spread of the estimates inside one cell.
summarize_gap_cell <- function(result, cell, measure) {
  weighted <- spec_weights(result, measure = measure, cell = cell)
  list(
    mean = sum(weighted$weight * weighted$b),
    sd_within = sqrt(weighted_variance(weighted$b, weighted$weight)),
    n_specs = nrow(weighted)
  )
}
