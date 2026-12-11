# ABOUTME: Manuscript-ready tables for the fork pipeline: table_effects()
# ABOUTME: formats summarize_effects(), table_attribution() formats
# ABOUTME: attribute_variance(). Both return plain data frames of text.

#' Manuscript table of effect summaries per estimand cell
#'
#' Formats \code{\link{summarize_effects}} for a manuscript: one row per
#' estimand cell with readable cell labels, the number of specifications, the
#' number of studies they include, the median effect, the 10th to 90th
#' percentile and the range. Numbers are rounded and written as text, so the
#' table can go straight into \code{knitr::kable()} or \code{write.csv()}.
#'
#' Why this exists: \code{summarize_effects()} returns the numbers for
#' further computation (full precision, code keys, one column per quantile).
#' Every paper script rebuilt the same printed table from it by hand.
#'
#' Fork: the spread could also be reported as an interquartile range. The
#' 10th to 90th percentile is used because \code{summarize_effects()} and the
#' grid report use it, so the table matches the other output of the package.
#'
#' @param result An \code{mv_grid_result}.
#' @param cells Optional character vector of cell ids to restrict to.
#' @param measure Passed to \code{\link{summarize_effects}}. Default
#'   \code{"paths"}: every specification counts once.
#' @param cell_labels Optional named character vector with the label of each
#'   estimand cell, as in \code{\link{plot_grid_spec_curve}}. Rows follow the
#'   order of this vector; cells without a label follow.
#' @param digits Decimal places for effect sizes. Default 2.
#' @param effect_label Symbol of the effect size in the column header.
#'   Default \code{"g"}.
#' @param cell_header Header of the first column. Default
#'   \code{"Estimand cell"}; name the clinical question instead where the
#'   cells differ in one decision only, for example \code{"Comparator"}.
#' @return Data frame of character columns, one row per estimand cell: the
#'   cell label, \code{Specifications}, \code{Studies per specification}
#'   (smallest to largest), \code{Median <effect>},
#'   \code{10th to 90th percentile} and \code{Range}.
#' @examples
#' \donttest{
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
#' table_effects(result,
#'               cell_labels = c(wl = "Waitlist", cau = "Care as usual"),
#'               cell_header = "Comparator")
#' }
#' @export
table_effects <- function(result, cells = NULL,
                          measure = c("paths", "declared", "options"),
                          cell_labels = NULL, digits = 2,
                          effect_label = "g",
                          cell_header = "Estimand cell") {
  stopifnot(inherits(result, "mv_grid_result"))
  measure <- match.arg(measure)
  effects <- summarize_effects(result, cells = cells, measure = measure)

  # rows in the order the analyst listed the cells, as in the figures
  cell_order <- order_cells(effects$cell_id, cell_labels)
  effects <- effects[match(cell_order, effects$cell_id), , drop = FALSE]

  # summarize_effects() does not carry the study counts, so they are taken
  # from the same specifications it summarised
  inference <- result$results[result$results$layer == "inference", ,
                              drop = FALSE]
  study_column <- .plot_study_count_column(inference)
  studies <- vapply(effects$cell_id, function(cell_id) {
    format_count_range(inference[[study_column]][inference$cell_id == cell_id])
  }, character(1))

  out <- data.frame(
    cell = label_cells(effects$cell_id, cell_labels),
    specifications = as.character(effects$n_specs),
    studies = studies,
    median = format_number(effects$median_b, digits),
    percentiles = format_number_range(effects$q10, effects$q90, digits),
    range = format_number_range(effects$min_b, effects$max_b, digits),
    stringsAsFactors = FALSE
  )
  names(out) <- c(cell_header, "Specifications", "Studies per specification",
                  paste("Median", effect_label), "10th to 90th percentile",
                  "Range")
  rownames(out) <- NULL
  out
}

#' Manuscript table of the variance attribution per estimand cell
#'
#' Runs \code{\link{attribute_variance}} in each estimand cell and formats
#' the result for a manuscript: one row per cell and decision, with the
#' spread the decision produces on its own, the spread including its
#' interactions (both in effect-size units), and its Shapley share of the
#' variance between specifications in percent.
#'
#' Warnings of \code{attribute_variance()} (decisions that cannot be told
#' apart) are passed on, not hidden: they say how far the shares can be
#' trusted and belong in the table note.
#'
#' Fork: the table could show first-order or total shares instead of Shapley
#' shares. Shapley shares are shown because they are the only ones that add
#' up to 100\% within a cell when not every combination of options exists.
#'
#' @param result An \code{mv_grid_result}.
#' @param cells Optional character vector of cell ids. Default: every cell
#'   of the inference layer.
#' @param measure,combine,fork_order Passed to
#'   \code{\link{attribute_variance}}.
#' @param cell_labels Optional named character vector with the label of each
#'   estimand cell, as in \code{\link{plot_grid_spec_curve}}. Rows follow the
#'   order of this vector; cells without a label follow.
#' @param fork_labels Optional named character vector with the label of each
#'   decision (\code{c(ma_method = "Estimator")}), including names created
#'   by \code{combine}. Forks the package defines have a wording
#'   (\code{ma_method} is shown as "Estimator"); other decisions without a
#'   label are shown with underscores replaced by spaces.
#' @param digits Decimal places for the spread. Default 2. Shares are whole
#'   percentages.
#' @param effect_label Symbol of the effect size in the column headers.
#'   Default \code{"g"}.
#' @param cell_header Header of the first column. Default
#'   \code{"Estimand cell"}.
#' @return Data frame of character columns, one row per cell and decision:
#'   the cell label, \code{Decision}, \code{Options},
#'   \code{SD alone (<effect>)}, \code{SD with interactions (<effect>)} and
#'   \code{Share of variance (\%)}.
#' @examples
#' \donttest{
#' dat <- simulate_multiverse_data(n_studies = 40, seed = 1)
#' cfg <- domain_config(
#'   domain = "example",
#'   forks = list(
#'     fork("comparator", type = "data", decision = "changes_question",
#'          family = "clinical", column = "comparator",
#'          levels = list(wl = "wl", cau = "cau"),
#'          justification = "Control condition changes the question"),
#'     fork("rob_exclusion", type = "data", decision = "uncertain",
#'          family = "analytic", column = "rob",
#'          levels = list(keep_all = c(0, 1), low_rob_only = 0),
#'          justification = "Both study sets are defensible"),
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
#' table_attribution(result,
#'                   fork_labels = c(rob_exclusion = "Risk of bias",
#'                                   ma_method = "Estimator"))
#' }
#' @export
table_attribution <- function(result, cells = NULL,
                              measure = c("declared", "options", "paths"),
                              combine = NULL, fork_order = NULL,
                              cell_labels = NULL, fork_labels = NULL,
                              digits = 2, effect_label = "g",
                              cell_header = "Estimand cell") {
  stopifnot(inherits(result, "mv_grid_result"))
  measure <- match.arg(measure)
  check_named_labels(fork_labels, "fork_labels")

  inference <- result$results[result$results$layer == "inference", ,
                              drop = FALSE]
  if (is.null(cells)) {
    cells <- unique(inference$cell_id)
  }
  cells <- order_cells(cells, cell_labels)

  # one attribution per cell: variance is never attributed across clinical
  # questions, so the table is a stack of per-cell results
  rows <- lapply(cells, function(cell_id) {
    attribution <- attribute_variance(result, cell = cell_id,
                                      measure = measure, combine = combine,
                                      fork_order = fork_order)
    data.frame(
      cell = label_cells(cell_id, cell_labels),
      decision = label_options(attribution$fork, fork_labels),
      options = as.character(attribution$n_options),
      sd_alone = format_number(attribution$sd_first, digits),
      sd_with_interactions = format_number(attribution$sd_total, digits),
      share = format_number(100 * attribution$share_shapley, 0),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  names(out) <- c(cell_header, "Decision", "Options",
                  sprintf("SD alone (%s)", effect_label),
                  sprintf("SD with interactions (%s)", effect_label),
                  "Share of variance (%)")
  rownames(out) <- NULL
  out
}

#' Round a number to text for a table
#'
#' Fixed number of decimals, and no "-0.00": a value that rounds to zero is
#' printed as zero without a sign. Missing values stay \code{NA}.
#'
#' @param x Numeric vector.
#' @param digits Decimal places.
#' @return Character vector.
#' @examples
#' metaMultiverse:::format_number(c(0.456, -0.001, NA), digits = 2)
#' @keywords internal
format_number <- function(x, digits = 2) {
  # adding 0 turns the negative zero that round() can return into plain zero
  rounded <- round(x, digits) + 0
  out <- formatC(rounded, format = "f", digits = digits)
  out[is.na(x)] <- NA_character_
  out
}

# "0.21 to 0.48": the word "to" instead of a dash, which next to a negative
# number reads as a second minus sign
format_number_range <- function(lower, upper, digits = 2) {
  paste(format_number(lower, digits), "to", format_number(upper, digits))
}

# Smallest to largest count; a single number when all counts are equal
format_count_range <- function(counts) {
  smallest <- min(counts)
  largest <- max(counts)
  if (smallest == largest) {
    return(as.character(smallest))
  }
  paste(smallest, "to", largest)
}
