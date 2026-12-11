# ABOUTME: Visualization for grid results: two-layer (p-box style) plot
# ABOUTME: separating possibilistic spec-variation from probabilistic
# ABOUTME: estimation uncertainty, and a per-cell specification curve.

#' Compact display form of a cell id
#'
#' Strips the fork-name prefixes from a cell id so facet strips stay
#' readable: \code{"comparator=wl|intervention_type=cbt"} becomes
#' \code{"wl / cbt"}.
#'
#' @param x Character vector of cell ids.
#' @return Character vector of shortened labels.
#' @export
shorten_cell_label <- function(x) {
  x <- gsub("[a-z_]+=", "", x)
  gsub("\\|", " / ", x)
}

#' Two-layer uncertainty plot (p-box style)
#'
#' Milliways-style display keeping the two uncertainty layers visually
#' distinct: the step ECDF of point estimates shows possibilistic
#' specification variation; the shaded envelope between the ECDFs of the
#' lower and upper confidence limits shows probabilistic estimation
#' uncertainty. Frequencies on the y axis are descriptive shares of
#' specifications, not probabilities of correctness.
#'
#' The figure is styled for print (\code{\link{theme_multiverse}}): no title
#' by default, because journals set the figure title in the caption.
#'
#' @param result An \code{mv_grid_result}.
#' @param cell Estimand cell id (one cell: effect displays never pool
#'   estimand cells).
#' @param title Optional title. Default \code{NULL}: no title.
#' @param effect_label Name of the effect size on the x axis. Default
#'   \code{"Hedges' g"}.
#' @param show_key Logical. Name the line and the band in a legend below the
#'   panel (default \code{TRUE}). Set to \code{FALSE} when the caption
#'   explains them.
#' @return A ggplot object.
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
#' plot_two_layer(result, "comparator=wl")
#' }
#' @export
plot_two_layer <- function(result, cell, title = NULL,
                           effect_label = "Hedges' g", show_key = TRUE) {
  df <- cell_slice(result, cell)
  ord_b <- sort(df$b)
  ord_lb <- sort(df$ci.lb)
  ord_ub <- sort(df$ci.ub)
  p <- seq_along(ord_b) / length(ord_b)
  band <- data.frame(
    x_lb = ord_lb, x_ub = ord_ub, p = p
  )
  est <- data.frame(x = ord_b, p = p)
  band_colour <- fork_option_colours(1)

  # Line and band are named in a legend below the panel. Up to 0.4.3 the
  # explanation was a subtitle, which was cut off at ordinary figure widths.
  # The legend entries are made by mapping constant labels to colour and fill.
  line_name <- "Point estimates"
  band_name <- "95% confidence limits"
  plot <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(
      data = band,
      ggplot2::aes(xmin = .data$x_lb, xmax = .data$x_ub, y = .data$p,
                   fill = band_name),
      alpha = 0.3, orientation = "y"
    ) +
    ggplot2::geom_step(
      data = est, ggplot2::aes(x = .data$x, y = .data$p, colour = line_name),
      linewidth = 0.9
    ) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed",
                        color = "grey50") +
    ggplot2::scale_colour_manual(values = stats::setNames("black", line_name),
                                 name = NULL) +
    ggplot2::scale_fill_manual(values = stats::setNames(band_colour, band_name),
                               name = NULL) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(),
                                limits = c(0, 1),
                                expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::labs(
      title = title,
      x = sprintf("Pooled effect (%s)", effect_label),
      y = "Cumulative share of specifications"
    ) +
    theme_multiverse() +
    # the x axis carries the effect size here, so vertical gridlines help
    # reading values off the curve
    ggplot2::theme(panel.grid.major.x = ggplot2::element_line(colour = "grey92"))

  if (!isTRUE(show_key)) {
    plot <- plot + ggplot2::theme(legend.position = "none")
  }
  plot
}

#' Specification curve per estimand cell
#'
#' Classic magnitude-ordered specification curve, faceted by estimand cell
#' so effect displays never mix estimands. Inference layer only.
#'
#' The figure is styled for print (\code{\link{theme_multiverse}}): no title
#' by default, because journals set the figure title in the caption;
#' colour-blind safe colours; points and intervals that stay visible at
#' column width; and readable labels instead of the keys used in the code.
#' Estimators, dependency strategies and the built-in forks have a wording
#' (\code{reml} is shown as "REML"). Other keys are shown with underscores
#' replaced by spaces (\code{all_controls} becomes "All controls"); pass
#' \code{cell_labels} and \code{color_labels} for full wording.
#'
#' @param result An \code{mv_grid_result}.
#' @param color_by Fork name to color points by (default dependency if
#'   present).
#' @param ci_coverage Share of the confidence limits that the y-axis must
#'   contain, between 0 and 1 (default 0.95). The axis always contains every
#'   point estimate. Intervals that reach further are drawn up to the edge of
#'   the panel and counted in the caption; no specification is removed. Use
#'   \code{ci_coverage = 1} to show every interval in full, which is what
#'   versions up to 0.4.1 did.
#' @param cell_labels Optional named character vector with the facet label
#'   of each estimand cell. Names are either whole cell ids
#'   (\code{c("comparator=wl" = "Waitlist")}) or option keys
#'   (\code{c(wl = "Waitlist")}). Panels are drawn in the order of this
#'   vector; cells without a label follow.
#' @param color_labels Optional named character vector with the legend label
#'   of each option of the \code{color_by} fork
#'   (\code{c(aggregate = "Aggregated per study")}).
#' @param color_title Legend title. Default: the wording of the
#'   \code{color_by} fork.
#' @param title Optional title. Default \code{NULL}: no title.
#' @param effect_label Name of the effect size on the y axis. Default
#'   \code{"Hedges' g"}.
#' @return A ggplot object.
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
#' plot_grid_spec_curve(
#'   result,
#'   color_by = "ma_method",
#'   cell_labels = c(wl = "Waitlist", cau = "Care as usual"),
#'   color_labels = c(reml = "REML", pm = "Paule-Mandel"),
#'   color_title = "Estimator"
#' )
#' }
#' @export
plot_grid_spec_curve <- function(result, color_by = NULL, ci_coverage = 0.95,
                                 cell_labels = NULL, color_labels = NULL,
                                 color_title = NULL, title = NULL,
                                 effect_label = "Hedges' g") {
  stopifnot(inherits(result, "mv_grid_result"))
  check_named_labels(color_labels, "color_labels")
  df <- result$results
  df <- df[df$layer == "inference", , drop = FALSE]
  if (is.null(color_by)) {
    color_by <- if ("dependency" %in% names(df)) "dependency" else NULL
  }
  df <- df[order(df$cell_id, df$b), ]

  # One very wide interval (typically PET-PEESE on few studies) used to set
  # the axis for all panels and flatten every curve. The axis is now set from
  # the estimates and the bulk of the intervals; see compute_curve_axis_limits().
  axis_limits <- compute_curve_axis_limits(df$b, df$ci.lb, df$ci.ub,
                                           ci_coverage = ci_coverage)
  n_cut <- sum(df$ci.lb < axis_limits[1] | df$ci.ub > axis_limits[2])
  cut_caption <- if (n_cut > 0) {
    sprintf(paste0("%d of %d confidence intervals extend beyond the axis. ",
                   "Use ci_coverage = 1 to show them in full."),
            n_cut, nrow(df))
  } else {
    NULL
  }
  df$spec_rank <- stats::ave(seq_len(nrow(df)), df$cell_id,
                             FUN = seq_along)

  # Facet strips show words, not keys. The label is looked up from the cell
  # id at drawing time, so the data of the plot keep the original cell ids.
  # cell_id becomes a factor only to fix the order of the panels.
  cell_order <- order_cells(df$cell_id, cell_labels)
  df$cell_id <- factor(df$cell_id, levels = cell_order)
  facet_labeller <- ggplot2::as_labeller(
    function(cell_ids) label_cells(cell_ids, cell_labels)
  )
  point_size <- curve_point_size(max(table(df$cell_id)))

  aes_args <- if (!is.null(color_by)) {
    ggplot2::aes(x = .data$spec_rank, y = .data$b,
                 color = .data[[color_by]])
  } else {
    ggplot2::aes(x = .data$spec_rank, y = .data$b)
  }
  plot <- ggplot2::ggplot(df, aes_args) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed",
                        color = "grey50") +
    # Intervals at full strength: a faint interval disappears in print. The
    # point estimate stays readable on top of it through a white ring
    # (a slightly larger white point drawn underneath).
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = .data$ci.lb, ymax = .data$ci.ub),
      linewidth = 0.6
    ) +
    ggplot2::geom_point(colour = "white", size = point_size + 0.8) +
    ggplot2::geom_point(size = point_size) +
    ggplot2::facet_wrap(~cell_id, scales = "free_x",
                        labeller = facet_labeller) +
    ggplot2::scale_x_continuous(breaks = specification_rank_breaks) +
    ggplot2::labs(
      title = title,
      x = "Specification (ordered by effect size)",
      # short enough to fit beside a panel of ordinary height
      y = sprintf("%s (95%% CI)", effect_label),
      caption = cut_caption
    ) +
    # coord_cartesian() zooms without dropping data, so an interval that
    # leaves the panel is still drawn up to its edge
    ggplot2::coord_cartesian(ylim = axis_limits) +
    theme_multiverse()

  # A numeric colour column keeps ggplot2's continuous scale; the palette
  # and the labels below are for the options of a fork.
  if (!is.null(color_by) && !is.numeric(df[[color_by]])) {
    option_keys <- sort(unique(as.character(df[[color_by]])))
    option_colours <- stats::setNames(
      fork_option_colours(length(option_keys)), option_keys
    )
    option_text <- stats::setNames(
      label_options(option_keys, color_labels), option_keys
    )
    plot <- plot +
      ggplot2::scale_colour_manual(
        values = option_colours,
        labels = option_text,
        name = if (is.null(color_title)) label_options(color_by) else color_title
      )
  }
  plot
}

#' Axis limits for a specification curve that one wide interval cannot dominate
#'
#' Returns limits that contain every point estimate and the central
#' \code{ci_coverage} share of the confidence limits, padded by 5\% of their
#' range.
#'
#' Why this exists: with a shared y-axis, a single specification with a very
#' wide interval stretches the axis until all other estimates collapse into a
#' flat line. Point estimates are what the curve is read for, so they are
#' always inside the limits; only the most extreme interval ends are allowed
#' to leave the panel.
#'
#' Fork: the cut-off could also be a multiple of the interquartile range of
#' the estimates. A quantile of the confidence limits was chosen because it
#' can be stated in one sentence in a figure caption.
#'
#' @param b Numeric vector of point estimates.
#' @param ci_lb,ci_ub Numeric vectors of lower and upper confidence limits.
#' @param ci_coverage Share of the confidence limits to contain (0 to 1).
#'   With 1 the limits contain every interval.
#' @param padding Share of the range added on each side. Default: 0.05.
#' @return Numeric vector of length 2: lower and upper axis limit.
#' @examples
#' # 20 ordinary intervals and one very wide one
#' b <- seq(0.2, 0.6, length.out = 21)
#' ci_lb <- b - 0.1
#' ci_ub <- b + 0.1
#' ci_lb[1] <- -3
#' metaMultiverse:::compute_curve_axis_limits(b, ci_lb, ci_ub)
#' @keywords internal
compute_curve_axis_limits <- function(b, ci_lb, ci_ub, ci_coverage = 0.95,
                                      padding = 0.05) {
  if (!is.numeric(ci_coverage) || length(ci_coverage) != 1 ||
      is.na(ci_coverage) || ci_coverage <= 0 || ci_coverage > 1) {
    stop("`ci_coverage` must be a single number above 0 and at most 1.",
         call. = FALSE)
  }
  tail_share <- (1 - ci_coverage) / 2
  lower <- stats::quantile(ci_lb, probs = tail_share, na.rm = TRUE, names = FALSE)
  upper <- stats::quantile(ci_ub, probs = 1 - tail_share, na.rm = TRUE, names = FALSE)

  # every point estimate stays visible, whatever the intervals do
  lower <- min(lower, b, na.rm = TRUE)
  upper <- max(upper, b, na.rm = TRUE)

  c(lower, upper) + c(-1, 1) * padding * (upper - lower)
}
