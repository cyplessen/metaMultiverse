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
#' @param result An \code{mv_grid_result}.
#' @param cell Estimand cell id (one cell: effect displays never pool
#'   estimand cells).
#' @return A ggplot object.
#' @export
plot_two_layer <- function(result, cell) {
  df <- cell_slice(result, cell)
  ord_b <- sort(df$b)
  ord_lb <- sort(df$ci.lb)
  ord_ub <- sort(df$ci.ub)
  p <- seq_along(ord_b) / length(ord_b)
  band <- data.frame(
    x_lb = ord_lb, x_ub = ord_ub, p = p
  )
  est <- data.frame(x = ord_b, p = p)

  ggplot2::ggplot() +
    ggplot2::geom_ribbon(
      data = band,
      ggplot2::aes(xmin = .data$x_lb, xmax = .data$x_ub, y = .data$p),
      fill = "steelblue", alpha = 0.25, orientation = "y"
    ) +
    ggplot2::geom_step(
      data = est, ggplot2::aes(x = .data$x, y = .data$p),
      linewidth = 0.9, color = "black"
    ) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed",
                        color = "grey50") +
    ggplot2::labs(
      title = sprintf("Two-layer uncertainty: %s", cell),
      subtitle = paste("Black step: specification variation (possibilistic).",
                       "Blue band: estimation uncertainty (probabilistic)."),
      x = "Hedges' g",
      y = "cumulative share of specifications (descriptive)"
    ) +
    ggplot2::theme_minimal()
}

#' Specification curve per estimand cell
#'
#' Classic magnitude-ordered specification curve, faceted by estimand cell
#' so effect displays never mix estimands. Inference layer only.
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
#' @return A ggplot object.
#' @export
plot_grid_spec_curve <- function(result, color_by = NULL, ci_coverage = 0.95) {
  stopifnot(inherits(result, "mv_grid_result"))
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

  aes_args <- if (!is.null(color_by)) {
    ggplot2::aes(x = .data$spec_rank, y = .data$b,
                 color = .data[[color_by]])
  } else {
    ggplot2::aes(x = .data$spec_rank, y = .data$b)
  }
  ggplot2::ggplot(df, aes_args) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed",
                        color = "grey50") +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data$ci.lb, ymax = .data$ci.ub),
      width = 0, alpha = 0.25
    ) +
    ggplot2::geom_point(size = 0.9) +
    ggplot2::facet_wrap(~cell_id, scales = "free_x",
                        labeller = ggplot2::as_labeller(shorten_cell_label)) +
    ggplot2::labs(
      title = "Specification curves per estimand cell",
      x = "specifications, ordered by effect size",
      y = "Hedges' g",
      caption = cut_caption
    ) +
    # coord_cartesian() zooms without dropping data, so an interval that
    # leaves the panel is still drawn up to its edge
    ggplot2::coord_cartesian(ylim = axis_limits) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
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
