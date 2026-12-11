# ABOUTME: Specification curve with decision panel and vibration-of-effects
# ABOUTME: plot for results of the fork pipeline (mv_grid_result). Called by
# ABOUTME: plot_spec_curve() and plot_voe(); designed for print.

#' Inference-layer results of a grid result, for plotting
#'
#' Why this exists: for a grid result only the inference layer may enter a
#' plot of estimates (the bias layer holds indefensible specifications), and
#' the caller chooses between all estimand cells together and one cell on
#' its own.
#'
#' @param result An \code{mv_grid_result}.
#' @param cell Character vector of estimand cell ids, or \code{NULL} for
#'   all cells.
#' @return Data frame of converged inference specifications.
#' @keywords internal
grid_cell_for_plot <- function(result, cell = NULL) {
  stopifnot(inherits(result, "mv_grid_result"))
  if (is.null(cell)) {
    inference <- result$results[result$results$layer == "inference", ,
                                drop = FALSE]
    if (nrow(inference) == 0) {
      stop("No converged inference specifications to plot.", call. = FALSE)
    }
    return(inference)
  }
  if (!is.character(cell) || length(cell) == 0 || anyNA(cell)) {
    stop("`cell` must be a character vector of estimand cell ids.",
         call. = FALSE)
  }
  # cell_slice() checks each cell and says which one has no specifications
  selected <- lapply(unique(cell), function(cell_id) {
    cell_slice(result, cell_id)
  })
  do.call(rbind, selected)
}

#' Forks shown in the decision panel of a grid result
#'
#' Forks that define the clinical question come first: with all cells in one
#' plot they tell the specifications of different questions apart. Within a
#' single cell they are constant and drop out. Then the decisions that vary
#' within a question, in the order they were declared.
#'
#' @param result An \code{mv_grid_result}.
#' @param data The rows to be plotted, from \code{grid_cell_for_plot()}.
#' @return Character vector of fork names.
#' @keywords internal
forks_for_decision_panel <- function(result, data) {
  decision_map <- attr(result$grid, "decision_map")
  question_forks <- names(decision_map)[decision_map == "changes_question"]
  question_forks <- intersect(question_forks, names(data))
  varies <- vapply(question_forks, function(fork_name) {
    length(unique(data[[fork_name]][!is.na(data[[fork_name]])])) > 1
  }, logical(1))
  c(question_forks[varies], varying_forks_in(result, data))
}

#' Options of a fork in the order they were declared
#'
#' The decision panel lists options in the order the analyst wrote them in
#' \code{fork()}, which usually puts the reference first. Alphabetical order
#' would scatter related options.
#'
#' @param result An \code{mv_grid_result}.
#' @param fork_name Name of the fork.
#' @param observed Option keys present in the plotted rows.
#' @return Character vector: the observed option keys, in declared order.
#' @keywords internal
declared_option_order <- function(result, fork_name, observed) {
  observed <- unique(as.character(observed[!is.na(observed)]))
  config <- attr(result$grid, "config")
  declared_levels <- config$forks[[fork_name]]$levels
  declared <- if (is.null(names(declared_levels))) {
    as.character(unlist(declared_levels))
  } else {
    names(declared_levels)
  }
  c(intersect(declared, observed), setdiff(observed, declared))
}

#' Specification curve with decision panel for a grid result
#'
#' The drawing code behind \code{\link{plot_spec_curve}} for results of the
#' fork pipeline. See the section "Results of the fork pipeline" there.
#'
#' Design, and why:
#' \itemize{
#'   \item Colour encodes the estimand cell by default
#'     (\code{color_by = "cell"}), because that is the one distinction a
#'     reader must not miss when several cells are drawn together. With
#'     \code{color_by = "k"} colour encodes the number of studies, as in the
#'     classic plot and in published specification curves: dark for many,
#'     light for few. Unlike the classic plot there is a legend, and the
#'     palest yellow is left out because it disappears in print. The same
#'     colour marks the specification in the lower panel, so the eye can
#'     follow a column.
#'   \item The lower panel has one block per fork with the fork named once,
#'     instead of repeating the fork name on every row.
#'   \item The title of the effect axis sits above the upper panel. The two
#'     panels share their left edge, so a rotated axis title would be pushed
#'     far away from its axis by the long labels of the lower panel.
#' }
#'
#' Fork: which of the two colourings is the default. The estimand cell was
#' chosen (Yves, December 2026): grouping by clinical question is what the
#' fork pipeline is about; the number of studies is one argument away and is
#' also reported by \code{\link{table_effects}}.
#'
#' @param result An \code{mv_grid_result}.
#' @param cell Character vector of estimand cell ids, or \code{NULL} for
#'   all cells together.
#' @param labels \code{NULL} or a named character vector with the wording of
#'   forks and options.
#' @param ylim_lower,ylim_upper Limits of the effect axis, or \code{NULL}.
#' @param interactive Return a plotly object instead of a ggplot.
#' @param color_by \code{"k"} (number of studies) or \code{"cell"} (estimand
#'   cell).
#' @return A ggplot (two aligned panels) or a plotly object.
#' @keywords internal
plot_decision_curve <- function(result, cell = NULL, labels = NULL,
                                ylim_lower = NULL, ylim_upper = NULL,
                                interactive = FALSE,
                                color_by = c("cell", "k")) {
  color_by <- match.arg(color_by)
  check_named_labels(labels, "labels")
  data <- grid_cell_for_plot(result, cell)
  # ties keep their order in the results, so the same results always give
  # the same figure
  data$spec_rank <- rank(data$b, ties.method = "first")
  n_specs <- nrow(data)

  cell_order <- order_cells(data$cell_id, labels)
  data$cell_id <- factor(data$cell_id, levels = cell_order)
  cell_colours <- stats::setNames(fork_option_colours(length(cell_order)),
                                  cell_order)
  cell_text <- stats::setNames(label_cells(cell_order, labels), cell_order)
  several_cells <- length(cell_order) > 1

  # What colour stands for, and the matching scales for the intervals (upper
  # panel) and the marks (lower panel).
  if (color_by == "k") {
    data$colour_value <- data[[.plot_study_count_column(data)]]
    study_range <- range(data$colour_value)
    # `end = 0.9` leaves out the palest yellow of the palette
    colour_scale <- ggplot2::scale_colour_viridis_c(
      option = "C", direction = -1, end = 0.9, limits = study_range,
      breaks = whole_number_breaks,
      # the bar is named in the line above it (see `panel_heading`); a
      # legend title beside a horizontal bar collides with its numbers
      name = NULL,
      guide = ggplot2::guide_colourbar(barwidth = 8, barheight = 0.5)
    )
    fill_scale <- ggplot2::scale_fill_viridis_c(
      option = "C", direction = -1, end = 0.9, limits = study_range,
      guide = "none"
    )
    # when every specification has the same number of studies the bar would
    # show one colour and explain nothing
    show_legend <- study_range[1] < study_range[2]
    panel_heading <- if (show_legend) {
      "Pooled effect (Hedges' g) with 95% CI. Colour: number of studies"
    } else {
      "Pooled effect (Hedges' g) with 95% CI"
    }
  } else {
    panel_heading <- "Pooled effect (Hedges' g) with 95% CI"
    data$colour_value <- data$cell_id
    colour_scale <- ggplot2::scale_colour_manual(
      values = cell_colours, labels = cell_text, name = NULL
    )
    fill_scale <- ggplot2::scale_fill_manual(values = cell_colours,
                                             guide = "none")
    show_legend <- several_cells
  }

  # ---- upper panel: estimates with intervals --------------------------------
  curve <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = .data$spec_rank, y = .data$b,
                 colour = .data$colour_value)
  ) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed",
                        colour = "grey50") +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = .data$ci.lb, ymax = .data$ci.ub),
      linewidth = if (n_specs <= 100) 0.7 else 0.4
    ) +
    # white ring under the point keeps it apart from its own interval (print
    # only: in the interactive figure the ring would stay behind as a white
    # dot when its cell is hidden)
    list(if (!isTRUE(interactive)) {
      ggplot2::geom_point(colour = "white",
                          size = curve_point_size(n_specs) + 0.6)
    }) +
    ggplot2::geom_point(size = curve_point_size(n_specs) - 0.2) +
    colour_scale +
    ggplot2::scale_x_continuous(limits = c(0.4, n_specs + 0.6),
                                expand = c(0, 0)) +
    ggplot2::coord_cartesian(ylim = decision_curve_limits(data, ylim_lower,
                                                          ylim_upper)) +
    ggplot2::labs(x = NULL, y = NULL,
                  subtitle = panel_heading) +
    theme_multiverse() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank(),
      legend.position = if (show_legend) "top" else "none",
      legend.justification = "left",
      plot.margin = ggplot2::margin(5.5, 5.5, 2, 5.5)
    )

  # ---- lower panel: which option each specification used --------------------
  forks <- forks_for_decision_panel(result, data)
  if (length(forks) == 0) {
    stop("No fork varies among the specifications to plot.", call. = FALSE)
  }
  marks <- do.call(rbind, lapply(forks, function(fork_name) {
    option_keys <- declared_option_order(result, fork_name, data[[fork_name]])
    option_text <- label_options(option_keys, labels)
    used <- !is.na(data[[fork_name]])
    data.frame(
      fork = label_options(fork_name, labels),
      # each row needs a name that is unique across blocks; the fork prefix
      # is removed again on the axis
      row_id = paste(fork_name, as.character(data[[fork_name]][used]),
                     sep = "\r"),
      spec_rank = data$spec_rank[used],
      colour_value = data$colour_value[used],
      stringsAsFactors = FALSE
    )
  }))
  # rows from top to bottom in declared order: the y axis runs upwards, so
  # the levels are reversed
  row_levels <- unlist(lapply(forks, function(fork_name) {
    paste(fork_name,
          declared_option_order(result, fork_name, data[[fork_name]]),
          sep = "\r")
  }))
  marks$row_id <- factor(marks$row_id, levels = rev(row_levels))
  marks$fork <- factor(marks$fork,
                       levels = unique(label_options(forks, labels)))
  row_text <- function(row_ids) {
    label_options(sub("^.*\r", "", row_ids), labels)
  }

  panel <- ggplot2::ggplot(
    marks,
    ggplot2::aes(x = .data$spec_rank, y = .data$row_id,
                 fill = .data$colour_value)
  ) +
    # narrower than one step, so neighbouring specifications stay apart
    ggplot2::geom_tile(width = 0.8, height = 0.72) +
    fill_scale +
    ggplot2::scale_x_continuous(limits = c(0.4, n_specs + 0.6),
                                expand = c(0, 0),
                                breaks = specification_rank_breaks) +
    ggplot2::scale_y_discrete(labels = row_text) +
    ggplot2::facet_grid(rows = ggplot2::vars(.data$fork), scales = "free_y",
                        space = "free_y", switch = "y") +
    ggplot2::labs(x = "Specification (ordered by effect size)", y = NULL) +
    theme_multiverse() +
    ggplot2::theme(
      strip.placement = "outside",
      strip.text.y.left = ggplot2::element_text(angle = 0, hjust = 1,
                                                face = "bold", size = 9),
      axis.text.y = ggplot2::element_text(size = 9),
      axis.ticks.y = ggplot2::element_blank(),
      panel.spacing.y = ggplot2::unit(3, "pt"),
      plot.margin = ggplot2::margin(2, 5.5, 5.5, 5.5)
    )

  if (isTRUE(interactive)) {
    # plotly cannot draw the blocks of the print version (it rotates and
    # overlaps their names), so the interactive lower panel is one block
    # whose rows carry the fork name in bold in front of the option.
    fork_of_row <- label_options(sub("\r.*$", "", row_levels), labels)
    interactive_text <- stats::setNames(
      paste0("<b>", fork_of_row, "</b>  ", row_text(row_levels)), row_levels
    )
    panel_interactive <- ggplot2::ggplot(
      marks,
      ggplot2::aes(x = .data$spec_rank, y = .data$row_id,
                   fill = .data$colour_value)
    ) +
      ggplot2::geom_tile(width = 0.8, height = 0.72) +
      fill_scale +
      ggplot2::scale_x_continuous(limits = c(0.4, n_specs + 0.6),
                                  expand = c(0, 0),
                                  breaks = specification_rank_breaks) +
      ggplot2::scale_y_discrete(labels = interactive_text) +
      ggplot2::labs(x = "Specification (ordered by effect size)", y = NULL) +
      theme_multiverse()
    widget <- plotly::subplot(
      plotly::ggplotly(curve, tooltip = c("x", "y")),
      plotly::ggplotly(panel_interactive, tooltip = "x"),
      nrows = 2, shareX = TRUE, heights = c(0.45, 0.55), titleX = TRUE
    )
    built <- plotly::plotly_build(widget)
    # room for the row labels, whatever their length
    built$x$layout$yaxis2$automargin <- TRUE
    if (color_by == "cell") {
      built <- link_cells_in_legend(built, cell_text)
    }
    return(built)
  }

  # The lower panel grows with its number of rows, so rows keep about the
  # same height whether a fork has two options or seven.
  n_rows <- length(row_levels)
  cowplot::plot_grid(curve, panel, ncol = 1, align = "v", axis = "lr",
                     rel_heights = c(1, 0.3 + 0.075 * n_rows))
}

#' One legend entry per estimand cell that switches both panels
#'
#' The interactive figure is made of many pieces (intervals, points and one
#' set of marks per block of the lower panel). plotly already groups them by
#' estimand cell; this function gives each group one legend entry with the
#' readable cell label. A click on the entry then hides or shows the cell in
#' both panels, and a double click shows it alone.
#'
#' The positions on the specification axis do not change when a cell is
#' hidden, so the hidden specifications leave gaps. To rank a selection of
#' cells among itself, pass the selection as \code{cell}.
#'
#' @param built A built plotly object (from \code{plotly::plotly_build()}).
#' @param cell_text Named character vector: cell id = label.
#' @return The plotly object with its legend entries set.
#' @keywords internal
link_cells_in_legend <- function(built, cell_text) {
  cells_with_entry <- character(0)
  for (i in seq_along(built$x$data)) {
    cell_id <- built$x$data[[i]]$legendgroup
    if (is.null(cell_id) || !cell_id %in% names(cell_text)) {
      next
    }
    built$x$data[[i]]$name <- cell_text[[cell_id]]
    # the first piece of a cell carries its legend entry, the others follow
    built$x$data[[i]]$showlegend <- !cell_id %in% cells_with_entry
    cells_with_entry <- union(cells_with_entry, cell_id)
  }
  built$x$layout$showlegend <- TRUE
  # above the plot and clear of plotly's toolbar
  built$x$layout$legend <- list(orientation = "h", x = 0, y = 1.1,
                                title = list(text = ""))
  built$x$layout$margin$t <- 70
  built
}

# Breaks for a count: there are no 11.5 studies
whole_number_breaks <- function(limits) {
  breaks <- unique(round(pretty(limits, n = 4)))
  breaks[breaks >= limits[1] & breaks <= limits[2]]
}

# Limits of the effect axis: every interval in full unless the caller sets
# a limit; 4% padding so the outermost interval does not touch the border.
decision_curve_limits <- function(data, ylim_lower = NULL, ylim_upper = NULL) {
  lowest <- min(data$ci.lb, na.rm = TRUE)
  highest <- max(data$ci.ub, na.rm = TRUE)
  padding <- 0.04 * (highest - lowest)
  c(if (is.null(ylim_lower)) lowest - padding else ylim_lower,
    if (is.null(ylim_upper)) highest + padding else ylim_upper)
}

#' Vibration-of-effects plot for a grid result
#'
#' The drawing code behind \code{\link{plot_voe}} for results of the fork
#' pipeline. See the section "Results of the fork pipeline" there.
#'
#' Design, and why:
#' \itemize{
#'   \item With several estimand cells the colour encodes the cell and no
#'     percentile lines are drawn: percentiles over all cells would be a
#'     pooled summary across clinical questions (two-layer rule).
#'   \item Density colouring, as in the classic plot, is not used. It is made
#'     for clouds of thousands of specifications; a principled multiverse
#'     has tens, where it only adds colours without meaning.
#'   \item P-values below \code{1e-10} are drawn at \code{1e-10} and the axis
#'     says so. Without a floor a few extreme p-values stretch the axis
#'     until the region around .05 is unreadable.
#' }
#'
#' @param result An \code{mv_grid_result}.
#' @param cell Character vector of estimand cell ids, or \code{NULL} for
#'   all cells together.
#' @param cell_labels \code{NULL} or a named character vector of cell labels.
#' @param cutoff Minimum number of studies of a specification.
#' @param x_limits Limits of the effect axis, or \code{NULL}.
#' @param vertical_lines Percentiles of the estimates marked by dotted lines
#'   (single cell only).
#' @param hline_value P-value marked by the dashed line.
#' @param interactive Return a plotly object instead of a ggplot.
#' @return A ggplot or plotly object.
#' @keywords internal
plot_voe_cells <- function(result, cell = NULL, cell_labels = NULL,
                           cutoff = 5, x_limits = NULL,
                           vertical_lines = c(0.1, 0.9), hline_value = 0.05,
                           interactive = FALSE) {
  data <- grid_cell_for_plot(result, cell)
  p_floor <- 1e-10

  study_count_column <- .plot_study_count_column(data)
  data <- data[data[[study_count_column]] >= cutoff, , drop = FALSE]
  if (nrow(data) == 0) {
    stop("No analyses with at least ", cutoff, " studies", call. = FALSE)
  }
  # Some estimators give no p-value. Such a specification has no place on a
  # p-value axis; it is left out aloud, because every lost specification is
  # accounted for in the fork pipeline.
  if (anyNA(data$pval)) {
    warning(sum(is.na(data$pval)), " of ", nrow(data),
            " specifications have no `pval` and are not drawn.",
            call. = FALSE)
    data <- data[!is.na(data$pval), , drop = FALSE]
  }
  any_floored <- any(data$pval < p_floor)
  data$p_drawn <- pmax(data$pval, p_floor)

  cell_order <- order_cells(data$cell_id, cell_labels)
  data$cell_id <- factor(data$cell_id, levels = cell_order)
  cell_colours <- stats::setNames(fork_option_colours(length(cell_order)),
                                  cell_order)
  cell_text <- stats::setNames(label_cells(cell_order, cell_labels),
                               cell_order)
  several_cells <- length(cell_order) > 1

  # The axis runs from 1 down to the smallest p-value drawn, rounded to a
  # power of ten, and always includes the reference line.
  lowest_exponent <- floor(log10(min(data$p_drawn, hline_value)))
  # plotly cannot draw R's mathematical notation, so the interactive
  # version gets plain text labels
  p_axis <- voe_p_axis(lowest_exponent, floor_exponent = log10(p_floor),
                       any_floored = any_floored,
                       plain_text = isTRUE(interactive))

  if (is.null(x_limits)) {
    effect_range <- range(data$b)
    # room on both sides, also for the percentile labels of a single cell
    padding <- max(0.35 * diff(effect_range), 0.02)
    x_limits <- effect_range + c(-1, 1) * padding
  }

  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = .data$b, y = .data$p_drawn, colour = .data$cell_id)
  ) +
    ggplot2::geom_hline(yintercept = hline_value, linetype = "dashed",
                        colour = "grey40") +
    ggplot2::annotate("text", x = Inf, y = hline_value, hjust = 1.1,
                      vjust = -0.5, size = 3, colour = "grey30",
                      label = paste("p =", sub("^0", "", hline_value))) +
    # white ring under each point keeps overlapping points countable (print
    # only: in the interactive figure it would stay behind when a cell is
    # hidden through the legend)
    list(if (!isTRUE(interactive)) {
      ggplot2::geom_point(colour = "white", size = 2.8)
    }) +
    ggplot2::geom_point(size = 2, alpha = 0.9) +
    ggplot2::scale_colour_manual(values = cell_colours, labels = cell_text,
                                 name = NULL) +
    ggplot2::scale_y_continuous(trans = "log10", breaks = p_axis$breaks,
                                labels = p_axis$labels,
                                limits = c(10^lowest_exponent, 1)) +
    ggplot2::scale_x_continuous(limits = x_limits) +
    ggplot2::labs(x = "Pooled effect (Hedges' g)",
                  y = "p value (log scale)") +
    theme_multiverse() +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_line(colour = "grey92"),
      legend.position = if (several_cells) "bottom" else "none"
    )

  if (!several_cells && length(vertical_lines) > 0) {
    percentiles <- stats::quantile(data$b, vertical_lines, names = FALSE)
    plot <- plot +
      ggplot2::geom_vline(xintercept = percentiles, linetype = "dotted",
                          colour = "grey40")
    # The outermost lines are named in the panel, the lowest to its left and
    # the highest to its right, where they cannot run into each other.
    outer <- c(which.min(vertical_lines), which.max(vertical_lines))
    if (length(vertical_lines) >= 2) {
      plot <- plot +
        ggplot2::annotate(
          "text", x = percentiles[outer], y = Inf, vjust = 1.6,
          hjust = c(1.08, -0.08), size = 3, colour = "grey30",
          label = paste(scales::label_ordinal()(100 * vertical_lines[outer]),
                        "percentile")
        )
    }
  }

  if (isTRUE(interactive)) {
    built <- plotly::plotly_build(plotly::ggplotly(plot, tooltip = c("x", "y")))
    # one legend entry per clinical question; a click hides or shows it
    return(link_cells_in_legend(built, cell_text))
  }
  plot
}

#' Breaks and labels of the p-value axis of the vibration plot
#'
#' Powers of ten, every one when the axis spans up to five of them and every
#' second one beyond that, written as "1", "0.01", "10^-4". The lowest label
#' says "or less" when p-values were drawn at the floor.
#'
#' @param lowest_exponent Power of ten of the lower end of the axis.
#' @param floor_exponent Power of ten of the floor.
#' @param any_floored Whether any p-value was drawn at the floor.
#' @param plain_text Return the labels as plain text ("1e-04") instead of
#'   mathematical notation. Default \code{FALSE}.
#' @return List with \code{breaks} (numeric) and \code{labels} (expressions,
#'   or character when \code{plain_text = TRUE}).
#' @examples
#' metaMultiverse:::voe_p_axis(-4, floor_exponent = -10, any_floored = FALSE)
#' @keywords internal
voe_p_axis <- function(lowest_exponent, floor_exponent, any_floored,
                       plain_text = FALSE) {
  step <- if (lowest_exponent >= -5) 1 else 2
  exponents <- seq(0, lowest_exponent, by = -step)
  label_text <- vapply(exponents, function(exponent) {
    if (exponent >= -2) {
      return(format(10^exponent, scientific = FALSE, drop0trailing = TRUE))
    }
    is_floor <- any_floored && exponent == floor_exponent
    if (plain_text) {
      return(paste0(if (is_floor) "<= " else "", "1e", exponent))
    }
    if (is_floor) {
      return(sprintf("phantom() <= 10^%d", exponent))
    }
    sprintf("10^%d", exponent)
  }, character(1))
  list(breaks = 10^exponents,
       labels = if (plain_text) label_text else parse(text = label_text))
}
