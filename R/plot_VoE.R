#' Vibration of Effects Plot
#'
#' Visualizes the distribution of effect sizes and p-values across multiverse specifications.
#' Points are colored by density to highlight concentration areas. Automatically handles
#' multiple multiverses when non-equivalent factors are present.
#'
#' @param x A \code{multiverse_result} object from
#'   \code{\link{run_multiverse_analysis}}, a \code{pre_post_multiverse} object
#'   from \code{\link{run_pre_post_multiverse}}, an \code{mv_grid_result}
#'   from \code{\link{run_multiverse_grid}} (see \code{cell}), or a data
#'   frame of results with columns \code{x_var}, \code{y_var} and \code{k} (plus \code{set}
#'   and \code{multiverse_id} where available)
#' @param x_var Column name for x-axis values. Default: "b" (effect size)
#' @param y_var Column name for y-axis values. Default: "pval" (p-value)
#' @param colorblind_friendly Logical. Use colorblind-friendly palette. Default: TRUE
#' @param cutoff Minimum number of studies required for inclusion. Default: 5.
#'   Applied to the \code{k_studies} column when the results have one, and
#'   otherwise to \code{k} (which counts effect sizes, not studies).
#' @param x_breaks Numeric vector of x-axis break points. Default: NULL (auto-generated)
#' @param y_breaks Numeric vector of y-axis break points for log scale.
#'   Default: c(1e-11, 1e-10, 1e-9, 1e-8, 1e-7, 1e-6, 1e-5, 1e-4, 0.001, 0.01, 0.05, 0.1, 0.5, 1)
#' @param x_limits Numeric vector of length 2 for x-axis limits. Default: NULL (auto-calculated)
#' @param y_limits Numeric vector of length 2 for y-axis limits. Default: c(1e-11, 1)
#' @param vertical_lines Numeric vector of quantiles for vertical reference lines. Default: c(0.1, 0.9)
#' @param hline_value Y-value for horizontal reference line. Default: 0.05
#' @param title_template Character string with glue syntax for plot title.
#'   Available variables: k (number of analyses), cutoff.
#' @param interactive Logical. Return interactive plotly (TRUE) or static ggplot2 (FALSE). Default: TRUE
#' @param factors Optional character vector naming factor columns of the
#'   results whose levels are appended to the hover tooltip of interactive
#'   plots (names, where present, are used as labels). Default: \code{NULL},
#'   no factor levels in the tooltip. For a \code{pre_post_multiverse} object,
#'   \code{factors = x$factors} shows the metric of each point.
#' @param cell For an \code{mv_grid_result}: which specifications to draw.
#'   \code{NULL} (default) draws all specifications of the inference layer
#'   in one cloud, coloured by estimand cell; no percentile lines are drawn,
#'   because they would summarise estimates across different clinical
#'   questions. A cell id (\code{"comparator=cau"}) draws that principled
#'   multiverse on its own, coloured by density and with its percentile
#'   lines. For grid results the figure has no title and print-ready axes,
#'   and specifications without a p-value are left out with a warning.
#' @param cell_labels Optional named character vector with the legend label
#'   of each estimand cell, as in \code{\link{plot_grid_spec_curve}}. Used
#'   when all cells of an \code{mv_grid_result} are drawn together.
#'
#' @return A plotly object if interactive = TRUE, otherwise a ggplot2 object
#'
#' @details
#' The plot displays:
#' \itemize{
#'   \item Points colored by density (high-density areas highlighted)
#'   \item Log-scaled y-axis for p-values
#'   \item Vertical lines at specified quantiles of the effect size distribution
#'   \item Horizontal line at significance threshold (default: p = 0.05)
#'   \item Automatic faceting when multiple multiverses exist (from N-type factors)
#' }
#'
#' @examples
#' \dontrun{
#' # Basic usage
#' multiverse %>% plot_voe()
#'
#' # Customize significance threshold and quantiles
#' multiverse %>%
#'   plot_voe(hline_value = 0.01,
#'           vertical_lines = c(0.25, 0.75))
#'
#' # Static plot with custom limits
#' multiverse %>%
#'   plot_voe(interactive = FALSE,
#'           x_limits = c(-0.5, 1.5),
#'           cutoff = 10)
#'
#' # Stacked pre/post results, with the factor levels in the tooltip
#' # (d holds arm-level pre/post data, see ?run_pre_post_multiverse)
#' mv <- run_pre_post_multiverse(d, which_factors = list(rater = "rater|E"))
#' plot_voe(mv, cutoff = 3, factors = mv$factors)
#' }
#'
#' @seealso
#' \code{\link{plot_spec_curve}} for specification curve visualization
#' \code{\link{run_multiverse_analysis}} and
#' \code{\link{run_pre_post_multiverse}} for generating input data
#'
#' @export
plot_voe <- function(
    x,
    x_var = "b",
    y_var = "pval",
    colorblind_friendly = TRUE,
    cutoff = 5,
    x_breaks = NULL,
    y_breaks = c(1e-11, 1e-10, 1e-9, 1e-8, 1e-7, 1e-6, 1e-5, 1e-4, 0.001, 0.01, 0.05, 0.1, 0.5, 1),
    x_limits = NULL,
    y_limits = c(1e-11, 1),
    vertical_lines = c(0.1, 0.9),
    hline_value = 0.05,
    title_template = "{k} meta-analyses with at least {cutoff} studies",
    interactive = TRUE,
    factors = NULL,
    cell = NULL,
    cell_labels = NULL
) {

  input <- resolve_plot_input(x, factors,
                              required = c(x_var, y_var, "k"),
                              use_default = FALSE, require_factors = FALSE,
                              cell = cell)
  data <- input$data
  # The classic axis breaks are made for thousands of specifications spread
  # over a wide range. A single estimand cell is a narrow cloud, where they
  # overlap, so grid results get sparser breaks unless the caller set them.
  if (input$is_grid && missing(y_breaks)) {
    y_breaks <- c(1e-10, 1e-8, 1e-6, 1e-4, 0.01, 0.05, 1)
  }
  sparse_x_breaks <- input$is_grid && is.null(x_breaks)

  # Estimators without a p-value (for example some bias-corrected ones) give
  # NA; such a specification has no place on a p-value axis. Said aloud for
  # grid results, where every lost specification is accounted for.
  if (input$is_grid && anyNA(data[[y_var]])) {
    n_missing <- sum(is.na(data[[y_var]]))
    warning(n_missing, " of ", nrow(data), " specifications have no `",
            y_var, "` and are not drawn.", call. = FALSE)
    data <- data[!is.na(data[[y_var]]), , drop = FALSE]
  }

  # The cutoff is documented as a number of studies, so it is applied to the
  # study count where the results have one (see .plot_study_count_column).
  study_count_col <- .plot_study_count_column(data)

  # Filter and prepare data
  data <- data %>%
    dplyr::mutate(!!dplyr::sym(y_var) := ifelse(!!dplyr::sym(y_var) < 1e-11, 1e-11, !!dplyr::sym(y_var))) %>%
    dplyr::filter(.data[[study_count_col]] >= cutoff)

  if (nrow(data) == 0) {
    stop(paste("No analyses with at least", cutoff, "studies"))
  }

  # Check if we have multiple multiverse_ids (Type N factors present)
  has_multiple_multiverses <- length(unique(data$multiverse_id)) > 1

  # Compute density-based colors using the helper function
  data <- compute_density_colors(data, x_var, y_var, colorblind_friendly)

  # All cells of a grid result in one cloud: the colour then says which
  # clinical question a specification answers, which matters more than the
  # density of the cloud.
  several_cells <- input$is_grid && length(unique(data$cell_id)) > 1
  if (several_cells) {
    cell_order <- order_cells(data$cell_id, cell_labels)
    data$cell_id <- factor(data$cell_id, levels = cell_order)
    cell_colours <- stats::setNames(fork_option_colours(length(cell_order)),
                                    cell_order)
    cell_text <- stats::setNames(label_cells(cell_order, cell_labels),
                                 cell_order)
    point_layers <- list(
      ggplot2::geom_point(ggplot2::aes(colour = .data$cell_id),
                          size = 1.8, alpha = 0.8),
      ggplot2::scale_colour_manual(values = cell_colours, labels = cell_text,
                                   name = NULL)
    )
  } else {
    point_layers <- list(
      ggplot2::geom_point(ggplot2::aes(colour = density),
                          size = 1.5,
                          alpha = 0.7,
                          show.legend = FALSE),
      ggplot2::scale_color_identity()
    )
  }

  # Add tooltips only if interactive
  if (interactive) {
    data <- generate_tooltip_voe(data, x_var, y_var, k_col = study_count_col,
                                 factors = input$factors, factor_labels = input$labels)
  }

  # Number of analyses
  k <- nrow(data)

  # Auto-generate x_breaks if not provided
  if (is.null(x_breaks)) {
    x_range <- range(data[[x_var]], na.rm = TRUE)
    x_breaks <- pretty(x_range, n = 8)
  }

  # Dynamically compute x_limits if not provided
  if (is.null(x_limits)) {
    x_limits <- c(min(data[[x_var]], na.rm = TRUE) - 0.1,
                  max(data[[x_var]], na.rm = TRUE) + 0.1)
  }

  if (sparse_x_breaks) {
    x_breaks <- pretty(x_limits, n = 5)
  }

  # Create base ggplot - only include text aesthetic if interactive
  if (interactive) {
    p <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[x_var]], y = .data[[y_var]], text = tooltip))
  } else {
    p <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[x_var]], y = .data[[y_var]]))
  }

  p <- p +
    point_layers +
    ggplot2::geom_hline(yintercept = hline_value, linetype = 2, color = "black", alpha = 0.5) +
    ggplot2::scale_y_continuous(
      trans = "log10",
      breaks = y_breaks,
      labels = if (input$is_grid) {
        # ".05" reads faster than "5e-02"; tiny values keep the exponent
        function(p_values) {
          vapply(p_values, function(p_value) {
            if (is.na(p_value)) return(NA_character_)
            if (p_value >= 0.01) return(sub("^0", "", as.character(p_value)))
            format(p_value, scientific = TRUE)
          }, character(1))
        }
      } else {
        scales::label_scientific()
      },
      limits = y_limits
    ) +
    ggplot2::scale_x_continuous(
      breaks = x_breaks,
      limits = x_limits
    ) +
    ggplot2::labs(
      x = "Effect Size",
      y = "P-value",
      title = if (has_multiple_multiverses) {
        glue::glue("{k} meta-analyses across {length(unique(data$multiverse_id))} multiverses (>={cutoff} studies)")
      } else {
        glue::glue(title_template, k = k, cutoff = cutoff)
      }
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      panel.border = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      axis.title = ggplot2::element_text(size = 11),
      axis.text = ggplot2::element_text(size = 10),
      legend.position = "none"  # Explicitly hide any legend
    ) +
    ggplot2::guides(colour = "none", fill = "none", text = "none")  # Remove all guides

  # Results of the fork pipeline are a new kind of input, so their figure can
  # be print-ready (no title, named quantities, shared theme) without
  # changing what the classic pipeline has always drawn.
  if (input$is_grid) {
    p <- p +
      ggplot2::labs(x = "Pooled effect (Hedges' g)", y = "p value",
                    title = NULL) +
      theme_multiverse() +
      ggplot2::theme(legend.position = "none")
  }
  if (several_cells) {
    # the legend is the only thing that tells the clinical questions apart
    p <- p +
      ggplot2::guides(colour = ggplot2::guide_legend()) +
      ggplot2::theme(legend.position = "bottom")
  }

  # Add faceting if multiple multiverses exist
  if (has_multiple_multiverses) {
    # Compute quantiles per multiverse for vertical lines
    quantile_data <- data %>%
      dplyr::group_by(multiverse_id) %>%
      dplyr::summarise(
        q10 = stats::quantile(.data[[x_var]], vertical_lines[1], na.rm = TRUE),
        q90 = stats::quantile(.data[[x_var]], vertical_lines[2], na.rm = TRUE),
        .groups = "drop"
      )

    # Add vertical lines per facet
    p <- p +
      ggplot2::geom_vline(data = quantile_data,
                          ggplot2::aes(xintercept = q10),
                          color = "red", linetype = 2, alpha = 0.5) +
      ggplot2::geom_vline(data = quantile_data,
                          ggplot2::aes(xintercept = q90),
                          color = "red", linetype = 2, alpha = 0.5) +
      ggplot2::facet_wrap(~ multiverse_id,
                          labeller = ggplot2::labeller(
                            multiverse_id = function(x) paste("Multiverse:", x)
                          ))
  } else if (!several_cells) {
    # Single multiverse - add global quantiles. Not for several estimand
    # cells: percentiles over all of them would be a pooled summary across
    # clinical questions (two-layer rule).
    x_quantiles <- stats::quantile(data[[x_var]], vertical_lines, na.rm = TRUE)
    p <- p +
      ggplot2::geom_vline(xintercept = x_quantiles, color = "red", linetype = 2, alpha = 0.5)
  }

  if (interactive) {
    # Convert to Plotly for interactivity
    p_plotly <- plotly::ggplotly(p, tooltip = "text") %>%
      plotly::layout(
        hoverlabel = list(bgcolor = "white", font = list(color = "black")),
        hovermode = "closest",
        showlegend = FALSE  # Also hide legend in plotly
      )
    return(p_plotly)
  } else {
    return(p)
  }
}
