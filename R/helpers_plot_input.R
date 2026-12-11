# =============================================================================
# SHARED INPUT HANDLING FOR plot_spec_curve() AND plot_voe()
# =============================================================================
#
# Both plot functions accept (a) a multiverse_result from
# run_multiverse_analysis(), (b) a pre_post_multiverse from
# run_pre_post_multiverse(), or (c) a plain data frame of results. This helper
# extracts the results table, decides which columns are the which/how factors
# and builds a display label for each of them.

# Default display labels for the how-factor columns the package creates
.plot_factor_default_labels <- c(
  ma_method       = "Meta-Analysis Method",
  dependency      = "Dependency Handling",
  es_metric       = "Effect-Size Metric",
  imputed_post_sd = "Imputed Post SD"
)

# Name of the column that counts studies. Results from 0.4.1 onwards carry
# `k_studies`; older results and hand-made data frames only have `k`, which
# counts effect sizes. Plots that speak of "studies" use this helper so they
# show the study count whenever it is available.
.plot_study_count_column <- function(data) {
  if ("k_studies" %in% colnames(data)) "k_studies" else "k"
}

# Columns that the package's own results tables use as factors, in the order
# they are drawn: which factors (wf_*) first, then the how factors.
.plot_detect_factors <- function(data) {
  wf_cols <- colnames(data)[grep("^wf_", colnames(data))]
  how_cols <- colnames(data)[colnames(data) %in% c("ma_method", "dependency")]
  c(wf_cols, how_cols)
}

#' Resolve the results table and factor columns for a plot (internal helper)
#'
#' @param x A \code{multiverse_result}, a \code{pre_post_multiverse} or a data
#'   frame of results.
#' @param factors \code{NULL} or a character vector of factor column names,
#'   optionally named with display labels.
#' @param required Character vector of result columns that must be present.
#' @param use_default Logical. When \code{factors} is \code{NULL}, use the
#'   input's own factor columns (\code{TRUE}) or no factors at all
#'   (\code{FALSE}).
#' @param require_factors Logical. Error when no factor column can be found.
#' @param cell Estimand cell id, for an \code{mv_grid_result} only.
#'   \code{NULL} keeps the specifications of all cells; the forks that define
#'   the cells then come first among the factors, so every specification
#'   stays marked with its clinical question.
#'
#' @return A list with \code{data} (the results data frame, factor columns
#'   coerced to character), \code{factors} (character vector of factor column
#'   names), \code{labels} (named list of display labels, one per factor) and
#'   \code{factor_groups} (custom group definitions, or \code{NULL}), and
#'   \code{is_grid} (\code{TRUE} for an \code{mv_grid_result}).
#' @keywords internal
resolve_plot_input <- function(x, factors = NULL,
                               required = c("b", "ci.lb", "ci.ub", "pval", "k"),
                               use_default = TRUE,
                               require_factors = TRUE,
                               cell = NULL) {
  label_lookup <- as.list(.plot_factor_default_labels)
  factor_groups <- NULL
  is_grid <- inherits(x, "mv_grid_result")
  if (!is.null(cell) && !is_grid) {
    stop("`cell` is for results of run_multiverse_grid() only.", call. = FALSE)
  }

  if (is_grid) {
    data <- grid_cell_for_plot(x, cell)
    # Forks that define the clinical question come first: with all cells in
    # one plot they are what tells the specifications of different questions
    # apart. Within a single cell they are constant and drop out. Then the
    # decisions that vary within a question, in the order they were declared.
    decision_map <- attr(x$grid, "decision_map")
    question_forks <- intersect(names(decision_map)[decision_map == "changes_question"],
                                names(data))
    question_forks <- question_forks[vapply(question_forks, function(fork_name) {
      length(unique(data[[fork_name]][!is.na(data[[fork_name]])])) > 1
    }, logical(1))]
    default_factors <- c(question_forks, varying_forks_in(x, data))
    label_lookup[default_factors] <- as.list(humanize_key(default_factors))
  } else if (inherits(x, "multiverse_result")) {
    data <- x$results
    default_factors <- if (is.null(data)) character(0) else .plot_detect_factors(data)
    if (!is.null(x$specifications)) {
      factor_info <- attr(x$specifications, "factor_info")
      if (!is.null(factor_info)) {
        label_lookup[factor_info$wf_internal] <- as.list(factor_info$label)
      }
    }
    factor_groups <- x$factor_groups
  } else if (inherits(x, "pre_post_multiverse")) {
    data <- x$results
    default_factors <- x$factors
  } else if (is.data.frame(x)) {
    data <- x
    default_factors <- .plot_detect_factors(data)
  } else {
    stop("Input must be a multiverse_result object from run_multiverse_analysis(), ",
         "a pre_post_multiverse object from run_pre_post_multiverse(), ",
         "an mv_grid_result object from run_multiverse_grid(), ",
         "or a data frame of results")
  }

  if (is.null(data) || nrow(data) == 0) {
    stop("No results to plot")
  }
  data <- as.data.frame(data)

  missing_cols <- setdiff(required, colnames(data))
  if (length(missing_cols) > 0) {
    stop("Results are missing the column(s): ", paste(missing_cols, collapse = ", "))
  }

  if (is.null(factors)) {
    factors <- if (use_default) intersect(default_factors, colnames(data)) else character(0)
    if (require_factors && length(factors) == 0) {
      stop("No factor columns found. Pass `factors = c(...)` naming the columns ",
           "that hold the which/how factor levels.")
    }
    labels <- setNames(rep(NA_character_, length(factors)), factors)
  } else {
    if (!is.character(factors) || length(factors) == 0 || anyNA(factors)) {
      stop("`factors` must be a character vector of column names")
    }
    labels <- names(factors)
    if (is.null(labels)) labels <- rep("", length(factors))
    labels[labels == ""] <- NA_character_
    factors <- unname(factors)
    unknown <- setdiff(factors, colnames(data))
    if (length(unknown) > 0) {
      stop("`factors` names column(s) not present in the results: ",
           paste(unknown, collapse = ", "))
    }
    if (anyDuplicated(factors)) {
      stop("`factors` must not contain duplicated column names")
    }
    names(labels) <- factors
  }

  factor_labels <- list()
  for (col in factors) {
    factor_labels[[col]] <- if (!is.na(labels[[col]])) {
      labels[[col]]
    } else if (!is.null(label_lookup[[col]])) {
      label_lookup[[col]]
    } else {
      stringr::str_to_title(gsub("_", " ", col))
    }
    data[[col]] <- as.character(data[[col]])
  }

  list(data = data, factors = factors, labels = factor_labels,
       factor_groups = factor_groups, is_grid = is_grid)
}

#' Inference-layer results of a grid result, for plotting
#'
#' Why this exists: the classic plots draw every row they are given. For a
#' grid result only the inference layer may enter a plot of estimates (the
#' bias layer holds indefensible specifications), and the caller chooses
#' between all estimand cells together and one cell on its own.
#'
#' @param result An \code{mv_grid_result}.
#' @param cell Estimand cell id, or \code{NULL} for all cells.
#' @return Data frame of converged inference specifications.
#' @keywords internal
grid_cell_for_plot <- function(result, cell = NULL) {
  if (is.null(cell)) {
    inference <- result$results[result$results$layer == "inference", ,
                                drop = FALSE]
    return(inference)
  }
  if (!is.character(cell) || length(cell) != 1) {
    stop("`cell` must name exactly one estimand cell.", call. = FALSE)
  }
  cell_slice(result, cell)
}
