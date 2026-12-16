# ABOUTME: fork_contrast() -- paired contrast of one fork level against its
# ABOUTME: reference: each specification is compared with the one that is
# ABOUTME: identical on every other fork, within an estimand cell.

#' Paired contrast of one fork level against the reference level
#'
#' Answers "how much does this one choice move the estimate, everything else
#' held equal?". Each specification at \code{level} is paired with the
#' specification at the reference level that sits in the same estimand cell
#' and has the same option on every other fork. For an analysis fork (for
#' example the estimator) the two specifications of a pair therefore use
#' exactly the same trials.
#'
#' Comparing the marginal means of two levels is misleading when the grid is
#' unbalanced, for example when one estimator did not run on small subsets:
#' the level means are then taken over different data. The paired contrast
#' only uses specifications that exist at both levels and reports how many
#' do not.
#'
#' @param result An \code{mv_grid_result} from
#'   \code{\link{run_multiverse_grid}}.
#' @param fork Name of the fork to contrast. Works for analysis forks
#'   (estimator, dependency strategy) and for data forks (for example guided
#'   only against all formats).
#' @param level The level to compare with the reference.
#' @param reference The level to compare against. Defaults to the reference
#'   level declared in \code{\link{fork}}.
#' @param cells Optional character vector of estimand cell ids. Default: all
#'   cells.
#'
#' @return An object of class \code{"mv_fork_contrast"}, a list with
#'   \describe{
#'     \item{pairs}{One row per pair: \code{cell_id}, the options on the
#'       other forks, \code{k_level} and \code{k_reference} (studies in each
#'       fit; equal for an analysis fork), \code{b_level},
#'       \code{b_reference}, \code{difference} (level minus reference) and
#'       the two \code{spec_id}s.}
#'     \item{summary}{One row per cell: number of pairs, number of unpaired
#'       specifications on each side, and median, minimum and maximum of the
#'       difference.}
#'     \item{unpaired}{The specifications without a partner, with the side
#'       they are on. Nothing is dropped silently.}
#'   }
#'
#' @details
#' Only the inference layer is used. A fork that changes the question is
#' refused: its levels are different estimands, and a difference between
#' them is not the effect of an analytic choice (see
#' \code{\link{summarize_divergence}} for that comparison). Pairs are never
#' formed across estimand cells.
#'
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
#' contrast <- fork_contrast(result, fork = "ma_method", level = "pm")
#' contrast$summary
#' # difference against the number of studies, on identical trials
#' plot(contrast$pairs$k_level, contrast$pairs$difference)
#' @export
fork_contrast <- function(result, fork, level, reference = NULL,
                          cells = NULL) {
  stopifnot(inherits(result, "mv_grid_result"))
  forks <- attr(result$grid, "config")$forks
  check_contrast_fork(forks, fork)
  if (is.null(reference)) reference <- forks[[fork]]$reference
  if (identical(level, reference)) {
    stop("`level` and `reference` are both \"", level,
         "\"; a contrast needs two different levels.", call. = FALSE)
  }

  df <- result$results
  df <- df[df$layer == "inference", , drop = FALSE]
  if (!is.null(cells)) {
    unknown_cells <- setdiff(cells, df$cell_id)
    if (length(unknown_cells) > 0) {
      stop("No inference results in cell(s): ",
           paste(unknown_cells, collapse = ", "), call. = FALSE)
    }
    df <- df[df$cell_id %in% cells, , drop = FALSE]
  }
  for (wanted in c(level, reference)) {
    if (!wanted %in% df[[fork]]) {
      stop("Fork \"", fork, "\" has no inference results at level \"",
           wanted, "\". Levels with results: ",
           paste(unique(df[[fork]]), collapse = ", "), ".", call. = FALSE)
    }
  }

  # A pair agrees on the estimand cell and on every fork except the one
  # under contrast. The cell id is part of the key, so no pair can span two
  # estimands.
  other_forks <- setdiff(intersect(names(forks), names(df)), fork)
  key_columns <- c("cell_id", other_forks)
  df$pair_key <- do.call(paste, c(
    lapply(df[key_columns], function(x) ifelse(is.na(x), ".", x)),
    sep = "|"
  ))

  at_level <- df[df[[fork]] %in% level, , drop = FALSE]
  at_reference <- df[df[[fork]] %in% reference, , drop = FALSE]
  shared_keys <- intersect(at_level$pair_key, at_reference$pair_key)
  level_rows <- at_level[match(shared_keys, at_level$pair_key), , drop = FALSE]
  reference_rows <- at_reference[match(shared_keys, at_reference$pair_key), ,
                                 drop = FALSE]

  pairs <- level_rows[, key_columns, drop = FALSE]
  pairs$k_level <- level_rows$k
  pairs$k_reference <- reference_rows$k
  pairs$b_level <- level_rows$b
  pairs$b_reference <- reference_rows$b
  pairs$difference <- level_rows$b - reference_rows$b
  pairs$spec_id_level <- level_rows$spec_id
  pairs$spec_id_reference <- reference_rows$spec_id
  rownames(pairs) <- NULL

  unpaired <- rbind(
    list_unpaired(at_level, shared_keys, "level"),
    list_unpaired(at_reference, shared_keys, "reference")
  )

  structure(
    list(
      pairs = pairs,
      summary = summarize_contrast(pairs, unpaired, unique(df$cell_id)),
      unpaired = unpaired,
      fork = fork,
      level = level,
      reference = reference
    ),
    class = "mv_fork_contrast"
  )
}

#' Check that a fork can be contrasted
#'
#' @param forks Named list of \code{mv_fork} objects from the configuration.
#' @param fork Name of the fork asked for.
#' @return \code{NULL}, invisibly; called for its checks.
#' @keywords internal
check_contrast_fork <- function(forks, fork) {
  if (!is.character(fork) || length(fork) != 1 || !fork %in% names(forks)) {
    stop("`fork` must be the name of one fork of the configuration: ",
         paste(names(forks), collapse = ", "), ".", call. = FALSE)
  }
  decision <- forks[[fork]]$decision
  if (decision == "changes_question") {
    stop("Fork \"", fork, "\" changes the question: its levels are ",
         "different estimands, so their difference is not the effect of an ",
         "analytic choice. Use summarize_divergence() to compare cells.",
         call. = FALSE)
  }
  if (decision == "indefensible") {
    stop("Fork \"", fork, "\" is ruled indefensible and only exists in the ",
         "bias layer; fork_contrast() pairs inference-layer specifications.",
         call. = FALSE)
  }
  invisible(NULL)
}

#' List the specifications that have no partner
#'
#' @param rows Result rows at one of the two levels, with \code{pair_key}.
#' @param shared_keys Keys present at both levels.
#' @param side \code{"level"} or \code{"reference"}.
#' @return Data frame: spec_id, cell_id, side, k, b.
#' @keywords internal
list_unpaired <- function(rows, shared_keys, side) {
  rows <- rows[!rows$pair_key %in% shared_keys, , drop = FALSE]
  data.frame(
    spec_id = rows$spec_id,
    cell_id = rows$cell_id,
    side = rep(side, nrow(rows)),
    k = rows$k,
    b = rows$b,
    stringsAsFactors = FALSE
  )
}

#' Summarise a paired contrast per estimand cell
#'
#' @param pairs The \code{pairs} table of \code{\link{fork_contrast}}.
#' @param unpaired The \code{unpaired} table.
#' @param cell_ids Cells to report, also those without any pair.
#' @return Data frame with one row per cell.
#' @keywords internal
summarize_contrast <- function(pairs, unpaired, cell_ids) {
  rows <- lapply(cell_ids, function(cell) {
    differences <- pairs$difference[pairs$cell_id == cell]
    has_pairs <- length(differences) > 0
    in_cell <- unpaired$cell_id == cell
    data.frame(
      cell_id = cell,
      n_pairs = length(differences),
      n_unpaired_level = sum(in_cell & unpaired$side == "level"),
      n_unpaired_reference = sum(in_cell & unpaired$side == "reference"),
      median_difference = if (has_pairs) stats::median(differences) else NA_real_,
      min_difference = if (has_pairs) min(differences) else NA_real_,
      max_difference = if (has_pairs) max(differences) else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' @export
print.mv_fork_contrast <- function(x, ...) {
  cat("<fork contrast> ", x$fork, ": ", x$level, " minus ", x$reference,
      "\n", sep = "")
  print(x$summary, row.names = FALSE, digits = 3)
  invisible(x)
}
