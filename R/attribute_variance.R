# ABOUTME: Exact variance attribution under a declared measure:
# ABOUTME: attribute_variance() splits the within-cell spread of estimates
# ABOUTME: among forks; partition_divergence() splits a domain's spread into
# ABOUTME: between-question (clinical) and within-question (analytic) parts.

#' Attribute the spread of estimates within a cell to forks
#'
#' Answers "which decisions drive the disagreement between defensible
#' analyses of one clinical question" without fitting a model. The grid is
#' fully enumerated, so the quantities are computed exactly from the
#' specification estimates and their weights (\code{\link{spec_weights}}).
#'
#' For a set of forks S, the explained variance is the weighted variance of
#' the mean estimate within each combination of options of S. From these
#' explained variances three numbers are reported per fork:
#' \describe{
#'   \item{first-order}{The spread that remains when everything except this
#'     fork is averaged out: the fork on its own.}
#'   \item{total}{The spread that disappears when this fork is fixed: the
#'     fork together with all its interactions.}
#'   \item{Shapley effect}{The fork's average contribution over all orders
#'     in which forks could be added (Song, Nelson & Staum, 2016). Shapley
#'     effects are non-negative, split interactions evenly among the forks
#'     involved, and add up to the total variance. They remain defined when
#'     not every combination of options exists (Owen & Prieur, 2017), which
#'     is the usual case here.}
#' }
#' A fork whose total is far above its first-order value acts mainly through
#' interactions with other forks.
#'
#' When not every combination of options exists, the forks are no longer
#' independent of each other under the measure: knowing the option of one
#' tells you something about the option of another. First-order and total
#' effects then overlap. First-order shares can add up to more than 100\%,
#' and a fork's total can fall below its first-order value, because part of
#' what the fork explains on its own is also explained by the forks it is
#' entangled with. This is a property of incomplete crossings, not an error.
#' In that case report the Shapley effects, which still add up to the total
#' variance, and read first-order and total as a range. The attribute
#' \code{complete_crossing} says which situation applies.
#'
#' A random-effects decomposition (forks as variance components) was the
#' earlier approach and is deliberately not used: with two to seven
#' hand-picked options per fork its components are unstable and often
#' collapse to zero, and its residual cannot be read as "interactions".
#'
#' Some forks cannot be told apart. If one estimator only ever runs with one
#' dependency strategy, no arithmetic can say which of the two moved the
#' estimate. Such pairs trigger a warning that names the tied options and
#' how many specifications each has. Where the tie is built into the
#' analysis (an estimator that requires a dependency strategy), merge the
#' forks with \code{combine}. Where it comes from attrition (an option that
#' survived in a single specification), merging is usually not what you
#' want; the warning then tells you that the shares of those two forks rest
#' on very few specifications.
#'
#' @param result An \code{mv_grid_result}.
#' @param cell Estimand cell id (required when the result has several
#'   cells; variance is never attributed across clinical questions here).
#' @param measure Passed to \code{\link{spec_weights}}.
#' @param combine Optional named list merging forks into one decision before
#'   attribution, e.g. \code{list(pooling = c("ma_method", "dependency"))}.
#' @param fork_order Passed to \code{\link{spec_weights}}.
#' @return Data frame with one row per fork: fork, n_options, sd_first,
#'   sd_total (both in effect-size units), var_first, var_shapley,
#'   var_total, share_first, share_shapley, share_total. Attributes:
#'   \code{mean}, \code{sd}, \code{variance} (weighted, in the cell),
#'   \code{n_specs}, \code{measure}, \code{cell}, \code{crossing}
#'   (per pair of forks: combinations present vs possible, and the tied
#'   options), and \code{complete_crossing} (TRUE when every pair of forks
#'   is fully crossed).
#' @references
#' Song, E., Nelson, B. L., & Staum, J. (2016). Shapley effects for global
#' sensitivity analysis: Theory and computation. SIAM/ASA Journal on
#' Uncertainty Quantification, 4(1), 1060-1083. \doi{10.1137/15M1048070}
#'
#' Owen, A. B., & Prieur, C. (2017). On Shapley value for measuring
#' importance of dependent inputs. SIAM/ASA Journal on Uncertainty
#' Quantification. arXiv:1610.02080
#' @examples
#' \dontrun{
#' attribute_variance(result, cell = "comparator=cau",
#'                    combine = list(pooling = c("ma_method", "dependency")))
#' }
#' @export
attribute_variance <- function(result,
                               cell = NULL,
                               measure = c("declared", "options", "paths"),
                               combine = NULL,
                               fork_order = NULL) {
  stopifnot(inherits(result, "mv_grid_result"))
  measure <- match.arg(measure)

  df <- spec_weights(result, measure = measure, cell = cell,
                     fork_order = fork_order)
  assert_single_estimand(df, what = "variance attribution")
  if (nrow(df) < 2) {
    stop("Too few specifications to attribute variance.", call. = FALSE)
  }

  forks <- within_cell_forks(result, df)
  if (length(forks) == 0) {
    stop("No fork varies within the selected cell.", call. = FALSE)
  }

  # weights are computed on the forks as declared; merging happens after,
  # so `combine` changes how variance is reported, not how specs are weighted
  merged <- combine_forks(df, forks, combine)
  df <- merged$df
  forks <- merged$forks

  crossing <- fork_crossing(df, forks)
  aliased <- crossing[crossing$aliased, , drop = FALSE]
  if (nrow(aliased) > 0) {
    warning("Some options of one fork occur with a single option of ",
            "another, so the separate shares of these forks are not fully ",
            "identified: ",
            paste(sprintf("%s / %s (%s)", aliased$fork_a, aliased$fork_b,
                          aliased$tied_options), collapse = "; "),
            ". If the tie is built into the analysis, merge the forks with ",
            "`combine`; if an option merely survived in very few ",
            "specifications, read the shares of these forks with care.",
            call. = FALSE)
  }

  if (length(forks) > 12) {
    stop("Exact attribution enumerates all subsets of forks; ",
         length(forks), " forks is too many. Merge forks with `combine`.",
         call. = FALSE)
  }

  w <- df$weight
  total_variance <- weighted_variance(df$b, w)

  # explained variance of every subset of forks, computed once and looked up
  subsets <- all_subsets(forks)
  explained <- vapply(subsets, function(s) explained_variance(df, w, s),
                      numeric(1))
  names(explained) <- vapply(subsets, subset_key, character(1))

  n_forks <- length(forks)
  rows <- lapply(forks, function(f) {
    others <- setdiff(forks, f)
    shapley <- 0
    for (s in all_subsets(others)) {
      # Shapley weight: share of orderings in which exactly the forks in s
      # come before f
      order_weight <- factorial(length(s)) *
        factorial(n_forks - length(s) - 1) / factorial(n_forks)
      gain <- explained[[subset_key(c(s, f))]] - explained[[subset_key(s)]]
      shapley <- shapley + order_weight * gain
    }
    first <- explained[[subset_key(f)]]
    # numerical noise can push a zero slightly negative
    total <- max(explained[[subset_key(forks)]] -
                   explained[[subset_key(others)]], 0)
    data.frame(fork = f,
               n_options = length(unique(df[[f]])),
               sd_first = sqrt(first),
               sd_total = sqrt(total),
               var_first = first,
               var_shapley = shapley,
               var_total = total,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)

  share <- function(v) if (total_variance > 0) v / total_variance else NA_real_
  out$share_first <- share(out$var_first)
  out$share_shapley <- share(out$var_shapley)
  out$share_total <- share(out$var_total)
  rownames(out) <- NULL

  attr(out, "mean") <- sum(w * df$b)
  attr(out, "variance") <- total_variance
  attr(out, "sd") <- sqrt(total_variance)
  attr(out, "n_specs") <- nrow(df)
  attr(out, "measure") <- measure
  attr(out, "cell") <- df$cell_id[1]
  attr(out, "crossing") <- crossing
  attr(out, "complete_crossing") <- all(crossing$n_present ==
                                          crossing$n_possible)
  out
}

# Merge forks named in `combine` into single columns ("reml+aggregate").
combine_forks <- function(df, forks, combine) {
  if (is.null(combine)) return(list(df = df, forks = forks))
  if (!is.list(combine) || is.null(names(combine)) ||
      any(!nzchar(names(combine)))) {
    stop("`combine` must be a named list (new name -> fork names).",
         call. = FALSE)
  }
  members <- unlist(combine, use.names = FALSE)
  if (anyDuplicated(members)) {
    stop("`combine`: a fork can be merged into one decision only.",
         call. = FALSE)
  }
  for (new_name in names(combine)) {
    parts <- combine[[new_name]]
    # forks that do not vary in this cell add nothing; merge what does
    parts <- intersect(parts, forks)
    if (length(parts) == 0) next
    if (new_name %in% setdiff(names(df), parts)) {
      stop("`combine`: \"", new_name, "\" is already a column of the ",
           "results; choose another name.", call. = FALSE)
    }
    df[[new_name]] <- do.call(paste, c(df[parts], sep = "+"))
    forks <- c(setdiff(forks, parts), new_name)
  }
  list(df = df, forks = forks)
}

# For every pair of forks: how many option combinations exist, out of how
# many possible, and which options of one fork are tied to a single option
# of the other (with their number of specifications, so a tie caused by one
# surviving specification is recognizable as such).
fork_crossing <- function(df, forks) {
  empty <- data.frame(fork_a = character(), fork_b = character(),
                      n_present = integer(), n_possible = integer(),
                      aliased = logical(), tied_options = character(),
                      stringsAsFactors = FALSE)
  if (length(forks) < 2) return(empty)
  pairs <- utils::combn(forks, 2, simplify = FALSE)
  out <- lapply(pairs, function(p) {
    counts <- table(df[[p[1]]], df[[p[2]]])
    present <- counts > 0
    tied_a <- rownames(present)[rowSums(present) == 1]
    tied_b <- colnames(present)[colSums(present) == 1]
    label <- function(fork, options, n) {
      if (length(options) == 0) return(character())
      sprintf("%s = %s: %d spec%s", fork, options, n,
              ifelse(n == 1, "", "s"))
    }
    tied <- c(label(p[1], tied_a, rowSums(counts)[tied_a]),
              label(p[2], tied_b, colSums(counts)[tied_b]))
    incomplete <- sum(present) < length(present)
    data.frame(fork_a = p[1], fork_b = p[2],
               n_present = sum(present), n_possible = length(present),
               # a pair is only aliased if the crossing is incomplete; in a
               # full crossing no option is tied to a single partner
               aliased = length(tied) > 0 && incomplete,
               tied_options = if (incomplete) {
                 paste(tied, collapse = ", ")
               } else {
                 ""
               },
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

all_subsets <- function(x) {
  out <- list(character())
  for (size in seq_along(x)) {
    out <- c(out, utils::combn(x, size, simplify = FALSE))
  }
  out
}

# The empty set needs a non-empty key: R cannot look up a list element
# named "".
subset_key <- function(s) {
  if (length(s) == 0) return("<none>")
  paste(sort(s), collapse = "\r")
}

# Weighted variance of the mean estimate within each combination of the
# forks in `s`; zero for the empty set.
explained_variance <- function(df, w, s) {
  if (length(s) == 0) return(0)
  key <- do.call(paste, c(df[s], sep = "\r"))
  group_mean <- tapply(w * df$b, key, sum) / tapply(w, key, sum)
  weighted_variance(as.numeric(group_mean[key]), w)
}

#' Split a domain's divergence into between-question and within-question
#'
#' Uses the law of total variance under a declared measure: the spread of
#' estimates across a domain is the spread of the cell means (different
#' clinical questions give different answers) plus the average spread
#' within cells (different defensible analyses of the same question give
#' different answers). Both parts are reported as standard deviations in
#' effect-size units; the share is secondary. This compares spreads; it
#' never averages effects across cells.
#'
#' The cells must not overlap. A cell such as "any control" contains the
#' same studies as the waitlist and care-as-usual cells, so it sits near
#' their middle by construction and would shrink the between-question
#' spread. Overlapping cells are refused. \code{\link{disjoint_cells}}
#' drops the pooled cells that contain a more specific one; if the remaining
#' cells still overlap partly, choose among them with \code{cells}.
#'
#' @param result An \code{mv_grid_result}.
#' @param cells Character vector of cell ids to compare. Default:
#'   \code{disjoint_cells(result)}.
#' @param cell_weights Optional named numeric vector (names = cell ids)
#'   giving the weight of each clinical question. Default: equal. The
#'   number of specifications in a cell is deliberately not used.
#' @param measure Passed to \code{\link{spec_weights}} for the
#'   within-cell weights.
#' @return List with \code{cells} (cell_id, weight, mean, sd_within,
#'   n_specs), \code{sd_between}, \code{sd_within}, \code{sd_total},
#'   \code{between_share}, and \code{measure}.
#' @examples
#' \dontrun{
#' partition_divergence(result)
#' }
#' @export
partition_divergence <- function(result,
                                 cells = NULL,
                                 cell_weights = NULL,
                                 measure = c("declared", "options", "paths")) {
  stopifnot(inherits(result, "mv_grid_result"))
  measure <- match.arg(measure)
  if (is.null(cells)) cells <- disjoint_cells(result)

  overlapping <- overlapping_cell_pairs(result, cells)
  if (nrow(overlapping) > 0) {
    stop("These cells share studies, so their means are not separate ",
         "answers: ",
         paste(paste(overlapping$cell_a, overlapping$cell_b, sep = " / "),
               collapse = "; "),
         ". Neither cell contains the other, so which one to keep is a ",
         "substantive choice: pass the cells to compare in `cells`.",
         call. = FALSE)
  }

  df <- spec_weights(result, measure = measure, cell = cells)
  present <- intersect(cells, unique(df$cell_id))
  if (length(present) < 2) {
    stop("At least two non-overlapping cells with converged ",
         "specifications are needed to compare questions; found ",
         length(present), ". This domain has a single separable clinical ",
         "question, so there is no between-question spread to report.",
         call. = FALSE)
  }

  if (is.null(cell_weights)) {
    cell_weights <- stats::setNames(rep(1, length(present)), present)
  }
  if (is.null(names(cell_weights)) || !all(present %in% names(cell_weights)) ||
      any(cell_weights[present] <= 0)) {
    stop("`cell_weights` must be positive and named by cell id for: ",
         paste(present, collapse = ", "), call. = FALSE)
  }
  cell_w <- cell_weights[present] / sum(cell_weights[present])

  cell_table <- do.call(rbind, lapply(present, function(id) {
    d <- df[df$cell_id == id, , drop = FALSE]
    data.frame(cell_id = id,
               weight = unname(cell_w[[id]]),
               mean = sum(d$weight * d$b),
               sd_within = sqrt(weighted_variance(d$b, d$weight)),
               n_specs = nrow(d),
               stringsAsFactors = FALSE)
  }))

  var_between <- weighted_variance(cell_table$mean, cell_table$weight)
  var_within <- sum(cell_table$weight * cell_table$sd_within^2)
  var_total <- var_between + var_within

  list(
    cells = cell_table,
    sd_between = sqrt(var_between),
    sd_within = sqrt(var_within),
    sd_total = sqrt(var_total),
    between_share = if (var_total > 0) var_between / var_total else NA_real_,
    measure = measure
  )
}

#' Estimand cells that do not share studies
#'
#' A cell such as "any control" pools the studies of the waitlist and
#' care-as-usual cells. A pooled cell is dropped when a more specific cell
#' inside it exists: one whose studies are a subset of the pooled cell's on
#' every question-changing fork. A pooled cell with nothing more specific
#' inside it is kept, because it is then the only answer to its question
#' (e.g. care-as-usual with any intervention, when no single intervention
#' has enough care-as-usual trials).
#'
#' The cells returned can still overlap partially without one containing
#' the other; \code{\link{partition_divergence}} checks for that and
#' refuses. A domain may also be left with a single cell, in which case it
#' has only one separable clinical question and no between-question spread
#' to report.
#'
#' @param result An \code{mv_grid_result}.
#' @return Character vector of cell ids (those with converged inference
#'   specifications).
#' @examples
#' \dontrun{
#' disjoint_cells(result)
#' }
#' @export
disjoint_cells <- function(result) {
  stopifnot(inherits(result, "mv_grid_result"))
  df <- result$results
  df <- df[df$layer == "inference", , drop = FALSE]
  forks <- question_forks(result, df)
  cell_ids <- unique(df$cell_id)
  if (length(forks) == 0 || length(cell_ids) < 2) return(cell_ids)

  # one row per cell with its level on each question-changing fork
  cell_levels <- unique(df[, c("cell_id", forks), drop = FALSE])

  # does cell `outer` contain cell `inner`? On every fork the inner level's
  # data values must all belong to the outer level, and on at least one
  # fork the outer level must be strictly larger.
  contains <- function(outer, inner) {
    subset_on_all <- TRUE
    strictly_larger <- FALSE
    for (f in forks) {
      values <- level_values(result, f)
      outer_values <- values[[outer[[f]]]]
      inner_values <- values[[inner[[f]]]]
      if (!all(inner_values %in% outer_values)) subset_on_all <- FALSE
      if (length(outer_values) > length(inner_values)) strictly_larger <- TRUE
    }
    subset_on_all && strictly_larger
  }

  is_pooled <- vapply(seq_len(nrow(cell_levels)), function(i) {
    others <- setdiff(seq_len(nrow(cell_levels)), i)
    any(vapply(others, function(j) {
      contains(cell_levels[i, , drop = FALSE], cell_levels[j, , drop = FALSE])
    }, logical(1)))
  }, logical(1))

  cell_levels$cell_id[!is_pooled]
}

question_forks <- function(result, df) {
  dm <- attr(result$grid, "decision_map")
  intersect(names(dm)[dm == "changes_question"], names(df))
}

# Data values behind each level of a fork, as materialized at validation
# (adaptive forks only know their levels then).
level_values <- function(result, fork_name) {
  materialized <- attr(result$grid, "validation")$levels[[fork_name]]
  if (!is.null(materialized)) return(materialized)
  attr(result$grid, "config")$forks[[fork_name]]$levels
}

# Two cells overlap when, on every question-changing fork, their levels
# share at least one data value (identical levels trivially do).
overlapping_cell_pairs <- function(result, cells) {
  empty <- data.frame(cell_a = character(), cell_b = character(),
                      stringsAsFactors = FALSE)
  df <- result$results
  df <- df[df$layer == "inference" & df$cell_id %in% cells, , drop = FALSE]
  forks <- question_forks(result, df)
  if (length(cells) < 2 || length(forks) == 0) return(empty)

  # one row per cell with its level on each question-changing fork
  cell_levels <- unique(df[, c("cell_id", forks), drop = FALSE])
  pairs <- utils::combn(cell_levels$cell_id, 2, simplify = FALSE)
  hits <- lapply(pairs, function(p) {
    a <- cell_levels[cell_levels$cell_id == p[1], , drop = FALSE]
    b <- cell_levels[cell_levels$cell_id == p[2], , drop = FALSE]
    shares_values <- vapply(forks, function(f) {
      values <- level_values(result, f)
      length(intersect(values[[a[[f]]]], values[[b[[f]]]])) > 0
    }, logical(1))
    if (all(shares_values)) {
      data.frame(cell_a = p[1], cell_b = p[2], stringsAsFactors = FALSE)
    } else {
      NULL
    }
  })
  hits <- hits[!vapply(hits, is.null, logical(1))]
  if (length(hits) == 0) empty else do.call(rbind, hits)
}

#' Every way to carve a domain into non-overlapping clinical questions
#'
#' Which cells to compare is itself a decision. A domain with a waitlist
#' cell for one intervention and two partly overlapping pooled cells can be
#' carved into separate questions in more than one defensible way, and the
#' between-question spread can depend almost entirely on which way is
#' chosen. Instead of picking one, this function lists them all: every set
#' of cells in which no two cells share studies and to which no further
#' cell could be added without creating an overlap.
#'
#' All cells with converged specifications are candidates, including pooled
#' cells such as "any control". A set may therefore mix levels of detail
#' (waitlist with any intervention next to care-as-usual split by
#' intervention). Sets with a single cell are left out, because one
#' question has no between-question spread.
#'
#' @param result An \code{mv_grid_result}.
#' @param max_cells Refuse to enumerate when the result has more cells than
#'   this; the number of candidate sets grows quickly with the number of
#'   cells.
#' @return List of character vectors of cell ids, one per set, ordered from
#'   most to fewest cells.
#' @seealso \code{\link{partition_divergence_sets}}
#' @examples
#' \dontrun{
#' disjoint_cell_sets(result)
#' }
#' @export
disjoint_cell_sets <- function(result, max_cells = 25) {
  stopifnot(inherits(result, "mv_grid_result"))
  df <- result$results
  cells <- unique(df$cell_id[df$layer == "inference"])
  if (length(cells) > max_cells) {
    stop("The result has ", length(cells), " cells; enumerating every set ",
         "of non-overlapping cells is limited to ", max_cells,
         ". Raise `max_cells` or pass your own sets to ",
         "partition_divergence_sets().", call. = FALSE)
  }
  if (length(cells) < 2) return(list())

  pairs <- overlapping_cell_pairs(result, cells)
  overlaps <- function(a, b) {
    any((pairs$cell_a == a & pairs$cell_b == b) |
          (pairs$cell_a == b & pairs$cell_b == a))
  }
  compatible_with_all <- function(cell, chosen) {
    !any(vapply(chosen, function(other) overlaps(cell, other), logical(1)))
  }

  sets <- list()
  # Walk through the cells in order. Each cell is either taken (then every
  # later cell overlapping it is out) or skipped. A finished set is kept
  # only if it is maximal: no cell left outside could still be added.
  extend <- function(chosen, remaining) {
    if (length(remaining) == 0) {
      outside <- setdiff(cells, chosen)
      addable <- vapply(outside, compatible_with_all, logical(1),
                        chosen = chosen)
      if (length(chosen) >= 2 && !any(addable)) {
        sets[[length(sets) + 1]] <<- chosen
      }
      return(invisible(NULL))
    }
    cell <- remaining[1]
    rest <- remaining[-1]
    still_free <- rest[vapply(rest, function(other) !overlaps(cell, other),
                              logical(1))]
    extend(c(chosen, cell), still_free)
    extend(chosen, rest)
    invisible(NULL)
  }
  extend(character(), cells)

  sets[order(-vapply(sets, length, integer(1)))]
}

#' The between/within split under every valid set of cells
#'
#' Runs \code{\link{partition_divergence}} once per set of non-overlapping
#' cells and reports the results side by side with their range. Treats the
#' choice of cells as a fork: if the between-question share is similar
#' under every set, the choice does not matter; if it ranges widely, the
#' share is mostly a statement about which cells were compared, and the
#' range is the honest result.
#'
#' Clinical questions are weighted equally within each set.
#'
#' @param result An \code{mv_grid_result}.
#' @param cell_sets List of character vectors of cell ids. Default:
#'   \code{disjoint_cell_sets(result)}.
#' @param measure Passed to \code{\link{spec_weights}}.
#' @return Data frame with one row per set: set, n_cells, cells (ids joined
#'   by " ; "), sd_between, sd_within, sd_total, between_share. A set that
#'   cannot be evaluated (for example because a cell has no converged
#'   specification) has \code{NA} values. Attribute \code{range}: minimum,
#'   median and maximum of the four quantities across sets.
#' @examples
#' \dontrun{
#' splits <- partition_divergence_sets(result)
#' attr(splits, "range")
#' }
#' @export
partition_divergence_sets <- function(result,
                                      cell_sets = NULL,
                                      measure = c("declared", "options",
                                                  "paths")) {
  stopifnot(inherits(result, "mv_grid_result"))
  measure <- match.arg(measure)
  if (is.null(cell_sets)) cell_sets <- disjoint_cell_sets(result)
  if (!is.list(cell_sets) || length(cell_sets) == 0) {
    stop("No set of at least two non-overlapping cells exists: this domain ",
         "has a single separable clinical question.", call. = FALSE)
  }

  quantities <- c("sd_between", "sd_within", "sd_total", "between_share")
  rows <- lapply(seq_along(cell_sets), function(i) {
    cells <- cell_sets[[i]]
    split <- tryCatch(
      partition_divergence(result, cells = cells, measure = measure),
      error = function(e) NULL)
    # a set only counts if every one of its cells could be evaluated;
    # otherwise it would silently become a different, smaller set
    complete <- !is.null(split) && nrow(split$cells) == length(cells)
    values <- if (complete) {
      unlist(split[quantities])
    } else {
      stats::setNames(rep(NA_real_, length(quantities)), quantities)
    }
    data.frame(set = i, n_cells = length(cells),
               cells = paste(cells, collapse = " ; "),
               as.list(values), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL

  attr(out, "range") <- do.call(rbind, lapply(quantities, function(q) {
    v <- out[[q]][!is.na(out[[q]])]
    data.frame(quantity = q,
               min = if (length(v)) min(v) else NA_real_,
               median = if (length(v)) stats::median(v) else NA_real_,
               max = if (length(v)) max(v) else NA_real_,
               n_sets = length(v), stringsAsFactors = FALSE)
  }))
  attr(out, "measure") <- measure
  out
}
