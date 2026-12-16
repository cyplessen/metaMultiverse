# ABOUTME: The declared measure over specifications. spec_weights() turns the
# ABOUTME: per-fork option weights declared in fork() into one weight per
# ABOUTME: specification, so summaries no longer depend silently on how many
# ABOUTME: specification paths happen to exist.

#' Specification weights under a declared measure
#'
#' Every summary of a multiverse (a median, a spread, a share above a
#' threshold) is a summary under some weighting of the specifications.
#' Counting each surviving specification once is one such weighting, but an
#' accidental one: an option that can be combined with more other options,
#' or that loses fewer specifications to attrition, gets more say. This
#' function makes the weighting explicit and swappable.
#'
#' Weights are computed within each estimand cell and sum to 1 per cell, so
#' they never pool across clinical questions (two-layer rule).
#'
#' Three measures are available:
#' \describe{
#'   \item{\code{"declared"}}{Uses the \code{weights} and \code{groups}
#'     declared in \code{\link{fork}}; forks without a declaration are
#'     uniform over their options.}
#'   \item{\code{"options"}}{Uniform over the options of every fork,
#'     ignoring declarations.}
#'   \item{\code{"paths"}}{Every surviving specification counts once. This
#'     reproduces the unweighted summaries.}
#' }
#'
#' For \code{"declared"} and \code{"options"} the weight of a specification
#' is built fork by fork, in the order given by \code{fork_order}: the mass
#' is split among the options of the first fork, then, within each option,
#' among the options of the next fork that actually occur together with it,
#' and so on. When every combination exists this is simply the product of
#' the option weights. When some combinations do not exist (an estimator
#' that cannot be paired with a dependency strategy, or a specification
#' lost to too few studies), the mass of the missing option goes to its
#' surviving siblings rather than vanishing. How far the realized weights
#' drift from the declared ones is reported in the \code{"marginals"}
#' attribute, so the redistribution is visible.
#'
#' The alternative would be to rake the weights until every fork's realized
#' marginals match the declared ones. That was not chosen because a nearly
#' extinct option (one surviving specification) would then carry its full
#' declared weight on a single estimate.
#'
#' @param result An \code{mv_grid_result}.
#' @param measure \code{"declared"}, \code{"options"}, or \code{"paths"}.
#' @param cell Optional estimand cell id; default all cells, each weighted
#'   separately.
#' @param fork_order Optional character vector of fork names fixing the
#'   order in which the mass is split. Default: data forks first, then
#'   analysis forks, each in config order (data are selected before they
#'   are analyzed). The order only matters where combinations are missing.
#' @return The inference-layer result rows with an added \code{weight}
#'   column (sums to 1 within each cell). Attributes: \code{measure},
#'   \code{fork_order}, and \code{marginals}, a data frame with columns
#'   cell_id, fork, option, declared, realized, n_specs.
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
#' weighted <- spec_weights(result, measure = "declared")
#' attr(weighted, "marginals")
#' @export
spec_weights <- function(result,
                         measure = c("declared", "options", "paths"),
                         cell = NULL,
                         fork_order = NULL) {
  stopifnot(inherits(result, "mv_grid_result"))
  measure <- match.arg(measure)

  df <- result$results
  df <- df[df$layer == "inference", , drop = FALSE]
  if (!is.null(cell)) df <- df[df$cell_id %in% cell, , drop = FALSE]
  if (nrow(df) == 0) {
    stop("No converged inference specifications to weight.", call. = FALSE)
  }

  forks <- within_cell_forks(result, df)
  fork_order <- resolve_fork_order(result, forks, fork_order)

  df$weight <- NA_real_
  marginals <- list()
  for (cell_id in unique(df$cell_id)) {
    rows <- which(df$cell_id == cell_id)
    cell_df <- df[rows, , drop = FALSE]
    # only forks that still vary in THIS cell split the mass
    cell_forks <- fork_order[vapply(fork_order, function(f) {
      length(unique(cell_df[[f]])) > 1
    }, logical(1))]

    declared <- lapply(cell_forks, function(f) {
      declared_option_weights(result, f, unique(cell_df[[f]]), measure)
    })
    names(declared) <- cell_forks

    if (measure == "paths" || length(cell_forks) == 0) {
      w <- rep(1 / nrow(cell_df), nrow(cell_df))
    } else {
      w <- split_mass(cell_df, cell_forks, declared)
    }
    df$weight[rows] <- w

    for (f in cell_forks) {
      realized <- tapply(w, cell_df[[f]], sum)
      marginals[[length(marginals) + 1]] <- data.frame(
        cell_id = cell_id, fork = f, option = names(realized),
        declared = unname(declared[[f]][names(realized)]),
        realized = as.numeric(realized),
        n_specs = as.integer(table(cell_df[[f]])[names(realized)]),
        stringsAsFactors = FALSE
      )
    }
  }

  attr(df, "measure") <- measure
  attr(df, "fork_order") <- fork_order
  attr(df, "marginals") <- if (length(marginals)) {
    do.call(rbind, marginals)
  } else {
    NULL
  }
  df
}

# Forks that can vary inside an estimand cell: everything that is neither
# question-changing (those define the cells) nor indefensible (bias layer).
within_cell_forks <- function(result, df) {
  dm <- attr(result$grid, "decision_map")
  candidates <- names(dm)[!dm %in% c("changes_question", "indefensible")]
  candidates <- intersect(candidates, names(df))
  candidates[vapply(candidates, function(f) {
    !anyNA(df[[f]]) && length(unique(df[[f]])) > 1
  }, logical(1))]
}

resolve_fork_order <- function(result, forks, fork_order) {
  if (!is.null(fork_order)) {
    unknown <- setdiff(fork_order, forks)
    if (length(unknown) > 0) {
      stop("`fork_order` names fork(s) that do not vary within cells: ",
           paste(unknown, collapse = ", "), call. = FALSE)
    }
    return(c(fork_order, setdiff(forks, fork_order)))
  }
  config <- attr(result$grid, "config")
  types <- vapply(forks, function(f) config$forks[[f]]$type, character(1))
  c(forks[types == "data"], forks[types != "data"])
}

# Declared weight of each option of one fork, normalized over the options
# that are present. "paths" has no declared weights; uniform is returned so
# the marginals table still has a reference column.
declared_option_weights <- function(result, fork_name, options, measure) {
  f <- attr(result$grid, "config")$forks[[fork_name]]
  uniform <- stats::setNames(rep(1 / length(options), length(options)),
                             options)
  if (measure != "declared") return(uniform)

  if (!is.null(f$weights)) {
    missing_options <- setdiff(options, names(f$weights))
    if (length(missing_options) > 0) {
      stop("fork \"", fork_name, "\": no declared weight for level(s) ",
           paste(missing_options, collapse = ", "), ".", call. = FALSE)
    }
    w <- f$weights[options]
    return(w / sum(w))
  }

  if (!is.null(f$groups)) {
    # each level's group; ungrouped levels are groups of their own
    group_of <- stats::setNames(options, options)
    for (g in names(f$groups)) {
      members <- intersect(f$groups[[g]], options)
      group_of[members] <- paste0("group:", g)
    }
    n_groups <- length(unique(group_of))
    group_size <- table(group_of)[group_of]
    w <- stats::setNames(1 / (n_groups * as.numeric(group_size)), options)
    return(w)
  }

  uniform
}

# Split the mass fork by fork. At each fork the declared weights are
# renormalized over the options that occur in the rows reached so far, which
# is what hands a missing option's mass to its surviving siblings.
split_mass <- function(cell_df, forks, declared) {
  w <- numeric(nrow(cell_df))
  assign_mass <- function(rows, mass, depth) {
    if (depth > length(forks)) {
      # rows identical on all forks (should be one) share what is left
      w[rows] <<- mass / length(rows)
      return(invisible(NULL))
    }
    f <- forks[depth]
    present <- unique(cell_df[[f]][rows])
    option_w <- declared[[f]][present]
    option_w <- option_w / sum(option_w)
    for (option in present) {
      assign_mass(rows[cell_df[[f]][rows] == option],
                  mass * option_w[[option]], depth + 1)
    }
    invisible(NULL)
  }
  assign_mass(seq_len(nrow(cell_df)), 1, 1)
  w
}

# Weighted quantile as the inverse of the weighted distribution function:
# the smallest value whose cumulative weight reaches p. With equal weights
# this is the type-1 sample quantile, not R's default type 7.
weighted_quantile <- function(x, w, p) {
  ord <- order(x)
  cum <- cumsum(w[ord]) / sum(w)
  # tolerance so that an exact cumulative weight of p is not missed by
  # floating point noise
  x[ord][which(cum >= p - 1e-12)[1]]
}

weighted_variance <- function(x, w) {
  w <- w / sum(w)
  sum(w * (x - sum(w * x))^2)
}
