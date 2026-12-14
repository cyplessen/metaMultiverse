#' Run Multiverse Meta-Analysis
#'
#' Executes meta-analyses across all specifications from a multiverse setup.
#' Handles specification failures gracefully and captures warnings for review.
#'
#' @param spec_output Output from \code{\link{create_multiverse_specifications}} containing
#'   specifications and metadata. Legacy support for direct specifications data frame
#'   (deprecated).
#' @param verbose Logical. Print progress messages and summary. Default: FALSE
#' @param progress Logical. Display progress bar. Default: TRUE
#'
#' @return Object of class \code{multiverse_result} containing:
#' \describe{
#'   \item{results}{Data frame with one row per unique meta-analysis, including:
#'     \itemize{
#'       \item \code{b}: Effect size estimate
#'       \item \code{ci.lb}, \code{ci.ub}: 95\% confidence interval
#'       \item \code{pval}: P-value (NA for Bayesian methods)
#'       \item \code{k}: Number of effect sizes in the subset (kept for
#'         backward compatibility; identical to \code{n_es})
#'       \item \code{k_studies}: Number of unique studies in the subset
#'       \item \code{n_es}: Number of effect sizes in the subset
#'       \item \code{set}: Effect size IDs included
#'       \item \code{full_set}: Binary (1 = all studies, 0 = subset)
#'       \item All which/how factor columns
#'       \item \code{multiverse_id}: Identifier for separate multiverses
#'     }
#'   }
#'   \item{multiverse_warnings}{Character vector of warnings/errors}
#'   \item{n_warnings}{Total warning count}
#'   \item{n_attempted}{Specifications attempted}
#'   \item{n_successful}{Specifications that produced an estimate}
#'   \item{n_no_estimate}{Specifications that ran but produced no usable
#'     estimate (for example a failed fit). Each one is listed with its reason
#'     in \code{multiverse_warnings}.}
#'   \item{n_final}{Unique results after deduplication. Duplicates are removed
#'     within each multiverse, never across multiverses.}
#'   \item{factor_groups}{Custom grouping definitions}
#'   \item{specifications}{Original specification grid}
#'   \item{data}{Original dataset}
#' }
#'
#' @details
#' For each specification, the function:
#' \enumerate{
#'   \item Filters data based on which factors
#'   \item Handles dependencies (aggregate/model/select)
#'   \item Applies the meta-analytic method
#'   \item Captures results or errors
#' }
#'
#' Specifications that pool the same effect sizes with the same method and
#' dependency handling give the same result and are kept once. This is done
#' within each \code{multiverse_id}: multiverses that overlap (for example
#' "one subgroup" and "all studies" on one N-type factor, when a second factor
#' then selects the same studies in both) each keep their full set of
#' specifications.
#'
#' Failed specifications don't stop execution. Access warnings via
#' \code{result$multiverse_warnings} for debugging.
#'
#' @examples
#' # Simulated data with a known true effect, so the example runs anywhere
#' dat <- simulate_multiverse_data(n_studies = 30, seed = 1)
#'
#' # Complete pipeline
#' results <- dat |>
#'   check_data_multiverse() |>
#'   define_factors(
#'     Format = "format",
#'     Comparator = list("comparator",
#'                       decision = "U",
#'                       groups = list(
#'                         inactive = c("wl", "cau"),
#'                         all = c("wl", "cau", "other")
#'                       ))
#'   ) |>
#'   create_multiverse_specifications(ma_methods = c("reml", "fe"),
#'                                    dependencies = "aggregate") |>
#'   run_multiverse_analysis(verbose = TRUE, progress = FALSE)
#'
#' # Check warnings
#' results$multiverse_warnings
#'
#' @seealso
#' \code{\link{define_factors}} for factor setup
#' \code{\link{create_multiverse_specifications}} for specification generation
#' \code{\link{plot_spec_curve}}, \code{\link{plot_voe}} for visualization
#'
#' @export
run_multiverse_analysis <- function(spec_output, verbose = FALSE, progress = TRUE) {

  # Handle both direct specifications and full output
  if (inherits(spec_output, "data.frame")) {
    # Legacy: direct specifications data frame
    specifications <- spec_output
    data <- NULL
    factor_groups <- attr(specifications, "factor_groups")
    warning("Direct specification input is deprecated. Use create_multiverse_specifications() output.")
  } else if (inherits(spec_output, "list") && "specifications" %in% names(spec_output)) {
    # New: output from create_multiverse_specifications
    specifications <- spec_output$specifications
    factor_setup <- spec_output$factor_setup
    data <- factor_setup$data
    factor_groups <- factor_setup$factor_groups
  } else {
    stop("Input must be output from create_multiverse_specifications()")
  }

  # Validate we have what we need
  if (is.null(data)) {
    stop("Cannot find data. Use the full pipeline starting with define_factors()")
  }

  # Input validation
  if (!inherits(data, "data.frame")) stop("'data' must be a data frame")
  if (!inherits(specifications, "data.frame")) stop("'specifications' must be a data frame")
  if (nrow(specifications) == 0) stop("'specifications' cannot be empty")

  # Check for factor_groups in specifications attributes if not provided
  if (is.null(factor_groups)) {
    factor_groups <- attr(specifications, "factor_groups")
  }

  # Unvalidated-data warning
  if (is.null(attr(data, "multiverse_validated"))) {
    warning("Data appears unvalidated. Consider running check_data_multiverse() first.")
  }

  multiverse_warnings <- character(0)
  n_specs <- nrow(specifications)

  # A result row is only usable if these are all present. The same rule is
  # applied when a specification is recorded as "no estimate" and when rows
  # are removed from the results, so the two can never disagree.
  core_vars <- c("b", "ci.lb", "ci.ub", "k", "set")
  n_no_estimate <- 0L

  if (verbose) {
    cat("[*] Starting multiverse analysis...\n")
    if (!is.null(factor_groups) && length(factor_groups) > 0) {
      cat("   Using custom factor groupings for", length(factor_groups), "factors\n")
    }
  }

  if (progress) {
    pb <- txtProgressBar(min = 0, max = n_specs, style = 3, width = 60, char = "=")
  }

  # Main analysis loop
  results <- lapply(seq_len(n_specs), function(i) {
    if (progress) setTxtProgressBar(pb, i)

    spec_i <- specifications[i, , drop = FALSE]
    spec_info <- paste0("[dep=", spec_i$dependency, ", method=", spec_i$ma_method, "]")

    # Estimators report a failed fit with message() and return NA. The last
    # such message is kept so the reason can be recorded next to the
    # specification; the message itself is still shown as before.
    estimator_message <- NULL

    spec_result <- tryCatch({
      withCallingHandlers({
        general_multiverse(i, data, specifications, factor_groups)
      },
      message = function(m) {
        estimator_message <<- trimws(conditionMessage(m))
      },
      warning = function(w) {
        multiverse_warnings <<- c(
          multiverse_warnings,
          paste0("Spec ", i, " ", spec_info, ": warning: ", w$message)
        )
        invokeRestart("muffleWarning")
      })
    },
    error = function(e) {
      multiverse_warnings <<- c(
        multiverse_warnings,
        paste0("Spec ", i, " ", spec_info, ": FAILED: ", e$message)
      )
      if (verbose) {
        cat(sprintf("\n[!] Specification %d %s failed: %s\n",
                    i, spec_info, e$message))
      }
      NULL
    })

    # A specification that ran but gave no usable estimate used to disappear
    # from the results without any record. It is now listed with its reason.
    if (!is.null(spec_result) &&
        !all(stats::complete.cases(spec_result[, core_vars, drop = FALSE]))) {
      n_no_estimate <<- n_no_estimate + 1L
      reason <- if (is.null(estimator_message)) {
        "the estimator returned no finite estimate or confidence interval"
      } else {
        estimator_message
      }
      multiverse_warnings <<- c(
        multiverse_warnings,
        paste0("Spec ", i, " ", spec_info, ": no estimate: ", reason)
      )
    }

    spec_result
  })

  if (progress) close(pb)

  # Process results
  successes <- results[!sapply(results, is.null)]
  if (length(successes) == 0) {
    warning(sprintf("All %d specifications failed. Check your data and specifications.", n_specs))
    return(structure(
      list(
        results = NULL,
        multiverse_warnings = multiverse_warnings,
        n_warnings = length(multiverse_warnings),
        n_attempted = n_specs,
        n_successful = 0,
        n_no_estimate = n_no_estimate,
        n_final = 0,
        factor_groups = factor_groups,
        specifications = specifications,
        data = data
      ),
      class = "multiverse_result"
    ))
  }

  # Combine and clean results
  final_df <- do.call(rbind, successes)
  full_set_val <- paste(data$es_id, collapse = ",")
  final_df$full_set <- as.numeric(final_df$set == full_set_val)

  final_df <- final_df[complete.cases(final_df[, core_vars]), ]

  # k_studies and n_es were added in 0.4.1. They are moved to the end so that
  # every column that existed before keeps its position.
  new_cols <- intersect(c("k_studies", "n_es"), names(final_df))
  final_df <- final_df[, c(setdiff(names(final_df), new_cols), new_cols),
                       drop = FALSE]

  # Two specifications are duplicates when they pool the same effect sizes
  # with the same method and dependency handling inside the same multiverse
  # (for example a custom group and "total_" selecting the same studies).
  # multiverse_id is part of the key because multiverses answer different
  # questions and are reported separately: when two of them select the same
  # studies, each one must keep its own row. Without it, the multiverse that
  # comes later in the grid silently lost every specification it shares with
  # an earlier one.
  dup_key <- c("multiverse_id", "b", "set", "ma_method", "dependency")
  final_df <- final_df[!duplicated(final_df[, dup_key]), ]

  # Create final result object (only once!)
  result <- structure(
    list(
      results = final_df,
      multiverse_warnings = multiverse_warnings,
      n_warnings = length(multiverse_warnings),
      n_attempted = n_specs,
      n_successful = length(successes) - n_no_estimate,
      n_no_estimate = n_no_estimate,
      n_final = nrow(final_df),
      factor_groups = factor_groups,
      specifications = specifications,
      data = data
    ),
    class = "multiverse_result"
  )

  if (verbose) {
    cat("\n[OK] Multiverse analysis completed!\n")
    cat("   Results:", nrow(final_df), "unique meta-analyses\n")
    cat("   Warnings:", length(multiverse_warnings), "\n")
    cat("   No estimate:", n_no_estimate, "specifications\n")
    cat("   Success rate:",
        round(100 * (length(successes) - n_no_estimate) / n_specs, 1), "%\n")
    if (length(multiverse_warnings) > 0) {
      cat("\n[i] Access warnings with: result$multiverse_warnings\n")
    }
  }

  return(result)
}
