#' Validate Data for Multiverse Meta-Analysis
#'
#' Validates dataset structure and content for multiverse analysis compatibility.
#' Checks required columns, data types, unique identifiers, and data quality.
#'
#' @param data Data frame to validate. Must contain study-level and effect size data
#'   in either metafor format (yi/vi) or metaPsyTools format (.g/.g_se).
#'
#' @return The input data frame (invisibly) with validation attributes added.
#'   Compatible with pipe operations. Data will contain both yi/vi (metafor format)
#'   and .g/.g_se (metaPsyTools format) for cross-package compatibility.
#'
#' @details
#' Performs comprehensive validation:
#'
#' \strong{Required columns (in either format):}
#' \itemize{
#'   \item \code{study}: Study identifier (character)
#'   \item \code{es_id}: Unique effect size ID (numeric) - auto-generated if missing
#'   \item \strong{Either} \code{yi}/\code{vi} (metafor) \strong{or} \code{.g}/\code{.g_se} (metaPsyTools)
#'   \item \code{wf_*}: Which factor columns (character)
#' }
#'
#' \strong{Data quality checks:}
#' \itemize{
#'   \item Unique \code{es_id} values
#'   \item Positive variances
#'   \item Finite numeric values
#'   \item Reasonable effect size ranges
#'   \item Consistency between \code{vi} and \code{sei} (if present)
#' }
#'
#' \strong{Warnings issued for:}
#' \itemize{
#'   \item Missing values in required columns
#'   \item Extreme effect sizes (|d| > 10)
#'   \item Unreasonably large Cohen's d (|d| > 2.5)
#'   \item Very large variances (> 100)
#'   \item Fewer than 3 studies
#' }
#'
#' \strong{Automatic Enhancements:}
#' \itemize{
#'   \item \strong{es_id auto-generation}: If missing, creates unique IDs using row numbers
#'   \item \strong{Bidirectional format conversion}:
#'     \itemize{
#'       \item If data has \code{yi}/\code{vi}: creates \code{.g} and \code{.g_se}
#'       \item If data has \code{.g}/\code{.g_se}: creates \code{yi} and \code{vi}
#'       \item If data has both: preserves both formats as-is
#'     }
#' }
#' After validation, all data will have both formats for cross-package compatibility.
#'
#' @examples
#' # Simulated data with a known true effect, so the example runs anywhere
#' dat <- simulate_multiverse_data(n_studies = 30, seed = 1)
#'
#' # Direct validation
#' validated_data <- check_data_multiverse(dat)
#'
#' # Pipeline usage
#' results <- dat |>
#'   check_data_multiverse() |>
#'   define_factors(Format = "format") |>
#'   create_multiverse_specifications(ma_methods = c("reml", "fe"),
#'                                    dependencies = "aggregate") |>
#'   run_multiverse_analysis(progress = FALSE)
#'
#' @seealso
#' \code{\link{define_factors}} for next step in pipeline
#'
#' @export
check_data_multiverse <- function(data) {
  # Input validation
  if (!is.data.frame(data)) {
    stop("Input 'data' must be a data.frame")
  }

  if (nrow(data) == 0) {
    stop("Input data is empty (0 rows)")
  }

  # === AUTO-GENERATE es_id IF MISSING ===
  # If es_id doesn't exist, create it as row numbers
  if (!"es_id" %in% names(data)) {
    data$es_id <- seq_len(nrow(data))
    message("Generated es_id column using row numbers (1 to ", nrow(data), ").")
  }

  # === BIDIRECTIONAL COMPATIBILITY LAYER ===
  # Support both metafor format (yi/vi) and metaPsyTools format (.g/.g_se)

  has_metafor <- all(c("yi", "vi") %in% names(data))
  has_metapsy <- all(c(".g", ".g_se") %in% names(data))

  # Convert between formats if needed
  if (!has_metafor && has_metapsy) {
    # metaPsyTools → metafor conversion
    data$yi <- data$.g
    data$vi <- data$.g_se^2
    message("Converted .g and .g_se to yi and vi for metaMultiverse compatibility.")
  } else if (has_metafor && !has_metapsy) {
    # metafor → metaPsyTools conversion (will be done later after validation)
    # We defer this to after validation to ensure yi/vi are valid first
  } else if (!has_metafor && !has_metapsy) {
    stop("Data must contain either yi/vi (metafor format) or .g/.g_se (metaPsyTools format)")
  }
  # If both formats exist, preserve them as-is

  # Required columns (now yi/vi should exist after conversion if needed)
  required_columns <- c(
    "study", "es_id", "yi", "vi"
  )

  # Dynamically detect wf columns (wf_1, wf_2, ...); the anchored pattern keeps
  # unrelated columns that merely start with "wf" out of the factor system
  wf_columns <- grep("^wf_[0-9]+$", colnames(data), value = TRUE)

  # Combine required and dynamically detected wf columns
  all_required_columns <- c(required_columns, wf_columns)

  # Check if all required columns are present
  missing_columns <- setdiff(all_required_columns, colnames(data))
  if (length(missing_columns) > 0) {
    stop(paste("Missing required columns:", paste(missing_columns, collapse = ", ")))
  }

  # Study identifiers are labels, not numbers. Datasets often code them as
  # integers or factors, which used to stop the check with a type error even
  # though nothing is wrong with the data. They are converted here, and the
  # user is told, so the rest of the package can rely on character labels.
  if ("study" %in% names(data) &&
      (is.numeric(data$study) || is.factor(data$study))) {
    message("Converted 'study' from ", class(data$study)[1],
            " to character. Study identifiers are treated as labels.")
    data$study <- as.character(data$study)
  }

  # Check data types
  expected_types <- list(
    study = "character",
    es_id = "numeric",
    yi = "numeric",
    vi = "numeric"
  )

  type_errors <- c()
  for (col in names(expected_types)) {
    if (col %in% names(data)) {
      actual_type <- class(data[[col]])[1]
      expected_type <- expected_types[[col]]

      if (expected_type == "character" && !is.character(data[[col]])) {
        type_errors <- c(type_errors, sprintf("Column '%s' is %s but should be character", col, actual_type))
      } else if (expected_type == "numeric" && !is.numeric(data[[col]])) {
        type_errors <- c(type_errors, sprintf("Column '%s' is %s but should be numeric", col, actual_type))
      }
    }
  }

  if (length(type_errors) > 0) {
    stop(paste("Data type errors found:\n", paste(type_errors, collapse = "\n")))
  }

  # Check unique es_id
  if (anyDuplicated(data$es_id)) {
    stop("Duplicate values found in 'es_id'. Each effect size must have a unique identifier.")
  }

  # Dynamic validation for wf variables (e.g., categorical levels)
  wf_errors <- c()
  for (wf_col in wf_columns) {
    if (!is.character(data[[wf_col]])) {
      actual_type <- class(data[[wf_col]])[1]
      wf_errors <- c(wf_errors, sprintf("Column '%s' is %s but should be character", wf_col, actual_type))
    }
  }

  if (length(wf_errors) > 0) {
    stop(paste("Which factor column errors:\n", paste(wf_errors, collapse = "\n")))
  }

  # Additional validation checks

  # Check for non-finite values in numeric columns
  numeric_cols <- c("yi", "vi")
  for (col in numeric_cols) {
    if (any(!is.finite(data[[col]]), na.rm = TRUE)) {
      non_finite_count <- sum(!is.finite(data[[col]]), na.rm = TRUE)
      stop(paste("Found", non_finite_count, "non-finite values (Inf, -Inf, NaN) in column", col))
    }
  }

  # Check for positive variances - make this an error since negative variances are impossible
  if (any(data$vi <= 0, na.rm = TRUE)) {
    negative_vi_count <- sum(data$vi <= 0, na.rm = TRUE)
    stop(paste("Found", negative_vi_count, "non-positive variance values. All variances must be positive."))
  }

  # Check for extremely large effect sizes (potential data entry errors)
  extreme_yi <- abs(data$yi) > 10
  if (any(extreme_yi, na.rm = TRUE)) {
    extreme_count <- sum(extreme_yi, na.rm = TRUE)
    warning(paste("Found", extreme_count, "effect sizes with absolute value > 10. Please verify these are correct."))
  }

  # Check for unreasonably large Cohen's d (common calculation error)
  large_d <- abs(data$yi) > 2.5
  if (any(large_d, na.rm = TRUE)) {
    large_d_count <- sum(large_d, na.rm = TRUE)
    warning(paste("Found", large_d_count, "unreasonably large d detected (|d| > 2.5). Check if SD and SE were confused when calculating SMD."))
  }

  # Check for extremely large variances (potential data entry errors)
  extreme_vi <- data$vi > 100
  if (any(extreme_vi, na.rm = TRUE)) {
    extreme_var_count <- sum(extreme_vi, na.rm = TRUE)
    warning(paste("Found", extreme_var_count, "variances > 100. Please verify these are correct."))
  }

  # Check for minimum number of studies
  n_studies <- length(unique(data$study))
  if (n_studies < 3) {
    warning(paste("Only", n_studies, "unique studies found. Meta-analysis typically requires at least 3 studies."))
  }

  # Check for studies with only one effect size each
  effects_per_study <- table(data$study)
  single_effect_studies <- sum(effects_per_study == 1)
  if (single_effect_studies == length(effects_per_study)) {
    message("All studies contribute exactly one effect size. Dependency handling may not be necessary.")
  } else if (single_effect_studies > 0) {
    message(paste(single_effect_studies, "studies contribute only one effect size,",
                  length(effects_per_study) - single_effect_studies, "studies contribute multiple effect sizes."))
  }

  # Check for missing values in required columns
  missing_values <- colSums(is.na(data[all_required_columns]))
  if (any(missing_values > 0)) {
    warning("Some required columns contain missing values:\n",
            paste(names(missing_values[missing_values > 0]),
                  missing_values[missing_values > 0],
                  sep = ": ", collapse = "\n"))
  }

  # Check for consistency between yi and vi (rough sanity check)
  if ("sei" %in% names(data)) {
    # If standard error is available, check consistency with variance
    sei_from_vi <- sqrt(data$vi)
    sei_diff <- abs(data$sei - sei_from_vi)
    large_diff <- sei_diff > 0.01 & !is.na(sei_diff)
    if (any(large_diff, na.rm = TRUE)) {
      warning(paste("Found", sum(large_diff, na.rm = TRUE),
                    "cases where sei and sqrt(vi) differ substantially. Please verify data consistency."))
    }
  }

  # === COMPLETE BIDIRECTIONAL COMPATIBILITY ===
  # Now that yi/vi are validated, create .g/.g_se if they don't exist

  if (!has_metapsy) {
    # metafor → metaPsyTools conversion (deferred from earlier)
    data$.g <- data$yi
    data$.g_se <- sqrt(data$vi)
    message("Added .g and .g_se columns for metaPsyTools compatibility.")
  }
  # Note: If data originally had .g/.g_se, yi/vi were already created at the top

  # Success message if all checks pass
  message("Data validation passed. Dataset is ready for multiverse analysis.")
  attr(data, "multiverse_validated") <- TRUE
  attr(data, "validation_timestamp") <- Sys.time()

  # Return data invisibly for piping
  invisible(data)
}
