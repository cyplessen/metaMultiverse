## tests/testthat/test-check_data_multiverse.R
## -------------------------------------------

# Helper function to create valid test data
create_valid_data <- function() {
  data.frame(
    study = c("Study A", "Study B", "Study C", "Study D"),
    es_id = 1:4,
    yi = c(0.5, -0.2, 0.8, 0.1),
    vi = c(0.02, 0.03, 0.01, 0.04),
    sei = c(0.141, 0.173, 0.100, 0.200),
    wf_1 = c("X", "Y", "X", "Y"),
    wf_2 = c("high", "low", "medium", "high"),
    stringsAsFactors = FALSE
  )
}

# Test successful validation
test_that("valid data passes and returns validated data frame", {
  valid_data <- create_valid_data()
  expect_message(
    result <- metaMultiverse::check_data_multiverse(valid_data),
    regexp = "Data validation passed"
  )

  # Check return type and validation attributes
  expect_s3_class(result, "data.frame")
  expect_true(attr(result, "multiverse_validated"))
  expect_true(!is.null(attr(result, "validation_timestamp")))

  # Check data integrity - now includes .g and .g_se columns
  expect_equal(nrow(result), nrow(valid_data))
  expect_equal(ncol(result), ncol(valid_data) + 2)  # Added .g and .g_se

  # Check that compatibility columns were created correctly
  expect_true(".g" %in% names(result))
  expect_true(".g_se" %in% names(result))
  expect_equal(result$.g, result$yi)
  expect_equal(result$.g_se, sqrt(result$vi))
})

# Test compatibility layer
test_that("compatibility columns are added when missing", {
  valid_data <- create_valid_data()

  # Should see message about adding compatibility columns
  expect_message(
    result <- metaMultiverse::check_data_multiverse(valid_data),
    regexp = "Added .g and .g_se columns for metaPsyTools compatibility"
  )

  # Verify the columns were added correctly
  expect_equal(result$.g, valid_data$yi)
  expect_equal(result$.g_se, sqrt(valid_data$vi))
})

test_that("existing .g and .g_se columns are preserved", {
  valid_data <- create_valid_data()
  # Add .g and .g_se columns with different values
  valid_data$.g <- valid_data$yi + 0.1  # Slightly different values
  valid_data$.g_se <- sqrt(valid_data$vi) + 0.01

  # Should NOT see message about adding columns
  result <- metaMultiverse::check_data_multiverse(valid_data)

  # Verify the original values were preserved
  expect_equal(result$.g, valid_data$.g)
  expect_equal(result$.g_se, valid_data$.g_se)

  # Should still pass validation
  expect_true(attr(result, "multiverse_validated"))
})

# Test input validation errors
test_that("non-data.frame input triggers error", {
  expect_error(
    metaMultiverse::check_data_multiverse("not a dataframe"),
    regexp = "Input 'data' must be a data.frame"
  )

  expect_error(
    metaMultiverse::check_data_multiverse(list(a = 1, b = 2)),
    regexp = "Input 'data' must be a data.frame"
  )
})

test_that("empty data triggers error", {
  empty_data <- data.frame()
  expect_error(
    metaMultiverse::check_data_multiverse(empty_data),
    regexp = "Input data is empty \\(0 rows\\)"
  )
})

# Test missing required columns
test_that("missing required columns trigger errors", {
  valid_data <- create_valid_data()

  # Missing yi (has vi but not both)
  bad_data <- valid_data |> dplyr::select(-yi)
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Data must contain either yi/vi \\(metafor format\\) or .g/.g_se \\(metaPsyTools format\\)"
  )

  # Missing multiple core columns (both yi/vi)
  bad_data <- valid_data |> dplyr::select(-yi, -vi)
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Data must contain either yi/vi \\(metafor format\\) or .g/.g_se \\(metaPsyTools format\\)"
  )

  # Note: wf columns are dynamically detected, so we can't test "missing wf_1"
  # if other wf columns exist. The function only requires wf columns that exist.
  # Let's skip this test since the logic is correct as designed.
})

# Test data type validation
test_that("incorrect data types trigger errors", {
  valid_data <- create_valid_data()

  # Wrong type for es_id (should be numeric)
  bad_data <- valid_data
  bad_data$es_id <- as.character(bad_data$es_id)
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Data type errors found.*Column 'es_id' is character but should be numeric"
  )

  # A factor or numeric study column is not an error: study identifiers are
  # labels, so they are converted to character (see the dedicated test below)

  # Wrong type for yi (should be numeric)
  bad_data <- valid_data
  bad_data$yi <- as.character(bad_data$yi)
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Data type errors found.*Column 'yi' is character but should be numeric"
  )

  # Wrong type for vi (should be numeric)
  bad_data <- valid_data
  bad_data$vi <- as.character(bad_data$vi)
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Data type errors found.*Column 'vi' is character but should be numeric"
  )
})

# Test wf column type validation
test_that("incorrect wf column types trigger errors", {
  valid_data <- create_valid_data()

  # wf column should be character
  bad_data <- valid_data
  bad_data$wf_1 <- as.factor(bad_data$wf_1)
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Which factor column errors.*Column 'wf_1' is factor but should be character"
  )

  # Multiple wf columns with wrong types
  bad_data <- valid_data
  bad_data$wf_1 <- as.factor(bad_data$wf_1)
  bad_data$wf_2 <- as.numeric(as.factor(bad_data$wf_2))
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Which factor column errors"
  )
})

# Test unique es_id validation
test_that("duplicate es_id triggers error", {
  valid_data <- create_valid_data()
  bad_data <- valid_data
  bad_data$es_id[2] <- bad_data$es_id[1]  # Create duplicate

  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Duplicate values found in 'es_id'"
  )
})

# Test non-finite value validation
test_that("non-finite values trigger errors", {
  valid_data <- create_valid_data()

  # Inf in yi
  bad_data <- valid_data
  bad_data$yi[1] <- Inf
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Found 1 non-finite values.*in column yi"
  )

  # -Inf in vi
  bad_data <- valid_data
  bad_data$vi[1] <- -Inf
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Found 1 non-finite values.*in column vi"
  )

  # NaN in yi
  bad_data <- valid_data
  bad_data$yi[1] <- NaN
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Found 1 non-finite values.*in column yi"
  )
})

# Test variance validation
test_that("non-positive variances trigger errors", {
  valid_data <- create_valid_data()

  # Zero variance
  bad_data <- valid_data
  bad_data$vi[1] <- 0
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Found 1 non-positive variance values"
  )

  # Negative variance
  bad_data <- valid_data
  bad_data$vi[1] <- -0.01
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Found 1 non-positive variance values"
  )

  # Multiple non-positive variances
  bad_data <- valid_data
  bad_data$vi[1:2] <- c(0, -0.01)
  expect_error(
    metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Found 2 non-positive variance values"
  )
})

# Test warnings for extreme values
test_that("extreme effect sizes trigger warnings but pass", {
  valid_data <- create_valid_data()
  bad_data <- valid_data
  bad_data$yi[1] <- 15  # Extreme effect size

  expect_warning(
    result <- metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Found 1 effect sizes with absolute value > 10"
  )
  expect_s3_class(result, "data.frame")
  # Check compatibility columns were still added
  expect_true(".g" %in% names(result))
  expect_true(".g_se" %in% names(result))
})

test_that("large Cohen's d triggers SD/SE confusion warning", {
  valid_data <- create_valid_data()
  bad_data <- valid_data
  bad_data$yi[1] <- 3.2  # Large Cohen's d (> 2.5)

  expect_warning(
    result <- metaMultiverse::check_data_multiverse(bad_data),
    regexp = "unreasonably large d detected.*Check if SD and SE were confused"
  )
  expect_s3_class(result, "data.frame")
  # Check compatibility columns were still added
  expect_true(".g" %in% names(result))
  expect_true(".g_se" %in% names(result))
})

test_that("multiple large Cohen's d values are detected", {
  valid_data <- create_valid_data()
  bad_data <- valid_data
  bad_data$yi[1:2] <- c(3.0, -2.8)  # Multiple large Cohen's d

  expect_warning(
    result <- metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Found 2 unreasonably large d detected"
  )
  expect_s3_class(result, "data.frame")
})

test_that("extreme variances trigger warnings but pass", {
  valid_data <- create_valid_data()
  bad_data <- valid_data
  bad_data$vi[1] <- 150  # Extreme variance
  # Also need to update sei to match, or remove it to avoid consistency warning
  bad_data <- bad_data |> dplyr::select(-sei)

  expect_warning(
    result <- metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Found 1 variances > 100"
  )
  expect_s3_class(result, "data.frame")
})

# Test study count warnings
test_that("few studies trigger warnings", {
  # Only 2 studies
  few_studies_data <- data.frame(
    study = c("Study A", "Study B"),
    es_id = 1:2,
    yi = c(0.5, -0.2),
    vi = c(0.02, 0.03),
    wf_1 = c("X", "Y"),
    stringsAsFactors = FALSE
  )

  expect_warning(
    result <- metaMultiverse::check_data_multiverse(few_studies_data),
    regexp = "Only 2 unique studies found"
  )
  expect_s3_class(result, "data.frame")
  # Check compatibility columns were added
  expect_equal(result$.g, few_studies_data$yi)
  expect_equal(result$.g_se, sqrt(few_studies_data$vi))
})

# Test missing value warnings
test_that("missing values trigger warnings but pass", {
  valid_data <- create_valid_data()
  bad_data <- valid_data
  # Put missing values in non-numeric columns to avoid non-finite error
  bad_data$study[1] <- NA  # Missing study name
  bad_data$wf_1[2] <- NA   # Missing wf value

  expect_warning(
    result <- metaMultiverse::check_data_multiverse(bad_data),
    regexp = "Some required columns contain missing values"
  )
  expect_s3_class(result, "data.frame")
  # Check compatibility columns were added
  expect_true(".g" %in% names(result))
  expect_true(".g_se" %in% names(result))
})

# Test sei/vi consistency warnings
test_that("sei/vi inconsistency triggers warnings", {
  valid_data <- create_valid_data()
  bad_data <- valid_data
  bad_data$sei[1] <- 0.5  # Should be sqrt(0.02) ≈ 0.141, but we set it to 0.5

  expect_warning(
    result <- metaMultiverse::check_data_multiverse(bad_data),
    regexp = "cases where sei and sqrt\\(vi\\) differ substantially"
  )
  expect_s3_class(result, "data.frame")
})

# Test study effect size distribution messages
test_that("study effect size distribution messages work", {
  # All studies have exactly one effect size
  single_effect_data <- data.frame(
    study = c("Study A", "Study B", "Study C"),
    es_id = 1:3,
    yi = c(0.5, -0.2, 0.8),
    vi = c(0.02, 0.03, 0.01),
    wf_1 = c("X", "Y", "X"),
    stringsAsFactors = FALSE
  )

  expect_message(
    metaMultiverse::check_data_multiverse(single_effect_data),
    regexp = "All studies contribute exactly one effect size"
  )

  # Mixed: some studies have multiple effect sizes
  mixed_data <- data.frame(
    study = c("Study A", "Study A", "Study B", "Study C"),
    es_id = 1:4,
    yi = c(0.5, -0.2, 0.8, 0.1),
    vi = c(0.02, 0.03, 0.01, 0.04),
    wf_1 = c("X", "Y", "X", "Y"),
    stringsAsFactors = FALSE
  )

  expect_message(
    metaMultiverse::check_data_multiverse(mixed_data),
    regexp = "2 studies contribute only one effect size, 1 studies contribute multiple effect sizes"
  )
})

# Test edge cases
test_that("edge cases are handled correctly", {
  # Data with only required columns (no wf columns)
  minimal_data <- data.frame(
    study = c("Study A", "Study B", "Study C"),
    es_id = 1:3,
    yi = c(0.5, -0.2, 0.8),
    vi = c(0.02, 0.03, 0.01),
    stringsAsFactors = FALSE
  )

  expect_message(
    result <- metaMultiverse::check_data_multiverse(minimal_data),
    regexp = "Data validation passed"
  )
  expect_s3_class(result, "data.frame")
  # Verify compatibility columns were added even for minimal data
  expect_true(".g" %in% names(result))
  expect_true(".g_se" %in% names(result))

  # Data without sei column (should not trigger sei/vi consistency check)
  no_sei_data <- create_valid_data() |> dplyr::select(-sei)
  expect_message(
    result <- metaMultiverse::check_data_multiverse(no_sei_data),
    regexp = "Data validation passed"
  )
  expect_s3_class(result, "data.frame")
})

# Test multiple simultaneous issues
test_that("multiple issues are reported appropriately", {
  valid_data <- create_valid_data()

  # Create data with multiple warnings (should still pass)
  # Remove sei column to avoid consistency warnings interfering
  multi_warning_data <- valid_data |> dplyr::select(-sei)
  multi_warning_data$yi[1] <- 15      # Extreme effect size (triggers first warning)
  multi_warning_data$vi[2] <- 150     # Extreme variance (triggers second warning)
  multi_warning_data$wf_1[3] <- NA    # Missing value (triggers third warning)

  # The function will trigger multiple warnings, expect the first one
  expect_warning(
    result <- metaMultiverse::check_data_multiverse(multi_warning_data)
  )
  expect_s3_class(result, "data.frame")
  # Verify compatibility columns were added despite warnings
  expect_true(".g" %in% names(result))
  expect_true(".g_se" %in% names(result))
})

# Test compatibility with NA values in yi/vi
test_that("compatibility columns handle NA values correctly", {
  valid_data <- create_valid_data()
  # NA values in yi/vi trigger the non-finite error, not warning
  # So we need to test this differently
  valid_data$yi[2] <- NA
  valid_data$vi[3] <- NA

  # This will trigger an error due to non-finite check
  expect_error(
    metaMultiverse::check_data_multiverse(valid_data),
    regexp = "non-finite values"
  )

  # Instead, test with data that already has .g and .g_se with NA values
  valid_data2 <- create_valid_data()
  valid_data2$.g <- valid_data2$yi
  valid_data2$.g[2] <- NA  # Add NA to .g
  valid_data2$.g_se <- sqrt(valid_data2$vi)
  valid_data2$.g_se[3] <- NA  # Add NA to .g_se

  # This should pass since yi and vi are valid
  result <- metaMultiverse::check_data_multiverse(valid_data2)

  # Check that existing NA values in .g/.g_se are preserved
  expect_true(is.na(result$.g[2]))
  expect_true(is.na(result$.g_se[3]))
  expect_equal(result$.g[1], valid_data2$yi[1])
})

# === TESTS FOR BIDIRECTIONAL COMPATIBILITY (metaPsyTools → metafor) ===

# Helper function to create metaPsyTools format data
create_metapsy_data <- function() {
  data.frame(
    study = c("Study A", "Study B", "Study C", "Study D"),
    es_id = 1:4,
    .g = c(0.5, -0.2, 0.8, 0.1),
    .g_se = c(0.141, 0.173, 0.100, 0.200),
    wf_1 = c("X", "Y", "X", "Y"),
    wf_2 = c("high", "low", "medium", "high"),
    stringsAsFactors = FALSE
  )
}

test_that("metaPsyTools format (.g/.g_se) is converted to metafor format (yi/vi)", {
  metapsy_data <- create_metapsy_data()

  # Should see message about conversion
  expect_message(
    result <- metaMultiverse::check_data_multiverse(metapsy_data),
    regexp = "Converted .g and .g_se to yi and vi for metaMultiverse compatibility"
  )

  # Check that yi and vi were created correctly
  expect_true("yi" %in% names(result))
  expect_true("vi" %in% names(result))
  expect_equal(result$yi, metapsy_data$.g)
  expect_equal(result$vi, metapsy_data$.g_se^2)

  # Original .g and .g_se should still exist
  expect_equal(result$.g, metapsy_data$.g)
  expect_equal(result$.g_se, metapsy_data$.g_se)

  # Should pass validation
  expect_true(attr(result, "multiverse_validated"))
})

test_that("data with only .g/.g_se (no yi/vi) passes validation", {
  metapsy_data <- create_metapsy_data()

  # Should not error
  expect_message(
    result <- metaMultiverse::check_data_multiverse(metapsy_data),
    regexp = "Data validation passed"
  )

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), nrow(metapsy_data))
})

test_that("data with both formats preserves both yi/vi and .g/.g_se", {
  # Create data with both formats (slightly different values to test preservation)
  both_formats_data <- data.frame(
    study = c("Study A", "Study B", "Study C"),
    es_id = 1:3,
    yi = c(0.5, -0.2, 0.8),
    vi = c(0.02, 0.03, 0.01),
    .g = c(0.51, -0.19, 0.81),  # Slightly different
    .g_se = c(0.142, 0.174, 0.101),
    wf_1 = c("X", "Y", "X"),
    stringsAsFactors = FALSE
  )

  result <- metaMultiverse::check_data_multiverse(both_formats_data)

  # Both formats should be preserved as-is (no conversion message)
  expect_equal(result$yi, both_formats_data$yi)
  expect_equal(result$vi, both_formats_data$vi)
  expect_equal(result$.g, both_formats_data$.g)
  expect_equal(result$.g_se, both_formats_data$.g_se)

  # Should pass validation
  expect_true(attr(result, "multiverse_validated"))
})

test_that("data with neither format throws appropriate error", {
  no_effect_data <- data.frame(
    study = c("Study A", "Study B"),
    es_id = 1:2,
    wf_1 = c("X", "Y"),
    stringsAsFactors = FALSE
  )

  expect_error(
    metaMultiverse::check_data_multiverse(no_effect_data),
    regexp = "Data must contain either yi/vi \\(metafor format\\) or .g/.g_se \\(metaPsyTools format\\)"
  )
})

test_that("metaPsyTools data with quality issues still triggers warnings", {
  metapsy_data <- create_metapsy_data()
  metapsy_data$.g[1] <- 15  # Extreme effect size

  # Should trigger warning about extreme effect sizes
  expect_warning(
    result <- metaMultiverse::check_data_multiverse(metapsy_data),
    regexp = "effect sizes with absolute value > 10"
  )

  # But should still pass validation
  expect_s3_class(result, "data.frame")
  expect_true(attr(result, "multiverse_validated"))
})

# === TESTS FOR AUTO-GENERATED es_id ===

test_that("es_id is auto-generated if missing (metafor format)", {
  data_no_esid <- data.frame(
    study = c("Study A", "Study B", "Study C"),
    yi = c(0.5, -0.2, 0.8),
    vi = c(0.02, 0.03, 0.01),
    wf_1 = c("X", "Y", "X"),
    stringsAsFactors = FALSE
  )

  # Should see message about es_id generation
  expect_message(
    result <- check_data_multiverse(data_no_esid),
    regexp = "Generated es_id column using row numbers"
  )

  # Check that es_id was created
  expect_true("es_id" %in% names(result))
  expect_equal(result$es_id, 1:3)
  expect_true(attr(result, "multiverse_validated"))
})

test_that("es_id is auto-generated if missing (metaPsyTools format)", {
  data_no_esid <- data.frame(
    study = c("Study A", "Study B", "Study C"),
    .g = c(0.5, -0.2, 0.8),
    .g_se = c(0.141, 0.173, 0.100),
    wf_1 = c("X", "Y", "X"),
    stringsAsFactors = FALSE
  )

  # Should see messages about both es_id and format conversion
  result <- check_data_multiverse(data_no_esid)

  # Check that es_id was created
  expect_true("es_id" %in% names(result))
  expect_equal(result$es_id, 1:3)

  # Check format conversion still works
  expect_true("yi" %in% names(result))
  expect_true("vi" %in% names(result))
  expect_true(attr(result, "multiverse_validated"))
})

test_that("existing es_id is preserved if present", {
  data_with_esid <- data.frame(
    study = c("Study A", "Study B"),
    es_id = c(100, 200),  # Custom IDs
    yi = c(0.5, -0.2),
    vi = c(0.02, 0.03),
    wf_1 = c("X", "Y"),
    stringsAsFactors = FALSE
  )

  result <- check_data_multiverse(data_with_esid)

  # Original es_id should be preserved
  expect_equal(result$es_id, c(100, 200))
  expect_true(attr(result, "multiverse_validated"))
})


# Study identifiers coded as numbers or factors are converted, not rejected
test_that("numeric and factor study identifiers are converted to character", {
  valid_data <- create_valid_data()

  numeric_study <- valid_data
  numeric_study$study <- as.integer(as.factor(numeric_study$study))
  expect_message(
    checked_numeric <- suppressWarnings(
      metaMultiverse::check_data_multiverse(numeric_study)
    ),
    regexp = "Converted 'study' from integer to character"
  )
  expect_type(checked_numeric$study, "character")
  # the grouping of effect sizes into studies must be unchanged
  expect_equal(
    as.integer(as.factor(checked_numeric$study)),
    as.integer(as.factor(as.character(numeric_study$study)))
  )

  factor_study <- valid_data
  factor_study$study <- as.factor(factor_study$study)
  expect_message(
    checked_factor <- suppressWarnings(
      metaMultiverse::check_data_multiverse(factor_study)
    ),
    regexp = "Converted 'study' from factor to character"
  )
  expect_identical(checked_factor$study, as.character(valid_data$study))
})
