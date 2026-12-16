# A tiny deterministic sample of the example data for fast unit tests.
# It lives here (a testthat helper file) and not in R/, because it is only
# needed by the tests and should not be part of the installed package.
create_data_tiny <- function() {
  set.seed(1)
  metaMultiverse::data_digDep |>
    dplyr::slice_sample(n = 10)
}
