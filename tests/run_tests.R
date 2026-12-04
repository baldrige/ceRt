#!/usr/bin/env Rscript
# Run the R unit-test suite from the repository root:
#   Rscript tests/run_tests.R

suppressPackageStartupMessages(library(testthat))

if (!dir.exists("R")) {
  stop("Run tests/run_tests.R from the repository root.", call. = FALSE)
}

res <- testthat::test_dir(
  "tests/testthat",
  reporter = "summary",
  stop_on_failure = TRUE
)
