
# ============================================================
# Clinical Trial Data Quality and Validation Pipeline
# Module 09: Automated Code Coverage Assessment
# Author: Ruslan Kurmashev
# ============================================================

library(covr)
library(testthat)
library(dplyr)

run_code_coverage <- function() {

  source_path <- "R/qc_functions.R"
  test_path <- "tests/testthat/test-qc-functions.R"

  stopifnot(
    file.exists(source_path),
    file.exists(test_path)
  )

  dir.create(
    "output",
    recursive = TRUE,
    showWarnings = FALSE
  )

  cat("\n============================================================\n")
  cat("CODE COVERAGE ASSESSMENT\n")
  cat("============================================================\n")

  # Read existing test suite

  test_code <- readLines(
    test_path,
    warn = FALSE
  )

  # Locate the first test block

  first_test <- grep(
    "^\\s*test_that\\s*\\(",
    test_code
  )[1]

  stopifnot(!is.na(first_test))

  # Create a temporary test script without reloading
  # the instrumented QC functions

  temporary_test <- tempfile(
    pattern = "qc_coverage_tests_",
    fileext = ".R"
  )

  on.exit(
    unlink(temporary_test),
    add = TRUE
  )

  writeLines(
    c(
      "library(testthat)",
      "library(dplyr)",
      test_code[first_test:length(test_code)]
    ),
    temporary_test
  )

  # Calculate code coverage

  coverage_result <- covr::file_coverage(
    source_files = source_path,
    test_files = temporary_test
  )

  coverage_percent <- covr::percent_coverage(
    coverage_result
  )

  stopifnot(is.finite(coverage_percent))

  coverage_details <- as.data.frame(
    coverage_result
  )

  # Generate summary

  coverage_summary <- data.frame(
    Source_File = source_path,
    Coverage_Percent = round(
      coverage_percent,
      2
    ),
    R_Version = R.version.string,
    Covr_Version = as.character(
      packageVersion("covr")
    ),
    Testthat_Version = as.character(
      packageVersion("testthat")
    ),
    Dataset_Version = as.character(
      packageVersion("pharmaversesdtm")
    )
  )

  # Export coverage results

  write.csv(
    coverage_summary,
    "output/code_coverage_summary.csv",
    row.names = FALSE
  )

  write.csv(
    coverage_details,
    "output/code_coverage_details.csv",
    row.names = FALSE
  )

  saveRDS(
    coverage_result,
    "output/code_coverage.rds"
  )

  cat("\n--- CODE COVERAGE SUMMARY ---\n")

  print(coverage_result)

  print(
    coverage_summary,
    row.names = FALSE
  )

  cat(
    "\nTotal code coverage:",
    round(coverage_percent, 2),
    "%\n"
  )

  # Display uncovered code

  cat("\n--- UNCOVERED CODE ---\n")

  print(
    covr::zero_coverage(coverage_result)
  )

  # Verify exported files

  output_files <- c(
    "output/code_coverage_summary.csv",
    "output/code_coverage_details.csv",
    "output/code_coverage.rds"
  )

  cat("\n--- OUTPUT FILE VERIFICATION ---\n")

  print(
    data.frame(
      File = output_files,
      Exists = file.exists(output_files),
      Size_Bytes = file.info(output_files)$size
    ),
    row.names = FALSE
  )

  stopifnot(
    all(file.exists(output_files))
  )

  cat("\n============================================================\n")
  cat("CODE COVERAGE ASSESSMENT COMPLETED\n")
  cat("============================================================\n")

  invisible(coverage_result)
}

coverage_result <- run_code_coverage()

# End of Module 09
