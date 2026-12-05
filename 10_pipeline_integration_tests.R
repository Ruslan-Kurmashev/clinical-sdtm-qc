
# ============================================================
# Clinical Trial Data Quality and Validation Pipeline
# Module 10: End-to-End Pipeline Integration Testing
# Author: Ruslan Kurmashev
# ============================================================

library(testthat)

run_pipeline_integration_tests <- function() {

  # ==========================================================
  # 1. Verify project structure
  # ==========================================================

  project_root <- normalizePath(
    getwd(),
    winslash = "/",
    mustWork = TRUE
  )

  required_sources <- c(
    "R/qc_functions.R",
    "07_run_qc_pipeline.R",
    "tests/testthat/test-qc-functions.R"
  )

  stopifnot(
    all(file.exists(required_sources))
  )

  cat("\n============================================================\n")
  cat("PIPELINE INTEGRATION TESTING\n")
  cat("============================================================\n")

  # ==========================================================
  # 2. Run the existing automated test suite
  # ==========================================================

  cat("\n--- UNIT AND REGRESSION TESTS ---\n")

  testthat::test_file(
    "tests/testthat/test-qc-functions.R",
    reporter = "summary",
    stop_on_failure = TRUE
  )

  # ==========================================================
  # 3. Create isolated temporary project
  # ==========================================================

  temporary_project <- tempfile(
    pattern = "clinical_qc_integration_"
  )

  dir.create(
    temporary_project,
    recursive = TRUE
  )

  on.exit({

    setwd(project_root)

    unlink(
      temporary_project,
      recursive = TRUE
    )

  }, add = TRUE)

  dir.create(
    file.path(temporary_project, "R")
  )

  stopifnot(

    file.copy(
      "R/qc_functions.R",
      file.path(
        temporary_project,
        "R",
        "qc_functions.R"
      )
    ),

    file.copy(
      "07_run_qc_pipeline.R",
      file.path(
        temporary_project,
        "07_run_qc_pipeline.R"
      )
    )
  )

  cat("\n--- ISOLATED TEST ENVIRONMENT ---\n")

  cat(
    "Temporary project:",
    temporary_project,
    "\n"
  )

  # ==========================================================
  # 4. Configure independent R process
  # ==========================================================

  rscript <- file.path(
    R.home("bin"),

    if (.Platform$OS.type == "windows") {
      "Rscript.exe"
    } else {
      "Rscript"
    }
  )

  stopifnot(file.exists(rscript))

  # Preserve access to currently installed packages
  # without restoring the current R workspace.

  library_paths <- capture.output(
    dput(.libPaths())
  )

  writeLines(

    c(

      ".libPaths(",

      library_paths,

      ")",

      'source("07_run_qc_pipeline.R")'
    ),

    file.path(
      temporary_project,
      "integration_launcher.R"
    )
  )

  setwd(temporary_project)

  # ==========================================================
  # 5. Execute pipeline in a clean R session
  # ==========================================================

  execute_pipeline <- function() {

    execution_log <- system2(

      command = rscript,

      args = c(
        "--vanilla",
        "integration_launcher.R"
      ),

      stdout = TRUE,

      stderr = TRUE
    )

    exit_status <- attr(
      execution_log,
      "status"
    )

    if (is.null(exit_status)) {
      exit_status <- 0L
    }

    if (exit_status != 0L) {

      cat(
        paste(
          execution_log,
          collapse = "\n"
        )
      )

      stop(
        paste(
          "Pipeline execution failed:",
          exit_status
        )
      )
    }

    stopifnot(

      any(
        grepl(
          "QC PIPELINE EXECUTION COMPLETED",
          execution_log,
          fixed = TRUE
        )
      )
    )

    invisible(execution_log)
  }

  cat("\n--- FIRST INDEPENDENT PIPELINE EXECUTION ---\n")

  first_log <- execute_pipeline()

  cat("Clean R session execution: PASS\n")

  # ==========================================================
  # 6. Verify all generated files
  # ==========================================================

  expected_outputs <- c(

    "config/rule_registry.csv",

    "output/qc_summary.csv",

    "output/qc_findings.csv",

    "output/missing_data_profile.csv",

    "output/dataset_summary.csv",

    "output/exposure_reconciliation.csv",

    "output/session_info.txt"
  )

  output_verification <- data.frame(

    File = expected_outputs,

    Exists = file.exists(expected_outputs),

    Size_Bytes = file.info(
      expected_outputs
    )$size
  )

  stopifnot(

    all(output_verification$Exists),

    all(output_verification$Size_Bytes > 0)
  )

  cat("\n--- GENERATED FILE VALIDATION ---\n")

  print(
    output_verification,
    row.names = FALSE
  )

  # ==========================================================
  # 7. Load exported outputs
  # ==========================================================

  read_qc_csv <- function(
    path,
    col_classes = NA
  ) {

    read.csv(

      path,

      stringsAsFactors = FALSE,

      check.names = FALSE,

      na.strings = "",

      fileEncoding = "UTF-8",

      colClasses = col_classes
    )
  }

  registry <- read_qc_csv(
    "config/rule_registry.csv"
  )

  qc <- read_qc_csv(
    "output/qc_summary.csv"
  )

  findings <- read_qc_csv(
    "output/qc_findings.csv",
    col_classes = "character"
  )

  missing_data <- read_qc_csv(
    "output/missing_data_profile.csv"
  )

  datasets <- read_qc_csv(
    "output/dataset_summary.csv"
  )

  exposure <- read_qc_csv(
    "output/exposure_reconciliation.csv"
  )

  # ==========================================================
  # 8. Validate dataset dimensions
  # ==========================================================

  stopifnot(

    nrow(datasets) == 3,

    setequal(
      datasets$Domain,
      c("DM", "AE", "EX")
    ),

    sum(datasets$Records) == 2088,

    sum(datasets$Variables) == 80,

    datasets$Records[
      datasets$Domain == "DM"
    ] == 306,

    datasets$Records[
      datasets$Domain == "AE"
    ] == 1191,

    datasets$Records[
      datasets$Domain == "EX"
    ] == 591
  )

  cat("\nDataset dimensions: PASS\n")

  # ==========================================================
  # 9. Validate rule registry
  # ==========================================================

  stopifnot(

    nrow(registry) == 50,

    nrow(qc) == 50,

    !anyDuplicated(registry$Rule_ID),

    !anyDuplicated(qc$Rule_ID),

    setequal(
      registry$Rule_ID,
      qc$Rule_ID
    ),

    all(
      findings$Rule_ID %in% registry$Rule_ID
    )
  )

  cat("Rule registry integrity: PASS\n")

  # ==========================================================
  # 10. Validate QC status accounting
  # ==========================================================

  stopifnot(

    all(

      qc$Total ==

        qc$Passed +

        qc$Errors +

        qc$Review +

        qc$Information +

        qc$Not_Evaluable +

        qc$Not_Applicable
    )
  )

  expected_status_counts <- c(

    PASS = 24,

    INCOMPLETE = 12,

    INFO = 7,

    REVIEW = 4,

    ERROR = 3
  )

  actual_status_counts <- table(

    factor(

      qc$Rule_Status,

      levels = names(
        expected_status_counts
      )
    )
  )

  stopifnot(

    !anyNA(
      factor(
        qc$Rule_Status,
        levels = names(
          expected_status_counts
        )
      )
    ),

    identical(

      as.integer(actual_status_counts),

      as.integer(expected_status_counts)
    )
  )

  cat("QC status accounting: PASS\n")

  # ==========================================================
  # 11. Validate individual clinical findings
  # ==========================================================

  expected_findings <- data.frame(

    Rule_ID = c(

      "AE-001",

      "AE-005",

      "AE-006",

      "AE-007",

      "EX-008",

      "EX-010",

      "EX-011",

      "TMP-003-AE-START",

      "TMP-008"
    ),

    Status = c(

      "ERROR",

      "REVIEW",

      "INFO",

      "ERROR",

      "REVIEW",

      "REVIEW",

      "INFO",

      "ERROR",

      "REVIEW"
    ),

    Expected = c(

      33,

      4,

      473,

      3,

      2,

      6,

      52,

      1,

      4
    ),

    stringsAsFactors = FALSE
  )

  expected_findings$Actual <- vapply(

    seq_len(nrow(expected_findings)),

    function(i) {

      sum(

        findings$Rule_ID ==
          expected_findings$Rule_ID[i] &

          findings$Status ==
          expected_findings$Status[i],

        na.rm = TRUE
      )
    },

    integer(1)
  )

  expected_findings$Result <- ifelse(

    expected_findings$Actual ==
      expected_findings$Expected,

    "PASS",

    "FAIL"
  )

  stopifnot(

    all(
      expected_findings$Result == "PASS"
    )
  )

  cat("\n--- CLINICAL FINDINGS VALIDATION ---\n")

  print(

    expected_findings,

    row.names = FALSE
  )

  # ==========================================================
  # 12. Verify summary-to-findings reconciliation
  # ==========================================================

  status_mapping <- c(

    ERROR = "Errors",

    REVIEW = "Review",

    INFO = "Information",

    NOT_EVALUABLE = "Not_Evaluable"
  )

  for (i in seq_len(nrow(qc))) {

    for (status in names(status_mapping)) {

      actual <- sum(

        findings$Rule_ID == qc$Rule_ID[i] &

          findings$Status == status,

        na.rm = TRUE
      )

      expected <- qc[[
        status_mapping[[status]]
      ]][i]

      stopifnot(
        actual == expected
      )
    }
  }

  stopifnot(

    nrow(findings) == sum(

      qc$Errors +

        qc$Review +

        qc$Information +

        qc$Not_Evaluable
    )
  )

  cat("\nSummary-to-findings reconciliation: PASS\n")

  # ==========================================================
  # 13. Verify unique error record counting
  # ==========================================================

  ae_errors <- findings[

    which(

      findings$Domain == "AE" &

        findings$Status == "ERROR" &

        findings$Unit == "Records" &

        !is.na(findings$STUDYID) &

        !is.na(findings$USUBJID) &

        !is.na(findings$AESEQ)
    ),

    c(
      "STUDYID",
      "USUBJID",
      "AESEQ"
    )
  ]

  unique_ae_errors <- unique(
    ae_errors
  )

  affected_subjects <- unique(

    unique_ae_errors[
      c(
        "STUDYID",
        "USUBJID"
      )
    ]
  )

  stopifnot(

    sum(qc$Errors) == 37,

    nrow(unique_ae_errors) == 34,

    nrow(affected_subjects) == 21
  )

  cat("\n--- ERROR DEDUPLICATION ---\n")

  cat(
    "Error rule-record pairs:",
    sum(qc$Errors),
    "\n"
  )

  cat(
    "Unique AE records:",
    nrow(unique_ae_errors),
    "\n"
  )

  cat(
    "Affected subjects:",
    nrow(affected_subjects),
    "\n"
  )

  cat("Error deduplication: PASS\n")

  # ==========================================================
  # 14. Validate missing data outputs
  # ==========================================================

  stopifnot(

    nrow(missing_data) == 80,

    sum(
      missing_data$Missing_Total == 0
    ) == 57,

    sum(

      missing_data$Missing_Total > 0 &

        missing_data$Missing_Total <
        missing_data$Total_Records
    ) == 14,

    sum(

      missing_data$Missing_Total ==
        missing_data$Total_Records
    ) == 9,

    all(

      missing_data$Missing_Total ==

        missing_data$NA_Count +

        missing_data$Blank_Count
    )
  )

  cat("Missing data output validation: PASS\n")

  # ==========================================================
  # 15. Validate exposure reconciliation
  # ==========================================================

  stopifnot(

    nrow(exposure) == 254,

    sum(
      exposure$First_Date_Status == "PASS"
    ) == 254,

    sum(
      exposure$Last_Date_Status == "PASS"
    ) == 248,

    sum(

      exposure$Last_Date_Status ==
        "NOT_EVALUABLE"
    ) == 6,

    sum(

      exposure$Last_Date_Before_EX_Start ==
        "REVIEW"
    ) == 4
  )

  cat("Exposure reconciliation: PASS\n")

  # ==========================================================
  # 16. Test deterministic reproducibility
  # ==========================================================

  deterministic_outputs <- expected_outputs[
    grepl("\\.csv$", expected_outputs)
  ]

  first_checksums <- tools::md5sum(
    deterministic_outputs
  )

  stopifnot(!anyNA(first_checksums))

  cat("\n--- SECOND INDEPENDENT PIPELINE EXECUTION ---\n")

  second_log <- execute_pipeline()

  second_checksums <- tools::md5sum(
    deterministic_outputs
  )

  stopifnot(!anyNA(second_checksums))

  reproducibility <- data.frame(

    File = deterministic_outputs,

    First_MD5 = unname(
      first_checksums
    ),

    Second_MD5 = unname(
      second_checksums
    ),

    Identical = unname(

      first_checksums ==

        second_checksums
    ),

    stringsAsFactors = FALSE
  )

  stopifnot(

    all(
      reproducibility$Identical
    )
  )

  cat("\n--- REPRODUCIBILITY VALIDATION ---\n")

  print(

    reproducibility[
      c("File", "Identical")
    ],

    row.names = FALSE
  )

  cat("\nDeterministic reproducibility: PASS\n")

  # ==========================================================
  # 17. Final integration test summary
  # ==========================================================

  integration_summary <- data.frame(

    Check = c(

      "Unit and regression test suite",

      "Clean R session execution",

      "Generated output files",

      "Dataset dimensions",

      "Rule registry integrity",

      "QC status accounting",

      "Clinical findings validation",

      "Summary-to-findings reconciliation",

      "Error deduplication",

      "Missing data validation",

      "Exposure reconciliation",

      "Independent repeated execution",

      "Deterministic reproducibility"
    ),

    Status = rep("PASS", 13),

    stringsAsFactors = FALSE
  )

  # ==========================================================
  # 18. Save integration testing evidence
  # ==========================================================

  setwd(project_root)

  dir.create(

    "output",

    recursive = TRUE,

    showWarnings = FALSE
  )

  write.csv(

    integration_summary,

    "output/integration_test_summary.csv",

    row.names = FALSE
  )

  write.csv(

    expected_findings,

    "output/integration_clinical_findings.csv",

    row.names = FALSE
  )

  write.csv(

    reproducibility,

    "output/reproducibility_checksums.csv",

    row.names = FALSE
  )

  writeLines(

    first_log,

    "output/integration_execution_log.txt"
  )

  cat("\n============================================================\n")
  cat("FINAL INTEGRATION TEST SUMMARY\n")
  cat("============================================================\n")

  print(

    integration_summary,

    row.names = FALSE
  )

  cat(

    "\nIntegration checks passed:",

    sum(
      integration_summary$Status == "PASS"
    ),

    "/",

    nrow(integration_summary),

    "\n"
  )

  cat("\n============================================================\n")
  cat("PIPELINE INTEGRATION TESTING COMPLETED\n")
  cat("============================================================\n")

  invisible(

    list(

      summary = integration_summary,

      clinical_findings = expected_findings,

      reproducibility = reproducibility
    )
  )
}

integration_results <- run_pipeline_integration_tests()

# End of Module 10
