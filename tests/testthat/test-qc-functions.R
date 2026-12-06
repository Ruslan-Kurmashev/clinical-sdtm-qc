
# ============================================================
# Clinical Trial Data Quality and Validation Pipeline
# Automated Unit and Regression Tests
# Author: Ruslan Kurmashev
# ============================================================

library(testthat)
library(dplyr)

# Load reusable QC functions
# Support execution from the project root and test directory

qc_file <- if (file.exists("R/qc_functions.R")) {
  "R/qc_functions.R"
} else {
  "../../R/qc_functions.R"
}

source(qc_file, local = TRUE)

# ============================================================
# TEST 01: Input validation
# ============================================================

test_that("Required columns are validated correctly", {

  data <- data.frame(
    STUDYID = "STUDY01",
    USUBJID = "SUB001"
  )

  expect_true(
    assert_columns(
      data,
      c("STUDYID", "USUBJID")
    )
  )

  expect_error(
    assert_columns(data, "AESEQ"),
    "Required columns are missing"
  )

  expect_error(
    assert_columns(123, "USUBJID"),
    "Input must be a data.frame"
  )

})

# ============================================================
# TEST 02: Missing value detection
# ============================================================

test_that("Missing and blank values are identified", {

  values <- c(
    NA_character_,
    "",
    " ",
    "   ",
    "SUB001",
    "0",
    "N"
  )

  expect_equal(
    is_missing(values),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  )

  expect_equal(
    is_missing(c(NA_real_, 0, 10, -5)),
    c(TRUE, FALSE, FALSE, FALSE)
  )

  expect_equal(
    is_missing(c(NA, TRUE, FALSE)),
    c(TRUE, FALSE, FALSE)
  )

})

# ============================================================
# TEST 03: Missing primary keys
# ============================================================

test_that("Incomplete primary keys are detected", {

  data <- tibble(
    STUDYID = c("S1", "S1", "S1", NA, "S1"),
    USUBJID = c("P1", NA, "", "P4", "P5"),
    AESEQ = c(1, 2, 3, 4, NA)
  )

  result <- missing_keys(
    data,
    c("STUDYID", "USUBJID", "AESEQ")
  )

  expect_equal(nrow(result), 4)

  expect_equal(
    nrow(
      missing_keys(
        data[1, ],
        c("STUDYID", "USUBJID", "AESEQ")
      )
    ),
    0
  )

})

# ============================================================
# TEST 04: Duplicate primary keys
# ============================================================

test_that("Duplicate keys are detected without false positives", {

  data <- tibble(
    STUDYID = c("S1", "S1", "S1", "S2", "S1"),
    USUBJID = c("P1", "P1", "P2", "P1", NA),
    AESEQ = c(1, 1, 1, 1, 1)
  )

  result <- duplicate_keys(
    data,
    c("STUDYID", "USUBJID", "AESEQ")
  )

  expect_equal(nrow(result), 1)
  expect_equal(result$STUDYID, "S1")
  expect_equal(result$USUBJID, "P1")
  expect_equal(result$AESEQ, 1)
  expect_equal(result$n, 2)

})

test_that("Different sequence numbers are not duplicates", {

  data <- tibble(
    STUDYID = c("S1", "S1"),
    USUBJID = c("P1", "P1"),
    AESEQ = c(1, 2)
  )

  result <- duplicate_keys(
    data,
    c("STUDYID", "USUBJID", "AESEQ")
  )

  expect_equal(nrow(result), 0)

})

# ============================================================
# TEST 05: Valid unique subjects
# ============================================================

test_that("Valid subject identifiers are extracted correctly", {

  data <- tibble(
    STUDYID = c("S1", "S1", "S1", "S1", NA),
    USUBJID = c("P1", "P1", "P2", "", "P3")
  )

  result <- valid_subjects(data)

  expect_equal(nrow(result), 2)

  expect_setequal(
    result$USUBJID,
    c("P1", "P2")
  )

})

# ============================================================
# TEST 06: Referential integrity
# ============================================================

test_that("Subjects missing from the reference domain are detected", {

  dm <- tibble(
    STUDYID = c("S1", "S1"),
    USUBJID = c("P1", "P2")
  )

  ae <- tibble(
    STUDYID = c("S1", "S1", "S1", "S1", "S2"),
    USUBJID = c("P1", "P2", "P3", "P3", "P1")
  )

  result <- check_subject_integrity(ae, dm)

  expect_equal(nrow(result), 2)

  expect_true(
    any(
      result$STUDYID == "S1" &
        result$USUBJID == "P3"
    )
  )

  expect_true(
    any(
      result$STUDYID == "S2" &
        result$USUBJID == "P1"
    )
  )

  expect_equal(
    nrow(check_subject_integrity(dm, dm)),
    0
  )

})

# ============================================================
# TEST 07: Missing data profiling
# ============================================================

test_that("Missing data statistics are calculated correctly", {

  data <- tibble(
    AGE = c(30, NA, 45, 50),
    SEX = c("M", "F", "", NA),
    STATUS = c("A", "B", "C", "D"),
    EMPTY = rep(NA_character_, 4)
  )

  result <- missing_profile(data, "DM")

  age <- result %>%
    filter(Variable == "AGE")

  sex <- result %>%
    filter(Variable == "SEX")

  status <- result %>%
    filter(Variable == "STATUS")

  empty <- result %>%
    filter(Variable == "EMPTY")

  expect_equal(age$Missing_Total, 1)
  expect_equal(age$Missing_Percent, 25)

  expect_equal(sex$NA_Count, 1)
  expect_equal(sex$Blank_Count, 1)
  expect_equal(sex$Missing_Total, 2)
  expect_equal(sex$Missing_Percent, 50)

  expect_equal(status$Missing_Percent, 0)
  expect_equal(empty$Missing_Percent, 100)

})

test_that("Empty datasets do not produce invalid percentages", {

  data <- tibble(
    AGE = numeric(),
    SEX = character()
  )

  result <- missing_profile(data, "DM")

  expect_equal(nrow(result), 2)

  expect_true(
    all(result$Total_Records == 0)
  )

  expect_true(
    all(result$Missing_Total == 0)
  )

  expect_true(
    all(is.na(result$Missing_Percent))
  )

})

# ============================================================
# TEST 08: SDTM calendar date parsing
# ============================================================

test_that("Complete SDTM dates are parsed correctly", {

  result <- parse_sdtm_date(
    c(
      "2026-01-01",
      "2026-12-05",
      "2026-12-05T14:30:00"
    )
  )

  expected <- as.Date(
    c(
      "2026-01-01",
      "2026-12-05",
      "2026-12-05"
    )
  )

  expect_equal(result, expected)

})

test_that("Partial and invalid dates are not imputed", {

  result <- parse_sdtm_date(
    c(
      "2026",
      "2026-01",
      "",
      NA_character_,
      "invalid",
      "2026-13-01",
      "2026-02-30",
      "2025-02-29"
    )
  )

  expect_true(all(is.na(result)))

})

test_that("Leap year dates are handled correctly", {

  result <- parse_sdtm_date(
    c(
      "2024-02-29",
      "2025-02-29"
    )
  )

  expect_equal(
    result[1],
    as.Date("2024-02-29")
  )

  expect_true(is.na(result[2]))

})

# ============================================================
# TEST 09: SDTM study day calculation
# ============================================================

test_that("Study day calculation follows the no-day-zero rule", {

  event_dates <- c(
    "2026-01-07",
    "2026-01-08",
    "2026-01-09",
    "2026-01-10",
    "2026-01-11",
    "2026-01-12"
  )

  reference_dates <- rep(
    "2026-01-10",
    length(event_dates)
  )

  result <- calculate_study_day(
    event_dates,
    reference_dates
  )

  expect_equal(
    result,
    c(-3, -2, -1, 1, 2, 3)
  )

  expect_false(any(result == 0))

})

test_that("Study day calculation handles missing dates", {

  result <- calculate_study_day(
    c("2026-01-10", NA, "2026-01"),
    rep("2026-01-10", 3)
  )

  expect_equal(
    result,
    c(1, NA_real_, NA_real_)
  )

})

test_that("Study day calculation handles calendar boundaries", {

  result <- calculate_study_day(
    c(
      "2026-01-01",
      "2024-03-01"
    ),
    c(
      "2025-12-31",
      "2024-02-28"
    )
  )

  expect_equal(result, c(2, 3))

})

# ============================================================
# TEST 10: Date order validation
# ============================================================

test_that("Chronological inconsistencies are identified", {

  data <- tibble(
    START = c(
      "2026-01-01",
      "2026-01-10",
      "2026-01-01",
      "2026-01-01",
      "2026-02"
    ),

    END = c(
      "2026-01-05",
      "2026-01-05",
      "2026-01-01",
      NA_character_,
      "2026-02-10"
    )
  )

  result <- check_date_order(
    data,
    "START",
    "END"
  )

  expect_equal(
    result$QC_Status,
    c(
      "PASS",
      "ERROR",
      "PASS",
      "NOT_EVALUABLE",
      "NOT_EVALUABLE"
    )
  )

})

# ============================================================
# TEST 11: Recorded study day validation
# ============================================================

test_that("Study day mismatches are detected", {

  data <- tibble(
    RFSTDTC = rep("2026-01-10", 6),

    AESTDTC = c(
      "2026-01-10",
      "2026-01-10",
      "2026-01-09",
      "2026-01-11",
      NA_character_,
      "2026-01-10"
    ),

    AESTDY = c(
      1,
      366,
      -1,
      NA,
      5,
      0
    )
  )

  result <- check_study_day(
    data,
    "AESTDTC",
    "AESTDY"
  )

  expect_equal(
    result$QC_Status,
    c(
      "PASS",
      "MISMATCH",
      "PASS",
      "MISSING_STUDY_DAY",
      "NOT_EVALUABLE",
      "MISMATCH"
    )
  )

  expect_equal(result$Expected_Day[2], 1)
  expect_equal(result$Recorded_Day[2], 366)

})

# ============================================================
# TEST 12: Serious adverse event consistency
# ============================================================

test_that("SAE classification inconsistencies are detected", {

  data <- tibble(

    AESER = c("N", "Y", "N", "Y", "N", NA),

    AEOUT = c(
      "RECOVERED/RESOLVED",
      "RECOVERED/RESOLVED",
      "FATAL",
      "RECOVERED/RESOLVED",
      "NOT RECOVERED/NOT RESOLVED",
      "RECOVERED/RESOLVED"
    ),

    AESDTH = c("N", "N", "Y", "N", "N", "N"),

    AESLIFE = c("N", "N", "N", "N", NA, "N"),

    AESHOSP = c("Y", "Y", "N", "N", "N", "N"),

    AESDISAB = rep("N", 6),

    AESCONG = rep("N", 6)
  )

  result <- check_ae_seriousness(data)

  expect_equal(
    result$SAE_Consistency_Status,
    c(
      "ERROR",
      "PASS",
      "ERROR",
      "REVIEW",
      "NOT_EVALUABLE",
      "NOT_EVALUABLE"
    )
  )

  expect_equal(
    result$Fatal_Outcome_Status[3],
    "ERROR"
  )

})

test_that("Severity alone does not determine seriousness", {

  data <- tibble(

    AESEV = c("MILD", "MODERATE", "SEVERE"),

    AESER = c("N", "Y", "N"),

    AEOUT = rep("RECOVERED/RESOLVED", 3),

    AESDTH = rep("N", 3),

    AESLIFE = rep("N", 3),

    AESHOSP = c("N", "Y", "N"),

    AESDISAB = rep("N", 3),

    AESCONG = rep("N", 3)
  )

  result <- check_ae_seriousness(data)

  expect_equal(
    result$SAE_Consistency_Status,
    rep("PASS", 3)
  )

})

# ============================================================
# TEST 13: Fatal outcome consistency
# ============================================================

test_that("Fatal outcomes require consistent seriousness flags", {

  data <- tibble(

    AESER = c("Y", "N", "Y", "Y", "N"),

    AEOUT = c(
      "FATAL",
      "FATAL",
      "FATAL",
      "FATAL",
      "RECOVERED/RESOLVED"
    ),

    AESDTH = c("Y", "Y", "N", NA, "N"),

    AESLIFE = rep("N", 5),

    AESHOSP = rep("N", 5),

    AESDISAB = rep("N", 5),

    AESCONG = rep("N", 5)
  )

  result <- check_ae_seriousness(data)

  expect_equal(
    result$Fatal_Outcome_Status,
    c(
      "PASS",
      "ERROR",
      "ERROR",
      "REVIEW",
      "NOT_APPLICABLE"
    )
  )

})

# ============================================================
# TEST 14: Exposure dose validation
# ============================================================

test_that("Exposure dose quality issues are identified", {

  data <- tibble(

    EXTRT = c(
      "XANOMELINE",
      "XANOMELINE",
      "XANOMELINE",
      "PLACEBO",
      "PLACEBO",
      "XANOMELINE",
      "XANOMELINE"
    ),

    EXDOSE = c(
      54,
      -10,
      0,
      0,
      5,
      NA,
      81
    ),

    EXDOSU = c(
      "mg",
      "mg",
      "mg",
      "mg",
      "mg",
      "mg",
      NA
    )
  )

  result <- check_exposure_dose(data)

  expect_equal(
    sum(result$Negative_Dose, na.rm = TRUE),
    1
  )

  expect_equal(
    sum(result$Missing_Dose),
    1
  )

  expect_equal(
    sum(result$Dose_Without_Unit),
    1
  )

  expect_equal(
    sum(result$Zero_Nonplacebo_Dose, na.rm = TRUE),
    1
  )

  expect_equal(
    sum(result$Nonzero_Placebo_Dose, na.rm = TRUE),
    1
  )

  expect_true(
    is.na(result$Zero_Nonplacebo_Dose[6])
  )

})

test_that("Placebo treatment names are normalised", {

  data <- tibble(
    EXTRT = c("placebo", " PLACEBO ", "Placebo"),
    EXDOSE = c(0, 0, 0),
    EXDOSU = rep("mg", 3)
  )

  result <- check_exposure_dose(data)

  expect_false(
    any(result$Zero_Nonplacebo_Dose)
  )

  expect_false(
    any(result$Nonzero_Placebo_Dose)
  )

})

# ============================================================
# TEST 15: DM and EX treatment date reconciliation
# ============================================================

test_that("Treatment date reconciliation detects mismatches", {

  dm <- tibble(

    STUDYID = rep("S1", 5),

    USUBJID = paste0("P", 1:5),

    RFXSTDTC = rep("2026-01-01", 5),

    RFXENDTC = c(
      "2026-01-10",
      "2026-01-10",
      "2026-01-10",
      "2026-01-10",
      NA_character_
    )
  )

  ex <- tibble(

    STUDYID = rep("S1", 6),

    USUBJID = c(
      "P1",
      "P2",
      "P3",
      "P4",
      "P4",
      "P5"
    ),

    EXSTDTC = c(
      "2026-01-01",
      "2026-01-02",
      "2026-01-01",
      "2026-01-01",
      "2026-01-11",
      "2026-01-01"
    ),

    EXENDTC = c(
      "2026-01-10",
      "2026-01-10",
      "2026-01-12",
      "2026-01-10",
      NA_character_,
      NA_character_
    )
  )

  result <- reconcile_exposure_dates(dm, ex) %>%
    arrange(USUBJID)

  expect_equal(
    result$First_Date_Status,
    c(
      "PASS",
      "MISMATCH",
      "PASS",
      "PASS",
      "PASS"
    )
  )

  expect_equal(
    result$Last_Date_Status,
    c(
      "PASS",
      "PASS",
      "MISMATCH",
      "NOT_EVALUABLE",
      "NOT_EVALUABLE"
    )
  )

  expect_equal(
    result$Last_Date_Before_EX_Start,
    c(
      "PASS",
      "PASS",
      "PASS",
      "REVIEW",
      "NOT_EVALUABLE"
    )
  )

  expect_equal(result$EX_Records[4], 2)

  expect_equal(result$Missing_EX_End[4], 1)

})

test_that("Exposure reconciliation rejects duplicate DM subjects", {

  dm <- tibble(
    STUDYID = c("S1", "S1"),
    USUBJID = c("P1", "P1"),
    RFXSTDTC = rep("2026-01-01", 2),
    RFXENDTC = rep("2026-01-10", 2)
  )

  ex <- tibble(
    STUDYID = "S1",
    USUBJID = "P1",
    EXSTDTC = "2026-01-01",
    EXENDTC = "2026-01-10"
  )

  expect_error(
    reconcile_exposure_dates(dm, ex),
    "requires valid subject keys"
  )

})

test_that("Exposure reconciliation rejects missing subject keys", {

  dm <- tibble(
    STUDYID = "S1",
    USUBJID = "P1",
    RFXSTDTC = "2026-01-01",
    RFXENDTC = "2026-01-10"
  )

  ex <- tibble(
    STUDYID = "S1",
    USUBJID = NA_character_,
    EXSTDTC = "2026-01-01",
    EXENDTC = "2026-01-10"
  )

  expect_error(
    reconcile_exposure_dates(dm, ex),
    "requires valid subject keys"
  )

})

# ============================================================
# TEST 16: Standardised QC summaries
# ============================================================

test_that("QC status summaries return correct counts and percentages", {

  data <- tibble(
    QC_Status = c(
      "PASS",
      "PASS",
      "ERROR",
      "NOT_EVALUABLE"
    )
  )

  result <- summarise_qc_status(data)

  expect_equal(
    sum(result$Records),
    4
  )

  expect_equal(
    sum(result$Percent),
    100
  )

  expect_equal(
    result$Records[result$Status == "PASS"],
    2
  )

  expect_equal(
    result$Percent[result$Status == "PASS"],
    50
  )

})

# ============================================================
# TEST 17: Regression testing with Pharmaverse datasets
# ============================================================

test_that("Pharmaverse subject integrity results remain stable", {

  dm <- pharmaversesdtm::dm
  ae <- pharmaversesdtm::ae
  ex <- pharmaversesdtm::ex

  keys <- c("STUDYID", "USUBJID")

  expect_equal(nrow(dm), 306)
  expect_equal(nrow(ae), 1191)
  expect_equal(nrow(ex), 591)

  expect_equal(
    nrow(missing_keys(dm, keys)),
    0
  )

  expect_equal(
    nrow(duplicate_keys(dm, keys)),
    0
  )

  expect_equal(
    nrow(missing_keys(ae, c(keys, "AESEQ"))),
    0
  )

  expect_equal(
    nrow(duplicate_keys(ae, c(keys, "AESEQ"))),
    0
  )

  expect_equal(
    nrow(missing_keys(ex, c(keys, "EXSEQ"))),
    0
  )

  expect_equal(
    nrow(duplicate_keys(ex, c(keys, "EXSEQ"))),
    0
  )

  expect_equal(
    nrow(check_subject_integrity(ae, dm)),
    0
  )

  expect_equal(
    nrow(check_subject_integrity(ex, dm)),
    0
  )

})

test_that("Pharmaverse missing data results remain stable", {

  result <- bind_rows(
    missing_profile(pharmaversesdtm::dm, "DM"),
    missing_profile(pharmaversesdtm::ae, "AE"),
    missing_profile(pharmaversesdtm::ex, "EX")
  )

  expect_equal(nrow(result), 80)

  expect_equal(
    sum(result$Missing_Total == 0),
    57
  )

  expect_equal(
    sum(
      result$Missing_Total > 0 &
        result$Missing_Total < result$Total_Records
    ),
    14
  )

  expect_equal(
    sum(
      result$Missing_Total == result$Total_Records
    ),
    9
  )

})

test_that("Pharmaverse SAE findings remain reproducible", {

  ae <- pharmaversesdtm::ae

  result <- check_ae_seriousness(ae)

  errors <- result %>%
    filter(SAE_Consistency_Status == "ERROR")

  expect_equal(nrow(errors), 33)

  expect_equal(
    n_distinct(
      errors$STUDYID,
      errors$USUBJID
    ),
    20
  )

  expect_equal(
    sum(result$Fatal_Outcome_Status == "ERROR"),
    3
  )

  expect_equal(
    sum(is_missing(ae$AEREL)),
    4
  )

})

test_that("Pharmaverse dose validation results remain stable", {

  result <- check_exposure_dose(
    pharmaversesdtm::ex
  )

  expect_equal(
    sum(result$Negative_Dose, na.rm = TRUE),
    0
  )

  expect_equal(
    sum(result$Missing_Dose),
    0
  )

  expect_equal(
    sum(result$Dose_Without_Unit),
    0
  )

  expect_equal(
    sum(result$Zero_Nonplacebo_Dose, na.rm = TRUE),
    0
  )

  expect_equal(
    sum(result$Nonzero_Placebo_Dose, na.rm = TRUE),
    0
  )

})

test_that("Pharmaverse temporal validation remains reproducible", {

  dm <- pharmaversesdtm::dm
  ae <- pharmaversesdtm::ae

  date_order <- check_date_order(
    ae,
    "AESTDTC",
    "AEENDTC"
  )

  expect_equal(
    sum(date_order$QC_Status == "ERROR"),
    0
  )

  expect_equal(
    sum(date_order$QC_Status == "PASS"),
    714
  )

  expect_equal(
    sum(date_order$QC_Status == "NOT_EVALUABLE"),
    477
  )

  ae_days <- ae %>%
    left_join(
      dm %>%
        select(STUDYID, USUBJID, RFSTDTC),
      by = c("STUDYID", "USUBJID")
    ) %>%
    check_study_day(
      "AESTDTC",
      "AESTDY"
    )

  expect_equal(
    sum(ae_days$QC_Status == "MISMATCH"),
    1
  )

  expect_equal(
    sum(ae_days$QC_Status == "PASS"),
    1164
  )

  expect_equal(
    sum(ae_days$QC_Status == "NOT_EVALUABLE"),
    26
  )

  mismatch <- ae_days %>%
    filter(QC_Status == "MISMATCH")

  # Independently identify the expected inconsistent record.
  expected_mismatch <- ae %>%
    inner_join(
      dm %>%
        select(STUDYID, USUBJID, RFSTDTC),
      by = c("STUDYID", "USUBJID")
    ) %>%
    filter(
      !is.na(AESTDY),
      AESTDY == 366,
      !is.na(AESTDTC),
      !is.na(RFSTDTC),
      substr(AESTDTC, 1, 10) ==
        substr(RFSTDTC, 1, 10)
    )

  expect_equal(nrow(expected_mismatch), 1L)
  expect_equal(nrow(mismatch), 1L)

  expect_equal(
    as.character(mismatch$STUDYID),
    as.character(expected_mismatch$STUDYID)
  )

  expect_equal(
    as.character(mismatch$USUBJID),
    as.character(expected_mismatch$USUBJID)
  )

  expect_equal(
    as.integer(mismatch$AESEQ),
    as.integer(expected_mismatch$AESEQ)
  )

  expect_equal(
    as.vector(mismatch$Recorded_Day),
    366
  )

  expect_equal(
    mismatch$Expected_Day,
    1
  )

})

test_that("Pharmaverse exposure reconciliation remains reproducible", {

  result <- reconcile_exposure_dates(
    pharmaversesdtm::dm,
    pharmaversesdtm::ex
  )

  expect_equal(nrow(result), 254)

  expect_equal(
    sum(result$First_Date_Status == "PASS"),
    254
  )

  expect_equal(
    sum(result$Last_Date_Status == "PASS"),
    248
  )

  expect_equal(
    sum(
      result$Last_Date_Status == "NOT_EVALUABLE"
    ),
    6
  )

  expect_equal(
    sum(
      result$Last_Date_Before_EX_Start == "REVIEW"
    ),
    4
  )

  expect_equal(
    sum(
      result$Last_Date_Before_EX_Start ==
        "NOT_EVALUABLE"
    ),
    2
  )

})

# ============================================================
# End of Automated Unit and Regression Tests
# ============================================================


# ============================================================
# Extended Unit, Boundary and Integration Tests
# Clinical Trial Data Quality and Validation Pipeline
# Author: Ruslan Kurmashev
# ============================================================

# ============================================================
# TEST 18: Smoke check integration
# ============================================================

test_that("Integrated QC smoke check returns valid results", {

  output <- capture.output({
    result <- qc_smoke_check()
  })

  expect_true(is.list(result))

  expect_named(
    result,
    c(
      "integrity",
      "missing",
      "adverse_events",
      "exposure",
      "ae_date_order",
      "ae_study_days",
      "reconciliation"
    )
  )

  expect_true(
    any(grepl(
      "QC FUNCTIONS SMOKE CHECK COMPLETED",
      output,
      fixed = TRUE
    ))
  )

  # Subject integrity

  expect_equal(
    nrow(result$integrity),
    8
  )

  expect_true(
    all(result$integrity$Findings == 0)
  )

  # Missing data profile

  expect_equal(
    nrow(result$missing),
    80
  )

  expect_equal(
    sum(result$missing$Missing_Total == 0),
    57
  )

  expect_equal(
    sum(
      result$missing$Missing_Total ==
        result$missing$Total_Records
    ),
    9
  )

  # Adverse event consistency

  expect_equal(
    nrow(result$adverse_events),
    1191
  )

  expect_equal(
    sum(
      result$adverse_events$SAE_Consistency_Status ==
        "ERROR"
    ),
    33
  )

  expect_equal(
    sum(
      result$adverse_events$Fatal_Outcome_Status ==
        "ERROR"
    ),
    3
  )

  # Exposure checks

  expect_equal(
    nrow(result$exposure),
    591
  )

  expect_equal(
    sum(
      result$exposure$Negative_Dose,
      na.rm = TRUE
    ),
    0
  )

  # Date order

  expect_equal(
    sum(
      result$ae_date_order$QC_Status ==
        "PASS"
    ),
    714
  )

  expect_equal(
    sum(
      result$ae_date_order$QC_Status ==
        "NOT_EVALUABLE"
    ),
    477
  )

  # Study day validation

  expect_equal(
    sum(
      result$ae_study_days$QC_Status ==
        "MISMATCH"
    ),
    1
  )

  # Exposure reconciliation

  expect_equal(
    nrow(result$reconciliation),
    254
  )

  expect_equal(
    sum(
      result$reconciliation$First_Date_Status ==
        "PASS"
    ),
    254
  )

  expect_equal(
    sum(
      result$reconciliation$Last_Date_Before_EX_Start ==
        "REVIEW"
    ),
    4
  )

})

# ============================================================
# TEST 19: Incomplete exposure start dates
# ============================================================

test_that("Incomplete exposure start dates are handled safely", {

  dm <- tibble(

    STUDYID = rep("S1", 4),

    USUBJID = c(
      "P1",
      "P2",
      "P3",
      "P4"
    ),

    RFXSTDTC = c(
      "2026-01-01",
      "2026-01-01",
      "2026-01-01",
      NA_character_
    ),

    RFXENDTC = rep(
      "2026-01-10",
      4
    )
  )

  ex <- tibble(

    STUDYID = rep("S1", 6),

    USUBJID = c(
      "P1",
      "P2",
      "P2",
      "P3",
      "P3",
      "P4"
    ),

    EXSTDTC = c(
      NA_character_,
      "2026-01-01",
      "2026-01",
      "2026-01-11",
      NA_character_,
      "2026-01-01"
    ),

    EXENDTC = c(
      "2026-01-10",
      "2026-01-05",
      "2026-01-10",
      NA_character_,
      "2026-01-10",
      "2026-01-10"
    )
  )

  result <- reconcile_exposure_dates(
    dm,
    ex
  ) %>%
    arrange(USUBJID)

  expect_equal(nrow(result), 4)

  # All first treatment dates are non-evaluable
  # because either DM or EX is incomplete

  expect_equal(
    result$First_Date_Status,
    rep("NOT_EVALUABLE", 4)
  )

  expect_equal(
    result$Missing_EX_Start,
    c(1, 1, 1, 0)
  )

  # A fully missing exposure start date
  # must not be estimated

  expect_true(
    is.na(result$First_EX_Date[1])
  )

  expect_true(
    is.na(result$Latest_Known_EX_Start[1])
  )

  # Partial dates must not be imputed

  expect_true(
    is.na(result$First_EX_Date[2])
  )

  expect_equal(
    result$Latest_Known_EX_Start[2],
    as.Date("2026-01-01")
  )

  # A known contradiction remains detectable
  # even if another exposure start date is missing

  expect_equal(
    result$Last_Date_Before_EX_Start,
    c(
      "NOT_EVALUABLE",
      "NOT_EVALUABLE",
      "REVIEW",
      "PASS"
    )
  )

  expect_equal(
    result$Last_Date_Status,
    c(
      "PASS",
      "PASS",
      "NOT_EVALUABLE",
      "PASS"
    )
  )

})

# ============================================================
# TEST 20: Invalid DM subject identifiers
# ============================================================

test_that("Missing DM subject identifiers prevent reconciliation", {

  dm <- tibble(
    STUDYID = "S1",
    USUBJID = NA_character_,
    RFXSTDTC = "2026-01-01",
    RFXENDTC = "2026-01-10"
  )

  ex <- tibble(
    STUDYID = "S1",
    USUBJID = "P1",
    EXSTDTC = "2026-01-01",
    EXENDTC = "2026-01-10"
  )

  expect_error(
    reconcile_exposure_dates(dm, ex),
    "requires valid subject keys"
  )

})

# ============================================================
# TEST 21: Missing input columns
# ============================================================

test_that("QC functions reject incomplete input structures", {

  invalid_data <- tibble(
    USUBJID = "P1"
  )

  expect_error(
    missing_keys(
      invalid_data,
      c("STUDYID", "USUBJID")
    ),
    "Required columns are missing"
  )

  expect_error(
    duplicate_keys(
      invalid_data,
      c("STUDYID", "USUBJID")
    ),
    "Required columns are missing"
  )

  expect_error(
    check_ae_seriousness(invalid_data),
    "Required columns are missing"
  )

  expect_error(
    check_exposure_dose(invalid_data),
    "Required columns are missing"
  )

  expect_error(
    check_date_order(
      invalid_data,
      "START",
      "END"
    ),
    "Required columns are missing"
  )

  expect_error(
    check_study_day(
      invalid_data,
      "AESTDTC",
      "AESTDY"
    ),
    "Required columns are missing"
  )

  expect_error(
    summarise_qc_status(invalid_data),
    "Required columns are missing"
  )

})

# ============================================================
# TEST 22: Empty clinical datasets
# ============================================================

test_that("Empty clinical datasets are handled consistently", {

  empty_data <- tibble(
    STUDYID = character(),
    USUBJID = character(),
    AESEQ = numeric()
  )

  keys <- c(
    "STUDYID",
    "USUBJID",
    "AESEQ"
  )

  expect_equal(
    nrow(
      missing_keys(empty_data, keys)
    ),
    0
  )

  expect_equal(
    nrow(
      duplicate_keys(empty_data, keys)
    ),
    0
  )

  expect_equal(
    nrow(
      valid_subjects(empty_data)
    ),
    0
  )

  expect_equal(
    nrow(
      check_subject_integrity(
        empty_data,
        empty_data
      )
    ),
    0
  )

})

test_that("An empty reference identifies all valid unmatched subjects", {

  dm <- tibble(
    STUDYID = character(),
    USUBJID = character()
  )

  ae <- tibble(
    STUDYID = c("S1", "S1", "S1"),
    USUBJID = c("P1", "P1", "P2")
  )

  result <- check_subject_integrity(
    ae,
    dm
  )

  expect_equal(nrow(result), 2)

  expect_setequal(
    result$USUBJID,
    c("P1", "P2")
  )

})

# ============================================================
# TEST 23: Date parsing without complete dates
# ============================================================

test_that("Entirely incomplete date vectors return missing dates", {

  result <- parse_sdtm_date(
    c(
      NA_character_,
      "",
      " ",
      "2026",
      "2026-02",
      "unknown"
    )
  )

  expect_s3_class(result, "Date")

  expect_equal(
    length(result),
    6
  )

  expect_true(
    all(is.na(result))
  )

})

test_that("Date parsing supports empty input vectors", {

  result <- parse_sdtm_date(
    character()
  )

  expect_s3_class(result, "Date")

  expect_length(result, 0)

})

test_that("Study day calculation handles missing reference dates", {

  result <- calculate_study_day(

    c(
      "2026-01-01",
      "2026-01-02",
      "2026-01-03"
    ),

    c(
      NA_character_,
      "2026-01",
      "2026-01-03"
    )
  )

  expect_equal(
    result,
    c(
      NA_real_,
      NA_real_,
      1
    )
  )

})

# ============================================================
# TEST 24: Missing and invalid seriousness flags
# ============================================================

test_that("Unrecognised seriousness flags are not treated as valid", {

  data <- tibble(

    AESER = c(
      "UNKNOWN",
      "Y",
      "N",
      "Y"
    ),

    AEOUT = c(
      "FATAL",
      NA_character_,
      "RECOVERED/RESOLVED",
      "FATAL"
    ),

    AESDTH = c(
      "Y",
      "N",
      "N",
      "UNKNOWN"
    ),

    AESLIFE = c(
      "N",
      NA_character_,
      "UNKNOWN",
      "N"
    ),

    AESHOSP = rep("N", 4),

    AESDISAB = rep("N", 4),

    AESCONG = rep("N", 4)
  )

  result <- check_ae_seriousness(data)

  expect_equal(
    result$SAE_Consistency_Status,
    rep("NOT_EVALUABLE", 4)
  )

  expect_equal(
    result$Fatal_Outcome_Status,
    c(
      "NOT_EVALUABLE",
      "NOT_EVALUABLE",
      "NOT_APPLICABLE",
      "NOT_EVALUABLE"
    )
  )

})

test_that("A known positive criterion remains detectable with missing flags", {

  data <- tibble(

    AESER = "N",

    AEOUT = "NOT RECOVERED/NOT RESOLVED",

    AESDTH = NA_character_,

    AESLIFE = NA_character_,

    AESHOSP = "Y",

    AESDISAB = "N",

    AESCONG = "N"
  )

  result <- check_ae_seriousness(data)

  expect_true(
    result$Any_Serious_Criterion
  )

  expect_false(
    result$All_Criteria_Negative
  )

  expect_equal(
    result$SAE_Consistency_Status,
    "ERROR"
  )

})

# ============================================================
# TEST 25: Missing exposure treatment information
# ============================================================

test_that("Missing treatment names prevent placebo-specific checks", {

  data <- tibble(

    EXTRT = c(
      NA_character_,
      "",
      "XANOMELINE"
    ),

    EXDOSE = c(
      0,
      54,
      NA_real_
    ),

    EXDOSU = c(
      "mg",
      "",
      NA_character_
    )
  )

  result <- check_exposure_dose(data)

  expect_true(
    all(
      is.na(result$Zero_Nonplacebo_Dose)
    )
  )

  expect_true(
    all(
      is.na(result$Nonzero_Placebo_Dose)
    )
  )

  expect_equal(
    result$Missing_Dose,
    c(FALSE, FALSE, TRUE)
  )

  expect_equal(
    result$Dose_Without_Unit,
    c(FALSE, TRUE, FALSE)
  )

})

# ============================================================
# TEST 26: Empty QC summaries
# ============================================================

test_that("Empty status summaries contain no misleading results", {

  data <- tibble(
    QC_Status = character()
  )

  result <- summarise_qc_status(data)

  expect_equal(
    nrow(result),
    0
  )

  expect_named(
    result,
    c(
      "Status",
      "Records",
      "Percent"
    )
  )

})

# ============================================================
# TEST 27: Input data preservation
# ============================================================

test_that("Quality control functions do not modify input datasets", {

  original_ae <- pharmaversesdtm::ae
  original_ex <- pharmaversesdtm::ex
  original_dm <- pharmaversesdtm::dm

  ae <- original_ae
  ex <- original_ex
  dm <- original_dm

  invisible(
    check_ae_seriousness(ae)
  )

  invisible(
    check_exposure_dose(ex)
  )

  invisible(
    reconcile_exposure_dates(dm, ex)
  )

  expect_identical(
    ae,
    original_ae
  )

  expect_identical(
    ex,
    original_ex
  )

  expect_identical(
    dm,
    original_dm
  )

})

# ============================================================
# End of Extended Test Suite
# ============================================================
