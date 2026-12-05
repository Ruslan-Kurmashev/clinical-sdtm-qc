# ============================================================
# Clinical Trial Data Quality and Validation Pipeline
# Reusable Quality Control Functions
# Author: Ruslan Kurmashev
# ============================================================

library(dplyr)

# ============================================================
# 1. Input validation
# ============================================================

assert_columns <- function(data, columns) {

  if (!is.data.frame(data)) {
    stop("Input must be a data.frame or tibble.")
  }

  absent_columns <- setdiff(columns, names(data))

  if (length(absent_columns) > 0) {
    stop(
      paste(
        "Required columns are missing:",
        paste(absent_columns, collapse = ", ")
      )
    )
  }

  invisible(TRUE)
}

# ============================================================
# 2. Missing value detection
# ============================================================

is_missing <- function(x) {

  is.na(x) |
    trimws(as.character(x)) == ""
}

# ============================================================
# 3. Missing record keys
# ============================================================

missing_keys <- function(data, keys) {

  assert_columns(data, keys)

  data %>%
    filter(
      if_any(
        all_of(keys),
        is_missing
      )
    )
}

# ============================================================
# 4. Duplicate record keys
# ============================================================

duplicate_keys <- function(data, keys) {

  assert_columns(data, keys)

  data %>%
    filter(
      !if_any(
        all_of(keys),
        is_missing
      )
    ) %>%
    group_by(
      across(all_of(keys))
    ) %>%
    summarise(
      n = n(),
      .groups = "drop"
    ) %>%
    filter(n > 1)
}

# ============================================================
# 5. Valid unique subject identifiers
# ============================================================

valid_subjects <- function(
    data,
    keys = c("STUDYID", "USUBJID")
) {

  assert_columns(data, keys)

  data %>%
    filter(
      !if_any(
        all_of(keys),
        is_missing
      )
    ) %>%
    select(all_of(keys)) %>%
    distinct()
}

# ============================================================
# 6. Cross-domain referential integrity
# ============================================================

check_subject_integrity <- function(
    data,
    reference,
    keys = c("STUDYID", "USUBJID")
) {

  data_subjects <- valid_subjects(
    data,
    keys
  )

  reference_subjects <- valid_subjects(
    reference,
    keys
  )

  anti_join(
    data_subjects,
    reference_subjects,
    by = keys
  )
}

# ============================================================
# 7. Missing data profiling
# ============================================================

missing_profile <- function(data, domain) {

  assert_columns(data, character())

  total_records <- nrow(data)

  na_count <- vapply(

    data,

    function(x) {
      sum(is.na(x))
    },

    integer(1)
  )

  blank_count <- vapply(

    data,

    function(x) {

      if (is.character(x)) {

        sum(
          trimws(x) == "",
          na.rm = TRUE
        )

      } else {

        0L
      }
    },

    integer(1)
  )

  missing_total <- unname(
    na_count + blank_count
  )

  missing_percent <- if (
    total_records > 0
  ) {

    round(
      100 * missing_total /
        total_records,
      2
    )

  } else {

    rep(NA_real_, ncol(data))
  }

  data.frame(

    Domain = rep(domain, ncol(data)),

    Variable = names(data),

    Total_Records = rep(
      total_records,
      ncol(data)
    ),

    NA_Count = unname(na_count),

    Blank_Count = unname(blank_count),

    Missing_Total = missing_total,

    Missing_Percent = missing_percent

  ) %>%

    arrange(
      desc(Missing_Percent)
    )
}

# ============================================================
# 8. SDTM calendar date parsing
# ============================================================

parse_sdtm_date <- function(x) {

  x <- trimws(as.character(x))

  result <- rep(
    as.Date(NA_character_),
    length(x)
  )

  complete <- !is.na(x) &
    grepl(
      "^[0-9]{4}-[0-9]{2}-[0-9]{2}($|T)",
      x
    )

  if (any(complete)) {

    raw_date <- substr(
      x[complete],
      1,
      10
    )

    parsed <- suppressWarnings(

      as.Date(
        raw_date,
        format = "%Y-%m-%d"
      )
    )

    valid <- !is.na(parsed) &
      format(
        parsed,
        "%Y-%m-%d"
      ) == raw_date

    parsed[!valid] <- as.Date(
      NA_character_
    )

    result[complete] <- parsed
  }

  result
}

# ============================================================
# 9. SDTM study day calculation
# ============================================================

calculate_study_day <- function(
    event_date,
    reference_date
) {

  event_date <- parse_sdtm_date(
    event_date
  )

  reference_date <- parse_sdtm_date(
    reference_date
  )

  difference <- as.numeric(
    event_date - reference_date
  )

  ifelse(

    difference >= 0,

    difference + 1,

    difference
  )
}

# ============================================================
# 10. Date order validation
# ============================================================

check_date_order <- function(
    data,
    start_var,
    end_var
) {

  assert_columns(
    data,
    c(start_var, end_var)
  )

  data %>%

    mutate(

      QC_Start = parse_sdtm_date(
        .data[[start_var]]
      ),

      QC_End = parse_sdtm_date(
        .data[[end_var]]
      ),

      QC_Status = case_when(

        is.na(QC_Start) |
          is.na(QC_End) ~
          "NOT_EVALUABLE",

        QC_End < QC_Start ~
          "ERROR",

        TRUE ~
          "PASS"
      )
    )
}

# ============================================================
# 11. Study day validation
# ============================================================

check_study_day <- function(
    data,
    date_var,
    day_var,
    reference_var = "RFSTDTC"
) {

  assert_columns(

    data,

    c(
      date_var,
      day_var,
      reference_var
    )
  )

  data %>%

    mutate(

      Expected_Day = calculate_study_day(

        .data[[date_var]],

        .data[[reference_var]]
      ),

      Recorded_Day = .data[[day_var]],

      QC_Status = case_when(

        is.na(Expected_Day) ~
          "NOT_EVALUABLE",

        is.na(Recorded_Day) ~
          "MISSING_STUDY_DAY",

        Recorded_Day != Expected_Day ~
          "MISMATCH",

        TRUE ~
          "PASS"
      )
    )
}

# ============================================================
# 12. Adverse event seriousness validation
# ============================================================

check_ae_seriousness <- function(data) {

  seriousness_flags <- c(

    "AESDTH",
    "AESLIFE",
    "AESHOSP",
    "AESDISAB",
    "AESCONG"
  )

  assert_columns(

    data,

    c(
      "AESER",
      "AEOUT",
      seriousness_flags
    )
  )

  data %>%

    mutate(

      Any_Serious_Criterion = if_any(

        all_of(seriousness_flags),

        ~ .x %in% "Y"
      ),

      All_Criteria_Negative = if_all(

        all_of(seriousness_flags),

        ~ .x %in% "N"
      ),

      SAE_Consistency_Status = case_when(

        !(AESER %in% c("Y", "N")) ~
          "NOT_EVALUABLE",

        AESER == "N" &
          Any_Serious_Criterion ~
          "ERROR",

        AESER == "Y" &
          All_Criteria_Negative ~
          "REVIEW",

        AESER == "Y" &
          Any_Serious_Criterion ~
          "PASS",

        AESER == "N" &
          All_Criteria_Negative ~
          "PASS",

        TRUE ~
          "NOT_EVALUABLE"
      ),

      Fatal_Outcome_Status = case_when(

        is_missing(AEOUT) ~
          "NOT_EVALUABLE",

        AEOUT != "FATAL" ~
          "NOT_APPLICABLE",

        is_missing(AESDTH) |
          is_missing(AESER) ~
          "REVIEW",

        AESDTH %in% "N" |
          AESER %in% "N" ~
          "ERROR",

        AESDTH %in% "Y" &
          AESER %in% "Y" ~
          "PASS",

        TRUE ~
          "NOT_EVALUABLE"
      )
    )
}

# ============================================================
# 13. Exposure dose validation
# ============================================================

check_exposure_dose <- function(data) {

  assert_columns(

    data,

    c(
      "EXTRT",
      "EXDOSE",
      "EXDOSU"
    )
  )

  data %>%

    mutate(

      Negative_Dose =

        !is_missing(EXDOSE) &
        EXDOSE < 0,

      Missing_Dose =

        is_missing(EXDOSE),

      Dose_Without_Unit =

        !is_missing(EXDOSE) &
        is_missing(EXDOSU),

      Zero_Nonplacebo_Dose = case_when(

        is_missing(EXDOSE) |
          is_missing(EXTRT) ~
          NA,

        toupper(trimws(EXTRT)) ==
          "PLACEBO" ~
          FALSE,

        TRUE ~
          EXDOSE == 0
      ),

      Nonzero_Placebo_Dose = case_when(

        is_missing(EXDOSE) |
          is_missing(EXTRT) ~
          NA,

        toupper(trimws(EXTRT)) !=
          "PLACEBO" ~
          FALSE,

        TRUE ~
          EXDOSE != 0
      )
    )
}

# ============================================================
# 14. DM and EX treatment date reconciliation
# ============================================================

reconcile_exposure_dates <- function(dm, ex) {

  keys <- c("STUDYID", "USUBJID")

  assert_columns(

    dm,

    c(
      keys,
      "RFXSTDTC",
      "RFXENDTC"
    )
  )

  assert_columns(

    ex,

    c(
      keys,
      "EXSTDTC",
      "EXENDTC"
    )
  )

  if (

    nrow(missing_keys(dm, keys)) > 0 ||

    nrow(duplicate_keys(dm, keys)) > 0 ||

    nrow(missing_keys(ex, keys)) > 0

  ) {

    stop(
      paste(
        "Exposure date reconciliation",
        "requires valid subject keys",
        "and unique DM subject records."
      )
    )
  }

  ex_subject_dates <- ex %>%

    mutate(

      Start_Date = parse_sdtm_date(
        EXSTDTC
      ),

      End_Date = parse_sdtm_date(
        EXENDTC
      )
    ) %>%

    group_by(
      STUDYID,
      USUBJID
    ) %>%

    summarise(

      EX_Records = n(),

      Missing_EX_Start = sum(
        is.na(Start_Date)
      ),

      Missing_EX_End = sum(
        is.na(End_Date)
      ),

      First_EX_Date = if (
        all(!is.na(Start_Date))
      ) {

        min(Start_Date)

      } else {

        as.Date(NA_character_)
      },

      Last_EX_Date = if (
        all(!is.na(End_Date))
      ) {

        max(End_Date)

      } else {

        as.Date(NA_character_)
      },

      Latest_Known_EX_Start = if (
        any(!is.na(Start_Date))
      ) {

        max(
          Start_Date,
          na.rm = TRUE
        )

      } else {

        as.Date(NA_character_)
      },

      .groups = "drop"
    )

  dm %>%

    inner_join(
      ex_subject_dates,
      by = keys
    ) %>%

    mutate(

      DM_First_Date = parse_sdtm_date(
        RFXSTDTC
      ),

      DM_Last_Date = parse_sdtm_date(
        RFXENDTC
      ),

      First_Date_Status = case_when(

        is.na(DM_First_Date) |
          is.na(First_EX_Date) ~
          "NOT_EVALUABLE",

        DM_First_Date != First_EX_Date ~
          "MISMATCH",

        TRUE ~
          "PASS"
      ),

      Last_Date_Status = case_when(

        is.na(DM_Last_Date) |
          is.na(Last_EX_Date) ~
          "NOT_EVALUABLE",

        DM_Last_Date != Last_EX_Date ~
          "MISMATCH",

        TRUE ~
          "PASS"
      ),

      Last_Date_Before_EX_Start = case_when(

        is.na(DM_Last_Date) |
          is.na(Latest_Known_EX_Start) ~
          "NOT_EVALUABLE",

        DM_Last_Date <
          Latest_Known_EX_Start ~
          "REVIEW",

        Missing_EX_Start > 0 ~
          "NOT_EVALUABLE",

        TRUE ~
          "PASS"
      )
    )
}

# ============================================================
# 15. Standardised QC status summary
# ============================================================

summarise_qc_status <- function(
    data,
    status_var = "QC_Status"
) {

  assert_columns(
    data,
    status_var
  )

  data %>%

    count(

      Status = .data[[status_var]],

      name = "Records"
    ) %>%

    mutate(

      Percent = round(

        100 * Records /
          sum(Records),

        2
      )
    )
}

# ============================================================
# 16. Smoke check using Pharmaverse datasets
# ============================================================

qc_smoke_check <- function() {

  dm <- pharmaversesdtm::dm
  ae <- pharmaversesdtm::ae
  ex <- pharmaversesdtm::ex

  subject_keys <- c(
    "STUDYID",
    "USUBJID"
  )

  cat(
    "\n============================================================\n",
    "QC FUNCTIONS SMOKE CHECK\n",
    "============================================================\n",
    sep = ""
  )

  # Subject integrity

  integrity_summary <- data.frame(

    Check = c(

      "DM missing keys",
      "AE missing keys",
      "EX missing keys",
      "DM duplicate keys",
      "AE duplicate keys",
      "EX duplicate keys",
      "AE subjects not in DM",
      "EX subjects not in DM"
    ),

    Findings = c(

      nrow(
        missing_keys(dm, subject_keys)
      ),

      nrow(
        missing_keys(
          ae,
          c(subject_keys, "AESEQ")
        )
      ),

      nrow(
        missing_keys(
          ex,
          c(subject_keys, "EXSEQ")
        )
      ),

      nrow(
        duplicate_keys(dm, subject_keys)
      ),

      nrow(
        duplicate_keys(
          ae,
          c(subject_keys, "AESEQ")
        )
      ),

      nrow(
        duplicate_keys(
          ex,
          c(subject_keys, "EXSEQ")
        )
      ),

      nrow(
        check_subject_integrity(ae, dm)
      ),

      nrow(
        check_subject_integrity(ex, dm)
      )
    )
  )

  cat("\n--- Subject Integrity ---\n")

  print(
    integrity_summary,
    row.names = FALSE
  )

  # Missing data

  missing_summary <- bind_rows(

    missing_profile(dm, "DM"),

    missing_profile(ae, "AE"),

    missing_profile(ex, "EX")
  )

  cat("\n--- Missing Data Profile ---\n")

  print(

    missing_summary %>%

      group_by(Domain) %>%

      summarise(

        Variables = n(),

        Complete = sum(
          Missing_Total == 0
        ),

        Partial = sum(
          Missing_Total > 0 &
            Missing_Total < Total_Records
        ),

        Completely_Missing = sum(
          Missing_Total == Total_Records
        ),

        .groups = "drop"
      )
  )

  # Adverse event seriousness

  ae_checked <- check_ae_seriousness(ae)

  cat("\n--- AE Seriousness Consistency ---\n")

  print(

    summarise_qc_status(
      ae_checked,
      "SAE_Consistency_Status"
    )
  )

  cat("\n--- Fatal Outcome Consistency ---\n")

  print(

    summarise_qc_status(
      ae_checked,
      "Fatal_Outcome_Status"
    )
  )

  # Exposure dose validation

  ex_checked <- check_exposure_dose(ex)

  cat("\n--- Exposure Dose Validation ---\n")

  print(

    ex_checked %>%

      summarise(

        across(

          c(
            Negative_Dose,
            Missing_Dose,
            Dose_Without_Unit,
            Zero_Nonplacebo_Dose,
            Nonzero_Placebo_Dose
          ),

          ~ sum(.x, na.rm = TRUE)
        )
      )
  )

  # Date order

  ae_date_order <- check_date_order(

    ae,

    "AESTDTC",

    "AEENDTC"
  )

  cat("\n--- AE Date Order ---\n")

  print(

    summarise_qc_status(
      ae_date_order
    )
  )

  # Study day validation

  ae_study_days <- ae %>%

    left_join(

      dm %>%

        select(

          STUDYID,

          USUBJID,

          RFSTDTC
        ),

      by = subject_keys
    ) %>%

    check_study_day(

      "AESTDTC",

      "AESTDY"
    )

  cat("\n--- AE Start Study Day ---\n")

  print(

    summarise_qc_status(
      ae_study_days
    )
  )

  # Treatment date reconciliation

  reconciliation <- reconcile_exposure_dates(
    dm,
    ex
  )

  cat("\n--- First Treatment Date ---\n")

  print(

    summarise_qc_status(

      reconciliation,

      "First_Date_Status"
    )
  )

  cat("\n--- Last Treatment Date ---\n")

  print(

    summarise_qc_status(

      reconciliation,

      "Last_Date_Status"
    )
  )

  cat(
    "\n--- DM Last Date Before Known EX Start ---\n"
  )

  print(

    summarise_qc_status(

      reconciliation,

      "Last_Date_Before_EX_Start"
    )
  )

  cat("\n--- Subjects Requiring Date Review ---\n")

  print(

    reconciliation %>%

      filter(

        Last_Date_Before_EX_Start ==
          "REVIEW"
      ) %>%

      select(

        STUDYID,

        USUBJID,

        DM_Last_Date,

        Latest_Known_EX_Start,

        Last_Date_Before_EX_Start
      ),

    n = Inf,

    width = Inf
  )

  cat(

    "\n============================================================\n",

    "QC FUNCTIONS SMOKE CHECK COMPLETED\n",

    "============================================================\n",

    sep = ""
  )

  invisible(

    list(

      integrity = integrity_summary,

      missing = missing_summary,

      adverse_events = ae_checked,

      exposure = ex_checked,

      ae_date_order = ae_date_order,

      ae_study_days = ae_study_days,

      reconciliation = reconciliation
    )
  )
}

# ============================================================
# End of QC Functions Library
# ============================================================
