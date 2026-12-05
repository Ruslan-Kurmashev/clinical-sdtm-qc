# ============================================================
# Clinical Trial Data Quality and Validation Pipeline
# Module 06: Temporal Consistency Checks
# Author: Ruslan Kurmashev
# ============================================================

library(dplyr)
library(pharmaversesdtm)

# ============================================================
# 1. Load clinical datasets
# ============================================================

dm <- pharmaversesdtm::dm
ae <- pharmaversesdtm::ae
ex <- pharmaversesdtm::ex

subject_keys <- c("STUDYID", "USUBJID")

# ============================================================
# 2. Helper functions
# ============================================================

is_missing <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

# Parse complete calendar dates without imputing missing values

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

    raw_date <- substr(x[complete], 1, 10)

    parsed <- suppressWarnings(
      as.Date(raw_date, format = "%Y-%m-%d")
    )

    invalid <- is.na(parsed) |
      format(parsed, "%Y-%m-%d") != raw_date

    parsed[invalid] <- as.Date(NA_character_)

    result[complete] <- parsed
  }

  result
}

# Calculate SDTM study day
# Study day 0 does not exist

calculate_study_day <- function(
    event_date,
    reference_date
) {

  event_date <- parse_sdtm_date(event_date)
  reference_date <- parse_sdtm_date(reference_date)

  difference <- as.numeric(
    event_date - reference_date
  )

  ifelse(
    difference >= 0,
    difference + 1,
    difference
  )
}

# Validate chronological order

check_date_order <- function(
    data,
    start_var,
    end_var
) {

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
          is.na(QC_End) ~ "NOT_EVALUABLE",

        QC_End < QC_Start ~ "ERROR",

        TRUE ~ "PASS"
      )
    )
}

# Validate recorded study days

check_study_day <- function(
    data,
    date_var,
    day_var
) {

  data %>%
    mutate(

      Expected_Day = calculate_study_day(
        .data[[date_var]],
        RFSTDTC
      ),

      Recorded_Day = .data[[day_var]],

      QC_Status = case_when(

        is.na(Expected_Day) ~
          "NOT_EVALUABLE",

        is.na(Recorded_Day) ~
          "MISSING_STUDY_DAY",

        Recorded_Day != Expected_Day ~
          "MISMATCH",

        TRUE ~ "PASS"
      )
    )
}

# ============================================================
# 3. Prepare subject reference dates
# ============================================================

dm_dates <- dm %>%
  select(
    STUDYID,
    USUBJID,
    RFSTDTC,
    RFENDTC,
    RFXSTDTC,
    RFXENDTC
  )

ae_dates <- ae %>%
  left_join(
    dm_dates,
    by = subject_keys
  )

ex_dates <- ex %>%
  left_join(
    dm_dates,
    by = subject_keys
  )

# ============================================================
# 4. Date order validation
# ============================================================

date_checks <- list(

  DM_Reference_Period = check_date_order(
    dm,
    "RFSTDTC",
    "RFENDTC"
  ),

  DM_Treatment_Period = check_date_order(
    dm,
    "RFXSTDTC",
    "RFXENDTC"
  ),

  AE_Event_Period = check_date_order(
    ae,
    "AESTDTC",
    "AEENDTC"
  ),

  EX_Treatment_Period = check_date_order(
    ex,
    "EXSTDTC",
    "EXENDTC"
  )
)

date_order_summary <- bind_rows(

  lapply(
    date_checks,
    function(x) {

      data.frame(

        Total = nrow(x),

        Evaluated = sum(
          x$QC_Status != "NOT_EVALUABLE"
        ),

        Passed = sum(
          x$QC_Status == "PASS"
        ),

        Errors = sum(
          x$QC_Status == "ERROR"
        ),

        Not_Evaluable = sum(
          x$QC_Status == "NOT_EVALUABLE"
        )
      )
    }
  ),

  .id = "Check"
)

cat("\n")
cat("============================================================\n")
cat("DATE ORDER VALIDATION\n")
cat("============================================================\n")

print(
  date_order_summary,
  row.names = FALSE
)

# ============================================================
# 5. Study day validation
# ============================================================

study_day_checks <- list(

  DM_Collection_Day = check_study_day(
    dm,
    "DMDTC",
    "DMDY"
  ),

  AE_Start_Day = check_study_day(
    ae_dates,
    "AESTDTC",
    "AESTDY"
  ),

  AE_End_Day = check_study_day(
    ae_dates,
    "AEENDTC",
    "AEENDY"
  ),

  EX_Start_Day = check_study_day(
    ex_dates,
    "EXSTDTC",
    "EXSTDY"
  ),

  EX_End_Day = check_study_day(
    ex_dates,
    "EXENDTC",
    "EXENDY"
  )
)

study_day_summary <- bind_rows(

  lapply(
    study_day_checks,
    function(x) {

      data.frame(

        Total = nrow(x),

        Passed = sum(
          x$QC_Status == "PASS"
        ),

        Mismatches = sum(
          x$QC_Status == "MISMATCH"
        ),

        Missing_Study_Day = sum(
          x$QC_Status == "MISSING_STUDY_DAY"
        ),

        Not_Evaluable = sum(
          x$QC_Status == "NOT_EVALUABLE"
        ),

        Zero_Study_Day = sum(
          x$Recorded_Day == 0,
          na.rm = TRUE
        )
      )
    }
  ),

  .id = "Check"
)

cat("\n")
cat("============================================================\n")
cat("STUDY DAY VALIDATION\n")
cat("============================================================\n")

print(
  study_day_summary,
  row.names = FALSE
)

# ============================================================
# 6. DM and EX treatment date reconciliation
# ============================================================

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

    .groups = "drop"
  )

ex_reconciliation <- dm %>%

  inner_join(
    ex_subject_dates,
    by = subject_keys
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

      TRUE ~ "PASS"
    ),

    Last_Date_Status = case_when(

      is.na(DM_Last_Date) |
        is.na(Last_EX_Date) ~
        "NOT_EVALUABLE",

      DM_Last_Date != Last_EX_Date ~
        "MISMATCH",

      TRUE ~ "PASS"
    )
  )

cat("\n")
cat("============================================================\n")
cat("FIRST TREATMENT DATE RECONCILIATION\n")
cat("============================================================\n")

print(
  ex_reconciliation %>%
    count(First_Date_Status)
)

cat("\n")
cat("============================================================\n")
cat("LAST TREATMENT DATE RECONCILIATION\n")
cat("============================================================\n")

print(
  ex_reconciliation %>%
    count(Last_Date_Status)
)

# ============================================================
# 7. Subjects with incomplete treatment dates
# ============================================================

incomplete_treatment_dates <- ex_reconciliation %>%

  filter(

    Missing_EX_Start > 0 |
      Missing_EX_End > 0 |
      is.na(DM_First_Date) |
      is.na(DM_Last_Date)
  ) %>%

  select(

    STUDYID,
    USUBJID,
    EX_Records,
    Missing_EX_Start,
    Missing_EX_End,
    DM_First_Date,
    DM_Last_Date,
    First_EX_Date,
    Last_EX_Date,
    First_Date_Status,
    Last_Date_Status
  )

cat("\n")
cat("============================================================\n")
cat("SUBJECTS WITH INCOMPLETE TREATMENT DATES\n")
cat("============================================================\n")

print(
  incomplete_treatment_dates,
  n = Inf,
  width = Inf
)

# ============================================================
# 8. Treatment date discrepancies
# ============================================================

treatment_date_mismatches <- ex_reconciliation %>%

  filter(

    First_Date_Status == "MISMATCH" |
      Last_Date_Status == "MISMATCH"
  ) %>%

  select(

    STUDYID,
    USUBJID,
    EX_Records,
    DM_First_Date,
    First_EX_Date,
    First_Date_Status,
    DM_Last_Date,
    Last_EX_Date,
    Last_Date_Status
  )

cat("\n")
cat("============================================================\n")
cat("TREATMENT DATE MISMATCHES\n")
cat("============================================================\n")

print(
  treatment_date_mismatches,
  n = Inf,
  width = Inf
)

# ============================================================
# 9. Detailed date order findings
# ============================================================

cat("\n")
cat("============================================================\n")
cat("DETAILED DATE ORDER FINDINGS\n")
cat("============================================================\n")

for (check_name in names(date_checks)) {

  cat(
    "\n---",
    check_name,
    "Errors ---\n"
  )

  print(

    date_checks[[check_name]] %>%

      filter(
        QC_Status == "ERROR"
      ) %>%

      select(
        any_of(c(

          "STUDYID",
          "USUBJID",
          "AESEQ",
          "EXSEQ",
          "QC_Start",
          "QC_End",
          "QC_Status"
        ))
      ),

    n = 20,
    width = Inf
  )
}

# ============================================================
# 10. Detailed study day findings
# ============================================================

cat("\n")
cat("============================================================\n")
cat("DETAILED STUDY DAY FINDINGS\n")
cat("============================================================\n")

for (check_name in names(study_day_checks)) {

  cat(
    "\n---",
    check_name,
    "Findings ---\n"
  )

  print(

    study_day_checks[[check_name]] %>%

      filter(

        QC_Status %in% c(
          "MISMATCH",
          "MISSING_STUDY_DAY"
        ) |
          (!is.na(Recorded_Day) &
             Recorded_Day == 0)
      ) %>%

      select(
        any_of(c(

          "STUDYID",
          "USUBJID",
          "AESEQ",
          "EXSEQ",
          "RFSTDTC",
          "DMDTC",
          "AESTDTC",
          "AEENDTC",
          "EXSTDTC",
          "EXENDTC",
          "Recorded_Day",
          "Expected_Day",
          "QC_Status"
        ))
      ),

    n = 20,
    width = Inf
  )
}

# ============================================================
# 11. Final temporal quality summary
# ============================================================

temporal_quality_summary <- data.frame(

  Rule_ID = c(

    "TMP-001",
    "TMP-002",
    "TMP-003",
    "TMP-004",
    "TMP-005",
    "TMP-006",
    "TMP-007"
  ),

  Check = c(

    "Date order errors",
    "Date order not evaluable",
    "Study day mismatches",
    "Missing calculated study days",
    "Recorded study day zero",
    "First treatment date mismatches",
    "Last treatment date mismatches"
  ),

  Findings = c(

    sum(date_order_summary$Errors),

    sum(date_order_summary$Not_Evaluable),

    sum(study_day_summary$Mismatches),

    sum(study_day_summary$Missing_Study_Day),

    sum(study_day_summary$Zero_Study_Day),

    sum(
      ex_reconciliation$First_Date_Status ==
        "MISMATCH"
    ),

    sum(
      ex_reconciliation$Last_Date_Status ==
        "MISMATCH"
    )
  ),

  Unit = c(

    "Check-record pairs",
    "Check-record pairs",
    "Check-record pairs",
    "Check-record pairs",
    "Check-record pairs",
    "Subjects",
    "Subjects"
  )
)

cat("\n")
cat("============================================================\n")
cat("FINAL TEMPORAL QUALITY SUMMARY\n")
cat("============================================================\n")

print(
  temporal_quality_summary,
  row.names = FALSE
)

cat("\n")
cat("============================================================\n")
cat("MODULE 06 EXECUTION COMPLETED\n")
cat("============================================================\n")

# End of Module 06
