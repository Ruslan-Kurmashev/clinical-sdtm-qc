# ==========================================
# Clinical Trial Data Quality Pipeline
# Module 05: Exposure Data Validation
# Author: Ruslan Kurmashev
# ==========================================

library(dplyr)
library(pharmaversesdtm)

dm <- pharmaversesdtm::dm
ex <- pharmaversesdtm::ex

is_missing <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

subject_keys <- c("STUDYID", "USUBJID")

# Treatment distribution

cat("\n--- Exposure Treatment Distribution ---\n")

print(
  ex %>%
    group_by(EXTRT) %>%
    summarise(
      Records = n(),
      Participants = n_distinct(STUDYID, USUBJID),
      .groups = "drop"
    )
)

# Dose distribution

cat("\n--- Dose Distribution ---\n")

print(
  ex %>%
    count(
      EXTRT,
      EXDOSE,
      EXDOSU,
      sort = TRUE
    ),
  n = Inf
)

# Administration route and formulation

cat("\n--- Treatment Administration ---\n")

print(
  ex %>%
    count(
      EXTRT,
      EXDOSFRM,
      EXDOSFRQ,
      EXROUTE,
      sort = TRUE
    ),
  n = Inf
)

# ==========================================
# Dose Consistency Checks
# ==========================================

negative_dose <- ex %>%
  filter(EXDOSE < 0)

missing_dose <- ex %>%
  filter(is_missing(EXDOSE))

dose_without_unit <- ex %>%
  filter(
    !is_missing(EXDOSE),
    is_missing(EXDOSU)
  )

zero_nonplacebo_dose <- ex %>%
  filter(
    EXDOSE == 0,
    !is_missing(EXTRT),
    toupper(trimws(EXTRT)) != "PLACEBO"
  )

nonzero_placebo_dose <- ex %>%
  filter(
    EXDOSE != 0,
    toupper(trimws(EXTRT)) == "PLACEBO"
  )

dose_quality_summary <- data.frame(
  Check = c(
    "Negative dose",
    "Missing dose",
    "Dose without unit",
    "Zero dose in non-placebo treatment",
    "Non-zero placebo dose"
  ),
  Records = c(
    nrow(negative_dose),
    nrow(missing_dose),
    nrow(dose_without_unit),
    nrow(zero_nonplacebo_dose),
    nrow(nonzero_placebo_dose)
  )
)

cat("\n--- Dose Quality Checks ---\n")

print(
  dose_quality_summary,
  row.names = FALSE
)

# ==========================================
# DM and EX Subject Reconciliation
# ==========================================

ex_subjects <- ex %>%
  select(all_of(subject_keys)) %>%
  distinct()

dm_checked <- dm %>%
  left_join(
    ex_subjects %>%
      mutate(Has_EX = TRUE),
    by = subject_keys
  ) %>%
  mutate(
    Has_EX = coalesce(Has_EX, FALSE),
    Has_First_Dose = !is_missing(RFXSTDTC),
    Has_Last_Dose = !is_missing(RFXENDTC),
    Has_ARMNRS = !is_missing(ARMNRS)
  )

cat("\n--- Exposure vs First Dose Date ---\n")

print(
  table(
    Has_EX = dm_checked$Has_EX,
    Has_First_Dose = dm_checked$Has_First_Dose
  )
)

cat("\n--- Exposure vs Last Dose Date ---\n")

print(
  table(
    Has_EX = dm_checked$Has_EX,
    Has_Last_Dose = dm_checked$Has_Last_Dose
  )
)

cat("\n--- Exposure vs ARMNRS ---\n")

print(
  table(
    Has_EX = dm_checked$Has_EX,
    Has_ARMNRS = dm_checked$Has_ARMNRS
  )
)

cat("\n--- Subjects Without Exposure Records ---\n")

print(
  dm_checked %>%
    filter(!Has_EX) %>%
    count(
      ARM,
      ACTARM,
      ARMNRS,
      sort = TRUE
    ),
  n = Inf,
  width = Inf
)

# ==========================================
# Exposure Reconciliation Findings
# ==========================================

ex_without_first_dose <- dm_checked %>%
  filter(
    Has_EX,
    !Has_First_Dose
  )

first_dose_without_ex <- dm_checked %>%
  filter(
    !Has_EX,
    Has_First_Dose
  )

ex_without_last_dose <- dm_checked %>%
  filter(
    Has_EX,
    !Has_Last_Dose
  )

last_dose_without_ex <- dm_checked %>%
  filter(
    !Has_EX,
    Has_Last_Dose
  )

reconciliation_summary <- data.frame(
  Check = c(
    "EX records without first dose date in DM",
    "First dose date in DM without EX records",
    "EX records without last dose date in DM",
    "Last dose date in DM without EX records"
  ),
  Subjects = c(
    nrow(ex_without_first_dose),
    nrow(first_dose_without_ex),
    nrow(ex_without_last_dose),
    nrow(last_dose_without_ex)
  )
)

cat("\n--- Exposure Reconciliation Summary ---\n")

print(
  reconciliation_summary,
  row.names = FALSE
)

cat("\n--- Exposure Records Without End Date ---\n")

print(
  ex %>%
    filter(is_missing(EXENDTC)) %>%
    select(
      STUDYID,
      USUBJID,
      EXSEQ,
      EXTRT,
      EXDOSE,
      EXDOSU,
      EXSTDTC,
      EXENDTC,
      EXSTDY,
      EXENDY
    ),
  n = Inf,
  width = Inf
)