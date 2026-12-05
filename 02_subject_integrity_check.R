# ==========================================
# Clinical Trial Data Quality Pipeline
# Module 02: Subject Integrity Check
# Author: Ruslan Kurmashev
# ==========================================

library(dplyr)
library(pharmaversesdtm)

dm <- pharmaversesdtm::dm
ae <- pharmaversesdtm::ae
ex <- pharmaversesdtm::ex

# Record keys

subject_keys <- c("STUDYID", "USUBJID")
ae_keys <- c(subject_keys, "AESEQ")
ex_keys <- c(subject_keys, "EXSEQ")

# Check missing or blank key values

missing_keys <- function(data, keys) {
  data %>%
    filter(
      if_any(
        all_of(keys),
        ~ is.na(.x) | trimws(as.character(.x)) == ""
      )
    )
}

dm_missing <- missing_keys(dm, subject_keys)
ae_missing <- missing_keys(ae, ae_keys)
ex_missing <- missing_keys(ex, ex_keys)

# Check duplicate record keys

duplicate_keys <- function(data, keys) {
  data %>%
    group_by(across(all_of(keys))) %>%
    summarise(n = n(), .groups = "drop") %>%
    filter(n > 1)
}

dm_duplicates <- duplicate_keys(dm, subject_keys)
ae_duplicates <- duplicate_keys(ae, ae_keys)
ex_duplicates <- duplicate_keys(ex, ex_keys)

# Results

cat("\n--- Missing key values ---\n")

print(data.frame(
  Domain = c("DM", "AE", "EX"),
  Missing_Key_Records = c(
    nrow(dm_missing),
    nrow(ae_missing),
    nrow(ex_missing)
  )
))

cat("\n--- Duplicate record keys ---\n")

print(data.frame(
  Domain = c("DM", "AE", "EX"),
  Duplicate_Key_Groups = c(
    nrow(dm_duplicates),
    nrow(ae_duplicates),
    nrow(ex_duplicates)
  )
))

# ==========================================
# Cross-domain subject validation
# ==========================================

valid_subjects <- function(data) {
  data %>%
    filter(
      !if_any(
        all_of(subject_keys),
        ~ is.na(.x) | trimws(as.character(.x)) == ""
      )
    ) %>%
    select(all_of(subject_keys)) %>%
    distinct()
}

dm_subjects <- valid_subjects(dm)
ae_subjects <- valid_subjects(ae)
ex_subjects <- valid_subjects(ex)

# AE subjects not found in DM

ae_not_in_dm <- anti_join(
  ae_subjects, dm_subjects,
  by = subject_keys
)

# EX subjects not found in DM

ex_not_in_dm <- anti_join(
  ex_subjects, dm_subjects,
  by = subject_keys
)

# DM subjects without AE records

dm_without_ae <- anti_join(
  dm_subjects, ae_subjects,
  by = subject_keys
)

# DM subjects without EX records

dm_without_ex <- anti_join(
  dm_subjects, ex_subjects,
  by = subject_keys
)

# AE subjects without EX records

ae_without_ex <- anti_join(
  ae_subjects, ex_subjects,
  by = subject_keys
)

# Summary

cross_domain_summary <- data.frame(
  Check = c(
    "AE subjects not in DM",
    "EX subjects not in DM",
    "DM subjects without AE",
    "DM subjects without EX",
    "AE subjects without EX"
  ),
  Subjects = c(
    nrow(ae_not_in_dm),
    nrow(ex_not_in_dm),
    nrow(dm_without_ae),
    nrow(dm_without_ex),
    nrow(ae_without_ex)
  )
)

cat("\n--- Cross-domain validation ---\n")
print(cross_domain_summary)
