# ==========================================
# Clinical Trial Data Quality Pipeline
# Module 03: Missing Data Analysis
# Author: Ruslan Kurmashev
# ==========================================

library(dplyr)
library(pharmaversesdtm)

dm <- pharmaversesdtm::dm
ae <- pharmaversesdtm::ae
ex <- pharmaversesdtm::ex

# Reusable missing data profiling function

missing_profile <- function(data, domain) {

  na_count <- vapply(
    data,
    function(x) sum(is.na(x)),
    integer(1)
  )

  blank_count <- vapply(
    data,
    function(x) {
      if (is.character(x)) {
        sum(trimws(x) == "", na.rm = TRUE)
      } else {
        0L
      }
    },
    integer(1)
  )

  data.frame(
    Domain = domain,
    Variable = names(data),
    Total_Records = nrow(data),
    NA_Count = unname(na_count),
    Blank_Count = unname(blank_count),
    Missing_Total = unname(na_count + blank_count),
    Missing_Percent = round(
      100 * unname(na_count + blank_count) /
        nrow(data), 2
    )
  ) %>%
    arrange(desc(Missing_Percent))
}

# Apply function to each domain

dm_missing_profile <- missing_profile(dm, "DM")
ae_missing_profile <- missing_profile(ae, "AE")
ex_missing_profile <- missing_profile(ex, "EX")

# Combine results

missing_summary <- bind_rows(
  dm_missing_profile,
  ae_missing_profile,
  ex_missing_profile
)

# Display variables containing missing data

cat("\n--- Missing Data Summary ---\n")

print(
  missing_summary %>%
    filter(Missing_Total > 0) %>%
    arrange(desc(Missing_Percent)),
  row.names = FALSE
)

# Identify completely missing variables

completely_missing <- missing_summary %>%
  filter(Missing_Total == Total_Records)

cat("\n--- Completely Missing Variables ---\n")

print(
  completely_missing,
  row.names = FALSE
)

# Selected clinically relevant variables

clinical_variables <- c(
  "AGE",
  "SEX",
  "ARM",
  "ACTARM",
  "RFICDTC",
  "RFXSTDTC",
  "AETERM",
  "AEDECOD",
  "AEPTCD",
  "AESEV",
  "AESER",
  "AEREL",
  "AEOUT",
  "AESHOSP",
  "AESTDTC",
  "AEENDTC",
  "EXTRT",
  "EXDOSE",
  "EXDOSU",
  "EXSTDTC",
  "EXENDTC"
)

clinical_missing <- missing_summary %>%
  filter(Variable %in% clinical_variables) %>%
  arrange(Domain, desc(Missing_Percent))

cat("\n--- Clinical Variable Completeness ---\n")

print(
  clinical_missing,
  row.names = FALSE
)
