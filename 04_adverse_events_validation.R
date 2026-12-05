# ==========================================
# Clinical Trial Data Quality Pipeline
# Module 04: Adverse Events Validation
# Author: Ruslan Kurmashev
# ==========================================

library(dplyr)
library(pharmaversesdtm)

ae <- pharmaversesdtm::ae

# Severity distribution

cat("\n--- AE Severity Distribution ---\n")

print(
  ae %>%
    count(AESEV, sort = TRUE) %>%
    mutate(
      Percent = round(100 * n / sum(n), 2)
    )
)

# Seriousness distribution

cat("\n--- AE Seriousness Distribution ---\n")

print(
  ae %>%
    count(AESER, sort = TRUE) %>%
    mutate(
      Percent = round(100 * n / sum(n), 2)
    )
)

# Severity versus seriousness

cat("\n--- Severity vs Seriousness ---\n")

print(
  table(
    Severity = ae$AESEV,
    Seriousness = ae$AESER,
    useNA = "ifany"
  )
)

# Adverse event outcomes

cat("\n--- AE Outcome Distribution ---\n")

print(
  ae %>%
    count(AEOUT, sort = TRUE)
)

# Causality distribution

cat("\n--- AE Causality Distribution ---\n")

print(
  ae %>%
    count(AEREL, sort = TRUE)
)

# ==========================================
# SAE Consistency Validation
# ==========================================

seriousness_flags <- c(
  "AESDTH",
  "AESLIFE",
  "AESHOSP",
  "AESDISAB",
  "AESCONG"
)

# Check whether at least one criterion is positive

ae_checked <- ae %>%
  mutate(
    Any_Serious_Criterion = if_any(
      all_of(seriousness_flags),
      ~ .x %in% "Y"
    ),
    All_Criteria_Negative = if_all(
      all_of(seriousness_flags),
      ~ .x %in% "N"
    )
  )

# Non-serious events with positive SAE criteria

nonserious_with_criteria <- ae_checked %>%
  filter(
    AESER == "N",
    Any_Serious_Criterion
  )

# Serious events without listed positive criteria

serious_without_criteria <- ae_checked %>%
  filter(
    AESER == "Y",
    All_Criteria_Negative
  )

# Fatal outcomes not marked as resulting in death

fatal_outcome_mismatch <- ae_checked %>%
  filter(
    AEOUT == "FATAL",
    !(AESDTH %in% "Y")
  )

cat("\n--- SAE Consistency Checks ---\n")

sae_summary <- data.frame(
  Check = c(
    "Non-serious AE with serious criterion",
    "Serious AE with all listed criteria negative",
    "Fatal outcome without death flag"
  ),
  Records = c(
    nrow(nonserious_with_criteria),
    nrow(serious_without_criteria),
    nrow(fatal_outcome_mismatch)
  )
)

print(sae_summary, row.names = FALSE)

# ==========================================
# AE Outcome and Completeness Checks
# ==========================================

is_missing <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

# Recovered events without an end date

recovered_without_enddate <- ae %>%
  filter(
    AEOUT == "RECOVERED/RESOLVED",
    is_missing(AEENDTC)
  )

# Events without causality assessment

missing_causality <- ae %>%
  filter(
    is_missing(AEREL)
  )

# Missing end dates by outcome

cat("\n--- Missing End Dates by Outcome ---\n")

print(
  ae %>%
    group_by(AEOUT) %>%
    summarise(
      Total_Events = n(),
      Missing_End_Date = sum(
        is_missing(AEENDTC)
      ),
      Missing_Percent = round(
        100 * Missing_End_Date / Total_Events,
        2
      ),
      .groups = "drop"
    )
)

cat("\n--- AE Completeness Checks ---\n")

ae_quality_summary <- data.frame(
  Check = c(
    "Recovered events without end date",
    "Missing causality assessment"
  ),
  Records = c(
    nrow(recovered_without_enddate),
    nrow(missing_causality)
  )
)

print(ae_quality_summary, row.names = FALSE)

# ==========================================
# Detailed QC Findings
# ==========================================

review_columns <- c(
  "USUBJID",
  "AESEQ",
  "AETERM",
  "AEDECOD",
  "AESEV",
  "AESER",
  "AESDTH",
  "AESLIFE",
  "AESHOSP",
  "AESDISAB",
  "AESCONG",
  "AEREL",
  "AEOUT",
  "AESTDTC",
  "AEENDTC"
)

findings <- list(
  Nonserious_With_Criteria =
    nonserious_with_criteria,
  Serious_Without_Criteria =
    serious_without_criteria,
  Fatal_Outcome_Mismatch =
    fatal_outcome_mismatch,
  Recovered_Without_Enddate =
    recovered_without_enddate,
  Missing_Causality =
    missing_causality
)

for (check_name in names(findings)) {

  cat("\n---", check_name, "---\n")

  print(
    findings[[check_name]] %>%
      select(all_of(review_columns)) %>%
      head(10),
    width = Inf
  )
}

# ==========================================
# Detailed SAE Discrepancy Analysis
# ==========================================

cat("\n--- Discrepancies by Seriousness Criterion ---\n")

print(
  nonserious_with_criteria %>%
    summarise(
      across(
        all_of(seriousness_flags),
        ~ sum(.x == "Y", na.rm = TRUE)
      )
    )
)

cat("\n--- Subjects Affected by SAE Discrepancies ---\n")

print(
  nonserious_with_criteria %>%
    distinct(STUDYID, USUBJID) %>%
    nrow()
)

cat("\n--- Fatal Outcomes by Seriousness Flag ---\n")

print(
  ae %>%
    filter(AEOUT == "FATAL") %>%
    count(AESER, AESDTH)
)

cat("\n--- Missing Causality: Affected Subjects ---\n")

print(
  missing_causality %>%
    distinct(STUDYID, USUBJID) %>%
    nrow()
)
