
# ============================================================
# Clinical Trial Data Quality and Validation Pipeline
# Module 07: Automated QC Pipeline and Rule Registry
# Author: Ruslan Kurmashev
# ============================================================

library(dplyr)
library(pharmaversesdtm)

# ============================================================
# 1. Project configuration
# ============================================================

if (!file.exists("R/qc_functions.R")) {
  stop("Run this script from the Pharmaverse project root.")
}

source("R/qc_functions.R")

dir.create(
  "config",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "output",
  recursive = TRUE,
  showWarnings = FALSE
)

# Load reference clinical datasets

dm <- pharmaversesdtm::dm
ae <- pharmaversesdtm::ae
ex <- pharmaversesdtm::ex

datasets <- list(
  DM = dm,
  AE = ae,
  EX = ex
)

subject_keys <- c("STUDYID", "USUBJID")

record_keys <- list(
  DM = subject_keys,
  AE = c(subject_keys, "AESEQ"),
  EX = c(subject_keys, "EXSEQ")
)

# ============================================================
# 2. QC result containers
# ============================================================

rule_registry <- list()
qc_summaries <- list()
qc_findings <- list()

allowed_statuses <- c(
  "PASS",
  "ERROR",
  "REVIEW",
  "INFO",
  "NOT_EVALUABLE",
  "NOT_APPLICABLE"
)

# ============================================================
# 3. Helper functions
# ============================================================

# Convert a logical QC flag into standardised status

flag_status <- function(
    flag,
    finding_status = "ERROR"
) {

  case_when(
    is.na(flag) ~ "NOT_EVALUABLE",
    flag ~ finding_status,
    TRUE ~ "PASS"
  )
}

# Extract a column or return missing values

get_column <- function(data, column) {

  if (column %in% names(data)) {
    as.character(data[[column]])
  } else {
    rep(NA_character_, nrow(data))
  }
}

# Build readable evidence for each finding

make_evidence <- function(data, fields) {

  fields <- intersect(fields, names(data))

  if (nrow(data) == 0) {
    return(character())
  }

  if (length(fields) == 0) {
    return(rep("", nrow(data)))
  }

  vapply(

    seq_len(nrow(data)),

    function(i) {

      values <- vapply(

        fields,

        function(field) {

          value <- as.character(data[[field]][i])

          if (is.na(value)) {
            value <- "<NA>"
          }

          paste0(field, "=", value)
        },

        character(1)
      )

      paste(values, collapse = " | ")
    },

    character(1)
  )
}

# Register one QC rule and its results

add_rule <- function(
    rule_id,
    domain,
    category,
    description,
    data,
    status,
    unit = "Records",
    evidence_fields = character(),
    basis = "Project-defined QC rule"
) {

  if (rule_id %in% names(rule_registry)) {
    stop(paste("Duplicate Rule ID:", rule_id))
  }

  status <- as.character(status)

  stopifnot(
    length(status) == nrow(data),
    !anyNA(status),
    all(status %in% allowed_statuses)
  )

  rule_registry[[rule_id]] <<- data.frame(

    Rule_ID = rule_id,
    Domain = domain,
    Category = category,
    Description = description,
    Unit = unit,
    Basis = basis,

    stringsAsFactors = FALSE
  )

  qc_summaries[[rule_id]] <<- data.frame(

    Rule_ID = rule_id,
    Domain = domain,
    Category = category,
    Description = description,
    Unit = unit,

    Total = nrow(data),

    Passed = sum(status == "PASS"),

    Errors = sum(status == "ERROR"),

    Review = sum(status == "REVIEW"),

    Information = sum(status == "INFO"),

    Not_Evaluable = sum(
      status == "NOT_EVALUABLE"
    ),

    Not_Applicable = sum(
      status == "NOT_APPLICABLE"
    ),

    stringsAsFactors = FALSE
  )

  selected <- which(
    status %in% c(
      "ERROR",
      "REVIEW",
      "INFO",
      "NOT_EVALUABLE"
    )
  )

  selected_data <- data[
    selected, , drop = FALSE
  ]

  qc_findings[[rule_id]] <<- data.frame(

    Rule_ID = rep(rule_id, length(selected)),

    Domain = rep(domain, length(selected)),

    Status = status[selected],

    Unit = rep(unit, length(selected)),

    STUDYID = get_column(
      selected_data, "STUDYID"
    ),

    USUBJID = get_column(
      selected_data, "USUBJID"
    ),

    AESEQ = get_column(
      selected_data, "AESEQ"
    ),

    EXSEQ = get_column(
      selected_data, "EXSEQ"
    ),

    Variable = get_column(
      selected_data, "Variable"
    ),

    Evidence = make_evidence(
      selected_data,
      evidence_fields
    ),

    stringsAsFactors = FALSE
  )

  invisible(TRUE)
}

# Identify incomplete record keys

key_missing_flag <- function(data, keys) {

  assert_columns(data, keys)

  Reduce(
    `|`,
    lapply(
      keys,
      function(key) {
        is_missing(data[[key]])
      }
    )
  )
}

# Check subject presence in another clinical domain

subject_presence <- function(data, reference) {

  valid_subjects(data) %>%

    left_join(

      valid_subjects(reference) %>%
        mutate(Present = TRUE),

      by = subject_keys
    ) %>%

    mutate(
      Present = coalesce(Present, FALSE)
    )
}

# ============================================================
# 4. Dataset overview
# ============================================================

dataset_summary <- bind_rows(

  lapply(

    names(datasets),

    function(domain) {

      data <- datasets[[domain]]

      data.frame(

        Domain = domain,

        Records = nrow(data),

        Variables = ncol(data),

        Participants = nrow(
          valid_subjects(data)
        )
      )
    }
  )
)

cat("\n--- DATASET SUMMARY ---\n")

print(
  dataset_summary,
  row.names = FALSE
)

# ============================================================
# 5. Primary key integrity
# ============================================================

for (domain in names(datasets)) {

  data <- datasets[[domain]]

  keys <- record_keys[[domain]]

  missing_flag <- key_missing_flag(
    data,
    keys
  )

  duplicate_flag <-
    duplicated(data[keys]) |
    duplicated(
      data[keys],
      fromLast = TRUE
    )

  add_rule(

    rule_id = paste0("KEY-", domain, "-001"),

    domain = domain,

    category = "Primary Key Integrity",

    description = "Missing or blank record key",

    data = data,

    status = flag_status(missing_flag),

    evidence_fields = keys
  )

  add_rule(

    rule_id = paste0("KEY-", domain, "-002"),

    domain = domain,

    category = "Primary Key Integrity",

    description = "Record belongs to a duplicate key group",

    data = data,

    status = case_when(

      missing_flag ~ "NOT_EVALUABLE",

      duplicate_flag ~ "ERROR",

      TRUE ~ "PASS"
    ),

    evidence_fields = keys
  )
}

# ============================================================
# 6. Referential integrity
# ============================================================

ae_dm_presence <- subject_presence(ae, dm)

ex_dm_presence <- subject_presence(ex, dm)

ae_ex_presence <- subject_presence(ae, ex)

add_rule(

  "REF-001",
  "AE-DM",
  "Referential Integrity",
  "AE subject not found in DM",

  data = ae_dm_presence,

  status = flag_status(
    !ae_dm_presence$Present
  ),

  unit = "Subjects",

  evidence_fields = "Present"
)

add_rule(

  "REF-002",
  "EX-DM",
  "Referential Integrity",
  "EX subject not found in DM",

  data = ex_dm_presence,

  status = flag_status(
    !ex_dm_presence$Present
  ),

  unit = "Subjects",

  evidence_fields = "Present"
)

add_rule(

  "REF-003",
  "AE-EX",
  "Cross-Domain Review",
  "AE subject without exposure records",

  data = ae_ex_presence,

  status = flag_status(
    !ae_ex_presence$Present,
    "REVIEW"
  ),

  unit = "Subjects",

  evidence_fields = "Present"
)

# Stop dependent checks if DM does not have valid unique keys

if (

  nrow(
    missing_keys(dm, subject_keys)
  ) > 0 ||

  nrow(
    duplicate_keys(dm, subject_keys)
  ) > 0

) {

  stop(
    "DM contains invalid subject keys. Reconciliation stopped."
  )
}

# ============================================================
# 7. Missing data profiling
# ============================================================

missing_summary <- bind_rows(

  missing_profile(dm, "DM"),

  missing_profile(ae, "AE"),

  missing_profile(ex, "EX")
)

for (domain in names(datasets)) {

  profile <- missing_summary %>%
    filter(Domain == domain)

  add_rule(

    rule_id = paste0("MD-", domain, "-001"),

    domain = domain,

    category = "Data Completeness",

    description = "Variable contains no populated values",

    data = profile,

    status = case_when(

      profile$Total_Records == 0 ~
        "NOT_EVALUABLE",

      profile$Missing_Total ==
        profile$Total_Records ~
        "INFO",

      TRUE ~ "PASS"
    ),

    unit = "Variables",

    evidence_fields = c(

      "Variable",
      "Total_Records",
      "Missing_Total",
      "Missing_Percent"
    )
  )

  add_rule(

    rule_id = paste0("MD-", domain, "-002"),

    domain = domain,

    category = "Data Completeness",

    description = "Partially populated variable",

    data = profile,

    status = case_when(

      profile$Total_Records == 0 ~
        "NOT_EVALUABLE",

      profile$Missing_Total ==
        profile$Total_Records ~
        "NOT_APPLICABLE",

      profile$Missing_Total > 0 ~
        "INFO",

      TRUE ~ "PASS"
    ),

    unit = "Variables",

    evidence_fields = c(

      "Variable",
      "Total_Records",
      "Missing_Total",
      "Missing_Percent"
    )
  )
}

# ============================================================
# 8. Adverse event quality checks
# ============================================================

ae_checked <- check_ae_seriousness(ae)

seriousness_flags <- c(

  "AESDTH",
  "AESLIFE",
  "AESHOSP",
  "AESDISAB",
  "AESCONG"
)

ae_evidence <- c(

  "AETERM",
  "AEDECOD",
  "AESEV",
  "AESER",

  seriousness_flags,

  "AEREL",
  "AEOUT",
  "AESTDTC",
  "AEENDTC"
)

# AE-001: Non-serious events with positive criteria

add_rule(

  "AE-001",
  "AE",
  "Safety Consistency",
  "Non-serious AE with a positive seriousness criterion",

  data = ae_checked,

  status = case_when(

    !(ae_checked$AESER %in% c("Y", "N")) ~
      "NOT_EVALUABLE",

    ae_checked$AESER == "Y" ~
      "NOT_APPLICABLE",

    ae_checked$Any_Serious_Criterion ~
      "ERROR",

    ae_checked$All_Criteria_Negative ~
      "PASS",

    TRUE ~ "NOT_EVALUABLE"
  ),

  evidence_fields = ae_evidence,

  basis = "ICH E2A seriousness criteria; selected flags"
)

# AE-002: Serious events without listed criteria

add_rule(

  "AE-002",
  "AE",
  "Safety Consistency",
  "Serious AE with all selected criteria negative",

  data = ae_checked,

  status = case_when(

    !(ae_checked$AESER %in% c("Y", "N")) ~
      "NOT_EVALUABLE",

    ae_checked$AESER == "N" ~
      "NOT_APPLICABLE",

    ae_checked$Any_Serious_Criterion ~
      "PASS",

    ae_checked$All_Criteria_Negative ~
      "REVIEW",

    TRUE ~ "NOT_EVALUABLE"
  ),

  evidence_fields = ae_evidence,

  basis = "Medical review; other seriousness criteria may apply"
)

# AE-003: Fatal outcome without death flag

add_rule(

  "AE-003",
  "AE",
  "Safety Consistency",
  "Fatal outcome without a positive death flag",

  data = ae,

  status = case_when(

    is_missing(ae$AEOUT) ~
      "NOT_EVALUABLE",

    ae$AEOUT != "FATAL" ~
      "NOT_APPLICABLE",

    ae$AESDTH %in% "Y" ~
      "PASS",

    ae$AESDTH %in% "N" ~
      "ERROR",

    TRUE ~ "REVIEW"
  ),

  evidence_fields = ae_evidence
)

# AE-004: Recovered events without end date

add_rule(

  "AE-004",
  "AE",
  "Safety Completeness",
  "Recovered event without end date",

  data = ae,

  status = case_when(

    is_missing(ae$AEOUT) ~
      "NOT_EVALUABLE",

    ae$AEOUT != "RECOVERED/RESOLVED" ~
      "NOT_APPLICABLE",

    is_missing(ae$AEENDTC) ~
      "REVIEW",

    TRUE ~ "PASS"
  ),

  evidence_fields = ae_evidence
)

# AE-005: Missing causality assessment

add_rule(

  "AE-005",
  "AE",
  "Safety Completeness",
  "Missing causality assessment",

  data = ae,

  status = flag_status(
    is_missing(ae$AEREL),
    "REVIEW"
  ),

  evidence_fields = ae_evidence
)

# AE-006: Unresolved events without end date

add_rule(

  "AE-006",
  "AE",
  "Safety Completeness",
  "Unresolved event without end date",

  data = ae,

  status = case_when(

    is_missing(ae$AEOUT) ~
      "NOT_EVALUABLE",

    ae$AEOUT != "NOT RECOVERED/NOT RESOLVED" ~
      "NOT_APPLICABLE",

    is_missing(ae$AEENDTC) ~
      "INFO",

    TRUE ~ "PASS"
  ),

  evidence_fields = ae_evidence
)

# AE-007: Fatal events classified as non-serious

add_rule(

  "AE-007",
  "AE",
  "Safety Consistency",
  "Fatal outcome classified as non-serious",

  data = ae,

  status = case_when(

    is_missing(ae$AEOUT) ~
      "NOT_EVALUABLE",

    ae$AEOUT != "FATAL" ~
      "NOT_APPLICABLE",

    ae$AESER %in% "N" ~
      "ERROR",

    ae$AESER %in% "Y" ~
      "PASS",

    TRUE ~ "REVIEW"
  ),

  evidence_fields = ae_evidence,

  basis = "ICH E2A seriousness criteria"
)

# ============================================================
# 9. Exposure dose validation
# ============================================================

ex_checked <- check_exposure_dose(ex)

dose_rules <- data.frame(

  Rule_ID = c(

    "EX-001",
    "EX-002",
    "EX-003",
    "EX-004",
    "EX-005"
  ),

  Field = c(

    "Negative_Dose",
    "Missing_Dose",
    "Dose_Without_Unit",
    "Zero_Nonplacebo_Dose",
    "Nonzero_Placebo_Dose"
  ),

  Description = c(

    "Negative treatment dose",
    "Missing treatment dose",
    "Dose recorded without a unit",
    "Zero dose for non-placebo treatment",
    "Non-zero dose for placebo treatment"
  ),

  Finding_Status = c(

    "ERROR",
    "REVIEW",
    "REVIEW",
    "REVIEW",
    "REVIEW"
  )
)

for (i in seq_len(nrow(dose_rules))) {

  rule <- dose_rules[i, ]

  flag <- ex_checked[[rule$Field]]

  # A negative dose cannot be evaluated if dose is missing

  if (rule$Field == "Negative_Dose") {

    flag[
      is_missing(ex_checked$EXDOSE)
    ] <- NA
  }

  add_rule(

    rule_id = rule$Rule_ID,

    domain = "EX",

    category = "Exposure Dose Quality",

    description = rule$Description,

    data = ex_checked,

    status = flag_status(

      flag,

      rule$Finding_Status
    ),

    evidence_fields = c(

      "EXTRT",
      "EXDOSE",
      "EXDOSU",
      "EXSTDTC",
      "EXENDTC"
    )
  )
}

# ============================================================
# 10. DM and EX subject reconciliation
# ============================================================

dm_checked <- dm %>%

  left_join(

    valid_subjects(ex) %>%
      mutate(Has_EX = TRUE),

    by = subject_keys
  ) %>%

  mutate(

    Has_EX = coalesce(Has_EX, FALSE),

    Has_First_Dose = !is_missing(RFXSTDTC),

    Has_Last_Dose = !is_missing(RFXENDTC)
  )

dm_evidence <- c(

  "ARM",
  "ACTARM",
  "ARMNRS",
  "RFXSTDTC",
  "RFXENDTC",
  "Has_EX"
)

add_rule(

  "EX-006",
  "DM-EX",
  "Exposure Reconciliation",
  "Exposure records without first treatment date in DM",

  data = dm_checked,

  status = case_when(

    !dm_checked$Has_EX ~
      "NOT_APPLICABLE",

    !dm_checked$Has_First_Dose ~
      "REVIEW",

    TRUE ~ "PASS"
  ),

  unit = "Subjects",

  evidence_fields = dm_evidence
)

add_rule(

  "EX-007",
  "DM-EX",
  "Exposure Reconciliation",
  "First treatment date without exposure records",

  data = dm_checked,

  status = case_when(

    dm_checked$Has_EX ~
      "NOT_APPLICABLE",

    dm_checked$Has_First_Dose ~
      "REVIEW",

    TRUE ~ "PASS"
  ),

  unit = "Subjects",

  evidence_fields = dm_evidence
)

add_rule(

  "EX-008",
  "DM-EX",
  "Exposure Reconciliation",
  "Exposure records without last treatment date in DM",

  data = dm_checked,

  status = case_when(

    !dm_checked$Has_EX ~
      "NOT_APPLICABLE",

    !dm_checked$Has_Last_Dose ~
      "REVIEW",

    TRUE ~ "PASS"
  ),

  unit = "Subjects",

  evidence_fields = dm_evidence
)

add_rule(

  "EX-009",
  "DM-EX",
  "Exposure Reconciliation",
  "Last treatment date without exposure records",

  data = dm_checked,

  status = case_when(

    dm_checked$Has_EX ~
      "NOT_APPLICABLE",

    dm_checked$Has_Last_Dose ~
      "REVIEW",

    TRUE ~ "PASS"
  ),

  unit = "Subjects",

  evidence_fields = dm_evidence
)

add_rule(

  "EX-010",
  "EX",
  "Exposure Completeness",
  "Exposure record without end date",

  data = ex,

  status = flag_status(

    is_missing(ex$EXENDTC),

    "REVIEW"
  ),

  evidence_fields = c(

    "EXTRT",
    "EXDOSE",
    "EXSTDTC",
    "EXENDTC"
  )
)

add_rule(

  "EX-011",
  "DM-EX",
  "Exposure Reconciliation",
  "Subject without exposure records",

  data = dm_checked,

  status = case_when(

    dm_checked$Has_EX ~
      "NOT_APPLICABLE",

    dm_checked$ARMNRS %in% "SCREEN FAILURE" &
      dm_checked$ACTARM %in% "Screen Failure" ~
      "INFO",

    TRUE ~ "REVIEW"
  ),

  unit = "Subjects",

  evidence_fields = dm_evidence
)

# ============================================================
# 11. Date sequence validation
# ============================================================

date_rules <- data.frame(

  Rule_ID = c(

    "TMP-001-DM-REF",
    "TMP-001-DM-TRT",
    "TMP-001-AE",
    "TMP-001-EX"
  ),

  Domain = c(

    "DM",
    "DM",
    "AE",
    "EX"
  ),

  Start = c(

    "RFSTDTC",
    "RFXSTDTC",
    "AESTDTC",
    "EXSTDTC"
  ),

  End = c(

    "RFENDTC",
    "RFXENDTC",
    "AEENDTC",
    "EXENDTC"
  )
)

for (i in seq_len(nrow(date_rules))) {

  rule <- date_rules[i, ]

  result <- check_date_order(

    datasets[[rule$Domain]],

    rule$Start,

    rule$End
  )

  add_rule(

    rule_id = rule$Rule_ID,

    domain = rule$Domain,

    category = "Temporal Consistency",

    description = paste(

      rule$End,

      "precedes",

      rule$Start
    ),

    data = result,

    status = result$QC_Status,

    evidence_fields = c(

      rule$Start,

      rule$End,

      "QC_Start",

      "QC_End"
    ),

    basis = "Calendar-date comparison; no date imputation"
  )
}

# ============================================================
# 12. SDTM study day validation
# ============================================================

dm_reference <- dm %>%

  select(

    STUDYID,

    USUBJID,

    RFSTDTC
  )

day_datasets <- list(

  DM = dm,

  AE = ae %>%
    left_join(
      dm_reference,
      by = subject_keys
    ),

  EX = ex %>%
    left_join(
      dm_reference,
      by = subject_keys
    )
)

day_rules <- data.frame(

  Rule_ID = c(

    "TMP-003-DM",
    "TMP-003-AE-START",
    "TMP-003-AE-END",
    "TMP-003-EX-START",
    "TMP-003-EX-END"
  ),

  Domain = c(

    "DM",
    "AE",
    "AE",
    "EX",
    "EX"
  ),

  Date = c(

    "DMDTC",
    "AESTDTC",
    "AEENDTC",
    "EXSTDTC",
    "EXENDTC"
  ),

  Day = c(

    "DMDY",
    "AESTDY",
    "AEENDY",
    "EXSTDY",
    "EXENDY"
  )
)

for (i in seq_len(nrow(day_rules))) {

  rule <- day_rules[i, ]

  result <- check_study_day(

    day_datasets[[rule$Domain]],

    rule$Date,

    rule$Day
  )

  standard_status <- case_when(

    result$QC_Status == "MISMATCH" ~
      "ERROR",

    result$QC_Status == "MISSING_STUDY_DAY" ~
      "REVIEW",

    result$QC_Status == "PASS" ~
      "PASS",

    TRUE ~ "NOT_EVALUABLE"
  )

  add_rule(

    rule_id = rule$Rule_ID,

    domain = rule$Domain,

    category = "Study Day Validation",

    description = paste(

      "Recorded",

      rule$Day,

      "compared with calculated study day"
    ),

    data = result,

    status = standard_status,

    evidence_fields = c(

      "RFSTDTC",

      rule$Date,

      "Recorded_Day",

      "Expected_Day"
    ),

    basis = "CDISC SDTM study day derivation"
  )

  zero_rule_id <- sub(

    "TMP-003",

    "TMP-005",

    rule$Rule_ID,

    fixed = TRUE
  )

  add_rule(

    rule_id = zero_rule_id,

    domain = rule$Domain,

    category = "Study Day Validation",

    description = paste(

      rule$Day,

      "contains study day zero"
    ),

    data = result,

    status = flag_status(

      result$Recorded_Day == 0
    ),

    evidence_fields = c(

      rule$Date,

      "Recorded_Day",

      "Expected_Day"
    ),

    basis = "CDISC SDTM no-day-zero convention"
  )
}

# ============================================================
# 13. Treatment date reconciliation
# ============================================================

ex_reconciliation <- reconcile_exposure_dates(

  dm,

  ex
)

add_rule(

  "TMP-006",
  "DM-EX",
  "Treatment Date Reconciliation",
  "First treatment date mismatch",

  data = ex_reconciliation,

  status = case_when(

    ex_reconciliation$First_Date_Status ==
      "MISMATCH" ~ "REVIEW",

    TRUE ~
      ex_reconciliation$First_Date_Status
  ),

  unit = "Subjects",

  evidence_fields = c(

    "DM_First_Date",

    "First_EX_Date",

    "Missing_EX_Start"
  )
)

add_rule(

  "TMP-007",
  "DM-EX",
  "Treatment Date Reconciliation",
  "Last treatment date mismatch",

  data = ex_reconciliation,

  status = case_when(

    ex_reconciliation$Last_Date_Status ==
      "MISMATCH" ~ "REVIEW",

    TRUE ~
      ex_reconciliation$Last_Date_Status
  ),

  unit = "Subjects",

  evidence_fields = c(

    "DM_Last_Date",

    "Last_EX_Date",

    "Missing_EX_End"
  )
)

add_rule(

  "TMP-008",
  "DM-EX",
  "Treatment Date Reconciliation",
  "DM last treatment date precedes known EX start date",

  data = ex_reconciliation,

  status =
    ex_reconciliation$Last_Date_Before_EX_Start,

  unit = "Subjects",

  evidence_fields = c(

    "DM_Last_Date",

    "Latest_Known_EX_Start",

    "Missing_EX_End"
  )
)

# ============================================================
# 14. Consolidate QC results
# ============================================================

registry_table <- bind_rows(rule_registry)

summary_table <- tibble::as_tibble(bind_rows(qc_summaries))

findings_table <- tibble::as_tibble(bind_rows(qc_findings))

summary_table <- summary_table %>%

  mutate(

    Evaluated = Passed +
      Errors +
      Review +
      Information,

    Rule_Status = case_when(

      Errors > 0 ~
        "ERROR",

      Review > 0 ~
        "REVIEW",

      Information > 0 ~
        "INFO",

      Total == 0 ~
        "NOT_EVALUABLE",

      Not_Evaluable > 0 ~
        "INCOMPLETE",

      Passed > 0 ~
        "PASS",

      TRUE ~
        "NOT_APPLICABLE"
    )
  )

# Verify that every evaluation has exactly one status

stopifnot(

  all(

    summary_table$Total ==

      summary_table$Passed +

      summary_table$Errors +

      summary_table$Review +

      summary_table$Information +

      summary_table$Not_Evaluable +

      summary_table$Not_Applicable
  )
)

# Verify that every retained finding is represented in the summary

stopifnot(

  nrow(findings_table) == sum(

    summary_table$Errors +

      summary_table$Review +

      summary_table$Information +

      summary_table$Not_Evaluable
  )
)

# ============================================================
# 15. Export reproducible QC outputs
# ============================================================

write.csv(

  registry_table,

  "config/rule_registry.csv",

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

write.csv(

  summary_table,

  "output/qc_summary.csv",

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

write.csv(

  findings_table,

  "output/qc_findings.csv",

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

write.csv(

  missing_summary,

  "output/missing_data_profile.csv",

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

write.csv(

  dataset_summary,

  "output/dataset_summary.csv",

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

write.csv(

  ex_reconciliation %>%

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

      Last_Date_Status,

      Latest_Known_EX_Start,

      Last_Date_Before_EX_Start
    ),

  "output/exposure_reconciliation.csv",

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

writeLines(

  capture.output(sessionInfo()),

  "output/session_info.txt"
)

# ============================================================
# 16. Pipeline summary
# ============================================================

cat("\n")
cat("============================================================\n")
cat("AUTOMATED CLINICAL DATA QUALITY REPORT\n")
cat("============================================================\n")

cat(

  "Execution date:",

  format(Sys.time(), "%Y-%m-%d %H:%M:%S"),

  "\n"
)

cat(

  "Dataset package version:",

  as.character(
    packageVersion("pharmaversesdtm")
  ),

  "\n"
)

cat(

  "Clinical records analysed:",

  sum(dataset_summary$Records),

  "\n"
)

cat(

  "Variables profiled:",

  sum(dataset_summary$Variables),

  "\n"
)

cat(

  "Registered QC rules:",

  nrow(registry_table),

  "\n"
)

cat("\n--- RULE STATUS DISTRIBUTION ---\n")

print(

  summary_table %>%

    count(

      Rule_Status,

      name = "Rules",

      sort = TRUE
    )
)

cat("\n--- QC RULE SUMMARY ---\n")

print(

  summary_table %>%

    select(

      Rule_ID,

      Domain,

      Total,

      Passed,

      Errors,

      Review,

      Information,

      Not_Evaluable,

      Not_Applicable,

      Rule_Status
    ),

  n = Inf,

  width = Inf
)

cat("\n--- RULES REQUIRING REVIEW ---\n")

print(

  summary_table %>%

    filter(

      Errors > 0 |

        Review > 0
    ) %>%

    select(

      Rule_ID,

      Domain,

      Description,

      Unit,

      Errors,

      Review,

      Rule_Status
    ),

  n = Inf,

  width = Inf
)

cat("\n--- FINDINGS BY STATUS AND UNIT ---\n")

print(

  findings_table %>%

    count(

      Status,

      Unit,

      name = "Rule_Unit_Pairs"
    ),

  n = Inf
)

# ============================================================
# 17. Unique AE records with errors
# ============================================================

unique_ae_errors <- findings_table %>%

  filter(

    Domain == "AE",

    Unit == "Records",

    Status == "ERROR",

    !is.na(STUDYID),

    !is.na(USUBJID),

    !is.na(AESEQ)
  ) %>%

  distinct(

    STUDYID,

    USUBJID,

    AESEQ
  )

cat("\n--- UNIQUE AE RECORDS WITH ERRORS ---\n")

cat(

  "Unique AE records:",

  nrow(unique_ae_errors),

  "\n"
)

cat(

  "Affected subjects:",

  n_distinct(

    unique_ae_errors$STUDYID,

    unique_ae_errors$USUBJID
  ),

  "\n"
)

# ============================================================
# 18. Verify generated output files
# ============================================================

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

cat("\n--- OUTPUT FILE VERIFICATION ---\n")

print(

  output_verification,

  row.names = FALSE
)

stopifnot(
  all(output_verification$Exists)
)

cat("\n")
cat("============================================================\n")
cat("QC PIPELINE EXECUTION COMPLETED\n")
cat("============================================================\n")

cat(
  "Results are available in the output directory.\n"
)

# End of Module 07
