# Pharmaverse Clinical Data Exploration
# Author: Ruslan Kurmashev

library(dplyr)
library(pharmaversesdtm)

# Load SDTM datasets
dm <- pharmaversesdtm::dm
ae <- pharmaversesdtm::ae
ex <- pharmaversesdtm::ex

# Dataset overview
dataset_summary <- data.frame(
  Domain = c("DM", "AE", "EX"),
  Records = c(nrow(dm), nrow(ae), nrow(ex)),
  Variables = c(ncol(dm), ncol(ae), ncol(ex)),
  Participants = c(
    n_distinct(dm$USUBJID),
    n_distinct(ae$USUBJID),
    n_distinct(ex$USUBJID)
  )
)

print(dataset_summary)


# ==========================================
# 02. Clinical Dataset Structure
# ==========================================

cat("\n--- DM: Demographics ---\n")
print(names(dm))

cat("\n--- AE: Adverse Events ---\n")
print(names(ae))

cat("\n--- EX: Exposure ---\n")
print(names(ex))

# Inspect variable types

str(dm)
str(ae)
str(ex)