# ============================================================
# Approximate age for children with only a Jan-1 estimated DOB
#
# Rationale: the YEAR in a Jan-1 estimated DOB is the real data point
# (someone asked the child's age and recorded that implied birth year).
# Only the month/day (Jan 1) is fabricated. Using Jan 1 as-is biases
# every one of these children to look OLDER than they likely are,
# since a real birthday falls randomly across the year while Jan 1 is
# always the earliest possible date in it.
#
# Fix: use the year's MIDPOINT (July 1/2) instead of January 1. This
# keeps the only real information (the year) while removing the
# systematic bias from assuming the earliest possible day.
#
# IMPORTANT: this does NOT make these ages "accurate" -- it reduces
# bias in an unavoidable approximation. Every record touched here
# should stay flagged so downstream analysis (and anyone reading
# results) knows the precision is lower than an exact DOB.
# ============================================================

# install.packages(c("readxl", "dplyr", "lubridate", "writexl"))
library(readxl)
library(dplyr)
library(lubridate)
library(writexl)

roster_path <- list.files(pattern = "Linking_database_ONE_ROW_PER_CHILD.*\\.xlsx$", full.names = TRUE)[1]
cat("Using file:", roster_path, "\n")

roster <- read_excel(roster_path, sheet = 1)

cat("Children with an estimated (Jan-1) DOB:", sum(roster$dob_is_estimate, na.rm = TRUE), "\n")

roster_adj <- roster %>%
  mutate(
    dob_original = dob,
    dob = if_else(
      dob_is_estimate,
      as.Date(paste0(year(dob), "-07-02")),  # year's midpoint; leap-year safe
      as.Date(dob)
    ),
    age_precision = if_else(dob_is_estimate, "year_only_estimate", "exact")
  )

cat("\nSample of adjusted dates:\n")
print(roster_adj %>%
        filter(dob_is_estimate) %>%
        select(child_id, dob_original, dob, age_precision) %>%
        head(10))

# ------------------------------------------------------------
# Quick sanity check: confirm the shift is centered correctly
# ------------------------------------------------------------
shift_days <- as.numeric(roster_adj$dob[roster_adj$dob_is_estimate] -
                           roster_adj$dob_original[roster_adj$dob_is_estimate])
cat("\nDays shifted forward (should be ~182, i.e. half a year):\n")
print(summary(shift_days))

write_xlsx(roster_adj, path = "Linking_database_AGE_APPROXIMATED.xlsx")
cat("\nWrote Linking_database_AGE_APPROXIMATED.xlsx\n")
cat("Use 'dob' for all age calculations going forward.\n")
cat("Use 'age_precision' to filter or flag results involving estimated ages\n")
cat("in any output shared with the client or shown in the dashboard.\n")