# ---------------------------------------------------------------
# Add PMT encounter dates to the age-approximated roster,
# split children by DOB precision, and export to Excel
# ---------------------------------------------------------------

# Install once if needed:
# install.packages(c("dplyr", "lubridate", "writexl", "readxl"))

library(dplyr)
library(lubridate)
library(writexl)
library(readxl)

# 1. Load the roster that already has the July 2 adjustment -----------
roster_adj <- read_excel("Linking_database_AGE_APPROXIMATED.xlsx") %>%
  mutate(
    child_id     = as.integer(child_id),
    dob          = as.Date(dob),
    dob_original = as.Date(dob_original)
  )

# 2. Read PMT encounter dates -----------------------------------------
pmt <- read.csv("PMT Gadfly output for Baylor 101020262014.csv",
                check.names = FALSE, stringsAsFactors = FALSE)

# Keep only the columns we need (the file has blank/duplicate headers)
pmt <- pmt[, c("CHL", "Encounter Date", "Age")]

encounters <- pmt %>%
  filter(!is.na(CHL)) %>%                       # first row of the file is blank
  transmute(
    child_id         = as.integer(CHL),
    encounter_date   = dmy(`Encounter Date`),
    pmt_age_months   = Age                      # age as recorded in PMT
  )

# 3. Join and recompute age at encounter from the adjusted DOB ---------
roster_enc <- roster_adj %>%
  left_join(encounters, by = "child_id") %>%
  mutate(
    age_months_at_encounter = round(
      time_length(interval(dob, encounter_date), "months"), 1)
  )

# 4. Split into the two groups ----------------------------------------
kids_estimated <- roster_enc %>% filter(dob_is_estimate)
kids_exact     <- roster_enc %>% filter(!dob_is_estimate)
kids_unknown   <- roster_enc %>% filter(is.na(dob_is_estimate))

print(count(roster_enc, age_precision, has_encounter = !is.na(encounter_date)))

# 5. Export to Excel (one sheet per group) ----------------------------
sheets <- list(
  "Estimated Ages" = kids_estimated,
  "Confirmed DOBs" = kids_exact
)
if (nrow(kids_unknown) > 0) {
  sheets[["Unknown Precision"]] <- kids_unknown
}

write_xlsx(sheets, path = "children_by_dob_precision.xlsx")

message("Saved to: ", file.path(getwd(), "children_by_dob_precision.xlsx"))