# ============================================================
# Step 5: Jan-1 DOB detection/correction + collapse to one row per child
#
# Per Dr. Guffey's notes: early (2014-2016) DOBs were often estimated
# by asking the child's age and recording Jan 1 of the implied birth
# year. Later, more accurate DOBs were sometimes captured for the same
# child in a different record. The Linking Database's intended design
# is ONE ROW PER CHILD -- this script gets us there.
#
# Input: Linking_database_CLEANED.xlsx (output of clean_linking_database_v2.R)
# ============================================================

# install.packages(c("readxl", "dplyr", "lubridate", "writexl"))
library(readxl)
library(dplyr)
library(lubridate)
library(writexl)

file_path <- list.files(pattern = "Linking_database_CLEANED\\.xlsx$", full.names = TRUE)[1]
cat("Using file:", file_path, "\n")

roster <- read_excel(file_path, sheet = "cleaned_data")
cat("Starting rows:", nrow(roster), "| Unique children:", n_distinct(roster$child_id), "\n\n")

# ------------------------------------------------------------
# STEP A: Flag and correct Jan-1 estimated DOBs
# ------------------------------------------------------------
roster <- roster %>%
  mutate(is_jan1_dob = month(dob) == 1 & day(dob) == 1)

n_jan1 <- sum(roster$is_jan1_dob, na.rm = TRUE)
cat("Rows with a Jan-1 DOB (likely age-estimated):", n_jan1,
    sprintf("(%.1f%% of rows)\n", 100 * n_jan1 / nrow(roster)))

# For each child, find the best non-Jan-1 DOB among their other rows
best_dob_per_child <- roster %>%
  filter(!is_jan1_dob, !is.na(dob)) %>%
  count(child_id, dob) %>%
  group_by(child_id) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(child_id, better_dob = dob)

roster <- roster %>%
  left_join(best_dob_per_child, by = "child_id") %>%
  mutate(
    dob_source = case_when(
      !is_jan1_dob                          ~ "original",
      is_jan1_dob & !is.na(better_dob)       ~ "corrected_from_other_record",
      is_jan1_dob & is.na(better_dob)        ~ "unresolved_estimate",
      TRUE                                   ~ NA_character_
    ),
    dob = if_else(dob_source == "corrected_from_other_record", better_dob, dob)
  ) %>%
  select(-better_dob)

cat("\nDOB source breakdown:\n")
print(table(roster$dob_source, useNA = "ifany"))

# ------------------------------------------------------------
# STEP B: Collapse to one row per child
# ------------------------------------------------------------
# Sex: majority vote among non-NA values; mark unresolved if still tied
resolve_sex <- function(sex_vec) {
  vals <- sex_vec[!is.na(sex_vec)]
  if (length(vals) == 0) return(NA_character_)
  tbl <- sort(table(vals), decreasing = TRUE)
  if (length(tbl) > 1 && tbl[1] == tbl[2]) return("CONFLICT_UNRESOLVED")
  names(tbl)[1]
}

# Location: keep the most frequently recorded value as "primary", history lives
# in the separate location_history tab already produced by the prior script
resolve_location <- function(loc_vec) {
  vals <- loc_vec[!is.na(loc_vec)]
  if (length(vals) == 0) return(NA_character_)
  names(sort(table(vals), decreasing = TRUE))[1]
}

# DOB: prefer a corrected/original real date; only fall back to an
# unresolved Jan-1 estimate if nothing better exists for that child
resolve_dob <- function(dob_vec, source_vec) {
  non_estimate <- dob_vec[source_vec != "unresolved_estimate" & !is.na(dob_vec)]
  if (length(non_estimate) > 0) return(non_estimate[1])
  dob_vec[1]
}

collapsed <- roster %>%
  group_by(child_id) %>%
  summarise(
    first_name = first(na.omit(first_name)),
    last_name = first(na.omit(last_name)),
    nickname = first(na.omit(nickname)),
    sex = resolve_sex(sex),
    dob = resolve_dob(dob, dob_source),
    dob_is_estimate = all(dob_source == "unresolved_estimate"),
    primary_location = resolve_location(location),
    n_location_variants = n_distinct(location, na.rm = TRUE),
    years_in_program = first(na.omit(years_in_program)),
    current_location = first(na.omit(current_location)),
    risk_status = first(na.omit(risk_status)),
    n_source_rows = n(),
    .groups = "drop"
  ) %>%
  mutate(
    sex_needs_manual_review = sex == "CONFLICT_UNRESOLVED"
  )

cat("\n=== Collapsed roster ===\n")
cat("Rows:", nrow(collapsed), "(target was", n_distinct(roster$child_id), "unique children)\n")
cat("Children with dob_is_estimate = TRUE (no better DOB found anywhere):",
    sum(collapsed$dob_is_estimate), "\n")
cat("Children still needing manual sex review:",
    sum(collapsed$sex_needs_manual_review), "\n")
cat("Children with multiple location variants (see location_history):",
    sum(collapsed$n_location_variants > 1), "\n")

# ------------------------------------------------------------
# Client-ready export: ONLY the true sex conflicts, separate from the
# much larger (and non-reviewable-by-a-human) Jan-1 DOB estimate group.
# A sex contradiction needs a person's judgment; an unresolved DOB
# estimate needs a better data source, not manual review -- keeping
# these two lists separate avoids handing Family Legacy 12,000+ rows
# when only ~24 children actually need their input.
# ------------------------------------------------------------
sex_conflicts_for_client <- collapsed %>%
  filter(sex_needs_manual_review) %>%
  select(child_id, first_name, last_name, dob, primary_location) %>%
  mutate(correct_sex = "") %>%
  arrange(last_name, first_name)

cat("\nChildren needing a sex determination from the client:", nrow(sex_conflicts_for_client), "\n")

# ------------------------------------------------------------
# OUTPUT
# ------------------------------------------------------------
write_xlsx(
  list(
    roster_one_row_per_child = collapsed,
    dob_corrections_made = roster %>%
      filter(dob_source == "corrected_from_other_record") %>%
      distinct(child_id, first_name, last_name, corrected_dob = dob),
    still_needs_manual_review = collapsed %>%
      filter(sex_needs_manual_review | dob_is_estimate),
    sex_conflicts_for_client = sex_conflicts_for_client
  ),
  path = "Linking_database_ONE_ROW_PER_CHILD.xlsx"
)

# Separate standalone file, ready to send to Family Legacy directly --
# no need to explain which tab of a bigger workbook to look at.
write_xlsx(
  sex_conflicts_for_client,
  path = "Sex_Conflicts_FOR_FAMILY_LEGACY.xlsx"
)

cat("\nWrote Linking_database_ONE_ROW_PER_CHILD.xlsx with 4 tabs:\n")
cat(" - roster_one_row_per_child: the collapsed, analysis-ready roster\n")
cat(" - dob_corrections_made: audit trail of every Jan-1 DOB that got fixed\n")
cat(" - still_needs_manual_review: children with unresolved sex OR DOB (combined)\n")
cat(" - sex_conflicts_for_client: JUST the sex conflicts, client-ready\n")
cat("\nAlso wrote Sex_Conflicts_FOR_FAMILY_LEGACY.xlsx as a standalone file for sending directly.\n")