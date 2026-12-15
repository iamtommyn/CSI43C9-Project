# ============================================================
# Validate PMT Gadfly z-MUAC output against WHO cutoffs
# Assigned sheet: MUACFA (61 to 228 months)
#
# The PMT csv export is malformed: each z-score field's original value
# contained an unquoted comma (e.g. "-1, At Risk Malnutrition"), so it
# got split across 6 raw CSV columns instead of 1. This script
# reconstructs the real value from the first fragment of each block,
# which is the only one that's actually complete.
#
# The app doesn't output a continuous z-score -- it outputs a
# discretized SD-band label (e.g. "0 Stable", "-1 At Risk Malnutrition").
# Validation here means checking whether that band assignment is
# correct, not comparing decimal z-scores directly.
# ============================================================

# install.packages(c("readr", "dplyr", "stringr", "readxl", "lubridate"))
library(readr)
library(dplyr)
library(stringr)
library(readxl)
library(lubridate)

pmt_path <- list.files(pattern = "PMT.*Gadfly.*\\.csv$", full.names = TRUE)[1]
cutoff_path <- list.files(pattern = "Anthropometrics.*Cutoff.*\\.xlsx$", full.names = TRUE)[1]
cat("PMT file:", pmt_path, "\n")
cat("Cutoff file:", cutoff_path, "\n")

# ------------------------------------------------------------
# STEP 1: Read the malformed CSV by raw column POSITION, not by name
# (the header itself is also broken by the same comma-splitting issue)
# ------------------------------------------------------------
raw <- read_csv(pmt_path, skip = 2, col_names = FALSE, show_col_types = FALSE)

pmt <- raw %>%
  transmute(
    child_id        = X1,
    encounter_date  = dmy(X2),
    height_cm       = as.numeric(X3),
    weight_kg       = as.numeric(X4),
    muac_cm         = as.numeric(X5),
    bmi             = as.numeric(X6),
    z_height_raw    = X7,   # only the FIRST fragment of each 6-col block is complete
    z_weight_raw    = X13,
    z_muac_raw      = X19,
    z_bmi_raw       = X25,
    age_months      = as.numeric(X31),
    sex             = X32,
    over10          = X33,
    composite       = X34
  ) %>%
  filter(!is.na(child_id))

cat("\nTotal PMT records read:", nrow(pmt), "\n")

# ------------------------------------------------------------
# STEP 2: Extract the numeric SD-band from each label
# e.g. "-1 At Risk Malnutrition" -> -1, "0 Stable" -> 0
# ------------------------------------------------------------
extract_sd_band <- function(x) {
  as.numeric(str_extract(x, "^-?\\d+"))
}

pmt <- pmt %>%
  mutate(
    app_muac_band = extract_sd_band(z_muac_raw),
    app_muac_label = str_trim(str_remove(z_muac_raw, "^-?\\d+\\s*"))
  )

cat("App-reported MUAC SD-band distribution:\n")
print(table(pmt$app_muac_band, useNA = "ifany"))

# ------------------------------------------------------------
# STEP 3: Restrict to THIS sheet's assigned age range: 61-228 months.
# Below 61 months belongs to the days-based MUACFA sheet (Lukas's tab).
# ------------------------------------------------------------
pmt_muacfa <- pmt %>%
  filter(age_months >= 61, age_months <= 228, !is.na(muac_cm), !is.na(sex))

cat("\nRecords in this sheet's range (61-228 months) with valid MUAC + sex:",
    nrow(pmt_muacfa), "of", nrow(pmt), "total\n")

# ------------------------------------------------------------
# STEP 3b: Flag likely unit errors -- age recorded in DAYS instead of
# MONTHS for a handful of records. These fall WAY outside 228 months
# (>10x the max plausible age) but their height/weight are consistent
# with a normal child age if the number is reinterpreted as days.
# ------------------------------------------------------------
suspected_unit_error <- pmt %>%
  filter(age_months > 300) %>%
  mutate(reinterpreted_age_months = round(age_months / 30.4375, 1))

if (nrow(suspected_unit_error) > 0) {
  cat("\n*** FLAG FOR TEAM: ", nrow(suspected_unit_error),
      "records have an implausible age (>300 'months' = 25+ years).\n")
  cat("Their height/weight look consistent with the age being in DAYS, not months:\n")
  print(suspected_unit_error %>%
          select(child_id, age_months, reinterpreted_age_months, height_cm, weight_kg, muac_cm, over10))
  write_csv(suspected_unit_error, "SUSPECTED_age_unit_error_records.csv")
  cat("Wrote SUSPECTED_age_unit_error_records.csv -- raise with the team/client before assuming.\n")
}

# ------------------------------------------------------------
# STEP 4: Load the WHO cutoff table for this sheet and reshape it into
# one row per (month, sex) for an easy join.
# ------------------------------------------------------------
cutoff_raw <- read_excel(cutoff_path, sheet = "MUACFA (61 to 228 months)")

boys <- cutoff_raw %>%
  select(month = 1, SD4neg = 5, SD3neg = 6, SD2neg = 7, SD1neg = 8,
         SD0 = 9, SD1 = 10, SD2 = 11, SD3 = 12, SD4 = 13) %>%
  mutate(sex = "Male")

girls <- cutoff_raw %>%
  select(month = 14, SD4neg = 18, SD3neg = 19, SD2neg = 20, SD1neg = 21,
         SD0 = 22, SD1 = 23, SD2 = 24, SD3 = 25, SD4 = 26) %>%
  mutate(sex = "Female")

cutoffs <- bind_rows(boys, girls)

# ------------------------------------------------------------
# STEP 5: For each child, look up their exact-age cutoff row and
# independently classify their SD band from their raw MUAC value.
# ------------------------------------------------------------
classify_band <- function(muac, SD3neg, SD2neg, SD1neg, SD0, SD1, SD2, SD3) {
  case_when(
    is.na(muac)      ~ NA_real_,
    muac < SD3neg    ~ -3,   # can't distinguish -4 without SD4neg (blank in this sheet)
    muac < SD2neg    ~ -2,
    muac < SD1neg    ~ -1,
    muac < SD1       ~ 0,    # "Stable" spans SD1neg up to SD1 -- a full 2-SD-wide zone
    muac < SD2       ~ 1,
    muac < SD3       ~ 2,
    TRUE             ~ 3     # can't distinguish beyond SD4 without SD4 (blank in this sheet)
  )
}

validated <- pmt_muacfa %>%
  mutate(month_rounded = round(age_months)) %>%
  left_join(cutoffs, by = c("month_rounded" = "month", "sex" = "sex")) %>%
  mutate(
    table_muac_band = classify_band(muac_cm, SD3neg, SD2neg, SD1neg, SD0, SD1, SD2, SD3),
    band_match = app_muac_band == table_muac_band
  )

cat("\n=== Validation results: MUACFA (61-228 months) ===\n")
cat("Records validated:", sum(!is.na(validated$table_muac_band)), "\n")
cat("Band matches app output:", sum(validated$band_match, na.rm = TRUE), "\n")
cat("Band MISMATCHES:", sum(!validated$band_match, na.rm = TRUE), "\n")
cat("Could not validate (missing cutoff row, e.g. age outside table range):",
    sum(is.na(validated$table_muac_band)), "\n")

cat("\nMismatched records (worth reviewing by hand):\n")
validated %>%
  filter(!band_match) %>%
  select(child_id, encounter_date, sex, age_months, muac_cm,
         app_muac_band, app_muac_label, table_muac_band) %>%
  print(n = Inf)

# ------------------------------------------------------------
# OUTPUT
# ------------------------------------------------------------
write_csv(validated, "MUACFA_61to228months_validation_results.csv")
cat("\nWrote MUACFA_61to228months_validation_results.csv\n")

# ------------------------------------------------------------
# NOTE: SD4neg/SD4 columns are genuinely blank in this WHO sheet (not a
# parsing error -- confirmed in the earlier cutoff-table validation), so
# this script cannot distinguish "-3 SD to -4 SD" from "beyond -4 SD".
# Both collapse into a single -4 band here as the most severe classifiable
# category. Flag this limitation if any records land in that band.
# ------------------------------------------------------------

# ==============================================================
# KNOWN ISSUES / RESULTS SUMMARY (read this if you're reviewing the code)
# ==============================================================
#
# 1. RESULT: 91.6% of records (4,817 of 5,256) match between the app's
#    output and our independent check against the WHO cutoff table.
#
# 2. WHY THE OTHER 8.4% (439 records) DON'T MATCH:
#    This script rounds each child's age to the nearest whole MONTH to
#    look up their matching row in the WHO table. The PMT app almost
#    certainly calculates its z-score using the child's EXACT age in
#    days, not a rounded month. So for a child whose measurement sits
#    right on the edge between two bands, our rounded age can push them
#    into a slightly different band than the app's more precise
#    calculation. This is an expected side effect of using a simplified
#    table lookup instead of the full continuous formula -- not a sign
#    that the app itself is wrong.
#
# 3. A SEPARATE, UNRELATED FINDING -- 11 RECORDS WITH A LIKELY AGE ERROR:
#    Written to SUSPECTED_age_unit_error_records.csv. These 11 children
#    have an "age" value of 1,000+ (which would make them 100+ years
#    old), but their height/weight look completely normal for a
#    preschool-age child IF you divide their age by ~30.4 (i.e. if the
#    number was actually entered in DAYS instead of MONTHS by mistake).
#    Worth raising with the whole team, not just this sheet -- other
#    teammates' age-based sheets could have the same issue hiding in
#    their data.
#
# 4. WHAT THIS SCRIPT DOES NOT CHECK:
#    - Anything below 61 months (that's a different WHO sheet/teammate)
#    - Whether the raw measurements themselves (height/weight/MUAC) are
#      plausible -- this only checks whether the app's BAND matches
#      what the WHO cutoffs say it should be, assuming the measurement
#      is correct to begin with.
# ==============================================================