library(readr)
library(dplyr)
library(stringr)
library(readxl)
library(lubridate)
library(writexl)

pmt_path <- "PMT Gadfly output for Baylor 10102026(2014).csv"

cutoff_path <- "Anthropometrics Cutoff Document Final Forever to share with Baylor.xlsx"

linking_path <- "Linking database 28012026 for Baylor.xlsx"

cat("PMT file:", pmt_path, "\n")
cat("Cutoff file:", cutoff_path, "\n")
cat("Linking database:", linking_path, "\n\n")

raw <- read_csv(
  pmt_path,
  skip = 2,
  col_names = FALSE,
  show_col_types = FALSE
)

pmt <- raw %>%
  transmute(
    child_id       = as.numeric(X1),
    encounter_date = dmy(X2),
    height_cm      = as.numeric(X3),
    weight_kg      = as.numeric(X4),
    muac_cm        = as.numeric(X5),
    bmi            = as.numeric(X6),

    z_height_raw   = X7,
    z_weight_raw   = X13,
    z_muac_raw     = X19,
    z_bmi_raw      = X25,

    age_raw        = as.numeric(X31),

    sex_pmt        = X32,
    over10         = X33,
    composite      = X34
  ) %>%
  filter(!is.na(child_id))

cat("Total PMT records read:", nrow(pmt), "\n")

extract_sd_band <- function(x) {
  as.numeric(str_extract(x, "^-?\\d+"))
}

pmt <- pmt %>%
  mutate(
    app_muac_band  = extract_sd_band(z_muac_raw),
    app_muac_label = str_trim(str_remove(z_muac_raw, "^-?\\d+\\s*"))
  )

cat("\nApp-reported MUAC SD-band distribution:\n")
print(table(pmt$app_muac_band, useNA = "ifany"))

link_raw <- read_excel(linking_path, sheet = "Linking database") %>%
  transmute(
    child_id     = as.numeric(`Child ID`),
    sex_link     = Sex,
    dob          = as.Date(DOB)
  ) %>%
  filter(!is.na(child_id))

choose_canonical_dob <- function(x) {
  x <- as.Date(x)
  x <- x[!is.na(x)]

  if (length(x) == 0) {
    return(as.Date(NA))
  }

  non_jan1 <- x[format(x, "%m-%d") != "01-01"]
  candidates <- if (length(non_jan1) > 0) non_jan1 else x

  counts <- sort(table(candidates), decreasing = TRUE)
  as.Date(names(counts)[1])
}

dob_summary <- link_raw %>%
  group_by(child_id) %>%
  summarise(
    canonical_dob = choose_canonical_dob(dob),
    dob_values_seen = n_distinct(dob, na.rm = TRUE),
    has_dob_conflict = n_distinct(dob, na.rm = TRUE) > 1,
    .groups = "drop"
  ) %>%
  mutate(
    canonical_dob_is_jan1 =
      !is.na(canonical_dob) &
      format(canonical_dob, "%m-%d") == "01-01"
  )

pmt_linked <- pmt %>%
  left_join(dob_summary, by = "child_id") %>%
  mutate(
    age_days_from_dob = as.numeric(encounter_date - canonical_dob),

    age_quality = case_when(
      is.na(canonical_dob) ~ "Missing DOB",
      has_dob_conflict ~ "DOB conflict - review",
      canonical_dob_is_jan1 ~ "Estimated Jan-1 DOB",
      TRUE ~ "Higher-confidence DOB"
    ),

    pmt_age_likely_days = age_raw > 300 & age_raw <= 1856
  )

cat("\nDOB linkage summary:\n")
cat("Missing canonical DOB:", sum(is.na(pmt_linked$canonical_dob)), "\n")
cat("DOB conflicts:", sum(pmt_linked$has_dob_conflict, na.rm = TRUE), "\n")
cat("Jan-1 canonical DOB:", sum(pmt_linked$canonical_dob_is_jan1, na.rm = TRUE), "\n")

cutoff_raw <- read_excel(
  cutoff_path,
  sheet = "MUACFA (91 to 1856 Days)"
)

boys <- cutoff_raw %>%
  select(
    day = 1,
    SD4neg = 5,
    SD3neg = 6,
    SD2neg = 7,
    SD1neg = 8,
    SD0 = 9,
    SD1 = 10,
    SD2 = 11,
    SD3 = 12,
    SD4 = 13
  ) %>%
  mutate(sex_pmt = "Male")

girls <- cutoff_raw %>%
  select(
    day = 14,
    SD4neg = 18,
    SD3neg = 19,
    SD2neg = 20,
    SD1neg = 21,
    SD0 = 22,
    SD1 = 23,
    SD2 = 24,
    SD3 = 25,
    SD4 = 26
  ) %>%
  mutate(sex_pmt = "Female")

cutoffs <- bind_rows(boys, girls) %>%
  mutate(day = as.numeric(day))

classify_band <- function(
  muac, SD4neg, SD3neg, SD2neg, SD1neg,
  SD0, SD1, SD2, SD3, SD4
) {
  case_when(
    is.na(muac)    ~ NA_real_,
    muac < SD4neg  ~ -4,
    muac < SD3neg  ~ -3,
    muac < SD2neg  ~ -2,
    muac < SD1neg  ~ -1,
    muac < SD1     ~  0,
    muac < SD2     ~  1,
    muac < SD3     ~  2,
    muac < SD4     ~  3,
    TRUE           ~  4
  )
}

pmt_day_candidates <- pmt_linked %>%
  filter(
    pmt_age_likely_days,
    !is.na(muac_cm),
    !is.na(sex_pmt)
  ) %>%
  mutate(validation_day = round(age_raw)) %>%
  left_join(
    cutoffs,
    by = c("validation_day" = "day", "sex_pmt" = "sex_pmt")
  ) %>%
  mutate(
    table_muac_band_using_pmt_age = classify_band(
      muac_cm, SD4neg, SD3neg, SD2neg, SD1neg,
      SD0, SD1, SD2, SD3, SD4
    ),

    band_match_using_pmt_age =
      app_muac_band == table_muac_band_using_pmt_age,

    dob_vs_pmt_day_difference =
      age_days_from_dob - age_raw,

    range_agreement = case_when(
      is.na(age_days_from_dob) ~ "No DOB comparison",
      age_days_from_dob >= 91 & age_days_from_dob <= 1856
        ~ "DOB also in day range",
      TRUE ~ "DOB puts child outside day range - review"
    )
  )

validated <- pmt_day_candidates %>%
  transmute(child_id, encounter_date, sex = sex_pmt, muac_cm,
            age_pmt = age_raw, database_dob = canonical_dob,
            age_days_from_database_dob = age_days_from_dob,
            pmt_minus_db_age_days = age_raw - age_days_from_dob,
            age_agrees_with_database = age_raw == age_days_from_dob,
            database_age_still_under5 = age_days_from_dob >= 91 & age_days_from_dob <= 1856,
            app_muac_band, app_muac_label,
            expected_muac_band = table_muac_band_using_pmt_age,
            band_match = band_match_using_pmt_age)
print(validated %>% group_by(sex) %>% summarise(n = n(), matches = sum(band_match, na.rm = TRUE), .groups = "drop"))
write_csv(validated, "MUACFA_91to1856days_VALIDATION_AFTER_CLIENT_CLARIFICATION.csv")
