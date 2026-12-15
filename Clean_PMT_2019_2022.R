# Baylor Capstone | PMT encounter cleaning | 2019–2022
# Original workflow for this project. No nutritional eligibility decisions are made here.
# Required packages: install.packages(c('readxl','dplyr','lubridate','writexl'))

library(readxl)
library(dplyr)
library(lubridate)
library(writexl)

source_file <- 'PMC Tool - Gadfly output 15062026 to send to Baylor.xlsx'
roster_file <- 'Linking_database_ONE_ROW_PER_CHILD.xlsx'
output_file <- 'PMT_2019_2022_Reproducible_Cleaning.xlsx'

# Keep source identifiers and original measurements; do not alter Z-scores.
fields <- c('CHL', 'Encounter Date', 'Height', 'Weight', 'MUAC', 'BMI',
            'z-Height*', 'z-Weight*', 'z-MUAC*', 'z-BMI*', 'Age', 'Gender', 'Over 10?')

as_date_safe <- function(x) {
  if (inherits(x, 'Date')) return(x)
  if (inherits(x, 'POSIXt')) return(as.Date(x))
  if (is.numeric(x)) return(as.Date(x, origin = '1899-12-30'))
  as.Date(as.character(x))
}

load_encounters <- function(tab) {
  input <- read_excel(source_file, sheet = tab, .name_repair = 'unique')
  missing <- setdiff(fields, names(input))
  if (length(missing)) stop(paste('Missing columns in', tab, ':', paste(missing, collapse = ', ')))
  input %>%
    select(all_of(fields)) %>%
    transmute(
      child_id = suppressWarnings(as.numeric(CHL)),
      encounter_date = as_date_safe(`Encounter Date`),
      source_sheet = tab,
      height_cm = suppressWarnings(as.numeric(Height)),
      weight_kg = suppressWarnings(as.numeric(Weight)),
      muac_cm = suppressWarnings(as.numeric(MUAC)),
      bmi = suppressWarnings(as.numeric(BMI)),
      z_height = suppressWarnings(as.numeric(`z-Height*`)),
      z_weight = suppressWarnings(as.numeric(`z-Weight*`)),
      z_muac = suppressWarnings(as.numeric(`z-MUAC*`)),
      z_bmi = suppressWarnings(as.numeric(`z-BMI*`)),
      pmt_age_months = suppressWarnings(as.numeric(Age)),
      sex = trimws(as.character(Gender)),
      over_10 = `Over 10?`
    ) %>%
    mutate(sex = case_when(tolower(sex) %in% c('m','male') ~ 'Male',
                           tolower(sex) %in% c('f','female') ~ 'Female',
                           TRUE ~ sex))
}

# Only existing year-specific tabs are imported. No records are invented for 2020/2021.
year_tabs <- intersect(as.character(2019:2022), excel_sheets(source_file))
if (!length(year_tabs)) stop('No year sheets found between 2019 and 2022.')
encounters <- bind_rows(lapply(year_tabs, load_encounters)) %>%
  mutate(record_number = row_number(), year = year(encounter_date)) %>%
  filter(is.na(year) | year %in% 2019:2022)

# Roster may have estimated DOBs; preserve this status explicitly.
roster <- read_excel(roster_file, sheet = 'roster_one_row_per_child') %>%
  transmute(child_id = suppressWarnings(as.numeric(child_id)),
            dob = as_date_safe(dob),
            dob_is_estimate = as.logical(dob_is_estimate),
            primary_location = as.character(primary_location),
            roster_sex = as.character(sex)) %>%
  filter(!is.na(child_id))
if (anyDuplicated(roster$child_id)) stop('Roster has duplicate child IDs; resolve before joining.')

# Do not delete unusual measurements or multiple visits. Flag them for review.
joined <- encounters %>%
  left_join(roster, by = 'child_id') %>%
  mutate(
    age_months_from_dob = if_else(!is.na(dob) & !is.na(encounter_date),
      round(as.numeric(encounter_date - dob) / (365.2425 / 12), 1), NA_real_),
    # Exact duplicates exclude the artificial record number.
    exact_duplicate = duplicated(across(all_of(c('child_id','encounter_date',
      'height_cm','weight_kg','muac_cm','bmi','z_height','z_weight','z_muac','z_bmi',
      'pmt_age_months','sex','over_10')))),
    repeated_child_year = !is.na(child_id) & !is.na(year) &
      (duplicated(paste(child_id, year)) | duplicated(paste(child_id, year), fromLast = TRUE)),
    flag_missing_id = is.na(child_id),
    flag_missing_encounter = is.na(encounter_date),
    flag_missing_dob = is.na(dob),
    flag_dob_after_visit = !is.na(age_months_from_dob) & age_months_from_dob < 0,
    flag_bmi_review = !is.na(bmi) & (bmi < 10 | bmi > 35),
    flag_muac_review = !is.na(muac_cm) & (muac_cm < 8 | muac_cm > 40)
  ) %>%
  mutate(review_flags = vapply(seq_len(n()), function(i) {
    reasons <- character()
    if (exact_duplicate[i]) reasons <- c(reasons, 'exact duplicate')
    if (repeated_child_year[i]) reasons <- c(reasons, 'multiple encounters in year')
    if (flag_missing_id[i]) reasons <- c(reasons, 'missing child ID')
    if (flag_missing_encounter[i]) reasons <- c(reasons, 'missing encounter date')
    if (flag_missing_dob[i]) reasons <- c(reasons, 'DOB unavailable in roster')
    if (flag_dob_after_visit[i]) reasons <- c(reasons, 'DOB after encounter')
    if (flag_bmi_review[i]) reasons <- c(reasons, 'BMI outside review range')
    if (flag_muac_review[i]) reasons <- c(reasons, 'MUAC outside review range')
    paste(reasons, collapse = '; ')
  }, character(1)))

# All records are retained. Flags are a review queue, not exclusions.
review <- joined %>% filter(nzchar(review_flags))
summary <- tibble(
  metric = c('Records retained','Records flagged for review','Exact duplicate rows flagged',
             'Rows with linked DOB','Rows with estimated DOB','Rows without linked DOB',
             '2019 encounters','2020 encounters','2021 encounters','2022 encounters'),
  count = c(nrow(joined), nrow(review), sum(joined$exact_duplicate),
            sum(!is.na(joined$dob)), sum(joined$dob_is_estimate %in% TRUE),
            sum(is.na(joined$dob)),
            sum(joined$year == 2019, na.rm = TRUE),
            sum(joined$year == 2020, na.rm = TRUE),
            sum(joined$year == 2021, na.rm = TRUE),
            sum(joined$year == 2022, na.rm = TRUE))
)

write_xlsx(list('Cleaned Data' = joined,
                'Review Flags' = review,
                'Cleaning Summary' = summary), output_file)
message('Saved ', output_file, ' | retained: ', nrow(joined),
        ' | flagged: ', nrow(review))
