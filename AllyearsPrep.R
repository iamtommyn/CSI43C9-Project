# ---------------------------------------------------------------
# Combine ALL years (2014-2026) of PMT data into one clean dataset
# Source: PMC Tool - Gadfly output 15062026 to send to Baylor.xlsx
#         (sheet "FLMIdata-10" = every year combined, 44,001 rows)
# ---------------------------------------------------------------

# install.packages(c("dplyr", "lubridate", "readxl", "writexl"))
library(dplyr)
library(lubridate)
library(readxl)
library(writexl)

# Make sure dplyr's versions of these functions are used, even if another
# package loaded earlier (e.g. plyr, Hmisc, MASS) has functions with the same names
for (f in c("summarise", "summarize", "mutate", "filter", "select", "count",
            "rename", "arrange", "group_by", "ungroup", "n", "desc", "slice",
            "first", "lag")) {
  assign(f, get(f, envir = asNamespace("dplyr")))
}

pmt_file <- "PMC Tool - Gadfly output 15062026 to send to Baylor.xlsx"
# Full path, if R can't find it: "~/Downloads/Capstone/PMC Tool - Gadfly output 15062026 to send to Baylor.xlsx"

# --- Helpers -----------------------------------------------------------
# Some cells contain text like "BLANK", "NOT CLEAR", "20..5" or "<-4(very low)".
# Read everything as text, then convert carefully.
to_num <- function(x) {
  x <- gsub("..", ".", x, fixed = TRUE)          # "20..5" -> "20.5"
  x[grepl("^<\\s*-4", x)] <- "-4"                 # "<-4..." -> -4 (lowest band)
  suppressWarnings(as.numeric(x))                 # "BLANK" etc. -> NA
}

to_date <- function(x) {
  serial <- suppressWarnings(as.numeric(x))       # Excel dates read as text = serial numbers
  out <- as.Date(serial, origin = "1899-12-30")
  txt <- is.na(serial) & !is.na(x)
  out[txt] <- as.Date(parse_date_time(x[txt], orders = c("ymd HMS", "ymd", "dmy")))
  out
}

# 1. Read the combined all-years sheet ----------------------------------
raw <- read_excel(pmt_file, sheet = "FLMIdata-10",
                  col_types = "text", .name_repair = "unique_quiet")

pmt_all <- raw %>%
  filter(!is.na(CHL)) %>%
  transmute(
    child_id       = as.integer(to_num(CHL)),
    encounter_date = to_date(`Encounter Date`),
    year           = year(encounter_date),
    height_cm      = to_num(Height),
    weight_kg      = to_num(Weight),
    muac_cm        = to_num(MUAC),
    bmi            = to_num(BMI),
    z_height       = to_num(`z-Height*`),
    z_weight       = to_num(`z-Weight*`),   # blank for children over 10 (WHO weight-for-age stops at 10)
    z_muac         = to_num(`z-MUAC*`),
    z_bmi          = to_num(`z-BMI*`),
    pmt_age_months = to_num(Age),
    sex            = Gender,
    over_10        = as.logical(toupper(`Over 10?`))
  )

# 2. Corrected DOBs and locations from the roster ------------------------
roster_adj <- read_excel("Linking_database_AGE_APPROXIMATED.xlsx") %>%
  transmute(child_id = as.integer(child_id),
            dob = as.Date(dob), dob_is_estimate, age_precision,
            primary_location)

# 3. Combine, add derived columns, flag problems -------------------------
all_years <- pmt_all %>%
  left_join(roster_adj, by = "child_id") %>%
  arrange(child_id, encounter_date) %>%
  group_by(child_id) %>%
  mutate(
    first_year         = min(year),
    years_since_first  = year - first_year,
    measurement_number = row_number(),            # 1st, 2nd, 3rd... time measured
    times_measured     = n()
  ) %>%
  ungroup() %>%
  mutate(
    in_roster    = !is.na(dob),                   # FALSE mostly = new 2026 children
    age_months   = round(time_length(interval(dob, encounter_date), "months"), 1),
    composite_z  = pmin(z_height, z_weight, z_muac, z_bmi, na.rm = TRUE),
    malnourished = composite_z <= -2,
    dup_record   = duplicated(paste(child_id, encounter_date)) |
      duplicated(paste(child_id, encounter_date), fromLast = TRUE),
    flag_reason = case_when(
      dup_record                               ~ "duplicate record (same child, same date)",
      pmt_age_months > 240                     ~ "impossible PMT age",
      height_cm < 60  | height_cm > 200        ~ "implausible height",
      weight_kg < 8   | weight_kg > 120        ~ "implausible weight",
      muac_cm   < 8   | muac_cm   > 40         ~ "implausible MUAC",
      bmi       < 10  | bmi       > 35         ~ "implausible BMI",
      TRUE                                     ~ NA_character_
    )
  )

clean   <- all_years %>% filter(is.na(flag_reason))
flagged <- all_years %>% filter(!is.na(flag_reason))   # kept as a record of what was removed

# 4. Checks --------------------------------------------------------------
cat("Total records:", nrow(all_years), "\n")
cat("Clean records:", nrow(clean), "| children:", n_distinct(clean$child_id), "\n")
print(count(flagged, flag_reason, sort = TRUE))
cat("Clean records not in roster (no corrected DOB):", sum(!clean$in_roster), "\n")

summary_by_year <- clean %>%
  summarise(records          = n(),
            children         = n_distinct(child_id),
            first_time       = sum(years_since_first == 0),
            pct_female       = round(mean(sex == "Female") * 100, 1),
            pct_stunted      = round(mean(z_height <= -2, na.rm = TRUE) * 100, 1),
            pct_underweight  = round(mean(z_weight <= -2, na.rm = TRUE) * 100, 1),
            pct_low_muac     = round(mean(z_muac   <= -2, na.rm = TRUE) * 100, 1),
            pct_thin         = round(mean(z_bmi    <= -2, na.rm = TRUE) * 100, 1),
            pct_obese        = round(mean(z_bmi    >=  2, na.rm = TRUE) * 100, 1),
            pct_malnourished = round(mean(malnourished, na.rm = TRUE) * 100, 1),
            .by = year) %>%
  arrange(year)
print(summary_by_year, n = Inf)

# 5. Export ----------------------------------------------------------------
write_xlsx(list("Clean all years"  = clean,
                "Summary by year"  = summary_by_year,
                "Flagged records"  = flagged),
           "PMT_all_years_clean.xlsx")

# CSV copy of the clean data (loads faster in dashboards)
write.csv(clean, "PMT_all_years_clean.csv", row.names = FALSE)

message("Saved PMT_all_years_clean.xlsx and PMT_all_years_clean.csv to ", getwd())