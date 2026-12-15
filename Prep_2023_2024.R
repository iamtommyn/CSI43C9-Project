# ---------------------------------------------------------------
# Build a clean 2023-2024 analysis dataset from the PMT Gadfly output
# (PMC Tool - Gadfly output 15062026 to send to Baylor.xlsx)
# ---------------------------------------------------------------

# install.packages(c("dplyr", "lubridate", "readxl", "writexl", "ggplot2", "tidyr"))
library(dplyr)
library(lubridate)
library(readxl)
library(writexl)
library(ggplot2)
library(tidyr)

# Make sure dplyr's versions of these functions are used, even if another
# package loaded earlier (e.g. plyr, Hmisc, MASS) has functions with the same names
for (f in c("summarise", "summarize", "mutate", "filter", "select", "count",
            "rename", "arrange", "group_by", "ungroup", "n", "desc", "slice")) {
  assign(f, get(f, envir = asNamespace("dplyr")))
}


pmt_file <- "PMC Tool - Gadfly output 15062026 to send to Baylor.xlsx"
# Full path, if R can't find it: "~/Downloads/Capstone/PMC Tool - Gadfly output 15062026 to send to Baylor.xlsx"

# Columns we need. The sheets also have blank/duplicate headers, so we
# pick only these uniquely named ones.
keep_cols <- c("CHL", "Encounter Date", "Height", "Weight", "MUAC", "BMI",
               "z-Height*", "z-Weight*", "z-MUAC*", "z-BMI*",
               "Age", "Gender", "Over 10?")

read_year <- function(sheet) {
  read_excel(pmt_file, sheet = sheet, .name_repair = "unique_quiet") %>%
    select(all_of(keep_cols)) %>%
    filter(!is.na(CHL)) %>%
    transmute(
      child_id       = as.integer(CHL),
      encounter_date = as.Date(`Encounter Date`),
      year           = year(encounter_date),
      height_cm      = Height,
      weight_kg      = Weight,
      muac_cm        = MUAC,
      bmi            = BMI,
      z_height       = `z-Height*`,
      z_weight       = `z-Weight*`,   # blank for children over 10 (WHO weight-for-age stops at 10)
      z_muac         = `z-MUAC*`,
      z_bmi          = `z-BMI*`,
      pmt_age_months = Age,
      sex            = Gender,
      over_10        = `Over 10?`
    )
}

# 1. Read 2023 and 2024 ----------------------------------------------
pmt_2324 <- bind_rows(read_year("2023"), read_year("2024"))

# 2. Years since first measured (from the all-years sheet) -------------
all_years <- read_excel(pmt_file, sheet = "FLMIdata-10", .name_repair = "unique_quiet") %>%
  filter(!is.na(CHL)) %>%
  transmute(child_id = as.integer(CHL),
            year     = year(as.Date(`Encounter Date`)))

first_seen <- all_years %>%
  summarise(first_year = min(year), n_years_measured = n_distinct(year),
            .by = child_id)

# 3. Corrected DOBs from the roster ----------------------------------
roster_adj <- read_excel("Linking_database_AGE_APPROXIMATED.xlsx") %>%
  transmute(child_id = as.integer(child_id),
            dob = as.Date(dob), dob_is_estimate, age_precision,
            primary_location)

# 4. Join, recompute age, flag problems ------------------------------
analysis <- pmt_2324 %>%
  left_join(first_seen, by = "child_id") %>%
  left_join(roster_adj, by = "child_id") %>%
  mutate(
    years_since_first = year - first_year,
    age_months        = round(time_length(interval(dob, encounter_date), "months"), 1),
    composite_z       = pmin(z_height, z_weight, z_muac, z_bmi, na.rm = TRUE),
    malnourished      = composite_z <= -2,
    dup_in_year       = duplicated(paste(child_id, year)) |
      duplicated(paste(child_id, year), fromLast = TRUE),
    flag_reason = case_when(
      pmt_age_months > 240              ~ "impossible PMT age",
      muac_cm > 40 | muac_cm < 8        ~ "implausible MUAC",
      bmi > 35 | bmi < 10               ~ "implausible BMI",
      !month(encounter_date) %in% 6:7   ~ "encounter outside June-July",
      dup_in_year                       ~ "measured twice in same year",
      is.na(dob)                        ~ "not in roster",
      TRUE                              ~ NA_character_
    )
  )

clean   <- analysis %>% filter(is.na(flag_reason))
flagged <- analysis %>% filter(!is.na(flag_reason))

# 5. Quick checks -----------------------------------------------------
print(count(analysis, year))
print(count(flagged, flag_reason))
print(clean %>%
        group_by(year) %>%
        summarise(n = n(),
                  pct_stunted     = mean(z_height <= -2) * 100,
                  pct_muac_low    = mean(z_muac   <= -2, na.rm = TRUE) * 100,
                  pct_thin        = mean(z_bmi    <= -2) * 100,
                  pct_malnourished = mean(malnourished) * 100))

# Children measured in BOTH 2023 and 2024 (for paired / change analyses)
paired_ids <- clean %>% distinct(child_id, year) %>% count(child_id) %>%
  filter(n == 2) %>% pull(child_id)
cat("Children measured in both years:", length(paired_ids), "\n")

# 6. Export -----------------------------------------------------------
write_xlsx(list("Clean 2023-2024" = clean, "Flagged records" = flagged),
           "PMT_2023_2024_analysis.xlsx")

# ---------------------------------------------------------------
# 7. Visualizations
# ---------------------------------------------------------------
dir.create("plots_2023_2024", showWarnings = FALSE)

year_cols <- c("2023" = "#4a90b8", "2024" = "#e08a3c")

# Long format: one row per child x indicator
z_long <- clean %>%
  select(child_id, year, years_since_first, primary_location,
         Height = z_height, Weight = z_weight, MUAC = z_muac, BMI = z_bmi) %>%
  pivot_longer(Height:BMI, names_to = "indicator", values_to = "z") %>%
  filter(!is.na(z)) %>%
  mutate(year = factor(year),
         indicator = factor(indicator, levels = c("Height", "Weight", "MUAC", "BMI")))

# 7a. % malnourished (z <= -2) by indicator and year ------------------
prev <- z_long %>%
  summarise(pct = mean(z <= -2) * 100,
            n   = n(),
            .by = c(indicator, year))

p1 <- ggplot(prev, aes(indicator, pct, fill = year)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = sprintf("%.1f%%", pct)),
            position = position_dodge(width = 0.8), vjust = -0.4, size = 3.2) +
  scale_fill_manual(values = year_cols) +
  labs(title = "Children with Z-Score of -2 or Below, by Indicator",
       subtitle = "Weight-for-age only covers children 10 and under",
       x = NULL, y = "% of Children Measured", fill = "Year") +
  theme_minimal()
p1
ggsave("plots_2023_2024/1_prevalence_by_indicator.png", p1, width = 8, height = 5, dpi = 300)

# 7b. Z-score distribution (-4 to +4) by year, one panel per indicator --
dist <- z_long %>%
  count(indicator, year, z) %>%
  group_by(indicator, year) %>%
  mutate(pct = n / sum(n) * 100)

p2 <- ggplot(dist, aes(factor(z), pct, fill = year)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  facet_wrap(~ indicator) +
  scale_fill_manual(values = year_cols) +
  labs(title = "Distribution of Z-scores, 2023 vs 2024",
       x = "Z-Score Band", y = "% of Children", fill = "Year") +
  theme_minimal()
p2
ggsave("plots_2023_2024/2_zscore_distribution.png", p2, width = 9, height = 6, dpi = 300)

# 7c. Dose response: % malnourished by years since first measured -----
dose <- clean %>%
  mutate(year = factor(year)) %>%
  summarise(pct = mean(malnourished) * 100,
            n   = n(),
            .by = c(year, years_since_first)) %>%
  filter(n >= 20)   # drop groups too small to trust

p3 <- ggplot(dose, aes(years_since_first, pct, color = year)) +
  geom_line(linewidth = 1) +
  geom_point(aes(size = n)) +
  scale_color_manual(values = year_cols) +
  scale_x_continuous(breaks = 0:10) +
  labs(title = "Malnutrition by Years Since First Measured",
       subtitle = "Any indicator at -2 or below; groups with fewer than 20 children hidden",
       x = "Years Since First Measurement", y = "% Malnourished",
       color = "Year", size = "Children") +
  theme_minimal()
p3
ggsave("plots_2023_2024/3_dose_response.png", p3, width = 8, height = 5, dpi = 300)

# 7d. Children measured in both years: change in lowest z-score -------
paired <- clean %>%
  filter(child_id %in% paired_ids) %>%
  group_by(child_id, year) %>% slice(1) %>% ungroup() %>%
  select(child_id, year, composite_z) %>%
  pivot_wider(names_from = year, values_from = composite_z, names_prefix = "z_") %>%
  mutate(change = z_2024 - z_2023,
         direction = case_when(change > 0 ~ "Improved",
                               change < 0 ~ "Worsened",
                               TRUE       ~ "No change"))

p4 <- ggplot(paired, aes(factor(change), fill = direction)) +
  geom_bar() +
  scale_fill_manual(values = c(Improved = "#4a9b6e", `No change` = "grey65",
                               Worsened = "#c8553d")) +
  labs(title = "Change in Lowest Z-Score From 2023 to 2024",
       subtitle = paste0("Children measured in both years (n = ", nrow(paired), ")"),
       x = "Change in Z-Score Band (2024 Minus 2023)", y = "Children", fill = NULL) +
  theme_minimal()
p4
ggsave("plots_2023_2024/4_paired_change.png", p4, width = 8, height = 5, dpi = 300)

# Same children as a 2023-vs-2024 grid (where each child moved)
p5 <- paired %>%
  count(z_2023, z_2024) %>%
  ggplot(aes(factor(z_2023), factor(z_2024), fill = n)) +
  geom_tile(color = "white") +
  geom_text(aes(label = n), size = 3) +
  scale_fill_distiller(palette = "Blues", direction = 1) +
  labs(title = "Lowest Z-Score Band: 2023 vs 2024 (Same Children)",
       subtitle = "Cells above the diagonal improved; below it worsened",
       x = "2023 Band", y = "2024 Band", fill = "Children") +
  theme_minimal()
p5
ggsave("plots_2023_2024/5_paired_grid.png", p5, width = 7, height = 6, dpi = 300)

# 7e. % malnourished by location and year -----------------------------
loc <- clean %>%
  filter(!is.na(primary_location)) %>%
  mutate(year = factor(year)) %>%
  summarise(pct = mean(malnourished) * 100,
            n   = n(),
            .by = c(primary_location, year)) %>%
  filter(n >= 20)

p6 <- ggplot(loc, aes(pct, reorder(primary_location, pct), color = year)) +
  geom_point(size = 3) +
  scale_color_manual(values = year_cols) +
  labs(title = "Malnutrition by Location",
       subtitle = "Locations with fewer than 20 children in a year hidden",
       x = "% Malnourished (Any Indicator at -2 or Below)", y = NULL, color = "Year") +
  theme_minimal()
p6
ggsave("plots_2023_2024/6_by_location.png", p6, width = 8, height = 6, dpi = 300)

# 7f. BMI-for-age: thinness, overweight and obesity --------------------
# WHO cutoffs for ages 5-19: thin <= -2, overweight = +1, obese >= +2
bmi_both <- clean %>%
  filter(!is.na(z_bmi)) %>%
  mutate(year = factor(year)) %>%
  summarise(`Thin (<= -2)`     = mean(z_bmi <= -2) * 100,
            `Overweight (+1)`  = mean(z_bmi ==  1) * 100,
            `Obese (>= +2)`    = mean(z_bmi >=  2) * 100,
            .by = year) %>%
  pivot_longer(-year, names_to = "category", values_to = "pct") %>%
  mutate(category = factor(category,
                           levels = c("Thin (<= -2)", "Overweight (+1)", "Obese (>= +2)")))

p7 <- ggplot(bmi_both, aes(category, pct, fill = year)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = sprintf("%.1f%%", pct)),
            position = position_dodge(width = 0.8), vjust = -0.4, size = 3.2) +
  scale_fill_manual(values = year_cols) +
  labs(title = "BMI-for-Age: Thinness, Overweight and Obesity",
       subtitle = "WHO cutoffs for ages 5-19",
       x = NULL, y = "% of Children", fill = "Year") +
  theme_minimal()
p7
ggsave("plots_2023_2024/7_bmi_under_over.png", p7, width = 8, height = 5, dpi = 300)