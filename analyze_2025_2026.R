library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

file <- "PMT_2025_2026_analysis.xlsx"
d <- read_excel(file, sheet = "Clean 2025-2026")

long <- d %>%
  pivot_longer(c(z_height, z_weight, z_muac, z_bmi), names_to="indicator", values_to="z")

prev <- long %>% filter(!is.na(z)) %>% group_by(year, indicator) %>%
  summarise(n=n(), prevalence=mean(z <= -2), .groups="drop")

zdist <- long %>% filter(!is.na(z)) %>% count(indicator, z)

dose <- d %>% filter(!is.na(composite_z)) %>% group_by(years_since_first) %>%
  summarise(n=n(), prevalence=mean(composite_z <= -2), .groups="drop")

pair <- d %>% select(child_id, year, z_height, z_weight, z_muac, z_bmi) %>%
  filter(year %in% c(2025, 2026)) %>%
  pivot_wider(names_from=year, values_from=c(z_height,z_weight,z_muac,z_bmi), names_sep="_")

bmi_status <- d %>% filter(!is.na(z_bmi)) %>% mutate(
  bmi_group=case_when(z_bmi <= -2 ~ "Malnutrition", z_bmi >= 2 ~ "Obesity", TRUE ~ "Stable / near stable")
) %>% count(year, bmi_group) %>% group_by(year) %>% mutate(percent=n/sum(n))

print(prev)
print(dose)
print(bmi_status)
