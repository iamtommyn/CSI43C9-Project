# =====================================================================
# MUAC / z_muac analysis: summaries + visuals
# Works with 1 imputed CSV (no pooling) or m imputed CSVs (Rubin's rules)
# Columns expected: child_id, year, sex, age_years, muac_cm, z_muac,
#                   years_since_first, measurement_number
# =====================================================================
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(lme4)
library(scales)

# ---- 0. Settings -----------------------------------------------------
data_dir    <- "."                                   # folder with the CSVs
file_regex  <- "PMT_all_years_imputed_\\d+\\.csv"    # matches _1, _2, ...
out_dir     <- "muac_output"
min_n_year  <- 100      # drop years with fewer rows (2016 has only 34)
dir.create(out_dir, showWarnings = FALSE)

# ---- 1. Load and prep every imputed dataset --------------------------
prep <- function(d) {
  d %>%
    mutate(
      sex    = factor(sex),
      agegrp = cut(age_years, c(0, 7, 9, 11, 13, 25), right = FALSE,
                   labels = c("<7", "7-8", "9-10", "11-12", "13+")),
      mod    = as.integer(z_muac <= -2),   # moderate or worse (z is rounded)
      sev    = as.integer(z_muac <= -3)    # severe (-3 is the minimum value)
    )
}

files <- list.files(data_dir, pattern = file_regex, full.names = TRUE)
stopifnot(length(files) > 0)
dl <- map(files, ~ prep(read.csv(.x)))

# drop sparse years consistently across imputations
keep_years <- dl[[1]] %>% count(year) %>% filter(n >= min_n_year) %>% pull(year)
dl <- map(dl, ~ filter(.x, year %in% keep_years))
m  <- length(dl)
message(m, " imputed dataset(s) loaded; years kept: ",
        paste(keep_years, collapse = ", "))

# ---- 2. Helpers: cluster-robust variance + Rubin's rules -------------
# Variance of a mean when the same child appears in several rows
cl_var <- function(x, id) {
  n <- length(x); mu <- mean(x)
  s <- tapply(x - mu, id, sum); G <- length(s)
  if (G < 2) return(NA_real_)
  sum(s^2) / n^2 * G / (G - 1)
}

# Pooled mean (or proportion, for 0/1 outcomes) by group
pool_group <- function(dl, groups, outcome) {
  map_dfr(seq_along(dl), function(i) {
    dl[[i]] %>%
      group_by(across(all_of(groups))) %>%
      summarise(nobs = n(),
                q = mean(.data[[outcome]]),
                u = cl_var(.data[[outcome]], child_id),
                .groups = "drop") %>%
      mutate(.imp = i)
  }) %>%
    group_by(across(all_of(groups))) %>%
    summarise(nobs = round(mean(nobs)),
              est  = mean(q),
              ubar = mean(u, na.rm = TRUE),
              b    = if (dplyr::n() > 1) var(q) else 0,
              mm   = dplyr::n(),
              .groups = "drop") %>%
    mutate(se = sqrt(ubar + (1 + 1 / mm) * b),
           lo = est - 1.96 * se,
           hi = est + 1.96 * se) %>%
    select(-ubar, -b, -mm)
}

# ---- 3. Summary tables -----------------------------------------------
# 3a. By year
by_year <- list(
  muac_cm = pool_group(dl, "year", "muac_cm"),
  z_muac  = pool_group(dl, "year", "z_muac"),
  mod     = pool_group(dl, "year", "mod"),
  sev     = pool_group(dl, "year", "sev")
)

# 3b. Overall by sex
by_sex <- list(
  z_muac = pool_group(dl, "sex", "z_muac"),
  mod    = pool_group(dl, "sex", "mod"),
  sev    = pool_group(dl, "sex", "sev")
)

# 3c. By sex x age group
by_sex_age <- list(
  z_muac = pool_group(dl, c("sex", "agegrp"), "z_muac"),
  mod    = pool_group(dl, c("sex", "agegrp"), "mod")
)

# 3d. By sex x year (prevalence)
by_sex_year <- pool_group(dl, c("year", "sex"), "mod")

# 3e. Trajectory by years in program (min 100 rows per cell)
by_prog <- pool_group(dl, c("years_since_first", "sex"), "z_muac") %>%
  filter(nobs >= 100)

print(by_year$mod); print(by_sex$mod); print(by_sex_age$mod)

# Save tables
write.csv(bind_rows(by_year, .id = "outcome"), file.path(out_dir, "by_year.csv"), row.names = FALSE)
write.csv(bind_rows(by_sex, .id = "outcome"),  file.path(out_dir, "by_sex.csv"), row.names = FALSE)
write.csv(bind_rows(by_sex_age, .id = "outcome"), file.path(out_dir, "by_sex_age.csv"), row.names = FALSE)

# ---- 4. Mixed model, pooled by hand (no extra packages) --------------
# Within-child change in z_muac, adjusted for age and sex
pool_lmer <- function(fits) {
  est <- do.call(rbind, map(fits, lme4::fixef))
  var <- do.call(rbind, map(fits, ~ diag(as.matrix(vcov(.x)))))
  m   <- nrow(est)
  qbar <- colMeans(est); ubar <- colMeans(var)
  b    <- if (m > 1) apply(est, 2, var) else rep(0, ncol(est))
  se   <- sqrt(ubar + (1 + 1 / m) * b)
  tibble(term = names(qbar), est = qbar, se = se,
         lo = qbar - 1.96 * se, hi = qbar + 1.96 * se,
         z = qbar / se, p = 2 * pnorm(-abs(qbar / se)))
}

fits_main <- map(dl, ~ lmer(z_muac ~ years_since_first + age_years + sex +
                              (1 | child_id), data = .x))
model_main <- pool_lmer(fits_main)

# Does the sex gap change with age? (sex x age group, adjusted for year)
fits_int <- map(dl, ~ lmer(z_muac ~ sex * agegrp + factor(year) +
                             (1 | child_id), data = .x))
model_int <- pool_lmer(fits_int)

print(model_main); print(model_int)
write.csv(model_main, file.path(out_dir, "model_within_child.csv"), row.names = FALSE)
write.csv(model_int,  file.path(out_dir, "model_sex_by_age.csv"), row.names = FALSE)

# ---- 5. Visuals ------------------------------------------------------
theme_set(theme_minimal(base_size = 12) +
            theme(panel.grid.minor = element_blank()))
sex_cols <- c(Female = "#C2410C", Male = "#1D4ED8")
save_plot <- function(p, name, w = 8, h = 5)
  ggsave(file.path(out_dir, name), p, width = w, height = h, dpi = 300, bg = "white")

# Shaded band marking 2020-2021, when no data were collected (COVID-19)
gap_layer <- list(
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
           fill = "grey85", alpha = 0.6),
  annotate("text", x = 2020.5, y = Inf, label = "No data\n(COVID-19)",
           vjust = 1.4, size = 3, colour = "grey35")
)

# 5a. Prevalence by year (moderate-or-worse and severe)
prev_year <- bind_rows(
  mutate(by_year$mod, indicator = "z \u2264 -2 (moderate or worse)"),
  mutate(by_year$sev, indicator = "z = -3 (severe)")
)
p1 <- ggplot(mutate(prev_year, post = year >= 2020),
             aes(year, est, colour = indicator, fill = indicator,
                 group = interaction(indicator, post))) +
  gap_layer +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, NA)) +
  scale_x_continuous(breaks = keep_years) +
  labs(title = "MUAC-based malnutrition prevalence by year",
       x = NULL, y = "Prevalence", colour = NULL, fill = NULL) +
  theme(legend.position = "bottom")
save_plot(p1, "01_prevalence_by_year.png")

# 5b. Mean z_muac by year
p2 <- ggplot(mutate(by_year$z_muac, post = year >= 2020),
             aes(year, est, group = post)) +
  gap_layer +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.2) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_x_continuous(breaks = keep_years) +
  labs(title = "Mean z_muac by year", x = NULL, y = "Mean z_muac")
save_plot(p2, "02_mean_z_by_year.png")

# 5c. Prevalence by sex and age group
p3 <- ggplot(by_sex_age$mod, aes(agegrp, est, fill = sex)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2,
                position = position_dodge(width = 0.8)) +
  scale_fill_manual(values = sex_cols) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Prevalence of z_muac \u2264 -2 by sex and age",
       x = "Age group (years)", y = "Prevalence", fill = NULL)
save_plot(p3, "03_prevalence_by_sex_age.png")

# 5d. Mean z_muac by age group, by sex
p4 <- ggplot(by_sex_age$z_muac, aes(agegrp, est, colour = sex, group = sex)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.3)) +
  geom_line(position = position_dodge(width = 0.3)) +
  scale_colour_manual(values = sex_cols) +
  labs(title = "Mean z_muac by age group and sex",
       x = "Age group (years)", y = "Mean z_muac", colour = NULL)
save_plot(p4, "04_mean_z_by_sex_age.png")

# 5e. Prevalence by year, split by sex
p5 <- ggplot(mutate(by_sex_year, post = year >= 2020),
             aes(year, est, colour = sex, fill = sex,
                 group = interaction(sex, post))) +
  gap_layer +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = sex_cols) + scale_fill_manual(values = sex_cols) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, NA)) +
  scale_x_continuous(breaks = keep_years) +
  labs(title = "Prevalence of z_muac \u2264 -2 by year and sex",
       x = NULL, y = "Prevalence", colour = NULL, fill = NULL)
save_plot(p5, "05_prevalence_by_year_sex.png")

# 5f. z_muac distribution by sex (z is whole numbers, so use bars)
# Uses the first imputation only; pooling is not meaningful for a histogram
p6 <- dl[[1]] %>%
  count(sex, z_muac) %>% group_by(sex) %>% mutate(p = n / sum(n)) %>%
  ggplot(aes(factor(z_muac), p, fill = sex)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  scale_fill_manual(values = sex_cols) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Distribution of z_muac by sex", x = "z_muac", y = "Share of measurements", fill = NULL)
save_plot(p6, "06_z_distribution_by_sex.png")

# 5g. Mean z_muac by years since first measurement
p7 <- ggplot(by_prog, aes(years_since_first, est, colour = sex, fill = sex)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = sex_cols) + scale_fill_manual(values = sex_cols) +
  labs(title = "Mean z_muac by years in program",
       subtitle = "Unadjusted for age; cells with fewer than 100 rows dropped",
       x = "Years since first measurement", y = "Mean z_muac", colour = NULL, fill = NULL)
save_plot(p7, "07_z_by_years_in_program.png")

# 5h. Coefficient plot for the sex x age model
p8 <- model_int %>%
  filter(grepl("^sex.*:agegrp", term)) %>%
  mutate(term = gsub("sexMale:agegrp", "Male \u00d7 age ", term)) %>%
  ggplot(aes(est, reorder(term, est))) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_pointrange(aes(xmin = lo, xmax = hi)) +
  labs(title = "How the boy-girl z_muac gap changes with age",
       subtitle = "Interaction coefficients vs. the <7 reference group",
       x = "Difference in z_muac gap (95% CI)", y = NULL)
save_plot(p8, "08_sex_age_interaction.png")

message("Done. Tables and plots are in: ", normalizePath(out_dir))