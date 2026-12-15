
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(lme4)
library(scales)

data_dir   <- "."
file_regex <- "PMT_all_years_imputed_\\d+\\.csv"
out_dir    <- "weight_output"
min_n_year <- 100  # 2016 has 34 observations
min_n_prog <- 100
dir.create(out_dir, showWarnings = FALSE)

prep <- function(d) {
  d %>%
    mutate(
      sex    = factor(sex, levels = c("Female", "Male")),
      agegrp = cut(age_years, c(0, 7, 9, 11, 13, 25), right = FALSE,
                   labels = c("<7", "7-8", "9-10", "11-12", "13+")),
      low_bmi = if_else(is.na(z_bmi), NA_integer_, as.integer(z_bmi <= -2)),
      severe_low_bmi = if_else(is.na(z_bmi), NA_integer_, as.integer(z_bmi <= -3))
    )
}
files <- list.files(data_dir, pattern = file_regex, full.names = TRUE)
stopifnot(length(files) > 0)
dl <- map(files, ~ prep(read.csv(.x, na.strings = c("NA", ""))))
keep_years <- dl[[1]] %>% count(year) %>% filter(n >= min_n_year) %>% pull(year)
dl <- map(dl, ~ filter(.x, year %in% keep_years))
m <- length(dl)
message(m, " imputed dataset(s) loaded; years kept: ", paste(keep_years, collapse = ", "))

cl_var <- function(x, id) {
  ok <- !is.na(x) & !is.na(id)
  x <- x[ok]; id <- id[ok]
  n <- length(x)
  if (n < 2) return(NA_real_)
  mu <- mean(x)
  s <- tapply(x - mu, id, sum)
  G <- length(s)
  if (G < 2) return(NA_real_)
  sum(s^2) / n^2 * G / (G - 1)
}
pool_group <- function(dl, groups, outcome) {
  map_dfr(seq_along(dl), function(i) {
    dl[[i]] %>%
      filter(!is.na(.data[[outcome]]), !is.na(child_id)) %>%
      group_by(across(all_of(groups))) %>%
      summarise(nobs = n(), q = mean(.data[[outcome]]),
                u = cl_var(.data[[outcome]], child_id), .groups = "drop") %>%
      mutate(.imp = i)
  }) %>%
    group_by(across(all_of(groups))) %>%
    summarise(nobs = round(mean(nobs)), est = mean(q),
              ubar = if (all(is.na(u))) NA_real_ else mean(u, na.rm = TRUE),
              b = if (dplyr::n() > 1) var(q) else 0,
              mm = dplyr::n(), .groups = "drop") %>%
    mutate(se = sqrt(ubar + (1 + 1 / mm) * b),
           lo = est - 1.96 * se, hi = est + 1.96 * se) %>%
    select(-ubar, -b, -mm)
}

by_year <- list(
  weight_kg = pool_group(dl, "year", "weight_kg"),
  z_bmi = pool_group(dl, "year", "z_bmi"),
  low_bmi = pool_group(dl, "year", "low_bmi"),
  severe_low_bmi = pool_group(dl, "year", "severe_low_bmi")
)
by_sex <- list(
  weight_kg = pool_group(dl, "sex", "weight_kg"),
  z_bmi = pool_group(dl, "sex", "z_bmi"),
  low_bmi = pool_group(dl, "sex", "low_bmi")
)
by_sex_age <- list(
  weight_kg = pool_group(dl, c("sex", "agegrp"), "weight_kg"),
  z_bmi = pool_group(dl, c("sex", "agegrp"), "z_bmi"),
  low_bmi = pool_group(dl, c("sex", "agegrp"), "low_bmi")
)
by_sex_year <- pool_group(dl, c("year", "sex"), "weight_kg")
by_prev_sex_year <- pool_group(dl, c("year", "sex"), "low_bmi")
by_prog <- pool_group(dl, c("years_since_first", "sex"), "weight_kg") %>%
  filter(nobs >= min_n_prog)
by_prog_bmi <- pool_group(dl, c("years_since_first", "sex"), "z_bmi") %>%
  filter(nobs >= min_n_prog)

print(by_year$weight_kg)
print(by_year$low_bmi)
print(by_sex_age$weight_kg)
write.csv(bind_rows(by_year, .id = "outcome"), file.path(out_dir, "by_year.csv"), row.names = FALSE)
write.csv(bind_rows(by_sex, .id = "outcome"), file.path(out_dir, "by_sex.csv"), row.names = FALSE)
write.csv(bind_rows(by_sex_age, .id = "outcome"), file.path(out_dir, "by_sex_age.csv"), row.names = FALSE)
write.csv(by_prog, file.path(out_dir, "by_years_in_program.csv"), row.names = FALSE)


pool_lmer <- function(fits) {
  est <- do.call(rbind, map(fits, lme4::fixef))
  vv  <- do.call(rbind, map(fits, ~ diag(as.matrix(vcov(.x)))))
  mm <- nrow(est)
  qbar <- colMeans(est); ubar <- colMeans(vv)
  b <- if (mm > 1) apply(est, 2, var) else rep(0, ncol(est))
  se <- sqrt(ubar + (1 + 1 / mm) * b)
  tibble(term = names(qbar), est = qbar, se = se,
         lo = qbar - 1.96 * se, hi = qbar + 1.96 * se,
         z = qbar / se, p = 2 * pnorm(-abs(qbar / se)))
}
fits_main <- map(dl, ~ lmer(weight_kg ~ years_since_first + age_years + sex +
                               (1 | child_id), data = .x))
model_main <- pool_lmer(fits_main)
fits_int <- map(dl, ~ lmer(weight_kg ~ sex * agegrp + factor(year) +
                              (1 | child_id), data = .x))
model_int <- pool_lmer(fits_int)
# An age-standardized nutritional comparison using BMI-for-age z-score
fits_bmi <- map(dl, ~ lmer(z_bmi ~ years_since_first + age_years + sex +
                              (1 | child_id), data = .x))
model_bmi <- pool_lmer(fits_bmi)
print(model_main); print(model_int); print(model_bmi)
write.csv(model_main, file.path(out_dir, "model_weight_within_child.csv"), row.names = FALSE)
write.csv(model_int, file.path(out_dir, "model_weight_sex_by_age.csv"), row.names = FALSE)
write.csv(model_bmi, file.path(out_dir, "model_bmi_within_child.csv"), row.names = FALSE)

theme_set(theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank()))
sex_cols <- c(Female = "#C2410C", Male = "#1D4ED8")
save_plot <- function(p, name, w = 8, h = 5)
  ggsave(file.path(out_dir, name), p, width = w, height = h, dpi = 300, bg = "white")
gap_layer <- list(
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
           fill = "grey85", alpha = 0.6),
  annotate("text", x = 2020.5, y = Inf, label = "No data\n(COVID-19)",
           vjust = 1.4, size = 3, colour = "grey35")
)

p1 <- ggplot(mutate(by_year$weight_kg, post = year >= 2020),
             aes(year, est, group = post)) + gap_layer +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.2) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_x_continuous(breaks = keep_years) +
  labs(title = "Mean weight by year", x = NULL, y = "Mean weight (kg)")
save_plot(p1, "01_mean_weight_by_year.png")

p2 <- ggplot(mutate(by_sex_year, post = year >= 2020),
             aes(year, est, colour = sex, fill = sex,
                 group = interaction(sex, post))) + gap_layer +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = sex_cols) + scale_fill_manual(values = sex_cols) +
  scale_x_continuous(breaks = keep_years) +
  labs(title = "Mean weight by year and sex", x = NULL,
       y = "Mean weight (kg)", colour = NULL, fill = NULL)
save_plot(p2, "02_weight_by_year_sex.png")

p3 <- ggplot(by_sex_age$weight_kg, aes(agegrp, est, colour = sex, group = sex)) +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.3)) +
  geom_line(position = position_dodge(width = 0.3)) +
  scale_colour_manual(values = sex_cols) +
  labs(title = "Mean weight by age group and sex", x = "Age group (years)",
       y = "Mean weight (kg)", colour = NULL)
save_plot(p3, "03_weight_by_sex_age.png")

prev_year <- bind_rows(
  mutate(by_year$low_bmi, indicator = "BMI-for-age z <= -2"),
  mutate(by_year$severe_low_bmi, indicator = "BMI-for-age z <= -3"))
p4 <- ggplot(mutate(prev_year, post = year >= 2020),
             aes(year, est, colour = indicator, fill = indicator,
                 group = interaction(indicator, post))) + gap_layer +
  geom_ribbon(aes(ymin = pmax(0, lo), ymax = pmin(1, hi)),
              alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, NA)) +
  scale_x_continuous(breaks = keep_years) +
  labs(title = "Low BMI-for-age prevalence by year", x = NULL,
       y = "Prevalence", colour = NULL, fill = NULL) +
  theme(legend.position = "bottom")
save_plot(p4, "04_low_bmi_prevalence_by_year.png")

p5 <- ggplot(by_sex_age$low_bmi, aes(agegrp, est, fill = sex)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(aes(ymin = pmax(0, lo), ymax = pmin(1, hi)), width = 0.2,
                position = position_dodge(width = 0.8)) +
  scale_fill_manual(values = sex_cols) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Prevalence of BMI-for-age z <= -2 by sex and age",
       x = "Age group (years)", y = "Prevalence", fill = NULL)
save_plot(p5, "05_low_bmi_by_sex_age.png")


p6 <- ggplot(mutate(by_prev_sex_year, post = year >= 2020),
             aes(year, est, colour = sex, fill = sex,
                 group = interaction(sex, post))) + gap_layer +
  geom_ribbon(aes(ymin = pmax(0, lo), ymax = pmin(1, hi)),
              alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = sex_cols) + scale_fill_manual(values = sex_cols) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, NA)) +
  scale_x_continuous(breaks = keep_years) +
  labs(title = "Low BMI-for-age prevalence by year and sex",
       x = NULL, y = "Prevalence", colour = NULL, fill = NULL)
save_plot(p6, "06_low_bmi_by_year_sex.png")

p7 <- ggplot(by_prog, aes(years_since_first, est, colour = sex, fill = sex)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = sex_cols) + scale_fill_manual(values = sex_cols) +
  labs(title = "Mean weight by years in program",
       subtitle = "Unadjusted for age; cells with fewer than 100 rows dropped",
       x = "Years since first measurement", y = "Mean weight (kg)",
       colour = NULL, fill = NULL)
save_plot(p7, "07_weight_by_years_in_program.png")

p8 <- ggplot(by_prog_bmi, aes(years_since_first, est, colour = sex, fill = sex)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = sex_cols) + scale_fill_manual(values = sex_cols) +
  labs(title = "Mean BMI-for-age z-score by years in program",
       subtitle = "Unadjusted for other factors; cells with fewer than 100 rows dropped",
       x = "Years since first measurement", y = "Mean BMI-for-age z-score",
       colour = NULL, fill = NULL)
save_plot(p8, "08_bmi_z_by_years_in_program.png")

p9 <- model_int %>%
  filter(grepl("^sex.*:agegrp", term)) %>%
  mutate(term = gsub("sexMale:agegrp", "Male × age ", term)) %>%
  ggplot(aes(est, reorder(term, est))) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_pointrange(aes(xmin = lo, xmax = hi)) +
  labs(title = "How the boy-girl weight gap changes with age",
       subtitle = "Interaction coefficients vs. the <7 reference group",
       x = "Difference in weight gap (kg; 95% CI)", y = NULL)
save_plot(p9, "09_weight_sex_age_interaction.png")

