# =====================================================================
# MUAC: first vs. last measurement
#   1) Classification change (lower / unchanged / higher) + paired t-test
#   2) Low MUAC prevalence (z <= -2) + McNemar's test
# Uses one imputed dataset (imputation 1). Same children in both parts.
# =====================================================================
library(dplyr)
library(ggplot2)

# ---- 1. One row per child: first vs. last measurement ----------------
d <- read.csv("PMT_all_years_imputed_1.csv") %>%
  arrange(child_id, measurement_number) %>%
  group_by(child_id) %>%
  filter(n() >= 2) %>%                     # need at least two measurements
  summarise(sex = first(sex),
            z_first = first(z_muac),
            z_last  = last(z_muac)) %>%
  ungroup() %>%
  mutate(
    # Classification (z_muac is rounded to whole numbers):
    # 0 = severe (z = -3), 1 = moderate (z = -2), 2 = normal (z >= -1)
    class_first = case_when(z_first <= -3 ~ 0, z_first <= -2 ~ 1, TRUE ~ 2),
    class_last  = case_when(z_last  <= -3 ~ 0, z_last  <= -2 ~ 1, TRUE ~ 2),
    change      = sign(class_last - class_first),   # -1 lower, 0 same, 1 higher
    low_first   = z_first <= -2,
    low_last    = z_last  <= -2
  )

N <- nrow(d)
cat("Children with >= 2 measurements:", N, "\n")

# ---- 2. Classification change + paired t-test ------------------------
change_df <- d %>%
  count(change) %>%
  mutate(label = factor(c("Lower", "Unchanged", "Higher")[match(change, c(-1, 0, 1))],
                        levels = c("Lower", "Unchanged", "Higher")),
         pct = n / sum(n) * 100)
print(change_df)

t.test(d$class_last, d$class_first, paired = TRUE)   # paired t-test on classification

# ---- 3. Low MUAC prevalence + McNemar's test -------------------------
tab <- table(first = d$low_first, last = d$low_last)
print(tab)
mc <- mcnemar.test(tab)
print(mc)

prev <- c(first = mean(d$low_first) * 100, last = mean(d$low_last) * 100)
net  <- sum(d$low_last) - sum(d$low_first)
cat(sprintf("Low MUAC: %.1f%% -> %.1f%% (change %+.2f pp, net %+d children)\n",
            prev["first"], prev["last"], prev["last"] - prev["first"], net))

# By sex
d %>% group_by(sex) %>%
  summarise(n = n(),
            low_first_pct = mean(low_first) * 100,
            low_last_pct  = mean(low_last)  * 100)

# ---- 4. Chart 1: classification change -------------------------------
p1 <- ggplot(change_df, aes(label, pct, fill = label)) +
  geom_col(width = 0.55) +
  geom_text(aes(label = sprintf("%.1f%%\n(n = %s)", pct, format(n, big.mark = ",")),
                fontface = "bold"), vjust = -0.3, size = 3.5) +
  scale_fill_manual(values = c(Lower = "#CD6F6B", Unchanged = "#98A4B8", Higher = "#3F9488"),
                    guide = "none") +
  scale_y_continuous(limits = c(0, 105)) +
  labs(title = "How Did Children's MUAC Classifications Change?",
       subtitle = sprintf("First vs. last measurement | n = %s", format(N, big.mark = ",")),
       x = "Change in Classification", y = "Percentage of Children (%)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5), plot.subtitle = element_text(hjust = 0.5),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())
ggsave("muac_classification_change.png", p1, width = 7, height = 5, dpi = 200, bg = "white")

# ---- 5. Chart 2: low MUAC prevalence ---------------------------------
low_df <- data.frame(
  time = factor(c("First Measurement", "Last Measurement"),
                levels = c("First Measurement", "Last Measurement")),
  n    = c(sum(d$low_first), sum(d$low_last)),
  pct  = unname(prev)
)
pval_txt <- ifelse(mc$p.value < 0.001, "p < 0.001", sprintf("p = %.3f", mc$p.value))

p2 <- ggplot(low_df, aes(time, pct, fill = time)) +
  geom_col(width = 0.5) +
  geom_text(aes(label = sprintf("%.1f%%\n(n = %s)", pct, format(n, big.mark = ",")),
                fontface = "bold"), vjust = -0.3, size = 3.5) +
  scale_fill_manual(values = c("First Measurement" = "#66768F",
                               "Last Measurement"  = "#CD6F6B"), guide = "none") +
  scale_y_continuous(limits = c(0, 18)) +
  labs(title = "Low MUAC (z \u2264 -2) Prevalence",
       subtitle = sprintf("Among the same %s children", format(N, big.mark = ",")),
       x = NULL, y = "Children with Low MUAC z-score (%)",
       caption = sprintf("Change: %+.2f percentage points\nMcNemar's test: %s",
                         prev["last"] - prev["first"], pval_txt)) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5), plot.subtitle = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0.5, size = 9),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())
ggsave("muac_low_prevalence.png", p2, width = 7, height = 5, dpi = 200, bg = "white")

message("Saved muac_classification_change.png and muac_low_prevalence.png")