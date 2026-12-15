# ============================================================
# Test normality of MUAC measurements
# Input: MUACFA_61to228months_validation_results.csv
# ============================================================

# install.packages(c("readr", "dplyr", "moments", "nortest"))
library(readr)
library(dplyr)
library(moments)  # for skewness() and kurtosis()
library(nortest)  # for ad.test() -- works well for large samples

file_path <- list.files(pattern = "MUACFA_61to228months_validation_results\\.csv$", full.names = TRUE)[1]
df <- read_csv(file_path, show_col_types = FALSE)

muac <- df$muac_cm[!is.na(df$muac_cm)]
cat("n =", length(muac), "\n")
cat("mean:", mean(muac), "| median:", median(muac), "| sd:", sd(muac), "\n")
cat("skewness:", skewness(muac), "\n")
cat("excess kurtosis:", kurtosis(muac) - 3, "\n\n")

# ------------------------------------------------------------
# Shapiro-Wilk only supports up to 5000 points -- subsample if needed
# ------------------------------------------------------------
if (length(muac) > 5000) {
  set.seed(1)
  sw_sample <- sample(muac, 5000)
} else {
  sw_sample <- muac
}
sw_result <- shapiro.test(sw_sample)
cat("Shapiro-Wilk (n =", length(sw_sample), "):\n")
print(sw_result)

# ------------------------------------------------------------
# Anderson-Darling -- no sample-size cap, good for large n like this
# ------------------------------------------------------------
ad_result <- ad.test(muac)
cat("\nAnderson-Darling test:\n")
print(ad_result)

# ------------------------------------------------------------
# Visual check -- histogram + QQ plot side by side
# A p-value alone can be misleading at large n (even tiny, harmless
# deviations become "significant"), so look at the shape too.
# ------------------------------------------------------------
par(mfrow = c(1, 2))
hist(muac, breaks = 40, main = "Histogram of MUAC (cm)", xlab = "MUAC (cm)")
qqnorm(muac, main = "Q-Q Plot vs Normal")
qqline(muac, col = "red")

# ------------------------------------------------------------
# Interpretation:
#  - p < 0.05 on any test formally rejects normality
#  - skewness > 0 means a right-leaning tail (more high outliers)
#  - excess kurtosis > 0 means heavier tails than a normal distribution
#  - With n in the thousands, even small real deviations will show up
#    as "significant" -- the histogram/QQ plot matter as much as the
#    p-value for deciding whether it's close enough for your purposes.
#  - Remember: this tests RAW MUAC pooled across ages 61-228 months.
#    Mixing many ages together will look non-normal even if each
#    individual age group is fine -- z-scores (not raw MUAC) are the
#    variable that should be roughly normal within each age/sex group.
# ------------------------------------------------------------