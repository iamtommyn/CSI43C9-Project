# ---------------------------------------------------------------
# Multiple imputation with mice (Multivariate Imputation by Chained Equations)
# Input:  PMT_all_years_clean.csv  (from prep_all_years.R -- rerun it first,
#         it now blanks the fake z-MUAC scores where MUAC was missing)
# ---------------------------------------------------------------

# install.packages(c("mice", "dplyr"))
library(mice)
library(dplyr)

for (f in c("summarise", "mutate", "filter", "select", "count", "n")) {
  assign(f, get(f, envir = asNamespace("dplyr")))
}

set.seed(2026)   # makes the imputations reproducible

clean <- read.csv("PMT_all_years_clean.csv") %>%
  mutate(
    sex = factor(sex),
    # Children not in the roster have no corrected DOB: fall back to the PMT age
    age_months = ifelse(is.na(age_months), pmt_age_months, age_months),
    # Safety net in case the CSV was made before the z-MUAC fix
    z_muac = ifelse(is.na(muac_cm), NA, z_muac)
  )

# 1. What is missing? ------------------------------------------------------
# z_weight is missing BY DESIGN for children over 10 (WHO has no weight-for-age
# after 10), so it must NOT be imputed -- there is no "true" value to recover.
imp_data <- clean %>%
  select(child_id, year, sex, age_months, height_cm, weight_kg, bmi,
         muac_cm, z_height, z_muac, z_bmi,
         # carried along unchanged (not imputed, not used as predictors):
         z_weight, years_since_first, measurement_number)

print(colSums(is.na(imp_data)))
md.pattern(imp_data, rotate.names = TRUE)   # picture of the missing-data pattern

# 2. Set up the imputation -------------------------------------------------
meth <- make.method(imp_data)
meth[]          <- ""        # impute nothing by default...
meth["muac_cm"] <- "pmm"     # ...except MUAC and its z-score
meth["z_muac"]  <- "pmm"     # pmm only uses values that really occur (keeps whole-number bands)

pred <- make.predictorMatrix(imp_data)
pred[, c("child_id", "z_weight", "years_since_first", "measurement_number")] <- 0
# (an ID never predicts anything; z_weight is blank by design for older children)

# 3. Run it: 5 imputed datasets, 10 iterations each ------------------------
imp <- mice(imp_data, m = 5, maxit = 10, method = meth,
            predictorMatrix = pred, printFlag = TRUE)

# 4. Check the imputations look sensible ------------------------------------
plot(imp)                              # lines should mix with no trend (convergence)
densityplot(imp, ~ muac_cm)            # red (imputed) should resemble blue (observed)
stripplot(imp, z_muac ~ .imp, pch = 20)

# 5. Recompute "malnourished" inside every imputed dataset ------------------
long <- complete(imp, action = "long", include = TRUE) %>%
  mutate(composite_z  = pmin(z_height, z_weight, z_muac, z_bmi, na.rm = TRUE),
         malnourished = as.integer(composite_z <= -2),
         age_years    = age_months / 12)

imp2 <- as.mids(long)

# 6. Example analysis on all 5 datasets, then pool (Rubin's rules) ----------
# Is longer time since first measurement linked to lower odds of malnutrition,
# after accounting for age, sex and calendar year?
fit <- with(imp2, glm(malnourished ~ years_since_first + age_years + sex + factor(year),
                      family = binomial))
results <- summary(pool(fit), conf.int = TRUE, exponentiate = TRUE)  # odds ratios
print(results)

# 7. One completed dataset for the dashboard (NOT for statistical tests) ------
write.csv(complete(imp2, 1), "PMT_all_years_imputed_1.csv", row.names = FALSE)