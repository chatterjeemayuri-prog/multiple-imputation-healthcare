# ============================================================
# Project: Multiple Imputation for Missing Healthcare Data
# Script: 02_introduce_mcar_missingness.R
#
# Purpose:
# Introduce controlled Missing Completely At Random (MCAR)
# missingness into the simulated healthcare dataset.
#
# The resulting incomplete dataset will later be analysed
# using complete-case analysis and multiple imputation.
#
# Author: Mayuri Chatterjee
# ============================================================


# ------------------------------------------------------------
# 1. Reproducibility
# ------------------------------------------------------------

set.seed(2026)


# ------------------------------------------------------------
# 2. Load the complete simulated dataset
# ------------------------------------------------------------

health_complete <- read.csv(
  "data/simulated_complete_healthcare.csv"
)


# ------------------------------------------------------------
# 3. Verify the imported reference dataset
# ------------------------------------------------------------

dim(health_complete)

str(health_complete)

colSums(is.na(health_complete))

# ------------------------------------------------------------
# 4. Create MCAR missingness in BMI
# ------------------------------------------------------------

# Make a copy of the complete dataset
health_mcar <- health_complete

# Target probability of BMI being missing
mcar_probability <- 0.20

# Generate a missingness indicator independently for each person:
# 1 = BMI will be missing
# 0 = BMI remains observed
bmi_missing_mcar <- rbinom(
  n = nrow(health_mcar),
  size = 1,
  prob = mcar_probability
)

# Introduce missing BMI values
health_mcar$bmi[bmi_missing_mcar == 1] <- NA

# ------------------------------------------------------------
# 5. Check the induced missingness
# ------------------------------------------------------------

# Number of missing values in each variable
colSums(is.na(health_mcar))

# Proportion missing in each variable
colMeans(is.na(health_mcar))

# Exact number of missing BMI observations
sum(is.na(health_mcar$bmi))

# Observed proportion of missing BMI
mean(is.na(health_mcar$bmi))

# ------------------------------------------------------------
# 6. Examine associations between MCAR missingness
#    and observed patient characteristics
# ------------------------------------------------------------

# Create explicit missingness indicator:
# 0 = BMI observed
# 1 = BMI missing
health_mcar$bmi_missing <- as.integer(
  is.na(health_mcar$bmi)
)

# Compare age according to BMI missingness status
aggregate(
  age ~ bmi_missing,
  data = health_mcar,
  FUN = mean
)

# Compare sex distributions
prop.table(
  table(
    health_mcar$bmi_missing,
    health_mcar$sex
  ),
  margin = 1
)

# Compare smoking distributions
prop.table(
  table(
    health_mcar$bmi_missing,
    health_mcar$smoking
  ),
  margin = 1
)

# Compare hypertension distributions
prop.table(
  table(
    health_mcar$bmi_missing,
    health_mcar$hypertension
  ),
  margin = 1
)

# ------------------------------------------------------------
# 7. Logistic regression diagnostic for missingness
# ------------------------------------------------------------

mcar_missingness_model <- glm(
  bmi_missing ~ age + sex + smoking + hypertension,
  data = health_mcar,
  family = binomial(link = "logit")
)

summary(mcar_missingness_model)

# Sex distribution according to BMI missingness
prop.table(
  table(
    health_mcar$bmi_missing,
    health_mcar$sex
  ),
  margin = 1
)

# Smoking distribution according to BMI missingness
prop.table(
  table(
    health_mcar$bmi_missing,
    health_mcar$smoking
  ),
  margin = 1
)

# Hypertension distribution according to BMI missingness
prop.table(
  table(
    health_mcar$bmi_missing,
    health_mcar$hypertension
  ),
  margin = 1
)

# ------------------------------------------------------------
# 8. Save the MCAR dataset
# ------------------------------------------------------------

write.csv(
  health_mcar,
  file = "data/simulated_mcar_20pct_bmi.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 9. Save missingness-model diagnostics
# ------------------------------------------------------------

mcar_diagnostic_results <- data.frame(
  parameter = rownames(summary(mcar_missingness_model)$coefficients),
  estimate = summary(mcar_missingness_model)$coefficients[, "Estimate"],
  standard_error = summary(mcar_missingness_model)$coefficients[, "Std. Error"],
  z_value = summary(mcar_missingness_model)$coefficients[, "z value"],
  p_value = summary(mcar_missingness_model)$coefficients[, "Pr(>|z|)"],
  row.names = NULL
)

write.csv(
  mcar_diagnostic_results,
  file = "results/mcar_missingness_diagnostic.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 10. Verify saved files
# ------------------------------------------------------------

file.exists("data/simulated_mcar_20pct_bmi.csv")

file.exists("results/mcar_missingness_diagnostic.csv")

list.files("data")

list.files("results")