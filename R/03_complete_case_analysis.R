# ============================================================
# Project: Multiple Imputation for Missing Healthcare Data
# Script: 03_complete_case_analysis.R
#
# Purpose:
# Perform complete-case analysis on the dataset containing
# approximately 20% MCAR missingness in BMI.
#
# Results will later be compared with:
#   1. the complete-data analysis, and
#   2. multiple-imputation analysis.
#
# Author: Mayuri Chatterjee
# ============================================================


# ------------------------------------------------------------
# 1. Load the MCAR dataset
# ------------------------------------------------------------

health_mcar <- read.csv(
  "data/simulated_mcar_20pct_bmi.csv"
)


# ------------------------------------------------------------
# 2. Verify missingness
# ------------------------------------------------------------

dim(health_mcar)

colSums(is.na(health_mcar))


# ------------------------------------------------------------
# 3. Identify complete cases for the analysis model
# ------------------------------------------------------------

analysis_variables <- c(
  "hypertension",
  "age",
  "sex",
  "bmi",
  "smoking"
)

complete_case_indicator <- complete.cases(
  health_mcar[, analysis_variables]
)

# Number retained
sum(complete_case_indicator)

# Number excluded
sum(!complete_case_indicator)

# Proportion retained
mean(complete_case_indicator)

# Proportion excluded
mean(!complete_case_indicator)

# ------------------------------------------------------------
# 4. Create the complete-case dataset
# ------------------------------------------------------------

health_cc <- health_mcar[
  complete_case_indicator,
  analysis_variables
]

# Verify the resulting dataset
dim(health_cc)

colSums(is.na(health_cc))


# ------------------------------------------------------------
# 5. Fit the complete-case logistic regression
# ------------------------------------------------------------

cc_model <- glm(
  hypertension ~ age + sex + bmi + smoking,
  data = health_cc,
  family = binomial(link = "logit")
)

summary(cc_model)

# ------------------------------------------------------------
# 6. Extract complete-case model results
# ------------------------------------------------------------

cc_model_summary <- summary(cc_model)$coefficients

cc_results <- data.frame(
  parameter = rownames(cc_model_summary),
  estimate = cc_model_summary[, "Estimate"],
  standard_error = cc_model_summary[, "Std. Error"],
  z_value = cc_model_summary[, "z value"],
  p_value = cc_model_summary[, "Pr(>|z|)"],
  row.names = NULL
)

cc_results

# ------------------------------------------------------------
# 7. Load complete-data reference results
# ------------------------------------------------------------

complete_reference <- read.csv(
  "results/complete_data_coefficient_comparison.csv"
)

complete_reference

# ------------------------------------------------------------
# 8. Refit complete-data model for standard errors
# ------------------------------------------------------------

health_complete <- read.csv(
  "data/simulated_complete_healthcare.csv"
)

complete_model <- glm(
  hypertension ~ age + sex + bmi + smoking,
  data = health_complete,
  family = binomial(link = "logit")
)

complete_model_summary <- summary(complete_model)$coefficients

# ------------------------------------------------------------
# 9. Compare complete-data and complete-case results
# ------------------------------------------------------------

comparison_results <- data.frame(
  parameter = complete_reference$parameter,
  
  true_value = complete_reference$true_value,
  
  complete_estimate =
    complete_model_summary[, "Estimate"],
  
  complete_se =
    complete_model_summary[, "Std. Error"],
  
  cc_estimate =
    cc_model_summary[, "Estimate"],
  
  cc_se =
    cc_model_summary[, "Std. Error"]
)

# Remove row names
rownames(comparison_results) <- NULL

# Estimation error relative to the true generating parameter
comparison_results$complete_error <-
  comparison_results$complete_estimate -
  comparison_results$true_value

comparison_results$cc_error <-
  comparison_results$cc_estimate -
  comparison_results$true_value


# Percentage change in standard error after complete-case deletion
comparison_results$se_increase_percent <-
  100 * (
    comparison_results$cc_se /
      comparison_results$complete_se - 1
  )

print(comparison_results)


# ------------------------------------------------------------
# 10. Save complete-case model results
# ------------------------------------------------------------

write.csv(
  cc_results,
  file = "results/complete_case_model_results.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 11. Save complete vs complete-case comparison
# ------------------------------------------------------------

write.csv(
  comparison_results,
  file = "results/complete_vs_complete_case_comparison.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 12. Verify saved files
# ------------------------------------------------------------

file.exists(
  "results/complete_case_model_results.csv"
)

file.exists(
  "results/complete_vs_complete_case_comparison.csv"
)

list.files("results")