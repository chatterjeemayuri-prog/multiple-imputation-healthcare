# ============================================================
# Project: Multiple Imputation for Missing Healthcare Data
# Script: 04_multiple_imputation_mcar.R
#
# Purpose:
# Apply multiple imputation by chained equations (MICE) to
# approximately 20% MCAR missingness in BMI.
#
# The analysis will compare multiple-imputation inference with
# complete-data and complete-case analyses.
#
# Author: Mayuri Chatterjee
# ============================================================


# ------------------------------------------------------------
# 1. Reproducibility
# ------------------------------------------------------------

set.seed(2026)


# ------------------------------------------------------------
# 2. Load required package
# ------------------------------------------------------------

# Install mice only if it is not already installed
if (!requireNamespace("mice", quietly = TRUE)) {
  install.packages("mice")
}

library(mice)


# ------------------------------------------------------------
# 3. Load the MCAR dataset
# ------------------------------------------------------------

health_mcar <- read.csv(
  "data/simulated_mcar_20pct_bmi.csv"
)


# ------------------------------------------------------------
# 4. Select variables for the imputation analysis
# ------------------------------------------------------------

mi_data <- health_mcar[, c(
  "hypertension",
  "age",
  "sex",
  "bmi",
  "smoking"
)]


# ------------------------------------------------------------
# 5. Verify the missing-data structure
# ------------------------------------------------------------

dim(mi_data)

colSums(is.na(mi_data))

colMeans(is.na(mi_data))

# ------------------------------------------------------------
# 6. Inspect missing-data pattern
# ------------------------------------------------------------

md.pattern(
  mi_data
)

# ------------------------------------------------------------
# 7. Inspect default MICE specification
# ------------------------------------------------------------

# Run mice with zero iterations.
# This does NOT perform any imputations.
# It only constructs the default methods and predictor matrix.
mice_setup <- mice(
  mi_data,
  maxit = 0,
  printFlag = FALSE
)

# Display the default imputation method for each variable
mice_setup$method

# Display the default predictor matrix
mice_setup$predictorMatrix

# ------------------------------------------------------------
# 8. Explicitly define the imputation specification
# ------------------------------------------------------------

# Start from the default MICE method vector
mi_method <- mice_setup$method

# Explicitly specify predictive mean matching for BMI
mi_method["bmi"] <- "pmm"

# Fully observed variables are not imputed
mi_method[c(
  "hypertension",
  "age",
  "sex",
  "smoking"
)] <- ""

# Display final method specification
mi_method

# Start from the default predictor matrix
mi_predictor_matrix <- mice_setup$predictorMatrix

# No variable should predict itself
diag(mi_predictor_matrix) <- 0

# BMI is imputed using all four fully observed variables:
# hypertension, age, sex, and smoking
mi_predictor_matrix["bmi", ] <- c(
  hypertension = 1,
  age = 1,
  sex = 1,
  bmi = 0,
  smoking = 1
)

# Since the other variables are fully observed and are not
# being imputed, their predictor rows can be set to zero.
mi_predictor_matrix[c(
  "hypertension",
  "age",
  "sex",
  "smoking"
), ] <- 0

# Display final predictor matrix
mi_predictor_matrix

# ------------------------------------------------------------
# 9. Perform multiple imputation
# ------------------------------------------------------------

mi_fit <- mice(
  data = mi_data,
  m = 20,
  maxit = 20,
  method = mi_method,
  predictorMatrix = mi_predictor_matrix,
  seed = 2026,
  printFlag = TRUE
)

# ------------------------------------------------------------
# 10. Check convergence of the imputation algorithm
# ------------------------------------------------------------

plot(mi_fit)

# ------------------------------------------------------------
# 11. Compare observed and imputed BMI distributions
# ------------------------------------------------------------

densityplot(
  mi_fit,
  ~ bmi
)

# ------------------------------------------------------------
# 12. Inspect actual imputed BMI values
# ------------------------------------------------------------

# Dimensions of the BMI imputation matrix
dim(mi_fit$imp$bmi)

# Inspect the first 10 individuals with missing BMI
# across the first 5 imputations
mi_fit$imp$bmi[1:10, 1:5]

range(
  mi_fit$imp$bmi,
  na.rm = TRUE
)

# ------------------------------------------------------------
# 13. Fit logistic regression in each imputed dataset
# ------------------------------------------------------------

mi_models <- with(
  data = mi_fit,
  expr = glm(
    hypertension ~ age + sex + bmi + smoking,
    family = binomial(link = "logit")
  )
)

# Inspect the resulting object
mi_models

summary(
  mi_models$analyses[[1]]
)

length(
  mi_models$analyses
)

# ------------------------------------------------------------
# 14. Pool estimates using Rubin's rules
# ------------------------------------------------------------

mi_pooled <- pool(mi_models)

# Display pooled results
summary(mi_pooled)

# ------------------------------------------------------------
# 15. Obtain pooled estimates and 95% confidence intervals
# ------------------------------------------------------------

mi_pooled_summary <- summary(
  mi_pooled,
  conf.int = TRUE,
  conf.level = 0.95
)

mi_pooled_summary

# ------------------------------------------------------------
# 16. Examine missing-information diagnostics
# ------------------------------------------------------------

mi_pool_details <- summary(
  mi_pooled,
  type = "all"
)

mi_pool_details

mi_pooled$pooled

# ------------------------------------------------------------
# 17. Load previous comparison results
# ------------------------------------------------------------

previous_results <- read.csv(
  "results/complete_vs_complete_case_comparison.csv"
)

previous_results

# ------------------------------------------------------------
# 18. Extract pooled MI estimates and standard errors
# ------------------------------------------------------------

mi_results <- data.frame(
  parameter = mi_pooled_summary$term,
  mi_estimate = mi_pooled_summary$estimate,
  mi_se = mi_pooled_summary$std.error,
  mi_ci_lower = mi_pooled_summary$conf.low,
  mi_ci_upper = mi_pooled_summary$conf.high
)

mi_results

# ------------------------------------------------------------
# 19. Construct complete comparison table
# ------------------------------------------------------------

final_mcar_comparison <- merge(
  previous_results,
  mi_results,
  by = "parameter",
  sort = FALSE
)

# Restore parameter order
parameter_order <- c(
  "(Intercept)",
  "age",
  "sex",
  "bmi",
  "smoking"
)

final_mcar_comparison <- final_mcar_comparison[
  match(
    parameter_order,
    final_mcar_comparison$parameter
  ),
]

rownames(final_mcar_comparison) <- NULL

# ------------------------------------------------------------
# 20. Calculate MI estimation error
# ------------------------------------------------------------

final_mcar_comparison$mi_error <-
  final_mcar_comparison$mi_estimate -
  final_mcar_comparison$true_value

# Percentage change in MI standard error relative to
# complete-case analysis
final_mcar_comparison$mi_vs_cc_se_change_percent <-
  100 * (
    final_mcar_comparison$mi_se /
      final_mcar_comparison$cc_se - 1
  )

print(final_mcar_comparison)

# ------------------------------------------------------------
# 21. Save pooled multiple-imputation results
# ------------------------------------------------------------

write.csv(
  mi_pooled_summary,
  file = "results/mcar_multiple_imputation_pooled_results.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 22. Save missing-information diagnostics
# ------------------------------------------------------------

write.csv(
  mi_pooled$pooled,
  file = "results/mcar_missing_information_diagnostics.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 23. Save three-way MCAR comparison
# ------------------------------------------------------------

write.csv(
  final_mcar_comparison,
  file = "results/mcar_complete_cc_mi_comparison.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 24. Verify saved results
# ------------------------------------------------------------

file.exists(
  "results/mcar_multiple_imputation_pooled_results.csv"
)

file.exists(
  "results/mcar_missing_information_diagnostics.csv"
)

file.exists(
  "results/mcar_complete_cc_mi_comparison.csv"
)

list.files("results")

# ------------------------------------------------------------
# 25. Save MICE convergence diagnostic
# ------------------------------------------------------------

png(
  filename = "figures/mcar_mice_convergence.png",
  width = 1800,
  height = 1200,
  res = 180
)

plot(mi_fit)

dev.off()


# Verify that the figure was saved
file.exists(
  "figures/mcar_mice_convergence.png"
)

list.files("figures")

# ------------------------------------------------------------
# 26. Save observed vs imputed BMI density diagnostic
# ------------------------------------------------------------

png(
  filename = "figures/mcar_bmi_observed_vs_imputed_density.png",
  width = 1800,
  height = 1200,
  res = 180
)

densityplot(
  mi_fit,
  ~ bmi
)

dev.off()


# Verify that the figure was saved
file.exists(
  "figures/mcar_bmi_observed_vs_imputed_density.png"
)

list.files("figures")
