# ============================================================
# Project: Multiple Imputation for Missing Healthcare Data
# Script: 08_summarise_results.R
#
# Purpose:
# Summarise coefficient recovery under MCAR and MAR
# for complete-case analysis and multiple imputation.
#
# Author: Mayuri Chatterjee
# ============================================================


# ------------------------------------------------------------
# 1. Load saved results
# ------------------------------------------------------------

mcar_results <- read.csv(
  "results/mcar_complete_cc_mi_comparison.csv"
)

mar_results <- read.csv(
  "results/mar_complete_cc_mi_comparison.csv"
)


# ------------------------------------------------------------
# 2. Exclude intercept from substantive comparison
# ------------------------------------------------------------

mcar_summary <- mcar_results[
  mcar_results$parameter != "(Intercept)",
]

mar_summary <- mar_results[
  mar_results$parameter != "(Intercept)",
]


# ------------------------------------------------------------
# 3. Construct compact MCAR vs MAR comparison
# ------------------------------------------------------------

comparison_summary <- data.frame(
  parameter = mcar_summary$parameter,
  true_value = mcar_summary$true_value,
  
  mcar_complete_case = mcar_summary$cc_estimate,
  mcar_multiple_imputation = mcar_summary$mi_estimate,
  
  mar_complete_case = mar_summary$cc_estimate,
  mar_multiple_imputation = mar_summary$mi_estimate
)


# ------------------------------------------------------------
# 4. Calculate absolute estimation error
# ------------------------------------------------------------

comparison_summary$mcar_cc_absolute_error <-
  abs(
    comparison_summary$mcar_complete_case -
      comparison_summary$true_value
  )

comparison_summary$mcar_mi_absolute_error <-
  abs(
    comparison_summary$mcar_multiple_imputation -
      comparison_summary$true_value
  )

comparison_summary$mar_cc_absolute_error <-
  abs(
    comparison_summary$mar_complete_case -
      comparison_summary$true_value
  )

comparison_summary$mar_mi_absolute_error <-
  abs(
    comparison_summary$mar_multiple_imputation -
      comparison_summary$true_value
  )


# ------------------------------------------------------------
# 5. Display summary
# ------------------------------------------------------------

comparison_summary


# ------------------------------------------------------------
# 6. Overall mean absolute error
# ------------------------------------------------------------

overall_error_summary <- data.frame(
  mechanism = c(
    "MCAR",
    "MCAR",
    "MAR",
    "MAR"
  ),
  
  method = c(
    "Complete-case",
    "Multiple imputation",
    "Complete-case",
    "Multiple imputation"
  ),
  
  mean_absolute_error = c(
    mean(comparison_summary$mcar_cc_absolute_error),
    mean(comparison_summary$mcar_mi_absolute_error),
    mean(comparison_summary$mar_cc_absolute_error),
    mean(comparison_summary$mar_mi_absolute_error)
  )
)

overall_error_summary


# ------------------------------------------------------------
# 7. Save synthesis tables
# ------------------------------------------------------------

write.csv(
  comparison_summary,
  "results/mcar_vs_mar_coefficient_summary.csv",
  row.names = FALSE
)

write.csv(
  overall_error_summary,
  "results/mcar_vs_mar_overall_error_summary.csv",
  row.names = FALSE
)

