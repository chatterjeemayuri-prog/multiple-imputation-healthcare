# ============================================================
# Project: Multiple Imputation for Missing Healthcare Data
# Script: 07_mar_analysis.R
#
# Purpose:
# Compare complete-case analysis and multiple imputation
# under Missing At Random (MAR) BMI missingness.
#
# Author: Mayuri Chatterjee
# ============================================================


# ------------------------------------------------------------
# 1. Load required package
# ------------------------------------------------------------

if (!requireNamespace("mice", quietly = TRUE)) {
  install.packages("mice")
}

library(mice)


# ------------------------------------------------------------
# 2. Load datasets
# ------------------------------------------------------------

health_complete <- read.csv(
  "data/simulated_complete_healthcare.csv"
)

health_mar <- read.csv(
  "data/simulated_mar_healthcare.csv"
)


# ------------------------------------------------------------
# 3. Verify MAR dataset
# ------------------------------------------------------------

dim(health_mar)

colSums(is.na(health_mar))

# ------------------------------------------------------------
# 4. Prepare analysis dataset
# ------------------------------------------------------------

mar_data <- health_mar[
  c(
    "hypertension",
    "age",
    "sex",
    "bmi",
    "smoking"
  )
]

colSums(is.na(mar_data))

# ------------------------------------------------------------
# 5. Complete-case analysis
# ------------------------------------------------------------

mar_cc_data <- mar_data[
  complete.cases(mar_data),
]

dim(mar_cc_data)

mar_cc_model <- glm(
  hypertension ~ age + sex + bmi + smoking,
  family = binomial(link = "logit"),
  data = mar_cc_data
)

summary(mar_cc_model)

# ------------------------------------------------------------
# 6. Initialise MICE
# ------------------------------------------------------------

mice_setup <- mice(
  mar_data,
  maxit = 0,
  printFlag = FALSE
)

mar_method <- mice_setup$method
mar_predictor_matrix <- mice_setup$predictorMatrix


# Only BMI should be imputed
mar_method[] <- ""
mar_method["bmi"] <- "pmm"


# Only BMI receives predictors
mar_predictor_matrix[,] <- 0

mar_predictor_matrix[
  "bmi",
  c(
    "hypertension",
    "age",
    "sex",
    "smoking"
  )
] <- 1


# Verify specification
mar_method

mar_predictor_matrix

# ------------------------------------------------------------
# 7. Run multiple imputation
# ------------------------------------------------------------

set.seed(2026)

mar_mi_fit <- mice(
  mar_data,
  m = 20,
  method = mar_method,
  predictorMatrix = mar_predictor_matrix,
  maxit = 20,
  printFlag = TRUE,
  seed = 2026
)

mar_mi_fit

class(mar_mi_fit)

dim(mar_mi_fit$imp$bmi)

# ------------------------------------------------------------
# 8. Convergence diagnostic
# ------------------------------------------------------------

plot(mar_mi_fit)

# ------------------------------------------------------------
# 9. Observed vs imputed BMI distributions
# ------------------------------------------------------------

densityplot(
  mar_mi_fit,
  ~ bmi
)

# ------------------------------------------------------------
# 10. Fit logistic regression to all imputed datasets
# ------------------------------------------------------------

mar_mi_models <- with(
  mar_mi_fit,
  glm(
    hypertension ~ age + sex + bmi + smoking,
    family = binomial(link = "logit")
  )
)

length(mar_mi_models$analyses)


# ------------------------------------------------------------
# 11. Pool estimates using Rubin's rules
# ------------------------------------------------------------

mar_mi_pooled <- pool(
  mar_mi_models
)

mar_mi_summary <- summary(
  mar_mi_pooled,
  conf.int = TRUE
)

mar_mi_summary

# ------------------------------------------------------------
# 12. Missing-information diagnostics
# ------------------------------------------------------------

mar_mi_pooled$pooled[
  ,
  c(
    "term",
    "m",
    "ubar",
    "b",
    "t",
    "riv",
    "lambda",
    "fmi"
  )
]

# ------------------------------------------------------------
# 13. Extract complete-data estimates
# ------------------------------------------------------------

complete_model <- glm(
  hypertension ~ age + sex + bmi + smoking,
  family = binomial(link = "logit"),
  data = health_complete
)

complete_summary <- summary(complete_model)

complete_estimate <- coef(complete_model)
complete_se <- complete_summary$coefficients[, "Std. Error"]


# ------------------------------------------------------------
# 14. Extract MAR complete-case estimates
# ------------------------------------------------------------

mar_cc_summary <- summary(mar_cc_model)

mar_cc_estimate <- coef(mar_cc_model)
mar_cc_se <- mar_cc_summary$coefficients[, "Std. Error"]


# ------------------------------------------------------------
# 15. True data-generating coefficients
# ------------------------------------------------------------

true_values <- c(
  "(Intercept)" = -5.000,
  "age" = 0.035,
  "sex" = 0.400,
  "bmi" = 0.075,
  "smoking" = 0.800
)


# ------------------------------------------------------------
# 16. Construct final MAR comparison table
# ------------------------------------------------------------

mar_final_comparison <- data.frame(
  parameter = names(true_values),
  true_value = as.numeric(true_values),
  
  complete_estimate = as.numeric(complete_estimate),
  complete_se = as.numeric(complete_se),
  
  cc_estimate = as.numeric(mar_cc_estimate),
  cc_se = as.numeric(mar_cc_se),
  
  mi_estimate = mar_mi_summary$estimate,
  mi_se = mar_mi_summary$std.error,
  mi_ci_lower = mar_mi_summary$conf.low,
  mi_ci_upper = mar_mi_summary$conf.high
)


# Estimation errors relative to true generating values
mar_final_comparison$complete_error <-
  mar_final_comparison$complete_estimate -
  mar_final_comparison$true_value

mar_final_comparison$cc_error <-
  mar_final_comparison$cc_estimate -
  mar_final_comparison$true_value

mar_final_comparison$mi_error <-
  mar_final_comparison$mi_estimate -
  mar_final_comparison$true_value


# Absolute errors
mar_final_comparison$complete_absolute_error <-
  abs(mar_final_comparison$complete_error)

mar_final_comparison$cc_absolute_error <-
  abs(mar_final_comparison$cc_error)

mar_final_comparison$mi_absolute_error <-
  abs(mar_final_comparison$mi_error)


mar_final_comparison

# ------------------------------------------------------------
# 17. Save MAR comparison results
# ------------------------------------------------------------

write.csv(
  mar_final_comparison,
  "results/mar_complete_cc_mi_comparison.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 18. Save pooled MI results
# ------------------------------------------------------------

write.csv(
  mar_mi_summary,
  "results/mar_multiple_imputation_pooled_results.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 19. Save missing-information diagnostics
# ------------------------------------------------------------

mar_missing_information <- mar_mi_pooled$pooled[
  ,
  c(
    "term",
    "m",
    "ubar",
    "b",
    "t",
    "riv",
    "lambda",
    "fmi"
  )
]

write.csv(
  mar_missing_information,
  "results/mar_missing_information_diagnostics.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 20. Prepare data for MAR coefficient comparison figure
# ------------------------------------------------------------

library(ggplot2)

# Exclude intercept from figure
mar_plot_base <- mar_final_comparison[
  mar_final_comparison$parameter != "(Intercept)",
]

parameter_labels <- c(
  "age" = "Age",
  "sex" = "Sex",
  "bmi" = "BMI",
  "smoking" = "Smoking"
)


# Complete-data results
plot_complete <- data.frame(
  parameter = mar_plot_base$parameter,
  method = "Complete data",
  estimate = mar_plot_base$complete_estimate,
  se = mar_plot_base$complete_se,
  true_value = mar_plot_base$true_value
)

plot_complete$ci_lower <-
  plot_complete$estimate - 1.96 * plot_complete$se

plot_complete$ci_upper <-
  plot_complete$estimate + 1.96 * plot_complete$se


# Complete-case results
plot_cc <- data.frame(
  parameter = mar_plot_base$parameter,
  method = "Complete-case",
  estimate = mar_plot_base$cc_estimate,
  se = mar_plot_base$cc_se,
  true_value = mar_plot_base$true_value
)

plot_cc$ci_lower <-
  plot_cc$estimate - 1.96 * plot_cc$se

plot_cc$ci_upper <-
  plot_cc$estimate + 1.96 * plot_cc$se


# Multiple-imputation results
plot_mi <- data.frame(
  parameter = mar_plot_base$parameter,
  method = "Multiple imputation",
  estimate = mar_plot_base$mi_estimate,
  se = mar_plot_base$mi_se,
  true_value = mar_plot_base$true_value,
  ci_lower = mar_plot_base$mi_ci_lower,
  ci_upper = mar_plot_base$mi_ci_upper
)


# Combine
mar_plot_data <- rbind(
  plot_complete,
  plot_cc,
  plot_mi
)

mar_plot_data$parameter <-
  factor(
    parameter_labels[mar_plot_data$parameter],
    levels = c(
      "Age",
      "BMI",
      "Sex",
      "Smoking"
    )
  )

mar_plot_data$method <-
  factor(
    mar_plot_data$method,
    levels = c(
      "Complete data",
      "Complete-case",
      "Multiple imputation"
    )
  )

mar_plot_data

# ------------------------------------------------------------
# 21. MAR coefficient recovery figure
# ------------------------------------------------------------

mar_coefficient_plot <- ggplot(
  mar_plot_data,
  aes(
    x = estimate,
    y = method
  )
) +
  
  geom_errorbarh(
    aes(
      xmin = ci_lower,
      xmax = ci_upper
    ),
    height = 0.12,
    linewidth = 0.7
  ) +
  
  geom_point(
    size = 3
  ) +
  
  geom_vline(
    data = unique(
      mar_plot_data[
        ,
        c("parameter", "true_value")
      ]
    ),
    aes(
      xintercept = true_value
    ),
    linetype = "dashed",
    linewidth = 0.7,
    inherit.aes = FALSE
  ) +
  
  facet_wrap(
    ~ parameter,
    scales = "free_x",
    ncol = 2
  ) +
  
  labs(
    title = "Coefficient Recovery Under MAR Missingness",
    subtitle = "20.35% of BMI values missing according to observed patient characteristics",
    x = "Log-odds coefficient",
    y = NULL,
    caption = "Dashed lines show the true coefficients; horizontal lines show 95% confidence intervals."
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    legend.position = "none",
    
    plot.title = element_text(
      face = "bold",
      size = 15
    ),
    
    plot.subtitle = element_text(
      size = 11
    ),
    
    strip.text = element_text(
      face = "bold",
      size = 12
    ),
    
    axis.text.y = element_text(
      size = 10
    ),
    
    panel.grid.minor = element_blank(),
    
    plot.caption = element_text(
      size = 9,
      hjust = 0
    ),
    
    plot.margin = margin(
      t = 10,
      r = 20,
      b = 10,
      l = 10
    )
  )

mar_coefficient_plot

# ------------------------------------------------------------
# 22. Save MAR coefficient figure
# ------------------------------------------------------------

ggsave(
  filename = "figures/mar_coefficient_comparison.png",
  plot = mar_coefficient_plot,
  width = 12,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

file.exists(
  "figures/mar_coefficient_comparison.png"
)

list.files("figures")

# ------------------------------------------------------------
# 23. Save MICE convergence diagnostic
# ------------------------------------------------------------

png(
  filename = "figures/mar_mice_convergence.png",
  width = 1800,
  height = 900,
  res = 150
)

plot(mar_mi_fit)

dev.off()


# ------------------------------------------------------------
# 24. Save observed vs imputed BMI density diagnostic
# ------------------------------------------------------------

png(
  filename = "figures/mar_bmi_observed_vs_imputed_density.png",
  width = 1800,
  height = 900,
  res = 150
)

densityplot(
  mar_mi_fit,
  ~ bmi
)

dev.off()


# ------------------------------------------------------------
# 25. Verify figure files
# ------------------------------------------------------------

list.files("figures")