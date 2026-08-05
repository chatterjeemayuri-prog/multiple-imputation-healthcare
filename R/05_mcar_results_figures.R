# ============================================================
# Project: Multiple Imputation for Missing Healthcare Data
# Script: 05_mcar_results_figures.R
#
# Purpose:
# Create publication-quality figures comparing complete-data,
# complete-case, and multiple-imputation results under MCAR.
#
# Author: Mayuri Chatterjee
# ============================================================


# ------------------------------------------------------------
# 1. Load required package
# ------------------------------------------------------------

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

library(ggplot2)


# ------------------------------------------------------------
# 2. Load MCAR comparison results
# ------------------------------------------------------------

mcar_results <- read.csv(
  "results/mcar_complete_cc_mi_comparison.csv"
)

mcar_results

# ------------------------------------------------------------
# 3. Remove intercept for coefficient comparison plot
# ------------------------------------------------------------

plot_source <- mcar_results[
  mcar_results$parameter != "(Intercept)",
]

plot_source

# ------------------------------------------------------------
# 4. Reshape estimates into long format
# ------------------------------------------------------------

plot_data <- rbind(
  
  data.frame(
    parameter = plot_source$parameter,
    method = "Complete data",
    estimate = plot_source$complete_estimate,
    se = plot_source$complete_se,
    true_value = plot_source$true_value
  ),
  
  data.frame(
    parameter = plot_source$parameter,
    method = "Complete-case",
    estimate = plot_source$cc_estimate,
    se = plot_source$cc_se,
    true_value = plot_source$true_value
  ),
  
  data.frame(
    parameter = plot_source$parameter,
    method = "Multiple imputation",
    estimate = plot_source$mi_estimate,
    se = plot_source$mi_se,
    true_value = plot_source$true_value
  )
)

# ------------------------------------------------------------
# 5. Calculate approximate 95% confidence intervals
# ------------------------------------------------------------

plot_data$ci_lower <-
  plot_data$estimate - 1.96 * plot_data$se

plot_data$ci_upper <-
  plot_data$estimate + 1.96 * plot_data$se

# ------------------------------------------------------------
# 6. Set plotting order
# ------------------------------------------------------------

plot_data$parameter <- factor(
  plot_data$parameter,
  levels = c(
    "age",
    "bmi",
    "sex",
    "smoking"
  ),
  labels = c(
    "Age",
    "BMI",
    "Sex",
    "Smoking"
  )
)

plot_data$method <- factor(
  plot_data$method,
  levels = c(
    "Complete data",
    "Complete-case",
    "Multiple imputation"
  )
)

print(plot_data)

# ------------------------------------------------------------
# 7. Use Rubin's-rules confidence intervals for MI estimates
# ------------------------------------------------------------

mi_rows <- plot_data$method == "Multiple imputation"

# Match the parameters back to the original results
parameter_lookup <- c(
  "Age" = "age",
  "BMI" = "bmi",
  "Sex" = "sex",
  "Smoking" = "smoking"
)

for (i in which(mi_rows)) {
  
  original_parameter <-
    parameter_lookup[
      as.character(plot_data$parameter[i])
    ]
  
  result_row <-
    mcar_results$parameter == original_parameter
  
  plot_data$ci_lower[i] <-
    mcar_results$mi_ci_lower[result_row]
  
  plot_data$ci_upper[i] <-
    mcar_results$mi_ci_upper[result_row]
}

# Check final plotting data
plot_data

# ------------------------------------------------------------
# 8. Create coefficient comparison plot
# ------------------------------------------------------------

coefficient_plot <- ggplot(
  plot_data,
  aes(
    x = estimate,
    y = parameter,
    shape = method
  )
) +
  
  # 95% confidence intervals
  geom_errorbar(
    aes(
      xmin = ci_lower,
      xmax = ci_upper
    ),
    width = 0.15,
    position = position_dodge(width = 0.5)
  ) +
  
  # Point estimates
  geom_point(
    size = 3,
    position = position_dodge(width = 0.5)
  ) +
  
  # True generating parameter
  geom_point(
    data = unique(
      plot_data[, c("parameter", "true_value")]
    ),
    aes(
      x = true_value,
      y = parameter
    ),
    inherit.aes = FALSE,
    shape = 4,
    size = 4,
    stroke = 1.2
  ) +
  
  labs(
    title = "Coefficient Recovery Under 19.2% MCAR Missingness in BMI",
    subtitle = paste(
      "Complete-data, complete-case, and multiple-imputation estimates",
      "with 95% confidence intervals"
    ),
    x = "Log-odds coefficient",
    y = NULL,
    shape = "Analysis method",
    caption = "Crosses indicate the true data-generating parameter."
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

coefficient_plot

# ------------------------------------------------------------
# 9. Create faceted coefficient comparison plot
# ------------------------------------------------------------

coefficient_plot_faceted <- ggplot(
  plot_data,
  aes(
    x = estimate,
    y = method,
    shape = method
  )
) +
  
  # 95% confidence intervals
  geom_errorbarh(
    aes(
      xmin = ci_lower,
      xmax = ci_upper
    ),
    height = 0.15
  ) +
  
  # Estimated coefficients
  geom_point(
    size = 3
  ) +
  
  # True generating coefficient
  geom_vline(
    data = unique(
      plot_data[, c("parameter", "true_value")]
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
    title = "Coefficient Recovery Under 19.2% MCAR Missingness in BMI",
    subtitle = paste(
      "Comparison of complete-data, complete-case,",
      "and multiple-imputation estimates"
    ),
    x = "Log-odds coefficient",
    y = NULL,
    shape = "Analysis method",
    caption = paste(
      "Points show coefficient estimates; horizontal lines show 95% confidence intervals.",
      "Dashed vertical lines indicate the true data-generating parameters."
    )
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    legend.position = "bottom",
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
    panel.grid.minor = element_blank()
  )

coefficient_plot_faceted

# ------------------------------------------------------------
# 9. Create clean faceted coefficient comparison plot
# ------------------------------------------------------------

coefficient_plot_faceted <- ggplot(
  plot_data,
  aes(
    x = estimate,
    y = method
  )
) +
  
  # 95% confidence intervals
  geom_errorbarh(
    aes(
      xmin = ci_lower,
      xmax = ci_upper
    ),
    height = 0.12,
    linewidth = 0.7
  ) +
  
  # Point estimates
  geom_point(
    size = 3
  ) +
  
  # True data-generating coefficient
  geom_vline(
    data = unique(
      plot_data[, c("parameter", "true_value")]
    ),
    aes(
      xintercept = true_value
    ),
    linetype = "dashed",
    linewidth = 0.7,
    inherit.aes = FALSE
  ) +
  
  # Separate scale for each coefficient
  facet_wrap(
    ~ parameter,
    scales = "free_x",
    ncol = 2
  ) +
  
  labs(
    title = "Coefficient Recovery Under MCAR Missingness",
    subtitle = "19.2% of BMI values missing completely at random",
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

coefficient_plot_faceted

# ------------------------------------------------------------
# 10. Save final MCAR coefficient comparison figure
# ------------------------------------------------------------

ggsave(
  filename = "figures/mcar_coefficient_comparison.png",
  plot = coefficient_plot_faceted,
  width = 12,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)


# Verify that the figure was saved
file.exists(
  "figures/mcar_coefficient_comparison.png"
)

list.files("figures")
