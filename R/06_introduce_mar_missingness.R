# ============================================================
# Project: Multiple Imputation for Missing Healthcare Data
# Script: 06_introduce_mar_missingness.R
#
# Purpose:
# Introduce Missing At Random (MAR) missingness into BMI,
# where the probability of missingness depends on observed
# patient characteristics.
#
# Author: Mayuri Chatterjee
# ============================================================


# ------------------------------------------------------------
# 1. Reproducibility
# ------------------------------------------------------------

set.seed(2026)


# ------------------------------------------------------------
# 2. Load complete reference dataset
# ------------------------------------------------------------

health_complete <- read.csv(
  "data/simulated_complete_healthcare.csv"
)


# ------------------------------------------------------------
# 3. Verify reference dataset
# ------------------------------------------------------------

dim(health_complete)

colSums(is.na(health_complete))

# ------------------------------------------------------------
# 4. Standardize age for the MAR mechanism
# ------------------------------------------------------------

age_z <- as.numeric(
  scale(health_complete$age)
)

summary(age_z)

# ------------------------------------------------------------
# 5. Specify MAR missingness effects
# ------------------------------------------------------------

alpha_age <- 0.60
alpha_smoking <- 0.50
alpha_hypertension <- 0.70

target_missingness <- 0.20

# ------------------------------------------------------------
# 6. Construct MAR linear predictor without intercept
# ------------------------------------------------------------

mar_linear_component <-
  alpha_age * age_z +
  alpha_smoking * health_complete$smoking +
  alpha_hypertension * health_complete$hypertension

summary(mar_linear_component)

# ------------------------------------------------------------
# 7. Calibrate intercept to target 20% missingness
# ------------------------------------------------------------

missingness_difference <- function(alpha_0) {
  
  probabilities <- plogis(
    alpha_0 + mar_linear_component
  )
  
  mean(probabilities) - target_missingness
}


alpha_0 <- uniroot(
  missingness_difference,
  interval = c(-10, 10)
)$root

alpha_0

# ------------------------------------------------------------
# 8. Calculate individual MAR missingness probabilities
# ------------------------------------------------------------

mar_missing_probability <- plogis(
  alpha_0 + mar_linear_component
)

summary(mar_missing_probability)

mean(mar_missing_probability)

# ------------------------------------------------------------
# 9. Generate MAR missingness indicator
# ------------------------------------------------------------

bmi_missing_mar <- rbinom(
  n = nrow(health_complete),
  size = 1,
  prob = mar_missing_probability
)

# Number of missing BMI values
sum(bmi_missing_mar)

# Realised proportion missing
mean(bmi_missing_mar)

# ------------------------------------------------------------
# 10. Create MAR incomplete dataset
# ------------------------------------------------------------

health_mar <- health_complete

health_mar$bmi[
  bmi_missing_mar == 1
] <- NA

# Add missingness indicator for diagnostics
health_mar$bmi_missing <- bmi_missing_mar

# ------------------------------------------------------------
# 11. Verify MAR missingness
# ------------------------------------------------------------

colSums(is.na(health_mar))

colMeans(is.na(health_mar))

sum(is.na(health_mar$bmi))

mean(is.na(health_mar$bmi))

# ------------------------------------------------------------
# 12. Examine observed characteristics by BMI missingness
# ------------------------------------------------------------

# Mean age
aggregate(
  age ~ bmi_missing,
  data = health_mar,
  FUN = mean
)

# Smoking distribution
prop.table(
  table(
    health_mar$bmi_missing,
    health_mar$smoking
  ),
  margin = 1
)

# Hypertension distribution
prop.table(
  table(
    health_mar$bmi_missing,
    health_mar$hypertension
  ),
  margin = 1
)

# ------------------------------------------------------------
# 13. Diagnostic model for BMI missingness
# ------------------------------------------------------------

mar_missingness_model <- glm(
  bmi_missing ~ age + sex + smoking + hypertension,
  family = binomial(link = "logit"),
  data = health_mar
)

summary(mar_missingness_model)

# ------------------------------------------------------------
# 14. Save MAR incomplete dataset
# ------------------------------------------------------------

write.csv(
  health_mar,
  file = "data/simulated_mar_healthcare.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 15. Save MAR missingness diagnostic
# ------------------------------------------------------------

mar_diagnostic <- data.frame(
  parameter = names(coef(mar_missingness_model)),
  estimate = coef(mar_missingness_model),
  standard_error = summary(mar_missingness_model)$coefficients[, "Std. Error"],
  z_value = summary(mar_missingness_model)$coefficients[, "z value"],
  p_value = summary(mar_missingness_model)$coefficients[, "Pr(>|z|)"]
)

rownames(mar_diagnostic) <- NULL

write.csv(
  mar_diagnostic,
  file = "results/mar_missingness_diagnostic.csv",
  row.names = FALSE
)

file.exists("data/simulated_mar_healthcare.csv")

file.exists("results/mar_missingness_diagnostic.csv")

list.files("data")
list.files("results")

