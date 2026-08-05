# ============================================================
# Project: Multiple Imputation for Missing Healthcare Data
# Script: 01_simulate_complete_data.R
#
# Purpose:
# Simulate a complete observational healthcare dataset with
# known data-generating parameters.
#
# This complete dataset will provide the reference population
# before controlled missingness mechanisms are introduced.
#
# Author: Mayuri Chatterjee
# ============================================================


# ------------------------------------------------------------
# 1. Reproducibility
# ------------------------------------------------------------

set.seed(2026)

# ------------------------------------------------------------
# 2. Simulation settings
# ------------------------------------------------------------

# Number of individuals in the simulated healthcare dataset
n <- 2000


# ------------------------------------------------------------
# 3. Generate baseline patient characteristics
# ------------------------------------------------------------

# Age in years
age <- rnorm(
  n = n,
  mean = 55,
  sd = 12
)

# Sex indicator:
# 0 = female
# 1 = male
sex <- rbinom(
  n = n,
  size = 1,
  prob = 0.50
)

# Body mass index (BMI)
#
# BMI is generated to depend moderately on age and sex.
# This creates correlation among the covariates, making the
# simulated data more realistic than generating all variables
# independently.
bmi <- rnorm(
  n = n,
  mean = 26 + 0.04 * (age - 55) + 1.2 * sex,
  sd = 4
)

# Smoking status:
# 0 = non-smoker
# 1 = smoker
#
# Smoking probability depends on age and sex.
smoking_probability <- plogis(
  -0.5 +
    0.015 * (age - 55) +
    0.35 * sex
)

smoking <- rbinom(
  n = n,
  size = 1,
  prob = smoking_probability
)

# ------------------------------------------------------------
# 4. Define the true outcome model
# ------------------------------------------------------------

# True regression coefficients used in the data-generating model
beta_0       <- -5.0
beta_age     <-  0.035
beta_sex     <-  0.40
beta_bmi     <-  0.075
beta_smoking <-  0.80

# Linear predictor for hypertension
linear_predictor <-
  beta_0 +
  beta_age * age +
  beta_sex * sex +
  beta_bmi * bmi +
  beta_smoking * smoking

# Convert the linear predictor to a probability using the
# inverse-logit function
hypertension_probability <- plogis(linear_predictor)

# Generate binary hypertension outcome:
# 0 = no hypertension
# 1 = hypertension
hypertension <- rbinom(
  n = n,
  size = 1,
  prob = hypertension_probability
)

# ------------------------------------------------------------
# 5. Construct the complete healthcare dataset
# ------------------------------------------------------------

health_data <- data.frame(
  age = age,
  sex = sex,
  bmi = bmi,
  smoking = smoking,
  hypertension = hypertension
)

# ------------------------------------------------------------
# 6. Initial data checks
# ------------------------------------------------------------

# Examine structure
str(health_data)

# Descriptive statistics
summary(health_data)

# Confirm that the reference dataset contains no missing values
colSums(is.na(health_data))

# Check number of observations and variables
dim(health_data)

# ------------------------------------------------------------
# 7. Fit the complete-data logistic regression model
# ------------------------------------------------------------

complete_model <- glm(
  hypertension ~ age + sex + bmi + smoking,
  data = health_data,
  family = binomial(link = "logit")
)

# Display model results
summary(complete_model)

# ------------------------------------------------------------
# 8. Compare estimated coefficients with true parameters
# ------------------------------------------------------------

true_coefficients <- c(
  "(Intercept)" = beta_0,
  "age"         = beta_age,
  "sex"         = beta_sex,
  "bmi"         = beta_bmi,
  "smoking"     = beta_smoking
)

estimated_coefficients <- coef(complete_model)

coefficient_comparison <- data.frame(
  parameter = names(true_coefficients),
  true_value = as.numeric(true_coefficients),
  estimated_value = as.numeric(estimated_coefficients)
)

# Estimation error in this simulated dataset
coefficient_comparison$error <-
  coefficient_comparison$estimated_value -
  coefficient_comparison$true_value

print(coefficient_comparison)

# ------------------------------------------------------------
# 9. Save complete simulated dataset
# ------------------------------------------------------------

write.csv(
  health_data,
  file = "data/simulated_complete_healthcare.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 10. Save true and estimated coefficients
# ------------------------------------------------------------

write.csv(
  coefficient_comparison,
  file = "results/complete_data_coefficient_comparison.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 11. Confirm that files were saved successfully
# ------------------------------------------------------------

file.exists("data/simulated_complete_healthcare.csv")

file.exists("results/complete_data_coefficient_comparison.csv")

