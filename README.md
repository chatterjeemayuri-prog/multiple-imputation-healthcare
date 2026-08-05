# Multiple Imputation for Missing Healthcare Data

A reproducible R case study examining how missing-data mechanisms affect
regression inference and how multiple imputation can be used to account for
missing covariate information.

The project compares complete-case analysis with multiple imputation under
Missing Completely At Random (MCAR) and Missing At Random (MAR) mechanisms
using simulated healthcare data.

## Research question

How does missingness in a clinically relevant covariate affect logistic
regression estimates, and to what extent can multiple imputation recover the
complete-data analysis when the missingness mechanism is appropriately
modelled?

## Overview

A synthetic dataset of 2,000 individuals was generated with five variables:

- age
- sex
- body mass index (BMI)
- smoking status
- hypertension status

Hypertension was generated from a logistic regression model using age, sex,
BMI, and smoking as predictors.

Because the true data-generating coefficients are known, analyses of incomplete
datasets can be compared both with the generating parameters and with the
complete-data benchmark.

Two missing-data scenarios were investigated:

1. **MCAR:** approximately 20% of BMI observations were deleted independently
   of patient characteristics.
2. **MAR:** approximately 20% of BMI observations were deleted with
   probabilities depending on observed age, smoking status, and hypertension
   status.

The MAR mechanism was calibrated so that the expected overall missingness rate
was 20%, allowing comparison with the MCAR scenario at a similar missing-data
burden.

## Statistical workflow

For each missing-data scenario, the analysis includes:

1. diagnosis of the missingness mechanism;
2. complete-case logistic regression;
3. multiple imputation using predictive mean matching;
4. 20 multiply imputed datasets generated with the `mice` package;
5. logistic regression fitted separately to each imputed dataset;
6. pooling of estimates and uncertainty using Rubin's rules;
7. convergence and observed-versus-imputed distribution diagnostics;
8. comparison with complete-data estimates and known generating coefficients.

The BMI imputation model uses hypertension, age, sex, and smoking as predictors.

## MCAR results

The MCAR realization contained 384 missing BMI observations, corresponding to
19.2% of the dataset.

Under MCAR, complete-case analysis and multiple imputation both produced
estimates broadly compatible with the complete-data benchmark. Complete-case
analysis, however, reduced the analysis sample from 2,000 to 1,616 individuals.

![MCAR coefficient comparison](figures/mcar_coefficient_comparison.png)

## MAR results

The MAR realization contained 407 missing BMI observations, corresponding to
20.35% of the dataset.

BMI missingness was associated with observed patient characteristics. Patients
with missing BMI were older on average and had higher prevalences of smoking
and hypertension.

A logistic regression of the BMI missingness indicator confirmed strong
associations with age, smoking, and hypertension, while sex showed no evidence
of association with missingness.

Complete-case deletion therefore changed the composition of the analysed
sample.

For example, the age coefficient changed from approximately 0.0272 in the
complete-data analysis to 0.0191 in the MAR complete-case analysis. Multiple
imputation produced an estimate of approximately 0.0266.

Similarly, the smoking coefficient changed from approximately 0.8536 in the
complete-data analysis to 0.7369 under complete-case analysis, while multiple
imputation produced an estimate of approximately 0.8551.

![MAR coefficient comparison](figures/mar_coefficient_comparison.png)

These results illustrate how multiple imputation can use observed information
related to missingness to recover important features of the complete-data
analysis under an MAR mechanism.

## Imputation diagnostics

Convergence diagnostics were examined for the mean and standard deviation of
imputed BMI values across iterations and imputations.

Observed and imputed BMI distributions were also compared to assess the
plausibility of the imputations.

### MCAR

![MCAR convergence](figures/mcar_mice_convergence.png)

![MCAR BMI density](figures/mcar_bmi_observed_vs_imputed_density.png)

### MAR

![MAR convergence](figures/mar_mice_convergence.png)

![MAR BMI density](figures/mar_bmi_observed_vs_imputed_density.png)

## Missing information

Rubin's-rule diagnostics were used to quantify uncertainty attributable to
missing data.

Under MAR, BMI had the largest fraction of missing information, approximately
0.24, as expected because BMI was the incomplete variable. The fractions of
missing information for the fully observed covariates were substantially
smaller.

## Interpretation

The project highlights an important distinction between missing-data
mechanisms.

Under MCAR, deleting incomplete observations primarily reduces available
information because missingness is unrelated to observed patient
characteristics.

Under MAR, complete cases can represent a systematically different subset of
the original sample. In this simulation, BMI missingness was more common among
older individuals, smokers, and individuals with hypertension.

Multiple imputation incorporates these observed relationships into the
imputation model and propagates uncertainty due to missing values through
Rubin's rules.

The results should not be interpreted as a Monte Carlo comparison of estimator
bias or RMSE. They represent a reproducible simulation-based case study based
on one generated complete dataset and one realization of each missingness
mechanism.

## Repository structure

```text
multiple-imputation-healthcare/
|
|-- 00_setup_project.R
|
|-- R/
|   |-- 01_simulate_complete_data.R
|   |-- 02_introduce_mcar_missingness.R
|   |-- 03_complete_case_analysis.R
|   |-- 04_multiple_imputation_mcar.R
|   |-- 05_mcar_results_figures.R
|   |-- 06_introduce_mar_missingness.R
|   |-- 07_mar_analysis.R
|   `-- 08_summarise_results.R
|
|-- data/
|   |-- simulated_complete_healthcare.csv
|   |-- simulated_mcar_20pct_bmi.csv
|   `-- simulated_mar_healthcare.csv
|
|-- figures/
|   |-- mcar_coefficient_comparison.png
|   |-- mcar_mice_convergence.png
|   |-- mcar_bmi_observed_vs_imputed_density.png
|   |-- mar_coefficient_comparison.png
|   |-- mar_mice_convergence.png
|   `-- mar_bmi_observed_vs_imputed_density.png
|
|-- results/
|   `-- numerical model, diagnostic, and comparison outputs
|
`-- README.md