# Modelling Ward-Level Leave Vote Share in the 2016 UK EU Referendum

Course project for STAT0023 (Computing for Practical Statistics), UCL 2024/25.

We analyse 1,070 UK electoral wards from the 2016 EU referendum, combining voting results with demographic and socioeconomic covariates to:
- explain how age, education, renting, unemployment, ethnicity and region relate to Leave vote share;
- predict the proportion of Leave votes for 267 wards with missing outcomes.

## Methods

- Exploratory data analysis (EDA) of ward-level demographics, education, renting, deprivation, ethnicity and region.
- Feature engineering: aggregated age groups (young, working, retired), HighEd, Renting, unemployment (UnempRate_EA), composite deprivation measures.
- Model comparison in R:
  - Linear models and binomial GLMs.
  - Generalised Additive Models (GAMs) with smooth terms and regional effects.
- Final model: binomial GAM used to predict Leave proportions and associated prediction-error standard deviations.

## Files

- `UK EU Referendum Ward-Level Modelling.R` – R code for data cleaning, EDA, model fitting and prediction.
- `Brexit_Ward_Leave_Modelling.pdf` – full report describing context, EDA, model development, diagnostics and limitations.
