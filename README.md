# MATH3092 Bayesian Mixture Survival Modelling

This repository contains the R scripts used to generate the empirical analysis, figures and tables for the MATH3092 Mathematics Project:

**Bayesian Mixture Survival Modelling for Lapse Risk with UK Macroeconomic Covariates**

## Script order

Run the scripts in the following order:

1. `00_project_setup.R`
2. `01_telco_survival_benchmark.R`
3. `02_uk_macro_panel_and_portfolio_construction.R`
4. `03_uk_mixture_model_estimation.R`
5. `04_uk_macro_shock_sensitivity.R`
6. `05_uk_portfolio_structure_diagnostics.R`
7. `06_uk_profile_recovery_analysis.R`
8. `07_uk_policy_risk_scoring.R`
9. `08_uk_scenario_retention_analysis.R`

## Repository structure

- `scripts/` contains the R analysis scripts.
- `figures/` contains generated figures.
- `tables/` contains generated summary tables.
- `portfolio/` contains the UK insurance-style portfolio object used in the applied analysis.
- `fits/` contains saved fitted model objects.
- `optional/` contains supplementary reporting outputs not required for the main dissertation workflow.

## Notes

The Telco stage benchmarks the Bayesian log-normal mixture survival framework on an observed customer churn dataset.

The UK stage uses an insurance-style portfolio constructed for methodological evaluation, including latent structure recovery, macroeconomic sensitivity, policy-level risk scoring and a stylised retention exercise.
