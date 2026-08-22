# MATH3092 Bayesian Mixture Survival Modelling

This repository contains the R scripts used to generate the empirical analysis, figures and tables for the MATH3092 Mathematics Project:

**Bayesian Mixture Survival Modelling for Lapse Risk with UK Macroeconomic Covariates**

## Repository structure

`scripts/` contains the R analysis scripts.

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

## Notes

The Telco stage benchmarks the Bayesian log normal mixture survival framework on an observed customer churn dataset.

The UK stage uses an insurance style portfolio constructed for methodological evaluation, including latent structure recovery, macroeconomic sensitivity, policy level risk scoring and a stylised retention exercise.

Generated figures, tables and fitted model objects are not included in this repository. They can be reproduced by running the scripts in the order listed above, subject to the required input data and R package dependencies.

## Key findings

The project builds a Bayesian mixture survival model to estimate lapse risk on life insurance style policies, and benchmarks it first on an observed Telco churn dataset before applying it to a UK style portfolio. On the Telco benchmark, a three component Bayesian log normal mixture gave the closest fit to the Kaplan Meier survival curve, with an RMSE of 0.0091 against single distribution alternatives like Weibull and exponential, which supports using a mixture structure over a single distribution for this kind of data.

Applied to a simulated UK style portfolio of 10,000 policies spanning 2001 to 2025, the model picked up a clear relationship between macroeconomic conditions and lapse behaviour. Shocking covariates like unemployment and inflation by one standard deviation reduced 12 month survival noticeably, while a positive GDP shock improved it, which lines up with the intuition that lapses rise in financially strained periods and fall when conditions are more favourable. The model also produced risk scores that ranked policies sensibly, with the highest risk decile showing double the observed lapse rate of the lowest, and a simple targeting exercise showed that focusing retention effort on the highest risk 20% of the book could avert a meaningful share of expected lapses under a stress scenario.

All of this is built on simulated UK data rather than a real insurer's book, since I did not have access to genuine policyholder data for this project. With real data, the same modelling approach could be used to identify actual at risk segments and macroeconomic sensitivities, and turn the retention exercise here into a genuine targeting strategy rather than an illustrative one.
