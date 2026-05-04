# 05_uk_portfolio_truth_and_component_plots.R ------------------------------------------------------------
this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"), error = function(e) NA_character_)
SCRIPT_DIR <- if (!is.na(this_file)) dirname(this_file) else normalizePath(getwd(), winslash = "/")
source(file.path(SCRIPT_DIR, "00_project_setup.R"))

stop_if_missing(UK_FITS_RDS)

fits_obj <- readRDS(UK_FITS_RDS)
macro    <- fits_obj$macro
sim      <- fits_obj$sim
km_df    <- fits_obj$km_df
mix_mods <- fits_obj$mixture
best_mix <- fits_obj$best_mixture
best_model <- mix_mods[[best_mix]]
t_grid <- 1:SIM_ADMIN_CENSOR_M

# restore true DGP objects from original portfolio construction design
pi_k <- c(0.65, 0.35)
mu_k <- c(log(14), log(55))
sigma_k <- c(0.55, 0.60)
B <- rbind(
  c(+0.10, +0.20, -0.12, -0.14, -0.12, -0.12, -0.08, +0.08, +0.06, +0.05),
  c(+0.06, +0.14, -0.08, -0.10, -0.08, -0.08, -0.05, +0.05, +0.04, +0.03)
)

portfolio_summary <- tibble::tibble(
  n_policies = nrow(sim),
  lapse_rate = mean(sim$status, na.rm = TRUE),
  censor_rate = mean(sim$status == 0, na.rm = TRUE),
  mean_tenure = mean(sim$tenure, na.rm = TRUE),
  median_tenure = stats::median(sim$tenure, na.rm = TRUE),
  mean_age = mean(sim$age, na.rm = TRUE),
  sd_age = stats::sd(sim$age, na.rm = TRUE),
  share_term = mean(sim$product_type == "term", na.rm = TRUE),
  share_whole_of_life = mean(sim$product_type == "whole_of_life", na.rm = TRUE),
  macro_start = min(macro$date, na.rm = TRUE),
  macro_end = max(macro$date, na.rm = TRUE)
)
readr::write_csv(portfolio_summary, file.path(DIR_TABLES, "uk_portfolio_summary.csv"))

covar_names <- c(
  "age_z", "product_type_wol", "cpih_z", "infl_yoy_z", "unemp_z",
  "bank_z", "gilt_z", "gdp_yoy_z", "wage_yoy_z", "hpi_yoy_z"
)

true_component_params <- tibble::tibble(
  component = seq_len(TRUE_K),
  pi_true = pi_k,
  mu_true = mu_k,
  sigma_true = sigma_k
)
readr::write_csv(true_component_params, file.path(DIR_TABLES, "uk_true_dgp_component_parameters.csv"))

true_coefficients <- as.data.frame(B)
names(true_coefficients) <- covar_names
true_coefficients$component <- seq_len(TRUE_K)
true_coefficients <- true_coefficients %>%
  dplyr::select(component, dplyr::everything())
readr::write_csv(true_coefficients, file.path(DIR_TABLES, "uk_true_dgp_coefficients.csv"))

surv_lognorm <- function(t, mu, sigma) {
  1 - stats::pnorm((log(pmax(t, 1e-8)) - mu) / sigma)
}

true_curves <- purrr::map_dfr(seq_len(TRUE_K), function(k) {
  tibble::tibble(
    component = paste0("True component ", k),
    .eval_time = t_grid,
    survival = surv_lognorm(t_grid, mu_k[k], sigma_k[k])
  )
})

p_true_components <- ggplot2::ggplot(
  true_curves,
  ggplot2::aes(x = .eval_time, y = survival, colour = component)
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::labs(
    title = "True component survival curves at a reference profile",
    x = "Months",
    y = "Survival probability",
    colour = NULL
  ) +
  ggplot2::theme(legend.position = "bottom")

save_plot(
  p_true_components,
  file.path(DIR_FIGS, "uk_true_component_reference_curves.png"),
  w = 10,
  h = 5.5
)

km_true_groups <- survminer::surv_summary(
  survival::survfit(
    survival::Surv(tenure, status) ~ factor(group_true),
    data = sim
  )
) %>%
  dplyr::mutate(group_true = gsub("factor\\(group_true\\)=", "True group ", strata))

p_true_groups <- ggplot2::ggplot(
  km_true_groups,
  ggplot2::aes(x = time, y = surv, colour = group_true)
) +
  ggplot2::geom_step(linewidth = 0.9) +
  ggplot2::labs(
    title = "Kaplan–Meier curves by true latent group",
    x = "Months",
    y = "Survival probability",
    colour = NULL
  ) +
  ggplot2::theme(legend.position = "bottom")

save_plot(
  p_true_groups,
  file.path(DIR_FIGS, "uk_true_group_km.png"),
  w = 10,
  h = 5.5
)

cat("06_uk_portfolio_truth.R complete.\n")
cat("Saved:\n")
cat(file.path(DIR_TABLES, "uk_portfolio_summary.csv"), "\n")
cat(file.path(DIR_TABLES, "uk_true_dgp_component_parameters.csv"), "\n")
cat(file.path(DIR_TABLES, "uk_true_dgp_coefficients.csv"), "\n")
cat(file.path(DIR_FIGS, "uk_true_component_reference_curves.png"), "\n")
cat(file.path(DIR_FIGS, "uk_true_group_km.png"), "\n")
