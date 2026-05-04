# 04_uk_macro_shock_sensitivity.R ------------------------------------------------------------
this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"), error = function(e) NA_character_)
SCRIPT_DIR <- if (!is.na(this_file)) dirname(this_file) else normalizePath(getwd(), winslash = "/")
source(file.path(SCRIPT_DIR, "00_project_setup.R"))

stop_if_missing(UK_FITS_RDS)

fits_obj <- readRDS(UK_FITS_RDS)
macro    <- fits_obj$macro
sim      <- fits_obj$sim
km       <- fits_obj$km
km_df    <- fits_obj$km_df
mix_mods <- fits_obj$mixture
best_mix <- fits_obj$best_mixture
t_grid <- 1:SIM_ADMIN_CENSOR_M

# =============================================================================
# Part 4: Macro sensitivity (shock +1 SD one variable at a time)
# =============================================================================
best_model <- mix_mods[[best_mix]]

base_profile <- dplyr::tibble(
  age_z        = 0,
  product_type = factor("term", levels = levels(sim$product_type)),
  cpih_z       = 0,
  infl_yoy_z   = 0,
  unemp_z      = 0,
  bank_z       = 0,
  gilt_z       = 0,
  gdp_yoy_z    = 0,
  wage_yoy_z   = 0,
  hpi_yoy_z    = 0
)

vars <- setdiff(names(base_profile), c("age_z", "product_type"))

get_curve_from_mixture <- function(model, profile_df, times) {
  pr <- predict(model, new_data = profile_df, interval = "credible", type = "survival", eval_time = times)
  pr_long <- pr %>% tidyr::unnest(cols = .pred)
  
  if (!(".eval_time" %in% names(pr_long)) && ("time" %in% names(pr_long))) pr_long <- dplyr::rename(pr_long, .eval_time = time)
  if (!(".pred_survival" %in% names(pr_long)) && ("estimate" %in% names(pr_long))) pr_long <- dplyr::rename(pr_long, .pred_survival = estimate)
  
  pr_long %>% dplyr::select(.eval_time, .pred_survival, dplyr::matches("lower|upper"))
}

base_curve <- get_curve_from_mixture(best_model, base_profile, t_grid)

shock_table <- purrr::map_dfr(vars, function(v) {
  shocked <- base_profile
  shocked[[v]] <- shocked[[v]] + SHOCK_SIZE_SD
  
  shock_curve <- get_curve_from_mixture(best_model, shocked, t_grid)
  
  base_at <- base_curve %>%
    dplyr::filter(.eval_time %in% EVAL_MONTHS) %>%
    dplyr::transmute(month = .eval_time, base = .pred_survival)
  
  shock_at <- shock_curve %>%
    dplyr::filter(.eval_time %in% EVAL_MONTHS) %>%
    dplyr::transmute(month = .eval_time, shock = .pred_survival)
  
  joined <- dplyr::left_join(base_at, shock_at, by = "month") %>%
    dplyr::mutate(delta = shock - base)
  
  med_base  <- median_time_from_surv(base_curve$.eval_time,  base_curve$.pred_survival)
  med_shock <- median_time_from_surv(shock_curve$.eval_time, shock_curve$.pred_survival)
  
  plot_df <- dplyr::bind_rows(
    base_curve  %>% dplyr::mutate(scenario = "Baseline"),
    shock_curve %>% dplyr::mutate(scenario = paste0("Shock +", SHOCK_SIZE_SD, " SD in ", v))
  )
  
  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .eval_time, y = .pred_survival, linetype = scenario)) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::labs(title = paste("Survival overlay:", v), x = "Months", y = "Predicted survival")
  
  save_plot(p, file.path(DIR_FIGS, paste0("uk_shock_overlay_", v, ".png")), w = 10, h = 5)
  
  wide <- joined %>%
    tidyr::pivot_wider(names_from = month, values_from = c(base, shock, delta),
                       names_glue = "{.value}_{month}m")
  
  dplyr::tibble(
    variable = v,
    median_base = med_base,
    median_shock = med_shock,
    median_delta = med_shock - med_base
  ) %>% dplyr::bind_cols(wide)
})

readr::write_csv(shock_table, file.path(DIR_TABLES, "uk_macro_shock_sensitivity.csv"))
cat("05_uk_analysis complete.\n",    "Shock table: ", file.path(DIR_TABLES, "uk_macro_shock_sensitivity.csv"), "\n",    sep = "")
