# 01_telco_benchmark_survival_models.R ------------------------------------------------------------
this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"), error = function(e) NA_character_)
SCRIPT_DIR <- if (!is.na(this_file)) dirname(this_file) else normalizePath(getwd(), winslash = "/")
source(file.path(SCRIPT_DIR, "00_project_setup.R"))

# --- telco data ------------------------------------------------------------
if (!file.exists(TELCO_PATH)) {
  download.file(TELCO_URL, TELCO_PATH, mode = "wb", quiet = TRUE)
}

telco <- readr::read_csv(TELCO_PATH, show_col_types = FALSE)

df <- telco %>%
  dplyr::filter(tenure > 0) %>%
  dplyr::mutate(status = ifelse(Churn == "Yes", 1L, 0L))

# Lobo-style grouped covariates
df2 <- df %>%
  dplyr::mutate(
    PaymentMethod = as.character(PaymentMethod),
    PaymentMethod = dplyr::case_when(
      PaymentMethod %in% c("Bank transfer (automatic)", "Credit card (automatic)", "Mailed check") ~ "others",
      TRUE ~ PaymentMethod
    ),
    InternetService = as.character(InternetService),
    InternetService = dplyr::case_when(
      InternetService %in% c("DSL", "No") ~ "others",
      TRUE ~ InternetService
    ),
    Contract = as.character(Contract),
    Contract = dplyr::case_when(
      Contract %in% c("One year","Two year") ~ "One year +",
      TRUE ~ Contract
    )
  )

# ---- Benchmark A: unconditional -------------------------------------------
km <- survival::survfit(survival::Surv(tenure, status) ~ 1, data = df)
km_df <- dplyr::tibble(time = c(0, km$time), estimate = c(1, km$surv))
t_grid <- 1:75
km_grid <- km_on_grid(km_df, t_grid)

# Baseline parametric models (flexsurv)
fit_exp   <- flexsurv::flexsurvreg(survival::Surv(tenure, status) ~ 1, data = df, dist = "exp")
fit_weib  <- flexsurv::flexsurvreg(survival::Surv(tenure, status) ~ 1, data = df, dist = "weibull")
fit_lnorm <- flexsurv::flexsurvreg(survival::Surv(tenure, status) ~ 1, data = df, dist = "lnorm")

pred_exp   <- predict_flexsurv_surv_long(fit_exp,   times = t_grid, model_name = "Exponential")
pred_weib  <- predict_flexsurv_surv_long(fit_weib,  times = t_grid, model_name = "Weibull")
pred_lnorm <- predict_flexsurv_surv_long(fit_lnorm, times = t_grid, model_name = "Lognormal")

# Mixture fits K=2..6
Ks <- 2:6
mix0 <- purrr::map(Ks, ~{
  set.seed(536792 + .x)
  lnmixsurv::survival_ln_mixture(
    survival::Surv(tenure, status) ~ NULL,
    data = df,
    intercept = TRUE,
    iter = MCMC_ITER, warmup = MCMC_WARMUP, thin = MCMC_THIN, chains = MCMC_CHAINS,
    mixture_components = .x
  )
})
names(mix0) <- paste0("BMLN", Ks)

pred_mix0 <- purrr::imap_dfr(mix0, ~{
  pr <- predict(.x, new_data = data.frame(dummy = NA),
                type = "survival", eval_time = t_grid, interval = "credible")
  pred_to_long(pr, .y) %>% dplyr::mutate(id = "overall")
})

base_long <- dplyr::bind_rows(pred_exp, pred_weib, pred_lnorm) %>% dplyr::select(.eval_time, .pred_survival, model)
all_long  <- dplyr::bind_rows(base_long, pred_mix0) %>% dplyr::select(.eval_time, .pred_survival, model)

rmse_table <- all_long %>%
  dplyr::left_join(km_grid, by = ".eval_time") %>%
  dplyr::group_by(model) %>%
  dplyr::summarise(rmse = rmse(.pred_survival - km_surv), .groups = "drop") %>%
  dplyr::arrange(rmse)

readr::write_csv(rmse_table, file.path(DIR_TABLES, "telco_rmse_vs_km.csv"))

p0 <- ggplot2::ggplot(all_long, ggplot2::aes(x = .eval_time, y = .pred_survival, colour = model)) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::geom_step(data = km_df %>% dplyr::filter(time <= max(t_grid)),
                     ggplot2::aes(x = time, y = estimate),
                     inherit.aes = FALSE, linewidth = 0.9, alpha = 0.8) +
  ggplot2::labs(title = "Telco benchmark: KM vs baseline parametrics vs log-normal mixtures",
                x = "Months", y = "Survival") +
  ggplot2::theme(legend.position = "bottom")

save_plot(p0, file.path(DIR_FIGS, "telco_survival_all_models.png"), w = 11, h = 6)

# ---- Benchmark B: profile-risk demo --------------------------------------
form_cov <- survival::Surv(tenure, status) ~ PaymentMethod + Contract + InternetService

new_data <- df2 %>%
  dplyr::distinct(PaymentMethod, Contract, InternetService) %>%
  tidyr::unite("id", PaymentMethod, Contract, InternetService, sep = ", ", remove = FALSE)

fit_weib_cov  <- flexsurv::flexsurvreg(form_cov, data = df2, dist = "weibull")
fit_lnorm_cov <- flexsurv::flexsurvreg(form_cov, data = df2, dist = "lnorm")

pred_weib_cov  <- predict_flexsurv_surv_long(fit_weib_cov,  times = t_grid,
                                             newdata = new_data, id_vec = new_data$id, model_name = "Weibull")
pred_lnorm_cov <- predict_flexsurv_surv_long(fit_lnorm_cov, times = t_grid,
                                             newdata = new_data, id_vec = new_data$id, model_name = "Lognormal")

mix_cov <- list(
  BMLN4 = lnmixsurv::survival_ln_mixture(form_cov, data = df2, intercept = TRUE,
                                         iter = MCMC_ITER, warmup = MCMC_WARMUP, thin = MCMC_THIN,
                                         chains = MCMC_CHAINS, mixture_components = 4),
  BMLN5 = lnmixsurv::survival_ln_mixture(form_cov, data = df2, intercept = TRUE,
                                         iter = MCMC_ITER, warmup = MCMC_WARMUP, thin = MCMC_THIN,
                                         chains = MCMC_CHAINS, mixture_components = 5)
)

pred_mix_cov <- purrr::imap_dfr(mix_cov, ~{
  pr <- predict(.x, new_data = new_data, type = "survival", eval_time = t_grid, interval = "credible")
  pred_to_long(pr, .y)
})

cov_long <- dplyr::bind_rows(pred_weib_cov, pred_lnorm_cov, pred_mix_cov)

desired <- c(
  "Electronic check, Month-to-month, others",
  "Electronic check, Month-to-month, Fiber optic"
)
scenario_ids <- intersect(desired, unique(cov_long$id))
if (length(scenario_ids) < 2) scenario_ids <- head(unique(cov_long$id), 2)

p1 <- cov_long %>%
  dplyr::filter(id %in% scenario_ids) %>%
  ggplot2::ggplot(ggplot2::aes(x = .eval_time, y = .pred_survival, colour = model)) +
  ggplot2::geom_line() +
  ggplot2::facet_wrap(~id, ncol = 1) +
  ggplot2::labs(title = "Telco profile-risk demo (two scenarios)",
                x = "Months", y = "Survival") +
  ggplot2::theme(legend.position = "bottom")

save_plot(p1, file.path(DIR_FIGS, "telco_profile_risk_two_scenarios.png"), w = 11, h = 7)

saveRDS(list(
  df = df, df2 = df2,
  km = km, km_df = km_df,
  baseline = list(exp = fit_exp, weibull = fit_weib, lnorm = fit_lnorm),
  mixture = mix0,
  rmse_table = rmse_table,
  baseline_cov = list(weibull = fit_weib_cov, lnorm = fit_lnorm_cov),
  mixture_cov = mix_cov
), TELCO_FITS_RDS)

cat("Benchmark complete.\n",
    "Figure:", file.path(DIR_FIGS, "telco_survival_all_models.png"), "\n",
    "Table :", file.path(DIR_TABLES, "telco_rmse_vs_km.csv"), "\n")
