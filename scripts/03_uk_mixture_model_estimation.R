# 03_fit_uk_bayesian_mixture_model.R ------------------------------------------------------------
this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"), error = function(e) NA_character_)
SCRIPT_DIR <- if (!is.na(this_file)) dirname(this_file) else normalizePath(getwd(), winslash = "/")
source(file.path(SCRIPT_DIR, "00_project_setup.R"))

stop_if_missing(MACRO_RDS)
stop_if_missing(SIM_RDS)

macro <- readRDS(MACRO_RDS)
sim   <- readRDS(SIM_RDS)

form <- survival::Surv(tenure, status) ~ age_z + product_type + cpih_z + infl_yoy_z + unemp_z + bank_z + gilt_z + gdp_yoy_z + wage_yoy_z + hpi_yoy_z

km <- survival::survfit(survival::Surv(tenure, status) ~ 1, data = sim)
km_df <- dplyr::tibble(time = c(0, km$time), estimate = c(1, km$surv))

Ks <- 2
mix_mods <- purrr::map(Ks, ~{
  set.seed(9000 + .x)
  lnmixsurv::survival_ln_mixture(
    form, data = sim,
    intercept = TRUE,
    iter = MCMC_ITER, warmup = MCMC_WARMUP, thin = MCMC_THIN, chains = MCMC_CHAINS,
    mixture_components = .x,
    cores = MCMC_CHAINS
  )
})
names(mix_mods) <- paste0("BMLN", Ks)

best_mix <- "BMLN2"

saveRDS(list(
  macro = macro,
  sim = sim,
  km = km,
  km_df = km_df,
  baseline = NULL,
  mixture = mix_mods,
  rmse_table = tibble::tibble(model = best_mix, rmse = NA_real_),
  best_mixture = best_mix
), UK_FITS_RDS)

cat("04_uk_fit complete.\n",
    "Fits: ", UK_FITS_RDS, "\n",
    "Best mixture: ", best_mix, "\n",
    sep = "")
