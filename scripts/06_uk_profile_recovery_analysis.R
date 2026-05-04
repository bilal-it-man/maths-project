# 06_uk_profile_recovery_check.R ------------------------------------------------------------
this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"), error = function(e) NA_character_)
SCRIPT_DIR <- if (!is.na(this_file)) dirname(this_file) else normalizePath(getwd(), winslash = "/")
source(file.path(SCRIPT_DIR, "00_project_setup.R"))

stop_if_missing(UK_FITS_RDS)

fits_obj <- readRDS(UK_FITS_RDS)
sim      <- fits_obj$sim
mix_mods <- fits_obj$mixture
best_mix <- fits_obj$best_mixture
best_model <- mix_mods[[best_mix]]
t_grid <- c(6, 12, 18, 24)

# restore true DGP objects from original portfolio construction design
pi_k <- c(0.65, 0.35)
mu_k <- c(log(14), log(55))
sigma_k <- c(0.55, 0.60)
B <- rbind(
  c(+0.10, +0.20, -0.12, -0.14, -0.12, -0.12, -0.08, +0.08, +0.06, +0.05),
  c(+0.06, +0.14, -0.08, -0.10, -0.08, -0.08, -0.05, +0.05, +0.04, +0.03)
)

surv_lognorm <- function(t, mu, sigma) {
  1 - stats::pnorm((log(pmax(t, 1e-8)) - mu) / sigma)
}

true_mix_surv <- function(times, xvec, product_type) {
  wol <- ifelse(product_type == "whole_of_life", 1, 0)
  x_full <- c(xvec["age_z"], wol, xvec["cpih_z"], xvec["infl_yoy_z"], xvec["unemp_z"],
              xvec["bank_z"], xvec["gilt_z"], xvec["gdp_yoy_z"], xvec["wage_yoy_z"], xvec["hpi_yoy_z"])
  
  eta1 <- sum(B[1, ] * x_full)
  eta2 <- sum(B[2, ] * x_full)
  
  mu1 <- mu_k[1] + eta1
  mu2 <- mu_k[2] + eta2
  
  pi_k[1] * surv_lognorm(times, mu1, sigma_k[1]) +
    pi_k[2] * surv_lognorm(times, mu2, sigma_k[2])
}

predict_survival_long <- function(model, new_data, times) {
  pr <- predict(
    model,
    new_data = new_data,
    interval = "credible",
    type = "survival",
    eval_time = times
  )
  
  pr_long <- pr %>% tidyr::unnest(cols = .pred)
  
  if (!(".eval_time" %in% names(pr_long)) && ("time" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .eval_time = time)
  }
  if (!(".pred_survival" %in% names(pr_long)) && ("estimate" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .pred_survival = estimate)
  }
  
  pr_long %>%
    dplyr::select(.eval_time, .pred_survival)
}

profiles <- tibble::tribble(
  ~profile, ~age_z, ~product_type,      ~cpih_z, ~infl_yoy_z, ~unemp_z, ~bank_z, ~gilt_z, ~gdp_yoy_z, ~wage_yoy_z, ~hpi_yoy_z,
  "Low-risk term",   -0.5,  "term",          -0.5,       -0.5,     -0.5,    -0.5,    -0.5,        0.5,         0.5,       0.5,
  "Baseline term",    0.0,  "term",           0.0,        0.0,      0.0,     0.0,     0.0,        0.0,         0.0,       0.0,
  "Stress term",      0.0,  "term",           1.0,        1.0,      1.0,     1.0,     1.0,       -1.0,        -1.0,      -1.0,
  "Baseline WOL",     0.0,  "whole_of_life",  0.0,        0.0,      0.0,     0.0,     0.0,        0.0,         0.0,       0.0
) %>%
  dplyr::mutate(product_type = factor(product_type, levels = levels(sim$product_type)))

profile_recovery <- purrr::map_dfr(seq_len(nrow(profiles)), function(i) {
  prof <- profiles[i, ]
  
  xvec <- c(
    age_z = prof$age_z[[1]],
    cpih_z = prof$cpih_z[[1]],
    infl_yoy_z = prof$infl_yoy_z[[1]],
    unemp_z = prof$unemp_z[[1]],
    bank_z = prof$bank_z[[1]],
    gilt_z = prof$gilt_z[[1]],
    gdp_yoy_z = prof$gdp_yoy_z[[1]],
    wage_yoy_z = prof$wage_yoy_z[[1]],
    hpi_yoy_z = prof$hpi_yoy_z[[1]]
  )
  
  true_surv <- true_mix_surv(t_grid, xvec, as.character(prof$product_type[[1]]))
  
  fitted_surv <- predict_survival_long(
    best_model,
    prof %>% dplyr::select(-profile),
    t_grid
  )
  
  tibble::tibble(
    profile = prof$profile[[1]],
    .eval_time = t_grid,
    true_survival = true_surv,
    fitted_survival = fitted_surv$.pred_survival
  )
})

readr::write_csv(profile_recovery, file.path(DIR_TABLES, "uk_profile_recovery.csv"))

p_profile_recovery <- ggplot2::ggplot(
  profile_recovery,
  ggplot2::aes(x = .eval_time, group = profile)
) +
  ggplot2::geom_line(
    ggplot2::aes(y = true_survival, colour = "True survival"),
    linewidth = 0.9
  ) +
  ggplot2::geom_point(
    ggplot2::aes(y = true_survival, colour = "True survival"),
    size = 2
  ) +
  ggplot2::geom_line(
    ggplot2::aes(y = fitted_survival, colour = "Fitted survival"),
    linewidth = 0.9,
    linetype = 2
  ) +
  ggplot2::geom_point(
    ggplot2::aes(y = fitted_survival, colour = "Fitted survival"),
    size = 2,
    shape = 17
  ) +
  ggplot2::facet_wrap(~profile) +
  ggplot2::labs(
    title = "Profile recovery at selected horizons",
    x = "Months",
    y = "Survival probability",
    colour = NULL
  ) +
  ggplot2::theme(legend.position = "bottom")

save_plot(
  p_profile_recovery,
  file.path(DIR_FIGS, "uk_profile_recovery.png"),
  w = 11,
  h = 6.5
)

cat("07_uk_profile_recovery.R complete.\n")
cat("Saved:\n")
cat(file.path(DIR_TABLES, "uk_profile_recovery.csv"), "\n")
cat(file.path(DIR_FIGS, "uk_profile_recovery.png"), "\n")
