# 07_uk_policy_risk_deciles.R ------------------------------------------------------------
this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"), error = function(e) NA_character_)
SCRIPT_DIR <- if (!is.na(this_file)) dirname(this_file) else normalizePath(getwd(), winslash = "/")
source(file.path(SCRIPT_DIR, "00_project_setup.R"))

stop_if_missing(UK_FITS_RDS)

fits_obj <- readRDS(UK_FITS_RDS)
sim      <- fits_obj$sim
mix_mods <- fits_obj$mixture
best_mix <- fits_obj$best_mixture
best_model <- mix_mods[[best_mix]]

RISK_HORIZON_M <- 12

risk_policy_file <- file.path(DIR_TABLES, "uk_risk_score_policy_level.csv")
risk_decile_file <- file.path(DIR_TABLES, "uk_risk_score_deciles.csv")

predict_survival_point <- function(model, new_data, times) {
  pr <- predict(
    model,
    new_data  = new_data,
    type      = "survival",
    eval_time = times
  )

  pr_long <- pr %>%
    tidyr::unnest(cols = .pred)

  if (!('.eval_time' %in% names(pr_long)) && ('time' %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .eval_time = time)
  }
  if (!('.pred_survival' %in% names(pr_long)) && ('estimate' %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .pred_survival = estimate)
  }

  pr_long %>%
    dplyr::select(.eval_time, .pred_survival)
}

if (file.exists(risk_policy_file)) {
  existing <- readr::read_csv(risk_policy_file, show_col_types = FALSE)
  done_ids <- existing$policy_id
  cat(sprintf('Resuming from existing file. Already completed %s policies\n', length(done_ids)))
} else {
  existing <- tibble::tibble()
  done_ids <- numeric(0)
  cat('Starting new risk-score run\n')
}

todo <- sim %>%
  dplyr::filter(!(policy_id %in% done_ids))

cat(sprintf('Policies remaining: %s\n', nrow(todo)))

for (i in seq_len(nrow(todo))) {
  row_i <- todo[i, ] %>%
    dplyr::transmute(
      policy_id,
      age_z,
      product_type,
      cpih_z,
      infl_yoy_z,
      unemp_z,
      bank_z,
      gilt_z,
      gdp_yoy_z,
      wage_yoy_z,
      hpi_yoy_z
    )

  cat(sprintf('Running policy %s (%s of %s remaining)\n', row_i$policy_id[[1]], i, nrow(todo)))

  pr_i <- predict_survival_point(best_model, row_i %>% dplyr::select(-policy_id), RISK_HORIZON_M) %>%
    dplyr::filter(.eval_time == RISK_HORIZON_M) %>%
    dplyr::transmute(
      policy_id = row_i$policy_id[[1]],
      surv_12m = .pred_survival,
      lapse_risk_12m = 1 - .pred_survival
    )

  pr_i <- pr_i %>%
    dplyr::left_join(
      sim %>% dplyr::select(policy_id, group_true, age, age_z, product_type, status, tenure),
      by = 'policy_id'
    )

  if (file.exists(risk_policy_file)) {
    readr::write_csv(pr_i, risk_policy_file, append = TRUE)
  } else {
    readr::write_csv(pr_i, risk_policy_file)
  }
}

risk_scores <- readr::read_csv(risk_policy_file, show_col_types = FALSE) %>%
  dplyr::arrange(dplyr::desc(lapse_risk_12m)) %>%
  dplyr::mutate(risk_rank = dplyr::row_number()) %>%
  dplyr::mutate(risk_decile = dplyr::ntile(risk_rank, 10))

readr::write_csv(risk_scores, risk_policy_file)

risk_deciles <- risk_scores %>%
  dplyr::group_by(risk_decile) %>%
  dplyr::summarise(
    n = dplyr::n(),
    avg_pred_lapse_risk_12m = mean(lapse_risk_12m, na.rm = TRUE),
    observed_lapse_rate = mean(status, na.rm = TRUE),
    mean_tenure = mean(tenure, na.rm = TRUE),
    share_whole_of_life = mean(product_type == 'whole_of_life', na.rm = TRUE),
    .groups = 'drop'
  )

readr::write_csv(risk_deciles, risk_decile_file)

p_risk_deciles <- ggplot2::ggplot(
  risk_deciles,
  ggplot2::aes(x = risk_decile)
) +
  ggplot2::geom_line(
    ggplot2::aes(y = avg_pred_lapse_risk_12m, colour = 'Predicted 12m lapse risk'),
    linewidth = 0.9
  ) +
  ggplot2::geom_point(
    ggplot2::aes(y = avg_pred_lapse_risk_12m, colour = 'Predicted 12m lapse risk'),
    size = 1.8
  ) +
  ggplot2::geom_line(
    ggplot2::aes(y = observed_lapse_rate, colour = 'Observed lapse rate'),
    linewidth = 0.9
  ) +
  ggplot2::geom_point(
    ggplot2::aes(y = observed_lapse_rate, colour = 'Observed lapse rate'),
    size = 1.8
  ) +
  ggplot2::labs(
    title = 'Risk-score deciles: predicted vs observed lapse',
    x = 'Risk decile (1 = highest predicted risk)',
    y = 'Rate',
    colour = NULL
  ) +
  ggplot2::theme(legend.position = 'bottom')

save_plot(p_risk_deciles, file.path(DIR_FIGS, 'uk_risk_score_deciles.png'), w = 11, h = 6)

cat('08_uk_risk_scores.R complete.\n')
cat(sprintf('Saved: %s\n', risk_policy_file))
cat(sprintf('Saved: %s\n', risk_decile_file))
