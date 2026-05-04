# 08_uk_macro_scenarios_and_retention.R ------------------------------------------------------------
this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"), error = function(e) NA_character_)
SCRIPT_DIR <- if (!is.na(this_file)) dirname(this_file) else normalizePath(getwd(), winslash = "/")
source(file.path(SCRIPT_DIR, "00_project_setup.R"))

stop_if_missing(UK_FITS_RDS)

fits_obj <- readRDS(UK_FITS_RDS)
sim      <- fits_obj$sim
mix_mods <- fits_obj$mixture
best_mix <- fits_obj$best_mixture
best_model <- mix_mods[[best_mix]]
t_grid <- 1:SIM_ADMIN_CENSOR_M

RISK_HORIZON_M <- 12
RETENTION_REL_REDUCTION <- 0.15

retention_table_file <- file.path(DIR_TABLES, "uk_retention_strategy_comparison.csv")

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

apply_retention_strategy <- function(risk_vec, target_share, rel_reduction) {
  n <- length(risk_vec)
  n_target <- floor(target_share * n)
  targeted <- rep(FALSE, n)

  if (n_target > 0) {
    targeted[order(risk_vec, decreasing = TRUE)[seq_len(n_target)]] <- TRUE
  }

  adjusted <- risk_vec * ifelse(targeted, 1 - rel_reduction, 1)

  tibble::tibble(
    target_share = target_share,
    policies_targeted = sum(targeted),
    expected_lapses_before = sum(risk_vec, na.rm = TRUE),
    expected_lapses_after = sum(adjusted, na.rm = TRUE),
    lapses_averted = sum(risk_vec - adjusted, na.rm = TRUE)
  )
}

scenario_profiles <- tibble::tribble(
  ~scenario,         ~age_z, ~product_type, ~cpih_z, ~infl_yoy_z, ~unemp_z, ~bank_z, ~gilt_z, ~gdp_yoy_z, ~wage_yoy_z, ~hpi_yoy_z,
  'Baseline',             0, 'term',              0,          0,        0,       0,      0,          0,           0,         0,
  'Mild_stress',          0, 'term',            0.5,        0.5,      0.5,     0.5,    0.5,       -0.5,        -0.5,      -0.5,
  'Severe_stress',        0, 'term',            1.0,        1.0,      1.0,     1.0,    1.0,       -1.0,        -1.0,      -1.0
) %>%
  dplyr::mutate(product_type = factor(product_type, levels = levels(sim$product_type)))

# small-profile scenario curves only: should be safe
scenario_curves <- purrr::map_dfr(seq_len(nrow(scenario_profiles)), function(i) {
  prof <- scenario_profiles[i, ]

  pr_i <- predict_survival_point(
    best_model,
    prof %>% dplyr::select(age_z, product_type, cpih_z, infl_yoy_z, unemp_z, bank_z, gilt_z, gdp_yoy_z, wage_yoy_z, hpi_yoy_z),
    t_grid
  )

  pr_i %>%
    dplyr::transmute(
      scenario = prof$scenario[[1]],
      .eval_time,
      .pred_survival
    )
})

p_scenarios <- ggplot2::ggplot(
  scenario_curves,
  ggplot2::aes(x = .eval_time, y = .pred_survival, colour = scenario)
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::labs(
    title = 'Predicted survival under joint macro scenarios',
    x = 'Months',
    y = 'Predicted survival'
  ) +
  ggplot2::theme(legend.position = 'bottom')

save_plot(p_scenarios, file.path(DIR_FIGS, 'uk_macro_scenario_survival.png'), w = 11, h = 6)

for (s in seq_len(nrow(scenario_profiles))) {
  sc <- scenario_profiles[s, ]
  sc_name <- sc$scenario[[1]]
  sc_slug <- gsub('[^A-Za-z0-9]+', '_', sc_name)
  scenario_policy_file <- file.path(DIR_TABLES, paste0('uk_retention_policy_level_', sc_slug, '.csv'))

  if (file.exists(scenario_policy_file)) {
    existing <- readr::read_csv(scenario_policy_file, show_col_types = FALSE)
    done_ids <- existing$policy_id
    cat(sprintf('Resuming scenario %s. Already completed %s policies\n', sc_name, length(done_ids)))
  } else {
    existing <- tibble::tibble()
    done_ids <- numeric(0)
    cat(sprintf('Starting scenario %s from scratch\n', sc_name))
  }

  todo <- sim %>%
    dplyr::filter(!(policy_id %in% done_ids))

  cat(sprintf('Scenario %s policies remaining: %s\n', sc_name, nrow(todo)))

  for (i in seq_len(nrow(todo))) {
    row_i <- todo[i, ] %>%
      dplyr::transmute(
        policy_id,
        age_z = age_z,
        product_type = product_type,
        cpih_z = sc$cpih_z[[1]],
        infl_yoy_z = sc$infl_yoy_z[[1]],
        unemp_z = sc$unemp_z[[1]],
        bank_z = sc$bank_z[[1]],
        gilt_z = sc$gilt_z[[1]],
        gdp_yoy_z = sc$gdp_yoy_z[[1]],
        wage_yoy_z = sc$wage_yoy_z[[1]],
        hpi_yoy_z = sc$hpi_yoy_z[[1]]
      )

    cat(sprintf('Scenario %s : running policy %s (%s of %s remaining)\n', sc_name, row_i$policy_id[[1]], i, nrow(todo)))

    pr_i <- predict_survival_point(best_model, row_i %>% dplyr::select(-policy_id), RISK_HORIZON_M) %>%
      dplyr::filter(.eval_time == RISK_HORIZON_M) %>%
      dplyr::transmute(
        policy_id = row_i$policy_id[[1]],
        lapse_risk_12m = 1 - .pred_survival
      )

    if (file.exists(scenario_policy_file)) {
      readr::write_csv(pr_i, scenario_policy_file, append = TRUE)
    } else {
      readr::write_csv(pr_i, scenario_policy_file)
    }
  }

  cat(sprintf('Scenario %s complete\n', sc_name))
}

retention_table <- purrr::map_dfr(seq_len(nrow(scenario_profiles)), function(i) {
  sc <- scenario_profiles[i, ]
  sc_name <- sc$scenario[[1]]
  sc_slug <- gsub('[^A-Za-z0-9]+', '_', sc_name)
  scenario_policy_file <- file.path(DIR_TABLES, paste0('uk_retention_policy_level_', sc_slug, '.csv'))

  scenario_risk <- readr::read_csv(scenario_policy_file, show_col_types = FALSE)

  dplyr::bind_rows(
    apply_retention_strategy(scenario_risk$lapse_risk_12m, 0.00, RETENTION_REL_REDUCTION) %>% dplyr::mutate(strategy = 'No_targeting'),
    apply_retention_strategy(scenario_risk$lapse_risk_12m, 0.10, RETENTION_REL_REDUCTION) %>% dplyr::mutate(strategy = 'Target_top_10pct'),
    apply_retention_strategy(scenario_risk$lapse_risk_12m, 0.20, RETENTION_REL_REDUCTION) %>% dplyr::mutate(strategy = 'Target_top_20pct')
  ) %>%
    dplyr::mutate(
      scenario = sc_name,
      rel_reduction_assumed = RETENTION_REL_REDUCTION,
      .before = 1
    )
})

readr::write_csv(retention_table, retention_table_file)

p_retention <- ggplot2::ggplot(
  retention_table,
  ggplot2::aes(x = strategy, y = lapses_averted, fill = scenario)
) +
  ggplot2::geom_col(position = 'dodge') +
  ggplot2::labs(
    title = 'Expected 12m lapses averted under simple retention strategies',
    x = NULL,
    y = 'Expected lapses averted'
  ) +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 20, hjust = 1))

save_plot(p_retention, file.path(DIR_FIGS, 'uk_retention_strategy_comparison.png'), w = 11, h = 6)

cat('09_uk_retention_strategy.R complete.\n')
cat(sprintf('Saved: %s\n', retention_table_file))
