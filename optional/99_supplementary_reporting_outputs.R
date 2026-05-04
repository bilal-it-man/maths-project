# 10_uk_meeting_outputs.R ---------------------------------------------------
this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"), error = function(e) NA_character_)
SCRIPT_DIR <- if (!is.na(this_file)) dirname(this_file) else normalizePath(getwd(), winslash = "/")
source(file.path(SCRIPT_DIR, "00_setup_main.R"))

if (!requireNamespace("gt", quietly = TRUE)) install.packages("gt")
library(gt)

theme_meeting <- function() {
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 16),
      plot.subtitle = ggplot2::element_text(size = 11, colour = "grey25"),
      axis.title = ggplot2::element_text(face = "bold"),
      axis.text = ggplot2::element_text(colour = "black"),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(face = "bold"),
      strip.text = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(linewidth = 0.25),
      panel.grid.major.y = ggplot2::element_blank(),
      plot.caption = ggplot2::element_text(size = 9, colour = "grey35")
    )
}

pretty_var <- function(x) {
  dplyr::recode(
    x,
    cpih_z = "Cost of living (CPIH level)",
    infl_yoy_z = "Inflation (year-on-year)",
    unemp_z = "Unemployment rate",
    bank_z = "Bank Rate",
    gilt_z = "Gilt yield",
    gdp_yoy_z = "GDP growth (year-on-year)",
    wage_yoy_z = "Wage growth (year-on-year)",
    hpi_yoy_z = "House price growth (year-on-year)",
    age_z = "Policyholder age",
    .default = x
  )
}

pct_text <- function(x, acc = 0.1) {
  ifelse(is.na(x), NA_character_, scales::percent(x, accuracy = acc))
}

month_text <- function(x) {
  ifelse(is.na(x), NA_character_, paste0(round(x, 1), " months"))
}

save_gt_html <- function(gt_obj, filename) {
  gt::gtsave(gt_obj, file.path(DIR_TABLES, filename))
}

# -------------------------------------------------------------------------
# 1) Macro shock outputs
# -------------------------------------------------------------------------
shock_file <- file.path(DIR_TABLES, "uk_macro_shock_sensitivity.csv")

if (file.exists(shock_file)) {
  shock <- readr::read_csv(shock_file, show_col_types = FALSE)
  
  delta_cols <- grep("^delta_\\d+m$", names(shock), value = TRUE)
  base_cols  <- grep("^base_\\d+m$", names(shock), value = TRUE)
  shock_cols <- grep("^shock_\\d+m$", names(shock), value = TRUE)
  
  highlight_delta_col <- if ("delta_12m" %in% delta_cols) "delta_12m" else delta_cols[1]
  highlight_month <- readr::parse_number(highlight_delta_col)
  
  macro_plot_df <- shock %>%
    dplyr::transmute(
      variable = pretty_var(variable),
      delta = .data[[highlight_delta_col]],
      median_delta = median_delta
    ) %>%
    dplyr::arrange(delta)
  
  p_macro_12m <- ggplot2::ggplot(
    macro_plot_df,
    ggplot2::aes(x = delta, y = reorder(variable, delta))
  ) +
    ggplot2::geom_col(width = 0.65) +
    ggplot2::geom_text(
      ggplot2::aes(label = pct_text(delta, 0.1)),
      hjust = ifelse(macro_plot_df$delta >= 0, -0.15, 1.15),
      size = 3.6
    ) +
    ggplot2::scale_x_continuous(
      labels = scales::label_percent(accuracy = 1),
      expand = ggplot2::expansion(mult = c(0.15, 0.15))
    ) +
    ggplot2::labs(
      title = paste0("Effect of a +1 SD macro shock on predicted survival at ", highlight_month, " months"),
      subtitle = "Negative bars mean the shocked scenario lowers predicted survival and therefore increases lapse risk.",
      x = paste0("Change in predicted survival at ", highlight_month, " months"),
      y = NULL,
      caption = "Each shock changes one macro variable at a time while holding the baseline policy profile fixed."
    ) +
    theme_meeting()
  
  save_plot(
    p_macro_12m,
    file.path(DIR_FIGS, "meeting_macro_effect_at_12m.png"),
    w = 11,
    h = 6.5
  )
  
  p_macro_median <- ggplot2::ggplot(
    macro_plot_df,
    ggplot2::aes(x = median_delta, y = reorder(variable, median_delta))
  ) +
    ggplot2::geom_col(width = 0.65) +
    ggplot2::geom_text(
      ggplot2::aes(label = month_text(median_delta)),
      hjust = ifelse(macro_plot_df$median_delta >= 0, -0.15, 1.15),
      size = 3.6
    ) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0.15, 0.15))
    ) +
    ggplot2::labs(
      title = "Effect of a +1 SD macro shock on median survival time",
      subtitle = "Negative values mean the shocked scenario shortens the expected time a policy stays in force.",
      x = "Change in median survival time",
      y = NULL
    ) +
    theme_meeting()
  
  save_plot(
    p_macro_median,
    file.path(DIR_FIGS, "meeting_macro_median_survival_change.png"),
    w = 11,
    h = 6.5
  )
  
  shock_clean <- shock %>%
    dplyr::mutate(Variable = pretty_var(variable)) %>%
    dplyr::select(Variable, dplyr::everything(), -variable)
  
  shock_meeting <- shock_clean %>%
    dplyr::transmute(
      Variable,
      `Baseline median survival (months)` = round(median_base, 1),
      `Shocked median survival (months)` = round(median_shock, 1),
      `Change in median survival (months)` = round(median_delta, 1),
      `Change in predicted survival at 12 months` =
        if ("delta_12m" %in% names(shock_clean)) pct_text(delta_12m, 0.1) else NA_character_,
      `Change in predicted survival at 24 months` =
        if ("delta_24m" %in% names(shock_clean)) pct_text(delta_24m, 0.1) else NA_character_,
      `Change in predicted survival at 36 months` =
        if ("delta_36m" %in% names(shock_clean)) pct_text(delta_36m, 0.1) else NA_character_
    )
  
  readr::write_csv(shock_meeting, file.path(DIR_TABLES, "meeting_macro_shock_summary.csv"))
  
  gt_shock <- gt::gt(shock_meeting) %>%
    gt::tab_header(
      title = "Macro shock summary",
      subtitle = "One-at-a-time +1 SD shock relative to the baseline policy profile"
    ) %>%
    gt::opt_row_striping() %>%
    gt::cols_align(align = "center") %>%
    gt::tab_source_note(
      source_note = "Negative changes imply lower predicted survival and therefore higher lapse risk."
    )
  
  save_gt_html(gt_shock, "meeting_macro_shock_summary.html")
}

# -------------------------------------------------------------------------
# 2) Risk score outputs
# -------------------------------------------------------------------------
risk_file <- file.path(DIR_TABLES, "uk_risk_score_deciles.csv")

if (file.exists(risk_file)) {
  risk <- readr::read_csv(risk_file, show_col_types = FALSE) %>%
    dplyr::arrange(risk_decile)
  
  p_risk <- ggplot2::ggplot(risk, ggplot2::aes(x = risk_decile)) +
    ggplot2::geom_line(
      ggplot2::aes(y = avg_pred_lapse_risk_12m, colour = "Average predicted 12-month lapse risk"),
      linewidth = 1.1
    ) +
    ggplot2::geom_point(
      ggplot2::aes(y = avg_pred_lapse_risk_12m, colour = "Average predicted 12-month lapse risk"),
      size = 2.4
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = observed_lapse_rate, colour = "Observed lapse rate"),
      linewidth = 1.1
    ) +
    ggplot2::geom_point(
      ggplot2::aes(y = observed_lapse_rate, colour = "Observed lapse rate"),
      size = 2.4
    ) +
    ggplot2::scale_x_continuous(breaks = risk$risk_decile) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
    ggplot2::labs(
      title = "How the model ranks lapse risk across deciles",
      subtitle = "Decile 1 contains the policies with the highest predicted 12-month lapse risk. The key check is whether observed lapse broadly follows the same ranking.",
      x = "Risk decile (1 = highest predicted risk)",
      y = "Probability / rate",
      colour = NULL,
      caption = "Predicted risk is model-based. Observed lapse rate is the realised lapse share inside each decile."
    ) +
    theme_meeting()
  
  save_plot(
    p_risk,
    file.path(DIR_FIGS, "meeting_risk_score_deciles.png"),
    w = 11,
    h = 6.5
  )
  
  risk_meeting <- risk %>%
    dplyr::transmute(
      `Risk decile (1 = highest predicted risk)` = risk_decile,
      Policies = n,
      `Average predicted 12-month lapse risk` = pct_text(avg_pred_lapse_risk_12m, 0.1),
      `Observed lapse rate` = pct_text(observed_lapse_rate, 0.1),
      `Mean tenure (months)` = round(mean_tenure, 1),
      `Share whole of life` = pct_text(share_whole_of_life, 0.1)
    )
  
  readr::write_csv(risk_meeting, file.path(DIR_TABLES, "meeting_risk_score_summary.csv"))
  
  gt_risk <- gt::gt(risk_meeting) %>%
    gt::tab_header(
      title = "Risk score decile summary",
      subtitle = "Higher-ranked deciles should carry higher modelled lapse risk"
    ) %>%
    gt::opt_row_striping() %>%
    gt::cols_align(align = "center") %>%
    gt::tab_source_note(
      source_note = "Decile 1 is the highest-risk group according to the model's 12-month lapse prediction."
    )
  
  save_gt_html(gt_risk, "meeting_risk_score_summary.html")
}

# -------------------------------------------------------------------------
# 3) Retention outputs
# -------------------------------------------------------------------------
retention_file <- file.path(DIR_TABLES, "uk_retention_strategy_comparison.csv")

if (file.exists(retention_file)) {
  retention <- readr::read_csv(retention_file, show_col_types = FALSE) %>%
    dplyr::mutate(
      scenario = factor(scenario, levels = c("Baseline", "Mild_stress", "Severe_stress")),
      strategy = dplyr::recode(
        strategy,
        No_targeting = "No targeting",
        Target_top_10pct = "Target top 10%",
        Target_top_20pct = "Target top 20%"
      ),
      pct_lapses_averted = lapses_averted / expected_lapses_before
    )
  
  dodge <- ggplot2::position_dodge(width = 0.75)
  
  p_retention <- ggplot2::ggplot(
    retention,
    ggplot2::aes(x = strategy, y = lapses_averted, fill = scenario)
  ) +
    ggplot2::geom_col(position = dodge, width = 0.65) +
    ggplot2::geom_text(
      ggplot2::aes(label = round(lapses_averted, 1)),
      position = dodge,
      vjust = -0.25,
      size = 3.4
    ) +
    ggplot2::labs(
      title = "Expected 12-month lapses averted by targeted retention",
      subtitle = "More targeted intervention should avert more expected lapses, especially under stressed macro conditions.",
      x = NULL,
      y = "Expected lapses averted",
      fill = "Macro scenario",
      caption = "Assumes a 15% relative reduction in lapse risk for targeted policies."
    ) +
    theme_meeting() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 15, hjust = 1))
  
  save_plot(
    p_retention,
    file.path(DIR_FIGS, "meeting_retention_strategy_comparison.png"),
    w = 11,
    h = 6.5
  )
  
  retention_meeting <- retention %>%
    dplyr::transmute(
      Scenario = gsub("_", " ", scenario),
      Strategy = strategy,
      `Policies targeted` = policies_targeted,
      `Expected lapses before action` = round(expected_lapses_before, 1),
      `Expected lapses after action` = round(expected_lapses_after, 1),
      `Lapses averted` = round(lapses_averted, 1),
      `% of expected lapses averted` = pct_text(pct_lapses_averted, 0.1)
    )
  
  readr::write_csv(retention_meeting, file.path(DIR_TABLES, "meeting_retention_summary.csv"))
  
  gt_retention <- gt::gt(retention_meeting) %>%
    gt::tab_header(
      title = "Retention strategy comparison",
      subtitle = "Expected 12-month outcomes under baseline and stress scenarios"
    ) %>%
    gt::opt_row_striping() %>%
    gt::cols_align(align = "center") %>%
    gt::tab_source_note(
      source_note = "Targeting rules are applied to the model's predicted 12-month lapse risk."
    )
  
  save_gt_html(gt_retention, "meeting_retention_summary.html")
}

# -------------------------------------------------------------------------
# 4) Optional profile recovery outputs
# -------------------------------------------------------------------------
profile_file <- file.path(DIR_TABLES, "uk_profile_recovery.csv")

if (file.exists(profile_file)) {
  profile_recovery <- readr::read_csv(profile_file, show_col_types = FALSE)
  
  p_profile <- ggplot2::ggplot(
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
    ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
    ggplot2::labs(
      title = "How closely the fitted model recovers the simulated profiles",
      subtitle = "Smaller gaps between the two series indicate better recovery of the known simulation structure.",
      x = "Month",
      y = "Survival probability",
      colour = NULL
    ) +
    theme_meeting()
  
  save_plot(
    p_profile,
    file.path(DIR_FIGS, "meeting_profile_recovery.png"),
    w = 11,
    h = 6.5
  )
}

cat("10_uk_meeting_outputs.R complete.\n")
cat("Created meeting-ready figures and HTML tables in your figures/ and tables/ folders.\n")
