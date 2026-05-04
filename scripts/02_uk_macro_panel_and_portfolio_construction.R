# 02_uk_macro_panel_and_portfolio_construction.R ------------------------------------------------------------
# UK extension pipeline (macro -> simulate -> fit -> shock sensitivity)

this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"), error = function(e) NA_character_)
SCRIPT_DIR <- if (!is.na(this_file)) dirname(this_file) else normalizePath(getwd(), winslash = "/")
source(file.path(SCRIPT_DIR, "00_project_setup.R"))

# ---- check required macro files ------------------------------------------
invisible(lapply(FILES_MACRO, stop_if_missing))

# =============================================================================
# Part 1: Build UK macro panel (monthly; 2000 onwards; YoY transforms + z-scores)
# =============================================================================
bank <- read_boe_bank_rate(FILES_MACRO$bank_rate)

cost_of_living <- read_ons_timeseries_csv(FILES_MACRO$cost_of_living, "cpih_index")

infl <- read_ons_timeseries_csv(FILES_MACRO$inflation, "infl_index") %>%
  dplyr::mutate(infl_yoy = yoy_growth(infl_index, lag_n = 12)) %>%
  dplyr::select(date, infl_yoy)

unemp <- read_ons_timeseries_csv(FILES_MACRO$unemployment, "unemp_rate")

hpi <- read_uk_hpi(FILES_MACRO$hpi) %>%
  dplyr::mutate(hpi_yoy = yoy_growth(hpi_index, lag_n = 12)) %>%
  dplyr::select(date, hpi_yoy)

gdp_raw <- readxl::read_excel(
  FILES_MACRO$gdp,
  sheet = "data",
  skip = 7,
  col_names = c("title", "gdp_raw")
) %>%
  dplyr::transmute(
    date = parse_ons_title_date(title),
    gdp_raw = readr::parse_number(as.character(gdp_raw))
  ) %>%
  dplyr::filter(!is.na(date)) %>%
  dplyr::arrange(date)

# detect if GDP is quarterly-ish (median step >= 3 months) -> YoY lag = 4; else 12
gdp_month_index <- as.integer(format(gdp_raw$date, "%Y")) * 12 + as.integer(format(gdp_raw$date, "%m"))
gdp_step <- stats::median(diff(gdp_month_index), na.rm = TRUE)
gdp_lag  <- if (is.finite(gdp_step) && gdp_step >= 2.5) 4 else 12

gdp <- gdp_raw %>%
  dplyr::mutate(gdp_yoy = yoy_growth(gdp_raw, lag_n = gdp_lag)) %>%
  dplyr::select(date, gdp_yoy)

gilts <- readxl::read_excel(
  FILES_MACRO$gilts,
  sheet = "Sheet1",
  range = "A5:E318",
  col_names = c("date", "gilt_short", "gilt_medium", "gilt_long", "gilt_ultra_long"),
  col_types = c("date", "numeric", "numeric", "numeric", "numeric")
) %>%
  dplyr::transmute(
    date = month_start(as.Date(date)),
    gilt_long = as.numeric(gilt_long)
  ) %>%
  dplyr::filter(!is.na(date), !is.na(gilt_long)) %>%
  dplyr::arrange(date)

wage_raw <- readxl::read_excel(
  FILES_MACRO$wage,
  sheet = "data",
  skip = 7,
  col_names = c("title", "wage_raw")
) %>%
  dplyr::transmute(
    date = parse_ons_title_date(title),
    wage_raw = readr::parse_number(as.character(wage_raw))
  ) %>%
  dplyr::filter(!is.na(date)) %>%
  dplyr::arrange(date)
wage <- wage_raw %>%
  dplyr::mutate(wage_yoy = yoy_growth(wage_raw, lag_n = 12)) %>%
  dplyr::select(date, wage_yoy)

# Common overlapping range (so every row has every series)
min_date <- max(
  min(bank$date), min(cost_of_living$date), min(infl$date), min(unemp$date), min(hpi$date),
  min(gdp$date), min(gilts$date), min(wage$date)
)
max_date <- min(
  max(bank$date), max(cost_of_living$date), max(infl$date), max(unemp$date), max(hpi$date),
  max(gdp$date), max(gilts$date), max(wage$date)
)

spine <- make_monthly_spine(min_date, max_date)

macro <- spine %>%
  dplyr::left_join(bank,            by = "date") %>%
  dplyr::left_join(cost_of_living,  by = "date") %>%
  dplyr::left_join(infl,            by = "date") %>%
  dplyr::left_join(unemp, by = "date") %>%
  dplyr::left_join(gilts, by = "date") %>%
  dplyr::left_join(gdp,   by = "date") %>%
  dplyr::left_join(wage,  by = "date") %>%
  dplyr::left_join(hpi,   by = "date") %>%
  dplyr::arrange(date) %>%
  tidyr::fill(gdp_yoy, .direction = "down") %>%   # if GDP quarterly -> carry forward
  dplyr::filter(date >= as.Date("2000-01-01")) %>%
  dplyr::filter(
    !is.na(cpih_index), !is.na(infl_yoy), !is.na(unemp_rate), !is.na(bank_rate),
    !is.na(gilt_long), !is.na(gdp_yoy), !is.na(wage_yoy), !is.na(hpi_yoy)
  ) %>%
  dplyr::mutate(
    cpih_z     = zscore(cpih_index),
    infl_yoy_z = zscore(infl_yoy),
    unemp_z    = zscore(unemp_rate),
    bank_z     = zscore(bank_rate),
    gilt_z     = zscore(gilt_long),
    gdp_yoy_z  = zscore(gdp_yoy),
    wage_yoy_z = zscore(wage_yoy),
    hpi_yoy_z  = zscore(hpi_yoy)
  )

saveRDS(macro, MACRO_RDS)
readr::write_csv(macro, MACRO_CSV)

macro_long <- macro %>%
  dplyr::select(date, cpih_index, infl_yoy, unemp_rate, bank_rate, gilt_long, gdp_yoy, wage_yoy, hpi_yoy) %>%
  tidyr::pivot_longer(-date, names_to = "series", values_to = "value")

p_macro <- ggplot2::ggplot(macro_long, ggplot2::aes(x = date, y = value)) +
  ggplot2::geom_line() +
  ggplot2::facet_wrap(~series, scales = "free_y", ncol = 2) +
  ggplot2::labs(title = "UK macro panel (levels / YoY transforms)", x = NULL, y = NULL)

save_plot(p_macro, file.path(DIR_FIGS, "uk_macro_panel_overview.png"), w = 11, h = 7)

# =============================================================================
# Part 2: Construct UK insurance-style policy portfolio (macro-at-issue covariates)
# =============================================================================
set.seed(33530629)
issue_idx <- sample(seq_len(nrow(macro)), size = SIM_N_POLICIES, replace = TRUE)

pol <- dplyr::tibble(
  policy_id    = seq_len(SIM_N_POLICIES),
  issue_date   = macro$date[issue_idx],
  age          = pmin(pmax(round(rnorm(SIM_N_POLICIES, mean = 42, sd = 11)), 18), 80),
  product_type = sample(c("term", "whole_of_life"), size = SIM_N_POLICIES, replace = TRUE, prob = c(0.72, 0.28))
) %>%
  dplyr::mutate(
    product_type     = factor(product_type, levels = c("term", "whole_of_life")),
    product_type_wol = as.integer(product_type == "whole_of_life"),
    age_z            = zscore(age)
  ) %>%
  dplyr::left_join(
    macro %>% dplyr::select(date, cpih_z, infl_yoy_z, unemp_z, bank_z, gilt_z, gdp_yoy_z, wage_yoy_z, hpi_yoy_z),
    by = c("issue_date" = "date")
  )

# Two latent groups: early lapsers vs long-term policyholders
pi_k <- c(0.65, 0.35)
z <- sample(1:TRUE_K, size = nrow(pol), replace = TRUE, prob = pi_k)

mu_k    <- c(log(14), log(55))
sigma_k <- c(0.55, 0.60)

# Columns: age_z, product_type_wol, cpih_z, infl_yoy_z, unemp_z, bank_z, gilt_z, gdp_yoy_z, wage_yoy_z, hpi_yoy_z
# Positive coefficient -> longer time-to-lapse
# Negative coefficient -> shorter time-to-lapse
B <- rbind(
  c(+0.10, +0.20, -0.12, -0.14, -0.12, -0.12, -0.08, +0.08, +0.06, +0.05),
  c(+0.06, +0.14, -0.08, -0.10, -0.08, -0.08, -0.05, +0.05, +0.04, +0.03)
)

X <- as.matrix(pol %>% dplyr::select(age_z, product_type_wol, cpih_z, infl_yoy_z, unemp_z, bank_z, gilt_z, gdp_yoy_z, wage_yoy_z, hpi_yoy_z))
eta <- vapply(seq_len(nrow(pol)), function(i) sum(X[i, ] * B[z[i], ]), numeric(1))

meanlog <- mu_k[z] + eta
sdlog   <- sigma_k[z]

T_true <- rlnorm(nrow(pol), meanlog = meanlog, sdlog = sdlog)
T_m    <- pmax(1L, as.integer(ceiling(T_true)))

tenure <- pmin(T_m, SIM_ADMIN_CENSOR_M)
status <- as.integer(T_m <= SIM_ADMIN_CENSOR_M)

sim <- pol %>%
  dplyr::mutate(group_true = factor(z), tenure = tenure, status = status)

saveRDS(sim, SIM_RDS)

# ---- simulation diagnostics -----------------------------------------------
diag_vars <- c("age_z", "cpih_z", "infl_yoy_z", "unemp_z", "bank_z", "gilt_z", "gdp_yoy_z", "wage_yoy_z", "hpi_yoy_z")

diag_long <- sim %>%
  dplyr::select(policy_id, group_true, tenure, status, dplyr::all_of(diag_vars)) %>%
  tidyr::pivot_longer(
    cols = dplyr::all_of(diag_vars),
    names_to = "variable",
    values_to = "z"
  ) %>%
  dplyr::group_by(variable) %>%
  dplyr::mutate(bucket = dplyr::ntile(z, 5)) %>%
  dplyr::ungroup()

diag_overall <- diag_long %>%
  dplyr::group_by(variable, bucket) %>%
  dplyr::summarise(
    n = dplyr::n(),
    avg_z = mean(z, na.rm = TRUE),
    lapse_rate = mean(status, na.rm = TRUE),
    mean_tenure = mean(tenure, na.rm = TRUE),
    .groups = "drop"
  )

diag_by_group <- diag_long %>%
  dplyr::group_by(variable, group_true, bucket) %>%
  dplyr::summarise(
    n = dplyr::n(),
    avg_z = mean(z, na.rm = TRUE),
    lapse_rate = mean(status, na.rm = TRUE),
    mean_tenure = mean(tenure, na.rm = TRUE),
    .groups = "drop"
  )

group_summary <- sim %>%
  dplyr::group_by(group_true) %>%
  dplyr::summarise(
    n = dplyr::n(),
    lapse_rate = mean(status, na.rm = TRUE),
    mean_tenure = mean(tenure, na.rm = TRUE),
    median_tenure = stats::median(tenure, na.rm = TRUE),
    mean_age = mean(age, na.rm = TRUE),
    share_whole_of_life = mean(product_type == "whole_of_life", na.rm = TRUE),
    .groups = "drop"
  )

product_summary <- sim %>%
  dplyr::group_by(product_type, group_true) %>%
  dplyr::summarise(
    n = dplyr::n(),
    lapse_rate = mean(status, na.rm = TRUE),
    mean_tenure = mean(tenure, na.rm = TRUE),
    median_tenure = stats::median(tenure, na.rm = TRUE),
    .groups = "drop"
  )

readr::write_csv(diag_overall, file.path(DIR_TABLES, "uk_sim_macro_diagnostics.csv"))
readr::write_csv(diag_by_group, file.path(DIR_TABLES, "uk_sim_macro_diagnostics_by_group.csv"))
readr::write_csv(group_summary, file.path(DIR_TABLES, "uk_sim_group_summary.csv"))
readr::write_csv(product_summary, file.path(DIR_TABLES, "uk_sim_product_type_summary.csv"))

p_diag <- ggplot2::ggplot(
  diag_by_group,
  ggplot2::aes(x = bucket, y = lapse_rate, group = group_true, colour = group_true)
) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::geom_point(size = 1.8) +
  ggplot2::facet_wrap(~variable, scales = "free_y") +
  ggplot2::scale_x_continuous(breaks = 1:5, labels = paste0("Q", 1:5)) +
  ggplot2::labs(
    title = "Observed lapse rates by covariate quintile and latent group",
    x = "Quintile (low to high)",
    y = "Observed lapse rate",
    colour = "Latent group"
  ) +
  ggplot2::theme(legend.position = "bottom")

save_plot(p_diag, file.path(DIR_FIGS, "uk_sim_macro_diagnostics.png"), w = 11, h = 7)

cat("UK simulation diagnostics saved.\n")


cat("03_uk_prepare complete.\n",
    "Macro panel: ", MACRO_CSV, "\n",
    "Simulation : ", SIM_RDS, "\n",
    sep = "")
