# 00_project_setup.R ------------------------------------------------------------
# Packages + robust project root + paths + helper readers/utilities

# ---- packages -------------------------------------------------------------
install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

pkgs <- c(
  "dplyr","tidyr","purrr","readr","stringr","lubridate","ggplot2",
  "readxl","zoo","janitor","scales",
  "survival","flexsurv","survminer"
)

invisible(lapply(pkgs, install_if_missing))

# lnmixsurv (GitHub fallback)
if (!requireNamespace("lnmixsurv", quietly = TRUE)) {
  install_if_missing("devtools")
  devtools::install_github("vivianalobo/lnmixsurv")
}

invisible(lapply(c(pkgs, "lnmixsurv"), library, character.only = TRUE))

# ---- robust project root (based on where this setup file lives) ----------
this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, winslash = "/"), error = function(e) NA_character_)
SCRIPT_DIR <- if (!is.na(this_file)) dirname(this_file) else normalizePath(getwd(), winslash = "/")

# This setup file is in: .../My model/script/MODEL/00_setup.R
# Project root is:      .../My model
ROOT <- normalizePath(file.path(SCRIPT_DIR, ".."), winslash = "/")
setwd(ROOT)

# ---- paths ---------------------------------------------------------------
DIR_DATA   <- file.path(ROOT, "data")
DIR_FIGS   <- file.path(ROOT, "figures")
DIR_FITS   <- file.path(ROOT, "fits")
DIR_RAW    <- file.path(ROOT, "raw data")
DIR_SCRIPT <- file.path(ROOT, "script")
DIR_SIM    <- file.path(ROOT, "portfolio")
DIR_TABLES <- file.path(ROOT, "tables")

dir.create(DIR_DATA,   showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_FIGS,   showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_FITS,   showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_RAW,    showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_SCRIPT, showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_SIM,    showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_TABLES, showWarnings = FALSE, recursive = TRUE)

set.seed(33530629)

# ---- raw macro filenames --------------------------------------------------
FILES_MACRO <- list(
  bank_rate    = file.path(DIR_RAW, "Bank of England  Database.csv"),
  inflation      = file.path(DIR_RAW, "Inflation.csv"),
  cost_of_living = file.path(DIR_RAW, "cost_of_living_clean.csv"),
  unemployment = file.path(DIR_RAW, "unemployment.csv"),
  hpi          = file.path(DIR_RAW, "Housing price index.csv"),
  gdp          = file.path(DIR_RAW, "GDP.xls"),
  gilts        = file.path(DIR_RAW, "gilts.xls"),
  wage         = file.path(DIR_RAW, "wage.xls")
)

# ---- outputs -------------------------------------------------------------
MACRO_RDS <- file.path(DIR_DATA, "uk_macro_panel.rds")
MACRO_CSV <- file.path(DIR_DATA, "uk_macro_panel.csv")

SIM_RDS     <- file.path(DIR_SIM,  "uk_insurance_style_portfolio.rds")
UK_FITS_RDS <- file.path(DIR_FITS, "uk_models.rds")

TELCO_PATH     <- file.path(DIR_DATA, "Telco-Customer-Churn.csv")
TELCO_URL      <- "https://raw.githubusercontent.com/IBM/telco-customer-churn-on-icp4d/master/data/Telco-Customer-Churn.csv"
TELCO_FITS_RDS <- file.path(DIR_FITS, "telco_models.rds")


# ---- controls ------------------------------------------------------------
MCMC_ITER   <- 1200
MCMC_WARMUP <- 600
MCMC_THIN   <- 1
MCMC_CHAINS <- 1

SIM_N_POLICIES     <- 10000
SIM_ADMIN_CENSOR_M <- 24
TRUE_K             <- 2

EVAL_MONTHS      <- c(6, 12)
SHOCK_SIZE_SD    <- 1.0
COMPARE_SAMPLE_N <- 10

# ---- helpers -------------------------------------------------------------
stop_if_missing <- function(path) {
  if (!file.exists(path)) stop("Missing file: ", path, call. = FALSE)
}

save_plot <- function(p, filename, w = 9, h = 5, dpi = 300) {
  ggplot2::ggsave(filename = filename, plot = p, width = w, height = h, dpi = dpi)
}

month_start <- function(x) as.Date(zoo::as.yearmon(x))

yoy_growth <- function(x, lag_n = 12) {
  100 * (x / dplyr::lag(x, lag_n) - 1)
}

zscore <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

rmse <- function(x) sqrt(mean(x^2, na.rm = TRUE))

median_time_from_surv <- function(time_vec, surv_vec) {
  idx <- which(surv_vec <= 0.5)[1]
  if (is.na(idx)) return(NA_real_)
  time_vec[idx]
}

km_on_grid <- function(km_df, t_grid) {
  km_df <- km_df %>% dplyr::arrange(time)
  s_grid <- vapply(t_grid, function(t) {
    idx <- which(km_df$time <= t)
    if (length(idx) == 0) return(1)
    km_df$estimate[max(idx)]
  }, numeric(1))
  dplyr::tibble(.eval_time = t_grid, km_surv = s_grid)
}

# flexsurv prediction helpers -----------------------------------------------

predict_flexsurv_surv_long <- function(fit, times, newdata = NULL, id_vec = NULL, model_name = "Model") {
  s <- if (is.null(newdata)) {
    summary(fit, t = times, type = "survival")
  } else {
    summary(fit, newdata = newdata, t = times, type = "survival")
  }

  if (inherits(s, "data.frame")) s <- list(s)
  if (!is.list(s)) s <- list(s)

  if (is.null(id_vec)) id_vec <- rep("overall", length(s))
  if (length(id_vec) != length(s)) id_vec <- rep(id_vec, length.out = length(s))

  purrr::map2_dfr(s, id_vec, function(si, idv) {
    si <- as.data.frame(si)

    time_col <- if ("time" %in% names(si)) {
      "time"
    } else {
      names(si)[1]
    }

    est_col <- if ("est" %in% names(si)) {
      "est"
    } else if ("survival" %in% names(si)) {
      "survival"
    } else if ("estimate" %in% names(si)) {
      "estimate"
    } else {
      stop("Could not find survival estimate column in flexsurv summary output.", call. = FALSE)
    }

    dplyr::tibble(
      id = idv,
      .eval_time = si[[time_col]],
      .pred_survival = si[[est_col]],
      model = model_name
    )
  })
}

pred_to_long <- function(pr, model_name) {
  pr_long <- if (".pred" %in% names(pr)) {
    tidyr::unnest(pr, cols = .pred)
  } else {
    pr
  }

  if (!(".eval_time" %in% names(pr_long)) && ("time" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .eval_time = time)
  }
  if (!(".pred_survival" %in% names(pr_long)) && ("estimate" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .pred_survival = estimate)
  }
  if (!(".pred_survival" %in% names(pr_long)) && ("est" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .pred_survival = est)
  }
  if (!("id" %in% names(pr_long))) {
    pr_long$id <- "overall"
  }

  pr_long %>%
    dplyr::mutate(model = model_name) %>%
    dplyr::select(id, .eval_time, .pred_survival, model)
}

# flexsurv prediction helpers -----------------------------------------------

predict_flexsurv_surv_long <- function(fit, times, newdata = NULL, id_vec = NULL, model_name = "Model") {
  s <- if (is.null(newdata)) {
    summary(fit, t = times, type = "survival")
  } else {
    summary(fit, newdata = newdata, t = times, type = "survival")
  }

  if (inherits(s, "data.frame")) s <- list(s)
  if (!is.list(s)) s <- list(s)

  if (is.null(id_vec)) id_vec <- rep("overall", length(s))
  if (length(id_vec) != length(s)) id_vec <- rep(id_vec, length.out = length(s))

  purrr::map2_dfr(s, id_vec, function(si, idv) {
    si <- as.data.frame(si)

    time_col <- if ("time" %in% names(si)) {
      "time"
    } else {
      names(si)[1]
    }

    est_col <- if ("est" %in% names(si)) {
      "est"
    } else if ("survival" %in% names(si)) {
      "survival"
    } else if ("estimate" %in% names(si)) {
      "estimate"
    } else {
      stop("Could not find survival estimate column in flexsurv summary output.", call. = FALSE)
    }

    dplyr::tibble(
      id = idv,
      .eval_time = si[[time_col]],
      .pred_survival = si[[est_col]],
      model = model_name
    )
  })
}

pred_to_long <- function(pr, model_name) {
  pr_long <- if (".pred" %in% names(pr)) {
    tidyr::unnest(pr, cols = .pred)
  } else {
    pr
  }

  if (!(".eval_time" %in% names(pr_long)) && ("time" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .eval_time = time)
  }
  if (!(".pred_survival" %in% names(pr_long)) && ("estimate" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .pred_survival = estimate)
  }
  if (!(".pred_survival" %in% names(pr_long)) && ("est" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .pred_survival = est)
  }
  if (!("id" %in% names(pr_long))) {
    pr_long$id <- "overall"
  }

  pr_long %>%
    dplyr::mutate(model = model_name) %>%
    dplyr::select(id, .eval_time, .pred_survival, model)
}

# flexsurv prediction helpers -----------------------------------------------

predict_flexsurv_surv_long <- function(fit, times, newdata = NULL, id_vec = NULL, model_name = "Model") {
  s <- if (is.null(newdata)) {
    summary(fit, t = times, type = "survival")
  } else {
    summary(fit, newdata = newdata, t = times, type = "survival")
  }

  if (inherits(s, "data.frame")) s <- list(s)
  if (!is.list(s)) s <- list(s)

  if (is.null(id_vec)) id_vec <- rep("overall", length(s))
  if (length(id_vec) != length(s)) id_vec <- rep(id_vec, length.out = length(s))

  purrr::map2_dfr(s, id_vec, function(si, idv) {
    si <- as.data.frame(si)

    time_col <- if ("time" %in% names(si)) {
      "time"
    } else {
      names(si)[1]
    }

    est_col <- if ("est" %in% names(si)) {
      "est"
    } else if ("survival" %in% names(si)) {
      "survival"
    } else if ("estimate" %in% names(si)) {
      "estimate"
    } else {
      stop("Could not find survival estimate column in flexsurv summary output.", call. = FALSE)
    }

    dplyr::tibble(
      id = idv,
      .eval_time = si[[time_col]],
      .pred_survival = si[[est_col]],
      model = model_name
    )
  })
}

pred_to_long <- function(pr, model_name) {
  pr_long <- if (".pred" %in% names(pr)) {
    tidyr::unnest(pr, cols = .pred)
  } else {
    pr
  }

  if (!(".eval_time" %in% names(pr_long)) && ("time" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .eval_time = time)
  }
  if (!(".pred_survival" %in% names(pr_long)) && ("estimate" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .pred_survival = estimate)
  }
  if (!(".pred_survival" %in% names(pr_long)) && ("est" %in% names(pr_long))) {
    pr_long <- dplyr::rename(pr_long, .pred_survival = est)
  }
  if (!("id" %in% names(pr_long))) {
    pr_long$id <- "overall"
  }

  pr_long %>%
    dplyr::mutate(model = model_name) %>%
    dplyr::select(id, .eval_time, .pred_survival, model)
}

flexsurv_predict_nested <- function(fit, newdata, times, chunk_size = 50) {
  if (nrow(newdata) == 0) {
    return(dplyr::tibble(.pred = list()))
  }

  idx <- split(seq_len(nrow(newdata)), ceiling(seq_len(nrow(newdata)) / chunk_size))

  pred_list <- unlist(lapply(idx, function(ii) {
    s_list <- summary(
      fit,
      newdata = newdata[ii, , drop = FALSE],
      t = times,
      type = "survival"
    )

    if (inherits(s_list, "data.frame")) s_list <- list(s_list)
    if (!is.list(s_list)) s_list <- list(s_list)

    lapply(s_list, function(s) {
      s <- as.data.frame(s)

      time_col <- if ("time" %in% names(s)) {
        "time"
      } else {
        names(s)[1]
      }

      est_col <- if ("est" %in% names(s)) {
        "est"
      } else if ("survival" %in% names(s)) {
        "survival"
      } else if ("estimate" %in% names(s)) {
        "estimate"
      } else {
        stop("Could not find survival estimate column in flexsurv summary output.", call. = FALSE)
      }

      dplyr::tibble(
        .eval_time = s[[time_col]],
        .pred_survival = s[[est_col]]
      )
    })
  }), recursive = FALSE)

  dplyr::tibble(.pred = pred_list)
}

# ---- date parsing helpers -------------------------------------------------
parse_ons_title_date <- function(x) {
  x <- trimws(as.character(x))
  x <- toupper(x)
  
  is_mon <- stringr::str_detect(x, "^\\d{4}\\s+[A-Z]{3}$")      # "2000 JAN"
  is_qtr <- stringr::str_detect(x, "^\\d{4}\\s+Q[1-4]$")        # "2000 Q1"
  
  out <- rep(as.Date(NA), length(x))
  
  if (any(is_mon, na.rm = TRUE)) {
    year <- suppressWarnings(as.integer(substr(x[is_mon], 1, 4)))
    mon3 <- substr(x[is_mon], 6, 8)
    m <- match(mon3, toupper(month.abb))
    out[is_mon] <- as.Date(sprintf("%04d-%02d-01", year, m))
  }
  
  if (any(is_qtr, na.rm = TRUE)) {
    year <- suppressWarnings(as.integer(substr(x[is_qtr], 1, 4)))
    q    <- suppressWarnings(as.integer(substr(x[is_qtr], 7, 7)))
    m <- c(1,4,7,10)[q]
    out[is_qtr] <- as.Date(sprintf("%04d-%02d-01", year, m))
  }
  
  out
}

parse_date_any <- function(x) {
  # Already a Date
  if (inherits(x, "Date")) return(as.Date(x))
  
  # Excel dates often come through readxl as POSIXct / POSIXt
  if (inherits(x, "POSIXt")) return(as.Date(x))
  
  # Numeric: distinguish real Excel serial dates from non-date numeric columns
  if (is.numeric(x)) {
    med <- suppressWarnings(stats::median(x, na.rm = TRUE))
    if (!is.finite(med)) return(as.Date(rep(NA, length(x))))
    
    # Unix seconds / datetime-like numerics
    if (med > 1e6) {
      return(as.Date(as.POSIXct(x, origin = "1970-01-01", tz = "UTC")))
    }
    
    # Pure year columns such as 2000, 2001, ...
    if (med >= 1500 && med <= 2500) {
      yr <- suppressWarnings(as.integer(x))
      out <- as.Date(rep(NA, length(x)))
      ok <- !is.na(yr)
      out[ok] <- as.Date(sprintf("%04d-01-01", yr[ok]))
      return(out)
    }
    
    # Small numerics are almost certainly values, not dates
    if (med < 10000) {
      return(as.Date(rep(NA, length(x))))
    }
    
    # Otherwise treat as Excel serial day counts
    return(as.Date(x, origin = "1899-12-30"))
  }
  
  # Character parsing
  xs <- trimws(as.character(x))
  xs_up <- toupper(xs)
  
  d1 <- parse_ons_title_date(xs_up)
  if (sum(!is.na(d1)) >= 10) return(d1)
  
  d2 <- suppressWarnings(lubridate::parse_date_time(
    xs,
    orders = c(
      "Ymd","Y-m-d","Y/m/d",
      "dmy","dmY","d/m/Y","d/m/y",
      "mdy","m/d/Y","m/d/y",
      "Y-m-d H:M:S","Y/m/d H:M:S","Ymd HMS",
      "b d Y","d b Y","d-b-Y","d-b-y","b-Y","b y",
      "my","Ym","Y-m",
      "b Y","b-Y"
    ),
    quiet = TRUE
  ))
  as.Date(d2)
}

# ---- readers -------------------------------------------------------------

read_boe_bank_rate <- function(path) {
  stop_if_missing(path)
  df <- readr::read_csv(path, show_col_types = FALSE)
  if (ncol(df) < 2) stop("Expected at least 2 columns in BoE bank rate file.", call. = FALSE)
  
  date_col <- names(df)[1]
  val_col  <- names(df)[2]
  
  out <- df %>%
    dplyr::transmute(
      date = parse_date_any(.data[[date_col]]),
      bank_rate = readr::parse_number(as.character(.data[[val_col]]))
    ) %>%
    dplyr::filter(!is.na(date)) %>%
    dplyr::mutate(date = month_start(date)) %>%
    dplyr::group_by(date) %>%
    dplyr::summarise(bank_rate = dplyr::last(bank_rate), .groups = "drop") %>%
    dplyr::arrange(date)
  
  if (nrow(out) == 0) stop("Bank rate file produced 0 rows after date parsing: ", path, call. = FALSE)
  out
}

read_ons_timeseries_csv <- function(path, value_name) {
  stop_if_missing(path)
  df <- readr::read_csv(path, show_col_types = FALSE)
  
  idx <- which(stringr::str_detect(df[[1]], "^\\d{4} [A-Z]{3}$"))[1]
  if (is.na(idx)) stop("Could not find rows like '2000 JAN' in: ", path, call. = FALSE)
  
  df2 <- df[idx:nrow(df), ]
  names(df2) <- c("title", "value_raw")
  
  df2 <- df2 %>%
    dplyr::mutate(
      date  = parse_ons_title_date(title),
      value = readr::parse_number(as.character(value_raw))
    ) %>%
    dplyr::filter(!is.na(date)) %>%
    dplyr::select(date, value) %>%
    dplyr::arrange(date)
  
  names(df2)[2] <- value_name
  if (nrow(df2) == 0) stop("ONS CSV produced 0 rows after parsing: ", path, call. = FALSE)
  df2
}

read_uk_hpi <- function(path) {
  stop_if_missing(path)
  df <- readr::read_csv(path, show_col_types = FALSE)
  
  out <- df %>%
    dplyr::filter(.data$Name == "United Kingdom") %>%
    dplyr::transmute(
      date = lubridate::ymd(paste0(.data$Period, "-01")),
      hpi_index = as.numeric(.data$`House price index All property types`)
    ) %>%
    dplyr::arrange(date) %>%
    dplyr::mutate(date = month_start(date))
  
  if (nrow(out) == 0) stop("HPI produced 0 rows: ", path, call. = FALSE)
  out
}

# Robust XLS reader:
# - tries all sheets (unless specified),
# - detects best date/value columns by parse success,
# - skips bad sheets safely (ncol==0, errors, metadata).
read_xls_timeseries <- function(path, value_name, sheet = NULL) {
  stop_if_missing(path)
  
  sheets <- readxl::excel_sheets(path)
  if (length(sheets) == 0) stop("No sheets found in: ", basename(path), call. = FALSE)
  
  sheet_candidates <- if (is.null(sheet)) sheets else sheet
  
  best <- NULL
  best_rows <- -Inf
  best_meta <- NULL
  
  try_sheet <- function(sh) {
    df <- readxl::read_excel(path, sheet = sh) %>% janitor::clean_names()
    
    if (nrow(df) == 0) return(NULL)
    if (ncol(df) == 0) return(NULL)
    if (length(names(df)) == 0) return(NULL)
    
    # date column candidate: max count of parseable dates
    date_counts <- purrr::map_int(names(df), function(nm) {
      d <- parse_date_any(df[[nm]])
      sum(!is.na(d))
    })
    if (length(date_counts) == 0) return(NULL)
    
    date_col <- names(date_counts)[which.max(date_counts)]
    if (length(date_col) != 1) return(NULL)
    
    date_parsed_full <- parse_date_any(df[[date_col]])
    if (sum(!is.na(date_parsed_full)) < 10) return(NULL)
    
    # skip metadata rows above first valid date
    first_idx <- which(!is.na(date_parsed_full))[1]
    df2 <- df[first_idx:nrow(df), , drop = FALSE]
    date_parsed <- date_parsed_full[first_idx:length(date_parsed_full)]
    
    other_cols <- setdiff(names(df2), date_col)
    if (length(other_cols) == 0) return(NULL)
    
    # value column candidate: max count of parseable numeric values
    val_counts <- purrr::map_int(other_cols, function(nm) {
      x <- df2[[nm]]
      if (is.numeric(x)) return(sum(!is.na(x)))
      xn <- suppressWarnings(readr::parse_number(as.character(x)))
      sum(!is.na(xn))
    })
    if (length(val_counts) == 0) return(NULL)
    
    value_col <- other_cols[which.max(val_counts)]
    if (length(value_col) != 1) return(NULL)
    if (max(val_counts) < 10) return(NULL)
    
    val_raw <- df2[[value_col]]
    value_parsed <- if (is.numeric(val_raw)) val_raw else suppressWarnings(readr::parse_number(as.character(val_raw)))
    
    out <- dplyr::tibble(
      date = month_start(date_parsed),
      value = as.numeric(value_parsed)
    ) %>%
      dplyr::filter(!is.na(date)) %>%
      dplyr::group_by(date) %>%
      dplyr::summarise(value = dplyr::last(value), .groups = "drop") %>%
      dplyr::arrange(date)
    
    if (nrow(out) == 0) return(NULL)
    
    list(
      out = out,
      meta = list(sheet = sh, date_col = date_col, value_col = value_col, rows = nrow(out))
    )
  }
  
  for (sh in sheet_candidates) {
    res <- tryCatch(try_sheet(sh), error = function(e) NULL)
    if (!is.null(res)) {
      if (res$meta$rows > best_rows) {
        best_rows <- res$meta$rows
        best <- res$out
        best_meta <- res$meta
      }
    }
  }
  
  if (is.null(best)) {
    stop("XLS read produced 0 usable rows after detection for: ", basename(path), call. = FALSE)
  }
  
  message(
    "XLS chosen: ", basename(path),
    " | sheet=", best_meta$sheet,
    " | date_col=", best_meta$date_col,
    " | value_col=", best_meta$value_col,
    " | rows=", best_meta$rows
  )
  
  names(best)[2] <- value_name
  best
}

make_monthly_spine <- function(start_date, end_date) {
  dplyr::tibble(date = seq.Date(from = start_date, to = end_date, by = "month"))
}

cat("00_setup loaded.\nROOT=", ROOT, "\n", sep = "")
