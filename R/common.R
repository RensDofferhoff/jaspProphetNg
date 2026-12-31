# Shared helpers, strict option schemas, time-axis parsing, and validation utilities
# for `jaspProphetNg` (NEO JASP R NG SDK).

`%||%` <- function(a, b) if (is.null(a)) b else a

.PROPHET_CITATION <- paste0(
  "Taylor, S. J. & Letham, B. (2018). Forecasting at scale. ",
  "*The American Statistician, 72*(1), 37-45."
)

# ── Scoped Execution Guards (via jaspNg::jasp_with_sandbox_guards) ───────────

.prophet_capture_warnings <- function(expr) {
  warns <- character(0)
  val <- withCallingHandlers(
    force(expr),
    warning = function(w) {
      msg <- trimws(conditionMessage(w))
      if (nzchar(msg)) warns <<- c(warns, msg)
      invokeRestart("muffleWarning")
    }
  )
  list(value = val, warnings = unique(warns))
}

.prophet_run_guarded <- function(expr,
                                 single_core = TRUE,
                                 capture_warnings = FALSE,
                                 set_seed = FALSE,
                                 seed = 1L) {
  jaspNg::jasp_with_sandbox_guards(
    jaspNg::jasp_with_optional_seed(set_seed, seed, {
      if (isTRUE(capture_warnings)) .prophet_capture_warnings(expr) else force(expr)
    }),
    single_core       = isTRUE(single_core),
    null_device       = TRUE,
    quiet             = TRUE,
    suppress_warnings = !isTRUE(capture_warnings)
  )
}

# ── Declarative QML Options Schemas (1:1 Parity with Prophet.qml) ─────────────

.AssignedCovariateSchema <- jaspNg::jasp_options(
  variable    = jaspNg::opt_var("", alias = "value"),
  prior_sigma = jaspNg::opt_number(10.0, min = 0.0),
  standardize = jaspNg::opt_bool(TRUE),
  mode        = jaspNg::opt_enum(c("additive", "multiplicative"), default = "additive")
)

.SeasonalitySchema <- jaspNg::jasp_options(
  name          = jaspNg::opt_string(""),
  period        = jaspNg::opt_number(1.0, min = 0.0),
  unit          = jaspNg::opt_enum(c("secs", "mins", "hours", "days", "weeks", "years"), default = "secs"),
  prior_sigma   = jaspNg::opt_number(10.0, min = 0.0),
  fourier_order = jaspNg::opt_int(7L, min = 1L),
  mode          = jaspNg::opt_enum(c("additive", "multiplicative"), default = "additive"),
  value         = jaspNg::opt_string("")
)

.CovariatePlotSchema <- jaspNg::jasp_options(
  variable             = jaspNg::opt_var("", alias = "value"),
  covariate_plots_type = jaspNg::opt_enum(c("points", "line", "both"), default = "both")
)

ProphetOptions <- jaspNg::jasp_options(
  # Variable assignments
  dependent         = jaspNg::opt_var(""),
  time              = jaspNg::opt_var(""),
  changepoints      = jaspNg::opt_var(""),
  carrying_capacity = jaspNg::opt_var(""),
  minimum           = jaspNg::opt_var(""),
  covariates        = jaspNg::opt_vars(),
  history_indicator = jaspNg::opt_var(""),

  # History plot
  history_plot       = jaspNg::opt_bool(FALSE),
  history_plot_type  = jaspNg::opt_enum(c("points", "line", "both"), default = "points"),
  history_plot_range = jaspNg::opt_bool(FALSE),
  history_plot_start = jaspNg::opt_string(""),
  history_plot_end   = jaspNg::opt_string(""),

  # Growth
  growth                            = jaspNg::opt_enum(c("linear", "logistic", "flat"), default = "linear"),
  logistic_growth_carrying_capacity = jaspNg::opt_number(0.0),
  logistic_growth_saturating_min    = jaspNg::opt_number(0.0),

  # Model: automatic changepoints, estimation, uncertainty
  max_changepoints            = jaspNg::opt_int(25L, min = 0L),
  changepoint_range           = jaspNg::opt_number(0.8, min = 0.0, max = 1.0),
  changepoint_prior_scale     = jaspNg::opt_number(0.05, min = 0.0),
  estimation                  = jaspNg::opt_enum(c("map", "mcmc"), default = "mcmc"),
  mcmc_samples                = jaspNg::opt_int(1000L, min = 1L),
  prediction_interval_level   = jaspNg::opt_ci(0.80),
  prediction_interval_samples = jaspNg::opt_int(1000L, min = 0L),
  ci_level                    = jaspNg::opt_ci(0.95),

  # Built-in seasonalities (optional programmatic parity with prophet::prophet)
  yearly_seasonality = jaspNg::opt_any(FALSE),
  weekly_seasonality = jaspNg::opt_any(FALSE),
  daily_seasonality  = jaspNg::opt_any(FALSE),

  # Covariates & custom seasonalities
  assigned_covariates = jaspNg::opt_list(default = list(), item_schema = .AssignedCovariateSchema),
  seasonalities       = jaspNg::opt_list(default = list(), item_schema = .SeasonalitySchema),

  # Prediction & sandbox-safe live dataset export
  prediction_type                = jaspNg::opt_enum(
    c("periodicalPrediction", "nonperiodicalPrediction"),
    default = "periodicalPrediction"
  ),
  periodical_prediction_number   = jaspNg::opt_int(0L, min = 0L),
  periodical_prediction_unit     = jaspNg::opt_enum(
    c("secs", "mins", "hours", "days", "weeks", "years"),
    default = "days"
  ),
  nonperiodical_prediction_start = jaspNg::opt_string(""),
  nonperiodical_prediction_end   = jaspNg::opt_string(""),
  nonperiodical_prediction_unit  = jaspNg::opt_enum(
    c("secs", "mins", "hours", "days", "weeks", "years"),
    default = "days"
  ),
  save_predictions          = jaspNg::opt_bool(FALSE),
  predictions_dataset_title = jaspNg::opt_string(""),
  prediction_save_path      = jaspNg::opt_string(""),

  # Evaluation (cross-validation + performance metrics + changepoint table)
  cross_validation         = jaspNg::opt_bool(FALSE),
  cross_validation_unit    = jaspNg::opt_enum(c("secs", "mins", "hours", "days", "weeks"), default = "days"),
  cross_validation_horizon = jaspNg::opt_int(3L, min = 1L),
  cross_validation_period  = jaspNg::opt_int(1L, min = 1L),
  cross_validation_initial = jaspNg::opt_int(9L, min = 0L),
  performance_metrics      = jaspNg::opt_bool(FALSE),
  performance_metrics_mse  = jaspNg::opt_bool(TRUE),
  performance_metrics_rmse = jaspNg::opt_bool(FALSE),
  performance_metrics_mape = jaspNg::opt_bool(FALSE),
  change_point_table       = jaspNg::opt_bool(FALSE),

  # Plots
  forecast_plot_overall                    = jaspNg::opt_bool(FALSE),
  forecast_plot_overall_data_points        = jaspNg::opt_bool(FALSE),
  forecast_plot_overall_carrying_capacity  = jaspNg::opt_bool(FALSE),
  forecast_plot_overall_changepoints       = jaspNg::opt_bool(FALSE),
  forecast_plot_overall_saturating_minimum = jaspNg::opt_bool(FALSE),
  forecast_plot_overall_range              = jaspNg::opt_bool(FALSE),
  forecast_plot_overall_start              = jaspNg::opt_string(""),
  forecast_plot_overall_end                = jaspNg::opt_string(""),

  forecast_plot_trend              = jaspNg::opt_bool(FALSE),
  forecast_plot_trend_changepoints = jaspNg::opt_bool(FALSE),
  forecast_plot_trend_range        = jaspNg::opt_bool(FALSE),
  forecast_plot_trend_start        = jaspNg::opt_string(""),
  forecast_plot_trend_end          = jaspNg::opt_string(""),

  seasonality_plots = jaspNg::opt_vars(),
  covariate_plots   = jaspNg::opt_list(default = list(), item_schema = .CovariatePlotSchema),

  mse_plot         = jaspNg::opt_bool(FALSE),
  rmse_plot        = jaspNg::opt_bool(FALSE),
  mape_plot        = jaspNg::opt_bool(FALSE),
  changepoint_plot = jaspNg::opt_bool(FALSE),
  posterior_plot   = jaspNg::opt_bool(FALSE),

  # Optional deterministic seeding for reproducibility
  set_seed = jaspNg::opt_bool(FALSE),
  seed     = jaspNg::opt_int(1L)
)

# ── Coercion, Time-Axis Parsing & Validation Helpers ──────────────────────────

.prophet_coerce_num <- function(vec, label, meta = NULL, allow_na = FALSE, option = NULL) {
  if (inherits(vec, "difftime")) {
    secs <- as.numeric(vec, units = "secs")
    du <- if (is.list(meta) && !is.null(meta$duration_unit)) {
      tolower(trimws(as.character(meta$duration_unit)[1L]))
    } else {
      "s"
    }
    vec <- switch(du, ms = secs * 1000.0, min = secs / 60.0, h = secs / 3600.0, d = secs / 86400.0, secs)
  } else if (inherits(vec, "hms")) {
    vec <- as.numeric(vec)
  }
  jaspNg::jasp_coerce_numeric(
    vec,
    label                = label,
    allow_ordinal_labels = TRUE,
    allow_na             = allow_na,
    allow_inf            = FALSE,
    option               = option
  )
}

#' Parse a Time column (`Date`, `POSIXt`, ISO/DMY/MDY strings, factors, numeric/integer,
#' or ordered factors when `allow_ordinal_labels = TRUE`) into aligned Prophet GMT POSIXct
#' timestamps plus lossless display metadata.
.prophet_parse_time <- function(vec, time_meta = NULL, allow_ordinal_labels = TRUE) {
  if (inherits(vec, "integer64")) vec <- jaspNg::jasp_to_numeric(vec)
  parsed <- jaspNg::jasp_parse_time_axis(vec, strict_date = FALSE)

  if (isTRUE(allow_ordinal_labels) &&
      identical(parsed$status, "invalid") &&
      identical(parsed$reason, "unsupported") &&
      is.ordered(vec) &&
      !anyNA(vec)) {
    lvls <- jaspNg::jasp_factor_levels(vec)
    ranks <- as.double(match(as.character(vec), lvls))
    if (length(ranks) > 0L && all(is.finite(ranks))) {
      parsed <- list(t = ranks, is_date = FALSE, status = "numeric")
    }
  }

  if (identical(parsed$status, "date")) {
    epochs <- as.double(parsed$t)
    return(list(
      ds_posix           = as.POSIXct(epochs, origin = "1970-01-01", tz = "GMT"),
      epochs             = epochs,
      t_display          = epochs,
      is_date            = TRUE,
      t_origin           = 0.0,
      ds_origin_sec      = 0.0,
      scale_sec_per_unit = 1.0,
      time_meta          = time_meta
    ))
  }

  if (identical(parsed$status, "numeric")) {
    t_num <- as.double(parsed$t)
    t_origin <- min(t_num)
    span <- max(t_num) - t_origin
    # Map 1 numeric unit = 1 day (86400 s) when span fits safely in Gregorian POSIXct range
    scale_sec <- if (span <= 365000.0) 86400.0 else (86400.0 * 365000.0 / span)
    ds_origin_sec <- as.numeric(as.POSIXct("2000-01-01 00:00:00", tz = "GMT"))
    epochs <- ds_origin_sec + (t_num - t_origin) * scale_sec
    return(list(
      ds_posix           = as.POSIXct(epochs, origin = "1970-01-01", tz = "GMT"),
      epochs             = epochs,
      t_display          = t_num,
      is_date            = FALSE,
      t_origin           = t_origin,
      ds_origin_sec      = ds_origin_sec,
      scale_sec_per_unit = scale_sec,
      time_meta          = time_meta
    ))
  }

  jaspNg::jasp_validation_error(
    "'Time' must be in a date-like format (e.g., yyyy-mm-dd hh:mm:ss) or a numeric time index.",
    option = "time"
  )
}

.prophet_ds_to_display <- function(ds_posix, time_info) {
  ep <- as.numeric(as.POSIXct(ds_posix, tz = "GMT"))
  if (isTRUE(time_info$is_date)) return(ep)
  time_info$t_origin + (ep - time_info$ds_origin_sec) / time_info$scale_sec_per_unit
}

.prophet_format_ds_table <- function(ds_posix, time_info) {
  disp <- .prophet_ds_to_display(ds_posix, time_info)
  if (isTRUE(time_info$is_date)) {
    return(jaspNg::jasp_format_time_value(disp, is_date = TRUE, format = "display"))
  }
  vapply(disp, function(v) {
    if (!is.finite(v)) return("")
    if (abs(v - round(v)) < 1e-9) sprintf("%.0f", round(v)) else format(signif(v, 7L), trim = TRUE)
  }, character(1L), USE.NAMES = FALSE)
}

.prophet_parse_single_bound <- function(text, time_info, label, option = NULL) {
  s <- jaspNg::jasp_cell_str(text, default = "")
  if (!nzchar(s)) return(NULL)

  if (isTRUE(time_info$is_date)) {
    p <- jaspNg::jasp_parse_time_axis(s, strict_date = TRUE)
    if (!identical(p$status, "date") || length(p$t) != 1L) {
      jaspNg::jasp_validation_error(
        sprintf("'%s' must be in a date-like format (e.g., yyyy-mm-dd hh:mm:ss)", label),
        option = option
      )
    }
    return(list(epoch = as.double(p$t[1L]), display = as.double(p$t[1L])))
  }

  v <- suppressWarnings(as.numeric(s))
  if (is.na(v) || !is.finite(v)) {
    jaspNg::jasp_validation_error(
      sprintf("'%s' must be a finite numeric value matching the numeric 'Time' axis.", label),
      option = option
    )
  }
  ep <- time_info$ds_origin_sec + (v - time_info$t_origin) * time_info$scale_sec_per_unit
  list(epoch = as.double(ep), display = as.double(v))
}

.prophet_parse_nonperiodical_bounds <- function(start_str, end_str, time_info, require_both = TRUE) {
  s_txt <- jaspNg::jasp_cell_str(start_str, default = "")
  e_txt <- jaspNg::jasp_cell_str(end_str, default = "")
  if (!isTRUE(require_both) && (!nzchar(s_txt) || !nzchar(e_txt))) return(NULL)
  b_start <- .prophet_parse_single_bound(s_txt, time_info, "Start", option = "nonperiodicalPredictionStart")
  b_end   <- .prophet_parse_single_bound(e_txt, time_info, "End", option = "nonperiodicalPredictionEnd")
  if (is.null(b_start) || is.null(b_end)) {
    jaspNg::jasp_validation_error("Please supply both 'Start' and 'End' for nonperiodical prediction.")
  }
  if (b_end$epoch < b_start$epoch) {
    jaspNg::jasp_validation_error("'End' must be on or after 'Start'.", option = "nonperiodicalPredictionEnd")
  }
  list(start = b_start, end = b_end)
}

.prophet_parse_optional_range <- function(enabled, start_str, end_str, time_info) {
  if (!isTRUE(enabled)) return(NULL)
  lo <- .prophet_parse_single_bound(start_str, time_info, "Start")
  hi <- .prophet_parse_single_bound(end_str, time_info, "End")
  if (!is.null(lo) && !is.null(hi) && hi$display < lo$display) {
    jaspNg::jasp_validation_error("'End' must be on or after 'Start'.")
  }
  list(
    lo_epoch   = if (!is.null(lo)) lo$epoch else NULL,
    hi_epoch   = if (!is.null(hi)) hi$epoch else NULL,
    lo_display = if (!is.null(lo)) lo$display else NULL,
    hi_display = if (!is.null(hi)) hi$display else NULL
  )
}

.prophet_validate_binary <- function(vec, label, option = NULL) {
  num <- jaspNg::jasp_to_numeric(vec)
  if (anyNA(num) || any(!is.finite(num)) || !all(num %in% c(0, 1))) {
    jaspNg::jasp_validation_error(
      sprintf("'%s' must be a logical variable (e.g., 0/1)", label),
      option = option
    )
  }
  num != 0
}

.prophet_validate_logistic_bounds <- function(opts, prepared) {
  if (!identical(opts$growth, "logistic")) return(invisible(NULL))
  eff_cap <- prepared$cap_all %||% as.double(opts$logistic_growth_carrying_capacity)
  eff_fl  <- prepared$floor_all %||% as.double(opts$logistic_growth_saturating_min)
  if (!all(eff_cap > eff_fl)) {
    cap_lbl <- if (!is.null(prepared$cap_all)) "'Carrying Capacity'" else "'Constant carrying capacity'"
    fl_lbl  <- if (!is.null(prepared$floor_all)) "'Saturating Minimum'" else "'Constant saturating minimum'"
    opt_nm  <- if (!is.null(prepared$cap_all)) "carryingCapacity" else "logisticGrowthCarryingCapacity"
    jaspNg::jasp_validation_error(
      sprintf("%s must always be larger than %s", cap_lbl, fl_lbl),
      option = opt_nm
    )
  }
  invisible(NULL)
}

.prophet_normalize_builtin_seasonality <- function(val) {
  if (is.null(val) || length(val) == 0L) return(FALSE)
  if (is.logical(val)) return(isTRUE(val[1L]))
  if (is.numeric(val)) {
    v <- as.integer(val[1L])
    return(if (is.na(v) || v <= 0L) FALSE else v)
  }
  if (is.character(val)) {
    s <- tolower(trimws(val[1L]))
    if (identical(s, "auto")) return("auto")
    if (s %in% c("true", "t", "1", "yes")) return(TRUE)
    if (s %in% c("false", "f", "0", "no", "")) return(FALSE)
    nv <- suppressWarnings(as.integer(s))
    if (!is.na(nv) && nv > 0L) return(nv)
  }
  FALSE
}

.prophet_norm_mode <- function(mode) {
  if (identical(tolower(as.character(mode %||% "additive")[1L]), "multiplicative")) {
    "multiplicative"
  } else {
    "additive"
  }
}

.prophet_norm_prior_sigma <- function(val, default = 10.0) {
  ps <- as.double(val %||% default)
  if (!is.finite(ps) || ps <= 0.0) default else ps
}

.prophet_build_seasonality_specs <- function(opts) {
  raw_list <- opts$seasonalities
  if (is.null(raw_list) || length(raw_list) == 0L) return(list())

  specs <- list()
  seen <- character(0)
  for (i in seq_along(raw_list)) {
    item <- raw_list[[i]]
    raw_name <- trimws(as.character(item$name %||% "")[1L])
    if (nzchar(raw_name) && !identical(make.names(raw_name, allow_ = TRUE), raw_name)) {
      jaspNg::jasp_validation_error(
        paste0(
          "Seasonality names must only contain letters, number, dots, or underscores ",
          "and must start with letters or dots that are not followed by a number"
        ),
        option = "seasonalities"
      )
    }
    nm <- if (nzchar(raw_name)) raw_name else paste0("seasonality_", i)
    if (nm %in% seen) nm <- paste0(nm, "_", i)
    seen <- c(seen, nm)

    period_raw <- as.double(item$period %||% 1.0)
    if (!is.finite(period_raw) || period_raw <= 0.0) {
      jaspNg::jasp_validation_error(
        sprintf("Seasonality '%s' period must be strictly positive.", nm),
        option = "seasonalities"
      )
    }
    unit_s <- as.character(item$unit %||% "secs")[1L]
    if (!(unit_s %in% names(jaspNg::JASP_UNIT_TO_DAYS))) unit_s <- "days"

    fo <- as.integer(item$fourier_order %||% 7L)
    if (is.na(fo) || fo < 1L) fo <- 1L

    specs[[length(specs) + 1L]] <- list(
      name          = nm,
      period_raw    = period_raw,
      unit          = unit_s,
      period_days   = period_raw * unname(jaspNg::JASP_UNIT_TO_DAYS[[unit_s]]),
      fourier_order = fo,
      prior_scale   = .prophet_norm_prior_sigma(item$prior_sigma),
      mode          = .prophet_norm_mode(item$mode)
    )
  }
  specs
}

.prophet_build_regressor_specs <- function(opts, cov_alias) {
  covs <- unique(as.character(opts$covariates %||% character(0)))
  covs <- covs[!is.na(covs) & nzchar(covs)]
  if (length(covs) == 0L) return(list())

  by_var <- list()
  for (item in (opts$assigned_covariates %||% list())) {
    v <- as.character(item$variable %||% "")[1L]
    if (nzchar(v)) by_var[[v]] <- item
  }

  lapply(covs, function(cov) {
    item <- by_var[[cov]]
    list(
      orig        = cov,
      safe        = unname(cov_alias$to_safe[[cov]]),
      prior_scale = if (!is.null(item)) .prophet_norm_prior_sigma(item$prior_sigma) else 10.0,
      standardize = if (!is.null(item)) isTRUE(item$standardize) else TRUE,
      mode        = if (!is.null(item)) .prophet_norm_mode(item$mode) else "additive"
    )
  })
}
