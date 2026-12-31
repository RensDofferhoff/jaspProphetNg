# Core Prophet analysis & content-addressed step DAG (`jaspProphetNg`).
# Powered by Classic CRAN `prophet` + `rstan` with single-core pinning (`cores = 1L`,
# `refresh = 0L`, scoped `jaspNg::jasp_with_sandbox_guards()`), pointer-free CAS returns
# (`!jaspNg::jasp_has_externalptr()`), D11 `_end` safe column aliasing, and
# sandbox-safe live dataset export (`report$output_dataset`).

# ── Cached Computation Steps (`jasp_step(cache = "auto")`) ────────────────────

.prophet_prepare_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    sub_view,
    dependent,
    time_col,
    changepoints_col,
    cap_col,
    floor_col,
    hist_col,
    covariates,
    cov_to_safe) {

  df <- sub_view$to_data_frame(include_row_id = TRUE)
  n <- nrow(df)
  if (n == 0L) jaspNg::jasp_validation_error("Dataset contains no rows.")

  col_meta <- function(col) tryCatch(sub_view$column_meta(col), error = function(e) NULL)

  y_all <- .prophet_coerce_num(
    df[[dependent]], label = sub_view$display_name(dependent),
    meta = col_meta(dependent), allow_na = TRUE, option = "dependent"
  )
  time_info <- .prophet_parse_time(df[[time_col]], time_meta = col_meta(time_col), allow_ordinal_labels = TRUE)
  row_ids   <- as.integer(df[["__row_id"]])

  hist_mask <- if (nzchar(hist_col)) {
    .prophet_validate_binary(df[[hist_col]], "Include in Training", option = "historyIndicator")
  } else {
    rep(TRUE, n)
  }
  cp_mask <- if (nzchar(changepoints_col)) {
    .prophet_validate_binary(df[[changepoints_col]], "Changepoints", option = "changepoints")
  } else {
    NULL
  }

  cap_all <- if (nzchar(cap_col)) {
    .prophet_coerce_num(df[[cap_col]], label = "Carrying Capacity",
                        meta = col_meta(cap_col), allow_na = FALSE, option = "carryingCapacity")
  } else {
    NULL
  }
  floor_all <- if (nzchar(floor_col)) {
    .prophet_coerce_num(df[[floor_col]], label = "Saturating Minimum",
                        meta = col_meta(floor_col), allow_na = FALSE, option = "minimum")
  } else {
    NULL
  }

  cov_arrays <- list()
  for (cov in covariates) {
    c_arr <- .prophet_coerce_num(df[[cov]], label = sub_view$display_name(cov),
                                 meta = col_meta(cov), allow_na = FALSE, option = "covariates")
    cov_arrays[[unname(cov_to_safe[[cov]])]] <- c_arr
  }

  y_train_fin <- y_all[hist_mask]
  y_train_fin <- y_train_fin[is.finite(y_train_fin)]
  if (length(y_train_fin) < 2L) {
    jaspNg::jasp_validation_error("Dependent variable must have at least 2 finite training observations.", option = "dependent")
  }
  y_sd <- jaspStatsNg::js_safe_std(y_train_fin)
  if (is.na(y_sd) || y_sd == 0.0) {
    jaspNg::jasp_validation_error("Dependent variable has zero variance in training observations.", option = "dependent")
  }

  for (cov in covariates) {
    c_sd <- jaspStatsNg::js_safe_std(cov_arrays[[unname(cov_to_safe[[cov]])]][hist_mask])
    if (is.na(c_sd) || c_sd == 0.0) {
      jaspNg::jasp_validation_error(
        sprintf("Covariate '%s' has zero variance in training observations.", sub_view$display_name(cov)),
        option = "covariates"
      )
    }
  }

  list(
    y_all      = y_all,
    time_info  = time_info,
    row_ids    = row_ids,
    hist_mask  = hist_mask,
    cp_mask    = cp_mask,
    cap_all    = cap_all,
    floor_all  = floor_all,
    cov_arrays = cov_arrays
  )
}

# Derive the exact expanded design-matrix column names matching `fit$params$beta`
# (1..K) and Stan `beta[1..K]`, in the exact column order constructed by
# `prophet:::make_all_seasonality_features()`:
#   1. Each seasonality in `names(fit$seasonalities)` -> `2 * fourier.order`
#      Fourier columns (`<name>_delim_1 .. <name>_delim_<2*fo>`), covering both
#      custom and auto-enabled built-in seasonalities.
#   2. Any holiday indicator columns (`fit$train.holiday.names`, if present).
#   3. Each extra regressor in `names(fit$extra_regressors)` -> 1 column (`<name>`).
#   4. Fallback `"zeros"` when the model has no seasonalities, holidays, or regressors.
# Verified against `fit$train.component.cols` (whose rows 1..K index `beta` columns)
# and `ncol(fit$params$beta)`.
.prophet_beta_names <- function(fit) {
  tcc <- fit$train.component.cols
  if (is.null(tcc) || nrow(tcc) == 0L) return(character(0))
  n_rows <- nrow(tcc)

  seas_cols <- character(0)
  for (nm in names(fit$seasonalities)) {
    fo <- as.integer(fit$seasonalities[[nm]]$fourier.order)
    if (!is.na(fo) && fo > 0L) {
      idx_start <- length(seas_cols) + 1L
      idx_end   <- length(seas_cols) + 2L * fo
      if (idx_end > n_rows || !(nm %in% colnames(tcc)) ||
          !all(as.integer(tcc[seq.int(idx_start, idx_end), nm]) == 1L)) {
        stop(
          sprintf(
            "Internal error: seasonality '%s' columns [%d:%d] disagree with train.component.cols.",
            nm, idx_start, idx_end
          ),
          call. = FALSE
        )
      }
      seas_cols <- c(seas_cols, paste(nm, seq_len(2L * fo), sep = "_delim_"))
    }
  }

  reg_cols <- names(fit$extra_regressors) %||% character(0)

  n_hol <- n_rows - length(seas_cols) - length(reg_cols)
  hol_cols <- character(0)
  if (n_hol > 0L && !is.null(fit$train.holiday.names) && length(fit$train.holiday.names) > 0L) {
    hol_idx <- seq.int(length(seas_cols) + 1L, length(seas_cols) + n_hol)
    hol_cols <- vapply(hol_idx, function(i) {
      row_vals  <- as.integer(unlist(tcc[i, , drop = FALSE], use.names = FALSE))
      row_comps <- colnames(tcc)[which(row_vals == 1L)]
      matched   <- intersect(fit$train.holiday.names, row_comps)
      if (length(matched) >= 1L) paste0(matched[1L], "_delim_", i) else paste0("holiday_delim_", i)
    }, character(1L))
  }

  beta_names <- c(seas_cols, hol_cols, reg_cols)
  if (length(beta_names) == 0L && n_rows == 1L && "zeros" %in% colnames(tcc)) {
    beta_names <- "zeros"
  }

  if (length(beta_names) != n_rows) {
    stop(
      sprintf(
        "Internal error: derived %d beta column name(s), expected %d from train.component.cols.",
        length(beta_names), n_rows
      ),
      call. = FALSE
    )
  }
  if (!is.null(fit$params$beta) && ncol(fit$params$beta) != n_rows) {
    stop(
      sprintf(
        "Internal error: params$beta has %d column(s), expected %d from train.component.cols.",
        ncol(fit$params$beta), n_rows
      ),
      call. = FALSE
    )
  }
  for (rnm in reg_cols) {
    j_col <- match(rnm, beta_names)
    if (is.na(j_col) || !(rnm %in% colnames(tcc)) || !identical(as.integer(tcc[j_col, rnm]), 1L)) {
      stop(
        sprintf(
          "Internal error: regressor '%s' beta index %s disagrees with train.component.cols.",
          rnm, as.character(j_col)
        ),
        call. = FALSE
      )
    }
  }
  beta_names
}

.prophet_fit_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    prepared,
    growth,
    use_cap_col,
    use_floor_col,
    const_cap,
    const_floor,
    use_manual_cp,
    max_changepoints,
    changepoint_range,
    changepoint_prior_scale,
    yearly_seasonality,
    weekly_seasonality,
    daily_seasonality,
    seasonalities_spec,
    regressors_spec,
    estimation,
    mcmc_samples,
    set_seed,
    seed) {

  jaspNg::jasp_check_cancelled()

  hist_mask <- prepared$hist_mask
  ds_all    <- prepared$time_info$ds_posix
  fit_dat   <- data.frame(ds = ds_all, y = prepared$y_all)

  cp <- if (isTRUE(use_manual_cp) && !is.null(prepared$cp_mask)) {
    ds_all[prepared$cp_mask & hist_mask]
  } else {
    NULL
  }

  if (identical(growth, "logistic")) {
    fit_dat$cap   <- if (isTRUE(use_cap_col) && !is.null(prepared$cap_all)) prepared$cap_all else rep(as.double(const_cap), nrow(fit_dat))
    fit_dat$floor <- if (isTRUE(use_floor_col) && !is.null(prepared$floor_all)) prepared$floor_all else rep(as.double(const_floor), nrow(fit_dat))
  }

  is_mcmc <- identical(estimation, "mcmc")
  mod <- prophet::prophet(
    growth                  = growth,
    changepoints            = cp,
    n.changepoints          = as.integer(max_changepoints),
    changepoint.range       = as.double(changepoint_range),
    changepoint.prior.scale = as.double(changepoint_prior_scale),
    yearly.seasonality      = yearly_seasonality,
    weekly.seasonality      = weekly_seasonality,
    daily.seasonality       = daily_seasonality,
    mcmc.samples            = if (is_mcmc) as.integer(mcmc_samples) else 0L,
    interval.width          = 0.80,
    uncertainty.samples     = if (is_mcmc) 1L else 0L,
    fit                     = FALSE
  )

  for (reg in regressors_spec) {
    mod <- prophet::add_regressor(
      m = mod, name = reg$safe, prior.scale = reg$prior_scale,
      standardize = reg$standardize, mode = reg$mode
    )
    fit_dat[[reg$safe]] <- prepared$cov_arrays[[reg$safe]]
  }
  for (seas in seasonalities_spec) {
    mod <- prophet::add_seasonality(
      m = mod, name = seas$name, period = seas$period_days,
      fourier.order = seas$fourier_order, prior.scale = seas$prior_scale, mode = seas$mode
    )
  }

  fit_dat <- fit_dat[hist_mask, , drop = FALSE]
  fit_res <- .prophet_run_guarded(
    if (is_mcmc) {
      prophet::fit.prophet(m = mod, df = fit_dat, cores = 1L, refresh = 0L, show_messages = FALSE)
    } else {
      prophet::fit.prophet(m = mod, df = fit_dat, refresh = 0L)
    },
    single_core      = TRUE,
    capture_warnings = TRUE,
    set_seed         = set_seed,
    seed             = seed
  )

  fit <- fit_res$value
  draws_array <- NULL
  n_divergent <- 0L

  if (is_mcmc && !is.null(fit$stan.fit)) {
    avail_pars <- tryCatch(fit$stan.fit@model_pars, error = function(e) character(0))
    want_pars  <- intersect(c("k", "m", "sigma_obs", "delta", "beta"), avail_pars)
    if (length(want_pars) > 0L) {
      draws_array <- rstan::extract(fit$stan.fit, pars = want_pars, permuted = FALSE, inc_warmup = FALSE)
    }
    sp <- tryCatch(rstan::get_sampler_params(fit$stan.fit, inc_warmup = FALSE), error = function(e) NULL)
    if (is.list(sp) && length(sp) > 0L) {
      n_divergent <- as.integer(sum(vapply(sp, function(ch) {
        if (is.matrix(ch) && "divergent__" %in% colnames(ch)) sum(ch[, "divergent__"] > 0) else 0
      }, numeric(1L))))
    }
  }

  # Strip C++ stanfit external pointer & any captured formula/closure environments for safe CAS!
  fit$stan.fit <- NULL
  fit <- jaspNg::jasp_strip_model_env(fit)

  beta_names <- .prophet_beta_names(fit)

  out <- list(
    model         = fit,
    estimation    = estimation,
    draws_array   = draws_array,
    n_divergent   = n_divergent,
    warnings      = fit_res$warnings,
    feature_names = beta_names,
    beta_names    = beta_names
  )

  if (jaspNg::jasp_has_externalptr(out)) {
    stop("Internal error: fitted Prophet CAS bundle unexpectedly contains an external pointer.", call. = FALSE)
  }
  out
}

.prophet_predict_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    fit_bundle,
    prepared,
    prediction_type,
    periodical_number,
    periodical_unit,
    nonperiodical_start,
    nonperiodical_end,
    nonperiodical_unit,
    use_cap_col,
    use_floor_col,
    const_cap,
    const_floor,
    interval_width,
    uncertainty_samples,
    set_seed,
    seed) {

  jaspNg::jasp_check_cancelled()

  mod <- fit_bundle$model
  time_info <- prepared$time_info

  if (identical(prediction_type, "periodicalPrediction")) {
    n_per <- as.integer(periodical_number)
    if (n_per > 0L) {
      if (isTRUE(time_info$is_date)) {
        fut_dat <- prophet::make_future_dataframe(
          m = mod, periods = n_per, freq = periodical_unit, include_history = TRUE
        )
      } else {
        hist_t <- .prophet_ds_to_display(mod$history.dates, time_info)
        dt     <- jaspNg::jasp_infer_period_seconds(hist_t, default = 1.0)
        fut_ep <- time_info$ds_origin_sec + (max(hist_t) + seq_len(n_per) * dt - time_info$t_origin) * time_info$scale_sec_per_unit
        all_ds <- c(as.POSIXct(mod$history.dates, tz = "GMT"), as.POSIXct(fut_ep, origin = "1970-01-01", tz = "GMT"))
        attr(all_ds, "tzone") <- "GMT"
        fut_dat <- data.frame(ds = all_ds)
      }
    } else {
      fut_dat <- data.frame(ds = mod$history.dates)
    }
  } else {
    bounds <- .prophet_parse_nonperiodical_bounds(nonperiodical_start, nonperiodical_end, time_info, require_both = TRUE)
    seq_ep <- if (isTRUE(time_info$is_date)) {
      jaspNg::jasp_make_range_sequence(bounds$start$epoch, bounds$end$epoch, nonperiodical_unit)
    } else {
      step_days <- unname(jaspNg::JASP_UNIT_TO_DAYS[[nonperiodical_unit]] %||% 1.0)
      seq_t <- seq(from = bounds$start$display, to = bounds$end$display, by = step_days)
      time_info$ds_origin_sec + (seq_t - time_info$t_origin) * time_info$scale_sec_per_unit
    }
    fut_dat <- data.frame(ds = as.POSIXct(seq_ep, origin = "1970-01-01", tz = "GMT"))
  }

  # Match future timestamps against full dataset timestamps (rounded to nearest millisecond)
  ds_key    <- function(x) sprintf("%.0f", as.numeric(as.POSIXct(x, tz = "GMT")) * 1000.0)
  idx_match <- match(ds_key(fut_dat$ds), ds_key(time_info$ds_posix))

  if (identical(mod$growth, "logistic")) {
    attach_bound <- function(use_col, col_vals, const_val, label, opt_name) {
      if (isTRUE(use_col) && !is.null(col_vals)) {
        if (anyNA(idx_match)) {
          jaspNg::jasp_validation_error(
            sprintf("When '%s' is used in the model, predictions cannot be carried out unless '%s' is also supplied for the predicted period.", label, label),
            option = opt_name
          )
        }
        return(col_vals[idx_match])
      }
      rep(as.double(const_val), nrow(fut_dat))
    }
    fut_dat$cap   <- attach_bound(use_cap_col, prepared$cap_all, const_cap, "Carrying Capacity", "carryingCapacity")
    fut_dat$floor <- attach_bound(use_floor_col, prepared$floor_all, const_floor, "Saturating Minimum", "minimum")
  }

  reg_names <- names(mod$extra_regressors)
  if (length(reg_names) > 0L) {
    if (anyNA(idx_match)) {
      jaspNg::jasp_validation_error(
        paste0(
          "When 'Covariates' are used in the model, predictions cannot be carried out ",
          "unless the covariates are also observed for the predicted period."
        ),
        option = "covariates"
      )
    }
    for (rnm in reg_names) fut_dat[[rnm]] <- prepared$cov_arrays[[rnm]][idx_match]
  }

  mod$interval.width      <- as.double(interval_width)
  mod$uncertainty.samples <- if (identical(fit_bundle$estimation, "mcmc")) 1L else as.integer(uncertainty_samples)

  pred <- .prophet_run_guarded(
    stats::predict(mod, fut_dat),
    single_core      = FALSE,
    capture_warnings = FALSE,
    set_seed         = set_seed,
    seed             = seed
  )

  for (base_col in c("yhat", "trend")) {
    for (suf in c("_lower", "_upper")) {
      nm <- paste0(base_col, suf)
      if (!(nm %in% names(pred))) pred[[nm]] <- pred[[base_col]]
    }
  }
  pred$isChangepoint <- ds_key(pred$ds) %in% ds_key(mod$changepoints)
  as.data.frame(pred, stringsAsFactors = FALSE)
}

.prophet_seasonality_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    fit_bundle,
    seas_name,
    period_raw,
    unit,
    interval_width,
    set_seed,
    seed) {

  jaspNg::jasp_check_cancelled()

  mod <- fit_bundle$model
  start_ds <- if (period_raw > 3.0 && identical(unit, "years")) {
    as.POSIXct(mod$history.dates[1L], tz = "GMT")
  } else {
    as.POSIXct("2018-01-01 00:00:00", tz = "GMT")
  }

  n_steps <- max(1L, as.integer(round(period_raw)))
  ds_grid <- if (n_steps < 60L) {
    total_sec <- as.double(period_raw) * unname(jaspNg::JASP_UNIT_TO_DAYS[[unit]] %||% 1.0) * 86400.0
    start_ep  <- as.numeric(start_ds)
    as.POSIXct(seq(start_ep, start_ep + total_sec, length.out = 65L), origin = "1970-01-01", tz = "GMT")
  } else {
    seq(from = start_ds, by = unit, length.out = n_steps + 1L)
  }

  fut_dat <- data.frame(ds = ds_grid)
  if (identical(mod$growth, "logistic")) {
    fut_dat$cap <- rep(1.0, nrow(fut_dat))
    if (isTRUE(mod$logistic.floor)) fut_dat$floor <- rep(0.0, nrow(fut_dat))
  }
  for (rnm in names(mod$extra_regressors)) fut_dat[[rnm]] <- rep(0.0, nrow(fut_dat))

  mod$interval.width      <- as.double(interval_width)
  mod$uncertainty.samples <- if (identical(fit_bundle$estimation, "mcmc")) 1L else 0L

  pred <- .prophet_run_guarded(
    stats::predict(mod, fut_dat),
    single_core      = FALSE,
    capture_warnings = FALSE,
    set_seed         = set_seed,
    seed             = seed
  )

  vals <- as.double(pred[[seas_name]])
  lo_c <- paste0(seas_name, "_lower")
  hi_c <- paste0(seas_name, "_upper")
  list(
    ds_epochs = as.numeric(as.POSIXct(pred$ds, tz = "GMT")),
    values    = vals,
    lower     = if (lo_c %in% names(pred)) as.double(pred[[lo_c]]) else vals,
    upper     = if (hi_c %in% names(pred)) as.double(pred[[hi_c]]) else vals
  )
}

.prophet_cv_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(
    fit_bundle,
    horizon,
    unit,
    period,
    initial,
    interval_width,
    uncertainty_samples,
    set_seed,
    seed) {

  jaspNg::jasp_check_cancelled()

  mod <- fit_bundle$model
  mod$interval.width      <- as.double(interval_width)
  mod$uncertainty.samples <- if (identical(fit_bundle$estimation, "mcmc")) 1L else as.integer(uncertainty_samples)

  cv_res <- .prophet_run_guarded(
    prophet::cross_validation(
      model   = mod,
      horizon = as.numeric(horizon),
      units   = unit,
      period  = as.numeric(period),
      initial = as.numeric(initial)
    ),
    single_core      = TRUE,
    capture_warnings = TRUE,
    set_seed         = set_seed,
    seed             = seed
  )

  list(cv = as.data.frame(cv_res$value, stringsAsFactors = FALSE), warnings = cv_res$warnings)
}

# ── MCMC Posterior Summary & Table Schema Helpers ─────────────────────────────

.prophet_monitor_summary <- function(draws_array, ci_level) {
  if (is.null(draws_array)) return(NULL)
  alpha <- (1.0 - as.double(ci_level)) / 2.0
  mon <- jaspNg::jasp_with_sandbox_guards(
    as.data.frame(rstan::monitor(draws_array, warmup = 0L, probs = c(alpha, 1.0 - alpha), print = FALSE)),
    single_core = FALSE, null_device = FALSE, quiet = TRUE, suppress_warnings = TRUE
  )
  q_cols <- grep("%$", colnames(mon), value = TRUE)
  data.frame(
    mean     = as.double(mon[["mean"]]),
    sd       = as.double(mon[["sd"]]),
    lower    = as.double(mon[[q_cols[1L]]]),
    upper    = as.double(mon[[q_cols[length(q_cols)]]]),
    rhat     = as.double(mon[["Rhat"]]),
    bulk_ess = as.double(mon[["Bulk_ESS"]]),
    tail_ess = as.double(mon[["Tail_ESS"]]),
    row.names = rownames(mon),
    stringsAsFactors = FALSE
  )
}

.prophet_perf_metrics <- function(cv_df, metrics, rolling_window = 0) {
  jaspNg::jasp_with_sandbox_guards(
    prophet::performance_metrics(df = cv_df, metrics = metrics, rolling_window = rolling_window),
    single_core = FALSE, null_device = FALSE, quiet = TRUE, suppress_warnings = TRUE
  )
}

.prophet_map_summary_cols <- function() {
  list(
    jaspNg::jasp_col("k", "Growth rate (k)", "number"),
    jaspNg::jasp_col("m", "Offset (m)", "number"),
    jaspNg::jasp_col("sigmaObs", "Residual SD (\u03C3)", "number")
  )
}

.prophet_mcmc_summary_cols <- function(ci_pct, lead_cols = list(), include_diag = TRUE, stat_overtitle = NULL) {
  ov_ci <- sprintf("%d%% CI", as.integer(ci_pct))
  c(
    lead_cols,
    list(
      jaspNg::jasp_col("mean", "Mean", "number", overtitle = stat_overtitle),
      jaspNg::jasp_col("sd", "SD", "number", overtitle = stat_overtitle),
      jaspNg::jasp_col("lowerCri", "Lower", "number", overtitle = ov_ci),
      jaspNg::jasp_col("upperCri", "Upper", "number", overtitle = ov_ci)
    ),
    if (isTRUE(include_diag)) list(
      jaspNg::jasp_col("rhat", "R-hat", "number"),
      jaspNg::jasp_col("bulkEss", "ESS (bulk)", "int"),
      jaspNg::jasp_col("tailEss", "ESS (tail)", "int")
    )
  )
}

.prophet_mcmc_row <- function(rm, lead = list(), include_diag = TRUE) {
  stat_fields <- if (!is.null(rm)) {
    c(
      list(
        mean     = jaspNg::jasp_cell_num(rm$mean),
        sd       = jaspNg::jasp_cell_num(rm$sd),
        lowerCri = jaspNg::jasp_cell_num(rm$lower),
        upperCri = jaspNg::jasp_cell_num(rm$upper)
      ),
      if (isTRUE(include_diag)) list(
        rhat    = jaspNg::jasp_cell_num(rm$rhat),
        bulkEss = jaspNg::jasp_cell_int(rm$bulk_ess),
        tailEss = jaspNg::jasp_cell_int(rm$tail_ess)
      )
    )
  } else {
    c(
      list(mean = NULL, sd = NULL, lowerCri = NULL, upperCri = NULL),
      if (isTRUE(include_diag)) list(rhat = NULL, bulkEss = NULL, tailEss = NULL)
    )
  }
  c(lead, stat_fields)
}

.prophet_cap_first <- function(s) paste0(toupper(substr(s, 1L, 1L)), substring(s, 2L))

# ── Main Exported Analysis (`Prophet`) ────────────────────────────────────────

#' Meta Prophet Time Series Forecasting (`jaspProphetNg`).
#' @export
Prophet <- jaspNg::jasp_analysis(
  "Prophet",
  options    = ProphetOptions,
  input_mode = "single"
) %jasp% function(data, opts) {

  report <- jaspNg::jasp_report()

  dep_col  <- jaspNg::jasp_cell_str(opts$dependent, default = "")
  time_col <- jaspNg::jasp_cell_str(opts$time, default = "")
  cap_col  <- if (identical(opts$growth, "logistic")) jaspNg::jasp_cell_str(opts$carrying_capacity, default = "") else ""
  fl_col   <- if (identical(opts$growth, "logistic")) jaspNg::jasp_cell_str(opts$minimum, default = "") else ""
  cp_col   <- jaspNg::jasp_cell_str(opts$changepoints, default = "")
  hist_col <- jaspNg::jasp_cell_str(opts$history_indicator, default = "")
  cov_cols <- unique(as.character(opts$covariates %||% character(0)))
  cov_cols <- cov_cols[!is.na(cov_cols) & nzchar(cov_cols)]

  ready <- nzchar(dep_col) && nzchar(time_col) && (
    !identical(opts$growth, "logistic") ||
      nzchar(cap_col) || opts$logistic_growth_carrying_capacity != opts$logistic_growth_saturating_min
  )

  ci_pct <- as.integer(round(as.double(opts$ci_level) * 100.0))
  cit_fn <- jaspNg::jasp_footnote("fn_cit", .PROPHET_CITATION)

  if (!isTRUE(ready)) {
    if (identical(opts$estimation, "mcmc")) {
      report$table(
        "model_summary",
        "Posterior Summary Table",
        columns   = .prophet_mcmc_summary_cols(ci_pct, list(jaspNg::jasp_col("par", "Parameter", "string"))),
        rows      = list(),
        footnotes = list(
          jaspNg::jasp_footnote(
            "fn_mcmc_hint",
            paste0(
              "Prophet might need a long time to compute the results. You can try it first with fewer ",
              "MCMC samples to see if it works and if you specified the model correctly ",
              "(e.g., set 'Samples = 10' in the 'Model' section)."
            )
          ),
          cit_fn
        )
      )
    } else {
      report$table("model_summary", "Parameter Estimates Table",
                   columns = .prophet_map_summary_cols(), rows = list(), footnotes = list(cit_fn))
    }
    return(report)
  }

  # Project ONLY the columns needed by this analysis
  needed_cols <- unique(c(dep_col, time_col, cp_col, cap_col, fl_col, hist_col, cov_cols))
  needed_cols <- needed_cols[nzchar(needed_cols)]
  sub <- data$select(needed_cols)

  dep_label  <- data$display_name(dep_col)
  time_label <- data$display_name(time_col)
  cov_labels <- stats::setNames(
    vapply(cov_cols, function(c) data$display_name(c), character(1L), USE.NAMES = FALSE),
    cov_cols
  )

  # Deterministic D11-safe ASCII aliases for extra regressors
  cov_alias <- jaspNg::jasp_alias_map(cov_cols, prefix = "cov")

  # Step 1: Prepare & validate data
  prepared <- .prophet_prepare_step(
    sub_view         = sub,
    dependent        = dep_col,
    time_col         = time_col,
    changepoints_col = cp_col,
    cap_col          = cap_col,
    floor_col        = fl_col,
    hist_col         = hist_col,
    covariates       = cov_cols,
    cov_to_safe      = cov_alias$to_safe
  )

  .prophet_validate_logistic_bounds(opts, prepared)
  seas_specs <- .prophet_build_seasonality_specs(opts)
  reg_specs  <- .prophet_build_regressor_specs(opts, cov_alias)

  # Validate nonperiodical prediction date bounds early if supplied
  if (identical(opts$prediction_type, "nonperiodicalPrediction")) {
    .prophet_parse_nonperiodical_bounds(
      opts$nonperiodical_prediction_start, opts$nonperiodical_prediction_end,
      prepared$time_info, require_both = FALSE
    )
  }

  # Step 2: Fit Prophet model (cached independently of display/CI/prediction/plot options!)
  fit_bundle <- tryCatch(
    .prophet_fit_step(
      prepared                = prepared,
      growth                  = opts$growth,
      use_cap_col             = nzchar(cap_col),
      use_floor_col           = nzchar(fl_col),
      const_cap               = as.double(opts$logistic_growth_carrying_capacity),
      const_floor             = as.double(opts$logistic_growth_saturating_min),
      use_manual_cp           = nzchar(cp_col),
      max_changepoints        = as.integer(opts$max_changepoints),
      changepoint_range       = as.double(opts$changepoint_range),
      changepoint_prior_scale = as.double(opts$changepoint_prior_scale),
      yearly_seasonality      = .prophet_normalize_builtin_seasonality(opts$yearly_seasonality),
      weekly_seasonality      = .prophet_normalize_builtin_seasonality(opts$weekly_seasonality),
      daily_seasonality       = .prophet_normalize_builtin_seasonality(opts$daily_seasonality),
      seasonalities_spec      = seas_specs,
      regressors_spec         = reg_specs,
      estimation              = opts$estimation,
      mcmc_samples            = as.integer(opts$mcmc_samples),
      set_seed                = isTRUE(opts$set_seed),
      seed                    = as.integer(opts$seed)
    ),
    error = function(e) {
      if (inherits(e, "jasp_validation_error") || inherits(e, "jasp_cancelled_error")) stop(e)
      report$callout(
        "fit_error",
        sprintf(
          paste0(
            "Prophet failed to compute any results. Check whether the model specification is plausible. ",
            "Internal error message from 'prophet': %s"
          ),
          conditionMessage(e)
        ),
        level = "error",
        title = "Model Estimation Error"
      )
      NULL
    }
  )

  if (is.null(fit_bundle)) return(report)

  mod       <- fit_bundle$model
  time_info <- prepared$time_info
  is_mcmc   <- identical(opts$estimation, "mcmc")
  mon_df    <- if (is_mcmc) .prophet_monitor_summary(fit_bundle$draws_array, opts$ci_level) else NULL

  # ── 1. History Plot ─────────────────────────────────────────────────────────
  if (isTRUE(opts$history_plot)) {
    h_mask <- prepared$hist_mask
    tryCatch({
      h_range <- .prophet_parse_optional_range(
        opts$history_plot_range, opts$history_plot_start, opts$history_plot_end, time_info
      )
      report$plot(
        "history_plot", "History Plot",
        .prophet_plot_history(
          t_display  = time_info$t_display[h_mask],
          y          = prepared$y_all[h_mask],
          row_ids    = prepared$row_ids[h_mask],
          is_date    = time_info$is_date,
          time_meta  = time_info$time_meta,
          time_label = time_label,
          dep_label  = dep_label,
          plot_type  = opts$history_plot_type,
          x_range    = h_range
        )
      )
    }, error = function(e) {
      report$callout("history_plot_error", conditionMessage(e), level = "error", title = "History Plot")
    })
  }

  # ── 2. Model Summary Table (MAP or MCMC) ───────────────────────────────────
  t_scale_sec <- as.numeric(mod$t.scale, units = "secs")
  summary_fns <- c(
    list(
      jaspNg::jasp_footnote(
        "fn_scale",
        sprintf(
          "Parameters are estimated on Prophet's internal scaled coordinates (y_scale = %.4g, t_scale = %.4g days).",
          as.double(mod$y.scale), t_scale_sec / 86400.0
        )
      ),
      cit_fn
    ),
    if (is_mcmc && fit_bundle$n_divergent > 0L) list(jaspNg::jasp_footnote(
      "fn_div",
      sprintf(
        "Stan reported %d divergent transition(s) after warmup; consider increasing MCMC samples or adjusting priors.",
        fit_bundle$n_divergent
      )
    )),
    as.list(fit_bundle$warnings)
  )

  base_export <- list(
    estimation    = opts$estimation,
    growth        = opts$growth,
    yScale        = as.double(mod$y.scale),
    tScaleSeconds = t_scale_sec
  )

  if (!is_mcmc) {
    k_val   <- jaspNg::jasp_cell_num(mod$params$k[1L])
    m_val   <- jaspNg::jasp_cell_num(mod$params$m[1L])
    sig_val <- jaspNg::jasp_cell_num(mod$params$sigma_obs[1L])
    report$table(
      "model_summary",
      "Parameter Estimates Table",
      columns   = .prophet_map_summary_cols(),
      rows      = list(list(k = k_val, m = m_val, sigmaObs = sig_val)),
      footnotes = summary_fns,
      export    = c(base_export, list(k = k_val, m = m_val, sigmaObs = sig_val))
    )
  } else {
    par_keys   <- c("k", "m", "sigma_obs")
    par_labels <- c("Growth rate (k)", "Offset (m)", "Residual SD (\u03C3)")
    mcmc_rows  <- lapply(seq_along(par_keys), function(pi) {
      .prophet_mcmc_row(mon_df[par_keys[pi], , drop = FALSE], lead = list(par = par_labels[pi]))
    })
    export_pars <- stats::setNames(lapply(par_keys, function(pk) {
      rm <- mon_df[pk, , drop = FALSE]
      list(
        mean    = jaspNg::jasp_cell_num(rm$mean),
        sd      = jaspNg::jasp_cell_num(rm$sd),
        lower   = jaspNg::jasp_cell_num(rm$lower),
        upper   = jaspNg::jasp_cell_num(rm$upper),
        rhat    = jaspNg::jasp_cell_num(rm$rhat),
        bulkEss = jaspNg::jasp_cell_int(rm$bulk_ess),
        tailEss = jaspNg::jasp_cell_int(rm$tail_ess)
      )
    }), par_keys)

    report$table(
      "model_summary",
      "Posterior Summary Table",
      columns   = .prophet_mcmc_summary_cols(ci_pct, list(jaspNg::jasp_col("par", "Parameter", "string"))),
      rows      = mcmc_rows,
      footnotes = summary_fns,
      export    = c(base_export, list(k = export_pars[["k"]], m = export_pars[["m"]], sigmaObs = export_pars[["sigma_obs"]]))
    )
  }

  # Optional Covariate Estimates / Posterior Summary Table
  if (length(reg_specs) > 0L) {
    beta_names <- fit_bundle$beta_names
    cov_lead_cols <- list(
      jaspNg::jasp_col("covariate", "Covariate", "string"),
      jaspNg::jasp_col("mode", "Mode", "string")
    )
    if (!is_mcmc) {
      beta_mat <- mod$params$beta
      cov_df <- data.frame(
        covariate = vapply(reg_specs, function(r) unname(cov_labels[[r$orig]]), character(1L)),
        mode      = vapply(reg_specs, function(r) .prophet_cap_first(r$mode), character(1L)),
        beta      = vapply(reg_specs, function(r) {
          j_col <- match(r$safe, beta_names)
          if (!is.na(j_col) && j_col <= ncol(beta_mat)) as.double(beta_mat[1L, j_col]) else NA_real_
        }, double(1L)),
        stringsAsFactors = FALSE
      )
      report$table(
        "covariate_summary",
        "Covariate Estimates Table",
        columns = c(cov_lead_cols, list(jaspNg::jasp_col("beta", "Coefficient (\u03B2)", "number"))),
        rows    = jaspNg::jasp_df_to_rows(cov_df)
      )
    } else if (!is.null(mon_df)) {
      cov_rows <- lapply(reg_specs, function(reg) {
        j_col <- match(reg$safe, beta_names)
        b_key <- if (!is.na(j_col)) sprintf("beta[%d]", j_col) else ""
        rm    <- if (nzchar(b_key) && b_key %in% rownames(mon_df)) mon_df[b_key, , drop = FALSE] else NULL
        .prophet_mcmc_row(rm, lead = list(covariate = unname(cov_labels[[reg$orig]]), mode = .prophet_cap_first(reg$mode)))
      })
      report$table(
        "covariate_summary",
        "Covariate Posterior Summary Table",
        columns = .prophet_mcmc_summary_cols(ci_pct, cov_lead_cols),
        rows    = cov_rows
      )
    }
  }

  # ── 3. Changepoint Table ────────────────────────────────────────────────────
  has_real_cps <- length(mod$changepoints) > 0L && as.integer(mod$n.changepoints) > 0L
  if (isTRUE(opts$change_point_table)) {
    cp_strs <- if (has_real_cps) .prophet_format_ds_table(mod$changepoints, time_info) else character(0)
    cp_fns  <- c(
      if (!has_real_cps) list(jaspNg::jasp_footnote("fn_no_cp", "No changepoints were estimated for this model.")),
      list(cit_fn)
    )

    if (!is_mcmc) {
      cp_df <- data.frame(
        ds    = cp_strs,
        delta = if (has_real_cps) as.double(mod$params$delta[1L, seq_along(cp_strs)]) else numeric(0),
        stringsAsFactors = FALSE
      )
      report$table(
        "changepoint_table",
        "Changepoint Estimates Table",
        columns = list(
          jaspNg::jasp_col("ds", "Changepoint", "string"),
          jaspNg::jasp_col("delta", "Change in growth rate (\u03B4)", "number")
        ),
        rows      = jaspNg::jasp_df_to_rows(cp_df),
        footnotes = cp_fns
      )
    } else {
      cp_rows <- list()
      if (has_real_cps && !is.null(mon_df)) {
        d_rows <- mon_df[startsWith(rownames(mon_df), "delta"), , drop = FALSE]
        cp_rows <- lapply(seq_len(min(length(cp_strs), nrow(d_rows))), function(i) {
          .prophet_mcmc_row(d_rows[i, , drop = FALSE], lead = list(ds = cp_strs[i]), include_diag = FALSE)
        })
      }
      report$table(
        "changepoint_table",
        "Changepoint Posterior Summary Table",
        columns = .prophet_mcmc_summary_cols(
          ci_pct,
          lead_cols      = list(jaspNg::jasp_col("ds", "Changepoint", "string")),
          include_diag   = FALSE,
          stat_overtitle = "Change in growth rate (\u03B4)"
        ),
        rows      = cp_rows,
        footnotes = cp_fns
      )
    }
  }

  # ── 4. Predictions & Sandbox-Safe Live Output Dataset ──────────────────────
  has_periodical_pred <- identical(opts$prediction_type, "periodicalPrediction") &&
    (as.integer(opts$periodical_prediction_number) > 0L || isTRUE(opts$save_predictions))
  has_nonperiodical_pred <- identical(opts$prediction_type, "nonperiodicalPrediction") &&
    nzchar(trimws(opts$nonperiodical_prediction_start)) &&
    nzchar(trimws(opts$nonperiodical_prediction_end))

  pred_df  <- NULL
  pred_err <- NULL
  if (isTRUE(has_periodical_pred) || isTRUE(has_nonperiodical_pred)) {
    pred_df <- tryCatch(
      .prophet_predict_step(
        fit_bundle          = fit_bundle,
        prepared            = prepared,
        prediction_type     = opts$prediction_type,
        periodical_number   = as.integer(opts$periodical_prediction_number),
        periodical_unit     = opts$periodical_prediction_unit,
        nonperiodical_start = trimws(opts$nonperiodical_prediction_start),
        nonperiodical_end   = trimws(opts$nonperiodical_prediction_end),
        nonperiodical_unit  = opts$nonperiodical_prediction_unit,
        use_cap_col         = nzchar(cap_col),
        use_floor_col       = nzchar(fl_col),
        const_cap           = as.double(opts$logistic_growth_carrying_capacity),
        const_floor         = as.double(opts$logistic_growth_saturating_min),
        interval_width      = as.double(opts$prediction_interval_level),
        uncertainty_samples = as.integer(opts$prediction_interval_samples),
        set_seed            = isTRUE(opts$set_seed),
        seed                = as.integer(opts$seed)
      ),
      error = function(e) {
        if (inherits(e, "jasp_validation_error")) stop(e)
        pred_err <<- conditionMessage(e)
        report$callout("prediction_error", pred_err, level = "error", title = "Prediction Error")
        NULL
      }
    )
  }

  if (isTRUE(opts$save_predictions) && !is.null(pred_df)) {
    export_df <- data.frame(
      ds                   = if (isTRUE(time_info$is_date)) .prophet_format_ds_table(pred_df$ds, time_info) else .prophet_ds_to_display(pred_df$ds, time_info),
      trend                = as.double(pred_df$trend),
      trend_lower          = as.double(pred_df$trend_lower),
      trend_upper          = as.double(pred_df$trend_upper),
      yhat                 = as.double(pred_df$yhat),
      yhat_lower           = as.double(pred_df$yhat_lower),
      yhat_upper           = as.double(pred_df$yhat_upper),
      additive_terms       = as.double(pred_df$additive_terms %||% rep(0.0, nrow(pred_df))),
      multiplicative_terms = as.double(pred_df$multiplicative_terms %||% rep(0.0, nrow(pred_df))),
      stringsAsFactors     = FALSE,
      check.names          = FALSE
    )
    for (extra_col in c("cap", "floor", names(mod$seasonalities))) {
      if ((extra_col %in% names(pred_df)) && !(extra_col %in% names(export_df))) {
        export_df[[extra_col]] <- as.double(pred_df[[extra_col]])
      }
    }
    for (reg in reg_specs) {
      clean_r <- unname(cov_labels[[reg$orig]])
      if ((reg$safe %in% names(pred_df)) && !(clean_r %in% names(export_df))) {
        export_df[[clean_r]] <- as.double(pred_df[[reg$safe]])
      }
    }
    col_types <- stats::setNames(
      c(if (isTRUE(time_info$is_date)) "nominal" else "scale", rep("scale", ncol(export_df) - 1L)),
      names(export_df)
    )

    report$output_dataset(
      key          = "predictions",
      title        = jaspNg::jasp_cell_str(opts$predictions_dataset_title, default = "Prophet Predictions"),
      data         = export_df,
      description  = sprintf("Prophet forecast predictions (%d timestamps; %s growth, %s).",
                             nrow(export_df), opts$growth, toupper(opts$estimation)),
      column_types = as.list(col_types),
      commit       = "auto"
    )
  }

  # ── 5. Cross-Validation (Simulated Historical Forecasts) & Evaluation Table ─
  cv_df  <- NULL
  cv_err <- NULL
  if (isTRUE(opts$cross_validation)) {
    cv_out <- tryCatch(
      .prophet_cv_step(
        fit_bundle          = fit_bundle,
        horizon             = as.integer(opts$cross_validation_horizon),
        unit                = opts$cross_validation_unit,
        period              = as.integer(opts$cross_validation_period),
        initial             = as.integer(opts$cross_validation_initial),
        interval_width      = as.double(opts$prediction_interval_level),
        uncertainty_samples = as.integer(opts$prediction_interval_samples),
        set_seed            = isTRUE(opts$set_seed),
        seed                = as.integer(opts$seed)
      ),
      error = function(e) {
        if (inherits(e, "jasp_cancelled_error")) stop(e)
        cv_err <<- conditionMessage(e)
        NULL
      }
    )
    if (!is.null(cv_out)) cv_df <- cv_out$cv
  }

  if (isTRUE(opts$cross_validation) && isTRUE(opts$performance_metrics)) {
    metric_defs <- list(
      list(flag = isTRUE(opts$performance_metrics_mse),  key = "mse",  label = "MSE",  type = "number"),
      list(flag = isTRUE(opts$performance_metrics_rmse), key = "rmse", label = "RMSE", type = "number"),
      list(flag = isTRUE(opts$performance_metrics_mape), key = "mape", label = "MAPE", type = "percent")
    )
    active_defs <- Filter(function(d) d$flag, metric_defs)
    req_metrics <- vapply(active_defs, `[[`, character(1L), "key")
    ev_cols     <- c(
      list(jaspNg::jasp_col("horizon", "Horizon", "number")),
      lapply(active_defs, function(d) jaspNg::jasp_col(d$key, d$label, d$type))
    )

    ev_rows <- list()
    ev_fns  <- list(cit_fn)
    if (!is.null(cv_err)) {
      ev_fns <- c(list(jaspNg::jasp_footnote("fn_cv_err", cv_err)), ev_fns)
    } else if (!is.null(cv_df) && length(req_metrics) > 0L) {
      pm_res <- tryCatch(
        .prophet_perf_metrics(cv_df, metrics = req_metrics, rolling_window = 0),
        error = function(e) {
          ev_fns <<- c(list(jaspNg::jasp_footnote("fn_pm_err", conditionMessage(e))), ev_fns)
          NULL
        }
      )
      if (is.null(pm_res) && identical(req_metrics, "mape")) {
        ev_fns <- c(list(jaspNg::jasp_footnote("fn_mape_zero", "MAPE skipped because observed values are close to 0.")), ev_fns)
      } else if (!is.null(pm_res) && nrow(pm_res) > 0L) {
        if ("mape" %in% req_metrics && !("mape" %in% names(pm_res))) {
          ev_fns <- c(list(jaspNg::jasp_footnote("fn_mape_zero", "MAPE skipped because observed values are close to 0.")), ev_fns)
        }
        ev_df <- data.frame(horizon = as.double(as.numeric(pm_res$horizon, units = opts$cross_validation_unit)))
        for (mk in req_metrics) {
          ev_df[[mk]] <- if (mk %in% names(pm_res)) as.double(pm_res[[mk]]) else rep(NA_real_, nrow(pm_res))
        }
        ev_rows <- jaspNg::jasp_df_to_rows(ev_df)
      }
    }

    report$table(
      "evaluation_table",
      "Simulated Historical Forecasts Table",
      columns   = ev_cols,
      rows      = ev_rows,
      footnotes = ev_fns
    )
  }

  # ── 6. Forecast Plots Section ───────────────────────────────────────────────
  if (isTRUE(opts$forecast_plot_overall) || isTRUE(opts$forecast_plot_trend)) {
    fc_rep <- jaspNg::jasp_report()
    if (is.null(pred_df)) {
      fc_rep$callout(
        "forecast_plots_empty",
        pred_err %||% paste0(
          "Cannot draw forecast plots; no forecasts computed. ",
          "Set 'Number of periods' > 0 or supply a nonperiodical prediction date range."
        ),
        level = "warning",
        title = "Forecast Plots"
      )
    } else {
      h_mask <- prepared$hist_mask
      pred_t <- .prophet_ds_to_display(pred_df$ds, time_info)
      cp_t   <- if (has_real_cps) .prophet_ds_to_display(mod$changepoints, time_info) else numeric(0)

      if (isTRUE(opts$forecast_plot_overall)) {
        tryCatch({
          ov_range <- .prophet_parse_optional_range(
            opts$forecast_plot_overall_range, opts$forecast_plot_overall_start,
            opts$forecast_plot_overall_end, time_info
          )
          fc_rep$plot(
            "forecast_plot_overall", "Overall",
            .prophet_plot_forecast(
              pred_t            = pred_t,
              y_pred            = pred_df$yhat,
              y_lower           = pred_df$yhat_lower,
              y_upper           = pred_df$yhat_upper,
              hist_t            = time_info$t_display[h_mask],
              hist_y            = prepared$y_all[h_mask],
              hist_row_ids      = prepared$row_ids[h_mask],
              changepoints_t    = cp_t,
              is_date           = time_info$is_date,
              time_meta         = time_info$time_meta,
              time_label        = time_label,
              dep_label         = dep_label,
              plot_kind         = "yhat",
              show_data_points  = isTRUE(opts$forecast_plot_overall_data_points),
              show_changepoints = isTRUE(opts$forecast_plot_overall_changepoints),
              cap               = if ("cap" %in% names(pred_df)) pred_df$cap else NULL,
              floor             = if ("floor" %in% names(pred_df)) pred_df$floor else NULL,
              show_cap          = identical(opts$growth, "logistic") && isTRUE(opts$forecast_plot_overall_carrying_capacity),
              show_floor        = identical(opts$growth, "logistic") && isTRUE(opts$forecast_plot_overall_saturating_minimum),
              x_range           = ov_range
            )
          )
        }, error = function(e) {
          fc_rep$callout("forecast_overall_err", conditionMessage(e), level = "error", title = "Overall")
        })
      }

      if (isTRUE(opts$forecast_plot_trend)) {
        tryCatch({
          tr_range <- .prophet_parse_optional_range(
            opts$forecast_plot_trend_range, opts$forecast_plot_trend_start,
            opts$forecast_plot_trend_end, time_info
          )
          fc_rep$plot(
            "forecast_plot_trend", "Trend",
            .prophet_plot_forecast(
              pred_t            = pred_t,
              y_pred            = pred_df$trend,
              y_lower           = pred_df$trend_lower,
              y_upper           = pred_df$trend_upper,
              hist_t            = time_info$t_display[h_mask],
              hist_y            = prepared$y_all[h_mask],
              hist_row_ids      = NULL,
              changepoints_t    = cp_t,
              is_date           = time_info$is_date,
              time_meta         = time_info$time_meta,
              time_label        = time_label,
              dep_label         = dep_label,
              plot_kind         = "trend",
              show_data_points  = FALSE,
              show_changepoints = isTRUE(opts$forecast_plot_trend_changepoints),
              x_range           = tr_range
            )
          )
        }, error = function(e) {
          fc_rep$callout("forecast_trend_err", conditionMessage(e), level = "error", title = "Trend")
        })
      }
    }
    report$section("forecast_plots", "Forecast Plots", fc_rep$to_document()$nodes)
  }

  # ── 7. Seasonality Plots (loop OUTSIDE cached step per seasonality!) ────────
  req_seas_plots <- unique(as.character(opts$seasonality_plots %||% character(0)))
  req_seas_plots <- req_seas_plots[nzchar(req_seas_plots)]
  if (length(req_seas_plots) > 0L && length(mod$seasonalities) > 0L) {
    seas_lookup <- stats::setNames(seas_specs, vapply(seas_specs, `[[`, character(1L), "name"))
    builtin_meta <- list(
      yearly = list(name = "yearly", period_raw = 365.25, unit = "days"),
      weekly = list(name = "weekly", period_raw = 7.0,    unit = "days"),
      daily  = list(name = "daily",  period_raw = 24.0,   unit = "hours")
    )
    for (bnm in names(builtin_meta)) {
      if ((bnm %in% names(mod$seasonalities)) && is.null(seas_lookup[[bnm]])) {
        seas_lookup[[bnm]] <- c(builtin_meta[[bnm]], list(mode = mod$seasonalities[[bnm]]$mode %||% "additive"))
      }
    }

    matched <- Filter(function(nm) !is.null(seas_lookup[[nm]]), req_seas_plots)
    if (length(matched) > 0L) {
      seas_rep <- jaspNg::jasp_report()
      for (si in seq_along(matched)) {
        scfg <- seas_lookup[[matched[si]]]
        s_pred <- .prophet_seasonality_step(
          fit_bundle     = fit_bundle,
          seas_name      = scfg$name,
          period_raw     = scfg$period_raw,
          unit           = scfg$unit,
          interval_width = as.double(opts$prediction_interval_level),
          set_seed       = isTRUE(opts$set_seed),
          seed           = as.integer(opts$seed)
        )
        seas_rep$plot(
          jaspNg::jasp_safe_slug_id("seasonality", scfg$name, idx = si),
          scfg$name,
          .prophet_plot_seasonality(
            ds_epochs  = s_pred$ds_epochs,
            values     = s_pred$values,
            lower      = s_pred$lower,
            upper      = s_pred$upper,
            dep_label  = dep_label,
            period_raw = scfg$period_raw,
            unit       = scfg$unit,
            mode       = scfg$mode
          )
        )
      }
      report$section("seasonality_plots", "Seasonality Plots", seas_rep$to_document()$nodes)
    }
  }

  # ── 8. Covariate Plots ──────────────────────────────────────────────────────
  cov_plot_items <- opts$covariate_plots %||% list()
  if (length(cov_plot_items) > 0L && length(reg_specs) > 0L) {
    reg_by_orig <- stats::setNames(reg_specs, vapply(reg_specs, `[[`, character(1L), "orig"))
    cov_rep <- jaspNg::jasp_report()
    n_added <- 0L
    for (item in cov_plot_items) {
      c_var <- jaspNg::jasp_cell_str(item$variable, default = "")
      if (!nzchar(c_var) || is.null(reg_by_orig[[c_var]])) next
      reg     <- reg_by_orig[[c_var]]
      c_lbl   <- unname(cov_labels[[c_var]])
      n_added <- n_added + 1L
      cov_rep$plot(
        jaspNg::jasp_safe_slug_id("covariate", c_var, idx = n_added),
        c_lbl,
        .prophet_plot_covariate(
          t_display  = time_info$t_display,
          values     = prepared$cov_arrays[[reg$safe]],
          row_ids    = prepared$row_ids,
          is_date    = time_info$is_date,
          time_meta  = time_info$time_meta,
          time_label = time_label,
          cov_label  = c_lbl,
          plot_type  = item$covariate_plots_type %||% "both",
          mode       = reg$mode
        )
      )
    }
    if (n_added > 0L) report$section("covariate_plots", "Covariate Plots", cov_rep$to_document()$nodes)
  }

  # ── 9. Performance Plots (MSE, RMSE, MAPE vs Horizon) ───────────────────────
  if (isTRUE(opts$cross_validation) &&
      (isTRUE(opts$mse_plot) || isTRUE(opts$rmse_plot) || isTRUE(opts$mape_plot))) {
    perf_rep <- jaspNg::jasp_report()
    if (!is.null(cv_err) || is.null(cv_df)) {
      perf_rep$callout("performance_plots_err", cv_err %||% "Cross-validation did not produce results.",
                       level = "error", title = "Performance Plots")
    } else {
      plot_metrics <- list(
        list(flag = isTRUE(opts$mse_plot),  key = "mse",  label = "MSE",  id = "performance_plot_mse",  pct = FALSE),
        list(flag = isTRUE(opts$rmse_plot), key = "rmse", label = "RMSE", id = "performance_plot_rmse", pct = FALSE),
        list(flag = isTRUE(opts$mape_plot), key = "mape", label = "MAPE", id = "performance_plot_mape", pct = TRUE)
      )
      for (pm_spec in Filter(function(p) p$flag, plot_metrics)) {
        pts_df <- tryCatch(.prophet_perf_metrics(cv_df, pm_spec$key, rolling_window = -1), error = function(e) NULL)
        avg_df <- tryCatch(.prophet_perf_metrics(cv_df, pm_spec$key, rolling_window = 0),  error = function(e) NULL)
        if (is.null(pts_df) || is.null(avg_df) || !(pm_spec$key %in% names(pts_df)) || !(pm_spec$key %in% names(avg_df))) {
          perf_rep$callout(
            paste0(pm_spec$id, "_skip"),
            sprintf("%s plot skipped because observed values are close to 0 or insufficient cutoffs.", pm_spec$label),
            level = "warning", title = pm_spec$label
          )
        } else {
          perf_rep$plot(
            pm_spec$id, pm_spec$label,
            .prophet_plot_performance(
              sample_horizon = as.numeric(pts_df$horizon, units = opts$cross_validation_unit),
              sample_values  = pts_df[[pm_spec$key]],
              mean_horizon   = as.numeric(avg_df$horizon, units = opts$cross_validation_unit),
              mean_values    = avg_df[[pm_spec$key]],
              metric_label   = pm_spec$label,
              unit_label     = opts$cross_validation_unit,
              is_percentage  = pm_spec$pct
            )
          )
        }
      }
    }
    report$section("performance_plots", "Performance Plots", perf_rep$to_document()$nodes)
  }

  # ── 10. Parameter Plots (Changepoint Plot & MCMC Posterior Distributions) ──
  show_post <- isTRUE(opts$posterior_plot) && is_mcmc
  if (isTRUE(opts$changepoint_plot) || isTRUE(show_post)) {
    par_rep <- jaspNg::jasp_report()

    if (isTRUE(opts$changepoint_plot)) {
      if (!has_real_cps) {
        par_rep$callout("changepoint_plot_empty", "No changepoints were estimated for this model.",
                        level = "info", title = "Changepoint Plot")
      } else {
        cp_t <- .prophet_ds_to_display(mod$changepoints, time_info)
        deltas_plot <- if (!is_mcmc) {
          as.double(mod$params$delta[1L, seq_along(cp_t)])
        } else {
          as.double(mon_df[startsWith(rownames(mon_df), "delta"), "mean"][seq_along(cp_t)])
        }
        par_rep$plot(
          "changepoint_plot", "Changepoint Plot",
          .prophet_plot_changepoints(
            changepoints_t = cp_t,
            deltas         = deltas_plot,
            is_date        = time_info$is_date,
            time_meta      = time_info$time_meta,
            time_label     = time_label
          )
        )
      }
    }

    if (isTRUE(show_post) && !is.null(mon_df)) {
      post_rep <- jaspNg::jasp_report()
      core_specs <- list(
        list(id = "posterior_k",         title = "Growth rate", label = "Growth rate (k)",   par = "k"),
        list(id = "posterior_m",         title = "Offset",      label = "Offset (m)",        par = "m"),
        list(id = "posterior_sigma_obs", title = "Residual SD", label = "Residual SD (\u03C3)", par = "sigma_obs")
      )
      for (cs in core_specs) {
        rm <- mon_df[cs$par, , drop = FALSE]
        post_rep$plot(
          cs$id, cs$title,
          .prophet_plot_posterior(
            draws       = as.double(mod$params[[cs$par]]),
            param_label = cs$label,
            ci_lower    = as.double(rm$lower),
            ci_upper    = as.double(rm$upper),
            point_est   = as.double(rm$mean),
            ci_level    = as.double(opts$ci_level)
          )
        )
      }
      par_rep$section("posterior_distributions", "Posterior Distributions", post_rep$to_document()$nodes)
    }

    report$section("parameter_plots", "Parameter Plots", par_rep$to_document()$nodes)
  }

  report
}
