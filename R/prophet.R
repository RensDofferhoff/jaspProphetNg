# Core Prophet analysis & content-addressed step DAG (`jaspProphetNg`).
# Powered by Classic CRAN `prophet` + `rstan` with single-core pinning (`cores = 1L`,
# `refresh = 0L`, scoped `options(mc.cores = 1L)`), pointer-free CAS returns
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
  if (n == 0L) {
    jaspNg::jasp_validation_error("Dataset contains no rows.")
  }

  dep_meta  <- tryCatch(sub_view$column_meta(dependent), error = function(e) NULL)
  time_meta <- tryCatch(sub_view$column_meta(time_col), error = function(e) NULL)

  y_all <- .prophet_vec_to_numeric(df[[dependent]], meta = dep_meta, allow_ordinal_labels = FALSE)
  if (any(is.infinite(y_all))) {
    jaspNg::jasp_validation_error("Found infinity in Dependent Variable.", option = "dependent")
  }

  time_info <- .prophet_parse_time(df[[time_col]], time_meta = time_meta, allow_ordinal_labels = TRUE)
  row_ids <- as.integer(df[["__row_id"]])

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

  cap_all <- NULL
  if (nzchar(cap_col)) {
    cap_meta <- tryCatch(sub_view$column_meta(cap_col), error = function(e) NULL)
    cap_all <- .prophet_vec_to_numeric(df[[cap_col]], meta = cap_meta, allow_ordinal_labels = FALSE)
    if (anyNA(cap_all) || any(!is.finite(cap_all))) {
      jaspNg::jasp_validation_error(
        "'Carrying Capacity' contains missing or infinite values.",
        option = "carryingCapacity"
      )
    }
  }

  floor_all <- NULL
  if (nzchar(floor_col)) {
    fl_meta <- tryCatch(sub_view$column_meta(floor_col), error = function(e) NULL)
    floor_all <- .prophet_vec_to_numeric(df[[floor_col]], meta = fl_meta, allow_ordinal_labels = FALSE)
    if (anyNA(floor_all) || any(!is.finite(floor_all))) {
      jaspNg::jasp_validation_error(
        "'Saturating Minimum' contains missing or infinite values.",
        option = "minimum"
      )
    }
  }

  cov_arrays <- list()
  for (cov in covariates) {
    c_meta <- tryCatch(sub_view$column_meta(cov), error = function(e) NULL)
    c_arr <- .prophet_vec_to_numeric(df[[cov]], meta = c_meta, allow_ordinal_labels = FALSE)
    if (anyNA(c_arr) || any(!is.finite(c_arr))) {
      jaspNg::jasp_validation_error(
        sprintf("Covariate '%s' contains missing or infinite values.", sub_view$display_name(cov)),
        option = "covariates"
      )
    }
    safe_nm <- unname(cov_to_safe[[cov]])
    cov_arrays[[safe_nm]] <- c_arr
  }

  y_train <- y_all[hist_mask]
  y_train_fin <- y_train[is.finite(y_train)]
  if (length(y_train_fin) < 2L) {
    jaspNg::jasp_validation_error(
      "Dependent variable must have at least 2 finite training observations.",
      option = "dependent"
    )
  }
  if (is.na(stats::sd(y_train_fin)) || stats::sd(y_train_fin) == 0.0) {
    jaspNg::jasp_validation_error(
      "Dependent variable has zero variance in training observations.",
      option = "dependent"
    )
  }

  for (cov in covariates) {
    safe_nm <- unname(cov_to_safe[[cov]])
    c_tr <- cov_arrays[[safe_nm]][hist_mask]
    if (length(c_tr) < 2L || is.na(stats::sd(c_tr)) || stats::sd(c_tr) == 0.0) {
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
    fit_dat$cap <- if (isTRUE(use_cap_col) && !is.null(prepared$cap_all)) {
      prepared$cap_all
    } else {
      rep(as.double(const_cap), nrow(fit_dat))
    }
    fit_dat$floor <- if (isTRUE(use_floor_col) && !is.null(prepared$floor_all)) {
      prepared$floor_all
    } else {
      rep(as.double(const_floor), nrow(fit_dat))
    }
  }

  is_mcmc <- identical(estimation, "mcmc")
  mcmc_n  <- if (is_mcmc) as.integer(mcmc_samples) else 0L

  mod <- prophet::prophet(
    growth                  = growth,
    changepoints            = cp,
    n.changepoints          = as.integer(max_changepoints),
    changepoint.range       = as.double(changepoint_range),
    changepoint.prior.scale = as.double(changepoint_prior_scale),
    yearly.seasonality      = yearly_seasonality,
    weekly.seasonality      = weekly_seasonality,
    daily.seasonality       = daily_seasonality,
    mcmc.samples            = mcmc_n,
    interval.width          = 0.80,
    uncertainty.samples     = if (is_mcmc) 1L else 0L,
    fit                     = FALSE
  )

  for (reg in regressors_spec) {
    mod <- prophet::add_regressor(
      m           = mod,
      name        = reg$safe,
      prior.scale = reg$prior_scale,
      standardize = reg$standardize,
      mode        = reg$mode
    )
    fit_dat[[reg$safe]] <- prepared$cov_arrays[[reg$safe]]
  }

  for (seas in seasonalities_spec) {
    mod <- prophet::add_seasonality(
      m             = mod,
      name          = seas$name,
      period        = seas$period_days,
      fourier.order = seas$fourier_order,
      prior.scale   = seas$prior_scale,
      mode          = seas$mode
    )
  }

  fit_dat <- fit_dat[hist_mask, , drop = FALSE]

  fit_res <- .prophet_with_single_core(.prophet_with_null_pdf(
    jaspNg::jasp_with_optional_seed(set_seed, seed, {
      .prophet_capture_warnings({
        if (is_mcmc) {
          prophet::fit.prophet(
            m             = mod,
            df            = fit_dat,
            cores         = 1L,
            refresh       = 0L,
            show_messages = FALSE
          )
        } else {
          prophet::fit.prophet(
            m       = mod,
            df      = fit_dat,
            refresh = 0L
          )
        }
      })
    })
  ))

  fit <- fit_res$value
  diag_warnings <- fit_res$warnings
  draws_array <- NULL
  n_divergent <- 0L

  if (is_mcmc && !is.null(fit$stan.fit)) {
    avail_pars <- tryCatch(fit$stan.fit@model_pars, error = function(e) character(0))
    want_pars <- intersect(c("k", "m", "sigma_obs", "delta", "beta"), avail_pars)
    if (length(want_pars) > 0L) {
      draws_array <- rstan::extract(
        fit$stan.fit,
        pars       = want_pars,
        permuted   = FALSE,
        inc_warmup = FALSE
      )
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

  out <- list(
    model         = fit,
    estimation    = estimation,
    draws_array   = draws_array,
    n_divergent   = n_divergent,
    warnings      = diag_warnings,
    feature_names = colnames(fit$train.component.cols),
    beta_names    = setdiff(colnames(fit$train.component.cols), c("additive_terms", "multiplicative_terms"))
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
    if (as.integer(periodical_number) > 0L) {
      if (isTRUE(time_info$is_date)) {
        fut_dat <- prophet::make_future_dataframe(
          m               = mod,
          periods         = as.integer(periodical_number),
          freq            = periodical_unit,
          include_history = TRUE
        )
      } else {
        # Numeric time axis: step in original numeric units (using median positive step if > 1 point)
        hist_t <- .prophet_ds_to_display(mod$history.dates, time_info)
        dt <- if (length(unique(hist_t)) >= 2L) {
          diffs <- diff(sort(unique(hist_t)))
          diffs <- diffs[is.finite(diffs) & diffs > 0.0]
          if (length(diffs) > 0L) stats::median(diffs) else 1.0
        } else {
          1.0
        }
        fut_t_extra <- max(hist_t) + seq_len(as.integer(periodical_number)) * dt
        fut_ep <- time_info$ds_origin_sec + (fut_t_extra - time_info$t_origin) * time_info$scale_sec_per_unit
        all_ds <- c(
          as.POSIXct(mod$history.dates, tz = "GMT"),
          as.POSIXct(fut_ep, origin = "1970-01-01", tz = "GMT")
        )
        attr(all_ds, "tzone") <- "GMT"
        fut_dat <- data.frame(ds = all_ds)
      }
    } else {
      fut_dat <- data.frame(ds = mod$history.dates)
    }
  } else {
    b_start <- .prophet_parse_single_bound(nonperiodical_start, time_info, "Start", option = "nonperiodicalPredictionStart")
    b_end   <- .prophet_parse_single_bound(nonperiodical_end, time_info, "End", option = "nonperiodicalPredictionEnd")
    if (is.null(b_start) || is.null(b_end)) {
      jaspNg::jasp_validation_error("Please supply both 'Start' and 'End' for nonperiodical prediction.")
    }
    if (b_end$epoch < b_start$epoch) {
      jaspNg::jasp_validation_error("'End' must be on or after 'Start'.", option = "nonperiodicalPredictionEnd")
    }
    if (isTRUE(time_info$is_date)) {
      seq_ep <- jaspNg::jasp_make_range_sequence(b_start$epoch, b_end$epoch, nonperiodical_unit)
      fut_ds <- as.POSIXct(seq_ep, origin = "1970-01-01", tz = "GMT")
    } else {
      step_days <- unname(.PROPHET_UNIT_DAYS[[nonperiodical_unit]] %||% 1.0)
      seq_t <- seq(from = b_start$display, to = b_end$display, by = step_days)
      seq_ep <- time_info$ds_origin_sec + (seq_t - time_info$t_origin) * time_info$scale_sec_per_unit
      fut_ds <- as.POSIXct(seq_ep, origin = "1970-01-01", tz = "GMT")
    }
    fut_dat <- data.frame(ds = fut_ds)
  }

  # Match future timestamps against full dataset timestamps (rounded to nearest millisecond)
  ds_all_key <- sprintf("%.0f", as.numeric(as.POSIXct(time_info$ds_posix, tz = "GMT")) * 1000.0)
  fut_key    <- sprintf("%.0f", as.numeric(as.POSIXct(fut_dat$ds, tz = "GMT")) * 1000.0)
  idx_match  <- match(fut_key, ds_all_key)

  if (identical(mod$growth, "logistic")) {
    if (isTRUE(use_cap_col) && !is.null(prepared$cap_all)) {
      if (anyNA(idx_match)) {
        jaspNg::jasp_validation_error(
          paste0(
            "When 'Carrying Capacity' is used in the model, predictions cannot be carried out ",
            "unless 'Carrying Capacity' is also supplied for the predicted period."
          ),
          option = "carryingCapacity"
        )
      }
      fut_dat$cap <- prepared$cap_all[idx_match]
    } else {
      fut_dat$cap <- rep(as.double(const_cap), nrow(fut_dat))
    }

    if (isTRUE(use_floor_col) && !is.null(prepared$floor_all)) {
      if (anyNA(idx_match)) {
        jaspNg::jasp_validation_error(
          paste0(
            "When 'Saturating Minimum' is used in the model, predictions cannot be carried out ",
            "unless 'Saturating Minimum' is also supplied for the predicted period."
          ),
          option = "minimum"
        )
      }
      fut_dat$floor <- prepared$floor_all[idx_match]
    } else {
      fut_dat$floor <- rep(as.double(const_floor), nrow(fut_dat))
    }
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
    for (rnm in reg_names) {
      fut_dat[[rnm]] <- prepared$cov_arrays[[rnm]][idx_match]
    }
  }

  mod$interval.width <- as.double(interval_width)
  mod$uncertainty.samples <- if (identical(fit_bundle$estimation, "mcmc")) {
    1L
  } else {
    as.integer(uncertainty_samples)
  }

  pred <- .prophet_with_null_pdf(
    jaspNg::jasp_with_optional_seed(set_seed, seed, {
      .prophet_capture_warnings(stats::predict(mod, fut_dat))$value
    })
  )

  # Ensure *_lower / *_upper columns exist even when uncertainty.samples == 0
  if (!("yhat_lower" %in% names(pred)))  pred$yhat_lower  <- pred$yhat
  if (!("yhat_upper" %in% names(pred)))  pred$yhat_upper  <- pred$yhat
  if (!("trend_lower" %in% names(pred))) pred$trend_lower <- pred$trend
  if (!("trend_upper" %in% names(pred))) pred$trend_upper <- pred$trend

  cps_key <- sprintf("%.0f", as.numeric(as.POSIXct(mod$changepoints, tz = "GMT")) * 1000.0)
  pred_key <- sprintf("%.0f", as.numeric(as.POSIXct(pred$ds, tz = "GMT")) * 1000.0)
  pred$isChangepoint <- pred_key %in% cps_key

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
  if (period_raw > 3.0 && identical(unit, "years")) {
    start_ds <- as.POSIXct(mod$history.dates[1L], tz = "GMT")
  } else {
    start_ds <- as.POSIXct("2018-01-01 00:00:00", tz = "GMT")
  }

  n_steps <- max(1L, as.integer(round(period_raw)))
  if (n_steps < 60L) {
    total_sec <- as.double(period_raw) * unname(.PROPHET_UNIT_DAYS[[unit]] %||% 1.0) * 86400.0
    start_ep <- as.numeric(start_ds)
    grid_ep <- seq(start_ep, start_ep + total_sec, length.out = 65L)
    ds_grid <- as.POSIXct(grid_ep, origin = "1970-01-01", tz = "GMT")
  } else {
    ds_grid <- seq(from = start_ds, by = unit, length.out = n_steps + 1L)
  }

  fut_dat <- data.frame(ds = ds_grid)
  if (identical(mod$growth, "logistic")) {
    fut_dat$cap <- rep(1.0, nrow(fut_dat))
    if (isTRUE(mod$logistic.floor)) fut_dat$floor <- rep(0.0, nrow(fut_dat))
  }
  for (rnm in names(mod$extra_regressors)) {
    fut_dat[[rnm]] <- rep(0.0, nrow(fut_dat))
  }

  mod$interval.width <- as.double(interval_width)
  mod$uncertainty.samples <- if (identical(fit_bundle$estimation, "mcmc")) 1L else 0L

  pred <- .prophet_with_null_pdf(
    jaspNg::jasp_with_optional_seed(set_seed, seed, {
      .prophet_capture_warnings(stats::predict(mod, fut_dat))$value
    })
  )

  vals <- as.double(pred[[seas_name]])
  lo_col <- paste0(seas_name, "_lower")
  hi_col <- paste0(seas_name, "_upper")
  lo <- if (lo_col %in% names(pred)) as.double(pred[[lo_col]]) else vals
  hi <- if (hi_col %in% names(pred)) as.double(pred[[hi_col]]) else vals

  list(
    ds_epochs = as.numeric(as.POSIXct(pred$ds, tz = "GMT")),
    values    = vals,
    lower     = lo,
    upper     = hi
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
  mod$interval.width <- as.double(interval_width)
  mod$uncertainty.samples <- if (identical(fit_bundle$estimation, "mcmc")) {
    1L
  } else {
    as.integer(uncertainty_samples)
  }

  cv_res <- .prophet_with_single_core(.prophet_with_null_pdf(
    jaspNg::jasp_with_optional_seed(set_seed, seed, {
      .prophet_capture_warnings(
        prophet::cross_validation(
          model   = mod,
          horizon = as.numeric(horizon),
          units   = unit,
          period  = as.numeric(period),
          initial = as.numeric(initial)
        )
      )
    })
  ))

  list(
    cv       = as.data.frame(cv_res$value, stringsAsFactors = FALSE),
    warnings = cv_res$warnings
  )
}

# ── MCMC Posterior Summary Helper (Zero External Pointers!) ───────────────────

.prophet_monitor_summary <- function(draws_array, ci_level) {
  if (is.null(draws_array)) return(NULL)
  alpha <- (1.0 - as.double(ci_level)) / 2.0
  probs <- c(alpha, 1.0 - alpha)
  mon <- .prophet_capture_warnings(
    as.data.frame(rstan::monitor(draws_array, warmup = 0L, probs = probs, print = FALSE))
  )$value
  # Identify the two quantile columns robustly regardless of percentage rounding
  q_cols <- grep("%$", colnames(mon), value = TRUE)
  lo_col <- q_cols[1L]
  hi_col <- q_cols[length(q_cols)]
  out <- data.frame(
    mean     = as.double(mon[["mean"]]),
    sd       = as.double(mon[["sd"]]),
    lower    = as.double(mon[[lo_col]]),
    upper    = as.double(mon[[hi_col]]),
    rhat     = as.double(mon[["Rhat"]]),
    bulk_ess = as.double(mon[["Bulk_ESS"]]),
    tail_ess = as.double(mon[["Tail_ESS"]]),
    row.names = rownames(mon),
    stringsAsFactors = FALSE
  )
  out
}

# ── Main Exported Analysis (`Prophet`) ────────────────────────────────────────

#' Meta Prophet Time Series Forecasting (`jaspProphetNg`).
#' @export
Prophet <- jaspNg::jasp_analysis(
  "Prophet",
  options    = ProphetOptions,
  input_mode = "single"
) %jasp% function(data, opts) {

  report <- jaspNg::jasp_report()

  dep_col  <- as.character(opts$dependent %||% "")[1L]
  time_col <- as.character(opts$time %||% "")[1L]
  cap_col  <- if (identical(opts$growth, "logistic")) as.character(opts$carrying_capacity %||% "")[1L] else ""
  fl_col   <- if (identical(opts$growth, "logistic")) as.character(opts$minimum %||% "")[1L] else ""
  cp_col   <- as.character(opts$changepoints %||% "")[1L]
  hist_col <- as.character(opts$history_indicator %||% "")[1L]
  cov_cols <- unique(as.character(opts$covariates %||% character(0)))
  cov_cols <- cov_cols[!is.na(cov_cols) & nzchar(cov_cols)]

  ready <- if (identical(opts$growth, "logistic")) {
    nzchar(dep_col) && nzchar(time_col) &&
      (nzchar(cap_col) || opts$logistic_growth_carrying_capacity != opts$logistic_growth_saturating_min)
  } else {
    nzchar(dep_col) && nzchar(time_col)
  }

  ci_pct <- as.integer(round(as.double(opts$ci_level) * 100.0))
  cit_fn <- jaspNg::jasp_footnote("fn_cit", .PROPHET_CITATION)

  if (!isTRUE(ready)) {
    if (identical(opts$estimation, "mcmc")) {
      ov <- sprintf("%d%% CI", ci_pct)
      report$table(
        "model_summary",
        "Posterior Summary Table",
        columns = list(
          jaspNg::jasp_col("par", "Parameter", "string"),
          jaspNg::jasp_col("mean", "Mean", "number"),
          jaspNg::jasp_col("sd", "SD", "number"),
          jaspNg::jasp_col("lowerCri", "Lower", "number", overtitle = ov),
          jaspNg::jasp_col("upperCri", "Upper", "number", overtitle = ov),
          jaspNg::jasp_col("rhat", "R-hat", "number"),
          jaspNg::jasp_col("bulkEss", "ESS (bulk)", "int"),
          jaspNg::jasp_col("tailEss", "ESS (tail)", "int")
        ),
        rows = list(),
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
      report$table(
        "model_summary",
        "Parameter Estimates Table",
        columns = list(
          jaspNg::jasp_col("k", "Growth rate (k)", "number"),
          jaspNg::jasp_col("m", "Offset (m)", "number"),
          jaspNg::jasp_col("sigmaObs", "Residual SD (\u03C3)", "number")
        ),
        rows = list(),
        footnotes = list(cit_fn)
      )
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
  if (identical(opts$prediction_type, "nonperiodicalPrediction") &&
      nzchar(trimws(opts$nonperiodical_prediction_start)) &&
      nzchar(trimws(opts$nonperiodical_prediction_end))) {
    b_s <- .prophet_parse_single_bound(
      opts$nonperiodical_prediction_start, prepared$time_info,
      "Start' for nonperiodical prediction", option = "nonperiodicalPredictionStart"
    )
    b_e <- .prophet_parse_single_bound(
      opts$nonperiodical_prediction_end, prepared$time_info,
      "End' for nonperiodical prediction", option = "nonperiodicalPredictionEnd"
    )
    if (b_e$epoch < b_s$epoch) {
      jaspNg::jasp_validation_error("'End' must be on or after 'Start'.", option = "nonperiodicalPredictionEnd")
    }
  }

  yearly_s <- .prophet_normalize_builtin_seasonality(opts$yearly_seasonality)
  weekly_s <- .prophet_normalize_builtin_seasonality(opts$weekly_seasonality)
  daily_s  <- .prophet_normalize_builtin_seasonality(opts$daily_seasonality)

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
      yearly_seasonality      = yearly_s,
      weekly_seasonality      = weekly_s,
      daily_seasonality       = daily_s,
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
      h_chart <- .prophet_plot_history(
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
      report$plot("history_plot", "History Plot", h_chart)
    }, error = function(e) {
      report$callout("history_plot_error", conditionMessage(e), level = "error", title = "History Plot")
    })
  }

  # ── 2. Model Summary Table (MAP or MCMC) ───────────────────────────────────
  t_scale_days <- as.numeric(mod$t.scale, units = "secs") / 86400.0
  scale_fn <- jaspNg::jasp_footnote(
    "fn_scale",
    sprintf(
      "Parameters are estimated on Prophet's internal scaled coordinates (y_scale = %.4g, t_scale = %.4g days).",
      as.double(mod$y.scale), t_scale_days
    )
  )
  summary_fns <- list(scale_fn, cit_fn)
  if (is_mcmc && fit_bundle$n_divergent > 0L) {
    summary_fns[[length(summary_fns) + 1L]] <- jaspNg::jasp_footnote(
      "fn_div",
      sprintf(
        "Stan reported %d divergent transition(s) after warmup; consider increasing MCMC samples or adjusting priors.",
        fit_bundle$n_divergent
      )
    )
  }
  if (length(fit_bundle$warnings) > 0L) {
    for (wi in seq_along(fit_bundle$warnings)) {
      summary_fns[[length(summary_fns) + 1L]] <- jaspNg::jasp_footnote(
        paste0("fn_warn_", wi),
        fit_bundle$warnings[wi]
      )
    }
  }

  if (!is_mcmc) {
    k_val   <- as.double(mod$params$k[1L])
    m_val   <- as.double(mod$params$m[1L])
    sig_val <- as.double(mod$params$sigma_obs[1L])
    report$table(
      "model_summary",
      "Parameter Estimates Table",
      columns = list(
        jaspNg::jasp_col("k", "Growth rate (k)", "number"),
        jaspNg::jasp_col("m", "Offset (m)", "number"),
        jaspNg::jasp_col("sigmaObs", "Residual SD (\u03C3)", "number")
      ),
      rows = list(list(k = k_val, m = m_val, sigmaObs = sig_val)),
      footnotes = summary_fns,
      export = list(
        estimation    = "map",
        growth        = opts$growth,
        yScale        = as.double(mod$y.scale),
        tScaleSeconds = as.numeric(mod$t.scale, units = "secs"),
        k             = k_val,
        m             = m_val,
        sigmaObs      = sig_val
      )
    )
  } else {
    ov <- sprintf("%d%% CI", ci_pct)
    par_keys   <- c("k", "m", "sigma_obs")
    par_labels <- c("Growth rate (k)", "Offset (m)", "Residual SD (\u03C3)")
    mcmc_rows  <- vector("list", length(par_keys))
    export_pars <- list()
    for (pi in seq_along(par_keys)) {
      pk <- par_keys[pi]
      row_m <- mon_df[pk, , drop = FALSE]
      b_ess <- if (is.finite(row_m$bulk_ess)) as.integer(round(row_m$bulk_ess)) else NA_integer_
      t_ess <- if (is.finite(row_m$tail_ess)) as.integer(round(row_m$tail_ess)) else NA_integer_
      mcmc_rows[[pi]] <- list(
        par      = par_labels[pi],
        mean     = as.double(row_m$mean),
        sd       = as.double(row_m$sd),
        lowerCri = as.double(row_m$lower),
        upperCri = as.double(row_m$upper),
        rhat     = as.double(row_m$rhat),
        bulkEss  = b_ess,
        tailEss  = t_ess
      )
      export_pars[[pk]] <- list(
        mean = as.double(row_m$mean), sd = as.double(row_m$sd),
        lower = as.double(row_m$lower), upper = as.double(row_m$upper),
        rhat = as.double(row_m$rhat), bulkEss = b_ess, tailEss = t_ess
      )
    }
    report$table(
      "model_summary",
      "Posterior Summary Table",
      columns = list(
        jaspNg::jasp_col("par", "Parameter", "string"),
        jaspNg::jasp_col("mean", "Mean", "number"),
        jaspNg::jasp_col("sd", "SD", "number"),
        jaspNg::jasp_col("lowerCri", "Lower", "number", overtitle = ov),
        jaspNg::jasp_col("upperCri", "Upper", "number", overtitle = ov),
        jaspNg::jasp_col("rhat", "R-hat", "number"),
        jaspNg::jasp_col("bulkEss", "ESS (bulk)", "int"),
        jaspNg::jasp_col("tailEss", "ESS (tail)", "int")
      ),
      rows = mcmc_rows,
      footnotes = summary_fns,
      export = list(
        estimation    = "mcmc",
        growth        = opts$growth,
        yScale        = as.double(mod$y.scale),
        tScaleSeconds = as.numeric(mod$t.scale, units = "secs"),
        k             = export_pars[["k"]],
        m             = export_pars[["m"]],
        sigmaObs      = export_pars[["sigma_obs"]]
      )
    )
  }

  # Optional Covariate Estimates / Posterior Summary Table
  if (length(reg_specs) > 0L) {
    beta_names <- fit_bundle$beta_names
    if (!is_mcmc) {
      beta_mat <- mod$params$beta
      cov_rows <- lapply(reg_specs, function(reg) {
        j_col <- match(reg$safe, beta_names)
        b_val <- if (!is.na(j_col) && j_col <= ncol(beta_mat)) as.double(beta_mat[1L, j_col]) else NA_real_
        list(
          covariate = unname(cov_labels[[reg$orig]]),
          mode      = paste0(toupper(substr(reg$mode, 1L, 1L)), substring(reg$mode, 2L)),
          beta      = b_val
        )
      })
      report$table(
        "covariate_summary",
        "Covariate Estimates Table",
        columns = list(
          jaspNg::jasp_col("covariate", "Covariate", "string"),
          jaspNg::jasp_col("mode", "Mode", "string"),
          jaspNg::jasp_col("beta", "Coefficient (\u03B2)", "number")
        ),
        rows = cov_rows
      )
    } else if (!is.null(mon_df)) {
      ov <- sprintf("%d%% CI", ci_pct)
      cov_rows <- lapply(reg_specs, function(reg) {
        j_col <- match(reg$safe, beta_names)
        b_key <- if (!is.na(j_col)) sprintf("beta[%d]", j_col) else ""
        if (nzchar(b_key) && b_key %in% rownames(mon_df)) {
          rm <- mon_df[b_key, , drop = FALSE]
          list(
            covariate = unname(cov_labels[[reg$orig]]),
            mode      = paste0(toupper(substr(reg$mode, 1L, 1L)), substring(reg$mode, 2L)),
            mean      = as.double(rm$mean),
            sd        = as.double(rm$sd),
            lowerCri  = as.double(rm$lower),
            upperCri  = as.double(rm$upper),
            rhat      = as.double(rm$rhat),
            bulkEss   = if (is.finite(rm$bulk_ess)) as.integer(round(rm$bulk_ess)) else NA_integer_,
            tailEss   = if (is.finite(rm$tail_ess)) as.integer(round(rm$tail_ess)) else NA_integer_
          )
        } else {
          list(
            covariate = unname(cov_labels[[reg$orig]]),
            mode      = paste0(toupper(substr(reg$mode, 1L, 1L)), substring(reg$mode, 2L)),
            mean = NA_real_, sd = NA_real_, lowerCri = NA_real_, upperCri = NA_real_,
            rhat = NA_real_, bulkEss = NA_integer_, tailEss = NA_integer_
          )
        }
      })
      report$table(
        "covariate_summary",
        "Covariate Posterior Summary Table",
        columns = list(
          jaspNg::jasp_col("covariate", "Covariate", "string"),
          jaspNg::jasp_col("mode", "Mode", "string"),
          jaspNg::jasp_col("mean", "Mean", "number"),
          jaspNg::jasp_col("sd", "SD", "number"),
          jaspNg::jasp_col("lowerCri", "Lower", "number", overtitle = ov),
          jaspNg::jasp_col("upperCri", "Upper", "number", overtitle = ov),
          jaspNg::jasp_col("rhat", "R-hat", "number"),
          jaspNg::jasp_col("bulkEss", "ESS (bulk)", "int"),
          jaspNg::jasp_col("tailEss", "ESS (tail)", "int")
        ),
        rows = cov_rows
      )
    }
  }

  # ── 3. Changepoint Table ────────────────────────────────────────────────────
  has_real_cps <- length(mod$changepoints) > 0L && as.integer(mod$n.changepoints) > 0L
  if (isTRUE(opts$change_point_table)) {
    cp_strs <- if (has_real_cps) .prophet_format_ds_table(mod$changepoints, time_info) else character(0)
    cp_fns  <- list(cit_fn)
    if (!has_real_cps) {
      cp_fns <- c(list(jaspNg::jasp_footnote("fn_no_cp", "No changepoints were estimated for this model.")), cp_fns)
    }

    if (!is_mcmc) {
      deltas <- if (has_real_cps) as.double(mod$params$delta[1L, seq_along(cp_strs)]) else numeric(0)
      cp_rows <- lapply(seq_along(cp_strs), function(i) list(ds = cp_strs[i], delta = deltas[i]))
      report$table(
        "changepoint_table",
        "Changepoint Estimates Table",
        columns = list(
          jaspNg::jasp_col("ds", "Changepoint", "string"),
          jaspNg::jasp_col("delta", "Change in growth rate (\u03B4)", "number")
        ),
        rows = cp_rows,
        footnotes = cp_fns
      )
    } else {
      ov_d  <- "Change in growth rate (\u03B4)"
      ov_ci <- sprintf("%d%% CI", ci_pct)
      cp_rows <- list()
      if (has_real_cps && !is.null(mon_df)) {
        d_rows <- mon_df[startsWith(rownames(mon_df), "delta"), , drop = FALSE]
        n_cp <- min(length(cp_strs), nrow(d_rows))
        cp_rows <- lapply(seq_len(n_cp), function(i) {
          list(
            ds       = cp_strs[i],
            mean     = as.double(d_rows$mean[i]),
            sd       = as.double(d_rows$sd[i]),
            lowerCri = as.double(d_rows$lower[i]),
            upperCri = as.double(d_rows$upper[i])
          )
        })
      }
      report$table(
        "changepoint_table",
        "Changepoint Posterior Summary Table",
        columns = list(
          jaspNg::jasp_col("ds", "Changepoint", "string"),
          jaspNg::jasp_col("mean", "Mean", "number", overtitle = ov_d),
          jaspNg::jasp_col("sd", "SD", "number", overtitle = ov_d),
          jaspNg::jasp_col("lowerCri", "Lower", "number", overtitle = ov_ci),
          jaspNg::jasp_col("upperCri", "Upper", "number", overtitle = ov_ci)
        ),
        rows = cp_rows,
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
  need_predictions <- isTRUE(has_periodical_pred) || isTRUE(has_nonperiodical_pred)

  pred_df  <- NULL
  pred_err <- NULL
  if (isTRUE(need_predictions)) {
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
      ds                   = if (isTRUE(time_info$is_date)) {
        .prophet_format_ds_table(pred_df$ds, time_info)
      } else {
        .prophet_ds_to_display(pred_df$ds, time_info)
      },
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
    col_types <- stats::setNames(
      c(if (isTRUE(time_info$is_date)) "nominal" else "scale", rep("scale", ncol(export_df) - 1L)),
      names(export_df)
    )
    if ("cap" %in% names(pred_df)) {
      export_df[["cap"]] <- as.double(pred_df$cap)
      col_types[["cap"]] <- "scale"
    }
    if ("floor" %in% names(pred_df)) {
      export_df[["floor"]] <- as.double(pred_df$floor)
      col_types[["floor"]] <- "scale"
    }
    for (snm in names(mod$seasonalities)) {
      if (snm %in% names(pred_df) && !(snm %in% names(export_df))) {
        export_df[[snm]] <- as.double(pred_df[[snm]])
        col_types[[snm]] <- "scale"
      }
    }
    for (reg in reg_specs) {
      clean_r <- unname(cov_labels[[reg$orig]])
      if (reg$safe %in% names(pred_df) && !(clean_r %in% names(export_df))) {
        export_df[[clean_r]] <- as.double(pred_df[[reg$safe]])
        col_types[[clean_r]] <- "scale"
      }
    }

    ds_title <- trimws(as.character(opts$predictions_dataset_title %||% "")[1L])
    if (!nzchar(ds_title)) ds_title <- "Prophet Predictions"
    report$output_dataset(
      key          = "predictions",
      title        = ds_title,
      data         = export_df,
      description  = sprintf(
        "Prophet forecast predictions (%d timestamps; %s growth, %s).",
        nrow(export_df), opts$growth, toupper(opts$estimation)
      ),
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
    ev_cols <- list(jaspNg::jasp_col("horizon", "Horizon", "number"))
    req_metrics <- character(0)
    if (isTRUE(opts$performance_metrics_mse)) {
      ev_cols[[length(ev_cols) + 1L]] <- jaspNg::jasp_col("mse", "MSE", "number")
      req_metrics <- c(req_metrics, "mse")
    }
    if (isTRUE(opts$performance_metrics_rmse)) {
      ev_cols[[length(ev_cols) + 1L]] <- jaspNg::jasp_col("rmse", "RMSE", "number")
      req_metrics <- c(req_metrics, "rmse")
    }
    if (isTRUE(opts$performance_metrics_mape)) {
      ev_cols[[length(ev_cols) + 1L]] <- jaspNg::jasp_col("mape", "MAPE", "percent")
      req_metrics <- c(req_metrics, "mape")
    }

    ev_rows <- list()
    ev_fns  <- list(cit_fn)
    if (!is.null(cv_err)) {
      ev_fns <- c(list(jaspNg::jasp_footnote("fn_cv_err", cv_err)), ev_fns)
    } else if (!is.null(cv_df) && length(req_metrics) > 0L) {
      pm_res <- tryCatch(
        .prophet_capture_warnings(
          prophet::performance_metrics(df = cv_df, metrics = req_metrics, rolling_window = 0)
        )$value,
        error = function(e) {
          ev_fns <<- c(list(jaspNg::jasp_footnote("fn_pm_err", conditionMessage(e))), ev_fns)
          NULL
        }
      )
      if (is.null(pm_res) && identical(req_metrics, "mape")) {
        ev_fns <- c(
          list(jaspNg::jasp_footnote("fn_mape_zero", "MAPE skipped because observed values are close to 0.")),
          ev_fns
        )
      } else if (!is.null(pm_res) && nrow(pm_res) > 0L) {
        if ("mape" %in% req_metrics && !("mape" %in% names(pm_res))) {
          ev_fns <- c(
            list(jaspNg::jasp_footnote("fn_mape_zero", "MAPE skipped because observed values are close to 0.")),
            ev_fns
          )
        }
        h_num <- as.numeric(pm_res$horizon, units = opts$cross_validation_unit)
        ev_rows <- lapply(seq_len(nrow(pm_res)), function(i) {
          r <- list(horizon = as.double(h_num[i]))
          if (isTRUE(opts$performance_metrics_mse)) {
            r$mse <- if ("mse" %in% names(pm_res)) as.double(pm_res$mse[i]) else NULL
          }
          if (isTRUE(opts$performance_metrics_rmse)) {
            r$rmse <- if ("rmse" %in% names(pm_res)) as.double(pm_res$rmse[i]) else NULL
          }
          if (isTRUE(opts$performance_metrics_mape)) {
            r$mape <- if ("mape" %in% names(pm_res)) as.double(pm_res$mape[i]) else NULL
          }
          r
        })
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
      h_mask  <- prepared$hist_mask
      pred_t  <- .prophet_ds_to_display(pred_df$ds, time_info)
      cp_t    <- if (has_real_cps) .prophet_ds_to_display(mod$changepoints, time_info) else numeric(0)

      if (isTRUE(opts$forecast_plot_overall)) {
        tryCatch({
          ov_range <- .prophet_parse_optional_range(
            opts$forecast_plot_overall_range,
            opts$forecast_plot_overall_start,
            opts$forecast_plot_overall_end,
            time_info
          )
          ov_chart <- .prophet_plot_forecast(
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
          fc_rep$plot("forecast_plot_overall", "Overall", ov_chart)
        }, error = function(e) {
          fc_rep$callout("forecast_overall_err", conditionMessage(e), level = "error", title = "Overall")
        })
      }

      if (isTRUE(opts$forecast_plot_trend)) {
        tryCatch({
          tr_range <- .prophet_parse_optional_range(
            opts$forecast_plot_trend_range,
            opts$forecast_plot_trend_start,
            opts$forecast_plot_trend_end,
            time_info
          )
          tr_chart <- .prophet_plot_forecast(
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
          fc_rep$plot("forecast_plot_trend", "Trend", tr_chart)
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
    seas_lookup <- list()
    for (s_cfg in seas_specs) {
      seas_lookup[[s_cfg$name]] <- s_cfg
    }
    # Also support built-in yearly/weekly/daily seasonalities if active in model
    builtin_meta <- list(
      yearly = list(name = "yearly", period_raw = 365.25, unit = "days"),
      weekly = list(name = "weekly", period_raw = 7.0,    unit = "days"),
      daily  = list(name = "daily",  period_raw = 24.0,   unit = "hours")
    )
    for (bnm in names(builtin_meta)) {
      if ((bnm %in% names(mod$seasonalities)) && is.null(seas_lookup[[bnm]])) {
        bm <- builtin_meta[[bnm]]
        bm$mode <- mod$seasonalities[[bnm]]$mode %||% "additive"
        seas_lookup[[bnm]] <- bm
      }
    }

    matched <- Filter(function(nm) !is.null(seas_lookup[[nm]]), req_seas_plots)
    if (length(matched) > 0L) {
      seas_rep <- jaspNg::jasp_report()
      for (si in seq_along(matched)) {
        snm <- matched[si]
        scfg <- seas_lookup[[snm]]
        s_pred <- .prophet_seasonality_step(
          fit_bundle     = fit_bundle,
          seas_name      = scfg$name,
          period_raw     = scfg$period_raw,
          unit           = scfg$unit,
          interval_width = as.double(opts$prediction_interval_level),
          set_seed       = isTRUE(opts$set_seed),
          seed           = as.integer(opts$seed)
        )
        s_chart <- .prophet_plot_seasonality(
          ds_epochs  = s_pred$ds_epochs,
          values     = s_pred$values,
          lower      = s_pred$lower,
          upper      = s_pred$upper,
          dep_label  = dep_label,
          period_raw = scfg$period_raw,
          unit       = scfg$unit,
          mode       = scfg$mode
        )
        seas_rep$plot(
          jaspNg::jasp_slug_id(paste0("seasonality_", si, "_", scfg$name)),
          scfg$name,
          s_chart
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
    for (ci in seq_along(cov_plot_items)) {
      item <- cov_plot_items[[ci]]
      c_var <- as.character(item$variable %||% "")[1L]
      if (!nzchar(c_var) || is.null(reg_by_orig[[c_var]])) next
      reg <- reg_by_orig[[c_var]]
      c_lbl <- unname(cov_labels[[c_var]])
      c_chart <- .prophet_plot_covariate(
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
      n_added <- n_added + 1L
      cov_rep$plot(
        jaspNg::jasp_slug_id(paste0("covariate_", n_added, "_", c_var)),
        c_lbl,
        c_chart
      )
    }
    if (n_added > 0L) {
      report$section("covariate_plots", "Covariate Plots", cov_rep$to_document()$nodes)
    }
  }

  # ── 9. Performance Plots (MSE, RMSE, MAPE vs Horizon) ───────────────────────
  if (isTRUE(opts$cross_validation) &&
      (isTRUE(opts$mse_plot) || isTRUE(opts$rmse_plot) || isTRUE(opts$mape_plot))) {
    perf_rep <- jaspNg::jasp_report()
    if (!is.null(cv_err) || is.null(cv_df)) {
      perf_rep$callout(
        "performance_plots_err",
        cv_err %||% "Cross-validation did not produce results.",
        level = "error",
        title = "Performance Plots"
      )
    } else {
      plot_metrics <- list(
        list(flag = isTRUE(opts$mse_plot),  key = "mse",  label = "MSE",  id = "performance_plot_mse",  pct = FALSE),
        list(flag = isTRUE(opts$rmse_plot), key = "rmse", label = "RMSE", id = "performance_plot_rmse", pct = FALSE),
        list(flag = isTRUE(opts$mape_plot), key = "mape", label = "MAPE", id = "performance_plot_mape", pct = TRUE)
      )
      for (pm_spec in plot_metrics) {
        if (!pm_spec$flag) next
        pts_df <- tryCatch(
          .prophet_capture_warnings(
            prophet::performance_metrics(cv_df, metrics = pm_spec$key, rolling_window = -1)
          )$value,
          error = function(e) NULL
        )
        avg_df <- tryCatch(
          .prophet_capture_warnings(
            prophet::performance_metrics(cv_df, metrics = pm_spec$key, rolling_window = 0)
          )$value,
          error = function(e) NULL
        )
        if (is.null(pts_df) || is.null(avg_df) || !(pm_spec$key %in% names(pts_df)) || !(pm_spec$key %in% names(avg_df))) {
          perf_rep$callout(
            paste0(pm_spec$id, "_skip"),
            sprintf("%s plot skipped because observed values are close to 0 or insufficient cutoffs.", pm_spec$label),
            level = "warning",
            title = pm_spec$label
          )
        } else {
          p_chart <- .prophet_plot_performance(
            sample_horizon = as.numeric(pts_df$horizon, units = opts$cross_validation_unit),
            sample_values  = pts_df[[pm_spec$key]],
            mean_horizon   = as.numeric(avg_df$horizon, units = opts$cross_validation_unit),
            mean_values    = avg_df[[pm_spec$key]],
            metric_label   = pm_spec$label,
            unit_label     = opts$cross_validation_unit,
            is_percentage  = pm_spec$pct
          )
          perf_rep$plot(pm_spec$id, pm_spec$label, p_chart)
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
        par_rep$callout(
          "changepoint_plot_empty",
          "No changepoints were estimated for this model.",
          level = "info",
          title = "Changepoint Plot"
        )
      } else {
        cp_t <- .prophet_ds_to_display(mod$changepoints, time_info)
        deltas_plot <- if (!is_mcmc) {
          as.double(mod$params$delta[1L, seq_along(cp_t)])
        } else {
          d_rows <- mon_df[startsWith(rownames(mon_df), "delta"), , drop = FALSE]
          as.double(d_rows$mean[seq_along(cp_t)])
        }
        par_rep$plot(
          "changepoint_plot",
          "Changepoint Plot",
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
        list(id = "posterior_k",         title = "Growth rate",       label = "Growth rate (k)",   par = "k"),
        list(id = "posterior_m",         title = "Offset",            label = "Offset (m)",        par = "m"),
        list(id = "posterior_sigma_obs", title = "Residual SD",       label = "Residual SD (\u03C3)", par = "sigma_obs")
      )
      for (cs in core_specs) {
        draws_1d <- as.double(mod$params[[cs$par]])
        rm <- mon_df[cs$par, , drop = FALSE]
        post_rep$plot(
          cs$id,
          cs$title,
          .prophet_plot_posterior(
            draws       = draws_1d,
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
