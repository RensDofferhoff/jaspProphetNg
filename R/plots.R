# Theme-free Vega-Lite v6 plot builders for `jaspProphetNg` via `jaspGraphsNg`.
#
# Invariants upheld across all plots:
# - Theme-free (no hardcoded backgrounds, font families, or ink colors).
# - No chart-level zoom bindings (zoom/pan is hoisted centrally by `@jasp/results-ui`).
# - `clip = TRUE` on all curves, ribbons, rules, points, and bars.
# - Identical `x` and `y` axis titles across layers inside every `vl_layer()`.
# - `as.list()` wrapping on 1-element `vl_scale()` domain/range arrays.
# - Explicit shared color scale + legend (`legends.length >= 1`) on all multi-series plots.
# - Lazy `data.frame` passed to `vl_chart()` for automatic >3,000-row Arrow IPC sidecars.
# - `_row_id` + `jasp_select` on raw-observation point layers for interactive desktop brushing.

.PROPHET_BLUE      <- "#0072B2"
.PROPHET_VERMILION <- "#D55E00"
.PROPHET_SLATE     <- "#64748B"
.PROPHET_TEAL      <- "#009E73"
.PROPHET_PURPLE    <- "#CC79A7"

.prophet_epoch_to_vl_datetime <- function(epoch_sec) {
  lt <- as.POSIXlt(as.POSIXct(as.double(epoch_sec), origin = "1970-01-01", tz = "GMT"), tz = "GMT")
  list(
    year    = as.integer(lt$year + 1900L),
    month   = as.integer(lt$mon + 1L),
    date    = as.integer(lt$mday),
    hours   = as.integer(lt$hour),
    minutes = as.integer(lt$min),
    seconds = as.integer(floor(lt$sec))
  )
}

.prophet_time_x_encoding <- function(field, title, is_date, time_meta = NULL,
                                     axis_format = NULL, x_domain = NULL) {
  if (isTRUE(is_date)) {
    # Build temporal encoding via jaspGraphsNg helper; use explicit Vega-Lite DateTime
    # domain objects when clamping date ranges so Vega-Lite v6 compiles with 0 warnings.
    pair <- jaspGraphsNg::jg_time_axis_encoding(
      field       = field,
      title       = title,
      is_date     = TRUE,
      time_meta   = time_meta,
      axis_format = axis_format,
      domain      = NULL
    )
    if (!is.null(x_domain) && length(x_domain) == 2L &&
        all(is.finite(as.numeric(x_domain))) && x_domain[2L] > x_domain[1L]) {
      pair$x$scale <- list(domain = I(list(
        .prophet_epoch_to_vl_datetime(x_domain[1L]),
        .prophet_epoch_to_vl_datetime(x_domain[2L])
      )))
    }
    return(pair)
  }

  dom_num <- if (!is.null(x_domain) && length(x_domain) == 2L &&
                 all(is.finite(as.numeric(x_domain))) && x_domain[2L] > x_domain[1L]) {
    as.numeric(x_domain)
  } else {
    NULL
  }
  jaspGraphsNg::jg_time_axis_encoding(
    field       = field,
    title       = title,
    is_date     = FALSE,
    time_meta   = NULL,
    axis_format = axis_format,
    domain      = dom_num,
    zero        = FALSE
  )
}

.prophet_seasonality_axis_spec <- function(period_raw, unit) {
  days_period <- as.double(period_raw) * unname(.PROPHET_UNIT_DAYS[[unit]] %||% 1.0)
  if (days_period <= 3.0 / 1440.0)     return(list(format = "%M:%S", label = "Time (min:sec)"))
  if (days_period <= 1.0 / 8.0)        return(list(format = "%H:%M", label = "Time (hour:min)"))
  if (days_period <= 3.0)              return(list(format = "%H",    label = "Time (hour)"))
  if (days_period <= 15.0)             return(list(format = "%a",    label = "Weekday"))
  if (days_period <= 29.0)             return(list(format = "%d",    label = "Time (day)"))
  if (days_period <= 183.0)            return(list(format = "%m-%d", label = "Time (month-day)"))
  if (days_period <= 366.0)            return(list(format = "%m",    label = "Time (month)"))
  if (days_period <= 3.0 * 366.0)      return(list(format = "%b",    label = "Time (month)"))
  list(format = "%Y", label = "Time (year)")
}

.prophet_kde_safe <- function(values, n_grid = 256L) {
  arr <- as.double(values)
  arr <- arr[is.finite(arr)]
  n <- length(arr)
  if (n < 2L) {
    x0 <- if (n == 1L) arr[1L] else 0.0
    return(list(x = c(x0 - 1.0, x0, x0 + 1.0), y = c(0.0, 1.0, 0.0)))
  }
  rng <- range(arr)
  if (rng[2L] <= rng[1L]) {
    x0 <- rng[1L]
    span <- max(abs(x0) * 0.1, 1e-3)
    xg <- seq(x0 - span, x0 + span, length.out = 65L)
    yg <- exp(-0.5 * ((xg - x0) / (span / 3.0))^2)
    area <- sum(0.5 * (yg[-1L] + yg[-length(yg)]) * diff(xg))
    yg <- yg / max(area, 1e-12)
    return(list(x = xg, y = yg))
  }
  kd <- jaspGraphsNg::jg_fft_kde(arr, n_grid = as.integer(n_grid))
  list(x = as.double(kd$x), y = as.double(kd$y))
}

# ── 1. History Plot ───────────────────────────────────────────────────────────

.prophet_plot_history <- function(t_display, y, row_ids = NULL,
                                  is_date = TRUE, time_meta = NULL,
                                  time_label = "Time", dep_label = "Dependent",
                                  plot_type = c("points", "line", "both"),
                                  x_range = NULL,
                                  width = 480L, height = 320L) {
  plot_type <- match.arg(plot_type)
  t_arr <- as.double(t_display)
  y_arr <- as.double(y)

  ok <- is.finite(t_arr) & is.finite(y_arr)
  x_dom <- NULL
  if (!is.null(x_range) && (!is.null(x_range$lo_display) || !is.null(x_range$hi_display))) {
    if (!is.null(x_range$lo_display)) ok <- ok & (t_arr >= x_range$lo_display)
    if (!is.null(x_range$hi_display)) ok <- ok & (t_arr <= x_range$hi_display)
    fin_t <- t_arr[is.finite(t_arr)]
    if (length(fin_t) > 0L) {
      lo_d <- x_range$lo_display %||% min(fin_t)
      hi_d <- x_range$hi_display %||% max(fin_t)
      if (hi_d > lo_d) x_dom <- c(lo_d, hi_d)
    }
  }

  idx <- which(ok)
  if (length(idx) == 0L) {
    stop("No finite history observations fall within the requested time interval.", call. = FALSE)
  }

  t_vis <- jaspNg::jasp_format_time_value(t_arr[idx], is_date = is_date, format = "iso")
  y_vis <- y_arr[idx]
  has_sel <- !is.null(row_ids) && (plot_type %in% c("points", "both"))

  x_pair <- .prophet_time_x_encoding("ds", time_label, is_date = is_date, time_meta = time_meta, x_domain = x_dom)
  x_enc  <- x_pair$x
  x_tt   <- x_pair$tooltip
  y_enc  <- jaspGraphsNg::vl_q("y", title = dep_label, scale = jaspGraphsNg::vl_scale(zero = FALSE))

  layers <- list()
  if (plot_type %in% c("line", "both")) {
    line_df <- data.frame(step = seq_along(idx), ds = t_vis, y = y_vis, stringsAsFactors = FALSE)
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(line_df) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 1.75, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x     = x_enc,
        y     = y_enc,
        order = jaspGraphsNg::vl_q("step"),
        tooltip = list(x_tt, jaspGraphsNg::vl_tooltip("y:Q", title = dep_label, format = ".4g"))
      )
  }

  if (plot_type %in% c("points", "both")) {
    if (isTRUE(has_sel)) {
      pt_df <- data.frame(
        `_row_id` = as.integer(row_ids[idx]),
        ds        = t_vis,
        y         = y_vis,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(pt_df) |>
        jaspGraphsNg::vl_mark_circle(size = 42, color = .PROPHET_SLATE, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x       = x_enc,
          y       = y_enc,
          opacity = jaspGraphsNg::vl_cond("jasp_select", 0.85, 0.2),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row"),
            x_tt,
            jaspGraphsNg::vl_tooltip("y:Q", title = dep_label, format = ".4g")
          )
        ) |>
        jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
    } else {
      pt_df <- data.frame(ds = t_vis, y = y_vis, stringsAsFactors = FALSE)
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(pt_df) |>
        jaspGraphsNg::vl_mark_circle(size = 42, color = .PROPHET_SLATE, opacity = 0.85, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x       = x_enc,
          y       = y_enc,
          tooltip = list(x_tt, jaspGraphsNg::vl_tooltip("y:Q", title = dep_label, format = ".4g"))
        )
    }
  }

  chart <- if (length(layers) == 1L) layers[[1L]] else jaspGraphsNg::vl_layer(layers)
  chart |> jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── 2. Forecast Plots (Overall & Trend) ───────────────────────────────────────

.prophet_plot_forecast <- function(pred_t, y_pred, y_lower, y_upper,
                                   hist_t, hist_y, hist_row_ids = NULL,
                                   changepoints_t = numeric(0),
                                   is_date = TRUE, time_meta = NULL,
                                   time_label = "Time", dep_label = "Dependent",
                                   plot_kind = c("yhat", "trend"),
                                   show_data_points = FALSE,
                                   show_changepoints = FALSE,
                                   cap = NULL, floor = NULL,
                                   show_cap = FALSE, show_floor = FALSE,
                                   x_range = NULL,
                                   width = 480L, height = 320L) {
  plot_kind <- match.arg(plot_kind)
  p_t  <- as.double(pred_t)
  p_y  <- as.double(y_pred)
  p_lo <- as.double(y_lower)
  p_hi <- as.double(y_upper)

  ok <- is.finite(p_t) & is.finite(p_y)
  x_dom <- NULL
  if (!is.null(x_range) && (!is.null(x_range$lo_display) || !is.null(x_range$hi_display))) {
    if (!is.null(x_range$lo_display)) ok <- ok & (p_t >= x_range$lo_display)
    if (!is.null(x_range$hi_display)) ok <- ok & (p_t <= x_range$hi_display)
    fin_t <- p_t[is.finite(p_t)]
    if (length(fin_t) > 0L) {
      lo_d <- x_range$lo_display %||% min(fin_t)
      hi_d <- x_range$hi_display %||% max(fin_t)
      if (hi_d > lo_d) x_dom <- c(lo_d, hi_d)
    }
  }

  p_idx <- which(ok)
  if (length(p_idx) == 0L) p_idx <- which(is.finite(p_t) & is.finite(p_y))
  if (length(p_idx) == 0L) stop("No finite forecast values available to plot.", call. = FALSE)

  p_ds_vis <- jaspNg::jasp_format_time_value(p_t[p_idx], is_date = is_date, format = "iso")
  has_rib  <- all(is.finite(p_lo[p_idx])) && all(is.finite(p_hi[p_idx]))

  # Determine active observed points and logistic bounds
  h_t   <- as.double(hist_t)
  h_y   <- as.double(hist_y)
  h_idx <- integer(0)
  if (identical(plot_kind, "yhat") && isTRUE(show_data_points) && length(h_t) > 0L) {
    h_ok <- is.finite(h_t) & is.finite(h_y)
    if (!is.null(x_range)) {
      if (!is.null(x_range$lo_display)) h_ok <- h_ok & (h_t >= x_range$lo_display)
      if (!is.null(x_range$hi_display)) h_ok <- h_ok & (h_t <= x_range$hi_display)
    }
    h_idx <- which(h_ok)
  }

  use_cap   <- identical(plot_kind, "yhat") && isTRUE(show_cap) && !is.null(cap) && all(is.finite(as.double(cap)[p_idx]))
  use_floor <- identical(plot_kind, "yhat") && isTRUE(show_floor) && !is.null(floor) && all(is.finite(as.double(floor)[p_idx]))
  use_pts   <- length(h_idx) > 0L

  main_series_lbl <- if (identical(plot_kind, "yhat")) "Forecast" else "Trend"
  is_multi_series <- use_pts || use_cap || use_floor

  series_dom <- main_series_lbl
  series_rng <- .PROPHET_BLUE
  if (use_pts) {
    series_dom <- c(series_dom, "Observed")
    series_rng <- c(series_rng, .PROPHET_SLATE)
  }
  if (use_cap) {
    series_dom <- c(series_dom, "Carrying Capacity")
    series_rng <- c(series_rng, .PROPHET_TEAL)
  }
  if (use_floor) {
    series_dom <- c(series_dom, "Saturating Minimum")
    series_rng <- c(series_rng, .PROPHET_PURPLE)
  }

  color_enc <- if (is_multi_series) {
    jaspGraphsNg::vl_n(
      "series",
      title  = "Series",
      sort   = series_dom,
      scale  = jaspGraphsNg::vl_scale(domain = as.list(series_dom), range = as.list(series_rng)),
      legend = jaspGraphsNg::vl_legend(title = "Series")
    )
  } else {
    NULL
  }

  x_pair <- .prophet_time_x_encoding("ds", time_label, is_date = is_date, time_meta = time_meta, x_domain = x_dom)
  x_enc  <- x_pair$x
  x_tt   <- x_pair$tooltip
  y_sc   <- jaspGraphsNg::vl_scale(zero = FALSE)

  layers <- list()

  # 1. Shaded uncertainty ribbon
  if (isTRUE(has_rib)) {
    rib_df <- data.frame(
      ds = p_ds_vis,
      lo = p_lo[p_idx],
      hi = p_hi[p_idx],
      stringsAsFactors = FALSE
    )
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(rib_df) |>
      jaspGraphsNg::vl_mark_area(opacity = 0.28, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x  = x_enc,
        y  = jaspGraphsNg::vl_q("lo", title = dep_label, scale = y_sc),
        y2 = jaspGraphsNg::vl_field("hi")
      )
  }

  # 2. Optional historical observed data points (with _row_id brushing)
  if (use_pts) {
    h_ds_vis <- jaspNg::jasp_format_time_value(h_t[h_idx], is_date = is_date, format = "iso")
    has_sel <- !is.null(hist_row_ids)
    if (isTRUE(has_sel)) {
      pt_df <- data.frame(
        `_row_id` = as.integer(hist_row_ids[h_idx]),
        ds        = h_ds_vis,
        y         = h_y[h_idx],
        series    = rep("Observed", length(h_idx)),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(pt_df) |>
        jaspGraphsNg::vl_mark_circle(size = 36, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x       = x_enc,
          y       = jaspGraphsNg::vl_q("y", title = dep_label, scale = y_sc),
          color   = color_enc,
          opacity = jaspGraphsNg::vl_cond("jasp_select", 0.85, 0.20),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row"),
            jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
            x_tt,
            jaspGraphsNg::vl_tooltip("y:Q", title = paste("Observed", dep_label), format = ".4g")
          )
        ) |>
        jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
    } else {
      pt_df <- data.frame(
        ds     = h_ds_vis,
        y      = h_y[h_idx],
        series = rep("Observed", length(h_idx)),
        stringsAsFactors = FALSE
      )
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(pt_df) |>
        jaspGraphsNg::vl_mark_circle(size = 36, opacity = 0.82, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x       = x_enc,
          y       = jaspGraphsNg::vl_q("y", title = dep_label, scale = y_sc),
          color   = color_enc,
          tooltip = list(
            jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
            x_tt,
            jaspGraphsNg::vl_tooltip("y:Q", title = paste("Observed", dep_label), format = ".4g")
          )
        )
    }
  }

  # 3. Main forecast / trend line
  line_df <- data.frame(
    step   = seq_along(p_idx),
    ds     = p_ds_vis,
    y      = p_y[p_idx],
    lo     = p_lo[p_idx],
    hi     = p_hi[p_idx],
    series = rep(main_series_lbl, length(p_idx)),
    stringsAsFactors = FALSE
  )
  line_tt <- list(
    x_tt,
    jaspGraphsNg::vl_tooltip("y:Q", title = main_series_lbl, format = ".4g")
  )
  if (isTRUE(has_rib)) {
    line_tt <- c(line_tt, list(
      jaspGraphsNg::vl_tooltip("lo:Q", title = "Lower", format = ".4g"),
      jaspGraphsNg::vl_tooltip("hi:Q", title = "Upper", format = ".4g")
    ))
  }
  if (is_multi_series) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(line_df) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = x_enc,
        y       = jaspGraphsNg::vl_q("y", title = dep_label, scale = y_sc),
        color   = color_enc,
        order   = jaspGraphsNg::vl_q("step"),
        tooltip = c(list(jaspGraphsNg::vl_tooltip("series:N", title = "Series")), line_tt)
      )
  } else {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(line_df) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = x_enc,
        y       = jaspGraphsNg::vl_q("y", title = dep_label, scale = y_sc),
        order   = jaspGraphsNg::vl_q("step"),
        tooltip = line_tt
      )
  }

  # 4. Optional logistic carrying capacity & saturating minimum dashed lines
  if (use_cap) {
    cap_df <- data.frame(
      step   = seq_along(p_idx),
      ds     = p_ds_vis,
      cap    = as.double(cap)[p_idx],
      series = rep("Carrying Capacity", length(p_idx)),
      stringsAsFactors = FALSE
    )
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(cap_df) |>
      jaspGraphsNg::vl_mark_line(strokeDash = c(5, 3), strokeWidth = 1.4, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = x_enc,
        y       = jaspGraphsNg::vl_q("cap", title = dep_label, scale = y_sc),
        color   = color_enc,
        order   = jaspGraphsNg::vl_q("step"),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
          x_tt,
          jaspGraphsNg::vl_tooltip("cap:Q", title = "Carrying Capacity", format = ".4g")
        )
      )
  }

  if (use_floor) {
    fl_df <- data.frame(
      step   = seq_along(p_idx),
      ds     = p_ds_vis,
      floor  = as.double(floor)[p_idx],
      series = rep("Saturating Minimum", length(p_idx)),
      stringsAsFactors = FALSE
    )
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(fl_df) |>
      jaspGraphsNg::vl_mark_line(strokeDash = c(5, 3), strokeWidth = 1.4, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = x_enc,
        y       = jaspGraphsNg::vl_q("floor", title = dep_label, scale = y_sc),
        color   = color_enc,
        order   = jaspGraphsNg::vl_q("step"),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
          x_tt,
          jaspGraphsNg::vl_tooltip("floor:Q", title = "Saturating Minimum", format = ".4g")
        )
      )
  }

  # 5. Optional vertical changepoint rules
  if (isTRUE(show_changepoints) && length(changepoints_t) > 0L) {
    cp_arr <- as.double(changepoints_t)
    cp_ok <- is.finite(cp_arr)
    if (!is.null(x_range)) {
      if (!is.null(x_range$lo_display)) cp_ok <- cp_ok & (cp_arr >= x_range$lo_display)
      if (!is.null(x_range$hi_display)) cp_ok <- cp_ok & (cp_arr <= x_range$hi_display)
    }
    cp_vis <- cp_arr[cp_ok]
    if (length(cp_vis) > 0L) {
      cp_df <- data.frame(
        ds = jaspNg::jasp_format_time_value(cp_vis, is_date = is_date, format = "iso"),
        stringsAsFactors = FALSE
      )
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(cp_df) |>
        jaspGraphsNg::vl_mark_rule(color = .PROPHET_VERMILION, opacity = 0.55, strokeWidth = 1.1, clip = TRUE) |>
        jaspGraphsNg::vl_encode(x = x_enc)
    }
  }

  # 6. Vertical dashed rule marking the end of training history
  fin_h <- h_t[is.finite(h_t)]
  if (length(fin_h) > 0L) {
    last_h <- max(fin_h)
    in_view <- TRUE
    if (!is.null(x_range)) {
      if (!is.null(x_range$lo_display) && last_h < x_range$lo_display) in_view <- FALSE
      if (!is.null(x_range$hi_display) && last_h > x_range$hi_display) in_view <- FALSE
    }
    if (isTRUE(in_view)) {
      end_df <- data.frame(
        ds = jaspNg::jasp_format_time_value(last_h, is_date = is_date, format = "iso"),
        stringsAsFactors = FALSE
      )
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(end_df) |>
        jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), strokeWidth = 1.2, opacity = 0.75, clip = TRUE) |>
        jaspGraphsNg::vl_encode(x = x_enc)
    }
  }

  chart <- jaspGraphsNg::vl_layer(layers)
  if (is_multi_series) {
    chart <- chart |>
      jaspGraphsNg::vl_resolve_scale(color = "shared") |>
      jaspGraphsNg::vl_resolve_legend(color = "shared")
  }
  chart |> jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── 3. Seasonality Plot ───────────────────────────────────────────────────────

.prophet_plot_seasonality <- function(ds_epochs, values, lower, upper,
                                      dep_label = "Dependent",
                                      period_raw = 7.0, unit = "days",
                                      mode = c("additive", "multiplicative"),
                                      width = 480L, height = 320L) {
  mode <- match.arg(mode)
  ax_spec <- .prophet_seasonality_axis_spec(period_raw, unit)
  ds_vis <- jaspNg::jasp_format_time_value(as.double(ds_epochs), is_date = TRUE, format = "iso")
  vals <- as.double(values)
  lo   <- as.double(lower)
  hi   <- as.double(upper)

  df_s <- data.frame(
    step = seq_along(vals),
    ds   = ds_vis,
    y    = vals,
    lo   = lo,
    hi   = hi,
    stringsAsFactors = FALSE
  )

  x_enc <- jaspGraphsNg::vl_temporal(
    "ds",
    title = ax_spec$label,
    axis  = jaspGraphsNg::vl_axis(format = ax_spec$format)
  )
  is_mult <- identical(mode, "multiplicative")
  y_title <- if (is_mult) paste0(dep_label, " (%)") else dep_label
  y_sc    <- jaspGraphsNg::vl_scale(zero = FALSE)
  y_ax    <- if (is_mult) jaspGraphsNg::vl_axis(format = ".0%") else NULL

  make_y <- function(fld) {
    if (!is.null(y_ax)) {
      jaspGraphsNg::vl_q(fld, title = y_title, scale = y_sc, axis = y_ax)
    } else {
      jaspGraphsNg::vl_q(fld, title = y_title, scale = y_sc)
    }
  }

  layers <- list()
  if (all(is.finite(lo)) && all(is.finite(hi))) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df_s) |>
      jaspGraphsNg::vl_mark_area(opacity = 0.28, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = x_enc, y = make_y("lo"), y2 = jaspGraphsNg::vl_field("hi"))
  }

  layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df_s) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, color = .PROPHET_BLUE, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = x_enc,
      y       = make_y("y"),
      order   = jaspGraphsNg::vl_q("step"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("ds:T", title = ax_spec$label, format = ax_spec$format),
        jaspGraphsNg::vl_tooltip("y:Q", title = y_title, format = if (is_mult) ".1%" else ".4g")
      )
    )

  chart <- if (length(layers) == 1L) layers[[1L]] else jaspGraphsNg::vl_layer(layers)
  chart |> jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── 4. Covariate Plot ─────────────────────────────────────────────────────────

.prophet_plot_covariate <- function(t_display, values, row_ids = NULL,
                                    is_date = TRUE, time_meta = NULL,
                                    time_label = "Time", cov_label = "Covariate",
                                    plot_type = c("both", "points", "line"),
                                    mode = c("additive", "multiplicative"),
                                    width = 480L, height = 320L) {
  plot_type <- match.arg(plot_type)
  mode <- match.arg(mode)

  t_arr <- as.double(t_display)
  v_arr <- as.double(values)
  idx <- which(is.finite(t_arr) & is.finite(v_arr))
  if (length(idx) == 0L) stop("No finite covariate observations to plot.", call. = FALSE)

  t_vis <- jaspNg::jasp_format_time_value(t_arr[idx], is_date = is_date, format = "iso")
  v_vis <- v_arr[idx]

  x_pair <- .prophet_time_x_encoding("ds", time_label, is_date = is_date, time_meta = time_meta)
  x_enc  <- x_pair$x
  x_tt   <- x_pair$tooltip

  is_mult <- identical(mode, "multiplicative")
  y_sc    <- jaspGraphsNg::vl_scale(zero = FALSE)
  y_enc   <- if (is_mult) {
    jaspGraphsNg::vl_q("y", title = cov_label, scale = y_sc, axis = jaspGraphsNg::vl_axis(format = ".0%"))
  } else {
    jaspGraphsNg::vl_q("y", title = cov_label, scale = y_sc)
  }

  layers <- list()
  if (plot_type %in% c("line", "both")) {
    line_df <- data.frame(step = seq_along(idx), ds = t_vis, y = v_vis, stringsAsFactors = FALSE)
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(line_df) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 1.75, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = x_enc,
        y       = y_enc,
        order   = jaspGraphsNg::vl_q("step"),
        tooltip = list(x_tt, jaspGraphsNg::vl_tooltip("y:Q", title = cov_label, format = ".4g"))
      )
  }

  if (plot_type %in% c("points", "both")) {
    has_sel <- !is.null(row_ids)
    if (isTRUE(has_sel)) {
      pt_df <- data.frame(
        `_row_id` = as.integer(row_ids[idx]),
        ds        = t_vis,
        y         = v_vis,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(pt_df) |>
        jaspGraphsNg::vl_mark_circle(size = 42, color = .PROPHET_SLATE, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x       = x_enc,
          y       = y_enc,
          opacity = jaspGraphsNg::vl_cond("jasp_select", 0.85, 0.2),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row"),
            x_tt,
            jaspGraphsNg::vl_tooltip("y:Q", title = cov_label, format = ".4g")
          )
        ) |>
        jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
    } else {
      pt_df <- data.frame(ds = t_vis, y = v_vis, stringsAsFactors = FALSE)
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(pt_df) |>
        jaspGraphsNg::vl_mark_circle(size = 42, color = .PROPHET_SLATE, opacity = 0.85, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x       = x_enc,
          y       = y_enc,
          tooltip = list(x_tt, jaspGraphsNg::vl_tooltip("y:Q", title = cov_label, format = ".4g"))
        )
    }
  }

  chart <- if (length(layers) == 1L) layers[[1L]] else jaspGraphsNg::vl_layer(layers)
  chart |> jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── 5. Cross-Validation Performance Plot (Multi-Series with Shared Legend) ────

.prophet_plot_performance <- function(sample_horizon, sample_values,
                                      mean_horizon, mean_values,
                                      metric_label = "MSE",
                                      unit_label = "days",
                                      is_percentage = FALSE,
                                      width = 480L, height = 320L) {
  mult <- if (isTRUE(is_percentage)) 100.0 else 1.0
  s_h <- as.double(sample_horizon)
  s_v <- as.double(sample_values) * mult
  m_h <- as.double(mean_horizon)
  m_v <- as.double(mean_values) * mult

  ok_s <- is.finite(s_h) & is.finite(s_v)
  ok_m <- is.finite(m_h) & is.finite(m_v)

  df_pts <- data.frame(
    horizon = s_h[ok_s],
    val     = s_v[ok_s],
    series  = rep("Cutoff error", sum(ok_s)),
    stringsAsFactors = FALSE
  )
  df_mean <- data.frame(
    step    = seq_len(sum(ok_m)),
    horizon = m_h[ok_m],
    val     = m_v[ok_m],
    series  = rep("Mean", sum(ok_m)),
    stringsAsFactors = FALSE
  )

  x_title <- sprintf("Horizon (%s)", unit_label)
  y_title <- if (isTRUE(is_percentage)) paste0(metric_label, " (%)") else metric_label

  x_enc <- jaspGraphsNg::vl_q("horizon", title = x_title)
  y_enc <- jaspGraphsNg::vl_q("val", title = y_title)

  series_dom <- c("Mean", "Cutoff error")
  series_rng <- c(.PROPHET_VERMILION, .PROPHET_SLATE)
  color_enc <- jaspGraphsNg::vl_n(
    "series",
    title  = "Series",
    sort   = series_dom,
    scale  = jaspGraphsNg::vl_scale(domain = as.list(series_dom), range = as.list(series_rng)),
    legend = jaspGraphsNg::vl_legend(title = "Series")
  )

  pts_layer <- jaspGraphsNg::vl_chart(df_pts) |>
    jaspGraphsNg::vl_mark_circle(size = 34, opacity = 0.55, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = x_enc,
      y       = y_enc,
      color   = color_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
        jaspGraphsNg::vl_tooltip("horizon:Q", title = x_title, format = ".3g"),
        jaspGraphsNg::vl_tooltip("val:Q", title = y_title, format = ".4g")
      )
    )

  mean_layer <- jaspGraphsNg::vl_chart(df_mean) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = x_enc,
      y       = y_enc,
      color   = color_enc,
      order   = jaspGraphsNg::vl_q("step"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
        jaspGraphsNg::vl_tooltip("horizon:Q", title = x_title, format = ".3g"),
        jaspGraphsNg::vl_tooltip("val:Q", title = paste("Mean", y_title), format = ".4g")
      )
    )

  jaspGraphsNg::vl_layer(pts_layer, mean_layer) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── 6. Changepoint Plot ───────────────────────────────────────────────────────

.prophet_plot_changepoints <- function(changepoints_t, deltas,
                                       is_date = TRUE, time_meta = NULL,
                                       time_label = "Time",
                                       width = 480L, height = 320L) {
  cp_t <- as.double(changepoints_t)
  d_v  <- as.double(deltas)
  ok   <- is.finite(cp_t) & is.finite(d_v)
  cp_t <- cp_t[ok]
  d_v  <- d_v[ok]
  if (length(cp_t) == 0L) stop("No finite changepoint estimates to plot.", call. = FALSE)

  df_cp <- data.frame(
    ds    = jaspNg::jasp_format_time_value(cp_t, is_date = is_date, format = "iso"),
    delta = d_v,
    zero  = rep(0.0, length(d_v)),
    stringsAsFactors = FALSE
  )

  x_pair <- .prophet_time_x_encoding("ds", time_label, is_date = is_date, time_meta = time_meta)
  x_enc  <- x_pair$x
  x_tt   <- x_pair$tooltip
  y_title <- "Change in growth rate (\u03B4)"

  zero_rule <- jaspGraphsNg::vl_chart(data.frame(z = 0.0)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), opacity = 0.6, clip = TRUE) |>
    jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("z", title = y_title))

  stems <- jaspGraphsNg::vl_chart(df_cp) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 1.5, color = .PROPHET_BLUE, opacity = 0.75, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x  = x_enc,
      y  = jaspGraphsNg::vl_q("zero", title = y_title),
      y2 = jaspGraphsNg::vl_field("delta")
    )

  pts <- jaspGraphsNg::vl_chart(df_cp) |>
    jaspGraphsNg::vl_mark_circle(size = 55, color = .PROPHET_BLUE, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = x_enc,
      y       = jaspGraphsNg::vl_q("delta", title = y_title),
      tooltip = list(
        x_tt,
        jaspGraphsNg::vl_tooltip("delta:Q", title = y_title, format = ".5g")
      )
    )

  jaspGraphsNg::vl_layer(zero_rule, stems, pts) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── 7. Posterior Marginal Density Plot (MCMC) ─────────────────────────────────

.prophet_plot_posterior <- function(draws, param_label,
                                    ci_lower, ci_upper,
                                    point_est = NULL,
                                    ci_level = 0.95,
                                    width = 480L, height = 320L) {
  kd <- .prophet_kde_safe(draws)
  max_y <- max(kd$y, na.rm = TRUE)
  if (!is.finite(max_y) || max_y <= 0.0) max_y <- 1.0
  y_bar <- 1.05 * max_y
  tick_half <- 0.04 * max_y
  ci_pct <- as.integer(round(ci_level * 100.0))

  df_curve <- data.frame(x = kd$x, density = kd$y)
  x_enc <- jaspGraphsNg::vl_q("x", title = param_label, scale = jaspGraphsNg::vl_scale(zero = FALSE))
  y_title <- "Density"
  y_enc <- jaspGraphsNg::vl_q("density", title = y_title)

  layers <- list(
    jaspGraphsNg::vl_chart(df_curve) |>
      jaspGraphsNg::vl_mark_area(opacity = 0.22, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = x_enc, y = y_enc),
    jaspGraphsNg::vl_chart(df_curve) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = x_enc,
        y       = y_enc,
        tooltip = list(
          jaspGraphsNg::vl_tooltip("x:Q", title = param_label, format = ".4g"),
          jaspGraphsNg::vl_tooltip("density:Q", title = y_title, format = ".4g")
        )
      )
  )

  if (is.finite(ci_lower) && is.finite(ci_upper)) {
    df_bar <- data.frame(lo = as.double(ci_lower), hi = as.double(ci_upper), y = y_bar)
    df_ticks <- data.frame(
      x    = c(as.double(ci_lower), as.double(ci_upper)),
      y_lo = c(y_bar - tick_half, y_bar - tick_half),
      y_hi = c(y_bar + tick_half, y_bar + tick_half)
    )
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df_bar) |>
      jaspGraphsNg::vl_mark_rule(strokeWidth = 2.0, color = .PROPHET_VERMILION, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = jaspGraphsNg::vl_q("lo", title = param_label, scale = jaspGraphsNg::vl_scale(zero = FALSE)),
        x2      = jaspGraphsNg::vl_field("hi"),
        y       = jaspGraphsNg::vl_q("y", title = y_title),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("lo:Q", title = sprintf("%d%% CrI Lower", ci_pct), format = ".4g"),
          jaspGraphsNg::vl_tooltip("hi:Q", title = sprintf("%d%% CrI Upper", ci_pct), format = ".4g")
        )
      )
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df_ticks) |>
      jaspGraphsNg::vl_mark_rule(strokeWidth = 2.0, color = .PROPHET_VERMILION, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x  = jaspGraphsNg::vl_q("x", title = param_label, scale = jaspGraphsNg::vl_scale(zero = FALSE)),
        y  = jaspGraphsNg::vl_q("y_lo", title = y_title),
        y2 = jaspGraphsNg::vl_field("y_hi")
      )
  }

  if (!is.null(point_est) && is.finite(point_est)) {
    df_pt <- data.frame(x = as.double(point_est), y = y_bar)
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df_pt) |>
      jaspGraphsNg::vl_mark_circle(size = 56, color = .PROPHET_VERMILION, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = jaspGraphsNg::vl_q("x", title = param_label, scale = jaspGraphsNg::vl_scale(zero = FALSE)),
        y       = jaspGraphsNg::vl_q("y", title = y_title),
        tooltip = list(jaspGraphsNg::vl_tooltip("x:Q", title = "Posterior Mean", format = ".4g"))
      )
  }

  jaspGraphsNg::vl_layer(layers) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}
