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

.prophet_filter_x_range <- function(t_arr, ok, x_range = NULL) {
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
  list(ok = ok, x_dom = x_dom)
}

.prophet_apply_y_breaks <- function(chart, y_vals, is_percent = FALSE, n_ticks = 6L) {
  y_fin <- as.double(y_vals)
  y_fin <- y_fin[is.finite(y_fin)]
  if (length(y_fin) == 0L) return(chart)

  rng <- range(y_fin)
  if (rng[2L] <= rng[1L]) {
    pad <- if (rng[1L] != 0.0) abs(rng[1L]) * 0.1 else 1.0
    rng <- c(rng[1L] - pad, rng[2L] + pad)
  }
  y_brks <- as.numeric(pretty(rng, n = as.integer(n_ticks)))
  if (length(y_brks) >= 2L) {
    step <- y_brks[2L] - y_brks[1L]
    if (min(y_brks) > rng[1L] + 1e-12) y_brks <- c(min(y_brks) - step, y_brks)
    if (max(y_brks) < rng[2L] - 1e-12) y_brks <- c(y_brks, max(y_brks) + step)
  }
  y_sc <- jaspGraphsNg::vl_scale(domain = c(min(y_brks), max(y_brks)), zero = FALSE, nice = FALSE)
  patch_y <- function(y_enc) {
    if (!is.list(y_enc)) return(y_enc)
    y_enc$scale <- y_sc
    ax <- if (is.list(y_enc$axis)) y_enc$axis else list()
    ax$values <- I(as.list(y_brks))
    if (isTRUE(is_percent)) ax$format <- ".0%"
    y_enc$axis <- ax
    y_enc
  }

  spec <- unclass(chart)
  if (!is.null(spec$layer)) {
    spec$layer <- I(lapply(unclass(spec$layer), function(ly) {
      if (is.list(ly$encoding) && is.list(ly$encoding$y)) {
        ly$encoding$y <- patch_y(ly$encoding$y)
      }
      ly
    }))
  } else if (is.list(spec$encoding) && is.list(spec$encoding$y)) {
    spec$encoding$y <- patch_y(spec$encoding$y)
  }
  structure(spec, class = "jasp_vl_spec")
}

.prophet_apply_x_domain <- function(chart, x_dom, is_date) {
  if (is.null(x_dom) || length(x_dom) != 2L || !all(is.finite(x_dom)) || x_dom[2L] <= x_dom[1L]) {
    return(chart)
  }
  x_sc <- jaspGraphsNg::jg_time_axis_encoding("t", "", is_date = is_date, domain = x_dom)$x$scale
  spec <- unclass(chart)
  if (!is.null(spec$layer)) {
    spec$layer <- I(lapply(unclass(spec$layer), function(ly) {
      if (is.list(ly$encoding) && is.list(ly$encoding$x)) ly$encoding$x$scale <- x_sc
      ly
    }))
  } else if (is.list(spec$encoding) && is.list(spec$encoding$x)) {
    spec$encoding$x$scale <- x_sc
  }
  structure(spec, class = "jasp_vl_spec")
}

.prophet_seasonality_axis_spec <- function(period_raw, unit) {
  days_period <- as.double(period_raw) * unname(jaspNg::JASP_UNIT_TO_DAYS[[unit]] %||% 1.0)
  if (days_period <= 3.0 / 1440.0) return(list(format = "%M:%S", label = "Time (min:sec)"))
  if (days_period <= 1.0 / 8.0)    return(list(format = "%H:%M", label = "Time (hour:min)"))
  if (days_period <= 3.0)          return(list(format = "%H",    label = "Time (hour)"))
  if (days_period <= 15.0)         return(list(format = "%a",    label = "Weekday"))
  if (days_period <= 29.0)         return(list(format = "%d",    label = "Time (day)"))
  if (days_period <= 183.0)        return(list(format = "%m-%d", label = "Time (month-day)"))
  if (days_period <= 366.0)        return(list(format = "%m",    label = "Time (month)"))
  if (days_period <= 3.0 * 366.0)  return(list(format = "%b",    label = "Time (month)"))
  list(format = "%Y", label = "Time (year)")
}

.prophet_kde_safe <- function(values, n_grid = 256L) {
  arr <- as.double(values)
  arr <- arr[is.finite(arr)]
  if (length(arr) < 2L) {
    x0 <- if (length(arr) == 1L) arr[1L] else 0.0
    return(list(x = c(x0 - 1.0, x0, x0 + 1.0), y = c(0.0, 1.0, 0.0)))
  }
  kd <- jaspGraphsNg::jg_fft_kde(arr, n_grid = as.integer(n_grid))
  list(x = as.double(kd$x), y = as.double(kd$y))
}

.prophet_vrule_layer <- function(t_vals, is_date, x_enc, ...) {
  df <- data.frame(
    ds = jaspNg::jasp_format_time_value(as.double(t_vals), is_date = is_date, format = "iso"),
    stringsAsFactors = FALSE
  )
  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_rule(..., clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = x_enc)
}

# ── 1. History Plot (via jaspGraphsNg::jg_time_series) ───────────────────────

.prophet_plot_history <- function(t_display, y, row_ids = NULL,
                                  is_date = TRUE, time_meta = NULL,
                                  time_label = "Time", dep_label = "Dependent",
                                  plot_type = c("points", "line", "both"),
                                  x_range = NULL,
                                  width = 480L, height = 320L) {
  plot_type <- match.arg(plot_type)
  t_arr <- as.double(t_display)
  y_arr <- as.double(y)
  flt   <- .prophet_filter_x_range(t_arr, is.finite(t_arr) & is.finite(y_arr), x_range)
  idx   <- which(flt$ok)
  if (length(idx) == 0L) {
    stop("No finite history observations fall within the requested time interval.", call. = FALSE)
  }

  chart <- jaspGraphsNg::jg_time_series(
    t            = t_arr[idx],
    y            = y_arr[idx],
    row_ids      = if (!is.null(row_ids)) as.integer(row_ids[idx]) else NULL,
    is_date      = is_date,
    time_meta    = time_meta,
    x_label      = time_label,
    y_label      = dep_label,
    plot_type    = plot_type,
    distribution = "none",
    selectable   = !is.null(row_ids),
    width        = as.integer(width),
    height       = as.integer(height)
  )
  chart <- .prophet_apply_y_breaks(chart, y_arr[idx], is_percent = FALSE)
  .prophet_apply_x_domain(chart, flt$x_dom, is_date = is_date)
}

# ── 2. Forecast Plots (Overall & Trend, with Multi-Series Shared Legend) ─────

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

  flt   <- .prophet_filter_x_range(p_t, is.finite(p_t) & is.finite(p_y), x_range)
  p_idx <- which(flt$ok)
  if (length(p_idx) == 0L) p_idx <- which(is.finite(p_t) & is.finite(p_y))
  if (length(p_idx) == 0L) stop("No finite forecast values available to plot.", call. = FALSE)

  p_ds_vis <- jaspNg::jasp_format_time_value(p_t[p_idx], is_date = is_date, format = "iso")
  has_rib  <- all(is.finite(p_lo[p_idx])) && all(is.finite(p_hi[p_idx]))

  h_t   <- as.double(hist_t)
  h_y   <- as.double(hist_y)
  h_idx <- integer(0)
  if (identical(plot_kind, "yhat") && isTRUE(show_data_points) && length(h_t) > 0L) {
    h_idx <- which(.prophet_filter_x_range(h_t, is.finite(h_t) & is.finite(h_y), x_range)$ok)
  }

  use_cap   <- identical(plot_kind, "yhat") && isTRUE(show_cap) && !is.null(cap) && all(is.finite(as.double(cap)[p_idx]))
  use_floor <- identical(plot_kind, "yhat") && isTRUE(show_floor) && !is.null(floor) && all(is.finite(as.double(floor)[p_idx]))
  use_pts   <- length(h_idx) > 0L

  main_lbl        <- if (identical(plot_kind, "yhat")) "Forecast" else "Trend"
  is_multi_series <- use_pts || use_cap || use_floor
  series_dom      <- c(main_lbl, if (use_pts) "Observed", if (use_cap) "Carrying Capacity", if (use_floor) "Saturating Minimum")
  series_rng      <- c(.PROPHET_BLUE, if (use_pts) .PROPHET_SLATE, if (use_cap) .PROPHET_TEAL, if (use_floor) .PROPHET_PURPLE)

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

  x_pair <- jaspGraphsNg::jg_time_axis_encoding(
    "ds", time_label,
    is_date   = is_date,
    time_meta = time_meta,
    domain    = flt$x_dom,
    zero      = FALSE
  )
  x_enc <- x_pair$x
  x_tt  <- x_pair$tooltip
  y_sc  <- jaspGraphsNg::vl_scale(zero = FALSE)

  layers <- list()

  # 1. Shaded uncertainty ribbon
  if (isTRUE(has_rib)) {
    rib_df <- data.frame(ds = p_ds_vis, lo = p_lo[p_idx], hi = p_hi[p_idx], stringsAsFactors = FALSE)
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(rib_df) |>
      jaspGraphsNg::vl_mark_area(opacity = 0.28, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = x_enc, y = jaspGraphsNg::vl_q("lo", title = dep_label, scale = y_sc), y2 = jaspGraphsNg::vl_field("hi"))
  }

  # 2. Optional historical observed data points (with _row_id brushing)
  if (use_pts) {
    has_sel <- !is.null(hist_row_ids)
    pt_df <- data.frame(
      ds     = jaspNg::jasp_format_time_value(h_t[h_idx], is_date = is_date, format = "iso"),
      y      = h_y[h_idx],
      series = rep("Observed", length(h_idx)),
      stringsAsFactors = FALSE
    )
    pt_tt <- list(
      jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
      x_tt,
      jaspGraphsNg::vl_tooltip("y:Q", title = paste("Observed", dep_label), format = ".4g")
    )
    if (has_sel) {
      pt_df[["_row_id"]] <- as.integer(hist_row_ids[h_idx])
      pt_tt <- c(list(jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row")), pt_tt)
    }
    pt_layer <- jaspGraphsNg::vl_chart(pt_df) |>
      jaspGraphsNg::vl_mark_circle(size = 36, opacity = if (has_sel) NULL else 0.82, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = x_enc,
        y       = jaspGraphsNg::vl_q("y", title = dep_label, scale = y_sc),
        color   = color_enc,
        opacity = if (has_sel) jaspGraphsNg::vl_cond("jasp_select", 0.85, 0.20) else NULL,
        tooltip = pt_tt
      )
    if (has_sel) {
      pt_layer <- pt_layer |> jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
    }
    layers[[length(layers) + 1L]] <- pt_layer
  }

  # 3. Main forecast / trend line
  line_df <- data.frame(
    step = seq_along(p_idx), ds = p_ds_vis, y = p_y[p_idx],
    lo = p_lo[p_idx], hi = p_hi[p_idx], series = rep(main_lbl, length(p_idx)),
    stringsAsFactors = FALSE
  )
  line_tt <- c(
    if (is_multi_series) list(jaspGraphsNg::vl_tooltip("series:N", title = "Series")),
    list(x_tt, jaspGraphsNg::vl_tooltip("y:Q", title = main_lbl, format = ".4g")),
    if (has_rib) list(
      jaspGraphsNg::vl_tooltip("lo:Q", title = "Lower", format = ".4g"),
      jaspGraphsNg::vl_tooltip("hi:Q", title = "Upper", format = ".4g")
    )
  )
  layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(line_df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, color = if (is_multi_series) NULL else .PROPHET_BLUE, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = x_enc,
      y       = jaspGraphsNg::vl_q("y", title = dep_label, scale = y_sc),
      color   = color_enc,
      order   = jaspGraphsNg::vl_q("step"),
      tooltip = line_tt
    )

  # 4. Optional logistic carrying capacity & saturating minimum dashed lines
  bound_specs <- list(
    if (use_cap)   list(vals = as.double(cap)[p_idx],   label = "Carrying Capacity"),
    if (use_floor) list(vals = as.double(floor)[p_idx], label = "Saturating Minimum")
  )
  for (bs in Filter(Negate(is.null), bound_specs)) {
    bdf <- data.frame(step = seq_along(p_idx), ds = p_ds_vis, val = bs$vals,
                      series = rep(bs$label, length(p_idx)), stringsAsFactors = FALSE)
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(bdf) |>
      jaspGraphsNg::vl_mark_line(strokeDash = c(5, 3), strokeWidth = 1.4, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = x_enc,
        y       = jaspGraphsNg::vl_q("val", title = dep_label, scale = y_sc),
        color   = color_enc,
        order   = jaspGraphsNg::vl_q("step"),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("series:N", title = "Series"),
          x_tt,
          jaspGraphsNg::vl_tooltip("val:Q", title = bs$label, format = ".4g")
        )
      )
  }

  # 5. Optional vertical changepoint rules
  if (isTRUE(show_changepoints) && length(changepoints_t) > 0L) {
    cp_arr <- as.double(changepoints_t)
    cp_vis <- cp_arr[.prophet_filter_x_range(cp_arr, is.finite(cp_arr), x_range)$ok]
    if (length(cp_vis) > 0L) {
      layers[[length(layers) + 1L]] <- .prophet_vrule_layer(
        cp_vis, is_date, x_enc, color = .PROPHET_VERMILION, opacity = 0.55, strokeWidth = 1.1
      )
    }
  }

  # 6. Vertical dashed rule marking the end of training history
  fin_h <- h_t[is.finite(h_t)]
  if (length(fin_h) > 0L) {
    last_h <- max(fin_h)
    if (.prophet_filter_x_range(last_h, TRUE, x_range)$ok) {
      layers[[length(layers) + 1L]] <- .prophet_vrule_layer(
        last_h, is_date, x_enc, strokeDash = c(4, 4), strokeWidth = 1.2, opacity = 0.75
      )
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

.prophet_uniform_date_format <- function(span_seconds) {
  span_days <- max(0.0, as.double(span_seconds)) / 86400.0
  if (span_days <= 2.0)   return("%H:%M")
  if (span_days <= 180.0) return("%b %d")
  if (span_days <= 730.0) return("%b %Y")
  "%Y"
}

# ── 3. Seasonality Plot (non-duplicated weekday ticks & full pretty y-range) ──

.prophet_plot_seasonality <- function(ds_epochs, values, lower, upper,
                                      dep_label = "Dependent",
                                      period_raw = 7.0, unit = "days",
                                      mode = c("additive", "multiplicative"),
                                      width = 480L, height = 320L) {
  mode    <- match.arg(mode)
  days_period <- as.double(period_raw) * unname(jaspNg::JASP_UNIT_TO_DAYS[[unit]] %||% 1.0)
  is_custom_multiday <- (days_period > 3.0 && days_period <= 15.0 && abs(days_period - 7.0) >= 1e-6)
  ax_spec <- .prophet_seasonality_axis_spec(period_raw, unit)
  is_mult <- identical(mode, "multiplicative")
  y_title <- if (is_mult) paste0(dep_label, " (%)") else dep_label

  ep_arr  <- as.double(ds_epochs)
  val_arr <- as.double(values)
  lo_arr  <- as.double(lower)
  hi_arr  <- as.double(upper)
  has_rib <- all(is.finite(lo_arr)) && all(is.finite(hi_arr)) && any(hi_arr > lo_arr)

  y_vals <- c(val_arr, if (has_rib) c(lo_arr, hi_arr) else numeric(0))
  y_vals <- y_vals[is.finite(y_vals)]
  y_brks <- if (length(y_vals) > 0L) pretty(range(y_vals), n = 6L) else c(-1, 1)
  y_sc   <- jaspGraphsNg::vl_scale(domain = range(y_brks), nice = FALSE)
  y_ax   <- if (is_mult) jaspGraphsNg::vl_axis(format = ".0%", values = y_brks) else jaspGraphsNg::vl_axis(values = y_brks)
  y_enc  <- jaspGraphsNg::vl_q("mean", title = y_title, scale = y_sc, axis = y_ax)

  if (isTRUE(is_custom_multiday) && length(ep_arr) > 0L) {
    # Non-weekly custom period (e.g. 14-day Biweekly): plot numeric day of period [0, days_period]
    t0 <- min(ep_arr, na.rm = TRUE)
    day_vals <- (ep_arr - t0) / 86400.0
    day_max <- max(days_period, max(day_vals, na.rm = TRUE))
    x_brks <- as.numeric(pretty(c(0.0, day_max), n = 7L))
    all_int <- all(abs(x_brks - round(x_brks)) < 1e-9)
    x_lbl <- "Day of period"
    x_ax <- if (all_int) {
      jaspGraphsNg::vl_axis(title = x_lbl, values = as.list(x_brks), format = ".0f")
    } else {
      jaspGraphsNg::vl_axis(title = x_lbl, values = as.list(x_brks))
    }
    x_sc <- jaspGraphsNg::vl_scale(domain = c(min(0.0, min(x_brks)), max(day_max, max(x_brks))), zero = FALSE, nice = FALSE)
    x_enc <- jaspGraphsNg::vl_q("day", scale = x_sc, axis = x_ax)
    df_s <- data.frame(
      step = seq_along(ep_arr),
      day  = day_vals,
      mean = val_arr,
      lo   = lo_arr,
      hi   = hi_arr,
      stringsAsFactors = FALSE
    )
    x_tt <- jaspGraphsNg::vl_tooltip("day:Q", title = x_lbl, format = ".2g")
  } else {
    df_s <- data.frame(
      step = seq_along(ep_arr),
      t    = jaspNg::jasp_format_time_value(ep_arr, is_date = TRUE, format = "iso"),
      mean = val_arr,
      lo   = lo_arr,
      hi   = hi_arr,
      stringsAsFactors = FALSE
    )
    x_axis <- if (identical(ax_spec$format, "%a") && length(ep_arr) > 0L) {
      t0 <- min(ep_arr, na.rm = TRUE)
      n_days <- max(1L, min(7L, as.integer(round(days_period))))
      tick_ms <- as.numeric((t0 + seq.int(0L, length.out = n_days) * 86400.0) * 1000.0)
      jaspGraphsNg::vl_axis(format = ax_spec$format, values = I(as.list(tick_ms)))
    } else {
      jaspGraphsNg::vl_axis(format = ax_spec$format)
    }
    x_enc <- jaspGraphsNg::vl_temporal("t", title = ax_spec$label, scale = jaspGraphsNg::vl_scale(type = "utc"), axis = x_axis)
    x_tt <- jaspGraphsNg::vl_tooltip("t:T", title = ax_spec$label, format = ax_spec$format)
  }

  layers <- list()
  if (has_rib) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df_s) |>
      jaspGraphsNg::vl_mark_area(opacity = 0.28, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = x_enc,
        y = jaspGraphsNg::vl_q("lo", title = y_title, scale = y_sc, axis = y_ax),
        y2 = jaspGraphsNg::vl_field("hi"),
        order = jaspGraphsNg::vl_q("step")
      )
  }
  layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df_s) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, color = .PROPHET_BLUE, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = x_enc, y = y_enc, order = jaspGraphsNg::vl_q("step"),
      tooltip = list(
        x_tt,
        jaspGraphsNg::vl_tooltip("mean:Q", title = y_title, format = if (is_mult) ".1%" else ".4f")
      )
    )

  jaspGraphsNg::vl_layer(layers) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── 4. Covariate Plot (via jaspGraphsNg::jg_time_series) ─────────────────────

.prophet_plot_covariate <- function(t_display, values, row_ids = NULL,
                                    is_date = TRUE, time_meta = NULL,
                                    time_label = "Time", cov_label = "Covariate",
                                    plot_type = c("both", "points", "line"),
                                    mode = c("additive", "multiplicative"),
                                    width = 480L, height = 320L) {
  plot_type <- match.arg(plot_type)
  mode      <- match.arg(mode)
  t_arr     <- as.double(t_display)
  v_arr     <- as.double(values)
  idx       <- which(is.finite(t_arr) & is.finite(v_arr))
  if (length(idx) == 0L) stop("No finite covariate observations to plot.", call. = FALSE)

  chart <- jaspGraphsNg::jg_time_series(
    t            = t_arr[idx],
    y            = v_arr[idx],
    row_ids      = if (!is.null(row_ids)) as.integer(row_ids[idx]) else NULL,
    is_date      = is_date,
    time_meta    = time_meta,
    y_meta       = if (identical(mode, "multiplicative")) list(semantic = "percent", decimals = 0L) else NULL,
    x_label      = time_label,
    y_label      = cov_label,
    plot_type    = plot_type,
    distribution = "none",
    selectable   = !is.null(row_ids),
    width        = as.integer(width),
    height       = as.integer(height)
  )
  .prophet_apply_y_breaks(chart, v_arr[idx], is_percent = identical(mode, "multiplicative"))
}

# ── 5. Cross-Validation Performance Plot (via jaspGraphsNg::jg_curve_with_bands)

.prophet_plot_performance <- function(sample_horizon, sample_values,
                                      mean_horizon, mean_values,
                                      metric_label = "MSE",
                                      unit_label = "days",
                                      is_percentage = FALSE,
                                      width = 480L, height = 320L) {
  mult <- if (isTRUE(is_percentage)) 100.0 else 1.0
  s_h  <- as.double(sample_horizon)
  s_v  <- as.double(sample_values) * mult
  m_h  <- as.double(mean_horizon)
  m_v  <- as.double(mean_values) * mult

  ok_s <- is.finite(s_h) & is.finite(s_v)
  ok_m <- is.finite(m_h) & is.finite(m_v)

  df_mean <- data.frame(
    horizon = m_h[ok_m],
    val     = m_v[ok_m],
    series  = rep("Mean", sum(ok_m)),
    stringsAsFactors = FALSE
  )
  df_pts <- if (any(ok_s)) {
    data.frame(
      horizon = s_h[ok_s],
      val     = s_v[ok_s],
      series  = rep("Cutoff error", sum(ok_s)),
      stringsAsFactors = FALSE
    )
  } else {
    NULL
  }

  all_y <- c(s_v[ok_s], m_v[ok_m])
  y_lo_raw <- if (length(all_y) > 0L) min(0.0, min(all_y)) else 0.0
  y_hi_raw <- if (length(all_y) > 0L) max(all_y) * 1.04 else 1.0
  y_brks <- pretty(c(y_lo_raw, y_hi_raw), n = 6L)

  x_title <- sprintf("Horizon (%s)", unit_label)
  all_h <- c(s_h[ok_s], m_h[ok_m])
  x_ax <- NULL
  if (length(all_h) > 0L && all(abs(all_h - round(all_h)) < 1e-6)) {
    h_lo <- as.integer(floor(min(all_h)))
    h_hi <- as.integer(ceiling(max(all_h)))
    h_span <- max(0L, h_hi - h_lo)
    x_ticks <- if (h_span <= 14L) {
      as.numeric(seq.int(h_lo, h_hi))
    } else {
      step <- max(1L, as.integer(ceiling(h_span / 8.0)))
      as.numeric(seq.int(h_lo, h_hi, by = step))
    }
    x_sc <- jaspGraphsNg::vl_scale(domain = c(as.numeric(h_lo), as.numeric(max(h_hi, h_lo + 1L))), zero = FALSE, nice = FALSE, padding = 12)
    x_ax <- jaspGraphsNg::vl_axis(title = x_title, values = as.list(x_ticks), format = ".0f")
  } else {
    x_sc <- jaspGraphsNg::vl_scale(zero = FALSE, padding = 12)
  }

  spec <- jaspGraphsNg::jg_curve_with_bands(
    df          = df_mean,
    x           = "horizon",
    y           = "val",
    group       = "series",
    points_df   = df_pts,
    x_label     = x_title,
    y_label     = if (isTRUE(is_percentage)) paste0(metric_label, " (%)") else metric_label,
    group_label = "Series",
    group_order = c("Mean", "Cutoff error"),
    x_scale     = x_sc,
    y_scale     = jaspGraphsNg::vl_scale(domain = range(y_brks), nice = FALSE),
    width       = as.integer(width),
    height      = as.integer(height),
    show_legend = TRUE
  )
  if (!is.null(spec$layer)) {
    y_ax <- jaspGraphsNg::vl_axis(values = y_brks)
    for (i in seq_along(spec$layer)) {
      if (!is.null(spec$layer[[i]]$encoding$y)) {
        spec$layer[[i]]$encoding$y$axis <- y_ax
      }
      if (!is.null(x_ax) && !is.null(spec$layer[[i]]$encoding$x)) {
        spec$layer[[i]]$encoding$x$axis <- x_ax
      }
    }
  }
  spec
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

  if (isTRUE(is_date)) {
    span_s <- if (length(cp_t) >= 2L) (max(cp_t) - min(cp_t)) else 86400.0
    date_fmt <- .prophet_uniform_date_format(span_s)
    x_enc <- jaspGraphsNg::vl_temporal(
      "ds", title = time_label,
      scale = jaspGraphsNg::vl_scale(type = "utc", padding = 16),
      axis  = jaspGraphsNg::vl_axis(format = date_fmt, tickCount = 6L)
    )
    x_tt <- jaspGraphsNg::vl_tooltip("ds:T", title = time_label, format = date_fmt)
  } else {
    x_pair <- jaspGraphsNg::jg_time_axis_encoding("ds", time_label, is_date = FALSE, time_meta = time_meta, zero = FALSE)
    x_enc <- x_pair$x
    x_enc$scale <- jaspGraphsNg::vl_scale(zero = FALSE, padding = 16)
    x_tt <- x_pair$tooltip
  }

  y_title <- "Change in growth rate (\u03B4)"
  y_lo_raw <- min(0.0, min(d_v))
  y_hi_raw <- max(0.0, max(d_v))
  y_span   <- max(y_hi_raw - y_lo_raw, 1e-6)
  y_brks   <- pretty(c(
    y_lo_raw - if (y_lo_raw < 0.0) 0.04 * y_span else 0.0,
    y_hi_raw + if (y_hi_raw > 0.0) 0.04 * y_span else 0.0
  ), n = 6L)
  y_sc <- jaspGraphsNg::vl_scale(domain = range(y_brks), nice = FALSE)
  y_ax <- jaspGraphsNg::vl_axis(values = y_brks)

  jaspGraphsNg::vl_layer(
    jaspGraphsNg::vl_chart(data.frame(z = 0.0)) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), opacity = 0.6, clip = TRUE) |>
      jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("z", title = y_title, scale = y_sc, axis = y_ax)),
    jaspGraphsNg::vl_chart(df_cp) |>
      jaspGraphsNg::vl_mark_rule(strokeWidth = 1.5, color = .PROPHET_BLUE, opacity = 0.75, clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = x_enc, y = jaspGraphsNg::vl_q("zero", title = y_title, scale = y_sc, axis = y_ax), y2 = jaspGraphsNg::vl_field("delta")),
    jaspGraphsNg::vl_chart(df_cp) |>
      jaspGraphsNg::vl_mark_circle(size = 55, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = x_enc,
        y       = jaspGraphsNg::vl_q("delta", title = y_title, scale = y_sc, axis = y_ax),
        tooltip = list(x_tt, jaspGraphsNg::vl_tooltip("delta:Q", title = y_title, format = ".5g"))
      )
  ) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── 7. Posterior Marginal Density Plot (aligned 1:1 with Python NG) ──────────

.prophet_plot_posterior <- function(draws, param_label,
                                    ci_lower, ci_upper,
                                    point_est = NULL,
                                    ci_level = 0.95,
                                    width = 480L, height = 320L) {
  kd <- .prophet_kde_safe(draws)
  max_y <- max(kd$y, na.rm = TRUE)
  if (!is.finite(max_y) || max_y <= 0.0) max_y <- 1.0
  y_bar <- 1.06 * max_y
  tick_half <- 0.035 * max_y
  y_top_glyph <- y_bar + tick_half

  if (is.null(point_est) || !is.finite(as.double(point_est)[1L])) {
    fin_d <- as.double(draws)
    fin_d <- fin_d[is.finite(fin_d)]
    point_est <- if (length(fin_d) > 0L) mean(fin_d) else 0.5 * (as.double(ci_lower) + as.double(ci_upper))
  } else {
    point_est <- as.double(point_est)[1L]
  }

  x_lo <- min(c(kd$x, ci_lower), na.rm = TRUE)
  x_hi <- max(c(kd$x, ci_upper), na.rm = TRUE)
  x_brks <- as.numeric(pretty(c(x_lo, x_hi), n = 5L))
  if (length(x_brks) < 2L) x_brks <- c(x_lo, max(x_hi, x_lo + 1e-3))
  x_dom <- c(min(x_lo, min(x_brks)), max(x_hi, max(x_brks)))
  x_sc <- jaspGraphsNg::vl_scale(domain = x_dom, zero = FALSE, nice = FALSE)
  x_ax <- jaspGraphsNg::vl_axis(title = param_label, values = I(as.list(x_brks)))

  # Guarantee y-domain headroom strictly above the capped CI bar
  y_brks <- as.numeric(pretty(c(0.0, max(y_top_glyph * 1.06, 1.15 * max_y)), n = 6L))
  y_brks <- y_brks[is.finite(y_brks) & y_brks >= -1e-12]
  if (length(y_brks) == 0L || y_brks[1L] > 1e-12) y_brks <- c(0.0, y_brks)
  if (length(y_brks) >= 2L && max(y_brks) <= y_top_glyph * 1.02) {
    y_step <- y_brks[length(y_brks)] - y_brks[length(y_brks) - 1L]
    y_brks <- c(y_brks, max(y_brks) + y_step)
  }
  y_dom_hi <- max(max(y_brks), y_top_glyph * 1.06)
  y_sc <- jaspGraphsNg::vl_scale(domain = c(0.0, y_dom_hi), zero = TRUE, nice = FALSE)
  y_ax <- jaspGraphsNg::vl_axis(title = "Density", values = I(as.list(y_brks)))

  x_enc <- jaspGraphsNg::vl_q("x", title = param_label, scale = x_sc, axis = x_ax)
  y_enc <- jaspGraphsNg::vl_q("density", title = "Density", scale = y_sc, axis = y_ax)

  df_curve <- data.frame(x = kd$x, density = kd$y, stringsAsFactors = FALSE)
  df_bar <- data.frame(lo = as.double(ci_lower)[1L], hi = as.double(ci_upper)[1L], y = y_bar, stringsAsFactors = FALSE)
  df_ticks <- data.frame(
    x    = c(as.double(ci_lower)[1L], as.double(ci_upper)[1L]),
    y_lo = c(y_bar - tick_half, y_bar - tick_half),
    y_hi = c(y_bar + tick_half, y_bar + tick_half),
    stringsAsFactors = FALSE
  )

  ci_pct <- if (ci_level <= 1.0) as.integer(round(ci_level * 100)) else as.integer(round(ci_level))

  layers <- list(
    jaspGraphsNg::vl_chart(df_curve) |>
      jaspGraphsNg::vl_mark_area(opacity = 0.22, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = x_enc, y = y_enc),
    jaspGraphsNg::vl_chart(df_curve) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, color = .PROPHET_BLUE, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = x_enc,
        y = y_enc,
        tooltip = list(
          jaspGraphsNg::vl_tooltip("x:Q", title = param_label, format = ".4g"),
          jaspGraphsNg::vl_tooltip("density:Q", title = "Density", format = ".4g")
        )
      ),
    jaspGraphsNg::vl_chart(df_bar) |>
      jaspGraphsNg::vl_mark_rule(strokeWidth = 2.0, color = .PROPHET_VERMILION, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x  = jaspGraphsNg::vl_q("lo", title = param_label, scale = x_sc, axis = x_ax),
        x2 = jaspGraphsNg::vl_field("hi"),
        y  = jaspGraphsNg::vl_q("y", title = "Density", scale = y_sc, axis = y_ax),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("lo:Q", title = sprintf("%d%% CrI Lower", ci_pct), format = ".4g"),
          jaspGraphsNg::vl_tooltip("hi:Q", title = sprintf("%d%% CrI Upper", ci_pct), format = ".4g")
        )
      ),
    jaspGraphsNg::vl_chart(df_ticks) |>
      jaspGraphsNg::vl_mark_rule(strokeWidth = 2.0, color = .PROPHET_VERMILION, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x  = x_enc,
        y  = jaspGraphsNg::vl_q("y_lo", title = "Density", scale = y_sc, axis = y_ax),
        y2 = jaspGraphsNg::vl_field("y_hi")
      )
  )

  if (is.finite(point_est)) {
    df_pt <- data.frame(x = point_est, y = y_bar, stringsAsFactors = FALSE)
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df_pt) |>
      jaspGraphsNg::vl_mark_point(filled = TRUE, size = 64L, color = .PROPHET_VERMILION, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = x_enc,
        y = jaspGraphsNg::vl_q("y", title = "Density", scale = y_sc, axis = y_ax),
        tooltip = list(jaspGraphsNg::vl_tooltip("x:Q", title = "Posterior Mean", format = ".4g"))
      )
  }

  jaspGraphsNg::vl_layer(layers) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}
