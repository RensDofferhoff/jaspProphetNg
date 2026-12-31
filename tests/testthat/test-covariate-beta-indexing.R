# Regression tests for exact covariate beta column indexing in MAP and MCMC modes
# when built-in seasonalities, custom seasonalities, holidays, and/or D11 encoded
# covariate names are present.

.cov_reg_row <- function(tbl, cov_label) {
  for (r in unclass(tbl$rows)) {
    if (identical(as.character(r$covariate), as.character(cov_label))) return(r)
  }
  NULL
}

.cov_fixture_path <- function(fname) {
  p <- testthat::test_path("fixtures", fname)
  if (!file.exists(p)) {
    p <- file.path("r", "modules", "jaspProphetNg", "tests", "testthat", "fixtures", fname)
  }
  p
}

testthat::test_that("Regression: MAP covariate beta indexing matches raw prophet with custom seasonalities (additive & multiplicative)", {
  set.seed(2025)
  n <- 84L
  t_seq <- seq_len(n)
  ds <- seq.Date(as.Date("2024-01-01"), by = "day", length.out = n)
  x_promo <- stats::rnorm(n, mean = 0, sd = 1)
  x_price <- stats::rnorm(n, mean = 0, sd = 1)
  train_ind <- as.integer(t_seq <= 74L)

  # Strong multiplicative x_price effect + additive x_promo effect + Weekly & Biweekly seasonalities
  trend <- 100 + 0.35 * t_seq
  seas_w <- 4.0 * sin(2 * pi * t_seq / 7) + 2.0 * cos(2 * pi * t_seq / 7)
  seas_bw <- 0.06 * sin(2 * pi * t_seq / 14) - 0.03 * cos(2 * pi * t_seq / 14)
  y_cov <- trend * (1 + seas_bw + 0.12 * x_price) + seas_w + 5.0 * x_promo + stats::rnorm(n, 0, 0.5)

  df <- data.frame(
    date      = format(ds, "%Y-%m-%d"),
    y_cov     = y_cov,
    x_promo   = x_promo,
    x_price   = x_price,
    train_ind = train_ind,
    stringsAsFactors = FALSE
  )

  # Direct raw prophet reference
  idx <- as.logical(train_ind)
  d_ref <- data.frame(
    ds      = as.POSIXct(df$date, tz = "GMT"),
    y       = df$y_cov,
    x_promo = df$x_promo,
    x_price = df$x_price
  )[idx, ]

  ref_fit <- jaspNg::jasp_with_seed(103L, {
    m <- prophet::prophet(
      growth                  = "linear",
      n.changepoints          = 5L,
      changepoint.range       = 0.8,
      changepoint.prior.scale = 0.05,
      yearly.seasonality      = FALSE,
      weekly.seasonality      = FALSE,
      daily.seasonality       = FALSE,
      mcmc.samples            = 0L,
      interval.width          = 0.80,
      uncertainty.samples     = 0L,
      fit                     = FALSE
    )
    m <- prophet::add_regressor(m, "x_promo", prior.scale = 5.0, standardize = TRUE,  mode = "additive")
    m <- prophet::add_regressor(m, "x_price", prior.scale = 2.5, standardize = FALSE, mode = "multiplicative")
    m <- prophet::add_seasonality(m, "Weekly",   period = 7,  fourier.order = 3L, prior.scale = 10.0, mode = "additive")
    m <- prophet::add_seasonality(m, "Biweekly", period = 14, fourier.order = 4L, prior.scale = 5.0,  mode = "multiplicative")
    suppressMessages(prophet::fit.prophet(m, d_ref, refresh = 0L))
  })

  ref_sf <- colnames(prophet:::make_all_seasonality_features(ref_fit, ref_fit$history)$seasonal.features)
  ref_rc <- prophet::regressor_coefficients(ref_fit)
  j_promo <- match("x_promo", ref_sf)
  j_price <- match("x_price", ref_sf)
  testthat::expect_identical(j_promo, 15L) # 6 (Weekly) + 8 (Biweekly) + 1
  testthat::expect_identical(j_price, 16L)

  res <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent               = "y_cov",
      time                    = "date",
      covariates              = c("x_promo", "x_price"),
      historyIndicator        = "train_ind",
      growth                  = "linear",
      estimation              = "map",
      maxChangepoints         = 5L,
      changepointRange        = 0.8,
      changepointPriorScale   = 0.05,
      assignedCovariates      = list(
        list(variable = "x_promo", priorSigma = 5.0, standardize = TRUE,  mode = "additive"),
        list(variable = "x_price", priorSigma = 2.5, standardize = FALSE, mode = "multiplicative")
      ),
      seasonalities           = list(
        list(name = "Weekly",   period = 7,  unit = "days", priorSigma = 10.0, fourierOrder = 3L, mode = "additive"),
        list(name = "Biweekly", period = 14, unit = "days", priorSigma = 5.0,  fourierOrder = 4L, mode = "multiplicative")
      ),
      setSeed                 = TRUE,
      seed                    = 103L
    )
  )

  cov_tbl <- res$table("covariate_summary")
  r_promo <- .cov_reg_row(cov_tbl, "x_promo")
  r_price <- .cov_reg_row(cov_tbl, "x_price")
  testthat::expect_false(is.null(r_promo))
  testthat::expect_false(is.null(r_price))

  expected_promo <- as.double(ref_fit$params$beta[1L, j_promo])
  expected_price <- as.double(ref_fit$params$beta[1L, j_price])

  testthat::expect_equal(r_promo$beta, expected_promo, tolerance = 1e-10)
  testthat::expect_equal(r_price$beta, expected_price, tolerance = 1e-10)
  testthat::expect_equal(r_promo$beta, as.double(ref_rc$coef[ref_rc$regressor == "x_promo"]), tolerance = 1e-10)
  testthat::expect_equal(r_price$beta, as.double(ref_rc$coef[ref_rc$regressor == "x_price"]), tolerance = 1e-10)

  # Confirm recovered multiplicative x_price effect is ~0.12 (not a Fourier coefficient!)
  testthat::expect_equal(r_price$beta, 0.12, tolerance = 0.02)
  testthat::expect_gt(abs(r_price$beta - as.double(ref_fit$params$beta[1L, 3L])), 0.05)
})

testthat::test_that("Regression: Classic oracle visits_add_cov_map recovers exact covariate betas after Weekly Fourier terms", {
  wv <- utils::read.csv(.cov_fixture_path("jasp_webpage_visits.csv"), stringsAsFactors = FALSE)
  wv$train_flag <- as.integer(seq_len(nrow(wv)) <= 250L)
  oracle <- jsonlite::fromJSON(.cov_fixture_path("classic_prophet_oracle.json"), simplifyVector = FALSE)
  orc <- oracle[["visits_add_cov_map"]]

  res <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = wv,
    options = list(
      dependent         = "visits",
      time              = "date",
      historyIndicator  = "train_flag",
      covariates        = c("actions", "release"),
      assignedCovariates = list(
        list(variable = "actions", priorSigma = 10.0, standardize = TRUE,  mode = "additive"),
        list(variable = "release", priorSigma = 5.0,  standardize = FALSE, mode = "multiplicative")
      ),
      seasonalities     = list(
        list(name = "Weekly", period = 7, unit = "days", priorSigma = 10.0, fourierOrder = 3L, mode = "additive")
      ),
      growth            = "linear",
      estimation        = "map",
      maxChangepoints   = 2L,
      changepointRange  = 0.8,
      changepointPriorScale = 0.05,
      setSeed           = TRUE,
      seed              = 1L
    )
  )

  cov_tbl <- res$table("covariate_summary")
  r_act <- .cov_reg_row(cov_tbl, "actions")
  r_rel <- .cov_reg_row(cov_tbl, "release")
  orc_beta <- as.double(unlist(orc$beta))
  # 6 Weekly Fourier columns (1..6), followed by actions (7) and release (8)
  testthat::expect_equal(r_act$beta, orc_beta[7L], tolerance = 1e-3)
  testthat::expect_equal(r_rel$beta, orc_beta[8L], tolerance = 1e-3)
})

testthat::test_that("Regression: D11 encoded non-alpha covariate names + custom seasonality recover exact beta", {
  set.seed(303)
  n <- 60L
  t_seq <- seq_len(n)
  ds <- seq.Date(as.Date("2024-03-01"), by = "day", length.out = n)
  promo <- stats::rnorm(n)
  price <- stats::rnorm(n)
  y <- 80 + 0.2 * t_seq + 3.5 * sin(2 * pi * t_seq / 7) + 4.0 * promo + 0.15 * 80 * price + stats::rnorm(n, 0, 0.4)

  df_d11 <- data.frame(
    `Date (UTC)`      = format(ds, "%Y-%m-%d"),
    `Sales (€/wk)`    = y,
    `Promo Spend ($)` = promo,
    `Price Index [%]` = price,
    check.names       = FALSE,
    stringsAsFactors  = FALSE
  )

  enc_dir <- tempfile("prophet-beta-d11-")
  on.exit(unlink(enc_dir, recursive = TRUE, force = TRUE), add = TRUE)
  enc <- jaspNg::jasp_make_encoded_dataset(df_d11, dest_dir = enc_dir, dataset_id = "prophet-beta-d11-ds")
  d2t <- enc$display_to_token

  d_ref <- data.frame(ds = as.POSIXct(df_d11[["Date (UTC)"]], tz = "GMT"), y = y, c1 = promo, c2 = price)
  ref_fit <- jaspNg::jasp_with_seed(105L, {
    m <- prophet::prophet(
      yearly.seasonality = FALSE, weekly.seasonality = FALSE, daily.seasonality = FALSE,
      n.changepoints = 4L, mcmc.samples = 0L, fit = FALSE
    )
    m <- prophet::add_regressor(m, "c1", prior.scale = 10.0, standardize = TRUE,  mode = "additive")
    m <- prophet::add_regressor(m, "c2", prior.scale = 5.0,  standardize = FALSE, mode = "multiplicative")
    m <- prophet::add_seasonality(m, "Weekly", period = 7, fourier.order = 3L, prior.scale = 10.0, mode = "multiplicative")
    suppressMessages(prophet::fit.prophet(m, d_ref, refresh = 0L))
  })
  ref_sf <- colnames(prophet:::make_all_seasonality_features(ref_fit, ref_fit$history)$seasonal.features)

  res <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = enc$dataset,
    options = list(
      dependent       = list(types = list("scale"),   value = unname(d2t[["Sales (€/wk)"]])),
      time            = list(types = list("nominal"), value = unname(d2t[["Date (UTC)"]])),
      covariates      = list(types = list("scale", "scale"),
                             value = list(unname(d2t[["Promo Spend ($)"]]), unname(d2t[["Price Index [%]"]]))),
      assignedCovariates = list(
        list(value = unname(d2t[["Promo Spend ($)"]]), priorSigma = 10.0, standardize = TRUE,  mode = "additive"),
        list(value = unname(d2t[["Price Index [%]"]]), priorSigma = 5.0,  standardize = FALSE, mode = "multiplicative")
      ),
      seasonalities   = list(
        list(name = "Weekly", period = 7, unit = "days", priorSigma = 10.0, fourierOrder = 3L, mode = "multiplicative")
      ),
      estimation      = "map",
      maxChangepoints = 4L,
      setSeed         = TRUE,
      seed            = 105L
    )
  )

  jaspNg::expect_no_leaked_tokens(res$document, check_ids = TRUE)
  cov_tbl <- res$table("covariate_summary")
  r1 <- .cov_reg_row(cov_tbl, "Promo Spend ($)")
  r2 <- .cov_reg_row(cov_tbl, "Price Index [%]")
  testthat::expect_equal(r1$beta, as.double(ref_fit$params$beta[1L, match("c1", ref_sf)]), tolerance = 1e-10)
  testthat::expect_equal(r2$beta, as.double(ref_fit$params$beta[1L, match("c2", ref_sf)]), tolerance = 1e-10)
})

testthat::test_that("Regression: MCMC covariate posterior summary indexes exact Stan beta[j] after seasonality Fourier columns", {
  set.seed(404)
  n <- 50L
  t_seq <- seq_len(n)
  ds <- seq.Date(as.Date("2024-01-01"), by = "day", length.out = n)
  x_a <- stats::rnorm(n)
  x_m <- stats::rnorm(n)
  y <- 60 + 0.1 * t_seq + 3.0 * sin(2 * pi * t_seq / 7) + 4.5 * x_a + 0.15 * 60 * x_m + stats::rnorm(n, 0, 0.5)

  df <- data.frame(
    date = format(ds, "%Y-%m-%d"),
    y    = y,
    x_a  = x_a,
    x_m  = x_m,
    stringsAsFactors = FALSE
  )
  d_ref <- data.frame(ds = as.POSIXct(df$date, tz = "GMT"), y = y, x_a = x_a, x_m = x_m)

  old_cores <- getOption("mc.cores")
  options(mc.cores = 1L)
  on.exit(options(mc.cores = old_cores), add = TRUE)

  ref_mcmc <- jaspNg::jasp_with_seed(17L, {
    m <- prophet::prophet(
      n.changepoints = 2L,
      yearly.seasonality = FALSE, weekly.seasonality = FALSE, daily.seasonality = FALSE,
      mcmc.samples = 60L, fit = FALSE
    )
    m <- prophet::add_regressor(m, "x_a", prior.scale = 5.0, standardize = TRUE,  mode = "additive")
    m <- prophet::add_regressor(m, "x_m", prior.scale = 5.0, standardize = FALSE, mode = "multiplicative")
    m <- prophet::add_seasonality(m, "Weekly", period = 7, fourier.order = 3L, prior.scale = 10.0, mode = "additive")
    suppressWarnings(suppressMessages(
      prophet::fit.prophet(m, d_ref, cores = 1L, refresh = 0L, show_messages = FALSE)
    ))
  })

  ref_sf <- colnames(prophet:::make_all_seasonality_features(ref_mcmc, ref_mcmc$history)$seasonal.features)
  j_a <- match("x_a", ref_sf)
  j_m <- match("x_m", ref_sf)
  testthat::expect_identical(j_a, 7L) # 6 Weekly Fourier cols + 1
  testthat::expect_identical(j_m, 8L)

  ref_draws <- rstan::extract(ref_mcmc$stan.fit, pars = c("k", "m", "sigma_obs", "delta", "beta"),
                              permuted = FALSE, inc_warmup = FALSE)
  ref_mon <- suppressWarnings(as.data.frame(
    rstan::monitor(ref_draws, warmup = 0L, probs = c(0.05, 0.95), print = FALSE)
  ))

  res_mcmc <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent         = "y",
      time              = "date",
      covariates        = c("x_a", "x_m"),
      assignedCovariates = list(
        list(variable = "x_a", priorSigma = 5.0, standardize = TRUE,  mode = "additive"),
        list(variable = "x_m", priorSigma = 5.0, standardize = FALSE, mode = "multiplicative")
      ),
      seasonalities     = list(
        list(name = "Weekly", period = 7, unit = "days", priorSigma = 10.0, fourierOrder = 3L, mode = "additive")
      ),
      estimation        = "mcmc",
      mcmcSamples       = 60L,
      maxChangepoints   = 2L,
      ciLevel           = 90,
      setSeed           = TRUE,
      seed              = 17L
    )
  )

  cov_tbl <- res_mcmc$table("covariate_summary")
  r_a <- .cov_reg_row(cov_tbl, "x_a")
  r_m <- .cov_reg_row(cov_tbl, "x_m")

  key_a <- sprintf("beta[%d]", j_a)
  key_m <- sprintf("beta[%d]", j_m)

  testthat::expect_equal(r_a$mean,     as.double(ref_mon[key_a, "mean"]),  tolerance = 1e-10)
  testthat::expect_equal(r_a$sd,       as.double(ref_mon[key_a, "sd"]),    tolerance = 1e-10)
  testthat::expect_equal(r_a$lowerCri, as.double(ref_mon[key_a, "5%"]),    tolerance = 1e-10)
  testthat::expect_equal(r_a$upperCri, as.double(ref_mon[key_a, "95%"]),   tolerance = 1e-10)
  testthat::expect_equal(r_a$rhat,     as.double(ref_mon[key_a, "Rhat"]),  tolerance = 1e-10)
  testthat::expect_equal(r_a$mean,     mean(ref_mcmc$params$beta[, j_a]),  tolerance = 1e-10)

  testthat::expect_equal(r_m$mean,     as.double(ref_mon[key_m, "mean"]),  tolerance = 1e-10)
  testthat::expect_equal(r_m$sd,       as.double(ref_mon[key_m, "sd"]),    tolerance = 1e-10)
  testthat::expect_equal(r_m$lowerCri, as.double(ref_mon[key_m, "5%"]),    tolerance = 1e-10)
  testthat::expect_equal(r_m$upperCri, as.double(ref_mon[key_m, "95%"]),   tolerance = 1e-10)
  testthat::expect_equal(r_m$rhat,     as.double(ref_mon[key_m, "Rhat"]),  tolerance = 1e-10)
  testthat::expect_equal(r_m$mean,     mean(ref_mcmc$params$beta[, j_m]),  tolerance = 1e-10)
})

testthat::test_that("Regression: .prophet_beta_names() matches make_all_seasonality_features() across built-in, custom, holidays, and zeros", {
  set.seed(505)
  n <- 90L
  ds <- seq(as.POSIXct("2023-01-01", tz = "GMT"), by = "day", length.out = n)
  df <- data.frame(ds = ds, y = 20 + stats::rnorm(n), cov1 = stats::rnorm(n), cov2 = stats::rnorm(n))
  hol <- data.frame(holiday = "launch", ds = as.Date("2023-01-20"), lower_window = -1, upper_window = 1)

  # 1. Zeros (no seasonalities, no holidays, no regressors)
  m0 <- prophet::prophet(yearly.seasonality = FALSE, weekly.seasonality = FALSE, daily.seasonality = FALSE, fit = FALSE)
  f0 <- suppressMessages(prophet::fit.prophet(m0, df, refresh = 0L))
  testthat::expect_identical(
    jaspProphetNg:::.prophet_beta_names(f0),
    colnames(prophet:::make_all_seasonality_features(f0, f0$history)$seasonal.features)
  )

  # 2. Built-in weekly + custom multiplicative + additive/multiplicative regressors
  m1 <- prophet::prophet(yearly.seasonality = FALSE, weekly.seasonality = TRUE, daily.seasonality = FALSE, fit = FALSE)
  m1 <- prophet::add_seasonality(m1, "Biweekly", period = 14, fourier.order = 4L, mode = "multiplicative")
  m1 <- prophet::add_regressor(m1, "cov1", mode = "additive")
  m1 <- prophet::add_regressor(m1, "cov2", mode = "multiplicative")
  f1 <- suppressMessages(prophet::fit.prophet(m1, df, refresh = 0L))
  testthat::expect_identical(
    jaspProphetNg:::.prophet_beta_names(f1),
    colnames(prophet:::make_all_seasonality_features(f1, f1$history)$seasonal.features)
  )

  # 3. Built-in + custom + holidays + regressors (exact length & regressor indices)
  m2 <- prophet::prophet(yearly.seasonality = 2L, weekly.seasonality = TRUE, daily.seasonality = FALSE,
                         holidays = hol, fit = FALSE)
  m2 <- prophet::add_seasonality(m2, "CustomA", period = 10, fourier.order = 2L, mode = "additive")
  m2 <- prophet::add_regressor(m2, "cov2", mode = "multiplicative")
  m2 <- prophet::add_regressor(m2, "cov1", mode = "additive")
  f2 <- suppressMessages(prophet::fit.prophet(m2, df, refresh = 0L))
  bn2 <- jaspProphetNg:::.prophet_beta_names(f2)
  sf2 <- colnames(prophet:::make_all_seasonality_features(f2, f2$history)$seasonal.features)
  testthat::expect_identical(length(bn2), length(sf2))
  testthat::expect_identical(match("cov2", bn2), match("cov2", sf2))
  testthat::expect_identical(match("cov1", bn2), match("cov1", sf2))
})
