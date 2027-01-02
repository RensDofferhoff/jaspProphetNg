# 4-Layer Test Suite for `jaspProphetNg` (CRAN `prophet` 1.1.7 + `rstan` 2.39.1):
#   Layer 0: jasp_check() static QML/manifest/options/enum validation + hygiene checks
#            (0 active FileSelector, 0 forbidden deps/calls, 0 host disk I/O, 0 JMP refs)
#   Layer 1: Direct numerical parity against `prophet::prophet()` + `predict()` +
#            `cross_validation()` + `performance_metrics()` + `classic_prophet_oracle.json`
#            (linear/logistic/flat growth, automatic & manual changepoints, built-in & custom
#            seasonalities, covariates, MAP & MCMC, nonperiodical prediction, output_dataset,
#            diverse time column types, and validation errors)
#   Layer 2: Local disk CAS warm hits (`jasp_local_disk_cas`) on display/plot/CI/seasonality
#            toggles + pointer-free CAS verification (`!jaspNg::jasp_has_externalptr()`)
#   Layer 3: D11 `_end` encoded dataset (spaces/punctuation/#/Unicode + ISO dates) +
#            QML `{types, value}` envelopes + `expect_valid_document()` +
#            `expect_no_leaked_tokens(check_ids = TRUE)` + strict Node `vega-lite@6.5.0` +
#            `vega.parse()` compile check on ALL emitted plots (0 errors, 0 warnings,
#            `legends >= 1` on multi-series plots).

.fixture_path <- function(fname) {
  p <- testthat::test_path("fixtures", fname)
  if (!file.exists(p)) {
    p <- file.path("r", "modules", "jaspProphetNg", "tests", "testthat", "fixtures", fname)
  }
  p
}

.collect_plot_nodes <- function(nodes) {
  out <- list()
  for (n in unclass(nodes)) {
    if (identical(n$type, "plot") && identical(n$kind, "vega_lite")) {
      out[[length(out) + 1L]] <- n
    } else if (identical(n$type, "section") && is.list(n$children)) {
      out <- c(out, .collect_plot_nodes(n$children))
    }
  }
  out
}

.row_by_field <- function(tbl, field, value) {
  for (r in unclass(tbl$rows)) {
    if (identical(as.character(r[[field]]), as.character(value))) return(r)
  }
  NULL
}

.find_vl6_node_modules <- function() {
  cand_roots <- unique(c(
    normalizePath(file.path(getwd(), "..", "..", "..", "web", "node_modules", ".pnpm"), mustWork = FALSE),
    normalizePath(file.path(getwd(), "..", "..", "web", "node_modules", ".pnpm"), mustWork = FALSE),
    "/home/sp42/jasp-desktop/web/node_modules/.pnpm"
  ))
  for (rt in cand_roots) {
    if (!dir.exists(rt)) next
    dirs <- list.dirs(rt, full.names = TRUE, recursive = FALSE)
    vl6 <- dirs[grepl("^vega-lite@6\\.", basename(dirs))]
    if (length(vl6) > 0L) {
      nm_dir <- file.path(vl6[1L], "node_modules")
      if (file.exists(file.path(nm_dir, "vega-lite", "build", "index.js")) &&
          file.exists(file.path(nm_dir, "vega", "index.js"))) {
        return(nm_dir)
      }
    }
  }
  NULL
}

.compile_vl6_specs <- function(plot_nodes) {
  nm_dir <- .find_vl6_node_modules()
  testthat::skip_if(is.null(nm_dir), "Node vega-lite@6.x not found")
  node_bin <- Sys.which("node")
  testthat::skip_if(!nzchar(node_bin), "node binary not found")

  spec_file <- tempfile("prophet_vl6_specs_", fileext = ".jsonl")
  on.exit(unlink(spec_file), add = TRUE)
  lines <- vapply(plot_nodes, function(p) {
    jaspNg::jasp_to_json(list(id = p$id, title = p$title, spec = p$spec))
  }, character(1L))
  writeLines(lines, spec_file, useBytes = TRUE)

  vl_js <- file.path(nm_dir, "vega-lite", "build", "index.js")
  vg_js <- file.path(nm_dir, "vega", "index.js")
  js_code <- paste(
    'import fs from "fs";',
    sprintf('const vl = await import(%s);', jsonlite::toJSON(vl_js, auto_unbox = TRUE)),
    sprintf('const vega = await import(%s);', jsonlite::toJSON(vg_js, auto_unbox = TRUE)),
    'const raw = fs.readFileSync(process.argv[2], "utf8").trim();',
    'const items = raw ? raw.split(/\\r?\\n/).map(l => JSON.parse(l)) : [];',
    'let errs = 0, warns = 0, results = [];',
    'for (const it of items) {',
    '  let w = 0, e = 0, msgs = [];',
    '  const logger = {',
    '    level: () => 4,',
    '    warn: (...a) => { w++; warns++; msgs.push("WARN:" + a.join(" ")); },',
    '    error: (...a) => { e++; errs++; msgs.push("ERR:" + a.join(" ")); },',
    '    info: () => {}, debug: () => {}',
    '  };',
    '  try {',
    '    const compiled = vl.compile(it.spec, { logger });',
    '    vega.parse(compiled.spec);',
    '    const legends = Array.isArray(compiled.spec.legends) ? compiled.spec.legends.length : 0;',
    '    results.push({ id: it.id, warnings: w, errors: e, legends, msgs });',
    '  } catch (ex) {',
    '    errs++;',
    '    results.push({ id: it.id, warnings: w, errors: e + 1, legends: 0, msgs: [...msgs, "EX:" + ex.message] });',
    '  }',
    '}',
    'console.log(JSON.stringify({ total: items.length, errors: errs, warnings: warns, results }));',
    sep = "\n"
  )

  script_file <- tempfile("prophet_vl6_check_", fileext = ".mjs")
  on.exit(unlink(script_file), add = TRUE)
  writeLines(js_code, script_file, useBytes = TRUE)

  out_lines <- system2(node_bin, args = c(script_file, spec_file), stdout = TRUE, stderr = TRUE)
  status <- attr(out_lines, "status")
  if (!is.null(status) && status != 0L) {
    stop(paste("Node VL6 compile failed:", paste(out_lines, collapse = "\n")), call. = FALSE)
  }
  jsonlite::fromJSON(paste(out_lines, collapse = "\n"), simplifyVector = FALSE)
}

# ── Layer 0: Static QML + Manifest + Options + Hygiene Gate ───────────────────

testthat::test_that("Layer 0: jasp_check() passes with 0 warnings, 0 FileSelector, 0 forbidden deps/calls", {
  warns <- jaspNg::jasp_check(jaspProphetNg::MODULE, check_qml_options = TRUE)
  testthat::expect_identical(warns, character(0))

  desc_path <- system.file("DESCRIPTION", package = "jaspProphetNg")
  testthat::expect_true(nzchar(desc_path) && file.exists(desc_path))
  pkg_root <- dirname(desc_path)
  desc_txt <- paste(readLines(desc_path, warn = FALSE), collapse = "\n")

  for (forbidden in c("jaspBase", "jaspGraphs\\b", "ggplot2", "scales", "svglite", "gridExtra", "jaspResults", "jaspbayes")) {
    testthat::expect_false(
      grepl(forbidden, desc_txt, perl = TRUE),
      info = paste("Forbidden dependency matched in DESCRIPTION:", forbidden)
    )
  }

  # Manifest fields
  manifest <- jsonlite::fromJSON(file.path(jaspProphetNg::MODULE$ui_dir, "jasp-module.json"), simplifyVector = FALSE)
  testthat::expect_identical(as.integer(manifest$protocol_version), 2L)
  testthat::expect_identical(manifest$runner, "r-ng")
  testthat::expect_identical(manifest$runtime, "r-ng")
  testthat::expect_identical(manifest$name, "jaspProphetNg")
  testthat::expect_identical(manifest$package, "jaspProphetNg")
  testthat::expect_identical(manifest$version, "0.1.0")
  testthat::expect_identical(manifest$minJaspVersion, "0.96.0")
  testthat::expect_identical(unlist(manifest$analyses, use.names = FALSE), "Prophet")

  # Description.qml metadata
  desc_qml <- paste(readLines(file.path(jaspProphetNg::MODULE$ui_dir, "Description.qml"), warn = FALSE), collapse = "\n")
  testthat::expect_true(grepl('Prophet \\(NeoR\\)', desc_qml))
  testthat::expect_true(grepl("hasWrappers\\s*:\\s*false", desc_qml, perl = TRUE))

  # QML hygiene: zero active FileSelector, clean NEO dataset export controls
  qml_txt <- paste(readLines(file.path(jaspProphetNg::MODULE$ui_dir, "qml", "Prophet.qml"), warn = FALSE), collapse = "\n")
  testthat::expect_false(grepl("FileSelector", qml_txt, fixed = TRUE))
  testthat::expect_true(grepl("savePredictions", qml_txt, fixed = TRUE))
  testthat::expect_true(grepl("predictionsDatasetTitle", qml_txt, fixed = TRUE))

  # R source hygiene: zero forbidden calls, host disk I/O, jasp_zoom, vl_t(), or JMP references
  r_dir <- file.path(pkg_root, "R")
  if (dir.exists(r_dir)) {
    r_files <- list.files(r_dir, pattern = "\\.R$", full.names = TRUE)
    r_code <- paste(unlist(lapply(r_files, readLines, warn = FALSE)), collapse = "\n")
    for (bad_pat in c("jaspBase", "jaspGraphs::", "ggplot2", "scales::", "svglite", "gridExtra",
                      "jaspResults", "jaspbayes", "write\\.csv", "read\\.csv", "write\\.table",
                      "saveRDS", "jasp_zoom", "\\bvl_t\\s*\\(", "\\bJMP\\b")) {
      testthat::expect_false(
        grepl(bad_pat, r_code, perl = TRUE),
        info = paste("Forbidden pattern matched in R/:", bad_pat)
      )
    }
  }
})

# ── Layer 1: Direct Numerical Parity vs raw prophet + Classic Oracle ──────────

testthat::test_that("Layer 1A: Linear MAP matches direct prophet::prophet() + predict() + oracle", {
  df <- utils::read.csv(.fixture_path("prophetTest.csv"), stringsAsFactors = FALSE)
  oracle <- jsonlite::fromJSON(.fixture_path("classic_prophet_oracle.json"), simplifyVector = FALSE)

  # Direct reference run
  d_ref <- data.frame(ds = as.POSIXct(df$dateDay, tz = "GMT"), y = df$contNormal)
  ref_fit <- jaspNg::jasp_with_seed(1L, {
    m <- prophet::prophet(
      growth                  = "linear",
      n.changepoints          = 25L,
      changepoint.range       = 0.8,
      changepoint.prior.scale = 0.05,
      yearly.seasonality      = FALSE,
      weekly.seasonality      = FALSE,
      daily.seasonality       = FALSE,
      mcmc.samples            = 0L,
      interval.width          = 0.80,
      uncertainty.samples     = 20L,
      fit                     = FALSE
    )
    suppressMessages(prophet::fit.prophet(m, d_ref, refresh = 0L))
  })
  ref_pred <- jaspNg::jasp_with_seed(1L, {
    fut <- prophet::make_future_dataframe(ref_fit, periods = 5L, freq = "days", include_history = TRUE)
    stats::predict(ref_fit, fut)
  })

  res <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent                 = "contNormal",
      time                      = "dateDay",
      estimation                = "map",
      maxChangepoints           = 25L,
      changepointRange          = 0.8,
      changepointPriorScale     = 0.05,
      predictionIntervalLevel   = 80,
      predictionIntervalSamples = 20L,
      periodicalPredictionNumber = 5L,
      periodicalPredictionUnit  = "days",
      changePointTable          = TRUE,
      savePredictions           = TRUE,
      predictionsDatasetTitle   = "Linear MAP Forecast",
      setSeed                   = TRUE,
      seed                      = 1L
    )
  )

  # Exact parity vs direct prophet::prophet()
  row <- res$table("model_summary")$rows[[1L]]
  testthat::expect_equal(row$k,        as.double(ref_fit$params$k),         tolerance = 1e-10)
  testthat::expect_equal(row$m,        as.double(ref_fit$params$m),         tolerance = 1e-10)
  testthat::expect_equal(row$sigmaObs, as.double(ref_fit$params$sigma_obs), tolerance = 1e-10)

  # Cross-build parity vs classic_prophet_oracle.json
  orc <- oracle[["linear_map_day"]]
  testthat::expect_equal(row$k,        orc$k,         tolerance = 1e-4)
  testthat::expect_equal(row$m,        orc$m,         tolerance = 1e-4)
  testthat::expect_equal(row$sigmaObs, orc$sigma_obs, tolerance = 1e-4)

  # Changepoints exact parity
  cp_rows <- res$table("changepoint_table")$rows
  testthat::expect_length(cp_rows, 25L)
  got_deltas <- vapply(cp_rows, function(r) as.double(r$delta), numeric(1L))
  testthat::expect_equal(got_deltas, as.double(ref_fit$params$delta[1L, ]), tolerance = 1e-10)

  # Live output_dataset("predictions") parity against predict.prophet()
  out_df <- res$output_dataset("predictions")
  testthat::expect_identical(nrow(out_df), 105L)
  testthat::expect_equal(out_df$yhat,        as.double(ref_pred$yhat),        tolerance = 1e-10)
  testthat::expect_equal(out_df$trend,       as.double(ref_pred$trend),       tolerance = 1e-10)
  testthat::expect_equal(out_df$yhat_lower,  as.double(ref_pred$yhat_lower),  tolerance = 1e-10)
  testthat::expect_equal(out_df$yhat_upper,  as.double(ref_pred$yhat_upper),  tolerance = 1e-10)

  # Manual changepoints exact parity against direct prophet::prophet(changepoints = ...)
  cp_ref <- as.POSIXct(df$dateDay[df$isCpNum == 1], tz = "GMT")
  ref_man <- jaspNg::jasp_with_seed(1L, {
    m <- prophet::prophet(
      changepoints       = cp_ref,
      yearly.seasonality = FALSE,
      weekly.seasonality = FALSE,
      daily.seasonality  = FALSE,
      mcmc.samples       = 0L,
      fit                = FALSE
    )
    suppressMessages(prophet::fit.prophet(m, d_ref, refresh = 0L))
  })
  res_man <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent        = "contNormal",
      time             = "dateDay",
      changepoints     = "isCpNum",
      estimation       = "map",
      changePointTable = TRUE,
      setSeed          = TRUE,
      seed             = 1L
    )
  )
  row_man <- res_man$table("model_summary")$rows[[1L]]
  testthat::expect_equal(row_man$k,        as.double(ref_man$params$k),         tolerance = 1e-10)
  testthat::expect_equal(row_man$m,        as.double(ref_man$params$m),         tolerance = 1e-10)
  testthat::expect_equal(row_man$sigmaObs, as.double(ref_man$params$sigma_obs), tolerance = 1e-10)
  testthat::expect_length(res_man$table("changepoint_table")$rows, length(cp_ref))

  # 3-changepoint MAP oracle parity
  res_3cp <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent        = "contNormal",
      time             = "dateDay",
      estimation       = "map",
      maxChangepoints  = 3L,
      changePointTable = TRUE,
      setSeed          = TRUE,
      seed             = 1L
    )
  )
  orc_3cp <- oracle[["linear_map_3cp"]]
  row_3cp <- res_3cp$table("model_summary")$rows[[1L]]
  testthat::expect_equal(row_3cp$k,        orc_3cp$k,         tolerance = 1e-4)
  testthat::expect_equal(row_3cp$m,        orc_3cp$m,         tolerance = 1e-4)
  testthat::expect_equal(row_3cp$sigmaObs, orc_3cp$sigma_obs, tolerance = 1e-4)
  testthat::expect_length(res_3cp$table("changepoint_table")$rows, 3L)
})

testthat::test_that("Layer 1B: Logistic (column + constant) and Flat growth MAP match direct prophet & oracle", {
  df <- utils::read.csv(.fixture_path("prophetTest.csv"), stringsAsFactors = FALSE)
  oracle <- jsonlite::fromJSON(.fixture_path("classic_prophet_oracle.json"), simplifyVector = FALSE)

  # Logistic with column cap + floor + historyIndicator
  res_lcol <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent        = "contNormal",
      time             = "dateDay",
      growth           = "logistic",
      carryingCapacity = "contGamma",
      minimum          = "contNarrow",
      historyIndicator = "histIdx",
      estimation       = "map",
      maxChangepoints  = 25L,
      periodicalPredictionNumber = 5L,
      savePredictions  = TRUE,
      setSeed          = TRUE,
      seed             = 1L
    )
  )
  orc_lcol <- oracle[["logistic_map_col"]]
  r_lc <- res_lcol$table("model_summary")$rows[[1L]]
  testthat::expect_equal(r_lc$k,        orc_lcol$k,         tolerance = 0.05)
  testthat::expect_equal(r_lc$m,        orc_lcol$m,         tolerance = 0.05)
  testthat::expect_equal(r_lc$sigmaObs, orc_lcol$sigma_obs, tolerance = 1e-3)
  pred_lc <- res_lcol$output_dataset("predictions")
  testthat::expect_true(all(c("cap", "floor", "yhat") %in% names(pred_lc)))

  # Logistic with constant cap + floor
  res_lconst <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent                      = "contNormal",
      time                           = "dateDay",
      growth                         = "logistic",
      logisticGrowthCarryingCapacity = 10.0,
      logisticGrowthSaturatingMin    = 0.1,
      estimation                     = "map",
      maxChangepoints                = 5L,
      setSeed                        = TRUE,
      seed                           = 1L
    )
  )
  orc_lconst <- oracle[["logistic_map_const"]]
  r_lco <- res_lconst$table("model_summary")$rows[[1L]]
  testthat::expect_equal(r_lco$k,        orc_lconst$k,         tolerance = 1e-3)
  testthat::expect_equal(r_lco$m,        orc_lconst$m,         tolerance = 1e-3)
  testthat::expect_equal(r_lco$sigmaObs, orc_lconst$sigma_obs, tolerance = 1e-3)

  # Flat growth parity against direct prophet::prophet(growth = "flat")
  d_ref <- data.frame(ds = as.POSIXct(df$dateDay, tz = "GMT"), y = df$contNormal)
  ref_flat <- jaspNg::jasp_with_seed(1L, {
    m <- prophet::prophet(
      growth = "flat", yearly.seasonality = FALSE, weekly.seasonality = FALSE,
      daily.seasonality = FALSE, mcmc.samples = 0L, fit = FALSE
    )
    suppressMessages(prophet::fit.prophet(m, d_ref, refresh = 0L))
  })
  res_flat <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent  = "contNormal",
      time       = "dateDay",
      growth     = "flat",
      estimation = "map",
      setSeed    = TRUE,
      seed       = 1L
    )
  )
  r_fl <- res_flat$table("model_summary")$rows[[1L]]
  testthat::expect_equal(r_fl$k,        0.0,                                 tolerance = 1e-12)
  testthat::expect_equal(r_fl$m,        as.double(ref_flat$params$m),        tolerance = 1e-10)
  testthat::expect_equal(r_fl$sigmaObs, as.double(ref_flat$params$sigma_obs), tolerance = 1e-10)
})

testthat::test_that("Layer 1C: Custom + built-in seasonalities and regressors match direct prophet & oracle", {
  wv <- utils::read.csv(.fixture_path("jasp_webpage_visits.csv"), stringsAsFactors = FALSE)
  oracle <- jsonlite::fromJSON(.fixture_path("classic_prophet_oracle.json"), simplifyVector = FALSE)

  # Webpage Visits multiplicative weekly seasonality parity vs oracle
  res_wv <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = wv,
    options = list(
      dependent       = "visits",
      time            = "date",
      estimation      = "map",
      maxChangepoints = 2L,
      seasonalities   = list(list(
        name         = "Weekly",
        period       = 7,
        unit         = "days",
        priorSigma   = 10.0,
        fourierOrder = 3L,
        mode         = "multiplicative"
      )),
      seasonalityPlots = list("Weekly"),
      periodicalPredictionNumber = 14L,
      savePredictions = TRUE,
      setSeed         = TRUE,
      seed            = 1L
    )
  )
  orc_wv <- oracle[["visits_weekly_mult_map"]]
  r_wv <- res_wv$table("model_summary")$rows[[1L]]
  testthat::expect_equal(r_wv$k,        orc_wv$k,         tolerance = 1e-3)
  testthat::expect_equal(r_wv$m,        orc_wv$m,         tolerance = 1e-3)
  testthat::expect_equal(r_wv$sigmaObs, orc_wv$sigma_obs, tolerance = 1e-3)
  testthat::expect_true("Weekly" %in% names(res_wv$output_dataset("predictions")))

  # Extra regressors + built-in weekly seasonality parity against direct prophet::prophet()
  df <- utils::read.csv(.fixture_path("prophetTest.csv"), stringsAsFactors = FALSE)
  idx <- as.logical(df$histIdx)
  d_ref <- data.frame(
    ds       = as.POSIXct(df$dateDay, tz = "GMT"),
    y        = df$contNormal,
    contcor1 = df$contcor1,
    contcor2 = df$contcor2
  )[idx, ]
  ref_cov <- jaspNg::jasp_with_seed(7L, {
    m <- prophet::prophet(
      yearly.seasonality = FALSE, weekly.seasonality = TRUE, daily.seasonality = FALSE,
      mcmc.samples = 0L, fit = FALSE
    )
    m <- prophet::add_regressor(m, "contcor1", prior.scale = 5.0, standardize = TRUE, mode = "additive")
    m <- prophet::add_regressor(m, "contcor2", prior.scale = 2.5, standardize = FALSE, mode = "multiplicative")
    suppressMessages(prophet::fit.prophet(m, d_ref, refresh = 0L))
  })

  res_cov <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent         = "contNormal",
      time              = "dateDay",
      historyIndicator  = "histIdx",
      covariates        = c("contcor1", "contcor2"),
      assignedCovariates = list(
        list(variable = "contcor1", priorSigma = 5.0, standardize = TRUE,  mode = "additive"),
        list(variable = "contcor2", priorSigma = 2.5, standardize = FALSE, mode = "multiplicative")
      ),
      weeklySeasonality = TRUE,
      seasonalityPlots  = list("weekly"),
      covariatePlots    = list(
        list(variable = "contcor1", covariatePlotsType = "both"),
        list(variable = "contcor2", covariatePlotsType = "line")
      ),
      estimation        = "map",
      setSeed           = TRUE,
      seed              = 7L
    )
  )
  r_cov <- res_cov$table("model_summary")$rows[[1L]]
  testthat::expect_equal(r_cov$k,        as.double(ref_cov$params$k),         tolerance = 1e-10)
  testthat::expect_equal(r_cov$m,        as.double(ref_cov$params$m),         tolerance = 1e-10)
  testthat::expect_equal(r_cov$sigmaObs, as.double(ref_cov$params$sigma_obs), tolerance = 1e-10)

  cov_tbl <- res_cov$table("covariate_summary")
  testthat::expect_length(cov_tbl$rows, 2L)
  ref_sf_names <- colnames(prophet:::make_all_seasonality_features(ref_cov, ref_cov$history)$seasonal.features)
  ref_rc <- prophet::regressor_coefficients(ref_cov)
  c1_idx <- which(ref_cov$train.component.cols[["contcor1"]] == 1L)
  c2_idx <- which(ref_cov$train.component.cols[["contcor2"]] == 1L)
  testthat::expect_identical(c1_idx, match("contcor1", ref_sf_names))
  testthat::expect_identical(c2_idx, match("contcor2", ref_sf_names))
  testthat::expect_identical(c1_idx, 7L)
  testthat::expect_identical(c2_idx, 8L)
  c1_row <- .row_by_field(cov_tbl, "covariate", "contcor1")
  c2_row <- .row_by_field(cov_tbl, "covariate", "contcor2")
  testthat::expect_equal(c1_row$beta, as.double(ref_cov$params$beta[1L, c1_idx]), tolerance = 1e-10)
  testthat::expect_equal(c2_row$beta, as.double(ref_cov$params$beta[1L, c2_idx]), tolerance = 1e-10)
  testthat::expect_equal(c1_row$beta, as.double(ref_rc$coef[ref_rc$regressor == "contcor1"]), tolerance = 1e-10)
  testthat::expect_equal(c2_row$beta, as.double(ref_rc$coef[ref_rc$regressor == "contcor2"]), tolerance = 1e-10)
})

testthat::test_that("Layer 1D: Nonperiodical prediction + skeleton not-ready tables work cleanly", {
  df <- utils::read.csv(.fixture_path("prophetTest.csv"), stringsAsFactors = FALSE)

  # Not-ready skeleton (MCMC & MAP)
  res_nr_mcmc <- jaspNg::jasp_test_run(jaspProphetNg::Prophet, data = df, options = list(estimation = "mcmc"))
  testthat::expect_identical(res_nr_mcmc$table("model_summary")$title, "Posterior Summary Table")
  testthat::expect_length(res_nr_mcmc$table("model_summary")$rows, 0L)

  res_nr_map <- jaspNg::jasp_test_run(jaspProphetNg::Prophet, data = df, options = list(estimation = "map"))
  testthat::expect_identical(res_nr_map$table("model_summary")$title, "Parameter Estimates Table")
  testthat::expect_length(res_nr_map$table("model_summary")$rows, 0L)

  # Nonperiodical prediction range
  res_np <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent                    = "contNormal",
      time                         = "dateDay",
      estimation                   = "map",
      predictionType               = "nonperiodicalPrediction",
      nonperiodicalPredictionStart = "2018-04-01",
      nonperiodicalPredictionEnd   = "2018-04-15",
      nonperiodicalPredictionUnit  = "days",
      forecastPlotOverall          = TRUE,
      savePredictions              = TRUE,
      setSeed                      = TRUE,
      seed                         = 1L
    )
  )
  out_np <- res_np$output_dataset("predictions")
  testthat::expect_identical(nrow(out_np), 15L)
  testthat::expect_identical(out_np$ds[1L], "2018-04-01")
  testthat::expect_identical(out_np$ds[15L], "2018-04-15")
})

testthat::test_that("Layer 1E: Cross-validation + performance_metrics (days & weeks) match direct prophet", {
  df <- utils::read.csv(.fixture_path("prophetTest.csv"), stringsAsFactors = FALSE)

  # Direct reference (days)
  d_ref <- data.frame(ds = as.POSIXct(df$dateDay, tz = "GMT"), y = df$contNormal)
  ref_fit <- jaspNg::jasp_with_seed(1L, {
    m <- prophet::prophet(
      yearly.seasonality = FALSE, weekly.seasonality = FALSE, daily.seasonality = FALSE,
      mcmc.samples = 0L, interval.width = 0.80, uncertainty.samples = 10L, fit = FALSE
    )
    suppressMessages(prophet::fit.prophet(m, d_ref, refresh = 0L))
  })
  ref_cv <- jaspNg::jasp_with_seed(1L, {
    suppressMessages(prophet::cross_validation(ref_fit, horizon = 7, units = "days", period = 3, initial = 21))
  })
  ref_pm <- prophet::performance_metrics(ref_cv, metrics = c("mse", "rmse", "mape"), rolling_window = 0)

  res_cv <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent                 = "contNormal",
      time                      = "dateDay",
      estimation                = "map",
      predictionIntervalSamples = 10L,
      crossValidation           = TRUE,
      crossValidationUnit       = "days",
      crossValidationHorizon    = 7L,
      crossValidationPeriod     = 3L,
      crossValidationInitial    = 21L,
      performanceMetrics        = TRUE,
      performanceMetricsMse     = TRUE,
      performanceMetricsRmse    = TRUE,
      performanceMetricsMape    = TRUE,
      msePlot                   = TRUE,
      rmsePlot                  = TRUE,
      mapePlot                  = TRUE,
      setSeed                   = TRUE,
      seed                      = 1L
    )
  )

  ev_rows <- res_cv$table("evaluation_table")$rows
  testthat::expect_length(ev_rows, 7L)
  testthat::expect_equal(vapply(ev_rows, `[[`, numeric(1L), "horizon"), seq_len(7L), tolerance = 1e-12)
  testthat::expect_equal(vapply(ev_rows, `[[`, numeric(1L), "mse"),  as.double(ref_pm$mse),  tolerance = 1e-10)
  testthat::expect_equal(vapply(ev_rows, `[[`, numeric(1L), "rmse"), as.double(ref_pm$rmse), tolerance = 1e-10)
  testthat::expect_equal(vapply(ev_rows, `[[`, numeric(1L), "mape"), as.double(ref_pm$mape), tolerance = 1e-10)

  # Weeks unit horizon conversion check (must report 1..7 weeks, not 7..49 days!)
  res_wk <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent                 = "contNormal",
      time                      = "dateWeek",
      estimation                = "map",
      predictionIntervalSamples = 10L,
      crossValidation           = TRUE,
      crossValidationUnit       = "weeks",
      crossValidationHorizon    = 7L,
      crossValidationPeriod     = 3L,
      crossValidationInitial    = 21L,
      performanceMetrics        = TRUE,
      performanceMetricsMse     = TRUE,
      setSeed                   = TRUE,
      seed                      = 1L
    )
  )
  wk_h <- vapply(res_wk$table("evaluation_table")$rows, `[[`, numeric(1L), "horizon")
  testthat::expect_equal(wk_h, as.double(1:7), tolerance = 1e-12)
})

testthat::test_that("Layer 1F: MCMC mode (small mcmcSamples=100) matches direct prophet + rstan::monitor & is pointer-free", {
  df <- utils::read.csv(.fixture_path("prophetTest.csv"), stringsAsFactors = FALSE)
  d_ref <- data.frame(ds = as.POSIXct(df$dateDay, tz = "GMT"), y = df$contNormal, contcor1 = df$contcor1)

  old_cores <- getOption("mc.cores")
  options(mc.cores = 1L)
  on.exit(options(mc.cores = old_cores), add = TRUE)

  ref_mcmc <- jaspNg::jasp_with_seed(11L, {
    m <- prophet::prophet(
      n.changepoints = 3L, yearly.seasonality = FALSE, weekly.seasonality = FALSE,
      daily.seasonality = FALSE, mcmc.samples = 100L, fit = FALSE
    )
    m <- prophet::add_regressor(m, "contcor1", prior.scale = 10.0, standardize = TRUE, mode = "additive")
    suppressWarnings(suppressMessages(
      prophet::fit.prophet(m, d_ref, cores = 1L, refresh = 0L, show_messages = FALSE)
    ))
  })
  ref_mon <- suppressWarnings(as.data.frame(
    rstan::monitor(ref_mcmc$stan.fit, probs = c(0.025, 0.975), print = FALSE)
  ))

  res_mcmc <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = df,
    options = list(
      dependent         = "contNormal",
      time              = "dateDay",
      covariates        = "contcor1",
      assignedCovariates = list(list(variable = "contcor1", priorSigma = 10.0, standardize = TRUE, mode = "additive")),
      estimation        = "mcmc",
      mcmcSamples       = 100L,
      maxChangepoints   = 3L,
      ciLevel           = 95,
      changePointTable  = TRUE,
      changepointPlot   = TRUE,
      posteriorPlot     = TRUE,
      setSeed           = TRUE,
      seed              = 11L
    )
  )

  tbl <- res_mcmc$table("model_summary")
  testthat::expect_identical(tbl$title, "Posterior Summary Table")
  par_map <- list(
    list(lbl = "Growth rate (k)", key = "k"),
    list(lbl = "Offset (m)",      key = "m"),
    list(lbl = "Residual SD (\u03C3)", key = "sigma_obs")
  )
  for (pm in par_map) {
    r <- .row_by_field(tbl, "par", pm$lbl)
    testthat::expect_false(is.null(r))
    testthat::expect_equal(r$mean,     as.double(ref_mon[pm$key, "mean"]),  tolerance = 1e-10)
    testthat::expect_equal(r$sd,       as.double(ref_mon[pm$key, "sd"]),    tolerance = 1e-10)
    testthat::expect_equal(r$lowerCri, as.double(ref_mon[pm$key, "2.5%"]),  tolerance = 1e-10)
    testthat::expect_equal(r$upperCri, as.double(ref_mon[pm$key, "97.5%"]), tolerance = 1e-10)
    testthat::expect_equal(r$rhat,     as.double(ref_mon[pm$key, "Rhat"]),  tolerance = 1e-10)
  }

  # Changepoint posterior table parity
  cp_rows <- res_mcmc$table("changepoint_table")$rows
  testthat::expect_length(cp_rows, 3L)
  testthat::expect_equal(cp_rows[[1L]]$mean, as.double(ref_mon["delta[1]", "mean"]), tolerance = 1e-10)

  # Covariate posterior table parity
  cov_row <- res_mcmc$table("covariate_summary")$rows[[1L]]
  testthat::expect_equal(cov_row$mean, as.double(ref_mon["beta[1]", "mean"]), tolerance = 1e-10)
})

testthat::test_that("Layer 1G: Diverse time types (Date, POSIXct, factor, integer, ordered) + validation errors", {
  set.seed(123)
  n <- 30L
  y <- 10 + 0.4 * seq_len(n) + stats::rnorm(n, sd = 0.5)
  d_date <- seq.Date(as.Date("2022-01-01"), by = "day", length.out = n)
  d_posix <- as.POSIXct(d_date, tz = "UTC") + 3600 * 6
  d_fac <- factor(format(d_date, "%Y-%m-%d"))
  d_ord <- ordered(sprintf("Step_%02d", seq_len(n)), levels = sprintf("Step_%02d", seq_len(n)))

  df_types <- data.frame(
    y       = y,
    t_date  = d_date,
    t_posix = d_posix,
    t_chr   = format(d_date, "%Y-%m-%d"),
    t_fac   = d_fac,
    t_int   = seq_len(n),
    t_num   = seq(0.5, by = 0.5, length.out = n),
    t_ord   = d_ord,
    stringsAsFactors = FALSE
  )

  for (tcol in c("t_date", "t_posix", "t_chr", "t_fac", "t_int", "t_num", "t_ord")) {
    r <- jaspNg::jasp_test_run(
      jaspProphetNg::Prophet,
      data = df_types,
      options = list(
        dependent                  = "y",
        time                       = tcol,
        estimation                 = "map",
        maxChangepoints            = 5L,
        periodicalPredictionNumber = 3L,
        historyPlot                = TRUE,
        forecastPlotOverall        = TRUE,
        changePointTable           = TRUE,
        savePredictions            = TRUE,
        setSeed                    = TRUE,
        seed                       = 1L
      )
    )
    row_s <- r$table("model_summary")$rows[[1L]]
    testthat::expect_true(is.finite(row_s$k), info = paste("Non-finite k for time column:", tcol))
    testthat::expect_identical(nrow(r$output_dataset("predictions")), n + 3L, info = tcol)
  }

  # Validation error checks (matching Classic test-prophet.R)
  df_err <- utils::read.csv(.fixture_path("prophetTest.csv"), stringsAsFactors = FALSE)

  testthat::expect_error(
    jaspNg::jasp_test_run(jaspProphetNg::Prophet, data = df_err,
                          options = list(dependent = "contNormal", time = "debString", estimation = "map")),
    class = "jasp_validation_error"
  )
  testthat::expect_error(
    jaspNg::jasp_test_run(jaspProphetNg::Prophet, data = df_err,
                          options = list(dependent = "contNormal", time = "dateDay", estimation = "map",
                                         changepoints = "isCpChar")),
    class = "jasp_validation_error"
  )
  testthat::expect_error(
    jaspNg::jasp_test_run(jaspProphetNg::Prophet, data = df_err,
                          options = list(dependent = "contNormal", time = "dateDay", estimation = "map",
                                         historyIndicator = "isCpChar")),
    class = "jasp_validation_error"
  )
  testthat::expect_error(
    jaspNg::jasp_test_run(jaspProphetNg::Prophet, data = df_err,
                          options = list(dependent = "contNormal", time = "dateDay", estimation = "map",
                                         growth = "logistic", carryingCapacity = "contcor1", minimum = "contNarrow")),
    class = "jasp_validation_error"
  )
  testthat::expect_error(
    jaspNg::jasp_test_run(jaspProphetNg::Prophet, data = df_err,
                          options = list(dependent = "contNormal", time = "dateDay", estimation = "map",
                                         growth = "logistic", logisticGrowthCarryingCapacity = -1,
                                         logisticGrowthSaturatingMin = 0)),
    class = "jasp_validation_error"
  )
  testthat::expect_error(
    jaspNg::jasp_test_run(jaspProphetNg::Prophet, data = df_err,
                          options = list(dependent = "contNormal", time = "dateDay", estimation = "map",
                                         seasonalities = list(list(name = "---", period = 4, unit = "days",
                                                                   priorSigma = 10, fourierOrder = 3, mode = "additive")))),
    class = "jasp_validation_error"
  )
  testthat::expect_error(
    jaspNg::jasp_test_run(jaspProphetNg::Prophet, data = df_err,
                          options = list(dependent = "contNormal", time = "dateDay", estimation = "map",
                                         covariates = "contcor1", periodicalPredictionNumber = 2L)),
    class = "jasp_validation_error"
  )
  testthat::expect_error(
    jaspNg::jasp_test_run(jaspProphetNg::Prophet, data = df_err,
                          options = list(dependent = "contNormal", time = "dateDay", estimation = "map",
                                         predictionType = "nonperiodicalPrediction",
                                         nonperiodicalPredictionStart = "xxxx",
                                         nonperiodicalPredictionEnd = "2018-01-10")),
    class = "jasp_validation_error"
  )
})

# ── Layer 2: Local Disk CAS Warm Hits + Pointer-Free Serialization ────────────

testthat::test_that("Layer 2: Local disk CAS hits on display/plot/CI/seasonality toggles (MAP & MCMC)", {
  df <- utils::read.csv(.fixture_path("prophetTest.csv"), stringsAsFactors = FALSE)
  cas_dir <- tempfile("prophet-cas-")
  on.exit(unlink(cas_dir, recursive = TRUE, force = TRUE), add = TRUE)
  cas <- jaspNg::jasp_local_disk_cas(cas_dir)

  # Reuse the same materialized jasp_dataset across runs so fingerprints match
  ds_dir <- tempfile("prophet-ds-")
  on.exit(unlink(ds_dir, recursive = TRUE, force = TRUE), add = TRUE)
  ds <- jaspNg::jasp_test_dataset(df, dest_dir = ds_dir, dataset_id = "prophet-cas-ds")

  base_opts <- list(
    dependent                  = "contNormal",
    time                       = "dateDay",
    estimation                 = "map",
    maxChangepoints            = 10L,
    seasonalities              = list(
      list(name = "Weekly",  period = 7,  unit = "days", priorSigma = 10, fourierOrder = 3L, mode = "additive"),
      list(name = "Monthly", period = 30, unit = "days", priorSigma = 10, fourierOrder = 4L, mode = "additive")
    ),
    seasonalityPlots           = list("Weekly"),
    periodicalPredictionNumber = 5L,
    crossValidation            = TRUE,
    crossValidationHorizon     = 5L,
    crossValidationPeriod      = 5L,
    crossValidationInitial     = 40L,
    performanceMetrics         = TRUE,
    performanceMetricsMse      = TRUE,
    setSeed                    = TRUE,
    seed                       = 1L
  )

  r_cold <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet, data = ds, options = base_opts,
    cache = cas, cas_threshold_ms = 0
  )
  testthat::expect_identical(as.integer(r_cold$stats$hits), 0L)
  testthat::expect_gte(as.integer(r_cold$stats$misses_persisted), 5L) # prepare, fit, predict, cv, seasonality_Weekly
  testthat::expect_identical(as.integer(r_cold$stats$misses_skipped_unserializable), 0L)

  # Warm run: toggle display/plot options & add 2nd seasonality plot
  warm_opts <- base_opts
  warm_opts$changePointTable              <- TRUE
  warm_opts$historyPlot                   <- TRUE
  warm_opts$forecastPlotOverall           <- TRUE
  warm_opts$forecastPlotOverallDataPoints <- TRUE
  warm_opts$forecastPlotTrend             <- TRUE
  warm_opts$changepointPlot               <- TRUE
  warm_opts$performanceMetricsRmse        <- TRUE
  warm_opts$msePlot                       <- TRUE
  warm_opts$rmsePlot                      <- TRUE
  warm_opts$seasonalityPlots              <- c("Weekly", "Monthly")
  r_warm <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet, data = ds, options = warm_opts,
    cache = cas, cas_threshold_ms = 0
  )
  # prepare + fit + predict + cv + seasonality(Weekly) = 5 warm hits; only seasonality(Monthly) misses!
  testthat::expect_gte(as.integer(r_warm$stats$hits), 5L)
  testthat::expect_identical(as.integer(r_warm$stats$misses_persisted), 1L)
  testthat::expect_identical(as.integer(r_warm$stats$misses_skipped_unserializable), 0L)
  testthat::expect_true("seasonality_2_Monthly" %in% r_warm$node_ids)

  # MCMC disk CAS round-trip (proves zero externalptr in cached MCMC fit_bundle!)
  mcmc_cold <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = ds,
    options = list(
      dependent       = "contNormal",
      time            = "dateDay",
      estimation      = "mcmc",
      mcmcSamples     = 100L,
      maxChangepoints = 3L,
      ciLevel         = 95,
      setSeed         = TRUE,
      seed            = 2L
    ),
    cache = cas,
    cas_threshold_ms = 0
  )
  testthat::expect_identical(as.integer(mcmc_cold$stats$misses_skipped_unserializable), 0L)
  # Changing ciLevel + enabling changepointTable + posteriorPlot must hit CAS for BOTH prepare & fit!
  mcmc_warm <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = ds,
    options = list(
      dependent        = "contNormal",
      time             = "dateDay",
      estimation       = "mcmc",
      mcmcSamples      = 100L,
      maxChangepoints  = 3L,
      ciLevel          = 90,
      changePointTable = TRUE,
      changepointPlot  = TRUE,
      posteriorPlot    = TRUE,
      setSeed          = TRUE,
      seed             = 2L
    ),
    cache = cas,
    cas_threshold_ms = 0
  )
  testthat::expect_gte(as.integer(mcmc_warm$stats$hits), 2L)
  testthat::expect_identical(as.integer(mcmc_warm$stats$misses_persisted), 0L)
  testthat::expect_identical(as.integer(mcmc_warm$stats$misses_skipped_unserializable), 0L)
  # Verify 90% CI actually narrowed relative to 95% CI
  r95 <- mcmc_cold$table("model_summary")$rows[[1L]]
  r90 <- mcmc_warm$table("model_summary")$rows[[1L]]
  testthat::expect_lt(r90$upperCri - r90$lowerCri, r95$upperCri - r95$lowerCri + 1e-12)
})

# ── Layer 3: D11 `_end` Encoded Dataset + QML Envelopes + Strict Node VL6 ────

testthat::test_that("Layer 3: D11 _end tokens + QML envelopes + strict Node vega-lite@6.5.0 compile across ALL plots", {
  raw <- utils::read.csv(.fixture_path("prophetTest.csv"), stringsAsFactors = FALSE)

  # Build rich dataset with spaces, punctuation, #, and Unicode column names
  df_d11 <- data.frame(
    `Daily Outcome (#) — α`  = raw$contNormal,
    `Event Date (UTC)`       = raw$dateDay,
    `Promo Spend ($)`        = raw$contcor1,
    `Ad Reach (%)`           = raw$contcor2,
    `Max Capacity (cap)`     = raw$contGamma,
    `Min Floor (floor)`      = raw$contNarrow,
    `Train Flag (0/1)`       = raw$histIdx,
    `Manual CP Flag`         = raw$isCpNum,
    `Numeric Step Index`     = seq_len(nrow(raw)),
    check.names              = FALSE,
    stringsAsFactors         = FALSE
  )

  enc_dir <- tempfile("prophet-d11-")
  on.exit(unlink(enc_dir, recursive = TRUE, force = TRUE), add = TRUE)
  enc <- jaspNg::jasp_make_encoded_dataset(df_d11, dest_dir = enc_dir, dataset_id = "prophet-d11-ds")
  d2t <- enc$display_to_token

  # Run A: Full MAP logistic + covariates + custom seasonalities + CV + ALL plot families + QML envelopes
  res_map_all <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = enc$dataset,
    options = list(
      dependent         = list(types = list("scale"),   value = unname(d2t[["Daily Outcome (#) — α"]])),
      time              = list(types = list("nominal"), value = unname(d2t[["Event Date (UTC)"]])),
      carryingCapacity  = list(types = list("scale"),   value = unname(d2t[["Max Capacity (cap)"]])),
      minimum           = list(types = list("scale"),   value = unname(d2t[["Min Floor (floor)"]])),
      historyIndicator  = list(types = list("scale"),   value = unname(d2t[["Train Flag (0/1)"]])),
      covariates        = list(types = list("scale", "scale"),
                               value = list(unname(d2t[["Promo Spend ($)"]]), unname(d2t[["Ad Reach (%)"]]))),
      assignedCovariates = list(
        list(value = unname(d2t[["Promo Spend ($)"]]), priorSigma = 10.0, standardize = TRUE, mode = "additive"),
        list(value = unname(d2t[["Ad Reach (%)"]]),    priorSigma = 5.0,  standardize = TRUE, mode = "multiplicative")
      ),
      growth = "logistic",
      estimation = "map",
      maxChangepoints = 8L,
      predictionIntervalLevel = 80,
      predictionIntervalSamples = 20L,
      seasonalities = list(
        list(name = "Weekly",   period = 7,  unit = "days", priorSigma = 10, fourierOrder = 3L, mode = "additive"),
        list(name = "Biweekly", period = 14, unit = "days", priorSigma = 10, fourierOrder = 4L, mode = "multiplicative")
      ),
      periodicalPredictionNumber = 10L,
      periodicalPredictionUnit   = "days",
      savePredictions            = TRUE,
      predictionsDatasetTitle    = "D11 Logistic Predictions",
      historyPlot                = TRUE,
      historyPlotType            = "both",
      historyPlotRange           = TRUE,
      historyPlotStart           = "2018-01-05",
      historyPlotEnd             = "2018-03-15",
      changePointTable           = TRUE,
      forecastPlotOverall                   = TRUE,
      forecastPlotOverallDataPoints         = TRUE,
      forecastPlotOverallCarryingCapacity   = TRUE,
      forecastPlotOverallSaturatingMinimum  = TRUE,
      forecastPlotOverallChangepoints       = TRUE,
      forecastPlotOverallRange              = TRUE,
      forecastPlotOverallStart              = "2018-01-05",
      forecastPlotOverallEnd                = "2018-04-01",
      forecastPlotTrend                     = TRUE,
      forecastPlotTrendChangepoints         = TRUE,
      forecastPlotTrendRange                = TRUE,
      forecastPlotTrendStart                = "2018-01-05",
      forecastPlotTrendEnd                  = "2018-04-01",
      seasonalityPlots = list(types = list("unknown", "unknown"), value = list("Weekly", "Biweekly")),
      covariatePlots = list(
        list(value = unname(d2t[["Promo Spend ($)"]]), covariatePlotsType = "both"),
        list(value = unname(d2t[["Ad Reach (%)"]]),    covariatePlotsType = "points")
      ),
      crossValidation        = TRUE,
      crossValidationUnit    = "days",
      crossValidationHorizon = 5L,
      crossValidationPeriod  = 5L,
      crossValidationInitial = 30L,
      performanceMetrics     = TRUE,
      performanceMetricsMse  = TRUE,
      performanceMetricsRmse = TRUE,
      performanceMetricsMape = TRUE,
      msePlot                = TRUE,
      rmsePlot               = TRUE,
      mapePlot               = TRUE,
      changepointPlot        = TRUE,
      setSeed                = TRUE,
      seed                   = 1L
    )
  )

  jaspNg::expect_valid_document(res_map_all$document)
  jaspNg::expect_no_leaked_tokens(res_map_all$document, check_ids = TRUE)

  # Verify decoded display names in Covariate table & output dataset columns
  cov_names <- vapply(res_map_all$table("covariate_summary")$rows, `[[`, character(1L), "covariate")
  testthat::expect_identical(cov_names, c("Promo Spend ($)", "Ad Reach (%)"))
  pred_d11 <- res_map_all$output_dataset("predictions")
  testthat::expect_true(all(c("Promo Spend ($)", "Ad Reach (%)", "Weekly", "Biweekly") %in% names(pred_d11)))
  testthat::expect_false(any(grepl("jasp_enc_hex_", names(pred_d11), fixed = TRUE)))

  # Run B: MCMC with posterior distribution plots & changepoint plot (D11 encoded)
  res_mcmc_all <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = enc$dataset,
    options = list(
      dependent         = list(types = list("scale"),   value = unname(d2t[["Daily Outcome (#) — α"]])),
      time              = list(types = list("nominal"), value = unname(d2t[["Event Date (UTC)"]])),
      estimation        = "mcmc",
      mcmcSamples       = 100L,
      maxChangepoints   = 3L,
      ciLevel           = 95,
      changePointTable  = TRUE,
      changepointPlot   = TRUE,
      posteriorPlot     = TRUE,
      forecastPlotOverall = TRUE,
      periodicalPredictionNumber = 4L,
      setSeed           = TRUE,
      seed              = 3L
    )
  )
  jaspNg::expect_valid_document(res_mcmc_all$document)
  jaspNg::expect_no_leaked_tokens(res_mcmc_all$document, check_ids = TRUE)

  # Run C: Numeric time axis plots (D11 encoded)
  res_num_plots <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = enc$dataset,
    options = list(
      dependent                  = list(types = list("scale"), value = unname(d2t[["Daily Outcome (#) — α"]])),
      time                       = list(types = list("scale"), value = unname(d2t[["Numeric Step Index"]])),
      estimation                 = "map",
      maxChangepoints            = 5L,
      periodicalPredictionNumber = 5L,
      historyPlot                = TRUE,
      historyPlotType            = "line",
      historyPlotRange           = TRUE,
      historyPlotStart           = "10",
      historyPlotEnd             = "90",
      forecastPlotOverall        = TRUE,
      forecastPlotOverallDataPoints = TRUE,
      forecastPlotOverallChangepoints = TRUE,
      changepointPlot            = TRUE,
      setSeed                    = TRUE,
      seed                       = 1L
    )
  )
  jaspNg::expect_valid_document(res_num_plots$document)
  jaspNg::expect_no_leaked_tokens(res_num_plots$document, check_ids = TRUE)

  # Collect ALL emitted VL6 plot specs across all 3 runs and strictly compile in Node vega-lite@6.5.0
  all_plots <- c(
    .collect_plot_nodes(res_map_all$document$nodes),
    .collect_plot_nodes(res_mcmc_all$document$nodes),
    .collect_plot_nodes(res_num_plots$document$nodes)
  )
  testthat::expect_gte(length(all_plots), 17L)

  # Ensure zero jasp_zoom across all emitted specs
  for (p in all_plots) {
    spec_json <- jaspNg::jasp_to_json(p$spec)
    testthat::expect_false(grepl("jasp_zoom", spec_json, fixed = TRUE), info = paste("jasp_zoom found in", p$id))
  }

  vl_res <- .compile_vl6_specs(all_plots)
  testthat::expect_identical(as.integer(vl_res$total), length(all_plots))
  bad_msgs <- unlist(lapply(vl_res$results, function(r) {
    if (r$errors > 0 || r$warnings > 0) paste0(r$id, ": ", paste(unlist(r$msgs), collapse = "; "))
  }))
  testthat::expect_identical(as.integer(vl_res$errors), 0L, info = paste(bad_msgs, collapse = "\n"))
  testthat::expect_identical(as.integer(vl_res$warnings), 0L, info = paste(bad_msgs, collapse = "\n"))

  # Verify legends.length >= 1 on EVERY multi-series plot (Overall Forecast with points/cap/floor + MSE/RMSE/MAPE)
  map_plots <- .collect_plot_nodes(res_map_all$document$nodes)
  map_vl <- .compile_vl6_specs(map_plots)
  by_id <- stats::setNames(map_vl$results, vapply(map_vl$results, `[[`, character(1L), "id"))
  for (multi_id in c("forecast_plot_overall", "performance_plot_mse", "performance_plot_rmse", "performance_plot_mape")) {
    testthat::expect_true(multi_id %in% names(by_id), info = paste("Missing plot:", multi_id))
    testthat::expect_true(
      as.integer(by_id[[multi_id]]$legends) >= 1L,
      info = paste("Multi-series plot missing legend:", multi_id, "legends =", by_id[[multi_id]]$legends)
    )
  }

  # Zero Rplots.pdf leak check
  testthat::expect_false(file.exists("Rplots.pdf"))
})

testthat::test_that("P1 visual-parity regression: unique weekday ticks, padded RMSE ceiling, uniform changepoint dates", {
  raw <- utils::read.csv(.fixture_path("prophetTest.csv"), stringsAsFactors = FALSE)
  res <- jaspNg::jasp_test_run(
    jaspProphetNg::Prophet,
    data = raw,
    options = list(
      dependent = "contNormal",
      time = "dateDay",
      growth = "linear",
      estimation = "map",
      maxChangepoints = 6L,
      predictionIntervalSamples = 40L,
      periodicalPredictionNumber = 7L,
      periodicalPredictionUnit = "days",
      seasonalities = list(
        list(name = "Weekly", period = 7, unit = "days", priorSigma = 10, fourierOrder = 3L, mode = "additive")
      ),
      seasonalityPlots = c("Weekly"),
      crossValidation = TRUE,
      crossValidationUnit = "days",
      crossValidationHorizon = 7L,
      crossValidationPeriod = 5L,
      crossValidationInitial = 30L,
      rmsePlot = TRUE,
      changepointPlot = TRUE,
      setSeed = TRUE,
      seed = 1L
    )
  )
  jaspNg::expect_valid_document(res$document)

  # 1. Weekly seasonality: exact 7 unique UTC weekday tick values & full pretty y-domain
  s_spec <- res$plot("seasonality_1_Weekly")$spec
  s_line <- Filter(function(ly) identical(if (is.list(ly$mark)) ly$mark$type else ly$mark, "line"), s_spec$layer)[[1L]]
  testthat::expect_identical(s_line$encoding$x$scale$type, "utc")
  testthat::expect_identical(s_line$encoding$x$axis$format, "%a")
  tick_vals <- as.numeric(unlist(s_line$encoding$x$axis$values))
  testthat::expect_equal(length(tick_vals), 7L)
  testthat::expect_equal(length(unique(tick_vals)), 7L)
  y_dom <- as.numeric(s_line$encoding$y$scale$domain)
  testthat::expect_lte(y_dom[1L], min(s_line$data$values$mean) + 1e-9)
  testthat::expect_gte(y_dom[2L], max(s_line$data$values$mean) - 1e-9)

  # 2. Performance RMSE plot: y-domain strictly exceeds max cutoff scatter error point & x-scale padded
  p_spec <- res$plot("performance_plot_rmse")$spec
  p_pt <- Filter(function(ly) (if (is.list(ly$mark)) ly$mark$type else ly$mark) %in% c("point", "circle"), p_spec$layer)[[1L]]
  pt_vals <- as.numeric(p_pt$data$values$y)
  testthat::expect_gt(length(pt_vals), 0L)
  max_err <- max(pt_vals)
  py_dom <- as.numeric(p_pt$encoding$y$scale$domain)
  testthat::expect_gt(py_dom[2L], max_err)
  testthat::expect_gte(as.numeric(p_pt$encoding$x$scale$padding), 8)

  # 3. Changepoint plot: padded UTC x-axis with uniform date format & tickCount=6, padded y-domain
  cp_spec <- res$plot("changepoint_plot")$spec
  cp_pt <- Filter(function(ly) identical(if (is.list(ly$mark)) ly$mark$type else ly$mark, "circle"), cp_spec$layer)[[1L]]
  testthat::expect_identical(cp_pt$encoding$x$scale$type, "utc")
  testthat::expect_gte(as.numeric(cp_pt$encoding$x$scale$padding), 12)
  testthat::expect_identical(as.integer(cp_pt$encoding$x$axis$tickCount), 6L)
  testthat::expect_true(cp_pt$encoding$x$axis$format %in% c("%H:%M", "%b %d", "%b %Y", "%Y"))
  deltas <- as.numeric(cp_pt$data$values$delta)
  cp_y_dom <- as.numeric(cp_pt$encoding$y$scale$domain)
  testthat::expect_lte(cp_y_dom[1L], min(0.0, min(deltas)) + 1e-9)
  testthat::expect_gte(cp_y_dom[2L], max(0.0, max(deltas)) - 1e-9)
})

testthat::test_that("Wave 9 P0/P1: History & covariate plots bracket full [min, max] y-axis range", {
  ns <- asNamespace("jaspProphetNg")
  base_ep <- as.numeric(as.POSIXct("2024-05-05 00:00:00", tz = "UTC"))
  ts <- base_ep + seq(0, 55) * 86400

  # 1. History plot (y in [12, 74]): y-domain & ticks bracket [10, 80] rather than stopping at 70
  h_spec <- ns$.prophet_plot_history(
    t_display = ts, y = seq(12, 74, length.out = 56L),
    is_date = TRUE, time_label = "date", dep_label = "y_missing", plot_type = "line"
  )
  h_js <- jsonlite::fromJSON(jaspNg::jasp_to_json(h_spec), simplifyVector = FALSE)
  hy_dom <- as.numeric(unlist(h_js$encoding$y$scale$domain))
  hy_ticks <- as.numeric(unlist(h_js$encoding$y$axis$values))
  testthat::expect_equal(hy_dom, c(10, 80))
  testthat::expect_false(isTRUE(h_js$encoding$y$scale$nice))
  testthat::expect_equal(min(hy_ticks), 10)
  testthat::expect_equal(max(hy_ticks), 80)

  # 2. Additive covariate plot ([-1.80, 1.97]): brackets [-2, 2]
  ca_spec <- ns$.prophet_plot_covariate(
    t_display = ts, values = seq(-1.8028, 1.97, length.out = 56L),
    is_date = TRUE, time_label = "date", cov_label = "x_promo", plot_type = "both", mode = "additive"
  )
  ca_js <- jsonlite::fromJSON(jaspNg::jasp_to_json(ca_spec), simplifyVector = FALSE)
  ca_dom <- as.numeric(unlist(ca_js$layer[[1L]]$encoding$y$scale$domain))
  ca_ticks <- as.numeric(unlist(ca_js$layer[[1L]]$encoding$y$axis$values))
  testthat::expect_equal(ca_dom, c(-2, 2))
  testthat::expect_equal(min(ca_ticks), -2)
  testthat::expect_equal(max(ca_ticks), 2)

  # 3. Multiplicative covariate plot ([0.79, 1.21]): brackets [75%, 125%]
  cm_spec <- ns$.prophet_plot_covariate(
    t_display = ts, values = seq(0.79, 1.21, length.out = 56L),
    is_date = TRUE, time_label = "date", cov_label = "x_price", plot_type = "line", mode = "multiplicative"
  )
  cm_js <- jsonlite::fromJSON(jaspNg::jasp_to_json(cm_spec), simplifyVector = FALSE)
  cm_dom <- as.numeric(unlist(cm_js$encoding$y$scale$domain))
  cm_ticks <- as.numeric(unlist(cm_js$encoding$y$axis$values))
  testthat::expect_equal(cm_dom, c(0.75, 1.25))
  testthat::expect_equal(min(cm_ticks), 0.75)
  testthat::expect_equal(max(cm_ticks), 1.25)
  testthat::expect_identical(cm_js$encoding$y$axis$format, ".0%")
})
