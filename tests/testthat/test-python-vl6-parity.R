# Comprehensive unit tests, real cross-language Python <-> R Vega-Lite v6 structural
# equality tests (30+ chart families), and strict Node vega-lite@6 + vega.parse()
# compilation tests for `jaspGraphsNg`.

.find_repo_root <- function(start = getwd()) {
  cur <- normalizePath(start, mustWork = FALSE)
  for (i in seq_len(8L)) {
    if (dir.exists(file.path(cur, "web", "node_modules")) ||
        file.exists(file.path(cur, "python", ".venv", "bin", "python"))) {
      return(cur)
    }
    parent <- dirname(cur)
    if (identical(parent, cur)) break
    cur <- parent
  }
  ""
}

.find_vl6_node_modules <- function(repo_root) {
  if (!nzchar(repo_root)) return("")
  cands <- c(
    file.path(repo_root, "web", "packages", "results-ui", "node_modules", "vega-lite"),
    Sys.glob(file.path(repo_root, "web", "node_modules", ".pnpm", "vega-lite@6*", "node_modules", "vega-lite")),
    Sys.glob(file.path(repo_root, "web", "node_modules", "*", "node_modules", "vega-lite")),
    file.path(repo_root, "web", "node_modules", "vega-lite")
  )
  cands <- cands[dir.exists(cands)]
  if (length(cands) == 0L) return("")
  v6 <- cands[grepl("vega-lite@6", cands, fixed = TRUE)]
  dirname(if (length(v6) > 0L) v6[1L] else cands[1L])
}

.compile_vl6_node <- function(specs) {
  repo_root <- .find_repo_root()
  node_bin <- Sys.which("node")
  node_mods <- .find_vl6_node_modules(repo_root)
  testthat::skip_if_not(nzchar(node_bin) && nzchar(node_mods), "Node + vega-lite v6 not available")

  tf <- tempfile(fileext = ".json")
  on.exit(unlink(tf), add = TRUE)
  writeLines(jaspNg::jasp_to_json(I(unname(specs))), tf, useBytes = TRUE)

  js <- paste(
    '(async () => {',
    '  const fs = require("fs"), path = require("path"), { pathToFileURL } = require("url");',
    '  const nm = process.env.NODE_PATH;',
    '  const vl = await import(pathToFileURL(path.join(nm, "vega-lite/build/index.js")).href);',
    '  const vegaEntry = fs.existsSync(path.join(nm, "vega/build/vega.module.js"))',
    '    ? path.join(nm, "vega/build/vega.module.js")',
    '    : path.join(nm, "vega/build/vega.js");',
    '  const vm = await import(pathToFileURL(vegaEntry).href);',
    '  const vega = vm.default && vm.default.parse ? vm.default : vm;',
    '  const specs = JSON.parse(fs.readFileSync(process.argv[2], "utf8"));',
    '  let errs = 0, warns = 0;',
    '  for (let i = 0; i < specs.length; i++) {',
    '    const logger = {',
    '      level: () => 4,',
    '      warn: (...a) => { warns++; console.error("WARN", i, ...a); },',
    '      error: (...a) => { errs++; console.error("ERR", i, ...a); },',
    '      info: () => {}, debug: () => {}',
    '    };',
    '    const c = vl.compile(specs[i], { logger });',
    '    vega.parse(c.spec);',
    '  }',
    '  console.log("VL6_COMPILED_OK:" + specs.length);',
    '  if (errs > 0 || warns > 0) process.exit(1);',
    '})();',
    sep = "\n"
  )
  js_file <- tempfile(fileext = ".cjs")
  on.exit(unlink(js_file), add = TRUE)
  writeLines(js, js_file, useBytes = TRUE)

  res <- system2(node_bin, c(js_file, tf), env = paste0("NODE_PATH=", node_mods), stdout = TRUE, stderr = TRUE)
  status <- attr(res, "status")
  if (is.null(status)) status <- 0L
  testthat::expect_equal(status, 0L, info = paste(res, collapse = "\n"))
  testthat::expect_true(
    any(grepl(sprintf("VL6_COMPILED_OK:%d", length(specs)), res, fixed = TRUE)),
    info = paste(res, collapse = "\n")
  )
}

.assert_clean_vl6_spec <- function(spec, check_clipped = FALSE) {
  json_txt <- jaspNg::jasp_to_json(spec)
  testthat::expect_false(grepl("jasp_zoom", json_txt, fixed = TRUE), info = "Spec must NEVER emit jasp_zoom")
  testthat::expect_false(grepl("\\bNaN\\b", json_txt, perl = TRUE), info = "Spec must NEVER emit raw NaN")
  testthat::expect_equal(spec[["$schema"]], "https://vega.github.io/schema/vega-lite/v6.json")

  forbidden_theme <- c(
    "labelColor", "titleColor", "gridColor", "domainColor", "tickColor",
    "labelFont", "titleFont", "titleFontSize", "background", "config"
  )
  walk <- function(obj) {
    if (!is.list(obj)) return(invisible(NULL))
    nms <- names(obj)
    if (!is.null(nms)) {
      leaked <- intersect(nms, forbidden_theme)
      testthat::expect_equal(length(leaked), 0L, info = paste("Leaked theme keys:", paste(leaked, collapse = ", ")))
      if (isTRUE(check_clipped) && "mark" %in% nms) {
        mk <- obj$mark
        if (is.character(mk) && length(mk) == 1L) {
          testthat::expect_false(mk %in% c("line", "area", "circle", "point"), info = paste("Unclipped mark:", mk))
        } else if (is.list(mk) && !is.null(mk$type) && mk$type %in% c("line", "area", "circle", "point")) {
          testthat::expect_true(isTRUE(mk$clip), info = paste("Mark missing clip=TRUE:", mk$type))
        }
      }
    }
    for (el in obj) walk(el)
  }
  walk(spec)
}

.trapz <- function(x, y) {
  sum(diff(x) * 0.5 * (y[-length(y)] + y[-1L]))
}

# ── 1. Bandwidth & KDE Parity (`R/binning.R`) ────────────────────────────────

test_that("jg_bw_nrd0, jg_gaussian_kde, and jg_fft_kde match R stats and handle extreme scales", {
  set.seed(1234)
  samp <- c(stats::rnorm(80, -1.5, 0.7), stats::rnorm(120, 2.2, 1.1))

  expect_equal(jg_bw_nrd0(samp), stats::bw.nrd0(samp), tolerance = 1e-12)
  expect_equal(jg_bw_nrd0(c(1.0)), 1.0)
  expect_gt(jg_bw_nrd0(c(5.0, 5.0, 5.0, NA_real_, Inf)), 0.0)

  # jg_gaussian_kde
  gk <- jg_gaussian_kde(samp, n_grid = 200L, cut = 3.0)
  expect_equal(length(gk$x), 200L)
  expect_equal(length(gk$y), 200L)
  expect_equal(gk$bw, stats::bw.nrd0(samp), tolerance = 1e-12)
  expect_gte(min(gk$y), 0.0)
  expect_equal(.trapz(gk$x, gk$y), 1.0, tolerance = 0.01)

  # jg_fft_kde matches stats::density.default closely
  fk <- jg_fft_kde(samp, n_grid = 512L, cut = 3.0)
  rd <- stats::density(samp, n = 512L, cut = 3.0)
  expect_equal(length(fk$x), 512L)
  expect_equal(fk$bw, rd$bw, tolerance = 1e-12)
  expect_equal(fk$x, rd$x, tolerance = 1e-12)
  expect_lt(max(abs(fk$y - rd$y)), 5e-4)
  expect_equal(.trapz(fk$x, fk$y), 1.0, tolerance = 0.01)

  # Custom bw & adjust + power-of-two rounding
  fk2 <- jg_fft_kde(samp, n_grid = 200L, bw = 0.5, adjust = 2.0)
  expect_equal(length(fk2$x), 256L)
  expect_equal(fk2$bw, 1.0, tolerance = 1e-12)

  # Constant array + NA/Inf filtering
  fk_c <- jg_fft_kde(c(5.0, 5.0, 5.0, NA_real_, Inf), n_grid = 64L)
  expect_true(is.finite(fk_c$bw) && fk_c$bw > 0)
  expect_equal(.trapz(fk_c$x, fk_c$y), 1.0, tolerance = 0.02)

  # Extreme float scales (zero overflow/underflow warnings)
  for (sc in c(1e200, 1e-200)) {
    expect_silent({
      fs <- jg_fft_kde(samp * sc, n_grid = 256L)
      gs <- jg_gaussian_kde(samp * sc, n_grid = 100L)
    })
    expect_equal(fs$bw, fk$bw * sc, tolerance = 1e-10)
    expect_equal(.trapz(fs$x, fs$y), 1.0, tolerance = 0.02)
    expect_equal(.trapz(gs$x, gs$y), 1.0, tolerance = 0.02)
  }

  expect_error(jg_fft_kde(c(1.0)), "at least 2")
  expect_error(jg_gaussian_kde(c(1.0)), "at least 2")
})

# ── 2. Unified Palettes & CSS Sanitizer (`R/palettes.R`) ─────────────────────

test_that("unified palettes, continuous schemes, and CSS color sanitizer match Python _palettes.py", {
  # Backward-compatible jg_palette
  expect_null(jg_palette(NULL))
  expect_null(jg_palette("default"))
  expect_null(jg_palette("unknown_pal"))
  expect_equal(jg_palette("colorblind"), JG_JASP_PALETTES$colorblind)
  expect_equal(jg_palette("colorblindAlt"), JG_JASP_PALETTES$colorblindalt)
  expect_equal(jg_palette(c("#111111", "#222222")), c("#111111", "#222222"))

  # Exported palette tables populated
  expect_gte(length(JG_JASP_PALETTES), 6L)
  expect_gte(length(JG_EXTRA_DISCRETE_PALETTES), 25L)
  expect_gte(length(JG_CONTINUOUS_SCHEME_MAP), 25L)
  expect_gte(length(JG_R_NAMED_COLORS), 40L)

  # jg_sanitize_css_color
  expect_equal(jg_sanitize_css_color("#ABC"), "#ABC")
  expect_equal(jg_sanitize_css_color("#1a2B3c"), "#1a2B3c")
  expect_equal(jg_sanitize_css_color("#1a2b3c80"), "#1a2b3c80")
  expect_equal(jg_sanitize_css_color("steelblue"), "#4682B4")
  expect_equal(jg_sanitize_css_color("RED"), "#E41A1C")
  expect_equal(jg_sanitize_css_color("grey50"), "#7F7F7F")
  expect_equal(jg_sanitize_css_color("gray0"), "#000000")
  expect_equal(jg_sanitize_css_color("grey100"), "#FFFFFF")
  expect_equal(jg_sanitize_css_color("gray25"), "#404040")
  expect_equal(jg_sanitize_css_color("rebeccapurple"), "rebeccapurple")
  expect_equal(jg_sanitize_css_color("not a color; alert(1)", fallback = "#123456"), "#123456")
  expect_equal(jg_sanitize_css_color(NULL, fallback = "#ABCDEF"), "#ABCDEF")
  expect_equal(jg_sanitize_css_color("   ", fallback = "#ABCDEF"), "#ABCDEF")

  # jg_resolve_discrete_palette
  for (nm in c(
    "jasppalette", "jasp", "colorblind", "colorblind2", "colorblind3", "colorblindalt",
    "GGplot Default", "Nature", "AAAS", "Lancet", "JCO", "Tron",
    "colors_discrete_friendly", "colors_discrete_okabeito", "colors_discrete_ibm",
    "colors_continuous_viridis", "gray"
  )) {
    cols <- jg_resolve_discrete_palette(nm, 10L)
    expect_equal(length(cols), 10L, info = nm)
    expect_true(all(startsWith(cols, "#")), info = nm)
  }
  expect_equal(jg_resolve_discrete_palette("Nature", 1L, grayscale = TRUE), "#404040")
  gs <- jg_resolve_discrete_palette("Nature", 4L, grayscale = TRUE)
  expect_equal(length(gs), 4L)
  expect_false(identical(gs[1L], gs[4L]))
  expect_equal(
    jg_resolve_discrete_palette("Nature", 3L, custom_colors = c("red", "#00FF00")),
    c("#E41A1C", "#00FF00", "#E41A1C")
  )

  # jg_resolve_continuous_scheme
  expect_equal(jg_resolve_continuous_scheme("colors_continuous_magma"), "magma")
  expect_equal(jg_resolve_continuous_scheme("colors_diverging_blue2red"), "redblue")
  expect_equal(jg_resolve_continuous_scheme("viridis", grayscale = TRUE), "greys")
  expect_equal(jg_resolve_continuous_scheme("nonexistent"), "viridis")

  # jg_discrete_color_scale
  sc <- jg_discrete_color_scale(c("A", "B", "C"), "Nature")
  expect_equal(unlist(sc$domain), c("A", "B", "C"))
  expect_equal(unlist(sc$range), JG_EXTRA_DISCRETE_PALETTES$nature[1:3])
})

# ── 3. New Builders: Pair Bar, Corr Matrix Grid, Time-Series, Flexplot ───────

test_that("jg_pair_bar, jg_correlation_matrix_grid, timeseries, and flexplot builders compile cleanly in VL6", {
  set.seed(19)
  a <- stats::rnorm(40, 0, 1)
  b <- 0.65 * a + stats::rnorm(40, 0, 0.6)
  c_v <- -0.4 * a + stats::rnorm(40, 5, 1.2)

  # Pair bar
  c_pb_ci <- jg_pair_bar("Pre", "Post", 10.0, 12.5, 0.8, 0.9, n = 20L, error_type = "ci", ci_level = 0.95)
  crit_ref <- stats::qt(0.975, df = 19)
  pb_df <- unclass(c_pb_ci)$layer[[1L]]$data$values
  expect_equal(pb_df$ci_lo[1L], 10.0 - crit_ref * 0.8, tolerance = 1e-10)
  expect_equal(pb_df$ci_hi[2L], 12.5 + crit_ref * 0.9, tolerance = 1e-10)

  c_pb_se <- jg_pair_bar("Pre", "Post", 10.0, 12.5, 0.8, 0.9, n = 20L, error_type = "se", se_label = "\u00b1 SE", fix_zero = FALSE)
  c_pb_deg <- jg_pair_bar("Pre", "Post", 10.0, 12.5, NA_real_, 0.9, n = 1L, error_type = "ci")
  expect_equal(unclass(c_pb_deg)$mark$type, "bar")

  # Correlation matrix grid
  expect_null(jg_correlation_matrix_grid(list(a), "A"))
  smat <- matrix(c(1.0, 0.72, -0.38, 0.72, 1.0, -0.25, -0.38, -0.25, 1.0), 3, 3, byrow = TRUE)
  ci_lo <- smat - 0.15
  ci_hi <- pmin(smat + 0.15, 1.0)
  g_classic <- jg_correlation_matrix_grid(list(a, b, c_v), c("Var A", "Var B", "Var C"), show_density = TRUE, stat_mat = smat)
  g_ci <- jg_correlation_matrix_grid(list(a, b, c_v), c("Var A", "Var B", "Var C"), show_density = FALSE, stat_mat = smat, stat_prefix = "\u03c4", ci_lower_mat = ci_lo, ci_upper_mat = ci_hi)
  g_ranks <- jg_correlation_matrix_grid(list(a, b, c_v), c("Var A", "Var B", "Var C"), use_ranks = TRUE, show_density = TRUE)
  expect_true(grepl("Ranks of Var A", jaspNg::jasp_to_json(vl_spec(g_ranks)), fixed = TRUE))

  gx <- seq(-0.95, 0.95, length.out = 40)
  prior <- rep(0.5, length(gx))
  post <- exp(-0.5 * ((gx - 0.6) / 0.15)^2)
  post <- post / .trapz(gx, post)
  g_bayes <- jg_correlation_matrix_grid(
    list(a, b), c("Var A", "Var B"),
    show_density = TRUE, scatter_upper = TRUE,
    lower_panels = list(`2,1` = jg_prior_and_posterior(
      gx, prior, post, bf10 = 18.2, median = 0.6, ci_lower = 0.3, ci_upper = 0.85,
      show_pizza = FALSE, show_savage_dickey = FALSE, show_cri = FALSE, width = 145L, height = 145L
    ))
  )
  expect_silent({
    g_ext <- jg_correlation_matrix_grid(list(a * 1e200, b * 1e200), c("BigA", "BigB"))
  })

  # Time-series builders
  n_ts <- 24L
  t_num <- as.numeric(seq_len(n_ts))
  y_obs <- 10.0 + 0.3 * t_num + stats::rnorm(n_ts, 0, 0.8)
  y_na <- y_obs; y_na[9L] <- NA_real_
  mean_v <- 10.0 + 0.3 * t_num
  lo95 <- mean_v - 1.6; hi95 <- mean_v + 1.6
  lo80 <- mean_v - 1.0; hi80 <- mean_v + 1.0
  rids_ts <- seq.int(100L, length.out = n_ts)
  t_dates <- as.Date("2025-01-01") + (seq_len(n_ts) - 1L) * 7L
  t_epochs <- as.numeric(as.POSIXct(t_dates, tz = "UTC"))
  date_meta <- list(data_type = "date", display_name = "Week")
  eur_meta <- list(data_type = "decimal", semantic = "currency", currency_code = "EUR")

  ax_q <- jg_time_axis_encoding("t", "Step", is_date = FALSE)
  expect_equal(ax_q$x$type, "quantitative")
  ax_t <- jg_time_axis_encoding("t", "Week", is_date = TRUE, time_meta = date_meta)
  expect_equal(ax_t$x$type, "temporal")
  expect_equal(ax_t$tooltip$format, "%Y-%m-%d")

  c_rib_single <- jg_ribbon_line(t_num, mean_v, lo = lo95, hi = hi95, x_label = "Time", y_label = "State", obs_y = y_na, row_ids = rids_ts, hlines = list(12.0), title = "Aggregated State")
  c_rib_date <- jg_ribbon_line(t_epochs, mean_v * 100, lo = lo95 * 100, hi = hi95 * 100, is_date = TRUE, time_meta = date_meta, y_meta = eur_meta, x_label = "Week", y_label = "Revenue", obs_y = y_obs * 100, selectable = FALSE)
  expect_false(grepl("_row_id", jaspNg::jasp_to_json(vl_spec(c_rib_date)), fixed = TRUE))

  fc_t <- as.numeric((n_ts + 1L):(n_ts + 8L))
  fc_m <- 10.0 + 0.3 * fc_t
  c_fan_line <- jg_ribbon_line(fc_t, fc_m, ribbons = list(list(fc_m - 2, fc_m + 2), list(fc_m - 1, fc_m + 1)), obs_t = t_num, obs_y = y_na, obs_mode = "line", split_x = as.numeric(n_ts), color_palette = "colorblind")
  c_fan_both <- jg_ribbon_line(fc_t, fc_m, ribbons = list(list(lo = fc_m - 2, hi = fc_m + 2, opacity = 0.14), list(lo = fc_m - 1, hi = fc_m + 1, opacity = 0.28)), obs_t = t_num, obs_y = y_obs, obs_mode = "both", row_ids = rids_ts, split_x = as.numeric(n_ts))
  c_rib_vlines <- jg_ribbon_line(t_dates, mean_v, is_date = TRUE, time_meta = date_meta, vlines = list(t_dates[7L], t_dates[16L]), hlines = list(13.5), selectable = FALSE)

  c_ts_dens <- jg_time_series(t_dates, y_na, row_ids = rids_ts, is_date = TRUE, time_meta = date_meta, plot_type = "both", distribution = "density", smoother_xy = list(t_dates, mean_v, lo80, hi80))
  c_ts_hist <- jg_time_series(t_num, y_obs, plot_type = "line", distribution = "histogram", selectable = FALSE)
  c_ts_pts <- jg_time_series(t_num, y_obs, row_ids = rids_ts, plot_type = "points", distribution = "none", selectable = TRUE)
  expect_true(grepl("jasp_select", jaspNg::jasp_to_json(vl_spec(c_ts_pts)), fixed = TRUE))

  lags_10 <- 1:10
  acf_v <- c(0.75, 0.52, 0.31, 0.18, 0.05, -0.04, -0.11, -0.08, 0.02, 0.06)
  c_acf_stem <- jg_acf_pacf(lags_10, acf_v, ci_upper = 0.28, title = "ACF Plot", y_title = "ACF")
  c_acf_bar <- jg_acf_pacf(0:10, c(1.0, acf_v), ci_upper = seq(0.20, 0.42, length.out = 10L), ci_lags = lags_10, style = "bar", y_title = "ACF (Bartlett)")
  c_acf_one <- jg_acf_pacf(1L, 0.42, ci_upper = 0.30, y_title = "PACF")
  c_acf_noci <- jg_acf_pacf(1:20, seq(0.5, -0.2, length.out = 20L), show_ci = FALSE, y_title = "PACF")

  xg_lag <- seq(min(y_obs), max(y_obs), length.out = 40L)
  c_lag_plain <- jg_lag_plot(y_obs[-n_ts], y_obs[-1L], lag = 1L, y_title = "Sales", selectable = FALSE)
  c_lag_ci <- jg_lag_plot(y_obs[1:(n_ts - 2L)], y_obs[3:n_ts], lag = 2L, y_title = "Revenue", smoother_xy = list(xg_lag, 0.9 * xg_lag + 1.0, 0.9 * xg_lag + 0.2, 0.9 * xg_lag + 1.8), row_ids = rids_ts[3:n_ts], y_meta = eur_meta)
  c_lag_line <- jg_lag_plot(y_obs[-n_ts], y_obs[-1L], lag = 1L, x_title = "Prev", y_title = "Curr", smoother_xy = list(xg_lag, xg_lag))

  # Flexplot helpers & all modes
  bc <- jg_bin_continuous(seq(0, 9, length.out = 30L), n_bins = 3L)
  expect_equal(length(bc$labels), 3L)
  expect_true(startsWith(bc$labels[1L], "[") && startsWith(bc$labels[2L], "("))
  expect_equal(jg_bin_continuous(c(4, 4, 4), n_bins = 3L)$labels, "4")

  s_fp <- stats::rnorm(45, 10, 2.5)
  ps_q <- jg_compute_panel_summary(s_fp, "Quartiles")
  expect_equal(ps_q$center, stats::median(s_fp), tolerance = 1e-12)
  ps_sd <- jg_compute_panel_summary(s_fp, "Standard deviations")
  expect_equal(ps_sd$hi - ps_sd$center, stats::sd(s_fp), tolerance = 1e-12)
  ps_se <- jg_compute_panel_summary(s_fp, "Standard errors")
  expect_equal(ps_se$hi - ps_se$center, stats::qt(0.975, 44) * stats::sd(s_fp) / sqrt(45), tolerance = 1e-10)

  offs <- jg_beeswarm_offsets(s_fp, 0.25, seed = 42L)
  expect_equal(length(offs), length(s_fp))
  expect_lte(max(abs(offs)), 0.25 + 1e-12)
  expect_true(grepl('"Men\'s"', jg_build_label_expr(c("Men's", 'Quote"A')), fixed = TRUE))

  n_fp <- 72L
  df_fp <- data.frame(
    `__row_id` = seq.int(10L, length.out = n_fp),
    y = 5.0 + 0.8 * stats::rnorm(n_fp) + rep(c(0, 2, -1), each = n_fp / 3L),
    x_num = stats::rnorm(n_fp, 10, 3),
    z_num = stats::runif(n_fp, 0, 100),
    x_cat = rep(c("Control", "Low Dose", "High Dose"), n_fp / 3L),
    grp = rep(c("A", "B"), n_fp / 2L),
    panel_c = rep(c("Site 1", "Site 2"), n_fp / 2L),
    panel_r = c(rep("2024", n_fp / 2L), rep("2025", n_fp / 2L)),
    y_cat = rep(c("Yes", "No", "Maybe"), n_fp / 3L),
    subj = sprintf("S%d", (seq_len(n_fp) - 1L) %% (n_fp / 3L)),
    check.names = FALSE, stringsAsFactors = FALSE
  )

  cb_calls <- 0L
  custom_sm <- function(xv, yv, method = "loess", ci_level = 0.95) {
    cb_calls <<- cb_calls + 1L
    xg_c <- seq(min(xv), max(xv), length.out = 30L)
    cf <- stats::coef(stats::lm(yv ~ xv))
    yh <- cf[1L] + cf[2L] * xg_c
    list(x = xg_c, y = yh, lo = yh - 0.5, hi = yh + 0.5)
  }

  fp_cb <- jg_build_flexplot(df_fp, "y", c("x_num", "grp"), fit_type = "Loess", confidence = TRUE, palette = "AAAS", smoother_fn = custom_sm)
  expect_equal(cb_calls, 2L)

  xg_ov <- seq(min(df_fp$x_num), max(df_fp$x_num), length.out = 20L)
  res_ov <- jg_render_flexplot(
    df_fp, "y", c("x_num"),
    override_smooth_curves = list(`__all__|__all__|__all__` = list(xg_ov, 5.0 + 0.2 * xg_ov))
  )
  expect_true(!is.null(res_ov$chart) && res_ov$width > 0L && res_ov$height > 0L)
  expect_true(!is.null(jg_render_flexplot(df_fp[0, , drop = FALSE], "y")$error))

  df_sparse <- df_fp[!(df_fp$panel_c == "Site 2" & df_fp$panel_r == "2025"), , drop = FALSE]

  charts <- list(
    c_pb_ci, c_pb_se, c_pb_deg,
    g_classic, g_ci, g_ranks, g_bayes, g_ext,
    c_rib_single, c_rib_date, c_fan_line, c_fan_both, c_rib_vlines,
    c_ts_dens, c_ts_hist, c_ts_pts,
    c_acf_stem, c_acf_bar, c_acf_one, c_acf_noci,
    c_lag_plain, c_lag_ci, c_lag_line,
    jg_build_flexplot(df_fp, "y"),
    jg_build_flexplot(df_fp, "y_cat", level_orders = list(y_cat = c("Yes", "Maybe", "No"))),
    jg_build_flexplot(df_fp, "y", paneled_vars = c("panel_c", "panel_r")),
    jg_build_flexplot(df_fp, "y_cat", paneled_vars = c("panel_c")),
    jg_build_flexplot(df_fp[df_fp$panel_c == "Site 1", ], "y", paneled_vars = c("panel_c")),
    jg_build_flexplot(df_fp, "y_cat", c("x_num"), palette = "Nature"),
    jg_build_flexplot(df_fp, "y_cat", c("x_cat"), c("panel_c"), palette = "JCO"),
    jg_build_flexplot(df_fp, "y", c("x_cat"), intervals = "Standard errors", related = TRUE, pair_ids = df_fp$subj, jitx = 0.12, jity = 0.05),
    jg_build_flexplot(df_fp, "y", c("x_cat", "grp"), c("panel_c", "panel_r"), intervals = "Standard deviations", palette = "Nature", ghost = TRUE),
    jg_build_flexplot(df_fp, "y", c("x_cat", "grp"), bw = TRUE, selectable = FALSE),
    fp_cb,
    jg_build_flexplot(df_fp, "y", c("x_num"), fit_type = "Loess", confidence = TRUE),
    jg_build_flexplot(df_fp, "y", c("x_num"), fit_type = "Quadratic", confidence = TRUE),
    jg_build_flexplot(df_fp, "y", c("x_num"), fit_type = "Cubic", confidence = TRUE, bw = TRUE),
    jg_build_flexplot(df_fp, "y", c("x_num"), fit_type = "None"),
    jg_build_flexplot(df_fp, "y", c("x_num", "z_num"), c("panel_c"), fit_type = "Regression", confidence = TRUE, ghost = TRUE, palette = "Lancet"),
    jg_build_flexplot(df_sparse, "y", c("x_num", "grp"), c("panel_c", "panel_r"), fit_type = "Regression", ghost = FALSE),
    res_ov$chart
  )

  # Verify lazy data.frame preserved BEFORE vl_spec() on a multi-row chart
  expect_true(is.data.frame(unclass(c_ts_pts)$data$values))

  specs <- lapply(charts, vl_spec)
  for (sp in specs) .assert_clean_vl6_spec(sp, check_clipped = TRUE)
  .compile_vl6_node(specs)
})

# ── 4. Real Cross-Language Python <-> R Vega-Lite v6 Structural Equality ─────

test_that("R jaspGraphsNg and Python jasp_graphs emit structurally identical Vega-Lite v6 specs across 30 chart families", {
  repo_root <- .find_repo_root()
  py_bin <- if (nzchar(repo_root)) file.path(repo_root, "python", ".venv", "bin", "python") else ""
  skip_if_not(nzchar(py_bin) && file.exists(py_bin), "Workspace Python venv with jasp_graphs not available")

  # Deterministic shared fixture inputs
  x <- seq(-2, 2, length.out = 20L)
  y <- 0.7 * x + sin(x)
  z <- cos(x) * 2.0 + 1.0
  g <- c(rep("A", 10L), rep("B", 10L))
  rids <- 0:19

  t_num <- as.numeric(1:12)
  y_ts <- 10.0 + 0.5 * t_num + sin(t_num)
  mean_ts <- 10.0 + 0.5 * t_num
  lo_ts <- mean_ts - 1.2; hi_ts <- mean_ts + 1.2
  lo80 <- mean_ts - 0.7; hi80 <- mean_ts + 0.7
  t_dates <- sprintf("2025-01-%02d", 1:12)
  date_meta <- list(data_type = "date", display_name = "Day")
  eur_meta <- list(data_type = "decimal", semantic = "currency", currency_code = "EUR")
  rids_ts <- 100:111

  fp_df <- data.frame(
    `__row_id` = 10:33,
    y = vapply(0:23, function(i) 5.0 + 0.4 * i + ((-1)^i) * 0.5, numeric(1L)),
    x_num = vapply(0:23, function(i) 1.0 + 0.5 * i, numeric(1L)),
    x_cat = rep(c("Low", "Mid", "High"), 8L),
    grp = rep(c("G1", "G2"), 12L),
    pan_c = rep(c("Site 1", "Site 2"), 12L),
    pan_r = c(rep("2024", 12L), rep("2025", 12L)),
    y_cat = rep(c("Yes", "No", "Maybe"), 8L),
    subj = sprintf("S%d", (0:23) %% 8L),
    check.names = FALSE, stringsAsFactors = FALSE
  )

  r_charts <- list(
    descriptives_interval = jg_descriptives_interval(c("A", "B"), c(1, 2), c(0.5, 1.5), c(1.5, 2.5)),
    bar_plot              = jg_bar_plot(c("A", "B"), c(1, 2), ci_lower = c(0.5, 1.5), ci_upper = c(1.5, 2.5)),
    pair_bar_ci           = jg_pair_bar("Pre", "Post", 10.0, 12.5, 0.8, 0.9, n = 20L, error_type = "ci"),
    qq_plot               = jg_qq_plot(y, row_ids = rids, y_label = "Standardized Residuals", ci_level = 0.95),
    raincloud_v           = jg_raincloud(g, y, row_ids = rids, horizontal = FALSE),
    raincloud_h           = jg_raincloud(g, y, row_ids = rids, horizontal = TRUE),
    scatter               = jg_scatter(x, y, row_ids = rids, groups = g, regression = TRUE, regression_ci = TRUE, marginal = TRUE),
    box_plot_v            = jg_boxplot(g, y, row_ids = rids, show_violin = TRUE, show_jitter = TRUE),
    box_plot_h            = jg_boxplot(g, y, row_ids = rids, show_violin = TRUE, horizontal = TRUE),
    histogram             = jg_histogram(y, show_density = TRUE, show_rug = TRUE),
    likert_plot           = jg_likert(c("Q1", "Q2"), c("SD", "D", "N", "A", "SA"), matrix(c(10, 15, 25, 30, 20, 5, 10, 20, 40, 25), nrow = 2, byrow = TRUE)),
    pareto_plot           = jg_pareto(c("Bug", "Feat", "Docs"), c(45, 30, 15)),
    pie_plot              = jg_pie(c("A", "B", "C"), c(50, 30, 20)),
    correlation_matrix    = jg_correlation_matrix(data.frame(X = x, Y = y)),
    corr_grid_classic     = jg_correlation_matrix_grid(list(x, y, z), c("X", "Y", "Z"), show_density = TRUE),
    corr_grid_ci          = jg_correlation_matrix_grid(list(x, y), c("X", "Y"), show_density = FALSE, stat_mat = matrix(c(1, 0.7, 0.7, 1), 2, 2), ci_lower_mat = matrix(c(1, 0.5, 0.5, 1), 2, 2), ci_upper_mat = matrix(c(1, 0.9, 0.9, 1), 2, 2)),
    multi_series_interval = jg_multi_series_interval(c("L1", "L2", "L1", "L2"), c(1, 2, 1.5, 2.5), c("S1", "S1", "S2", "S2"), ci_lower = c(0.5, 1.5, 1, 2), ci_upper = c(1.5, 2.5, 2, 3)),
    frequency_bar_dodge   = jg_frequency_bar(c("C1", "C2", "C1", "C2"), c(10, 20, 15, 5), groups = c("G1", "G1", "G2", "G2")),
    heatmap               = jg_heatmap(c("R1", "R2"), c("C1", "C2"), matrix(c(1, -0.5, -0.5, 1), 2, 2, byrow = TRUE)),
    residuals_plot        = jg_residuals_plot(x, y - 0.7 * x, row_ids = rids),
    roc_curve             = jg_roc_curve(c(0, 0.2, 1), c(0, 0.8, 1)),
    scree_plot            = jg_scree_plot(c(3.2, 1.4, 0.8), simulated_eigenvalues = c(1.5, 1.2, 0.9)),
    forest_plot           = jg_forest_plot(c("T1", "T2"), c(1.2, -0.3), c(0.8, -0.6), c(1.6, 0.0)),
    trace_plot            = jg_trace_plot(list(c(1, 2, 1.5), c(0.5, 1.5, 2))),
    bf_pizza              = jg_bf_pizza(10.0),
    prior_and_posterior   = jg_prior_and_posterior(x, exp(-x^2), exp(-(x - 0.5)^2), bf10 = 10.0, median = 0.5, ci_lower = 0.1, ci_upper = 0.9),
    bf_robustness         = jg_bf_robustness(seq(0.1, 1.5, length.out = 10L), seq(1, 10, length.out = 10L)),
    bf_sequential         = jg_bf_sequential(1:10, seq(1, 10, length.out = 10L)),
    marginal_posterior    = jg_marginal_posterior(x, exp(-x^2), point_estimate = 0.0, ci_lower = -1.0, ci_upper = 1.0),
    ts_ribbon_single      = jg_ribbon_line(t_num, mean_ts, lo = lo_ts, hi = hi_ts, obs_y = y_ts, row_ids = rids_ts, hlines = list(12.0), title = "State"),
    ts_ribbon_fan         = jg_ribbon_line(t_num[9:12], mean_ts[9:12], ribbons = list(list(lo_ts[9:12], hi_ts[9:12]), list(lo80[9:12], hi80[9:12])), obs_t = t_num[1:8], obs_y = y_ts[1:8], obs_mode = "both", row_ids = rids_ts[1:8], split_x = 8.0, color_palette = "colorblind"),
    ts_chart_dens         = jg_time_series(t_dates, y_ts, row_ids = rids_ts, is_date = TRUE, time_meta = date_meta, plot_type = "both", distribution = "density", smoother_xy = list(t_dates, mean_ts, lo80, hi80)),
    ts_acf_stem           = jg_acf_pacf(1:6, c(0.7, 0.4, 0.2, -0.1, 0.05, 0.02), ci_upper = 0.25, title = "ACF"),
    ts_lag_ci             = jg_lag_plot(y_ts[1:11], y_ts[2:12], lag = 1L, y_title = "Sales", smoother_xy = list(seq(10, 16, length.out = 10L), seq(10, 16, length.out = 10L), seq(9, 15, length.out = 10L), seq(11, 17, length.out = 10L)), row_ids = rids_ts[2:12], y_meta = eur_meta),
    fp_univ_num           = jg_build_flexplot(fp_df, "y"),
    fp_pan_univ           = jg_build_flexplot(fp_df, "y", paneled_vars = c("pan_c", "pan_r")),
    fp_cat_dv             = jg_build_flexplot(fp_df, "y_cat", c("x_cat"), c("pan_c"), palette = "Nature"),
    fp_4a_cat             = jg_build_flexplot(fp_df, "y", c("x_cat"), intervals = "Standard errors", related = TRUE, pair_ids = fp_df$subj),
    fp_4a_pan             = jg_build_flexplot(fp_df, "y", c("x_cat", "grp"), c("pan_c", "pan_r"), intervals = "Standard deviations", palette = "Nature", ghost = TRUE),
    fp_4b_num             = jg_build_flexplot(fp_df, "y", c("x_num", "grp"), fit_type = "Regression", confidence = TRUE, palette = "AAAS"),
    fp_4b_pan             = jg_build_flexplot(fp_df, "y", c("x_num"), c("pan_c"), fit_type = "Quadratic", confidence = TRUE, ghost = TRUE)
  )

  r_specs <- lapply(r_charts, vl_spec)
  for (nm in names(r_specs)) .assert_clean_vl6_spec(r_specs[[nm]])

  r_json_file <- tempfile(fileext = ".json")
  on.exit(unlink(r_json_file), add = TRUE)
  writeLines(jaspNg::jasp_to_json(r_specs), r_json_file, useBytes = TRUE)

  py_script <- '
import json, sys, numpy as np, polars as pl
import jasp_graphs as jg

x = np.linspace(-2, 2, 20)
y = 0.7 * x + np.sin(x)
z = np.cos(x) * 2.0 + 1.0
g = ["A"]*10 + ["B"]*10
rids = list(range(20))

t_num = np.arange(1, 13, dtype=np.float64)
y_ts = 10.0 + 0.5 * t_num + np.sin(t_num)
mean_ts = 10.0 + 0.5 * t_num
lo_ts = mean_ts - 1.2
hi_ts = mean_ts + 1.2
lo80 = mean_ts - 0.7
hi80 = mean_ts + 0.7
t_dates = [f"2025-01-{1+i:02d}" for i in range(12)]
date_meta = {"data_type": "date", "display_name": "Day"}
eur_meta = {"data_type": "decimal", "semantic": "currency", "currency_code": "EUR"}
rids_ts = list(range(100, 112))

fp_df = pl.DataFrame({
    "__row_id": list(range(10, 34)),
    "y": [5.0 + 0.4 * i + ((-1)**i) * 0.5 for i in range(24)],
    "x_num": [1.0 + 0.5 * i for i in range(24)],
    "x_cat": ["Low", "Mid", "High"] * 8,
    "grp": ["G1", "G2"] * 12,
    "pan_c": ["Site 1", "Site 2"] * 12,
    "pan_r": ["2024"] * 12 + ["2025"] * 12,
    "y_cat": ["Yes", "No", "Maybe"] * 8,
    "subj": [f"S{i % 8}" for i in range(24)],
})

py_charts = {
    "descriptives_interval": jg.descriptives_interval(["A","B"], [1.0,2.0], [0.5,1.5], [1.5,2.5]),
    "bar_plot": jg.bar_plot(["A","B"], [1.0,2.0], ci_lower=[0.5,1.5], ci_upper=[1.5,2.5]),
    "pair_bar_ci": jg.pair_bar_chart("Pre", "Post", 10.0, 12.5, 0.8, 0.9, n=20, error_type="ci"),
    "qq_plot": jg.qq_plot(y, row_ids=rids, y_label="Standardized Residuals", ci_level=0.95),
    "raincloud_v": jg.raincloud(g, y, row_ids=rids, horizontal=False),
    "raincloud_h": jg.raincloud(g, y, row_ids=rids, horizontal=True),
    "scatter": jg.scatter(x, y, row_ids=rids, groups=g, add_regression=True, show_ci=True, marginal=True),
    "box_plot_v": jg.box_plot(g, y, row_ids=rids, show_violin=True, show_jitter=True),
    "box_plot_h": jg.box_plot(g, y, row_ids=rids, show_violin=True, horizontal=True),
    "histogram": jg.histogram(y, show_density_curve=True, show_rug=True),
    "likert_plot": jg.likert_plot(["Q1","Q2"], ["SD","D","N","A","SA"], [[10,15,25,30,20],[5,10,20,40,25]]),
    "pareto_plot": jg.pareto_plot(["Bug","Feat","Docs"], [45,30,15]),
    "pie_plot": jg.pie_plot(["A","B","C"], [50,30,20]),
    "correlation_matrix": jg.correlation_matrix({"X": x, "Y": y}),
    "corr_grid_classic": jg.correlation_matrix_grid([x, y, z], ["X", "Y", "Z"], show_density=True),
    "corr_grid_ci": jg.correlation_matrix_grid([x, y], ["X", "Y"], show_density=False, stat_mat=np.array([[1.0, 0.7],[0.7, 1.0]]), ci_lower_mat=np.array([[1.0, 0.5],[0.5, 1.0]]), ci_upper_mat=np.array([[1.0, 0.9],[0.9, 1.0]])),
    "multi_series_interval": jg.multi_series_interval(["L1","L2","L1","L2"], [1,2,1.5,2.5], ["S1","S1","S2","S2"], ci_lower=[0.5,1.5,1,2], ci_upper=[1.5,2.5,2,3]),
    "frequency_bar_dodge": jg.frequency_bar(["C1","C2","C1","C2"], [10,20,15,5], groups=["G1","G1","G2","G2"]),
    "heatmap": jg.heatmap(["R1","R2"], ["C1","C2"], [[1.0,-0.5],[-0.5,1.0]]),
    "residuals_plot": jg.residuals_plot(x, y - 0.7*x, row_ids=rids),
    "roc_curve": jg.roc_curve([0,0.2,1], [0,0.8,1]),
    "scree_plot": jg.scree_plot([3.2,1.4,0.8], simulated_eigenvalues=[1.5,1.2,0.9]),
    "forest_plot": jg.forest_plot(["T1","T2"], [1.2,-0.3], [0.8,-0.6], [1.6,0.0]),
    "trace_plot": jg.trace_plot([[1,2,1.5],[0.5,1.5,2]]),
    "bf_pizza": jg.bf_pizza(10.0),
    "prior_and_posterior": jg.prior_and_posterior(x, np.exp(-x**2), np.exp(-(x-0.5)**2), bf10=10.0, median=0.5, ci_lower=0.1, ci_upper=0.9),
    "bf_robustness": jg.bf_robustness(np.linspace(0.1,1.5,10), np.linspace(1,10,10)),
    "bf_sequential": jg.bf_sequential(list(range(1,11)), np.linspace(1,10,10)),
    "marginal_posterior": jg.marginal_posterior(x, np.exp(-x**2), point_estimate=0.0, ci_lower=-1.0, ci_upper=1.0),
    "ts_ribbon_single": jg.ribbon_line_chart(t_num, mean_ts, lo=lo_ts, hi=hi_ts, obs_y=y_ts, row_ids=rids_ts, hlines=[12.0], title="State"),
    "ts_ribbon_fan": jg.ribbon_line_chart(t_num[8:], mean_ts[8:], ribbons=[(lo_ts[8:], hi_ts[8:]), (lo80[8:], hi80[8:])], obs_t=t_num[:8], obs_y=y_ts[:8], obs_mode="both", row_ids=rids_ts[:8], split_x=8.0, color_palette="colorblind"),
    "ts_chart_dens": jg.time_series_chart(t_dates, y_ts, row_ids=rids_ts, is_date=True, time_meta=date_meta, plot_type="both", distribution="density", smoother_xy=(t_dates, mean_ts, lo80, hi80)),
    "ts_acf_stem": jg.acf_pacf_chart(np.arange(1, 7), [0.7, 0.4, 0.2, -0.1, 0.05, 0.02], ci_upper=0.25, title="ACF"),
    "ts_lag_ci": jg.lag_plot_chart(y_ts[:-1], y_ts[1:], lag=1, y_title="Sales", smoother_xy=(np.linspace(10, 16, 10), np.linspace(10, 16, 10), np.linspace(9, 15, 10), np.linspace(11, 17, 10)), row_ids=rids_ts[1:], y_meta=eur_meta),
    "fp_univ_num": jg.build_flexplot_chart(fp_df, "y"),
    "fp_pan_univ": jg.build_flexplot_chart(fp_df, "y", paneled_vars=["pan_c", "pan_r"]),
    "fp_cat_dv": jg.build_flexplot_chart(fp_df, "y_cat", ["x_cat"], ["pan_c"], palette="Nature"),
    "fp_4a_cat": jg.build_flexplot_chart(fp_df, "y", ["x_cat"], intervals="Standard errors", related=True, pair_ids=fp_df["subj"].to_list()),
    "fp_4a_pan": jg.build_flexplot_chart(fp_df, "y", ["x_cat", "grp"], ["pan_c", "pan_r"], intervals="Standard deviations", palette="Nature", ghost=True),
    "fp_4b_num": jg.build_flexplot_chart(fp_df, "y", ["x_num", "grp"], fit_type="Regression", confidence=True, palette="AAAS"),
    "fp_4b_pan": jg.build_flexplot_chart(fp_df, "y", ["x_num"], ["pan_c"], fit_type="Quadratic", confidence=True, ghost=True),
}

with open(sys.argv[1], "r", encoding="utf-8") as fh:
    r_specs = json.load(fh)

def norm_spec(sp):
    if not isinstance(sp, dict):
        return sp
    res = {}
    for k in ("mark", "width", "height", "spacing", "resolve", "title"):
        if k in sp:
            v = sp[k]
            if k == "mark" and isinstance(v, str):
                v = {"type": v}
            res[k] = v
    if "encoding" in sp:
        enc = {}
        for ck, cv in sp["encoding"].items():
            if isinstance(cv, dict):
                cv2 = dict(cv)
                if "condition" in cv2 and isinstance(cv2["condition"], list) and len(cv2["condition"]) == 1:
                    cv2["condition"] = cv2["condition"][0]
                enc[ck] = cv2
            else:
                enc[ck] = cv
        res["encoding"] = enc
    for comp in ("layer", "vconcat", "hconcat"):
        if comp in sp:
            res[comp] = [norm_spec(c) for c in sp[comp]]
    return res

def collect_params(sp):
    found = []
    if isinstance(sp, dict):
        for p in sp.get("params", []):
            if isinstance(p, dict) and p.get("name"):
                found.append((p["name"], p.get("select", {}).get("type"), tuple(p.get("select", {}).get("fields", []))))
        for v in sp.values():
            found.extend(collect_params(v))
    elif isinstance(sp, list):
        for el in sp:
            found.extend(collect_params(el))
    return sorted(set(found))

def diff_obj(a, b, path=""):
    diffs = []
    if type(a) != type(b):
        if isinstance(a, (int, float)) and isinstance(b, (int, float)):
            if abs(a - b) > 1e-6:
                diffs.append(f"{path}: py={a!r} vs r={b!r}")
            return diffs
        diffs.append(f"{path}: py={a!r} vs r={b!r}")
        return diffs
    if isinstance(a, dict):
        for k in sorted(set(a.keys()) | set(b.keys())):
            if k not in a:
                diffs.append(f"{path}.{k}: ONLY in R: {b[k]!r}")
            elif k not in b:
                diffs.append(f"{path}.{k}: ONLY in Py: {a[k]!r}")
            else:
                diffs.extend(diff_obj(a[k], b[k], f"{path}.{k}"))
    elif isinstance(a, list):
        if len(a) != len(b):
            diffs.append(f"{path}: len py={len(a)} vs r={len(b)}")
        else:
            for i, (ai, bi) in enumerate(zip(a, b)):
                diffs.extend(diff_obj(ai, bi, f"{path}[{i}]"))
    elif isinstance(a, (int, float)):
        if abs(a - b) > 1e-6:
            diffs.append(f"{path}: py={a!r} vs r={b!r}")
    else:
        if a != b:
            diffs.append(f"{path}: py={a!r} vs r={b!r}")
    return diffs

failures = []
for name, pch in py_charts.items():
    p_raw = pch.to_dict()
    r_raw = r_specs[name]
    d = diff_obj(norm_spec(p_raw), norm_spec(r_raw), name)
    p_params = collect_params(p_raw)
    r_params = collect_params(r_raw)
    if p_params != r_params:
        d.append(f"{name}.params: py={p_params!r} vs r={r_params!r}")
    if d:
        failures.append((name, d))

if failures:
    for name, d in failures:
        print(f"MISMATCH {name}:", file=sys.stderr)
        for line in d[:10]:
            print(" ", line, file=sys.stderr)
    sys.exit(1)
print(f"PARITY_OK:{len(py_charts)}")
'
  py_file <- tempfile(fileext = ".py")
  on.exit(unlink(py_file), add = TRUE)
  writeLines(py_script, py_file, useBytes = TRUE)

  res <- system2(py_bin, c(py_file, r_json_file), stdout = TRUE, stderr = TRUE)
  status <- attr(res, "status")
  if (is.null(status)) status <- 0L
  expect_equal(status, 0L, info = paste(res, collapse = "\n"))
  expect_true(any(grepl(sprintf("PARITY_OK:%d", length(r_charts)), res, fixed = TRUE)), info = paste(res, collapse = "\n"))

  # Also validate all 41 parity specs through strict Node vega-lite@6 + vega.parse()
  .compile_vl6_node(r_specs)
})
