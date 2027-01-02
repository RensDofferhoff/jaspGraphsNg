test_that("all 9 canonical jg_* charts produce valid neo-v2 plot documents and Arrow sidecars", {
  td <- tempfile("jasp_graphs_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  old_min <- Sys.getenv("JASP_PLOT_ARROW_MIN_ROWS", unset = NA_character_)
  Sys.setenv(JASP_PLOT_ARROW_MIN_ROWS = "20")
  on.exit({
    if (is.na(old_min)) Sys.unsetenv("JASP_PLOT_ARROW_MIN_ROWS")
    else Sys.setenv(JASP_PLOT_ARROW_MIN_ROWS = old_min)
  }, add = TRUE)

  set.seed(123)
  y_vals <- c(stats::rnorm(25, 10, 2), stats::rnorm(25, 12, 2))
  g_vals <- c(rep("Control", 25), rep("Treatment", 25))
  x_vals <- stats::rnorm(50)
  rids   <- seq.int(0L, 49L)

  rep <- jaspNg::jasp_report(output_dir = td)

  rep$plot("p_desc", "Descriptives", jg_descriptives_interval(
    groups = c("Control", "Treatment"),
    estimates = c(10.1, 12.2), ci_lower = c(9.3, 11.4), ci_upper = c(10.9, 13.0),
    group_label = "Group", value_label = "Score"
  ))

  rep$plot("p_bar", "Bar", jg_bar_plot(
    groups = c("Control", "Treatment"),
    estimates = c(10.1, 12.2), ci_lower = c(9.3, 11.4), ci_upper = c(10.9, 13.0)
  ))

  rep$plot("p_qq", "QQ", jg_qq_plot(y_vals, row_ids = rids, ci_level = 0.95))
  rep$plot("p_rc_v", "Raincloud Vertical", jg_raincloud(g_vals, y_vals, row_ids = rids))
  rep$plot("p_rc_h", "Raincloud Horizontal", jg_raincloud(g_vals, y_vals, row_ids = rids, horizontal = TRUE))
  rep$plot("p_sc", "Scatter", jg_scatter(x_vals, y_vals, row_ids = rids, groups = g_vals, regression = TRUE, marginal = TRUE))

  x_grid <- seq(-3, 3, length.out = 60)
  rep$plot("p_pizza", "BF Pizza", jg_bf_pizza(14.5))
  rep$plot("p_pp", "Prior and Posterior", jg_prior_and_posterior(
    x = x_grid,
    prior_density = stats::dcauchy(x_grid, scale = sqrt(0.5)),
    posterior_density = stats::dnorm(x_grid, mean = 0.65, sd = 0.25),
    bf10 = 14.5, median = 0.65, ci_lower = 0.16, ci_upper = 1.14
  ))
  r_grid <- seq(0.1, 1.5, length.out = 25)
  bf_grid <- 2 + 12 * exp(-((r_grid - 0.7) / 0.5)^2)
  rep$plot("p_rob", "Robustness", jg_bf_robustness(r_grid, bf_grid))
  rep$plot("p_seq", "Sequential", jg_bf_sequential(seq_len(20L), exp(seq(-0.5, 3.0, length.out = 20L))))

  doc <- rep$to_document()
  jaspNg::expect_valid_document(doc)
  expect_equal(length(doc$nodes), 10L)

  # Plots with >20 rows (QQ, Raincloud, Scatter, Prior/Posterior) must externalize Arrow sidecars!
  qq_node <- doc$nodes[[3L]]
  expect_true(isTRUE(qq_node$selectable))
  expect_equal(qq_node$spec$layer[[3L]]$data$format$type, "arrow")
  expect_true(file.exists(file.path(td, qq_node$spec$layer[[3L]]$data$url)))

  # Scatter marginal areas must be unstacked (stack = NULL), with right marginal split into area + ordered line
  sc_node <- doc$nodes[[6L]]
  expect_true(isTRUE(sc_node$selectable))
  expect_null(sc_node$spec$vconcat[[1L]]$encoding$y$stack)
  right_layers <- sc_node$spec$vconcat[[2L]]$hconcat[[2L]]$layer
  expect_equal(length(right_layers), 2L)
  expect_null(right_layers[[1L]]$encoding$x$stack)
  expect_null(right_layers[[1L]]$encoding$order)
  expect_equal(right_layers[[2L]]$encoding$order$field, "v")
})

test_that("Bayesian evidence helpers match JASP semantics and handle overflow/underflow", {
  expect_equal(jg_hypothesis_labels("greater"), c("H\u208a", "H\u2080"))
  expect_equal(jg_bf_symbol("BF01", "two-sided"), "BF\u2080\u2081")
  expect_equal(jg_bf_posterior_probs(Inf), c(1.0, 0.0))
  expect_equal(jg_bf_posterior_probs(0.0), c(0.0, 1.0))
  expect_equal(jg_bf_posterior_probs(3.0), c(0.75, 0.25))
  expect_equal(jg_jeffreys_evidence_label(15.0), "Strong for H\u2081")
  expect_equal(jg_jeffreys_evidence_label(0.05), "Strong for H\u2080")
  expect_equal(jg_format_bf_text(Inf), "\u221e")
})

test_that("jg_render_custom_plot writes content-addressed SVG/PNG assets cleanly", {
  td <- tempfile("jasp_cplot_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  res <- jg_render_custom_plot(function() {
    graphics::plot(1:10, (1:10)^2, main = "Custom Base Plot")
  }, prefix = "quad", output_dir = td)

  expect_true(file.exists(res$path))
  expect_gt(file.info(res$path)$size, 100)
  expect_equal(nchar(res$recipe_key), 64L)
  expect_true(res$format %in% c("svg", "png"))

  rep <- jaspNg::jasp_report(output_dir = td)
  rep$custom_plot("plots/custom_quad", "Quadratic", asset = res$asset, recipe_key = res$recipe_key)
  jaspNg::expect_valid_document(rep$to_document())
})

test_that("jg_histogram emits binned vertical bars with optional density and rug", {
  set.seed(7)
  x <- stats::rnorm(80)
  h_plain <- jg_histogram(x, x_label = "Score")
  expect_true(isTRUE(h_plain$encoding$x$bin$binned))
  expect_equal(h_plain$encoding$x2$field, "bin_end")
  expect_equal(h_plain$encoding$y$title, "Counts")

  h_full <- jg_histogram(x, x_label = "Score", show_density = TRUE, show_rug = TRUE)
  expect_equal(length(h_full$layer), 3L)
  expect_true(isTRUE(h_full$layer[[1L]]$encoding$x$bin$binned))
  expect_equal(h_full$layer[[1L]]$encoding$y$title, "Density")
})

test_that("jg_boxplot builds full-width box, whisker caps, median rule, symmetric violin, outliers, and jitter", {
  set.seed(11)
  vals <- c(stats::rnorm(40, 0, 1), 6.5, stats::rnorm(40, 1.5, 1), -5.0)
  grps <- c(rep("A", 41), rep("B", 41))
  spec <- jg_boxplot(
    groups = grps, values = vals,
    group_label = "Group", value_label = "Y",
    show_box = TRUE, show_violin = TRUE, show_jitter = FALSE,
    label_outliers = TRUE, use_color_palette = TRUE
  )
  expect_gte(length(spec$layer), 7L)
  # Box rect layer spans g_idx +/- 0.09 (width = 0.18) when violin is shown
  rect_layer <- Filter(function(l) identical(l$mark$type, "rect"), spec$layer)[[1L]]
  widths <- as.numeric(rect_layer$data$values$pos_hi) - as.numeric(rect_layer$data$values$pos_lo)
  expect_equal(widths, c(0.18, 0.18), tolerance = 1e-6)
  # Explicit use_color_palette = FALSE disables palette even if color_palette name is passed
  spec_nopal <- vl_spec(jg_boxplot(groups = grps, values = vals, use_color_palette = FALSE, color_palette = "colorblind"))
  rect_nopal <- Filter(function(l) identical(l$mark$type, "rect"), spec_nopal$layer)[[1L]]
  expect_equal(rect_nopal$encoding$color$value, "#94a3b8")
  # Jitter variant
  spec_j <- jg_boxplot(groups = grps, values = vals, show_box = TRUE, show_jitter = TRUE)
  expect_gte(length(spec_j$layer), 6L)
})

test_that("all promoted diagnostics, Likert, Pareto, Pie, SPLOM, and upgraded charts compile cleanly in VL6", {
  set.seed(77)
  x <- stats::rnorm(50)
  y <- 0.7 * x + stats::rnorm(50, 0, 0.5)
  z <- stats::rnorm(50, 5, 2)
  rids <- seq.int(0L, 49L)

  # 1. Upgraded Bayesian & Descriptives features
  theta <- seq(0.01, 0.99, length.out = 50)
  pp_binom <- jg_prior_and_posterior(
    theta, rep(1, 50), 6 * theta * (1 - theta),
    bf10 = 3.5, median = 0.52, ci_lower = 0.25, ci_upper = 0.78,
    null_x = 0.5, median_prefix = "median \u03b8", parameter_label = "Proportion \u03b8"
  )
  pp_json <- jaspNg::jasp_to_json(vl_spec(pp_binom))
  expect_true(grepl("Prior at 0.5", pp_json, fixed = TRUE))
  expect_true(grepl("median \u03b8 = 0.520", pp_json, fixed = TRUE))

  # show_pizza = FALSE must NOT error on jg_bf_robustness / jg_bf_sequential
  rob_nopizza <- jg_bf_robustness(seq(0.1, 1.5, length.out = 10), seq(1, 5, length.out = 10), show_pizza = FALSE)
  seq_nopizza <- jg_bf_sequential(1:10, seq(1, 5, length.out = 10), show_pizza = FALSE)
  expect_true(!is.null(unclass(rob_nopizza)$layer))
  expect_true(!is.null(unclass(seq_nopizza)$layer))

  # selectable = FALSE omits _row_id cleanly across qq/raincloud/scatter/boxplot
  expect_false(grepl("_row_id", jaspNg::jasp_to_json(vl_spec(jg_qq_plot(x, selectable = FALSE))), fixed = TRUE))
  expect_false(grepl("_row_id", jaspNg::jasp_to_json(vl_spec(jg_raincloud(c(rep("Z", 25), rep("A", 25)), x, group_order = c("Z", "A"), color_palette = "colorblind", selectable = FALSE))), fixed = TRUE))
  expect_false(grepl("_row_id", jaspNg::jasp_to_json(vl_spec(jg_scatter(x, y, selectable = FALSE))), fixed = TRUE))
  expect_false(grepl("_row_id", jaspNg::jasp_to_json(vl_spec(jg_boxplot(c(rep("Z", 25), rep("A", 25)), x, group_order = c("Z", "A"), color_palette = "colorblindAlt", selectable = FALSE, show_jitter = TRUE))), fixed = TRUE))

  # Default Q-Q y_label says "Standardized sample quantiles"
  qq_def <- vl_spec(jg_qq_plot(x))
  expect_equal(qq_def$layer[[1L]]$encoding$y$title, "Standardized sample quantiles")

  # 2. All 10 promoted standard charts
  specs <- list(
    vl_spec(pp_binom),
    vl_spec(rob_nopizza),
    vl_spec(seq_nopizza),
    vl_spec(jg_heatmap(c("A", "B"), c("X", "Y"), matrix(c(1.0, -0.45, -0.45, 1.0), 2, 2), value_label = "r", domain = c(-1, 1))),
    vl_spec(jg_heatmap(c("s1", "s2"), c("m1", "m2"), matrix(c(0.1, 1.0, 3.5, 45.0), 2, 2), value_label = "BF10", log_scale = TRUE)),
    vl_spec(jg_residuals_plot(x, y - 0.7 * x, row_ids = rids)),
    vl_spec(jg_residuals_plot(x, y - 0.7 * x, selectable = FALSE)),
    vl_spec(jg_roc_curve(c(0, 0.2, 0.6, 1), c(0, 0.72, 0.93, 1))),
    vl_spec(jg_roc_curve(curves = list(M1 = list(x = c(0, 0.2, 1), y = c(0, 0.75, 1)), M2 = list(x = c(0, 0.3, 1), y = c(0, 0.85, 1))))),
    vl_spec(jg_scree_plot(c(3.2, 1.4, 0.8, 0.4), simulated_eigenvalues = c(1.5, 1.2, 0.9, 0.6))),
    vl_spec(jg_forest_plot(c("Intercept", "Age", "Treatment"), c(1.2, -0.35, 0.85), c(0.8, -0.6, 0.4), c(1.6, -0.1, 1.3), groups = c("Base", "Cov", "Fac"))),
    vl_spec(jg_trace_plot(list(stats::rnorm(40, 0.5, 0.1), stats::rnorm(40, 0.5, 0.1)))),
    vl_spec(jg_likert(c("Q1", "Q2"), c("SD", "D", "N", "A", "SA"), matrix(c(10, 15, 25, 30, 20, 5, 10, 20, 40, 25), nrow = 2, byrow = TRUE), color_palette = "colorblind")),
    vl_spec(jg_pareto(c("Bug", "Feature", "Docs", "Other"), c(45, 30, 15, 10))),
    vl_spec(jg_pie(c("A", "B", "C"), c(50, 30, 20), color_palette = "viridis")),
    vl_spec(jg_correlation_matrix(data.frame(X = x, Y = y, Z = z))),
    vl_spec(jg_boxplot(c(rep("Zebra", 25), rep("Alpha", 25)), x, group_order = c("Zebra", "Alpha"), color_palette = "colorblind", show_violin = TRUE, show_jitter = TRUE)),
    vl_spec(jg_scatter(x, y, groups = c(rep("Z", 25), rep("A", 25)), group_order = c("Z", "A"), color_palette = "ggplot2", regression = TRUE, marginal = TRUE))
  )

  # Verify strict Node Vega-Lite v6 + Vega compile (0 errors / 0 warnings)
  find_web_nm <- function(start) {
    cur <- normalizePath(start, mustWork = FALSE)
    for (i in seq_len(7L)) {
      cand <- file.path(cur, "web", "node_modules")
      if (dir.exists(cand)) return(cand)
      parent <- dirname(cur)
      if (identical(parent, cur)) break
      cur <- parent
    }
    ""
  }
  web_nm <- find_web_nm(getwd())
  node_bin <- Sys.which("node")
  vl_dirs <- if (nzchar(web_nm)) {
    c(
      Sys.glob(file.path(web_nm, "*", "node_modules", "vega-lite")),
      Sys.glob(file.path(web_nm, ".pnpm", "*", "node_modules", "vega-lite")),
      file.path(web_nm, "vega-lite")
    )
  } else {
    character(0)
  }
  vl_dirs <- vl_dirs[dir.exists(vl_dirs)]
  if (nzchar(node_bin) && length(vl_dirs) > 0L) {
    v6 <- vl_dirs[grepl("vega-lite@6", vl_dirs, fixed = TRUE)]
    node_mods <- dirname(if (length(v6) > 0L) v6[1L] else vl_dirs[1L])
    tf <- tempfile(fileext = ".json")
    on.exit(unlink(tf), add = TRUE)
    writeLines(jaspNg::jasp_to_json(I(specs)), tf, useBytes = TRUE)
    js <- paste(
      '(async () => {',
      '  const fs = require("fs"), path = require("path"), { pathToFileURL } = require("url");',
      '  const nm = process.env.NODE_PATH;',
      '  const vl = await import(pathToFileURL(path.join(nm, "vega-lite/build/index.js")).href);',
      '  const vm = await import(pathToFileURL(path.join(nm, "vega/build/vega.module.js")).href);',
      '  const vega = vm.default && vm.default.parse ? vm.default : vm;',
      '  const specs = JSON.parse(fs.readFileSync(process.argv[2], "utf8"));',
      '  let errs = 0, warns = 0;',
      '  for (let i = 0; i < specs.length; i++) {',
      '    const logger = { level: () => 4, warn: (...a) => { warns++; console.error("WARN", i, ...a); }, error: (...a) => { errs++; console.error("ERR", i, ...a); }, info: () => {}, debug: () => {} };',
      '    const c = vl.compile(specs[i], { logger });',
      '    vega.parse(c.spec);',
      '  }',
      '  console.log("VL6_OK:" + specs.length);',
      '  if (errs > 0 || warns > 0) process.exit(1);',
      '})();',
      sep = "\n"
    )
    js_file <- tempfile(fileext = ".cjs")
    on.exit(unlink(js_file), add = TRUE)
    writeLines(js, js_file, useBytes = TRUE)
    res <- system2(node_bin, c(js_file, tf), env = paste0("NODE_PATH=", node_mods), stdout = TRUE, stderr = TRUE)
    status <- attr(res, "status") %||% 0L
    expect_equal(status, 0L, info = paste(res, collapse = "\n"))
    expect_true(any(grepl("VL6_OK:18", res, fixed = TRUE)), info = paste(res, collapse = "\n"))
  }
})

test_that("jg_pretty_breaks and jg_histogram_bin_edges match Classic JASP / R pretty", {
  expect_equal(jg_pretty_breaks(-3.024, 2.179, n = 7L, min_n = 1L), seq(-4, 3, by = 1))
  expect_equal(jg_pretty_breaks(-2.337, 3.356, n = 7L, min_n = 1L), seq(-3, 4, by = 1))

  x <- seq(-3.024, 2.179, length.out = 42L)
  for (m in c("sturges", "scott", "doane", "fd")) {
    res <- jg_histogram_bin_edges(x, bin_width_type = m)
    expect_false(res$capped)
    expect_lte(res$edges[1L], min(x))
    expect_gte(res$edges[length(res$edges)], max(x))
  }
  res_m <- jg_histogram_bin_edges(x, bin_width_type = "manual", manual_bins = 10L)
  expect_false(res_m$capped)
  expect_equal(length(res_m$edges), 11L)
  expect_equal(res_m$edges[1L], min(x))
  expect_equal(res_m$edges[length(res_m$edges)], max(x))

  extreme <- c(seq(0, 1e-4, length.out = 500L), 1e6)
  res_fd <- jg_histogram_bin_edges(extreme, bin_width_type = "fd")
  expect_true(res_fd$capped)
  expect_equal(length(res_fd$edges), 10001L)
})

test_that("jg_bf_incl_symbol and NaN-safe log-space jg_bf_display_value match jasp-graphs", {
  expect_equal(jg_bf_incl_symbol("BF10"), "BF\u1d62\u2099c\u2097")
  expect_equal(jg_bf_incl_symbol("BF01"), "BF\u2091\u2093c\u2097")
  expect_equal(jg_bf_incl_symbol("LogBF10"), "log(BF\u1d62\u2099c\u2097)")

  expect_true(is.na(jg_bf_display_value(NA_real_, "BF10", allow_nan = TRUE)))
  expect_error(jg_bf_display_value(NA_real_, "BF10", allow_nan = FALSE))
  expect_equal(jg_bf_display_value(NA_real_, "BF10", log_bf10 = log(5)), 5, tolerance = 1e-12)
  expect_equal(jg_bf_display_value(NA_real_, "BF01", log_bf10 = log(5)), 0.2, tolerance = 1e-12)
  expect_equal(jg_bf_display_value(Inf, "LogBF10", log_bf10 = 1500), 1500)
  expect_equal(jg_bf_display_value(Inf, "BF01", log_bf10 = 1500), 0.0)
  expect_equal(jg_bf_display_value(0.0, "BF01", log_bf10 = -1500), Inf)
})

test_that("raincloud 3*bw KDE tails, BF sequential Anecdotal centering, and Q-Q ref-line clamping hold", {
  # 1. Raincloud KDE tails extend by 3 * jg_bw_nrd0 beyond [min, max] and taper smoothly to ~0
  set.seed(2027)
  g1 <- stats::rnorm(20, 250, 22)
  g2 <- stats::rnorm(20, 230, 30)
  rc_v <- jg_raincloud(c(rep("Zebra", 20L), rep("Alpha", 20L)), c(g1, g2), group_order = c("Zebra", "Alpha"))
  kde_df <- unclass(rc_v)$layer[[1L]]$data$values
  for (pair in list(list("Zebra", g1), list("Alpha", g2))) {
    sub <- kde_df[kde_df$group == pair[[1L]], , drop = FALSE]
    arr <- pair[[2L]]
    bw <- jg_bw_nrd0(arr)
    expect_equal(nrow(sub), 128L)
    expect_equal(sub$value[1L], min(arr) - 3.0 * bw, tolerance = 1e-9)
    expect_equal(sub$value[nrow(sub)], max(arr) + 3.0 * bw, tolerance = 1e-9)
    expect_lt((sub$pos_top[1L] - sub$pos_base[1L]) / 0.34, 0.01)
    expect_lt((sub$pos_top[nrow(sub)] - sub$pos_base[nrow(sub)]) / 0.34, 0.01)
  }
  expect_equal(unclass(rc_v)$layer[[1L]]$encoding$y$scale$nice, 5L)
  expect_equal(unclass(rc_v)$layer[[1L]]$encoding$y$axis$tickCount, 5L)

  rc_h <- jg_raincloud(rep("pair_a - pair_b", 16L), stats::rnorm(16, -1.8, 1.1), horizontal = TRUE)
  expect_equal(unclass(rc_h)$layer[[1L]]$encoding$x$scale$nice, 5L)
  expect_equal(unclass(rc_h)$layer[[1L]]$encoding$x$axis$tickCount, 5L)

  # 2. BF sequential Jeffreys labels sit at true band midpoints (sqrt(1/3), sqrt(3)) with baseline = "middle"
  th_bf10 <- jg_jeffreys_thresholds_df(0.6989, 8.5e7, bf_type = "BF10", hypothesis = "two-sided")$labels
  expect_equal(th_bf10$y[th_bf10$evidence == "Anecdotal (H\u2081)"], sqrt(3.0), tolerance = 1e-12)
  expect_equal(th_bf10$y[th_bf10$evidence == "Anecdotal (H\u2080)"], sqrt(1.0 / 3.0), tolerance = 1e-12)

  th_bf01 <- jg_jeffreys_thresholds_df(3.6e-9, 1.307, bf_type = "BF01", hypothesis = "greater")$labels
  expect_equal(th_bf01$y[th_bf01$evidence == "Anecdotal (H\u2080)"], sqrt(3.0), tolerance = 1e-12)
  expect_equal(th_bf01$y[th_bf01$evidence == "Anecdotal (H\u208a)"], sqrt(1.0 / 3.0), tolerance = 1e-12)

  th_log <- jg_jeffreys_thresholds_df(-0.35, 2.0, bf_type = "LogBF10", hypothesis = "two-sided")$labels
  expect_equal(th_log$y[th_log$evidence == "Anecdotal (H\u2081)"], 0.5 * log(3.0), tolerance = 1e-12)
  expect_equal(th_log$y[th_log$evidence == "Anecdotal (H\u2080)"], -0.5 * log(3.0), tolerance = 1e-12)

  seq_bf10 <- jg_bf_sequential(2:60, exp(seq(log(0.7), log(8.5e7), length.out = 59L)), bf_type = "BF10")
  seq_bf01 <- jg_bf_sequential(1:60, exp(seq(log(0.76), log(2.8e8), length.out = 60L)), bf_type = "BF01", hypothesis = "greater")
  for (ch in list(seq_bf10, seq_bf01)) {
    text_layers <- Filter(function(ly) is.list(ly$mark) && identical(ly$mark$type, "text"), unclass(ch)$vconcat[[2L]]$layer)
    expect_equal(length(text_layers), 1L)
    expect_equal(text_layers[[1L]]$mark$baseline, "middle")
  }

  # 3. Q-Q reference line clamped strictly to [min(theo), max(theo)] despite extreme outlier
  outlier_vals <- c(-0.87, -0.68, -0.61, -0.53, -0.51, -0.45, -0.34, -0.28, -0.23, -0.20, -0.02, 0.06, 0.32, 0.39, 0.64, 3.42)
  qq_out <- jg_qq_plot(outlier_vals, standardize = FALSE, ci_level = 0.95)
  ref_df <- unclass(qq_out)$layer[[2L]]$data$values
  pts_df <- unclass(qq_out)$layer[[3L]]$data$values
  expect_equal(ref_df$x[1L], min(pts_df$theoretical), tolerance = 1e-12)
  expect_equal(ref_df$x[2L], max(pts_df$theoretical), tolerance = 1e-12)
  expect_lt(ref_df$x[2L], 2.0)
  expect_equal(unclass(qq_out)$layer[[3L]]$encoding$x$scale$nice, 5L)
  expect_equal(unclass(qq_out)$layer[[3L]]$encoding$y$scale$nice, 5L)
  expect_equal(unclass(qq_out)$layer[[3L]]$encoding$y$axis$tickCount, 5L)
})
