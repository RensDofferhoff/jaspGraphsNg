# Comprehensive unit tests and strict Node vega-lite@6.5.0 + vega.parse()
# compilation tests for all 9 new canonical builders (12 exported functions)
# and 3 backwards-compatible upgrades in `jaspGraphsNg`.

.new_find_repo_root <- function(start = getwd()) {
  cur <- normalizePath(start, mustWork = FALSE)
  for (i in seq_len(8L)) {
    if (dir.exists(file.path(cur, "web", "node_modules"))) return(cur)
    parent <- dirname(cur)
    if (identical(parent, cur)) break
    cur <- parent
  }
  ""
}

.new_find_vl6_node_modules <- function(repo_root) {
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

.assert_spec_invariants <- function(spec, name = "", check_clipped = TRUE) {
  json_txt <- jaspNg::jasp_to_json(spec)
  testthat::expect_false(grepl("jasp_zoom", json_txt, fixed = TRUE), info = paste(name, "must never emit jasp_zoom"))
  testthat::expect_false(grepl("\\bNaN\\b", json_txt, perl = TRUE), info = paste(name, "must never emit raw NaN"))
  testthat::expect_equal(spec[["$schema"]], "https://vega.github.io/schema/vega-lite/v6.json", info = name)

  forbidden_theme <- c(
    "labelColor", "titleColor", "gridColor", "domainColor", "tickColor",
    "labelFont", "titleFont", "titleFontSize", "background", "config"
  )
  clipped_marks <- c("line", "area", "circle", "point", "tick", "rule")
  walk <- function(obj) {
    if (!is.list(obj)) return(invisible(NULL))
    nms <- names(obj)
    if (!is.null(nms)) {
      leaked <- intersect(nms, forbidden_theme)
      testthat::expect_equal(length(leaked), 0L, info = paste(name, "leaked theme keys:", paste(leaked, collapse = ", ")))
      if (isTRUE(check_clipped) && "mark" %in% nms) {
        mk <- obj$mark
        if (is.character(mk) && length(mk) == 1L) {
          testthat::expect_false(mk %in% clipped_marks, info = paste(name, "unclipped mark:", mk))
        } else if (is.list(mk) && !is.null(mk$type) && (mk$type %in% clipped_marks)) {
          testthat::expect_true(isTRUE(mk$clip), info = paste(name, "mark missing clip=TRUE:", mk$type))
        }
      }
      if ("encoding" %in% nms && is.list(obj$encoding) && "text" %in% names(obj$encoding)) {
        tc <- obj$encoding$text
        if (is.list(tc) && !is.null(tc$type)) {
          testthat::expect_false(identical(tc$type, "temporal"), info = paste(name, "used temporal type on text channel"))
        }
      }
    }
    for (el in obj) walk(el)
  }
  walk(spec)
}

.compile_vl6_strict_with_legends <- function(named_specs,
                                             require_legend_names = character(0),
                                             require_top_level_legend_names = character(0),
                                             require_no_legend_names = character(0)) {
  repo_root <- .new_find_repo_root()
  node_bin <- Sys.which("node")
  node_mods <- .new_find_vl6_node_modules(repo_root)
  testthat::skip_if_not(nzchar(node_bin) && nzchar(node_mods), "Node + vega-lite v6 not available")

  payload <- list(
    names = I(as.character(names(named_specs))),
    specs = I(unname(named_specs)),
    require_legend = I(as.character(require_legend_names)),
    require_top_level_legend = I(as.character(require_top_level_legend_names)),
    require_no_legend = I(as.character(require_no_legend_names))
  )
  tf <- tempfile(fileext = ".json")
  on.exit(unlink(tf), add = TRUE)
  writeLines(jaspNg::jasp_to_json(payload), tf, useBytes = TRUE)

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
    '  const payload = JSON.parse(fs.readFileSync(process.argv[2], "utf8"));',
    '  const reqLeg = new Set(payload.require_legend || []);',
    '  const reqTopLeg = new Set(payload.require_top_level_legend || []);',
    '  const reqNoLeg = new Set(payload.require_no_legend || []);',
    '  function countLegends(vgSpec) {',
    '    let n = Array.isArray(vgSpec.legends) ? vgSpec.legends.length : 0;',
    '    if (Array.isArray(vgSpec.marks)) {',
    '      for (const m of vgSpec.marks) {',
    '        if (m && typeof m === "object") n += countLegends(m);',
    '      }',
    '    }',
    '    return n;',
    '  }',
    '  let errs = 0, warns = 0, legFails = 0;',
    '  for (let i = 0; i < payload.specs.length; i++) {',
    '    const nm_i = payload.names[i] || ("spec_" + i);',
    '    const logger = {',
    '      level: () => 4,',
    '      warn: (...a) => { warns++; console.error("WARN", nm_i, ...a); },',
    '      error: (...a) => { errs++; console.error("ERR", nm_i, ...a); },',
    '      info: () => {}, debug: () => {}',
    '    };',
    '    const c = vl.compile(payload.specs[i], { logger });',
    '    vega.parse(c.spec);',
    '    if (reqLeg.has(nm_i)) {',
    '      const nLeg = countLegends(c.spec);',
    '      if (nLeg < 1) {',
    '        legFails++;',
    '        console.error("NO_LEGEND", nm_i, "legends=" + nLeg);',
    '      }',
    '    }',
    '    if (reqTopLeg.has(nm_i)) {',
    '      const topLeg = Array.isArray(c.spec.legends) ? c.spec.legends.length : 0;',
    '      const totalLeg = countLegends(c.spec);',
    '      if (topLeg < 1 || totalLeg !== topLeg) {',
    '        legFails++;',
    '        console.error("NO_TOP_LEVEL_LEGEND", nm_i, "top_legends=" + topLeg, "total_legends=" + totalLeg);',
    '      }',
    '    }',
    '    if (reqNoLeg.has(nm_i)) {',
    '      const nLeg = countLegends(c.spec);',
    '      if (nLeg !== 0) {',
    '        legFails++;',
    '        console.error("UNEXPECTED_LEGEND", nm_i, "legends=" + nLeg);',
    '      }',
    '    }',
    '  }',
    '  console.log("NEW_VL6_COMPILED_OK:" + payload.specs.length);',
    '  if (errs > 0 || warns > 0 || legFails > 0) process.exit(1);',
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
    any(grepl(sprintf("NEW_VL6_COMPILED_OK:%d", length(named_specs)), res, fixed = TRUE)),
    info = paste(res, collapse = "\n")
  )
}

.has_lazy_df <- function(chart) {
  found <- FALSE
  walk <- function(obj) {
    if (found || !is.list(obj)) return(invisible(NULL))
    if ("data" %in% names(obj) && is.list(obj$data) && is.data.frame(obj$data$values)) {
      found <<- TRUE
      return(invisible(NULL))
    }
    for (el in obj) walk(el)
  }
  walk(unclass(chart))
  found
}

# ── 1. Unit & Edge-Case Behavior ─────────────────────────────────────────────

test_that("jg_distribution_plot handles continuous, discrete, overlays, highlights, spikes, empirical, and QF", {
  xg <- seq(-3, 3, length.out = 80L)
  yg <- stats::dnorm(xg)
  hl <- data.frame(
    x      = c(xg[xg <= -1.96], xg[xg >= 1.96]),
    y      = c(yg[xg <= -1.96], yg[xg >= 1.96]),
    region = c(rep("Lower tail", sum(xg <= -1.96)), rep("Upper tail", sum(xg >= 1.96))),
    stringsAsFactors = FALSE
  )
  ov <- data.frame(x = xg, y = stats::dt(xg, df = 4), series = "t(df = 4)", stringsAsFactors = FALSE)
  sp <- data.frame(x = 0.0, y = 0.45, label = "Point mass at 0", stringsAsFactors = FALSE)
  set.seed(101)
  emp <- data.frame(x = stats::rnorm(120))

  c_full <- jg_distribution_plot(
    xg, yg, type = "continuous", curve_label = "Normal(0, 1)",
    highlight_df = hl, spike_df = sp, overlay_df = ov,
    empirical_df = emp, empirical_type = "histogram",
    median = 0.0, ci_lower = -1.96, ci_upper = 1.96
  )
  expect_true(.has_lazy_df(c_full))

  # Discrete PMF with empirical bars + normal overlay + highlight
  k <- 0:10
  pmf <- stats::dbinom(k, size = 10, prob = 0.4)
  c_disc <- jg_distribution_plot(
    k, pmf, type = "discrete", curve_label = "Binomial(10, 0.4)",
    highlight_df = data.frame(x = 6:10, y = pmf[7:11]),
    overlay_df = data.frame(x = seq(0, 10, length.out = 60L),
                            y = stats::dnorm(seq(0, 10, length.out = 60L), 4, sqrt(2.4)),
                            series = "Normal approx", stringsAsFactors = FALSE),
    empirical_df = data.frame(x = stats::rbinom(100, 10, 0.4)),
    empirical_type = "bar"
  )
  expect_true(.has_lazy_df(c_disc))

  # Quantile function (negative y values)
  p <- seq(0.02, 0.98, length.out = 50L)
  c_qf <- jg_distribution_plot(p, stats::qnorm(p), type = "continuous",
                               curve_label = "Quantile", x_label = "Probability", y_label = "Quantile")
  expect_true(.has_lazy_df(c_qf))

  # Input validation
  expect_error(jg_distribution_plot(numeric(0), numeric(0)), "non-empty")
  expect_error(jg_distribution_plot(c(1, 2), c(1)), "equal-length")
})

test_that("jg_mcmc_autocorr, jg_mcmc_density, and jg_mcmc_diagnostics handle matrix, list, vector, and constant chains", {
  set.seed(202)
  m_chains <- cbind(stats::rnorm(120, 0.5, 0.2), stats::rnorm(120, 0.52, 0.2), stats::rnorm(120, 0.48, 0.2))
  c_ac <- jg_mcmc_autocorr(m_chains, parameter_label = "mu", max_lag = 15L)
  c_dn <- jg_mcmc_density(m_chains, parameter_label = "mu")
  c_dg <- jg_mcmc_diagnostics(m_chains, parameter_label = "mu", max_lag = 15L)

  expect_true(.has_lazy_df(c_ac))
  expect_true(.has_lazy_df(c_dn))
  expect_equal(length(unclass(c_dg)$vconcat), 3L)
  expect_equal(unclass(c_dg)$resolve$legend$color, "shared")

  # Constant chain & single vector edge cases must not produce NaN or warnings
  expect_silent({
    c_const <- jg_mcmc_diagnostics(list(rep(2.0, 20L), stats::rnorm(20)), max_lag = 10L)
    c_vec   <- jg_mcmc_diagnostics(stats::rnorm(40), panels = c("trace", "density"))
  })
  expect_false(grepl("NaN", jaspNg::jasp_to_json(vl_spec(c_const)), fixed = TRUE))
  expect_equal(length(unclass(c_vec)$vconcat), 2L)
})

test_that("jg_step_curve preserves factor order and handles CI ribbons, censoring, reference lines, and risk table", {
  km_df <- data.frame(
    time     = c(0, 2, 5, 9, 12, 0, 3, 6, 10, 12),
    estimate = c(1.0, 0.85, 0.70, 0.52, 0.45, 1.0, 0.92, 0.81, 0.68, 0.62),
    lo       = c(1.0, 0.72, 0.55, 0.36, 0.29, 1.0, 0.82, 0.68, 0.53, 0.46),
    hi       = c(1.0, 0.95, 0.84, 0.68, 0.61, 1.0, 0.99, 0.93, 0.83, 0.78),
    arm      = factor(rep(c("Treatment", "Control"), each = 5L), levels = c("Treatment", "Control")),
    stringsAsFactors = FALSE
  )
  cen_df <- data.frame(time = c(4, 8, 7), estimate = c(0.85, 0.70, 0.81), arm = c("Treatment", "Treatment", "Control"))
  rk_df <- data.frame(
    time   = rep(c(0, 4, 8, 12), 2L),
    n_risk = c(40, 31, 20, 12, 40, 36, 29, 21),
    arm    = rep(c("Treatment", "Control"), each = 4L)
  )
  ref_df <- data.frame(x = c(9.5), y = c(0.5))

  ch <- jg_step_curve(
    km_df, x = "time", y = "estimate", group = "arm",
    ci_lower = "lo", ci_upper = "hi",
    censor_df = cen_df, risk_df = rk_df, reference_lines = ref_df,
    y_domain = c(0, 1)
  )
  expect_true(.has_lazy_df(ch))
  sp <- vl_spec(ch)
  expect_equal(length(sp$vconcat), 2L)
  # Factor order Treatment before Control preserved (not alphabetical!)
  line_layer <- Filter(function(l) identical(l$mark$type, "line"), sp$vconcat[[1L]]$layer)[[1L]]
  expect_equal(unlist(line_layer$encoding$color$sort), c("Treatment", "Control"))
})

test_that("jg_control_chart handles stages, violations, warning/spec limits, and selectable toggle", {
  set.seed(303)
  spc_df <- data.frame(
    subgroup = 1:24,
    value    = c(stats::rnorm(12, 10, 0.4), stats::rnorm(11, 10.6, 0.4), 12.2),
    cl       = c(rep(10.0, 12), rep(10.6, 12)),
    ucl      = c(rep(11.2, 12), rep(11.8, 12)),
    lcl      = c(rep(8.8, 12), rep(9.4, 12)),
    uwl      = c(rep(10.8, 12), rep(11.4, 12)),
    lwl      = c(rep(9.2, 12), rep(9.8, 12)),
    stage    = c(rep("Phase I", 12), rep("Phase II", 12)),
    viol     = c(rep(FALSE, 23), TRUE),
    v_rule   = c(rep("", 23), "Rule 1: > 3 sigma"),
    stringsAsFactors = FALSE
  )
  c_sel <- jg_control_chart(
    spc_df, uwl = "uwl", lwl = "lwl", stage = "stage",
    violation = "viol", violation_label = "v_rule",
    spec_limits = list(lsl = 8.5, target = 10.2, usl = 12.0),
    title = "X-bar Chart", selectable = TRUE
  )
  expect_true(grepl("jasp_select", jaspNg::jasp_to_json(vl_spec(c_sel)), fixed = TRUE))

  c_nosel <- jg_control_chart(spc_df, selectable = FALSE)
  expect_false(grepl("_row_id", jaspNg::jasp_to_json(vl_spec(c_nosel)), fixed = TRUE))
})

test_that("jg_contour_plot produces zero Rplots.pdf leaks", {
  wd_pdf <- file.path(getwd(), "Rplots.pdf")
  had_pdf <- file.exists(wd_pdf)
  gx <- seq(-2, 2, length.out = 21L)
  gy <- seq(-2, 2, length.out = 21L)
  gdf <- expand.grid(x = gx, y = gy)
  gdf$z <- exp(-0.5 * (gdf$x^2 + gdf$y^2))

  ch <- jg_contour_plot(gdf, x_label = "Param 1", y_label = "Param 2", z_label = "Log-Lik")
  expect_true(.has_lazy_df(ch))
  expect_gte(length(unclass(ch)$layer), 3L)
  if (!had_pdf) {
    expect_false(file.exists(wd_pdf))
  }
})

test_that("jg_node_edge_graph handles directed/undirected, signed/weighted, edgeless, self-loops, and D11 labels", {
  an <- jaspNg::jasp_analysis(
    name    = "TestGraphD11",
    options = jaspNg::jasp_options(),
    fn      = function(data, opts) {
      cols <- data$columns
      tok_x <- cols[1L]
      tok_y <- cols[2L]
      nodes <- data.frame(
        id     = c("A", "B", "C", "D"),
        x      = c(0, 1, 1, 2),
        y      = c(0.5, 1, 0, 0.5),
        label  = c(tok_x, "M1", "M2", tok_y),
        group  = factor(c("Predictor", "Mediator", "Mediator", "Outcome"),
                        levels = c("Predictor", "Mediator", "Outcome")),
        degree = c(2, 3, 2, 2),
        stringsAsFactors = FALSE
      )
      edges <- data.frame(
        from   = c("A", "A", "B", "C", "B"),
        to     = c("B", "C", "D", "D", "B"),
        weight = c(0.62, -0.35, 0.48, 0.51, 0.10),
        lbl    = c("0.62", "-0.35", "0.48", "0.51", "self"),
        stringsAsFactors = FALSE
      )
      report <- jaspNg::jasp_report()
      report$plot("graph_d11", "Path Graph", jg_node_edge_graph(
        nodes, edges, directed = TRUE,
        node_group = "group", node_size = "degree",
        edge_weight = "weight", edge_label = "lbl", edge_sign = TRUE
      ))
      report
    }
  )
  raw_df <- data.frame(
    `Exposure Score` = c(1, 2, 3),
    `Outcome Value`  = c(4, 5, 6),
    check.names = FALSE
  )
  res <- jaspNg::jasp_test_run(an, data = raw_df, options = list(), encoded = TRUE)
  doc <- res$document
  jaspNg::expect_valid_document(doc)
  jaspNg::expect_no_leaked_tokens(doc, check_ids = TRUE)
  js <- jaspNg::jasp_to_json(doc)
  expect_true(grepl("Exposure Score", js, fixed = TRUE))
  expect_true(grepl("Outcome Value", js, fixed = TRUE))

  # Edgeless graph must still work cleanly
  nodes_plain <- data.frame(id = c("A", "B"), x = c(0, 1), y = c(0, 1), label = c("A", "B"), stringsAsFactors = FALSE)
  edges_empty <- data.frame(from = character(0), to = character(0), stringsAsFactors = FALSE)
  ch_empty <- jg_node_edge_graph(nodes_plain, edges_empty, directed = FALSE)
  expect_true(.has_lazy_df(ch_empty))
})

test_that("new builders externalize Arrow sidecars automatically when rows exceed threshold", {
  td <- tempfile("jasp_new_arrow_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  old_min <- Sys.getenv("JASP_PLOT_ARROW_MIN_ROWS", unset = NA_character_)
  Sys.setenv(JASP_PLOT_ARROW_MIN_ROWS = "20")
  on.exit({
    if (is.na(old_min)) Sys.unsetenv("JASP_PLOT_ARROW_MIN_ROWS")
    else Sys.setenv(JASP_PLOT_ARROW_MIN_ROWS = old_min)
  }, add = TRUE)

  set.seed(505)
  xg <- seq(-3, 3, length.out = 50L)
  rep <- jaspNg::jasp_report(output_dir = td)
  rep$plot("dist_arrow", "Normal Density", jg_distribution_plot(xg, stats::dnorm(xg)))
  rep$plot("pp_arrow", "PP Plot", jg_pp_plot(stats::ppoints(40L), stats::pnorm(sort(stats::rnorm(40L)))))
  spc_big <- data.frame(subgroup = 1:35, value = stats::rnorm(35, 10, 1), cl = 10, ucl = 13, lcl = 7)
  rep$plot("spc_arrow", "SPC", jg_control_chart(spc_big))
  doc <- rep$to_document()
  jaspNg::expect_valid_document(doc)
  arrow_files <- list.files(td, pattern = "\\.arrow$")
  expect_gte(length(arrow_files), 3L)
})

test_that("upgraded jg_forest_plot, jg_prior_and_posterior, and jg_roc_curve preserve defaults and add new features", {
  # 1. Forest plot with weights, pooled diamond + prediction interval, and right annotation panel
  f_up <- jg_forest_plot(
    labels    = c("Study 1", "Study 2", "Study 3"),
    estimates = c(0.32, 0.58, 0.19),
    ci_lower  = c(0.05, 0.30, -0.10),
    ci_upper  = c(0.59, 0.86, 0.48),
    weights   = c(25.0, 45.0, 30.0),
    pooled    = list(estimate = 0.39, ci_lower = 0.18, ci_upper = 0.60,
                     label = "RE Model", pred_lower = -0.05, pred_upper = 0.83),
    annotate  = TRUE
  )
  f_sp <- vl_spec(f_up)
  expect_equal(length(f_sp$hconcat), 2L)
  expect_true(grepl("RE Model", jaspNg::jasp_to_json(f_sp), fixed = TRUE))
  expect_true(grepl("0.39 [0.18, 0.60]", jaspNg::jasp_to_json(f_sp), fixed = TRUE))

  # 2. Prior & Posterior with bf10 = NULL, spikes, and extra curves
  xg <- seq(-2.5, 2.5, length.out = 60L)
  pp_nobf <- jg_prior_and_posterior(
    xg, stats::dcauchy(xg, scale = sqrt(0.5)), stats::dnorm(xg, 0.4, 0.3),
    bf10 = NULL,
    median = 0.4, ci_lower = -0.18, ci_upper = 0.98,
    prior_spike = list(x = 0.0, y = 0.5),
    posterior_spike = data.frame(x = 0.0, y = 0.12),
    extra_curves = list("Wide Prior" = stats::dcauchy(xg, scale = 1.0))
  )
  pp_json <- jaspNg::jasp_to_json(vl_spec(pp_nobf))
  expect_false(grepl("data \\|", pp_json, perl = TRUE)) # No BF pizza when bf10 = NULL
  expect_true(grepl("Wide Prior", pp_json, fixed = TRUE))
  expect_true(grepl("Point Mass", pp_json, fixed = TRUE))

  # 3. ROC + PR mode with AUC and thresholds
  th_df <- data.frame(fpr = c(0.18, 0.25), tpr = c(0.84, 0.90), label = c("t=0.50", "t=0.42"), curve = c("LogReg", "RF"))
  roc_up <- jg_roc_curve(
    curves = list(
      LogReg = list(fpr = c(0, 0.18, 0.5, 1), tpr = c(0, 0.84, 0.94, 1)),
      RF     = list(fpr = c(0, 0.25, 0.6, 1), tpr = c(0, 0.90, 0.97, 1))
    ),
    auc = c(LogReg = 0.872, RF = 0.915),
    thresholds_df = th_df
  )
  expect_true(grepl("LogReg (AUC = 0.872)", jaspNg::jasp_to_json(vl_spec(roc_up)), fixed = TRUE))

  pr_up <- jg_roc_curve(
    fpr = c(0.0, 0.4, 0.7, 1.0),
    tpr = c(1.0, 0.92, 0.81, 0.45),
    mode = "pr",
    auc = 0.834,
    thresholds_df = data.frame(recall = 0.7, precision = 0.81, label = "F1 max")
  )
  pr_json <- jaspNg::jasp_to_json(vl_spec(pr_up))
  expect_true(grepl("Recall", pr_json, fixed = TRUE))
  expect_true(grepl("Precision", pr_json, fixed = TRUE))
  expect_true(grepl("PR-AUC = 0.834", pr_json, fixed = TRUE))
})

# ── 2. Full Strict Node Vega-Lite v6 + Vega.parse() Matrix ───────────────────

test_that("all 9 new builders and 3 upgraded builders compile cleanly in strict Node VL6 (0 errors, 0 warnings, legends verified)", {
  set.seed(42)
  xg <- seq(-3, 3, length.out = 60L)
  yg <- stats::dnorm(xg)
  hl <- data.frame(
    x = c(xg[xg <= -1.96], xg[xg >= 1.96]),
    y = c(yg[xg <= -1.96], yg[xg >= 1.96]),
    region = c(rep("Left", sum(xg <= -1.96)), rep("Right", sum(xg >= 1.96))),
    stringsAsFactors = FALSE
  )
  ov <- data.frame(
    x = c(xg, xg),
    y = c(stats::dt(xg, 3), stats::dnorm(xg, 0.5, 1.2)),
    series = c(rep("t(3)", length(xg)), rep("Shifted Normal", length(xg))),
    stringsAsFactors = FALSE
  )
  emp_x <- stats::rnorm(80)
  k_d <- 0:8
  pmf_d <- stats::dbinom(k_d, 8, 0.4)

  # MCMC chains
  chains_mat <- cbind(stats::rnorm(100, 1, 0.3), stats::rnorm(100, 1.05, 0.3), stats::rnorm(100, 0.95, 0.3))
  chain_single <- stats::rnorm(80, 0, 1)

  # Survival step curve
  km_single <- data.frame(time = c(0, 2, 5, 9, 14), estimate = c(1, 0.88, 0.72, 0.54, 0.41),
                          lo = c(1, 0.75, 0.58, 0.39, 0.26), hi = c(1, 0.96, 0.85, 0.69, 0.57))
  km_multi <- data.frame(
    time     = c(0, 2, 5, 9, 14, 0, 3, 6, 11, 14),
    estimate = c(1, 0.86, 0.71, 0.52, 0.44, 1, 0.93, 0.82, 0.69, 0.61),
    lo       = c(1, 0.74, 0.57, 0.38, 0.29, 1, 0.83, 0.69, 0.55, 0.46),
    hi       = c(1, 0.95, 0.84, 0.67, 0.59, 1, 0.99, 0.94, 0.83, 0.76),
    group    = rep(c("Drug A", "Placebo"), each = 5L),
    stringsAsFactors = FALSE
  )
  cen_multi <- data.frame(time = c(4, 10, 8), estimate = c(0.86, 0.52, 0.82), group = c("Drug A", "Drug A", "Placebo"))
  rk_multi <- data.frame(time = rep(c(0, 5, 10, 14), 2L), n_risk = c(50, 35, 22, 14, 50, 42, 33, 25), group = rep(c("Drug A", "Placebo"), each = 4L))

  # SPC data
  spc_df <- data.frame(
    subgroup = 1:20,
    value    = c(stats::rnorm(10, 50, 1.5), stats::rnorm(9, 51.5, 1.5), 57.0),
    cl       = c(rep(50, 10), rep(51.5, 10)),
    ucl      = c(rep(54.5, 10), rep(56.0, 10)),
    lcl      = c(rep(45.5, 10), rep(47.0, 10)),
    uwl      = c(rep(53.0, 10), rep(54.5, 10)),
    lwl      = c(rep(47.0, 10), rep(48.5, 10)),
    stage    = c(rep("Baseline", 10), rep("Improved", 10)),
    viol     = c(rep(FALSE, 19), TRUE),
    v_lbl    = c(rep("", 19), "Beyond UCL"),
    stringsAsFactors = FALSE
  )
  spc_cat <- spc_df
  spc_cat$subgroup <- sprintf("Lot %02d", 1:20)

  # Residuals
  fit_v <- seq(10, 30, length.out = 45L)
  res_v <- stats::rnorm(45, 0, 1.2)

  # P-P and Probability Paper
  n_pp <- 30L
  p_theo <- stats::ppoints(n_pp)
  p_emp  <- stats::pnorm(sort(stats::rnorm(n_pp)))
  pp_lo  <- stats::qbeta(0.025, seq_len(n_pp), n_pp - seq_len(n_pp) + 1)
  pp_hi  <- stats::qbeta(0.975, seq_len(n_pp), n_pp - seq_len(n_pp) + 1)

  w_x <- log(c(12, 24, 38, 55, 80, 120, 18, 35, 62, 95, 140, 210))
  w_p <- c(stats::ppoints(6), stats::ppoints(6))
  w_y <- log(-log(1 - w_p))
  w_g <- rep(c("Batch 1", "Batch 2"), each = 6L)
  w_fit <- data.frame(
    x        = c(seq(min(w_x), max(w_x), length.out = 20L), seq(min(w_x), max(w_x), length.out = 20L)),
    y        = c(seq(-2.5, 1.2, length.out = 20L), seq(-2.8, 0.9, length.out = 20L)),
    ci_lower = c(seq(-2.9, 0.8, length.out = 20L), seq(-3.2, 0.5, length.out = 20L)),
    ci_upper = c(seq(-2.1, 1.6, length.out = 20L), seq(-2.4, 1.3, length.out = 20L)),
    group    = rep(c("Batch 1", "Batch 2"), each = 20L),
    stringsAsFactors = FALSE
  )
  y_tks <- list(values = log(-log(1 - c(0.05, 0.25, 0.50, 0.75, 0.95))),
                labels = c("5%", "25%", "50%", "75%", "95%"))
  x_tks <- list(values = log(c(10, 25, 50, 100, 200)), labels = c("10", "25", "50", "100", "200"))

  # Contour grid
  cg <- expand.grid(x = seq(-2, 2, length.out = 19L), y = seq(-2, 2, length.out = 19L))
  cg$z <- exp(-0.5 * (cg$x^2 + cg$y^2)) - 0.3 * exp(-0.5 * ((cg$x - 1)^2 + (cg$y + 1)^2))

  # Node-edge graph
  nodes_g <- data.frame(
    id = c("X", "M", "Y", "Z"), x = c(0, 1, 2, 1), y = c(0.5, 1.0, 0.5, 0.0),
    label = c("Exposure", "Mediator", "Outcome", "Confounder"),
    role = c("Predictor", "Mediator", "Outcome", "Covariate"),
    size_v = c(10, 15, 20, 8), stringsAsFactors = FALSE
  )
  edges_g <- data.frame(
    from = c("X", "M", "X", "Z", "Z"), to = c("M", "Y", "Y", "X", "Y"),
    w = c(0.55, 0.72, 0.21, -0.40, 0.33),
    lbl = c("0.55", "0.72", "0.21", "-0.40", "0.33"),
    stringsAsFactors = FALSE
  )

  # Curve with bands
  cb_x <- seq(0.01, 0.20, length.out = 25L)
  cb_single <- data.frame(x = cb_x, y = exp(-12 * cb_x), lo = pmax(0, exp(-12 * cb_x) - 0.06), hi = pmin(1, exp(-12 * cb_x) + 0.06))
  cb_multi <- data.frame(
    x     = rep(cb_x, 2L),
    y     = c(exp(-12 * cb_x), exp(-20 * cb_x)),
    lo    = c(pmax(0, exp(-12 * cb_x) - 0.05), pmax(0, exp(-20 * cb_x) - 0.05)),
    hi    = c(pmin(1, exp(-12 * cb_x) + 0.05), pmin(1, exp(-20 * cb_x) + 0.05)),
    plan  = rep(c("n = 20, c = 1", "n = 40, c = 2"), each = length(cb_x)),
    stringsAsFactors = FALSE
  )

  charts <- list(
    # 1. Distribution plot
    dist_cont_single   = jg_distribution_plot(xg, yg, median = 0.0, ci_lower = -1.96, ci_upper = 1.96),
    dist_cont_med_only = jg_distribution_plot(xg, yg, median = 0.0, x_domain = c(-4, 4), y_domain = c(0, 0.5)),
    dist_cont_full     = jg_distribution_plot(xg, yg, curve_label = "Normal", highlight_df = hl,
                                              spike_df = data.frame(x = 0, y = 0.5),
                                              overlay_df = ov, empirical_df = data.frame(x = emp_x),
                                              empirical_type = "histogram", median = 0, ci_lower = -1.96, ci_upper = 1.96),
    dist_cont_prebin   = jg_distribution_plot(xg, yg,
                                              empirical_df = data.frame(bin_start = c(-2, -1, 0, 1),
                                                                        bin_end = c(-1, 0, 1, 2),
                                                                        density = c(0.15, 0.35, 0.35, 0.15)),
                                              empirical_type = "histogram"),
    dist_cont_ecdf     = jg_distribution_plot(xg, stats::pnorm(xg), curve_label = "CDF",
                                              empirical_df = data.frame(x = emp_x), empirical_type = "ecdf"),
    dist_cont_qf       = jg_distribution_plot(seq(0.02, 0.98, length.out = 40L),
                                              stats::qnorm(seq(0.02, 0.98, length.out = 40L)),
                                              curve_label = "Quantile", y_label = "Quantile"),
    dist_disc_single   = jg_distribution_plot(k_d, pmf_d, type = "discrete", curve_label = "Binomial(8, 0.4)",
                                              highlight_df = data.frame(x = 5:8, y = pmf_d[6:9])),
    dist_disc_overlay  = jg_distribution_plot(k_d, pmf_d, type = "discrete", curve_label = "Binomial",
                                              overlay_df = data.frame(x = seq(0, 8, length.out = 40L),
                                                                      y = stats::dnorm(seq(0, 8, length.out = 40L), 3.2, sqrt(1.92)),
                                                                      series = "Normal approx", stringsAsFactors = FALSE),
                                              empirical_df = data.frame(x = stats::rbinom(60, 8, 0.4)),
                                              empirical_type = "bar"),

    # 2. MCMC diagnostics
    mcmc_ac_single     = jg_mcmc_autocorr(chain_single, parameter_label = "theta", max_lag = 15L),
    mcmc_ac_multi      = jg_mcmc_autocorr(chains_mat, parameter_label = "theta", max_lag = 20L),
    mcmc_dens_single   = jg_mcmc_density(chain_single, parameter_label = "theta"),
    mcmc_dens_multi    = jg_mcmc_density(chains_mat, parameter_label = "theta"),
    mcmc_diag_full     = jg_mcmc_diagnostics(chains_mat, parameter_label = "theta", max_lag = 15L),
    mcmc_diag_subset   = jg_mcmc_diagnostics(chains_mat, parameter_label = "theta", panels = c("trace", "density")),
    mcmc_diag_unequal  = jg_mcmc_diagnostics(list(stats::rnorm(60), stats::rnorm(45)), panels = "autocorr"),

    # 3. Step curve
    step_single        = jg_step_curve(km_single, ci_lower = "lo", ci_upper = "hi",
                                       censor_df = data.frame(time = c(4, 11), estimate = c(0.88, 0.54)),
                                       risk_df = data.frame(time = c(0, 5, 10, 14), n_risk = c(40, 28, 16, 8)),
                                       reference_lines = list(h = 0.5, v = 9.5), y_domain = c(0, 1)),
    step_multi_risk    = jg_step_curve(km_multi, group = "group", ci_lower = "lo", ci_upper = "hi",
                                       censor_df = cen_multi, risk_df = rk_multi,
                                       reference_lines = data.frame(x = 9.5, y = 0.5), y_domain = c(0, 1)),

    # 4. Control chart
    spc_basic          = jg_control_chart(spc_df[, c("subgroup", "value", "cl", "ucl", "lcl")], selectable = FALSE),
    spc_full           = jg_control_chart(spc_df, uwl = "uwl", lwl = "lwl", stage = "stage",
                                          violation = "viol", violation_label = "v_lbl",
                                          spec_limits = c(LSL = 44.5, Target = 50.5, USL = 56.5),
                                          title = "Process Mean Chart", selectable = TRUE),
    spc_categorical    = jg_control_chart(spc_cat, violation = "viol", stage = "stage", selectable = TRUE),

    # 5. Residual diagnostics
    resid_diag_2x2     = jg_residual_diagnostics(fit_v, res_v),
    resid_diag_3panel  = jg_residual_diagnostics(fit_v, res_v, standardized = as.numeric(scale(res_v)),
                                                 panels = c("histogram", "resid_fitted", "qq")),
    resid_diag_2panel  = jg_residual_diagnostics(fit_v, res_v, panels = c("resid_fitted", "qq")),
    resid_diag_1panel  = jg_residual_diagnostics(fit_v, res_v, panels = "scale_location"),

    # 6. P-P & Probability Paper
    pp_basic           = jg_pp_plot(p_theo, p_emp),
    pp_with_ci         = jg_pp_plot(p_theo, p_emp, ci_lower = pp_lo, ci_upper = pp_hi),
    prob_paper_single  = jg_probability_paper(w_x[1:6], w_y[1:6],
                                              fit_df = w_fit[1:20, c("x", "y", "ci_lower", "ci_upper")],
                                              x_ticks = x_tks, y_ticks = y_tks),
    prob_paper_named   = jg_probability_paper(w_x[1:6], w_y[1:6],
                                              ci_lower = w_y[1:6] - 0.3, ci_upper = w_y[1:6] + 0.3,
                                              y_ticks = c("10%" = log(-log(0.9)), "50%" = log(-log(0.5)), "90%" = log(-log(0.1)))),
    prob_paper_grouped = jg_probability_paper(w_x, w_y, fit_df = w_fit, group = w_g,
                                              x_ticks = x_tks, y_ticks = y_tks),

    # 7. Contour plot
    contour_full       = jg_contour_plot(cg, x_label = "X", y_label = "Y", z_label = "Density"),
    contour_lines_only = jg_contour_plot(cg, show_heatmap = FALSE, show_lines = TRUE, show_labels = TRUE),
    contour_heat_only  = jg_contour_plot(cg, show_heatmap = TRUE, show_lines = FALSE, show_labels = FALSE, color_scheme = "plasma"),

    # 8. Node-edge graph
    graph_undirected   = jg_node_edge_graph(nodes_g, edges_g, directed = FALSE),
    graph_nodes_only   = jg_node_edge_graph(nodes_g, edges_g, directed = FALSE, node_group = "role"),
    graph_edges_only   = jg_node_edge_graph(nodes_g, edges_g, directed = TRUE, edge_weight = "w", edge_sign = TRUE),
    graph_directed_all = jg_node_edge_graph(nodes_g, edges_g, directed = TRUE,
                                            node_group = "role", node_size = "size_v",
                                            edge_weight = "w", edge_label = "lbl", edge_sign = TRUE),

    # 9. Curve with bands
    curve_single       = jg_curve_with_bands(cb_single, ci_lower = "lo", ci_upper = "hi",
                                             hlines = c("alpha = 0.05" = 0.05, "1 - beta = 0.90" = 0.90),
                                             vlines = c("AQL" = 0.02),
                                             points_df = data.frame(x = 0.02, y = exp(-12 * 0.02), label = "AQL")),
    curve_log_df_refs  = jg_curve_with_bands(cb_single, x_scale = "log", y_scale = vl_scale(domain = c(0, 1)),
                                             hlines = data.frame(y = 0.5, label = "Half"),
                                             vlines = data.frame(x = 0.05, label = "Ref")),
    curve_multi        = jg_curve_with_bands(cb_multi, group = "plan", ci_lower = "lo", ci_upper = "hi",
                                             hlines = c(0.10, 0.95), vlines = c(0.05),
                                             points_df = data.frame(x = c(0.05, 0.05),
                                                                    y = c(exp(-12 * 0.05), exp(-20 * 0.05)),
                                                                    plan = c("n = 20, c = 1", "n = 40, c = 2")),
                                             group_label = "Sampling Plan"),

    # 10. Upgraded Forest Plot
    forest_upgraded    = jg_forest_plot(c("S1", "S2", "S3"), c(0.2, 0.5, 0.35),
                                        c(-0.1, 0.2, 0.1), c(0.5, 0.8, 0.6),
                                        groups = c("RCT", "RCT", "Obs"),
                                        weights = c(20, 50, 30),
                                        pooled = list(estimate = 0.38, ci_lower = 0.20, ci_upper = 0.56,
                                                      label = "Overall", pred_lower = 0.02, pred_upper = 0.74),
                                        annotate = TRUE),
    forest_annot_plain = jg_forest_plot(c("A", "B"), c(0.4, -0.2), c(0.1, -0.5), c(0.7, 0.1),
                                        pooled = list(estimate = 0.1, ci_lower = -0.15, ci_upper = 0.35),
                                        annotate = TRUE),

    # 11. Upgraded Prior & Posterior
    pp_nobf_spikes     = jg_prior_and_posterior(xg, stats::dcauchy(xg, scale = sqrt(0.5)),
                                                stats::dnorm(xg, 0.5, 0.25),
                                                bf10 = NULL, median = 0.5, ci_lower = 0.01, ci_upper = 0.99,
                                                prior_spike = list(x = 0, y = 0.5),
                                                posterior_spike = list(x = 0, y = 0.1),
                                                extra_curves = list("Ultrawide" = stats::dcauchy(xg, scale = sqrt(2)))),
    pp_nobf_bare       = jg_prior_and_posterior(xg, stats::dcauchy(xg, scale = sqrt(0.5)),
                                                stats::dnorm(xg, 0.5, 0.25),
                                                bf10 = NULL, show_cri = FALSE, show_savage_dickey = FALSE),
    pp_bf_extra        = jg_prior_and_posterior(xg, stats::dcauchy(xg, scale = sqrt(0.5)),
                                                stats::dnorm(xg, 0.5, 0.25),
                                                bf10 = 12.4, median = 0.5, ci_lower = 0.01, ci_upper = 0.99,
                                                extra_curves = data.frame(x = xg, density = stats::dnorm(xg, 0, 1),
                                                                          curve = "Normal Prior", stringsAsFactors = FALSE)),

    # 12. Upgraded ROC / PR Curve
    roc_multi_auc_th   = jg_roc_curve(
      curves = list(
        ModelA = list(x = c(0, 0.15, 0.45, 1), y = c(0, 0.78, 0.93, 1)),
        ModelB = list(x = c(0, 0.22, 0.55, 1), y = c(0, 0.88, 0.96, 1))
      ),
      auc = c(ModelA = 0.861, ModelB = 0.912),
      thresholds_df = data.frame(x = c(0.15, 0.22), y = c(0.78, 0.88),
                                 label = c("0.50", "0.45"), curve = c("ModelA", "ModelB"))
    ),
    pr_single_auc_th   = jg_roc_curve(
      fpr = c(0, 0.35, 0.70, 1), tpr = c(1, 0.94, 0.82, 0.40),
      mode = "pr", diagonal = 0.25, auc = 0.842,
      thresholds_df = data.frame(recall = 0.70, precision = 0.82, label = "Opt")
    ),
    pr_multi_auc       = jg_roc_curve(
      curves = list(
        GLM = list(recall = c(0, 0.4, 0.8, 1), precision = c(1, 0.88, 0.74, 0.35)),
        GBM = list(recall = c(0, 0.4, 0.8, 1), precision = c(1, 0.95, 0.86, 0.35))
      ),
      mode = "pr", auc = c(GLM = 0.795, GBM = 0.891)
    )
  )

  # Every multi-series / grouped / legend-bearing chart MUST have compiled Vega legends.length >= 1
  require_legends <- c(
    "dist_cont_full", "dist_disc_overlay",
    "mcmc_ac_multi", "mcmc_dens_multi", "mcmc_diag_full", "mcmc_diag_subset", "mcmc_diag_unequal",
    "step_multi_risk",
    "spc_full", "spc_categorical",
    "prob_paper_grouped",
    "contour_full", "contour_lines_only", "contour_heat_only",
    "graph_nodes_only", "graph_edges_only", "graph_directed_all",
    "curve_multi",
    "forest_upgraded",
    "pp_nobf_spikes", "pp_nobf_bare", "pp_bf_extra",
    "roc_multi_auc_th", "pr_multi_auc"
  )

  specs <- lapply(charts, vl_spec)
  for (nm in names(specs)) {
    # Note: forest_* and roc_multi_auc_th share legacy zero/diagonal rules kept bit-identical to Python parity
    chk_clip <- !(nm %in% c("forest_upgraded", "forest_annot_plain", "roc_multi_auc_th"))
    .assert_spec_invariants(specs[[nm]], name = nm, check_clipped = chk_clip)
  }

  .compile_vl6_strict_with_legends(
    specs,
    require_legend_names = require_legends,
    require_top_level_legend_names = c("pp_nobf_spikes", "pp_nobf_bare")
  )
})

# ── 3. Phase 1.5 Polish Regressions ──────────────────────────────────────────

test_that("jg_prior_and_posterior(bf10 = NULL, median = ...) hoists curve legend to top-level compiled.spec.legends", {
  xg <- seq(-2.5, 2.5, length.out = 50L)
  prior <- stats::dcauchy(xg, scale = sqrt(0.5))
  post  <- stats::dnorm(xg, 0.45, 0.30)

  pp_nobf_ci <- jg_prior_and_posterior(
    xg, prior, post,
    bf10 = NULL, median = 0.45, ci_lower = -0.14, ci_upper = 1.04
  )
  pp_nobf_med <- jg_prior_and_posterior(
    xg, prior, post,
    bf10 = NULL, median = 0.45
  )
  pp_nobf_full <- jg_prior_and_posterior(
    xg, prior, post,
    bf10 = NULL, median = 0.45, ci_lower = -0.14, ci_upper = 1.04,
    prior_spike = list(x = 0.0, y = 0.5),
    posterior_spike = list(x = 0.0, y = 0.12),
    extra_curves = list("Wide" = stats::dcauchy(xg, scale = 1.0))
  )
  pp_with_bf <- jg_prior_and_posterior(
    xg, prior, post,
    bf10 = 10.5, median = 0.45, ci_lower = -0.14, ci_upper = 1.04
  )

  sp_ci <- vl_spec(pp_nobf_ci)
  expect_equal(length(sp_ci$vconcat), 2L)
  expect_equal(sp_ci$resolve$scale$color, "shared")
  expect_equal(sp_ci$resolve$scale$strokeDash, "shared")
  expect_equal(sp_ci$resolve$legend$color, "shared")
  expect_equal(sp_ci$resolve$legend$strokeDash, "shared")

  # bf10 != NULL with pizza wheel retains independent scale resolution
  sp_bf <- vl_spec(pp_with_bf)
  expect_equal(sp_bf$resolve$scale$color, "independent")
  expect_equal(sp_bf$resolve$scale$strokeDash, "independent")

  specs <- list(
    pp_nobf_ci   = sp_ci,
    pp_nobf_med  = vl_spec(pp_nobf_med),
    pp_nobf_full = vl_spec(pp_nobf_full),
    pp_with_bf   = sp_bf
  )
  for (nm in names(specs)) .assert_spec_invariants(specs[[nm]], name = nm, check_clipped = TRUE)
  .compile_vl6_strict_with_legends(
    specs,
    require_legend_names = names(specs),
    require_top_level_legend_names = c("pp_nobf_ci", "pp_nobf_med", "pp_nobf_full")
  )
})

test_that("jg_step_curve derives risk_panel y-order and height from rk_df$group preserving group_order prefix", {
  km_3grp <- data.frame(
    time     = rep(c(0, 3, 6, 10), 3L),
    estimate = c(1.0, 0.85, 0.70, 0.55,
                 1.0, 0.90, 0.78, 0.66,
                 1.0, 0.75, 0.58, 0.42),
    arm      = factor(rep(c("Treatment", "Control", "Placebo"), each = 4L),
                      levels = c("Placebo", "Treatment", "Control")),
    stringsAsFactors = FALSE
  )

  # 1. Pooled ungrouped risk_df on grouped curves -> single "All" row, height 42, uncolored risk_panel
  rk_pooled <- data.frame(time = c(0, 5, 10), n_risk = c(90, 64, 41))
  c_pooled <- jg_step_curve(km_3grp, group = "arm", risk_df = rk_pooled, y_domain = c(0, 1))
  sp_pooled <- vl_spec(c_pooled)
  rp_pooled <- sp_pooled$vconcat[[2L]]
  expect_equal(unlist(rp_pooled$encoding$y$sort), "All")
  expect_equal(rp_pooled$height, 42L)
  expect_null(rp_pooled$encoding$color)

  # 2. risk_df with extra "Total" row + shuffled order -> preserves group_order prefix + appends "Total"
  rk_extra <- data.frame(
    time   = rep(c(0, 5, 10), 4L),
    n_risk = c(30, 22, 14, 90, 64, 41, 30, 24, 17, 30, 18, 10),
    arm    = rep(c("Control", "Total", "Treatment", "Placebo"), each = 3L),
    stringsAsFactors = FALSE
  )
  c_extra <- jg_step_curve(km_3grp, group = "arm", risk_df = rk_extra, y_domain = c(0, 1))
  sp_extra <- vl_spec(c_extra)
  rp_extra <- sp_extra$vconcat[[2L]]
  expect_equal(unlist(rp_extra$encoding$y$sort), c("Placebo", "Treatment", "Control", "Total"))
  expect_equal(rp_extra$height, max(42L, 22L * 4L + 14L))
  expect_null(rp_extra$encoding$color)

  # 3. risk_df with subset of groups in reverse order -> 2 rows ordered by group_order prefix, colored
  rk_subset <- data.frame(
    time   = rep(c(0, 5, 10), 2L),
    n_risk = c(30, 22, 14, 30, 18, 10),
    arm    = rep(c("Control", "Placebo"), each = 3L),
    stringsAsFactors = FALSE
  )
  c_subset <- jg_step_curve(km_3grp, group = "arm", risk_df = rk_subset, y_domain = c(0, 1))
  sp_subset <- vl_spec(c_subset)
  rp_subset <- sp_subset$vconcat[[2L]]
  expect_equal(unlist(rp_subset$encoding$y$sort), c("Placebo", "Control"))
  expect_equal(rp_subset$height, max(42L, 22L * 2L + 14L))
  expect_false(is.null(rp_subset$encoding$color))

  specs <- list(step_pooled = sp_pooled, step_extra = sp_extra, step_subset = sp_subset)
  for (nm in names(specs)) .assert_spec_invariants(specs[[nm]], name = nm, check_clipped = TRUE)
  .compile_vl6_strict_with_legends(
    specs,
    require_top_level_legend_names = names(specs)
  )
})

test_that("jg_curve_with_bands supports show_legend = FALSE and jg_roc_curve supports custom legend_title", {
  cb_x <- seq(0.01, 0.20, length.out = 20L)
  cb_multi <- data.frame(
    x    = rep(cb_x, 2L),
    y    = c(exp(-12 * cb_x), exp(-20 * cb_x)),
    lo   = c(pmax(0, exp(-12 * cb_x) - 0.05), pmax(0, exp(-20 * cb_x) - 0.05)),
    hi   = c(pmin(1, exp(-12 * cb_x) + 0.05), pmin(1, exp(-20 * cb_x) + 0.05)),
    plan = rep(c("Plan A", "Plan B"), each = length(cb_x)),
    stringsAsFactors = FALSE
  )
  pts_df <- data.frame(x = c(0.05, 0.05), y = c(exp(-0.6), exp(-1.0)), plan = c("Plan A", "Plan B"))

  c_noleg <- jg_curve_with_bands(
    cb_multi, group = "plan", ci_lower = "lo", ci_upper = "hi",
    points_df = pts_df, group_label = "Plan", show_legend = FALSE
  )
  c_withleg <- jg_curve_with_bands(
    cb_multi, group = "plan", ci_lower = "lo", ci_upper = "hi",
    points_df = pts_df, group_label = "Plan", show_legend = TRUE
  )

  sp_noleg <- vl_spec(c_noleg)
  for (ly in sp_noleg$layer) {
    if (!is.null(ly$encoding$color)) {
      expect_true("legend" %in% names(ly$encoding$color))
      expect_null(ly$encoding$color$legend)
    }
  }
  expect_false(grepl('"legend":\\s*\\{', jaspNg::jasp_to_json(sp_noleg), perl = TRUE))

  # jg_roc_curve custom legend_title and default "Model" parity
  curves_roc <- list(
    GLM = list(fpr = c(0, 0.2, 0.6, 1), tpr = c(0, 0.78, 0.94, 1)),
    RF  = list(fpr = c(0, 0.15, 0.5, 1), tpr = c(0, 0.85, 0.97, 1))
  )
  th_df <- data.frame(fpr = c(0.2, 0.15), tpr = c(0.78, 0.85), label = c("0.5", "0.4"), curve = c("GLM", "RF"))

  roc_def <- jg_roc_curve(curves = curves_roc, thresholds_df = th_df)
  roc_cls <- jg_roc_curve(curves = curves_roc, thresholds_df = th_df, legend_title = "Classifier")
  roc_nil <- jg_roc_curve(curves = curves_roc, mode = "pr", legend_title = NULL)

  sp_roc_def <- vl_spec(roc_def)
  sp_roc_cls <- vl_spec(roc_cls)
  sp_roc_nil <- vl_spec(roc_nil)

  line_def <- Filter(function(l) !is.null(l$encoding$color) && identical(l$mark$type, "line"), sp_roc_def$layer)[[1L]]
  line_cls <- Filter(function(l) !is.null(l$encoding$color) && identical(l$mark$type, "line"), sp_roc_cls$layer)[[1L]]
  line_nil <- Filter(function(l) !is.null(l$encoding$color) && identical(l$mark$type, "line"), sp_roc_nil$layer)[[1L]]
  expect_equal(line_def$encoding$color$legend$title, "Model")
  expect_equal(line_cls$encoding$color$legend$title, "Classifier")
  expect_equal(line_cls$encoding$color$title, "Classifier")
  expect_null(line_nil$encoding$color$title)

  pt_cls <- Filter(function(l) identical(l$mark$type, "point"), sp_roc_cls$layer)[[1L]]
  expect_equal(pt_cls$encoding$tooltip[[1L]]$title, "Classifier")

  specs <- list(
    curve_noleg   = sp_noleg,
    curve_withleg = vl_spec(c_withleg),
    roc_def       = sp_roc_def,
    roc_cls       = sp_roc_cls,
    roc_nil       = sp_roc_nil
  )
  .assert_spec_invariants(specs$curve_noleg, name = "curve_noleg", check_clipped = TRUE)
  .assert_spec_invariants(specs$curve_withleg, name = "curve_withleg", check_clipped = TRUE)
  .assert_spec_invariants(specs$roc_def, name = "roc_def", check_clipped = FALSE)
  .assert_spec_invariants(specs$roc_cls, name = "roc_cls", check_clipped = FALSE)
  .assert_spec_invariants(specs$roc_nil, name = "roc_nil", check_clipped = TRUE)

  .compile_vl6_strict_with_legends(
    specs,
    require_top_level_legend_names = c("curve_withleg", "roc_def", "roc_cls", "roc_nil"),
    require_no_legend_names = c("curve_noleg")
  )
})
