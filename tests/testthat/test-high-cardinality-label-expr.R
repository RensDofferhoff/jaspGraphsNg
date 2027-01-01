# Regression tests for high-cardinality categorical `labelExpr` hardening in
# `jg_control_chart()` (`R/specialized.R`) and `jg_build_label_expr()` (`R/flexplot.R`).

.hc_find_repo_root <- function(start = getwd()) {
  cur <- normalizePath(start, mustWork = FALSE)
  for (i in seq_len(8L)) {
    if (file.exists(file.path(cur, "Tests", "3way", "vl_audit.mjs")) &&
        dir.exists(file.path(cur, "web", "node_modules"))) {
      return(cur)
    }
    parent <- dirname(cur)
    if (identical(parent, cur)) break
    cur <- parent
  }
  ""
}

.hc_find_vl6_node_modules <- function(repo_root) {
  if (!nzchar(repo_root)) return("")
  cands <- c(
    file.path(repo_root, "web", "packages", "results-ui", "node_modules", "vega-lite"),
    Sys.glob(file.path(repo_root, "web", "node_modules", ".pnpm", "vega-lite@6*", "node_modules", "vega-lite")),
    file.path(repo_root, "web", "node_modules", "vega-lite")
  )
  cands <- cands[dir.exists(cands)]
  if (length(cands) == 0L) return("")
  v6 <- cands[grepl("vega-lite@6", cands, fixed = TRUE)]
  dirname(if (length(v6) > 0L) v6[1L] else cands[1L])
}

.hc_audit_vl6 <- function(named_specs) {
  repo_root <- .hc_find_repo_root()
  node_bin <- Sys.which("node")
  node_mods <- .hc_find_vl6_node_modules(repo_root)
  audit_js <- if (nzchar(repo_root)) file.path(repo_root, "Tests", "3way", "vl_audit.mjs") else ""
  if (!nzchar(node_bin) || !nzchar(node_mods) || !file.exists(audit_js)) {
    return(invisible(NULL))
  }

  items <- lapply(names(named_specs), function(k) {
    list(
      key         = k,
      engine      = "r_ng",
      scenario_id = "high_cardinality_label_expr",
      plot_id     = k,
      title       = k,
      spec        = named_specs[[k]]
    )
  })
  tf <- tempfile(fileext = ".json")
  on.exit(unlink(tf), add = TRUE)
  writeLines(jaspNg::jasp_to_json(items), tf, useBytes = TRUE)

  out <- system2(node_bin, c(audit_js, tf, node_mods), stdout = TRUE, stderr = TRUE)
  status <- attr(out, "status")
  if (is.null(status)) status <- 0L
  testthat::expect_equal(status, 0L, info = paste(out, collapse = "\n"))

  parsed <- jsonlite::fromJSON(paste(out, collapse = "\n"), simplifyVector = FALSE)
  for (k in names(named_specs)) {
    entry <- parsed[[k]]
    testthat::expect_false(is.null(entry), info = paste("missing vl_audit result for", k))
    testthat::expect_true(isTRUE(entry$compiled_ok),
                          info = paste(k, "errors:", paste(unlist(entry$errors), collapse = "; ")))
    testthat::expect_equal(length(entry$errors), 0L,
                           info = paste(k, "errors:", paste(unlist(entry$errors), collapse = "; ")))
    testthat::expect_equal(length(entry$warnings), 0L,
                           info = paste(k, "warnings:", paste(unlist(entry$warnings), collapse = "; ")))
  }
  invisible(parsed)
}

.hc_collect_x_axes <- function(spec) {
  axes <- list()
  walk <- function(node) {
    if (!is.list(node)) return(invisible(NULL))
    if (!is.null(node$encoding) && is.list(node$encoding$x) && is.list(node$encoding$x$axis)) {
      axes[[length(axes) + 1L]] <<- node$encoding$x$axis
    }
    for (k in c("layer", "vconcat", "hconcat", "concat")) {
      if (!is.null(node[[k]]) && is.list(node[[k]])) {
        for (ch in unclass(node[[k]])) walk(ch)
      }
    }
  }
  walk(unclass(spec))
  axes
}

test_that("jg_control_chart handles M=5,000 character labels quickly with bounded ticks, <1KB labelExpr, and valid VL6", {
  set.seed(20261231)
  m <- 5000L
  lbls <- sprintf("Sub_%04d", seq_len(m))
  df5k <- data.frame(
    subgroup = lbls,
    value    = stats::rnorm(m, mean = 50, sd = 2),
    cl       = rep(50.0, m),
    ucl      = rep(56.0, m),
    lcl      = rep(44.0, m),
    stage    = c(rep("Phase I", 2500L), rep("Phase II", 2500L)),
    viol     = c(rep(FALSE, m - 1L), TRUE),
    stringsAsFactors = FALSE
  )

  t0 <- proc.time()[["elapsed"]]
  ch <- jg_control_chart(df5k, stage = "stage", violation = "viol", selectable = TRUE)
  elapsed <- proc.time()[["elapsed"]] - t0

  expect_lt(elapsed, 2.0)

  sp <- vl_spec(ch)
  axes <- .hc_collect_x_axes(sp)
  expect_gte(length(axes), 4L)
  for (ax in axes) {
    tv <- as.integer(unlist(ax$values))
    expect_gte(length(tv), 2L)
    expect_lte(length(tv), 12L)
    expect_true(all(tv >= 0L & tv < m))
    expect_true(is.character(ax$labelExpr) && length(ax$labelExpr) == 1L)
    expect_lt(nchar(ax$labelExpr), 1024L)
    for (v in tv) {
      expect_true(grepl(lbls[v + 1L], ax$labelExpr, fixed = TRUE))
    }
  }

  # Hover tooltips retain all 5,000 exact subgroup labels
  pt_layer <- sp$layer[[length(sp$layer)]]
  pt_vals <- pt_layer$data$values
  expect_true(is.data.frame(pt_vals))
  expect_equal(nrow(pt_vals), m)
  expect_identical(pt_vals$x_disp[1L], "Sub_0001")
  expect_identical(pt_vals$x_disp[m], "Sub_5000")

  # Missing y values at boundaries still produce valid in-domain ticks
  df5k_na <- df5k
  df5k_na$value[c(1:5, (m - 4L):m)] <- NA_real_
  ch_na <- jg_control_chart(df5k_na, selectable = FALSE)
  ax_na <- .hc_collect_x_axes(vl_spec(ch_na))[[1L]]
  tv_na <- as.integer(unlist(ax_na$values))
  expect_lte(length(tv_na), 12L)
  expect_true(all(tv_na >= 5L & tv_na <= (m - 6L)))
  expect_lt(nchar(ax_na$labelExpr), 1024L)

  # Strict Vega-Lite v6 + vega.parse() audit via Tests/3way/vl_audit.mjs
  .hc_audit_vl6(list(spc_5000 = sp, spc_5000_na = vl_spec(ch_na)))
})

test_that("jg_control_chart preserves exact full label fidelity for small axes (<= 12) and decodes D11 tokens", {
  set.seed(101)
  for (m in c(1L, 8L, 12L)) {
    lbls <- sprintf("Lot_%02d", seq_len(m))
    df_s <- data.frame(
      subgroup = lbls,
      value    = stats::rnorm(m, 10, 0.5),
      cl       = 10,
      ucl      = 11.5,
      lcl      = 8.5,
      stringsAsFactors = FALSE
    )
    sp_s <- vl_spec(jg_control_chart(df_s, selectable = FALSE))
    ax_s <- .hc_collect_x_axes(sp_s)[[1L]]
    expect_identical(as.integer(unlist(ax_s$values)), seq.int(0L, length.out = m))
    expect_identical(ax_s$labelExpr, jg_build_label_expr(lbls))
    for (lb in lbls) {
      expect_true(grepl(lb, ax_s$labelExpr, fixed = TRUE))
    }
  }

  # Boundary M=13 thins to <= 12 ticks
  df13 <- data.frame(
    subgroup = sprintf("Lot_%02d", 1:13),
    value    = stats::rnorm(13, 10, 0.5),
    cl = 10, ucl = 11.5, lcl = 8.5,
    stringsAsFactors = FALSE
  )
  ax13 <- .hc_collect_x_axes(vl_spec(jg_control_chart(df13, selectable = FALSE)))[[1L]]
  expect_lte(length(unlist(ax13$values)), 12L)
  expect_lt(nchar(ax13$labelExpr), 1024L)

  # D11 _end token decoding on categorical x labels inside jasp_test_run
  an <- jaspNg::jasp_analysis(
    name    = "TestSpcCatD11",
    options = jaspNg::jasp_options(),
    fn      = function(data, opts) {
      tok <- data$columns[1L]
      df_d11 <- data.frame(
        subgroup = c(tok, sprintf("Batch_%03d", 2:200)),
        value    = stats::rnorm(200, 10, 1),
        cl = 10, ucl = 13, lcl = 7,
        stringsAsFactors = FALSE
      )
      rep <- jaspNg::jasp_report()
      rep$plot("spc_d11", "SPC D11", jg_control_chart(df_d11, selectable = FALSE))
      rep
    }
  )
  res <- jaspNg::jasp_test_run(
    an,
    data    = data.frame(`Batch Alpha #1` = c(1, 2, 3), check.names = FALSE),
    options = list(),
    encoded = TRUE
  )
  jaspNg::expect_valid_document(res$document)
  jaspNg::expect_no_leaked_tokens(res$document, check_ids = TRUE)
  expect_true(grepl("Batch Alpha #1", jaspNg::jasp_to_json(res$document), fixed = TRUE))
})

test_that("jg_build_label_expr is O(M), keeps small-axis ternary parity, supports values/max_labels, and compiles in VL6", {
  expect_identical(jg_build_label_expr(character(0)), "''")

  # Exact small-axis ternary parity (<= 12 labels, special chars)
  expect_identical(
    jg_build_label_expr(c("Men's", 'Quote"A')),
    "(datum.value == 0 ? \"Men's\" : (datum.value == 1 ? \"Quote\\\"A\" : ''))"
  )
  expect_identical(
    jg_build_label_expr(c("A", "B", "C"), values = c(0L, 500L, 1000L)),
    "(datum.value == 0 ? \"A\" : (datum.value == 500 ? \"B\" : (datum.value == 1000 ? \"C\" : '')))"
  )

  # High-cardinality M=5,000: O(M) unbounded array lookup + bounded max_labels=12
  lvls5k <- sprintf("Sub_%04d", seq_len(5000L))
  t0 <- proc.time()[["elapsed"]]
  e_unbounded <- jg_build_label_expr(lvls5k)
  t1 <- proc.time()[["elapsed"]]
  e_bounded <- jg_build_label_expr(lvls5k, max_labels = 12L)
  t2 <- proc.time()[["elapsed"]]

  expect_lt(t1 - t0, 0.5)
  expect_lt(t2 - t1, 0.5)
  expect_false(grepl("datum.value ==", e_unbounded, fixed = TRUE))
  expect_true(grepl("[datum.value] || ''", e_unbounded, fixed = TRUE))
  expect_lt(nchar(e_bounded), 1024L)
  expect_true(grepl("Sub_0001", e_bounded, fixed = TRUE))
  expect_true(grepl("Sub_5000", e_bounded, fixed = TRUE))

  # Sparse values > 12 entries -> O(1)-depth object lookup
  sparse_v <- seq.int(10L, 200L, by = 10L)
  sparse_l <- sprintf("Tick_%03d", sparse_v)
  e_sparse <- jg_build_label_expr(sparse_l, values = sparse_v)
  expect_true(grepl("[datum.value] || ''", e_sparse, fixed = TRUE))
  expect_false(grepl("datum.value ==", e_sparse, fixed = TRUE))

  # Error validation
  expect_error(jg_build_label_expr(c("A", "B"), values = c(0L)), "same length")
  expect_error(jg_build_label_expr(c("A", "B"), max_labels = 0L), "positive integer")

  # Compile all three labelExpr forms through strict VL6 + vega.parse()
  mk_chart <- function(vals, expr) {
    vl_spec(
      vl_chart(data.frame(x = vals, y = seq_along(vals))) |>
        vl_mark_point(clip = TRUE) |>
        vl_encode(
          x = vl_q("x", axis = vl_axis(title = "X", values = vals, labelExpr = expr)),
          y = vl_q("y", title = "Y")
        )
    )
  }
  .hc_audit_vl6(list(
    expr_unbounded_5k = mk_chart(c(0L, 1000L, 2500L, 4999L), e_unbounded),
    expr_bounded_12   = mk_chart(unique(as.integer(round(seq(0L, 4999L, length.out = 12L)))), e_bounded),
    expr_sparse_20    = mk_chart(sparse_v, e_sparse)
  ))
})
