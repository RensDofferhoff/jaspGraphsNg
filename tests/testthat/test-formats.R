test_that("vl_type_for_column maps column_meta, R vectors, and wire strings accurately", {
  expect_equal(vl_type_for_column(list(data_type = "date", measure = "scale")), "temporal")
  expect_equal(vl_type_for_column(list(data_type = "datetime", measure = "scale")), "temporal")
  expect_equal(vl_type_for_column(list(data_type = "float64", measure = "scale")), "quantitative")
  expect_equal(vl_type_for_column(list(data_type = "int64", measure = "scale")), "quantitative")
  expect_equal(vl_type_for_column(list(data_type = "decimal", measure = "scale")), "quantitative")
  expect_equal(vl_type_for_column(list(data_type = "duration", measure = "scale")), "quantitative")
  expect_equal(vl_type_for_column(list(data_type = "time", measure = "scale")), "quantitative")
  expect_equal(vl_type_for_column(list(data_type = "boolean", measure = "nominal")), "nominal")
  expect_equal(vl_type_for_column(list(data_type = "categorical", measure = "nominal")), "nominal")
  expect_equal(vl_type_for_column(list(data_type = "categorical", measure = "ordinal")), "ordinal")
  expect_equal(vl_type_for_column(list(data_type = "text", measure = "nominal")), "nominal")

  # Native R vectors
  expect_equal(vl_type_for_column(as.Date("2026-01-01")), "temporal")
  expect_equal(vl_type_for_column(as.POSIXct("2026-01-01 12:00:00", tz = "UTC")), "temporal")
  expect_equal(vl_type_for_column(as.difftime(2, units = "hours")), "quantitative")
  expect_equal(vl_type_for_column(c(1.5, 2.5)), "quantitative")
  expect_equal(vl_type_for_column(1:3), "quantitative")
  expect_equal(vl_type_for_column(ordered(c("low", "high"))), "ordinal")
  expect_equal(vl_type_for_column(factor(c("a", "b"))), "nominal")
  expect_equal(vl_type_for_column(c(TRUE, FALSE)), "nominal")
  expect_equal(vl_type_for_column(c("x", "y")), "nominal")

  # Wire strings
  expect_equal(vl_type_for_column("date"), "temporal")
  expect_equal(vl_type_for_column("datetime"), "temporal")
  expect_equal(vl_type_for_column("duration"), "quantitative")
  expect_equal(vl_type_for_column("ordinal"), "ordinal")
})

test_that("vl_axis_format_for_meta emits clean theme-free Vega-Lite v6 axis options", {
  forbidden <- c(
    "labelColor", "titleColor", "gridColor", "domainColor", "tickColor",
    "labelFont", "titleFont", "labelFontSize", "titleFontSize", "background", "config"
  )
  check_theme_free <- function(x) {
    if (is.list(x)) {
      leaked <- intersect(names(x), forbidden)
      expect_equal(length(leaked), 0L, info = paste("Leaked theme keys:", paste(leaked, collapse = ", ")))
      for (el in x) check_theme_free(el)
    }
  }

  ax_usd <- vl_axis_format_for_meta(list(display_name = "Sales", data_type = "decimal", semantic = "currency", currency_code = "USD"))
  expect_true(grepl("$", ax_usd$labelExpr, fixed = TRUE))
  expect_true(grepl(",.2f", ax_usd$labelExpr, fixed = TRUE))
  expect_equal(ax_usd$title, "Sales (USD)")
  check_theme_free(ax_usd)

  ax_eur <- vl_axis_format_for_meta(list(display_name = "Revenue", data_type = "decimal", semantic = "currency", currency_code = "EUR"))
  expect_true(grepl("\u20ac", ax_eur$labelExpr, fixed = TRUE))
  expect_equal(ax_eur$title, "Revenue (EUR)")
  check_theme_free(ax_eur)

  ax_gbp <- vl_axis_format_for_meta(list(display_name = "Price", data_type = "decimal", semantic = "currency", currency_code = "GBP"))
  expect_true(grepl("\u00a3", ax_gbp$labelExpr, fixed = TRUE))

  ax_jpy <- vl_axis_format_for_meta(list(display_name = "Cost", data_type = "decimal", semantic = "currency", currency_code = "JPY"))
  expect_true(grepl("\u00a5", ax_jpy$labelExpr, fixed = TRUE))
  expect_true(grepl(",.0f", ax_jpy$labelExpr, fixed = TRUE))

  ax_chf <- vl_axis_format_for_meta(list(display_name = "Balance", data_type = "decimal", semantic = "currency", currency_code = "CHF"))
  expect_true(grepl("CHF ", ax_chf$labelExpr, fixed = TRUE))

  ax_pct <- vl_axis_format_for_meta(list(display_name = "Rate", data_type = "float64", semantic = "percent"))
  expect_equal(ax_pct$format, ".1%")
  expect_equal(ax_pct$title, "Rate")
  check_theme_free(ax_pct)

  ax_unit <- vl_axis_format_for_meta(list(display_name = "Diameter", data_type = "float64", semantic = "unit", unit_label = "mm"))
  expect_equal(ax_unit$title, "Diameter (mm)")
  check_theme_free(ax_unit)

  ax_date <- vl_axis_format_for_meta(list(display_name = "Order Date", data_type = "date"))
  expect_equal(ax_date$format, "%Y-%m-%d")
  expect_equal(ax_date$title, "Order Date")

  ax_dt <- vl_axis_format_for_meta(list(display_name = "Timestamp", data_type = "datetime", timezone = "Europe/Amsterdam"))
  expect_equal(ax_dt$format, "%Y-%m-%d %H:%M")
  expect_equal(ax_dt$title, "Timestamp (Europe/Amsterdam)")

  ax_dur <- vl_axis_format_for_meta(list(display_name = "Cycle", data_type = "duration", duration_unit = "h"))
  expect_true(grepl(" h", ax_dur$labelExpr, fixed = TRUE))
  expect_equal(ax_dur$title, "Cycle (h)")
  check_theme_free(ax_dur)

  # Compile real Vega-Lite v6 chart specs using these helpers via Node if available
  df <- data.frame(
    d = c("2026-01-01", "2026-01-08", "2026-01-15"),
    ts = c("2026-01-01T09:00:00Z", "2026-01-01T12:30:00Z", "2026-01-01T16:45:00Z"),
    rev = c(1250.5, 1890.0, 1620.75),
    rate = c(0.125, 0.25, 0.18),
    dur = c(1.5, 2.25, 3.0),
    tod = c(28800, 43200, 61200),
    stringsAsFactors = FALSE
  )
  m_date <- list(display_name = "Order Date", data_type = "date")
  m_dt   <- list(display_name = "Event Time", data_type = "datetime", timezone = "Europe/Amsterdam")
  m_eur  <- list(display_name = "Revenue", data_type = "decimal", semantic = "currency", currency_code = "EUR")
  m_chf  <- list(display_name = "Balance", data_type = "decimal", semantic = "currency", currency_code = "CHF")
  m_pct  <- list(display_name = "Rate", data_type = "float64", semantic = "percent")
  m_dur  <- list(display_name = "Duration", data_type = "duration", duration_unit = "h")
  m_time <- list(display_name = "Clock", data_type = "time")

  specs <- list(
    vl_spec(
      vl_chart(df) |>
        vl_mark_line(clip = TRUE) |>
        vl_encode(
          x = vl_temporal_x("d", meta = m_date),
          y = vl_q("rev", axis = do.call(vl_axis, vl_axis_format_for_meta(m_eur))),
          tooltip = list(vl_temporal_tooltip("d", meta = m_date), vl_tooltip("rev:Q"))
        )
    ),
    vl_spec(
      vl_chart(df) |>
        vl_mark_line(clip = TRUE) |>
        vl_encode(
          x = vl_temporal_x("ts", meta = m_dt),
          y = vl_q("rev", axis = do.call(vl_axis, vl_axis_format_for_meta(m_chf))),
          tooltip = list(vl_temporal_tooltip("ts", meta = m_dt), vl_tooltip("rev:Q"))
        )
    ),
    vl_spec(
      vl_chart(df) |>
        vl_mark_bar(clip = TRUE) |>
        vl_encode(
          x = vl_temporal_x("d", meta = m_date),
          y = vl_q("rate", axis = do.call(vl_axis, vl_axis_format_for_meta(m_pct)))
        )
    ),
    vl_spec(
      vl_chart(df) |>
        vl_mark_point(clip = TRUE) |>
        vl_encode(
          x = vl_temporal_x("d", meta = m_date),
          y = vl_q("dur", axis = do.call(vl_axis, vl_axis_format_for_meta(m_dur)))
        )
    ),
    vl_spec(
      vl_chart(df) |>
        vl_mark_point(clip = TRUE) |>
        vl_encode(
          x = vl_temporal_x("d", meta = m_date),
          y = vl_q("tod", axis = do.call(vl_axis, vl_axis_format_for_meta(m_time)))
        )
    )
  )
  for (sp in specs) check_theme_free(sp)

  # Strict Node Vega-Lite v6 + Vega compile (0 errors / 0 warnings)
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
    expect_true(any(grepl("VL6_OK:5", res, fixed = TRUE)), info = paste(res, collapse = "\n"))
  }
})
