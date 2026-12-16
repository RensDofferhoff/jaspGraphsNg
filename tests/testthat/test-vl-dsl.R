test_that("vl_* DSL builds valid Vega-Lite v6 JSON with passthrough, lazy data, and I() arrays", {
  df <- data.frame(x = 1:5, y = c(2, 4, 3, 5, 6), g = c("A", "A", "B", "B", "B"), `_row_id` = 0:4, check.names = FALSE)

  chart <- vl_chart(df) |>
    vl_mark_circle(size = 64, stroke = "#0f172a", strokeDash = c(4, 2)) |>
    vl_encode(
      x = vl_q("x", title = "Predictor", scale = vl_scale(zero = FALSE)),
      y = vl_q("y", title = "Outcome", axis = vl_axis(grid = FALSE)),
      color = vl_n("g", legend = NULL),
      opacity = vl_cond("jasp_select", 0.9, 0.2),
      tooltip = list(vl_tooltip("x:Q", format = ".2f"))
    ) |>
    vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE)) |>
    vl_properties(width = 400L, height = 300L)

  expect_s3_class(chart, "jasp_vl_spec")
  # Lazy data.frame preserved BEFORE finalization!
  expect_true(is.data.frame(unclass(chart)$data$values))

  spec <- vl_spec(chart)
  expect_equal(spec[["$schema"]], "https://vega.github.io/schema/vega-lite/v6.json")
  json_txt <- jaspNg::jasp_to_json(spec)
  parsed <- jsonlite::fromJSON(json_txt, simplifyVector = FALSE)

  # Verify JSON arrays even for length-1 lists!
  expect_true(is.list(parsed$params))
  expect_equal(parsed$params[[1L]]$select$fields, list("_row_id"))
  expect_true(is.list(parsed$encoding$tooltip))
  expect_equal(length(parsed$encoding$tooltip), 1L)
  expect_null(parsed$encoding$color$legend)
  expect_equal(parsed$encoding$opacity$condition$param, "jasp_select")
  expect_equal(length(parsed$data$values), 5L)
})

test_that("vl_layer / vl_vconcat / vl_hconcat strip child $schema and support resolve", {
  d <- data.frame(x = 1:3, y = c(1, 2, 3))
  a <- vl_chart(d) |> vl_mark_line() |> vl_encode(x = "x:Q", y = "y:Q")
  b <- vl_chart(d) |> vl_mark_point() |> vl_encode(x = "x:Q", y = "y:Q")
  layered <- vl_layer(a, b) |> vl_resolve_scale(color = "independent")
  s <- unclass(layered)
  expect_equal(s[["$schema"]], "https://vega.github.io/schema/vega-lite/v6.json")
  expect_null(s$layer[[1L]][["$schema"]])
  expect_null(s$layer[[2L]][["$schema"]])
  expect_equal(s$resolve$scale$color, "independent")
})
