test_that("jg_base_plot_render_helper renders crisp PNG at 300 DPI and SVG without ggplot2", {
  ctx_png <- jaspNg::jasp_plot_render_context(width = 320L, height = 240L, dpi = 300L, format = "png")
  raw_png <- jaspGraphsNg::jg_base_plot_render_helper(function() {
    graphics::par(mar = c(2.5, 2.5, 1.5, 1))
    graphics::plot(1:5, (1:5)^2, pch = 19, col = "#1D4ED8", main = "Base R PNG")
  }, ctx_png)
  expect_true(is.raw(raw_png) && length(raw_png) > 100L)
  expect_equal(raw_png[1:8], as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))
  w <- readBin(raw_png[17:20], "integer", size = 4L, endian = "big")
  h <- readBin(raw_png[21:24], "integer", size = 4L, endian = "big")
  expect_equal(w, ctx_png$pixel_width)
  expect_equal(h, ctx_png$pixel_height)

  ctx_svg <- jaspNg::jasp_plot_render_context(width = 360L, height = 220L, dpi = 96L, format = "svg")
  raw_svg <- jaspGraphsNg::jg_base_plot_render_helper(function() {
    graphics::par(mar = c(2.5, 2.5, 1.5, 1))
    graphics::plot(1:5, 5:1, type = "b", main = "Base R SVG")
  }, ctx_svg)
  svg_txt <- rawToChar(raw_svg)
  expect_true(grepl("<svg", svg_txt, fixed = TRUE))
})

test_that("jg_ggplot_render_helper dispatches print() on printable plot objects", {
  printed <- FALSE
  fake_plot <- structure(list(), class = "fake_printable_gg")
  assign("print.fake_printable_gg", function(x, ...) {
    printed <<- TRUE
    graphics::par(mar = c(2, 2, 1, 1))
    graphics::plot(c(0, 1), c(0, 1), type = "l")
    invisible(x)
  }, envir = globalenv())
  on.exit(rm("print.fake_printable_gg", envir = globalenv()), add = TRUE)

  ctx <- jaspNg::jasp_plot_render_context(width = 240L, height = 180L, dpi = 96L, format = "png")
  raw_png <- jaspGraphsNg::jg_ggplot_render_helper(fake_plot, ctx)
  expect_true(printed)
  expect_equal(raw_png[1:8], as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))
})
