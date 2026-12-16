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
  # Box rect layer spans g_idx +/- 0.16 (width = 0.32)
  rect_layer <- Filter(function(l) identical(l$mark$type, "rect"), spec$layer)[[1L]]
  widths <- as.numeric(rect_layer$data$values$x_hi) - as.numeric(rect_layer$data$values$x_lo)
  expect_equal(widths, c(0.32, 0.32), tolerance = 1e-6)
  # Jitter variant
  spec_j <- jg_boxplot(groups = grps, values = vals, show_box = TRUE, show_jitter = TRUE)
  expect_gte(length(spec_j$layer), 6L)
})
