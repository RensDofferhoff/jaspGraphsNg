# Level 2 custom plot rendering helpers for `jaspNg::jasp_plot_recipe()`.
#
# Rendering-library-specific convenience helpers are explicitly named after the
# graphics system they wrap (`jg_ggplot_render_helper`, `jg_base_plot_render_helper`)
# so R custom plots are NEVER locked to `ggplot2` — authors can use base R, `grid`,
# `qgraph`, `semPlot`, `ragg`, `svglite`, `ggplot2`, or raw SVG strings interchangeably.

.render_graphics_device_bytes <- function(draw_fn, ctx, transparent = FALSE) {
  fmt <- tolower(trimws(as.character(ctx$format %||% "svg")[1L]))
  if (!(fmt %in% c("svg", "png"))) {
    stop(sprintf("Graphics device render helper supports 'svg' and 'png', got '%s'.", fmt), call. = FALSE)
  }
  w_px <- max(64L, as.integer(ctx$width %||% 480L))
  h_px <- max(64L, as.integer(ctx$height %||% 320L))
  dpi  <- max(72L, as.integer(ctx$dpi %||% 96L))
  w_in <- as.numeric(ctx$width_in %||% (w_px / 96.0))
  h_in <- as.numeric(ctx$height_in %||% (h_px / 96.0))
  bg   <- if (isTRUE(transparent)) "transparent" else as.character(ctx$background %||% "#ffffff")

  tmp <- tempfile("jasp_recipe_dev_", fileext = paste0(".", fmt))
  on.exit(if (file.exists(tmp)) try(unlink(tmp), silent = TRUE), add = TRUE)

  dev_opened <- FALSE
  close_dev <- function() {
    if (dev_opened && grDevices::dev.cur() > 1L) {
      try(grDevices::dev.off(), silent = TRUE)
      dev_opened <<- FALSE
    }
  }
  on.exit(close_dev(), add = TRUE)

  if (identical(fmt, "svg")) {
    if (requireNamespace("svglite", quietly = TRUE)) {
      svglite::svglite(tmp, width = w_in, height = h_in, bg = bg)
      dev_opened <- TRUE
    } else {
      grDevices::svg(tmp, width = w_in, height = h_in, bg = bg)
      dev_opened <- TRUE
    }
    draw_fn()
    close_dev()
  } else {
    px_w <- max(1L, as.integer(ctx$pixel_width %||% round(w_px * dpi / 96.0)))
    px_h <- max(1L, as.integer(ctx$pixel_height %||% round(h_px * dpi / 96.0)))
    if (requireNamespace("ragg", quietly = TRUE)) {
      ragg::agg_png(tmp, width = px_w, height = px_h, units = "px", res = dpi, background = bg)
      dev_opened <- TRUE
    } else {
      grDevices::png(tmp, width = px_w, height = px_h, units = "px", res = dpi, bg = bg)
      dev_opened <- TRUE
    }
    draw_fn()
    close_dev()
  }

  sz <- file.info(tmp)$size
  if (is.na(sz) || sz <= 0) {
    stop("Custom plot graphics device produced an empty output file.", call. = FALSE)
  }
  readBin(tmp, what = "raw", n = sz)
}

#' Optional convenience helper to render any base-R / `grid` / `qgraph` / `semPlot` drawing
#' function inside a `jaspNg::jasp_plot_recipe()` at `(ctx$width, ctx$height, ctx$dpi, ctx$format)`.
#'
#' Automatically dispatches `svglite`/`grDevices::svg` for `"svg"` and `ragg::agg_png`/
#' `grDevices::png` for `"png"`, honoring `ctx$background` unless `transparent = TRUE`.
#' @export
jg_base_plot_render_helper <- function(draw_fn, ctx, transparent = FALSE) {
  if (!is.function(draw_fn)) {
    stop("jg_base_plot_render_helper() requires a zero-argument drawing function `draw_fn`.", call. = FALSE)
  }
  .render_graphics_device_bytes(draw_fn, ctx, transparent = transparent)
}

#' Optional convenience helper to render a `ggplot2` (or printable `grid`/`lattice`) plot object
#' inside a `jaspNg::jasp_plot_recipe()` at `(ctx$width, ctx$height, ctx$dpi, ctx$format)`.
#'
#' Explicitly named for `ggplot2` so custom plot recipes stay rendering-library-agnostic.
#' @export
jg_ggplot_render_helper <- function(plot_obj, ctx, transparent = FALSE) {
  if (is.null(plot_obj)) {
    stop("jg_ggplot_render_helper() requires a non-null plot object.", call. = FALSE)
  }
  .render_graphics_device_bytes(function() print(plot_obj), ctx, transparent = transparent)
}

#' Legacy one-shot helper: render a `ggplot2` object or zero-arg base/grid plotting closure to
#' an SVG/PNG asset inside `output_dir` (prefer `jaspNg::jasp_plot_recipe()` +
#' `jg_ggplot_render_helper()` / `jg_base_plot_render_helper()` for resizable & editable plots).
#' @export
jg_render_custom_plot <- function(plot_obj_or_fn,
                                  prefix = "custom",
                                  width_px = 480L,
                                  height_px = 320L,
                                  dpi = 96,
                                  format = c("svg", "png"),
                                  output_dir = NULL,
                                  recipe_key = NULL) {
  format <- match.arg(format)
  ctx <- jaspNg::jasp_current_context()
  out_dir <- output_dir %||% (if (!is.null(ctx)) ctx$output_dir else NULL)
  if (is.null(out_dir) || !nzchar(out_dir)) {
    out_dir <- tempfile("jasp-custom-plot-")
  }
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  w_in <- as.numeric(width_px) / as.numeric(dpi)
  h_in <- as.numeric(height_px) / as.numeric(dpi)
  tmp <- tempfile("jasp_cplot_", fileext = paste0(".", format))
  on.exit(if (file.exists(tmp)) try(unlink(tmp), silent = TRUE), add = TRUE)

  actual_fmt <- format
  draw <- function() {
    if (is.function(plot_obj_or_fn)) {
      plot_obj_or_fn()
    } else {
      print(plot_obj_or_fn)
    }
  }

  if (format == "svg") {
    rendered <- FALSE
    if (requireNamespace("svglite", quietly = TRUE)) {
      svglite::svglite(tmp, width = w_in, height = h_in)
      on.exit(if (grDevices::dev.cur() > 1L) try(grDevices::dev.off(), silent = TRUE), add = TRUE)
      draw()
      grDevices::dev.off()
      rendered <- file.exists(tmp) && file.info(tmp)$size > 0
    }
    if (!rendered) {
      ok_svg <- tryCatch({
        grDevices::svg(tmp, width = w_in, height = h_in)
        draw()
        grDevices::dev.off()
        file.exists(tmp) && file.info(tmp)$size > 0
      }, error = function(e) {
        if (grDevices::dev.cur() > 1L) try(grDevices::dev.off(), silent = TRUE)
        FALSE
      })
      if (!ok_svg) {
        actual_fmt <- "png"
        tmp <- tempfile("jasp_cplot_", fileext = ".png")
        grDevices::png(tmp, width = as.integer(width_px), height = as.integer(height_px), res = dpi)
        draw()
        grDevices::dev.off()
      }
    }
  } else {
    grDevices::png(tmp, width = as.integer(width_px), height = as.integer(height_px), res = dpi)
    draw()
    grDevices::dev.off()
  }

  sz <- file.info(tmp)$size
  raw_bytes <- readBin(tmp, what = "raw", n = sz)
  digest <- jaspNg::jasp_blake3(raw_bytes)
  safe_prefix <- gsub("[^A-Za-z0-9_\\-]+", "_", as.character(prefix))
  fname <- sprintf("custom_%s_%s.%s", safe_prefix, substr(digest, 1L, 12L), actual_fmt)
  dst <- file.path(out_dir, fname)
  if (!file.exists(dst)) {
    tmp_dst <- file.path(out_dir, sprintf(".%s.%d.tmp", fname, Sys.getpid()))
    writeBin(raw_bytes, tmp_dst)
    file.rename(tmp_dst, dst)
  }

  list(
    asset      = fname,
    path       = dst,
    format     = actual_fmt,
    recipe_key = recipe_key %||% digest,
    width      = as.integer(width_px),
    height     = as.integer(height_px)
  )
}
