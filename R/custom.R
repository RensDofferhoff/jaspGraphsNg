# Level 2 custom plot escape hatch (`jg_render_custom_plot`).
# Renders any ggplot2/grid/base-R graphics plot into a content-addressed SVG (or PNG fallback)
# ready for `report$custom_plot(id, title, asset = res$asset, recipe_key = res$recipe_key)`.

#' Render a `ggplot2` object or zero-arg base/grid plotting closure to an SVG/PNG asset
#' inside `output_dir` (defaulting to the active `jaspNg::jasp_current_context()$output_dir`).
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
