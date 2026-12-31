# Theme-free Vega-Lite v6 distribution visualization builder (`jaspGraphsNg`).
# Covers continuous PDF/CDF/QF curves and discrete PMF/CMF lollipops/bars with
# shaded highlight regions, point-mass spikes, overlay curves, empirical underlays,
# and optional credible/confidence interval whiskers.

.jg_dist_hist_bins <- function(vals) {
  edges <- jg_histogram_bin_edges(vals, bin_width_type = "sturges")$edges
  k <- length(edges) - 1L
  if (k < 1L) {
    v0 <- vals[1L]
    return(data.frame(bin_start = v0 - 0.5, bin_end = v0 + 0.5, y = 1.0))
  }
  idx <- findInterval(vals, edges, rightmost.closed = TRUE, all.inside = TRUE)
  cnts <- tabulate(idx, nbins = k)
  widths <- diff(edges)
  n_tot <- length(vals)
  dens <- ifelse(widths > 0 & n_tot > 0L, cnts / (n_tot * widths), 0.0)
  data.frame(
    bin_start = as.numeric(edges[-length(edges)]),
    bin_end   = as.numeric(edges[-1L]),
    y         = as.numeric(dens)
  )
}

#' Build a theme-free Vega-Lite v6 continuous or discrete distribution plot.
#'
#' Supports continuous PDF/CDF/QF curves and discrete PMF/CMF lollipops, shaded
#' highlight intervals/tails (`highlight_df`), point-mass spikes (`spike_df`),
#' multi-series overlay curves (`overlay_df` with legend), empirical histogram /
#' ECDF / bar underlays (`empirical_df`), and optional median + interval whisker.
#' @export
jg_distribution_plot <- function(x, y,
                                 type = c("continuous", "discrete"),
                                 curve_label = "Density",
                                 x_label = "x",
                                 y_label = NULL,
                                 highlight_df = NULL,
                                 spike_df = NULL,
                                 overlay_df = NULL,
                                 empirical_df = NULL,
                                 empirical_type = c("none", "histogram", "ecdf", "bar"),
                                 median = NULL,
                                 ci_lower = NULL,
                                 ci_upper = NULL,
                                 ci_level = 0.95,
                                 x_domain = NULL,
                                 y_domain = NULL,
                                 width = 460L, height = 300L) {
  type <- match.arg(type)
  empirical_type <- match.arg(empirical_type)

  x_arr <- as.numeric(x)
  y_arr <- as.numeric(y)
  if (length(x_arr) != length(y_arr) || length(x_arr) == 0L) {
    stop("jg_distribution_plot requires non-empty, equal-length x and y vectors.", call. = FALSE)
  }
  ok <- is.finite(x_arr) & is.finite(y_arr)
  x_arr <- x_arr[ok]
  y_arr <- y_arr[ok]
  if (length(x_arr) == 0L) {
    stop("jg_distribution_plot requires at least one finite (x, y) pair.", call. = FALSE)
  }

  curve_label <- .decode_lbl(curve_label)
  x_label <- .decode_lbl(x_label)
  y_label <- if (is.null(y_label)) curve_label else .decode_lbl(y_label)

  # Normalize optional overlay_df
  ov_df <- NULL
  if (!is.null(overlay_df) && is.data.frame(overlay_df) && nrow(overlay_df) > 0L) {
    if (!all(c("x", "y") %in% names(overlay_df))) {
      stop("overlay_df must contain columns 'x' and 'y'.", call. = FALSE)
    }
    ox <- as.numeric(overlay_df$x)
    oy <- as.numeric(overlay_df$y)
    os <- if ("series" %in% names(overlay_df)) {
      vapply(as.character(overlay_df$series), .decode_lbl, character(1L), USE.NAMES = FALSE)
    } else if ("group" %in% names(overlay_df)) {
      vapply(as.character(overlay_df$group), .decode_lbl, character(1L), USE.NAMES = FALSE)
    } else {
      rep("Overlay", length(ox))
    }
    ook <- is.finite(ox) & is.finite(oy) & !is.na(os)
    if (any(ook)) {
      ov_df <- data.frame(
        x      = ox[ook],
        y      = oy[ook],
        series = os[ook],
        order  = seq_len(sum(ook)),
        stringsAsFactors = FALSE
      )
    }
  }
  has_overlay <- !is.null(ov_df) && nrow(ov_df) > 0L

  # Normalize optional highlight_df
  hl_df <- NULL
  if (!is.null(highlight_df) && is.data.frame(highlight_df) && nrow(highlight_df) > 0L) {
    if (!all(c("x", "y") %in% names(highlight_df))) {
      stop("highlight_df must contain columns 'x' and 'y'.", call. = FALSE)
    }
    hx <- as.numeric(highlight_df$x)
    hy <- as.numeric(highlight_df$y)
    hok <- is.finite(hx) & is.finite(hy)
    if (any(hok)) {
      hreg <- if ("region" %in% names(highlight_df)) {
        vapply(as.character(highlight_df$region[hok]), .decode_lbl, character(1L), USE.NAMES = FALSE)
      } else if ("group" %in% names(highlight_df)) {
        vapply(as.character(highlight_df$group[hok]), .decode_lbl, character(1L), USE.NAMES = FALSE)
      } else {
        rep("Highlight", sum(hok))
      }
      hy0 <- if ("y0" %in% names(highlight_df)) {
        as.numeric(highlight_df$y0[hok])
      } else {
        rep(0.0, sum(hok))
      }
      hy0[!is.finite(hy0)] <- 0.0
      hl_df <- data.frame(
        x      = hx[hok],
        y0     = hy0,
        y      = hy[hok],
        region = hreg,
        order  = seq_len(sum(hok)),
        stringsAsFactors = FALSE
      )
    }
  }

  # Normalize optional spike_df
  sp_df <- NULL
  if (!is.null(spike_df) && is.data.frame(spike_df) && nrow(spike_df) > 0L) {
    if (!all(c("x", "y") %in% names(spike_df))) {
      stop("spike_df must contain columns 'x' and 'y'.", call. = FALSE)
    }
    sx <- as.numeric(spike_df$x)
    sy <- as.numeric(spike_df$y)
    sok <- is.finite(sx) & is.finite(sy)
    if (any(sok)) {
      slbl <- if ("label" %in% names(spike_df)) {
        vapply(as.character(spike_df$label[sok]), .decode_lbl, character(1L), USE.NAMES = FALSE)
      } else {
        rep("Point mass", sum(sok))
      }
      sp_df <- data.frame(
        x     = sx[sok],
        y0    = rep(0.0, sum(sok)),
        y     = sy[sok],
        label = slbl,
        stringsAsFactors = FALSE
      )
    }
  }

  # Normalize optional empirical_df
  emp_df <- NULL
  emp_kind <- "none"
  if (!identical(empirical_type, "none") && !is.null(empirical_df) &&
      is.data.frame(empirical_df) && nrow(empirical_df) > 0L) {
    emp_kind <- empirical_type
    if (identical(emp_kind, "histogram")) {
      if (all(c("bin_start", "bin_end") %in% names(empirical_df))) {
        ey_col <- intersect(c("y", "density", "count"), names(empirical_df))[1L]
        if (is.na(ey_col)) stop("empirical_df histogram requires a 'y', 'density', or 'count' column.", call. = FALSE)
        bs <- as.numeric(empirical_df$bin_start)
        be <- as.numeric(empirical_df$bin_end)
        ey <- as.numeric(empirical_df[[ey_col]])
        eok <- is.finite(bs) & is.finite(be) & is.finite(ey)
        if (any(eok)) emp_df <- data.frame(bin_start = bs[eok], bin_end = be[eok], y = ey[eok])
      } else if (all(c("x", "y") %in% names(empirical_df))) {
        ex <- as.numeric(empirical_df$x)
        ey <- as.numeric(empirical_df$y)
        eok <- is.finite(ex) & is.finite(ey)
        if (any(eok)) emp_df <- data.frame(x = ex[eok], y = ey[eok])
      } else {
        val_col <- intersect(c("x", "value", names(empirical_df)[1L]), names(empirical_df))[1L]
        ev <- as.numeric(empirical_df[[val_col]])
        ev <- ev[is.finite(ev)]
        if (length(ev) >= 1L) emp_df <- .jg_dist_hist_bins(ev)
      }
    } else if (identical(emp_kind, "ecdf")) {
      if (all(c("x", "y") %in% names(empirical_df))) {
        ex <- as.numeric(empirical_df$x)
        ey <- as.numeric(empirical_df$y)
        eok <- is.finite(ex) & is.finite(ey)
        if (any(eok)) {
          ord <- order(ex[eok])
          emp_df <- data.frame(x = ex[eok][ord], y = ey[eok][ord], order = seq_len(sum(eok)))
        }
      } else {
        val_col <- intersect(c("x", "value", names(empirical_df)[1L]), names(empirical_df))[1L]
        ev <- sort(as.numeric(empirical_df[[val_col]]))
        ev <- ev[is.finite(ev)]
        if (length(ev) >= 1L) {
          emp_df <- data.frame(x = ev, y = seq_along(ev) / length(ev), order = seq_along(ev))
        }
      }
    } else if (identical(emp_kind, "bar")) {
      if (all(c("x", "y") %in% names(empirical_df))) {
        ex <- as.numeric(empirical_df$x)
        ey <- as.numeric(empirical_df$y)
        eok <- is.finite(ex) & is.finite(ey)
        if (any(eok)) emp_df <- data.frame(x = ex[eok], y = ey[eok])
      } else {
        val_col <- intersect(c("x", "value", names(empirical_df)[1L]), names(empirical_df))[1L]
        ev <- as.numeric(empirical_df[[val_col]])
        ev <- ev[is.finite(ev)]
        if (length(ev) >= 1L) {
          tb <- table(ev)
          emp_df <- data.frame(x = as.numeric(names(tb)), y = as.numeric(tb) / length(ev))
        }
      }
    }
  }

  # Compute global y range (including CrI whisker headroom if requested)
  all_y <- y_arr
  if (!is.null(ov_df)) all_y <- c(all_y, ov_df$y)
  if (!is.null(hl_df)) all_y <- c(all_y, hl_df$y, hl_df$y0)
  if (!is.null(sp_df)) all_y <- c(all_y, sp_df$y)
  if (!is.null(emp_df) && "y" %in% names(emp_df)) all_y <- c(all_y, emp_df$y)
  all_y <- all_y[is.finite(all_y)]
  min_y <- if (length(all_y) > 0L) min(all_y) else 0.0
  max_y <- if (length(all_y) > 0L) max(all_y) else 1.0

  has_ci <- !is.null(ci_lower) && !is.null(ci_upper) &&
    is.finite(as.numeric(ci_lower)[1L]) && is.finite(as.numeric(ci_upper)[1L])
  has_med <- !is.null(median) && is.finite(as.numeric(median)[1L])

  x_scale <- if (!is.null(x_domain) && length(x_domain) == 2L) {
    vl_scale(domain = as.numeric(x_domain), zero = FALSE)
  } else {
    vl_scale(zero = FALSE)
  }

  span_y <- max(max_y - min(0.0, min_y), max_y - min_y, 1e-6)
  ci_y <- max_y + 0.08 * span_y
  if (!is.null(y_domain) && length(y_domain) == 2L) {
    y_scale <- vl_scale(domain = as.numeric(y_domain), zero = FALSE)
    y_dom_num <- as.numeric(y_domain)
    ci_y <- y_dom_num[1L] + 0.92 * (y_dom_num[2L] - y_dom_num[1L])
  } else if (has_ci) {
    y_lo <- if (min_y >= 0.0) 0.0 else min_y - 0.05 * span_y
    y_hi <- max_y + 0.16 * span_y
    y_scale <- vl_scale(domain = c(y_lo, y_hi), zero = (min_y >= 0.0))
  } else {
    y_scale <- vl_scale(zero = (min_y >= 0.0))
  }

  x_enc <- vl_q("x", title = x_label, scale = x_scale)
  y_enc <- vl_q("y", title = y_label, scale = y_scale)

  series_order <- if (has_overlay) unique(c(curve_label, unique(ov_df$series))) else curve_label
  c_enc <- if (has_overlay) {
    vl_n("series", title = "Distribution", sort = series_order, legend = vl_legend(title = "Distribution"))
  } else {
    NULL
  }

  layers <- list()

  # 1. Empirical underlay (drawn first so theoretical distribution sits on top)
  if (!is.null(emp_df) && nrow(emp_df) > 0L) {
    if (identical(emp_kind, "histogram") && all(c("bin_start", "bin_end") %in% names(emp_df))) {
      layers[[length(layers) + 1L]] <- vl_chart(emp_df) |>
        vl_mark_bar(opacity = 0.30, strokeWidth = 0.5, clip = TRUE) |>
        vl_encode(
          x  = vl_q("bin_start", title = x_label, bin = list(binned = TRUE), scale = x_scale),
          x2 = vl_field("bin_end"),
          y  = y_enc,
          tooltip = list(
            vl_tooltip("bin_start:Q", format = ".3f", title = "Bin Start"),
            vl_tooltip("bin_end:Q", format = ".3f", title = "Bin End"),
            vl_tooltip("y:Q", format = ".4f", title = y_label)
          )
        )
    } else if (identical(emp_kind, "ecdf")) {
      layers[[length(layers) + 1L]] <- vl_chart(emp_df) |>
        vl_mark_line(interpolate = "step-after", strokeWidth = 1.6, opacity = 0.65, strokeDash = c(4, 3), clip = TRUE) |>
        vl_encode(
          x     = x_enc,
          y     = y_enc,
          order = vl_q("order"),
          tooltip = list(
            vl_tooltip("x:Q", format = ".3f", title = x_label),
            vl_tooltip("y:Q", format = ".4f", title = "Empirical CDF")
          )
        )
    } else {
      layers[[length(layers) + 1L]] <- vl_chart(emp_df) |>
        vl_mark_bar(opacity = 0.32, width = 10, clip = TRUE) |>
        vl_encode(
          x = x_enc,
          y = y_enc,
          tooltip = list(
            vl_tooltip("x:Q", format = ".3f", title = x_label),
            vl_tooltip("y:Q", format = ".4f", title = "Empirical")
          )
        )
    }
  }

  # 2. Highlighted shaded intervals / tails
  if (!is.null(hl_df) && nrow(hl_df) > 0L) {
    if (identical(type, "continuous")) {
      layers[[length(layers) + 1L]] <- vl_chart(hl_df) |>
        vl_mark_area(opacity = 0.32, clip = TRUE) |>
        vl_encode(
          x      = x_enc,
          y      = vl_q("y0", title = y_label, scale = y_scale),
          y2     = vl_field("y"),
          detail = vl_n("region"),
          tooltip = list(
            vl_tooltip("region:N", title = "Region"),
            vl_tooltip("x:Q", format = ".3f", title = x_label),
            vl_tooltip("y:Q", format = ".4f", title = y_label)
          )
        )
    } else {
      layers[[length(layers) + 1L]] <- vl_chart(hl_df) |>
        vl_mark_bar(opacity = 0.45, width = 12, clip = TRUE) |>
        vl_encode(
          x = x_enc,
          y = y_enc,
          tooltip = list(
            vl_tooltip("region:N", title = "Region"),
            vl_tooltip("x:Q", format = ".3f", title = x_label),
            vl_tooltip("y:Q", format = ".4f", title = y_label)
          )
        )
    }
  }

  # 3. Primary distribution (+ overlays)
  if (identical(type, "continuous")) {
    if (!has_overlay) {
      base_df <- data.frame(x = x_arr, y = y_arr, order = seq_along(x_arr))
      if (is.null(hl_df) && min_y >= 0.0) {
        layers[[length(layers) + 1L]] <- vl_chart(base_df) |>
          vl_mark_area(opacity = 0.14, clip = TRUE) |>
          vl_encode(x = x_enc, y = y_enc)
      }
      layers[[length(layers) + 1L]] <- vl_chart(base_df) |>
        vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
        vl_encode(
          x     = x_enc,
          y     = y_enc,
          order = vl_q("order"),
          tooltip = list(
            vl_tooltip("x:Q", format = ".3f", title = x_label),
            vl_tooltip("y:Q", format = ".4f", title = y_label)
          )
        )
    } else {
      comb_df <- rbind(
        data.frame(
          x      = x_arr,
          y      = y_arr,
          series = rep(curve_label, length(x_arr)),
          order  = seq_along(x_arr),
          stringsAsFactors = FALSE
        ),
        ov_df
      )
      layers[[length(layers) + 1L]] <- vl_chart(comb_df) |>
        vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
        vl_encode(
          x     = x_enc,
          y     = y_enc,
          color = c_enc,
          order = vl_q("order"),
          tooltip = list(
            vl_tooltip("series:N", title = "Distribution"),
            vl_tooltip("x:Q", format = ".3f", title = x_label),
            vl_tooltip("y:Q", format = ".4f", title = y_label)
          )
        )
    }
  } else {
    disc_df <- data.frame(
      x      = x_arr,
      y0     = rep(0.0, length(x_arr)),
      y      = y_arr,
      series = rep(curve_label, length(x_arr)),
      stringsAsFactors = FALSE
    )
    stem_enc <- list(x = x_enc, y = vl_q("y0", title = y_label, scale = y_scale), y2 = vl_field("y"))
    dot_tt <- list(
      vl_tooltip("x:Q", format = ".3g", title = x_label),
      vl_tooltip("y:Q", format = ".4f", title = y_label)
    )
    dot_enc <- list(x = x_enc, y = y_enc, tooltip = dot_tt)
    if (has_overlay) {
      stem_enc$color <- c_enc
      dot_enc$color  <- c_enc
      dot_enc$tooltip <- c(list(vl_tooltip("series:N", title = "Distribution")), dot_tt)
    }
    layers[[length(layers) + 1L]] <- do.call(
      vl_encode,
      c(list(vl_chart(disc_df) |> vl_mark_rule(strokeWidth = 2.0, clip = TRUE)), stem_enc)
    )
    layers[[length(layers) + 1L]] <- do.call(
      vl_encode,
      c(list(vl_chart(disc_df) |> vl_mark_point(filled = TRUE, size = 55, clip = TRUE)), dot_enc)
    )

    if (has_overlay) {
      layers[[length(layers) + 1L]] <- vl_chart(ov_df) |>
        vl_mark_line(strokeWidth = 2.0, strokeDash = c(6, 3), clip = TRUE) |>
        vl_encode(
          x     = x_enc,
          y     = y_enc,
          color = c_enc,
          order = vl_q("order"),
          tooltip = list(
            vl_tooltip("series:N", title = "Distribution"),
            vl_tooltip("x:Q", format = ".3f", title = x_label),
            vl_tooltip("y:Q", format = ".4f", title = y_label)
          )
        )
    }
  }

  # 4. Point-mass spikes
  if (!is.null(sp_df) && nrow(sp_df) > 0L) {
    sp_tt <- list(
      vl_tooltip("label:N", title = "Spike"),
      vl_tooltip("x:Q", format = ".3f", title = x_label),
      vl_tooltip("y:Q", format = ".4f", title = y_label)
    )
    layers[[length(layers) + 1L]] <- vl_chart(sp_df) |>
      vl_mark_rule(strokeWidth = 2.4, clip = TRUE) |>
      vl_encode(x = x_enc, y = vl_q("y0", scale = y_scale), y2 = vl_field("y"), tooltip = sp_tt)
    layers[[length(layers) + 1L]] <- vl_chart(sp_df) |>
      vl_mark_point(filled = TRUE, size = 75, shape = "diamond", clip = TRUE) |>
      vl_encode(x = x_enc, y = y_enc, tooltip = sp_tt)
  }

  # 5. Optional CrI whisker + median dot
  ci_pct <- if (is.finite(as.numeric(ci_level)[1L])) {
    cl <- as.numeric(ci_level)[1L]
    if (cl <= 1.0) as.integer(round(cl * 100.0)) else as.integer(round(cl))
  } else {
    95L
  }
  if (has_ci) {
    lo_v <- as.numeric(ci_lower)[1L]
    hi_v <- as.numeric(ci_upper)[1L]
    ci_df <- data.frame(lo = lo_v, hi = hi_v, y = ci_y)
    layers[[length(layers) + 1L]] <- vl_chart(ci_df) |>
      vl_mark_rule(strokeWidth = 2.2, clip = TRUE) |>
      vl_encode(
        x  = vl_q("lo", scale = x_scale),
        x2 = vl_field("hi"),
        y  = vl_q("y", scale = y_scale),
        tooltip = list(
          vl_tooltip("lo:Q", format = ".4f", title = sprintf("%d%% CI Lower", ci_pct)),
          vl_tooltip("hi:Q", format = ".4f", title = sprintf("%d%% CI Upper", ci_pct))
        )
      )
    ticks_df <- data.frame(
      x     = c(lo_v, hi_v),
      y     = c(ci_y, ci_y),
      label = c(sprintf("%d%% CI Lower", ci_pct), sprintf("%d%% CI Upper", ci_pct)),
      stringsAsFactors = FALSE
    )
    layers[[length(layers) + 1L]] <- vl_chart(ticks_df) |>
      vl_mark_tick(thickness = 2.0, size = 10, orient = "vertical", clip = TRUE) |>
      vl_encode(
        x = vl_q("x", scale = x_scale),
        y = vl_q("y", scale = y_scale),
        tooltip = list(
          vl_tooltip("label:N", title = "Bound"),
          vl_tooltip("x:Q", format = ".4f", title = x_label)
        )
      )
    if (has_med) {
      med_df <- data.frame(x = as.numeric(median)[1L], y = ci_y, label = "Median", stringsAsFactors = FALSE)
      layers[[length(layers) + 1L]] <- vl_chart(med_df) |>
        vl_mark_point(filled = TRUE, size = 70, clip = TRUE) |>
        vl_encode(
          x = vl_q("x", scale = x_scale),
          y = vl_q("y", scale = y_scale),
          tooltip = list(
            vl_tooltip("label:N", title = "Summary"),
            vl_tooltip("x:Q", format = ".4f", title = x_label)
          )
        )
    }
  } else if (has_med) {
    med_df <- data.frame(x = as.numeric(median)[1L], label = "Median", stringsAsFactors = FALSE)
    layers[[length(layers) + 1L]] <- vl_chart(med_df) |>
      vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.5, opacity = 0.75, clip = TRUE) |>
      vl_encode(
        x = vl_q("x", scale = x_scale),
        tooltip = list(
          vl_tooltip("label:N", title = "Summary"),
          vl_tooltip("x:Q", format = ".4f", title = x_label)
        )
      )
  }

  chart <- if (length(layers) == 1L) layers[[1L]] else vl_layer(layers)
  if (has_overlay && length(layers) > 1L) {
    chart <- chart |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
  }
  chart |> vl_properties(width = as.integer(width), height = as.integer(height))
}
