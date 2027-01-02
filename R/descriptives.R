# Canonical theme-free descriptive & distribution plots for JASP NG (`jaspGraphsNg`).
# Parity with Python `jasp_graphs.descriptives` targeting Vega-Lite v6 & `@jasp/results-ui`.

.decode_lbl <- function(s) {
  if (is.null(s)) return("")
  jaspNg::jasp_decode(as.character(s)[1L])
}

.auto_hist_bins <- function(x) {
  n <- length(x)
  if (n < 2L) return(1L)
  rng <- max(x) - min(x)
  if (!is.finite(rng) || rng <= 0) return(1L)
  nb_sturges <- as.integer(ceiling(log2(n) + 1.0))
  iqr_val <- stats::IQR(x)
  nb_fd <- if (is.finite(iqr_val) && iqr_val > 0) {
    h <- 2.0 * iqr_val * (n^(-1.0 / 3.0))
    if (is.finite(h) && h > 0) as.integer(ceiling(rng / h)) else 1L
  } else {
    1L
  }
  max(2L, min(512L, max(nb_sturges, nb_fd)))
}

.gaussian_kde <- function(vals, grid) {
  .jg_gaussian_kde_at(vals, grid)
}

#' Build JASP's Descriptives Plot (group Mean/Median +/- CI/SE error bars + optional connecting line).
#' @export
jg_descriptives_interval <- function(groups, estimates, ci_lower, ci_upper,
                                     group_order = NULL,
                                     group_label = "Group",
                                     value_label = "Value",
                                     interval_label = "95% CI",
                                     connect_groups = TRUE,
                                     reference_value = NULL,
                                     width = 420L, height = 300L) {
  groups <- as.character(groups)
  estimates <- as.numeric(estimates)
  ci_lower <- as.numeric(ci_lower)
  ci_upper <- as.numeric(ci_upper)
  n <- length(groups)
  if (n == 0L || length(estimates) != n || length(ci_lower) != n || length(ci_upper) != n) {
    stop("groups, estimates, ci_lower, and ci_upper must be non-empty and equal length", call. = FALSE)
  }
  if (!is.null(group_order) && length(group_order) > 0L) {
    g_ord <- as.character(group_order)
    rk <- match(groups, g_ord)
    rk[is.na(rk)] <- length(g_ord) + 1L
    ord_i <- order(rk, seq_len(n))
    groups <- groups[ord_i]
    estimates <- estimates[ord_i]
    ci_lower <- ci_lower[ord_i]
    ci_upper <- ci_upper[ord_i]
  }

  group_label <- .decode_lbl(group_label)
  value_label <- .decode_lbl(value_label)
  interval_label <- .decode_lbl(interval_label)

  df <- data.frame(
    group    = groups,
    estimate = estimates,
    ci_lo    = ci_lower,
    ci_hi    = ci_upper,
    stringsAsFactors = FALSE
  )

  y_title <- if (nzchar(interval_label)) sprintf("%s (%s)", value_label, interval_label) else value_label
  x_enc <- vl_n("group", title = group_label, sort = groups)

  err <- vl_chart(df) |>
    vl_mark_errorbar(ticks = list(size = 14)) |>
    vl_encode(
      x  = x_enc,
      y  = vl_q("ci_lo", title = y_title, scale = vl_scale(zero = FALSE)),
      y2 = vl_field("ci_hi")
    )

  pts <- vl_chart(df) |>
    vl_mark_point(filled = TRUE, size = 85) |>
    vl_encode(
      x = x_enc,
      y = vl_q("estimate", title = y_title),
      tooltip = list(
        vl_tooltip("group:N", title = group_label),
        vl_tooltip("estimate:Q", format = ".3f", title = "Estimate"),
        vl_tooltip("ci_lo:Q", format = ".3f", title = "Lower"),
        vl_tooltip("ci_hi:Q", format = ".3f", title = "Upper")
      )
    )

  layers <- list()
  if (!is.null(reference_value) && is.finite(as.numeric(reference_value)[1L])) {
    layers[[length(layers) + 1L]] <- vl_chart(data.frame(y = as.numeric(reference_value)[1L])) |>
      vl_mark_rule(strokeDash = c(5, 4), opacity = 0.65, strokeWidth = 1.2) |>
      vl_encode(y = vl_q("y", title = y_title))
  }
  if (isTRUE(connect_groups) && n >= 2L) {
    layers[[length(layers) + 1L]] <- vl_chart(df) |>
      vl_mark_line(strokeWidth = 1.5) |>
      vl_encode(x = x_enc, y = vl_q("estimate"))
  }
  layers <- c(layers, list(err, pts))
  vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build JASP's Bar Plot (bars with optional CI/SE error bars, optional zero-fixed axis & reference rule).
#' @export
jg_bar_plot <- function(groups, estimates,
                        ci_lower = NULL, ci_upper = NULL,
                        group_order = NULL,
                        group_label = "Group",
                        value_label = "Value",
                        interval_label = "",
                        fix_zero = TRUE,
                        reference_value = NULL,
                        width = 420L, height = 300L) {
  groups <- as.character(groups)
  estimates <- as.numeric(estimates)
  n <- length(groups)
  if (n == 0L || length(estimates) != n) {
    stop("groups and estimates must be non-empty and equal length", call. = FALSE)
  }

  group_label <- .decode_lbl(group_label)
  value_label <- .decode_lbl(value_label)
  interval_label <- .decode_lbl(interval_label)

  has_err <- !is.null(ci_lower) && !is.null(ci_upper)
  if (has_err) {
    ci_lower <- as.numeric(ci_lower)
    ci_upper <- as.numeric(ci_upper)
    if (length(ci_lower) != n || length(ci_upper) != n) {
      stop("ci_lower and ci_upper must match groups length", call. = FALSE)
    }
  }
  if (!is.null(group_order) && length(group_order) > 0L) {
    g_ord <- as.character(group_order)
    rk <- match(groups, g_ord)
    rk[is.na(rk)] <- length(g_ord) + 1L
    ord_i <- order(rk, seq_len(n))
    groups <- groups[ord_i]
    estimates <- estimates[ord_i]
    if (has_err) {
      ci_lower <- ci_lower[ord_i]
      ci_upper <- ci_upper[ord_i]
    }
  }

  df <- data.frame(group = groups, estimate = estimates, stringsAsFactors = FALSE)
  tooltips <- list(
    vl_tooltip("group:N", title = group_label),
    vl_tooltip("estimate:Q", format = ".3f", title = "Mean")
  )
  if (has_err) {
    df$ci_lo <- ci_lower
    df$ci_hi <- ci_upper
    tooltips <- c(tooltips, list(
      vl_tooltip("ci_lo:Q", format = ".3f", title = "Lower"),
      vl_tooltip("ci_hi:Q", format = ".3f", title = "Upper")
    ))
  }

  y_title <- if (has_err && nzchar(interval_label)) sprintf("%s (%s)", value_label, interval_label) else value_label
  y_scale <- vl_scale(zero = isTRUE(fix_zero))
  x_enc <- vl_n("group", title = group_label, sort = groups)

  bars <- vl_chart(df) |>
    vl_mark_bar(width = list(band = 0.55), opacity = 0.85, clip = TRUE) |>
    vl_encode(
      x       = x_enc,
      y       = vl_q("estimate", title = y_title, scale = y_scale),
      color   = vl_n("group", legend = NULL, sort = groups),
      tooltip = tooltips
    )

  has_ref <- !is.null(reference_value) && is.finite(as.numeric(reference_value)[1L])
  if (!has_err && !has_ref) {
    return(bars |> vl_properties(width = as.integer(width), height = as.integer(height)))
  }

  layers <- list(bars)
  if (has_err) {
    layers[[length(layers) + 1L]] <- vl_chart(df) |>
      vl_mark_errorbar(ticks = list(size = 12), rule = list(strokeWidth = 1.5)) |>
      vl_encode(
        x  = x_enc,
        y  = vl_q("ci_lo", title = y_title, scale = y_scale),
        y2 = vl_field("ci_hi")
      )
  }
  if (has_ref) {
    layers[[length(layers) + 1L]] <- vl_chart(data.frame(y = as.numeric(reference_value)[1L])) |>
      vl_mark_rule(strokeDash = c(5, 4), opacity = 0.65, strokeWidth = 1.2) |>
      vl_encode(y = vl_q("y", title = y_title))
  }
  vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

.order_groups <- function(obs_groups, group_order = NULL) {
  obs_uniq <- unique(as.character(obs_groups))
  if (is.null(group_order) || length(group_order) == 0L) return(obs_uniq)
  ord <- as.character(group_order)
  ord <- ord[ord %in% obs_uniq]
  c(unique(ord), setdiff(obs_uniq, ord))
}

.make_group_color_enc <- function(unique_groups, color_palette = NULL, title = NULL, legend = NULL) {
  pal <- jg_palette(color_palette)
  sc <- if (!is.null(pal)) vl_scale(domain = unique_groups, range = pal) else NULL
  args <- list(field = "group", sort = unique_groups)
  if (!is.null(title)) args$title <- title
  if (!is.null(sc)) args$scale <- sc
  if (is.null(legend)) args["legend"] <- list(NULL) else args$legend <- legend
  do.call(vl_n, args)
}

#' Build JASP's Q-Q Plot of (standardized) values/residuals against standard normal quantiles.
#' Emits `_row_id` and `jasp_select` when `selectable = TRUE` for brushing/filtering in `@jasp/results-ui`.
#' @export
jg_qq_plot <- function(residuals,
                       row_ids = NULL,
                       x_label = "Theoretical Quantiles",
                       y_label = NULL,
                       standardize = TRUE,
                       ci_level = NULL,
                       selectable = TRUE,
                       width = 440L, height = 320L) {
  x_label <- .decode_lbl(x_label)
  if (is.null(y_label)) {
    y_label <- if (isTRUE(standardize)) "Standardized sample quantiles" else "Sample quantiles"
  }
  y_label <- .decode_lbl(y_label)

  vals <- as.numeric(residuals)
  if (!is.null(row_ids)) {
    if (length(row_ids) != length(vals)) stop("row_ids must match residuals length", call. = FALSE)
    rids <- as.integer(row_ids)
  } else {
    rids <- seq.int(0L, length.out = length(vals))
  }

  ok <- is.finite(vals)
  vals <- vals[ok]
  rids <- rids[ok]
  n <- length(vals)
  if (n < 2L) stop("jg_qq_plot requires at least 2 finite values", call. = FALSE)

  if (isTRUE(standardize)) {
    mu <- mean(vals)
    s <- stats::sd(vals)
    sample_q <- if (is.finite(s) && s > 0) (vals - mu) / s else (vals - mu)
  } else {
    sample_q <- vals
  }

  ord <- order(sample_q)
  sample_sorted <- sample_q[ord]
  rids_sorted <- rids[ord]

  a <- if (n <= 10L) 0.375 else 0.5
  probs <- (seq_len(n) - a) / (n + 1.0 - 2.0 * a)
  theo <- stats::qnorm(probs)

  pts_df <- if (isTRUE(selectable)) {
    data.frame(
      `_row_id`   = rids_sorted,
      theoretical = theo,
      sample      = sample_sorted,
      check.names = FALSE
    )
  } else {
    data.frame(
      theoretical = theo,
      sample      = sample_sorted,
      check.names = FALSE
    )
  }

  theo_lo <- min(theo)
  theo_hi <- max(theo)
  ref_df <- data.frame(x = c(theo_lo, theo_hi), y = c(theo_lo, theo_hi))

  x_scale <- vl_scale(zero = FALSE, nice = 5L)
  y_scale <- vl_scale(zero = FALSE, nice = 5L)
  x_axis <- vl_axis(tickCount = 5L)
  y_axis <- vl_axis(tickCount = 5L)

  ref_line <- vl_chart(ref_df) |>
    vl_mark_line(strokeDash = c(5, 4), strokeWidth = 1.5, opacity = 0.75, clip = TRUE) |>
    vl_encode(
      x = vl_q("x", title = x_label, scale = x_scale, axis = x_axis),
      y = vl_q("y", title = y_label, scale = y_scale, axis = y_axis)
    )

  tooltips <- list(
    vl_tooltip("theoretical:Q", format = ".3f", title = x_label),
    vl_tooltip("sample:Q", format = ".3f", title = y_label)
  )
  if (isTRUE(selectable)) {
    tooltips <- c(list(vl_tooltip("_row_id:Q", title = "Row")), tooltips)
    pts <- vl_chart(pts_df) |>
      vl_mark_circle(clip = TRUE) |>
      vl_encode(
        x       = vl_q("theoretical", title = x_label, scale = x_scale, axis = x_axis),
        y       = vl_q("sample", title = y_label, scale = y_scale, axis = y_axis),
        opacity = vl_cond("jasp_select", 0.92, 0.25),
        size    = vl_cond("jasp_select", 65, 36),
        tooltip = tooltips
      ) |>
      vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
  } else {
    pts <- vl_chart(pts_df) |>
      vl_mark_circle(size = 40, opacity = 0.75, clip = TRUE) |>
      vl_encode(
        x       = vl_q("theoretical", title = x_label, scale = x_scale, axis = x_axis),
        y       = vl_q("sample", title = y_label, scale = y_scale, axis = y_axis),
        tooltip = tooltips
      )
  }

  layers <- list()
  if (!is.null(ci_level) && is.numeric(ci_level) && ci_level > 0 && ci_level < 1) {
    # Exact pointwise Beta order-statistic confidence bands matching jasp-graphs (Python)
    k <- seq_len(n)
    alpha_half <- (1.0 - as.numeric(ci_level)) / 2.0
    lo_q <- stats::qnorm(stats::qbeta(alpha_half, k, n - k + 1.0))
    hi_q <- stats::qnorm(stats::qbeta(1.0 - alpha_half, k, n - k + 1.0))
    band_df <- data.frame(x = theo, lo = lo_q, hi = hi_q)
    layers[[length(layers) + 1L]] <- vl_chart(band_df) |>
      vl_mark_area(opacity = 0.18, clip = TRUE) |>
      vl_encode(
        x  = vl_q("x", title = x_label, scale = x_scale, axis = x_axis),
        y  = vl_q("lo", title = y_label, scale = y_scale, axis = y_axis),
        y2 = vl_field("hi")
      )
  }
  layers <- c(layers, list(ref_line, pts))
  vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build JASP's signature Raincloud Plot (half-violin KDE + boxplot + deterministic jittered points).
#' @export
jg_raincloud <- function(groups, values,
                         row_ids = NULL,
                         group_order = NULL,
                         group_label = "Group",
                         value_label = "Value",
                         color_palette = NULL,
                         horizontal = FALSE,
                         show_density = TRUE,
                         show_box = TRUE,
                         show_points = TRUE,
                         selectable = TRUE,
                         seed = 42L,
                         width = 480L, height = 320L) {
  group_label <- .decode_lbl(group_label)
  value_label <- .decode_lbl(value_label)

  val_arr <- as.numeric(values)
  if (is.null(group_order) && is.factor(groups)) {
    group_order <- levels(groups)
  }
  grp_vec <- as.character(groups)
  if (length(grp_vec) != length(val_arr) || length(val_arr) == 0L) {
    stop("groups and values must be non-empty and equal length", call. = FALSE)
  }
  if (!is.null(row_ids)) {
    if (length(row_ids) != length(val_arr)) stop("row_ids must match values length", call. = FALSE)
    rid_vec <- as.integer(row_ids)
  } else {
    rid_vec <- seq.int(0L, length.out = length(val_arr))
  }

  ok <- is.finite(val_arr) & !is.na(grp_vec)
  val_arr <- val_arr[ok]
  grp_vec <- grp_vec[ok]
  rid_vec <- rid_vec[ok]
  if (length(val_arr) == 0L) stop("jg_raincloud requires at least one finite observation", call. = FALSE)

  unique_groups <- .order_groups(grp_vec, group_order)
  grp_color_noleg <- .make_group_color_enc(unique_groups, color_palette = color_palette, legend = NULL)
  grp_color_title <- .make_group_color_enc(unique_groups, color_palette = color_palette, title = group_label, legend = NULL)
  kde_parts <- list()
  box_parts <- list()
  pt_parts  <- list()

  jaspNg::jasp_with_seed(as.integer(seed), {
    for (gi in seq_along(unique_groups)) {
      g_idx <- gi - 1.0
      g_name <- unique_groups[gi]
      sel <- grp_vec == g_name
      g_vals <- val_arr[sel]
      g_rids <- rid_vec[sel]
      if (length(g_vals) == 0L) next

      if (isTRUE(show_density) && length(g_vals) >= 2L) {
        lo <- min(g_vals)
        hi <- max(g_vals)
        bw <- jg_bw_nrd0(g_vals)
        pad <- if (hi > lo && is.finite(bw) && bw > 0.0) 3.0 * bw else max((hi - lo) * 0.15, 1e-3)
        grid <- seq(lo - pad, hi + pad, length.out = 128L)
        dens <- .gaussian_kde(g_vals, grid)
        peak <- if (max(dens) > 0) max(dens) else 1.0
        scaled <- (dens / peak) * 0.34
        kde_parts[[length(kde_parts) + 1L]] <- data.frame(
          group    = rep(g_name, length(grid)),
          value    = grid,
          pos_base = rep(g_idx + 0.06, length(grid)),
          pos_top  = g_idx + 0.06 + scaled,
          stringsAsFactors = FALSE
        )
      }

      if (isTRUE(show_box)) {
        box_half_w <- if (!isTRUE(show_density) && !isTRUE(show_points)) 0.14 else 0.045
        qs <- unname(stats::quantile(g_vals, probs = c(0.25, 0.50, 0.75), names = FALSE))
        iqr <- qs[3L] - qs[1L]
        in_lo <- g_vals[g_vals >= qs[1L] - 1.5 * iqr]
        in_hi <- g_vals[g_vals <= qs[3L] + 1.5 * iqr]
        box_parts[[length(box_parts) + 1L]] <- data.frame(
          group  = g_name,
          pos    = g_idx,
          pos_lo = g_idx - box_half_w,
          pos_hi = g_idx + box_half_w,
          w_lo   = if (length(in_lo) > 0L) min(qs[1L], min(in_lo)) else qs[1L],
          q1     = qs[1L],
          median = qs[2L],
          q3     = qs[3L],
          w_hi   = if (length(in_hi) > 0L) max(qs[3L], max(in_hi)) else qs[3L],
          stringsAsFactors = FALSE
        )
      }

      if (isTRUE(show_points)) {
        jit <- stats::runif(length(g_vals), -0.34, -0.10)
        if (isTRUE(selectable)) {
          pt_parts[[length(pt_parts) + 1L]] <- data.frame(
            `_row_id` = g_rids,
            group     = rep(g_name, length(g_vals)),
            value     = g_vals,
            pos       = g_idx + jit,
            check.names = FALSE,
            stringsAsFactors = FALSE
          )
        } else {
          pt_parts[[length(pt_parts) + 1L]] <- data.frame(
            group     = rep(g_name, length(g_vals)),
            value     = g_vals,
            pos       = g_idx + jit,
            check.names = FALSE,
            stringsAsFactors = FALSE
          )
        }
      }
    }
  })

  tick_values <- seq.int(0L, length.out = length(unique_groups))
  label_expr <- paste(
    vapply(seq_along(unique_groups), function(i) {
      sprintf("(datum.value == %d ? %s : '')", i - 1L, jsonlite::toJSON(unique_groups[i], auto_unbox = TRUE))
    }, character(1L)),
    collapse = " || "
  )
  grp_axis <- vl_axis(values = tick_values, labelExpr = label_expr, grid = FALSE, title = group_label)
  grp_scale <- vl_scale(domain = c(-0.5, length(unique_groups) - 0.5))

  build_pts <- function(pt_df, x_enc, y_enc) {
    tooltips <- list(
      vl_tooltip("group:N", title = group_label),
      vl_tooltip("value:Q", format = ".3f", title = value_label)
    )
    if (isTRUE(selectable)) {
      tooltips <- c(list(vl_tooltip("_row_id:Q", title = "Row")), tooltips)
      vl_chart(pt_df) |>
        vl_mark_circle(clip = TRUE) |>
        vl_encode(
          x       = x_enc,
          y       = y_enc,
          color   = grp_color_noleg,
          opacity = vl_cond("jasp_select", 0.90, 0.25),
          size    = vl_cond("jasp_select", 52, 28),
          tooltip = tooltips
        ) |>
        vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
    } else {
      vl_chart(pt_df) |>
        vl_mark_circle(size = 28, opacity = 0.55, clip = TRUE) |>
        vl_encode(x = x_enc, y = y_enc, color = grp_color_noleg, tooltip = tooltips)
    }
  }

  val_scale <- vl_scale(zero = FALSE, nice = 5L)
  val_axis <- vl_axis(tickCount = 5L)

  layers <- list()
  axis_attached <- FALSE
  if (isTRUE(horizontal)) {
    if (length(kde_parts) > 0L) {
      kde_df <- do.call(rbind, kde_parts)
      layers[[length(layers) + 1L]] <- vl_chart(kde_df) |>
        vl_mark_area(opacity = 0.45, interpolate = "monotone", clip = TRUE) |>
        vl_encode(
          x     = vl_q("value", title = value_label, scale = val_scale, axis = val_axis),
          y     = vl_q("pos_base", axis = grp_axis, scale = grp_scale),
          y2    = vl_field("pos_top"),
          color = grp_color_title
        )
      axis_attached <- TRUE
    }
    if (length(box_parts) > 0L) {
      box_df <- do.call(rbind, box_parts)
      bx <- if (!axis_attached) vl_q("w_lo", title = value_label, scale = val_scale, axis = val_axis) else vl_q("w_lo")
      by <- if (!axis_attached) vl_q("pos", axis = grp_axis, scale = grp_scale) else vl_q("pos")
      axis_attached <- TRUE
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_rule(strokeWidth = 1.5) |>
        vl_encode(x = bx, x2 = vl_field("w_hi"), y = by, color = grp_color_noleg)
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_rect(opacity = 0.8, strokeWidth = 1.0) |>
        vl_encode(
          x  = vl_q("q1"), x2 = vl_field("q3"), y = vl_q("pos_lo"), y2 = vl_field("pos_hi"),
          color = grp_color_noleg,
          tooltip = list(
            vl_tooltip("group:N", title = group_label),
            vl_tooltip("q1:Q", format = ".3f", title = "Q1"),
            vl_tooltip("median:Q", format = ".3f", title = "Median"),
            vl_tooltip("q3:Q", format = ".3f", title = "Q3")
          )
        )
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_rule(strokeWidth = 2.2) |>
        vl_encode(x = vl_q("median"), y = vl_q("pos_lo"), y2 = vl_field("pos_hi"))
    }
    if (length(pt_parts) > 0L) {
      pt_df <- do.call(rbind, pt_parts)
      px <- if (!axis_attached) vl_q("value", title = value_label, scale = val_scale, axis = val_axis) else vl_q("value")
      py <- if (!axis_attached) vl_q("pos", axis = grp_axis, scale = grp_scale) else vl_q("pos")
      layers[[length(layers) + 1L]] <- build_pts(pt_df, px, py)
    }
  } else {
    if (length(kde_parts) > 0L) {
      kde_df <- do.call(rbind, kde_parts)
      layers[[length(layers) + 1L]] <- vl_chart(kde_df) |>
        vl_mark_area(opacity = 0.45, orient = "horizontal", interpolate = "monotone", clip = TRUE) |>
        vl_encode(
          x     = vl_q("pos_base", axis = grp_axis, scale = grp_scale),
          x2    = vl_field("pos_top"),
          y     = vl_q("value", title = value_label, scale = val_scale, axis = val_axis),
          color = grp_color_title
        )
      axis_attached <- TRUE
    }
    if (length(box_parts) > 0L) {
      box_df <- do.call(rbind, box_parts)
      bx <- if (!axis_attached) vl_q("pos", axis = grp_axis, scale = grp_scale) else vl_q("pos")
      by <- if (!axis_attached) vl_q("w_lo", title = value_label, scale = val_scale, axis = val_axis) else vl_q("w_lo")
      axis_attached <- TRUE
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_rule(strokeWidth = 1.5) |>
        vl_encode(x = bx, y = by, y2 = vl_field("w_hi"), color = grp_color_noleg)
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_rect(opacity = 0.8, strokeWidth = 1.0) |>
        vl_encode(
          x = vl_q("pos_lo"), x2 = vl_field("pos_hi"), y = vl_q("q1"), y2 = vl_field("q3"),
          color = grp_color_noleg,
          tooltip = list(
            vl_tooltip("group:N", title = group_label),
            vl_tooltip("q1:Q", format = ".3f", title = "Q1"),
            vl_tooltip("median:Q", format = ".3f", title = "Median"),
            vl_tooltip("q3:Q", format = ".3f", title = "Q3")
          )
        )
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_rule(strokeWidth = 2.2) |>
        vl_encode(x = vl_q("pos_lo"), x2 = vl_field("pos_hi"), y = vl_q("median"))
    }
    if (length(pt_parts) > 0L) {
      pt_df <- do.call(rbind, pt_parts)
      px <- if (!axis_attached) vl_q("pos", axis = grp_axis, scale = grp_scale) else vl_q("pos")
      py <- if (!axis_attached) vl_q("value", title = value_label, scale = val_scale, axis = val_axis) else vl_q("value")
      layers[[length(layers) + 1L]] <- build_pts(pt_df, px, py)
    }
  }

  vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a theme-free scatter plot with `_row_id` selection hooks, optional linear/smooth (LOESS)
#' regression line + CI band, shared legend toggle, and independent top/right marginal density or
#' histogram panels (matching Python `jasp-descriptives::scatter_plot_chart`).
#' @export
jg_scatter <- function(x, y,
                       row_ids = NULL,
                       groups = NULL,
                       group_order = NULL,
                       color_palette = NULL,
                       x_label = "X",
                       y_label = "Y",
                       group_label = "Group",
                       selectable = TRUE,
                       show_legend = TRUE,
                       regression = FALSE,
                       regression_type = c("linear", "smooth"),
                       regression_ci = TRUE,
                       ci_level = 0.95,
                       marginal = FALSE,
                       plot_above = NULL,
                       plot_right = NULL,
                       width = 460L, height = 340L) {
  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)
  group_label <- .decode_lbl(group_label)
  regression_type <- match.arg(regression_type)
  if (is.null(plot_above)) plot_above <- if (isTRUE(marginal)) "density" else "none"
  if (is.null(plot_right)) plot_right <- if (isTRUE(marginal)) "density" else "none"
  plot_above <- match.arg(as.character(plot_above)[1L], c("density", "histogram", "none"))
  plot_right <- match.arg(as.character(plot_right)[1L], c("density", "histogram", "none"))

  ci_lvl <- as.numeric(ci_level)[1L]
  if (is.finite(ci_lvl) && ci_lvl > 1.0 && ci_lvl < 100.0) ci_lvl <- ci_lvl / 100.0
  if (!is.finite(ci_lvl) || ci_lvl <= 0 || ci_lvl >= 1) ci_lvl <- 0.95

  x_arr <- as.numeric(x)
  y_arr <- as.numeric(y)
  if (length(x_arr) != length(y_arr) || length(x_arr) == 0L) {
    stop("x and y must be non-empty and equal length", call. = FALSE)
  }
  if (!is.null(row_ids)) {
    if (length(row_ids) != length(x_arr)) stop("row_ids must match x and y length", call. = FALSE)
    rids <- as.integer(row_ids)
  } else {
    rids <- seq.int(0L, length.out = length(x_arr))
  }
  has_grp <- !is.null(groups)
  if (has_grp && is.null(group_order) && is.factor(groups)) {
    group_order <- levels(groups)
  }
  grp_vals <- if (has_grp) as.character(groups) else NULL
  if (has_grp && length(grp_vals) != length(x_arr)) {
    stop("groups must match x and y length", call. = FALSE)
  }

  ok <- is.finite(x_arr) & is.finite(y_arr)
  if (has_grp) ok <- ok & !is.na(grp_vals)
  x_clean <- x_arr[ok]
  y_clean <- y_arr[ok]
  rids_clean <- rids[ok]
  if (length(x_clean) == 0L) stop("jg_scatter requires at least one finite (x, y) observation", call. = FALSE)

  has_marginals <- !identical(plot_above, "none") || !identical(plot_right, "none")
  x_pad <- max((max(x_clean) - min(x_clean)) * 0.05, 1e-6)
  y_pad <- max((max(y_clean) - min(y_clean)) * 0.05, 1e-6)
  x_dom <- c(min(x_clean) - x_pad, max(x_clean) + x_pad)
  y_dom <- c(min(y_clean) - y_pad, max(y_clean) + y_pad)
  x_scale <- if (has_marginals) vl_scale(domain = x_dom, zero = FALSE) else vl_scale(zero = FALSE)
  y_scale <- if (has_marginals) vl_scale(domain = y_dom, zero = FALSE) else vl_scale(zero = FALSE)

  unique_groups <- if (has_grp) .order_groups(grp_vals[ok], group_order) else character(0)
  make_color_enc <- function() {
    if (!has_grp) return(NULL)
    leg <- if (isTRUE(show_legend)) vl_legend(title = group_label) else NULL
    .make_group_color_enc(unique_groups, color_palette = color_palette, title = group_label, legend = leg)
  }

  df <- if (isTRUE(selectable)) {
    data.frame(`_row_id` = rids_clean, x = x_clean, y = y_clean, check.names = FALSE)
  } else {
    data.frame(x = x_clean, y = y_clean, check.names = FALSE)
  }
  tooltips <- list(
    vl_tooltip("x:Q", format = ".3f", title = x_label),
    vl_tooltip("y:Q", format = ".3f", title = y_label)
  )
  if (isTRUE(selectable)) {
    tooltips <- c(list(vl_tooltip("_row_id:Q", title = "Row")), tooltips)
  }
  enc_args <- list(
    x       = vl_q("x", title = x_label, scale = x_scale),
    y       = vl_q("y", title = y_label, scale = y_scale),
    tooltip = tooltips
  )
  if (has_grp) {
    df$group <- grp_vals[ok]
    enc_args$color <- make_color_enc()
    if (isTRUE(selectable)) {
      enc_args$tooltip <- c(list(tooltips[[1L]], vl_tooltip("group:N", title = group_label)), tooltips[2:3])
    } else {
      enc_args$tooltip <- c(list(vl_tooltip("group:N", title = group_label)), tooltips)
    }
  }
  if (isTRUE(selectable)) {
    enc_args$opacity <- vl_cond("jasp_select", 0.92, 0.20)
    enc_args$size    <- vl_cond("jasp_select", 65, 36)
  }

  pts <- do.call(vl_encode, c(list(vl_chart(df) |> vl_mark_circle(clip = TRUE)), enc_args))
  if (isTRUE(selectable)) {
    pts <- pts |> vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
  }

  # Draw CI band behind points (so _row_id hover/brushing stays unobstructed) and regression line above
  main_layers <- list()
  reg_band <- NULL
  reg_line <- NULL
  if (isTRUE(regression) && length(x_clean) >= 3L && stats::sd(x_clean) > 0) {
    fit_groups <- if (has_grp) unique_groups else "__all__"
    reg_parts <- list()
    for (fg in fit_groups) {
      sub_idx <- if (has_grp) (df$group == fg) else rep(TRUE, nrow(df))
      sx <- df$x[sub_idx]
      sy <- df$y[sub_idx]
      if (length(sx) < 3L || stats::sd(sx) == 0) next
      gx <- seq(min(sx), max(sx), length.out = 80L)
      part <- NULL
      if (identical(regression_type, "smooth") && length(sx) >= 5L) {
        lo_fit <- tryCatch(suppressWarnings(stats::loess(sy ~ sx, span = 0.75)), error = function(e) NULL)
        if (!is.null(lo_fit)) {
          pr <- tryCatch(suppressWarnings(stats::predict(lo_fit, newdata = data.frame(sx = gx), se = TRUE)), error = function(e) NULL)
          if (!is.null(pr) && !all(is.na(pr$fit))) {
            crit <- stats::qnorm(0.5 + 0.5 * ci_lvl)
            fv <- as.numeric(pr$fit)
            sv <- as.numeric(pr$se.fit)
            sv[!is.finite(sv)] <- 0
            keep_g <- is.finite(fv)
            if (sum(keep_g) >= 2L) {
              part <- data.frame(
                x = gx[keep_g], y = fv[keep_g],
                lo = fv[keep_g] - crit * sv[keep_g],
                hi = fv[keep_g] + crit * sv[keep_g],
                stringsAsFactors = FALSE
              )
            }
          }
        }
      }
      if (is.null(part)) {
        fit <- tryCatch(stats::lm(sy ~ sx), error = function(e) NULL)
        if (is.null(fit)) next
        pred <- tryCatch(stats::predict(fit, newdata = data.frame(sx = gx), interval = "confidence", level = ci_lvl), error = function(e) NULL)
        if (is.null(pred)) next
        part <- data.frame(x = gx, y = pred[, "fit"], lo = pred[, "lwr"], hi = pred[, "upr"], stringsAsFactors = FALSE)
      }
      if (has_grp) part$group <- fg
      reg_parts[[length(reg_parts) + 1L]] <- part
    }
    if (length(reg_parts) > 0L) {
      reg_df <- do.call(rbind, reg_parts)
      if (isTRUE(regression_ci)) {
        reg_band <- vl_chart(reg_df) |>
          vl_mark_area(opacity = 0.18, clip = TRUE) |>
          vl_encode(
            x     = vl_q("x", scale = x_scale),
            y     = vl_q("lo", scale = y_scale),
            y2    = vl_field("hi"),
            color = make_color_enc()
          )
      }
      reg_line <- vl_chart(reg_df) |>
        vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
        vl_encode(
          x     = vl_q("x", scale = x_scale),
          y     = vl_q("y", scale = y_scale),
          color = make_color_enc()
        )
    }
  }
  if (!is.null(reg_band)) main_layers[[length(main_layers) + 1L]] <- reg_band
  main_layers[[length(main_layers) + 1L]] <- pts
  if (!is.null(reg_line)) main_layers[[length(main_layers) + 1L]] <- reg_line

  main_chart <- if (length(main_layers) == 1L) {
    main_layers[[1L]] |> vl_properties(width = as.integer(width), height = as.integer(height))
  } else {
    mc <- vl_layer(main_layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
    if (has_grp) mc <- mc |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
    mc
  }

  build_marginal <- function(arr, kind, vertical, dom) {
    if (identical(kind, "none") || length(arr) < 2L) return(NULL)
    m_size <- 76L
    loop_g <- if (has_grp) unique_groups else "__all__"
    dom_scale <- vl_scale(domain = dom, zero = FALSE)

    if (identical(kind, "density") && is.finite(.jg_safe_std(arr)) && .jg_safe_std(arr) > 0) {
      parts <- list()
      grid <- seq(dom[1L], dom[2L], length.out = 128L)
      for (g in loop_g) {
        ga <- if (has_grp) arr[df$group == g] else arr
        ga_sd <- if (length(ga) >= 2L) .jg_safe_std(ga) else 0.0
        if (length(ga) < 2L || !is.finite(ga_sd) || ga_sd == 0) next
        dens <- .jg_gaussian_kde_at(ga, grid)
        p_df <- data.frame(v = grid, d = dens, stringsAsFactors = FALSE)
        if (has_grp) p_df$group <- g
        parts[[length(parts) + 1L]] <- p_df
      }
      if (length(parts) == 0L) return(NULL)
      mdf <- do.call(rbind, parts)
      if (isTRUE(vertical)) {
        # Separate area + ordered line layers so horizontal area fill renders reliably in Vega-Lite v6
        area_r <- vl_chart(mdf) |>
          vl_mark_area(orient = "horizontal", opacity = 0.35, clip = TRUE) |>
          vl_encode(
            y     = vl_q("v", axis = NULL, scale = dom_scale),
            x     = vl_q("d", axis = NULL, stack = NULL),
            color = make_color_enc()
          )
        line_r <- vl_chart(mdf) |>
          vl_mark_line(strokeWidth = 1.6, clip = TRUE) |>
          vl_encode(
            y     = vl_q("v", axis = NULL, scale = dom_scale),
            x     = vl_q("d", axis = NULL),
            order = vl_q("v"),
            color = make_color_enc()
          )
        return(vl_layer(list(area_r, line_r)) |> vl_properties(width = m_size, height = as.integer(height)))
      }
      return(
        vl_chart(mdf) |>
          vl_mark_area(opacity = 0.35, clip = TRUE, line = list(strokeWidth = 1.6)) |>
          vl_encode(
            x     = vl_q("v", axis = NULL, scale = dom_scale),
            y     = vl_q("d", axis = NULL, stack = NULL),
            color = make_color_enc()
          ) |>
          vl_properties(width = as.integer(width), height = m_size)
      )
    }

    if (identical(kind, "histogram")) {
      nb <- max(2L, as.integer(grDevices::nclass.Sturges(arr)))
      edges <- if (stats::sd(arr) > 0) seq(min(arr), max(arr), length.out = nb + 1L) else c(arr[1L] - 0.5, arr[1L] + 0.5)
      parts <- list()
      for (g in loop_g) {
        ga <- if (has_grp) arr[df$group == g] else arr
        if (length(ga) == 0L) next
        h <- graphics::hist(ga, breaks = edges, plot = FALSE)
        p_df <- data.frame(
          b0 = as.numeric(edges[-length(edges)]),
          b1 = as.numeric(edges[-1L]),
          c  = as.integer(h$counts),
          stringsAsFactors = FALSE
        )
        if (has_grp) p_df$group <- g
        parts[[length(parts) + 1L]] <- p_df
      }
      if (length(parts) == 0L) return(NULL)
      hdf <- do.call(rbind, parts)
      h_op <- if (has_grp) 0.45 else 0.75
      if (isTRUE(vertical)) {
        return(
          vl_chart(hdf) |>
            vl_mark_bar(opacity = h_op, clip = TRUE, strokeWidth = 0.5) |>
            vl_encode(
              y     = vl_q("b0", bin = list(binned = TRUE), axis = NULL, scale = vl_scale(domain = dom)),
              y2    = vl_field("b1"),
              x     = vl_q("c", axis = NULL, stack = NULL),
              color = make_color_enc()
            ) |>
            vl_properties(width = m_size, height = as.integer(height))
        )
      }
      return(
        vl_chart(hdf) |>
          vl_mark_bar(opacity = h_op, clip = TRUE, strokeWidth = 0.5) |>
          vl_encode(
            x     = vl_q("b0", bin = list(binned = TRUE), axis = NULL, scale = vl_scale(domain = dom)),
            x2    = vl_field("b1"),
            y     = vl_q("c", axis = NULL, stack = NULL),
            color = make_color_enc()
          ) |>
          vl_properties(width = as.integer(width), height = m_size)
      )
    }

    NULL
  }

  top_chart <- build_marginal(df$x, plot_above, vertical = FALSE, dom = x_dom)
  right_chart <- build_marginal(df$y, plot_right, vertical = TRUE, dom = y_dom)

  out <- if (is.null(top_chart) && is.null(right_chart)) {
    main_chart
  } else if (!is.null(top_chart) && is.null(right_chart)) {
    vl_vconcat(top_chart, main_chart, spacing = 4L)
  } else if (is.null(top_chart) && !is.null(right_chart)) {
    vl_hconcat(main_chart, right_chart, spacing = 4L)
  } else {
    bottom_row <- vl_hconcat(main_chart, right_chart, spacing = 4L)
    vl_vconcat(top_chart, bottom_row, spacing = 4L)
  }

  if (has_grp && (!is.null(top_chart) || !is.null(right_chart))) {
    out <- out |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
  }
  out
}

#' Build a theme-free Vega-Lite v6 histogram with proper binned vertical bars,
#' optional KDE density curve, and optional rug marks.
#'
#' Uses `bin = list(binned = TRUE)` on `x` with `x2` so Vega-Lite renders vertical
#' bars anchored at `y = 0` rather than floating horizontal dashes.
#' @export
jg_histogram <- function(values,
                         breaks = NULL,
                         x_label = "Value",
                         y_label = NULL,
                         density = FALSE,
                         show_density = FALSE,
                         show_rug = FALSE,
                         width = 440L,
                         height = 300L) {
  x_label <- .decode_lbl(x_label)
  x <- as.numeric(values)
  x <- x[is.finite(x)]
  if (length(x) < 1L) stop("jg_histogram requires at least one finite observation.", call. = FALSE)

  x_sd <- if (length(x) >= 2L) .jg_safe_std(x) else 0.0
  if (is.null(breaks)) {
    if (length(x) < 2L || !is.finite(x_sd) || x_sd == 0.0) {
      breaks <- c(x[1L] - 0.5, x[1L] + 0.5)
    } else {
      nb <- .auto_hist_bins(x)
      breaks <- seq(min(x), max(x), length.out = nb + 1L)
    }
  } else if (is.numeric(breaks) && length(breaks) == 1L && is.finite(breaks) && breaks >= 1) {
    # Exact equal-width bins matching Python np.histogram(arr, bins=k) instead of R's pretty()
    if (length(x) < 2L || min(x) == max(x)) {
      breaks <- c(x[1L] - 0.5, x[1L] + 0.5)
    } else {
      nb <- max(1L, as.integer(round(breaks)))
      breaks <- seq(min(x), max(x), length.out = nb + 1L)
    }
  } else if (length(breaks) == 2L && breaks[1L] == breaks[2L]) {
    breaks <- c(breaks[1L] - 0.5, breaks[1L] + 0.5)
  }
  h <- graphics::hist(x, breaks = breaks, plot = FALSE)
  use_dens <- isTRUE(density) || isTRUE(show_density)
  y_col <- if (use_dens) as.numeric(h$density) else as.numeric(h$counts)
  y_title <- if (!is.null(y_label)) .decode_lbl(y_label) else if (use_dens) "Density" else "Counts"

  bar_df <- data.frame(
    bin_start = as.numeric(h$breaks[-length(h$breaks)]),
    bin_end   = as.numeric(h$breaks[-1L]),
    y         = y_col,
    stringsAsFactors = FALSE
  )

  bars <- vl_chart(bar_df) |>
    vl_mark_bar(opacity = 0.82, strokeWidth = 0.6) |>
    vl_encode(
      x  = vl_q("bin_start", title = x_label, bin = list(binned = TRUE)),
      x2 = vl_field("bin_end"),
      y  = vl_q("y", title = y_title),
      tooltip = list(
        vl_tooltip("bin_start:Q", format = ".3f", title = "Bin Start"),
        vl_tooltip("bin_end:Q", format = ".3f", title = "Bin End"),
        vl_tooltip("y:Q", format = if (use_dens) ".4f" else "d", title = y_title)
      )
    )
  layers <- list(bars)

  if (isTRUE(show_density) && length(x) >= 2L) {
    grid <- seq(min(h$breaks), max(h$breaks), length.out = 160L)
    dens_df <- data.frame(x = grid, y = .jg_gaussian_kde_at(x, grid))
    layers[[length(layers) + 1L]] <- vl_chart(dens_df) |>
      vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
      vl_encode(
        x = vl_q("x", title = x_label),
        y = vl_q("y", title = y_title),
        tooltip = list(
          vl_tooltip("x:Q", format = ".3f", title = x_label),
          vl_tooltip("y:Q", format = ".4f", title = y_title)
        )
      )
  }

  if (isTRUE(show_rug)) {
    xr <- if (length(x) > 2000L) stats::quantile(x, probs = seq(0, 1, length.out = 2000L), names = FALSE) else x
    rug_df <- data.frame(x = as.numeric(xr), y = rep(0.0, length(xr)))
    layers[[length(layers) + 1L]] <- vl_chart(rug_df) |>
      vl_mark_tick(orient = "vertical", thickness = 1.0, size = 8, opacity = 0.55) |>
      vl_encode(x = vl_q("x"), y = vl_q("y"))
  }

  chart <- if (length(layers) > 1L) vl_layer(layers) else bars
  chart |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a full-width theme-free Vega-Lite v6 boxplot / symmetric violin / jitter plot
#' with whisker end-caps, full-width median bar, selectable `_row_id` outlier or jitter dots,
#' optional outlier row labels, and configurable `quantiles_type` (1..9).
#' @export
jg_boxplot <- function(groups,
                       values,
                       row_ids = NULL,
                       group_order = NULL,
                       group_label = "Group",
                       value_label = "Value",
                       show_box = TRUE,
                       show_violin = FALSE,
                       show_jitter = FALSE,
                       show_outliers = TRUE,
                       label_outliers = FALSE,
                       use_color_palette = NULL,
                       color_palette = NULL,
                       quantiles_type = 7L,
                       horizontal = FALSE,
                       selectable = TRUE,
                       seed = 42L,
                       width = 460L,
                       height = 320L) {
  if (!isTRUE(show_box) && !isTRUE(show_violin) && !isTRUE(show_jitter)) {
    stop("jg_boxplot requires at least one of show_box, show_violin, or show_jitter.", call. = FALSE)
  }
  group_label <- .decode_lbl(group_label)
  value_label <- .decode_lbl(value_label)
  val_arr <- as.numeric(values)
  if (is.null(group_order) && is.factor(groups)) {
    group_order <- levels(groups)
  }
  grp_arr <- as.character(groups)
  rid_arr <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length(val_arr) - 1L)
  ok <- is.finite(val_arr) & !is.na(grp_arr)
  val_arr <- val_arr[ok]
  grp_arr <- grp_arr[ok]
  rid_arr <- rid_arr[ok]
  if (length(val_arr) == 0L) stop("No finite observations available for jg_boxplot.", call. = FALSE)

  unique_groups <- .order_groups(grp_arr, group_order)
  n_grps <- length(unique_groups)
  box_half_w <- if (isTRUE(show_violin)) 0.09 else if (n_grps > 1L) 0.16 else 0.12
  vio_half_w <- if (n_grps > 1L) 0.34 else 0.24
  qtype <- max(1L, min(9L, as.integer(quantiles_type)))

  violin_parts <- list()
  box_parts <- list()
  outlier_parts <- list()
  outlier_lbl_parts <- list()
  jitter_parts <- list()
  max_outlier_dots <- 2000L
  max_outlier_labels <- 100L

  jaspNg::jasp_with_seed(as.integer(seed), {
    for (gi in seq_along(unique_groups)) {
      g_idx <- as.numeric(gi - 1L)
      g_name <- unique_groups[gi]
      mask <- grp_arr == g_name
      gv <- val_arr[mask]
      gr <- rid_arr[mask]
      if (length(gv) == 0L) next

      qs <- unname(stats::quantile(gv, probs = c(0.25, 0.50, 0.75), type = qtype, names = FALSE))
      iqr <- qs[3L] - qs[1L]
      is_out <- (gv < qs[1L] - 1.5 * iqr) | (gv > qs[3L] + 1.5 * iqr)
      inliers <- gv[!is_out]
      w_lo <- if (length(inliers) > 0L) min(qs[1L], min(inliers)) else qs[1L]
      w_hi <- if (length(inliers) > 0L) max(qs[3L], max(inliers)) else qs[3L]

      if (isTRUE(show_violin) && length(gv) >= 2L && is.finite(.jg_safe_std(gv)) && .jg_safe_std(gv) > 0) {
        lo <- min(gv)
        hi <- max(gv)
        pad <- max((hi - lo) * 0.12, 1e-3)
        grid <- seq(lo - pad, hi + pad, length.out = 64L)
        dens <- .jg_gaussian_kde_at(gv, grid)
        peak <- max(dens)
        if (!is.finite(peak) || peak <= 0) peak <- 1.0
        scaled <- (dens / peak) * vio_half_w
        violin_parts[[length(violin_parts) + 1L]] <- data.frame(
          group  = rep(g_name, length(grid)),
          value  = grid,
          pos_lo = g_idx - scaled,
          pos_hi = g_idx + scaled,
          stringsAsFactors = FALSE
        )
      }

      if (isTRUE(show_box)) {
        box_parts[[length(box_parts) + 1L]] <- data.frame(
          group  = g_name,
          pos    = g_idx,
          pos_lo = g_idx - box_half_w,
          pos_hi = g_idx + box_half_w,
          cap_lo = g_idx - box_half_w * 0.5,
          cap_hi = g_idx + box_half_w * 0.5,
          w_lo   = w_lo,
          q1     = qs[1L],
          median = qs[2L],
          q3     = qs[3L],
          w_hi   = w_hi,
          stringsAsFactors = FALSE
        )
      }

      out_idx <- which(is_out)
      if (length(out_idx) > 0L) {
        out_v <- gv[out_idx]
        out_r <- gr[out_idx]
        if (length(out_idx) > max_outlier_dots) {
          keep <- order(abs(out_v - qs[2L]), decreasing = TRUE)[seq_len(max_outlier_dots)]
          out_v <- out_v[keep]
          out_r <- out_r[keep]
        }
        if (isTRUE(show_box) && isTRUE(show_outliers) && !isTRUE(show_jitter)) {
          outlier_parts[[length(outlier_parts) + 1L]] <- if (isTRUE(selectable)) {
            data.frame(
              `_row_id` = as.integer(out_r),
              group     = rep(g_name, length(out_v)),
              pos       = rep(g_idx, length(out_v)),
              value     = as.numeric(out_v),
              check.names = FALSE,
              stringsAsFactors = FALSE
            )
          } else {
            data.frame(
              group     = rep(g_name, length(out_v)),
              pos       = rep(g_idx, length(out_v)),
              value     = as.numeric(out_v),
              check.names = FALSE,
              stringsAsFactors = FALSE
            )
          }
        }
        if (isTRUE(label_outliers)) {
          lbl_v <- out_v; lbl_r <- out_r
          if (length(lbl_v) > max_outlier_labels) {
            keep_l <- order(abs(lbl_v - qs[2L]), decreasing = TRUE)[seq_len(max_outlier_labels)]
            lbl_v <- lbl_v[keep_l]; lbl_r <- lbl_r[keep_l]
          }
          outlier_lbl_parts[[length(outlier_lbl_parts) + 1L]] <- data.frame(
            pos   = rep(g_idx, length(lbl_v)),
            value = as.numeric(lbl_v),
            label = as.character(as.integer(lbl_r) + 1L),
            stringsAsFactors = FALSE
          )
        }
      }

      if (isTRUE(show_jitter)) {
        jit <- stats::runif(length(gv), -0.10, 0.10)
        jitter_parts[[length(jitter_parts) + 1L]] <- if (isTRUE(selectable)) {
          data.frame(
            `_row_id` = as.integer(gr),
            group     = rep(g_name, length(gv)),
            pos       = g_idx + jit,
            value     = as.numeric(gv),
            check.names = FALSE,
            stringsAsFactors = FALSE
          )
        } else {
          data.frame(
            group     = rep(g_name, length(gv)),
            pos       = g_idx + jit,
            value     = as.numeric(gv),
            check.names = FALSE,
            stringsAsFactors = FALSE
          )
        }
      }
    }
  })

  tick_values <- seq.int(0L, length.out = n_grps)
  label_expr <- paste(
    vapply(seq_along(unique_groups), function(i) {
      sprintf("(datum.value == %d ? %s : '')", i - 1L, jsonlite::toJSON(unique_groups[i], auto_unbox = TRUE))
    }, character(1L)),
    collapse = " || "
  )
  grp_axis <- vl_axis(values = tick_values, labelExpr = label_expr, grid = FALSE, title = group_label)
  grp_scale <- vl_scale(domain = c(-0.5, n_grps - 0.5))
  val_scale <- vl_scale(zero = FALSE)

  use_pal <- if (is.null(use_color_palette)) TRUE else isTRUE(use_color_palette)
  color_enc <- if (use_pal) {
    .make_group_color_enc(unique_groups, color_palette = color_palette, legend = NULL)
  } else {
    vl_value("#94a3b8")
  }

  layers <- list()
  axis_done <- FALSE

  if (isTRUE(horizontal)) {
    if (length(violin_parts) > 0L) {
      vdf <- do.call(rbind, violin_parts)
      v_enc <- list(
        x      = vl_q("value", title = value_label, scale = val_scale),
        y      = vl_q("pos_lo", axis = grp_axis, scale = grp_scale),
        y2     = vl_field("pos_hi"),
        detail = vl_n("group"),
        color  = color_enc
      )
      layers[[length(layers) + 1L]] <- do.call(
        vl_encode,
        c(list(vl_chart(vdf) |> vl_mark_area(opacity = 0.35, interpolate = "monotone", clip = TRUE)), v_enc)
      )
      axis_done <- TRUE
    }
    if (length(box_parts) > 0L) {
      bdf <- do.call(rbind, box_parts)
      layers[[length(layers) + 1L]] <- vl_chart(bdf) |>
        vl_mark_rule(strokeWidth = 1.5) |>
        vl_encode(
          x     = vl_q("w_lo", title = value_label, scale = val_scale),
          x2    = vl_field("w_hi"),
          y     = vl_q("pos", axis = grp_axis, scale = grp_scale),
          color = color_enc
        )
      axis_done <- TRUE
      layers[[length(layers) + 1L]] <- vl_chart(bdf) |>
        vl_mark_rule(strokeWidth = 1.5) |>
        vl_encode(x = vl_q("w_lo"), y = vl_q("cap_lo"), y2 = vl_field("cap_hi"), color = color_enc)
      layers[[length(layers) + 1L]] <- vl_chart(bdf) |>
        vl_mark_rule(strokeWidth = 1.5) |>
        vl_encode(x = vl_q("w_hi"), y = vl_q("cap_lo"), y2 = vl_field("cap_hi"), color = color_enc)
      layers[[length(layers) + 1L]] <- vl_chart(bdf) |>
        vl_mark_rect(opacity = 0.82, strokeWidth = 1.0) |>
        vl_encode(
          x     = vl_q("q1"),
          x2    = vl_field("q3"),
          y     = vl_q("pos_lo"),
          y2    = vl_field("pos_hi"),
          color = color_enc,
          tooltip = list(
            vl_tooltip("group:N", title = group_label),
            vl_tooltip("q1:Q", format = ".3f", title = "Q1"),
            vl_tooltip("median:Q", format = ".3f", title = "Median"),
            vl_tooltip("q3:Q", format = ".3f", title = "Q3")
          )
        )
      layers[[length(layers) + 1L]] <- vl_chart(bdf) |>
        vl_mark_rule(strokeWidth = 2.2) |>
        vl_encode(x = vl_q("median"), y = vl_q("pos_lo"), y2 = vl_field("pos_hi"))
    }
  } else {
    if (length(violin_parts) > 0L) {
      vdf <- do.call(rbind, violin_parts)
      v_enc <- list(
        x      = vl_q("pos_lo", axis = grp_axis, scale = grp_scale),
        x2     = vl_field("pos_hi"),
        y      = vl_q("value", title = value_label, scale = val_scale),
        detail = vl_n("group"),
        color  = color_enc
      )
      layers[[length(layers) + 1L]] <- do.call(
        vl_encode,
        c(list(vl_chart(vdf) |> vl_mark_area(orient = "horizontal", opacity = 0.35, interpolate = "monotone", clip = TRUE)), v_enc)
      )
      axis_done <- TRUE
    }

    if (length(box_parts) > 0L) {
      bdf <- do.call(rbind, box_parts)
      # Whisker stem & end caps
      layers[[length(layers) + 1L]] <- vl_chart(bdf) |>
        vl_mark_rule(strokeWidth = 1.5) |>
        vl_encode(
          x     = vl_q("pos", axis = grp_axis, scale = grp_scale),
          y     = vl_q("w_lo", title = value_label, scale = val_scale),
          y2    = vl_field("w_hi"),
          color = color_enc
        )
      axis_done <- TRUE
      layers[[length(layers) + 1L]] <- vl_chart(bdf) |>
        vl_mark_rule(strokeWidth = 1.5) |>
        vl_encode(x = vl_q("cap_lo"), x2 = vl_field("cap_hi"), y = vl_q("w_lo"), color = color_enc)
      layers[[length(layers) + 1L]] <- vl_chart(bdf) |>
        vl_mark_rule(strokeWidth = 1.5) |>
        vl_encode(x = vl_q("cap_lo"), x2 = vl_field("cap_hi"), y = vl_q("w_hi"), color = color_enc)
      # IQR box
      layers[[length(layers) + 1L]] <- vl_chart(bdf) |>
        vl_mark_rect(opacity = 0.82, strokeWidth = 1.0) |>
        vl_encode(
          x     = vl_q("pos_lo"),
          x2    = vl_field("pos_hi"),
          y     = vl_q("q1"),
          y2    = vl_field("q3"),
          color = color_enc,
          tooltip = list(
            vl_tooltip("group:N", title = group_label),
            vl_tooltip("q1:Q", format = ".3f", title = "Q1"),
            vl_tooltip("median:Q", format = ".3f", title = "Median"),
            vl_tooltip("q3:Q", format = ".3f", title = "Q3")
          )
        )
      # Full-width median rule
      layers[[length(layers) + 1L]] <- vl_chart(bdf) |>
        vl_mark_rule(strokeWidth = 2.2) |>
        vl_encode(x = vl_q("pos_lo"), x2 = vl_field("pos_hi"), y = vl_q("median"))
    }
  }

  # Interactive points: jitter points if enabled, else outlier dots
  build_pts_layer <- function(df_p, size_val, opacity_val, attach_axes) {
    pt_tooltips <- list(
      vl_tooltip("group:N", title = group_label),
      vl_tooltip("value:Q", format = ".3f", title = value_label)
    )
    if (isTRUE(horizontal)) {
      px <- if (attach_axes) vl_q("value", title = value_label, scale = val_scale) else vl_q("value")
      py <- if (attach_axes) vl_q("pos", axis = grp_axis, scale = grp_scale) else vl_q("pos")
    } else {
      px <- if (attach_axes) vl_q("pos", axis = grp_axis, scale = grp_scale) else vl_q("pos")
      py <- if (attach_axes) vl_q("value", title = value_label, scale = val_scale) else vl_q("value")
    }
    if (isTRUE(selectable)) {
      pt_tooltips <- c(list(vl_tooltip("_row_id:Q", title = "Row")), pt_tooltips)
      vl_chart(df_p) |>
        vl_mark_circle(clip = TRUE) |>
        vl_encode(
          x       = px,
          y       = py,
          color   = color_enc,
          opacity = vl_cond("jasp_select", 0.92, 0.25),
          size    = vl_cond("jasp_select", size_val + 24, size_val),
          tooltip = pt_tooltips
        ) |>
        vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
    } else {
      vl_chart(df_p) |>
        vl_mark_circle(size = size_val, opacity = opacity_val, clip = TRUE) |>
        vl_encode(x = px, y = py, color = color_enc, tooltip = pt_tooltips)
    }
  }

  if (length(jitter_parts) > 0L) {
    layers[[length(layers) + 1L]] <- build_pts_layer(do.call(rbind, jitter_parts), 28, 0.55, !axis_done)
    axis_done <- TRUE
  } else if (isTRUE(show_box) && length(outlier_parts) > 0L) {
    layers[[length(layers) + 1L]] <- build_pts_layer(do.call(rbind, outlier_parts), 38, 0.80, !axis_done)
    axis_done <- TRUE
  }

  if (isTRUE(label_outliers) && length(outlier_lbl_parts) > 0L) {
    ldf_out <- do.call(rbind, outlier_lbl_parts)
    lx <- if (isTRUE(horizontal)) vl_q("value") else vl_q("pos")
    ly <- if (isTRUE(horizontal)) vl_q("pos") else vl_q("value")
    layers[[length(layers) + 1L]] <- vl_chart(ldf_out) |>
      vl_mark_text(align = "left", dx = 7, fontSize = 10) |>
      vl_encode(x = lx, y = ly, text = vl_text("label"))
  }

  vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a multi-series interval / EMM / interaction plot (discrete errorbars or continuous CI ribbon).
#' 1:1 parity with Python `jasp_graphs.multi_series_interval`.
#' @export
jg_multi_series_interval <- function(x, estimates, series,
                                     ci_lower = NULL, ci_upper = NULL,
                                     x_order = NULL, series_order = NULL,
                                     x_label = "Group",
                                     value_label = "Value",
                                     series_label = "Series",
                                     interval_label = "95% CI",
                                     connect = TRUE,
                                     ribbon = FALSE,
                                     color_palette = NULL,
                                     fix_zero = FALSE,
                                     width = 460L, height = 320L) {
  n <- length(x)
  if (n == 0L || length(estimates) != n || length(series) != n) {
    stop("x, estimates, and series must be non-empty and equal length", call. = FALSE)
  }
  has_ci <- !is.null(ci_lower) && !is.null(ci_upper)
  if (has_ci && (length(ci_lower) != n || length(ci_upper) != n)) {
    stop("ci_lower and ci_upper must match x length", call. = FALSE)
  }

  x_label <- .decode_lbl(x_label)
  value_label <- .decode_lbl(value_label)
  series_label <- .decode_lbl(series_label)
  interval_label <- .decode_lbl(interval_label)

  x_is_num <- isTRUE(ribbon) || is.numeric(x)
  if (is.null(series_order) && is.factor(series)) series_order <- levels(series)
  if (!x_is_num && is.null(x_order) && is.factor(x)) x_order <- levels(x)

  ser_chr <- as.character(series)
  s_ord <- .order_groups(ser_chr, series_order)

  df <- data.frame(
    x        = if (x_is_num) as.numeric(x) else as.character(x),
    estimate = as.numeric(estimates),
    series   = ser_chr,
    stringsAsFactors = FALSE
  )
  if (has_ci) {
    df$ci_lo <- as.numeric(ci_lower)
    df$ci_hi <- as.numeric(ci_upper)
  }

  x_enc <- if (x_is_num) {
    vl_q("x", title = x_label, scale = vl_scale(zero = FALSE))
  } else {
    x_ord <- .order_groups(df$x, x_order)
    vl_n("x", title = x_label, sort = x_ord)
  }

  y_title <- if (has_ci && nzchar(interval_label)) sprintf("%s (%s)", value_label, interval_label) else value_label
  y_scale <- vl_scale(zero = isTRUE(fix_zero))

  pal <- jg_palette(color_palette)
  c_args <- list(field = "series", title = series_label, sort = s_ord, legend = vl_legend(title = series_label))
  if (!is.null(pal)) c_args$scale <- vl_scale(domain = s_ord, range = pal)
  c_enc <- do.call(vl_n, c_args)

  tooltips <- list(
    vl_tooltip("series:N", title = series_label),
    vl_tooltip(if (x_is_num) "x:Q" else "x:N", title = x_label),
    vl_tooltip("estimate:Q", format = ".3f", title = "Estimate")
  )
  if (has_ci) {
    tooltips <- c(tooltips, list(
      vl_tooltip("ci_lo:Q", format = ".3f", title = "Lower"),
      vl_tooltip("ci_hi:Q", format = ".3f", title = "Upper")
    ))
  }

  layers <- list()
  if (has_ci) {
    if (isTRUE(ribbon) && x_is_num) {
      layers[[length(layers) + 1L]] <- vl_chart(df) |>
        vl_mark_area(opacity = 0.18, clip = TRUE) |>
        vl_encode(
          x     = x_enc,
          y     = vl_q("ci_lo", title = y_title, scale = y_scale),
          y2    = vl_field("ci_hi"),
          color = c_enc
        )
    } else {
      layers[[length(layers) + 1L]] <- vl_chart(df) |>
        vl_mark_errorbar(ticks = list(size = 10), rule = list(strokeWidth = 1.5)) |>
        vl_encode(
          x     = x_enc,
          y     = vl_q("ci_lo", title = y_title, scale = y_scale),
          y2    = vl_field("ci_hi"),
          color = c_enc
        )
    }
  }
  if (isTRUE(connect)) {
    layers[[length(layers) + 1L]] <- vl_chart(df) |>
      vl_mark_line(strokeWidth = 1.8, clip = TRUE) |>
      vl_encode(x = x_enc, y = vl_q("estimate", title = y_title, scale = y_scale), color = c_enc)
  }
  if (!(isTRUE(ribbon) && x_is_num)) {
    layers[[length(layers) + 1L]] <- vl_chart(df) |>
      vl_mark_point(filled = TRUE, size = 75, clip = TRUE) |>
      vl_encode(
        x       = x_enc,
        y       = vl_q("estimate", title = y_title, scale = y_scale),
        color   = c_enc,
        tooltip = tooltips
      )
  }

  vl_layer(layers) |>
    vl_resolve_scale(color = "shared") |>
    vl_resolve_legend(color = "shared") |>
    vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a theme-free categorical frequency bar chart (ungrouped, dodged, or stacked).
#' 1:1 parity with Python `jasp_graphs.frequency_bar`.
#' @export
jg_frequency_bar <- function(categories, counts,
                             groups = NULL,
                             category_order = NULL,
                             group_order = NULL,
                             category_label = "Category",
                             y_label = "Count",
                             group_label = "Group",
                             position = c("dodge", "stack"),
                             color_palette = NULL,
                             width = 460L, height = 320L) {
  position <- match.arg(position)
  if (is.null(category_order) && is.factor(categories)) category_order <- levels(categories)
  cat_chr <- vapply(as.character(categories), .decode_lbl, character(1L), USE.NAMES = FALSE)
  cnt_num <- as.numeric(counts)
  if (length(cat_chr) == 0L || length(cat_chr) != length(cnt_num)) {
    stop("categories and counts must be non-empty and equal length", call. = FALSE)
  }

  category_label <- .decode_lbl(category_label)
  y_label <- .decode_lbl(y_label)
  group_label <- .decode_lbl(group_label)

  c_ord <- if (!is.null(category_order)) {
    .order_groups(cat_chr, vapply(as.character(category_order), .decode_lbl, character(1L), USE.NAMES = FALSE))
  } else {
    unique(cat_chr)
  }
  x_enc <- vl_n("category", title = category_label, sort = c_ord)

  if (is.null(groups)) {
    df <- data.frame(category = cat_chr, value = cnt_num, stringsAsFactors = FALSE)
    return(
      vl_chart(df) |>
        vl_mark_bar(width = list(band = 0.65), opacity = 0.82) |>
        vl_encode(
          x = x_enc,
          y = vl_q("value", title = y_label),
          tooltip = list(
            vl_tooltip("category:N", title = category_label),
            vl_tooltip("value:Q", format = ".3g", title = y_label)
          )
        ) |>
        vl_properties(width = as.integer(width), height = as.integer(height))
    )
  }

  if (is.null(group_order) && is.factor(groups)) group_order <- levels(groups)
  grp_chr <- vapply(as.character(groups), .decode_lbl, character(1L), USE.NAMES = FALSE)
  if (length(grp_chr) != length(cat_chr)) stop("groups must match categories length", call. = FALSE)
  g_ord <- if (!is.null(group_order)) {
    .order_groups(grp_chr, vapply(as.character(group_order), .decode_lbl, character(1L), USE.NAMES = FALSE))
  } else {
    unique(grp_chr)
  }

  df <- data.frame(category = cat_chr, group = grp_chr, value = cnt_num, stringsAsFactors = FALSE)
  pal <- jg_palette(color_palette)
  c_args <- list(field = "group", title = group_label, sort = g_ord, legend = vl_legend(title = group_label))
  if (!is.null(pal)) c_args$scale <- vl_scale(domain = g_ord, range = pal)
  c_enc <- do.call(vl_n, c_args)

  y_enc <- if (identical(position, "stack")) {
    vl_q("value", title = y_label, stack = "zero")
  } else {
    vl_q("value", title = y_label, stack = NULL)
  }
  enc_args <- list(
    x     = x_enc,
    y     = y_enc,
    color = c_enc,
    tooltip = list(
      vl_tooltip("category:N", title = category_label),
      vl_tooltip("group:N", title = group_label),
      vl_tooltip("value:Q", format = ".3g", title = y_label)
    )
  )
  if (identical(position, "dodge")) {
    enc_args$xOffset <- vl_n("group", sort = g_ord)
  }

  do.call(vl_encode, c(list(vl_chart(df) |> vl_mark_bar(opacity = 0.82, clip = TRUE)), enc_args)) |>
    vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build JASP's Paired Samples bar chart with Morey/within-subjects SE or Student-t CI error bars.
#'
#' Gracefully omits error bars when `n < 2` or SEs are non-finite so emitted Vega-Lite JSON never
#' contains raw `NaN` values. 1:1 parity with Python `jasp_graphs.pair_bar_chart`.
#' @export
jg_pair_bar <- function(label1, label2, mean1, mean2, se1, se2, n,
                        error_type = "ci",
                        ci_level = 0.95,
                        fix_zero = TRUE,
                        group_label = "Measure",
                        value_label = NULL,
                        se_label = "SE",
                        width = 420L, height = 300L) {
  l1 <- .decode_lbl(label1)
  l2 <- .decode_lbl(label2)
  m1 <- as.numeric(mean1)[1L]
  m2 <- as.numeric(mean2)[1L]
  s1 <- as.numeric(se1)[1L]
  s2 <- as.numeric(se2)[1L]
  n_obs <- as.integer(n)[1L]
  val_lbl <- if (!is.null(value_label)) .decode_lbl(value_label) else "Mean"
  err_t <- tolower(trimws(as.character(error_type)[1L]))

  ci_lo <- NULL
  ci_hi <- NULL
  if (identical(err_t, "se")) {
    lbl <- .decode_lbl(se_label)
    if (!is.na(n_obs) && n_obs >= 2L && is.finite(s1) && is.finite(s2)) {
      ci_lo <- c(m1 - s1, m2 - s2)
      ci_hi <- c(m1 + s1, m2 + s2)
    }
  } else {
    cl <- as.numeric(ci_level)[1L]
    if (is.finite(cl) && cl > 1.0 && cl < 100.0) cl <- cl / 100.0
    if (!is.finite(cl) || cl <= 0.0 || cl >= 1.0) cl <- 0.95
    lbl <- sprintf("%d%% CI", as.integer(round(cl * 100.0)))
    if (!is.na(n_obs) && n_obs >= 2L && is.finite(s1) && is.finite(s2)) {
      crit <- stats::qt(0.5 + 0.5 * cl, df = max(n_obs - 1L, 1L))
      half1 <- crit * s1
      half2 <- crit * s2
      ci_lo <- c(m1 - half1, m2 - half2)
      ci_hi <- c(m1 + half1, m2 + half2)
    }
  }

  jg_bar_plot(
    groups         = c(l1, l2),
    estimates      = c(m1, m2),
    ci_lower       = ci_lo,
    ci_upper       = ci_hi,
    group_label    = group_label,
    value_label    = val_lbl,
    interval_label = lbl,
    fix_zero       = isTRUE(fix_zero),
    width          = as.integer(width),
    height         = as.integer(height)
  )
}

.jg_safe_scale_vec <- function(arr) {
  mu <- .jg_safe_mean_and_std(arr)$mean
  if (!is.finite(mu)) mu <- 0.0
  d <- arr - mu
  s <- if (length(d) > 0L) max(abs(d)) else 0.0
  if (!is.finite(s) || s <= 0.0) return(list(u = numeric(length(arr)), mu = mu, s = 0.0))
  list(u = d / s, mu = mu, s = s)
}

.jg_safe_corrcoef_pair <- function(xi, xj) {
  if (length(xi) < 2L) return(NA_real_)
  si <- .jg_safe_scale_vec(xi)
  sj <- .jg_safe_scale_vec(xj)
  if (si$s <= 0.0 || sj$s <= 0.0) return(NA_real_)
  denom <- sqrt(sum(si$u * si$u) * sum(sj$u * sj$u))
  if (!is.finite(denom) || denom <= 0.0) return(NA_real_)
  max(-1.0, min(1.0, sum(si$u * sj$u) / denom))
}

.jg_lookup_panel <- function(panels, i, j) {
  if (is.null(panels) || !is.list(panels) || length(panels) == 0L) return(NULL)
  nms <- names(panels)
  if (!is.null(nms)) {
    k1 <- sprintf("%d,%d", i, j)
    if (k1 %in% nms) return(panels[[k1]])
    k2 <- sprintf("%d_%d", i, j)
    if (k2 %in% nms) return(panels[[k2]])
    k0 <- sprintf("%d,%d", i - 1L, j - 1L)
    if (k0 %in% nms) return(panels[[k0]])
    k0u <- sprintf("%d_%d", i - 1L, j - 1L)
    if (k0u %in% nms) return(panels[[k0u]])
  }
  if (length(panels) >= i && is.list(panels[[i]]) && !inherits(panels[[i]], "jasp_vl_spec") && length(panels[[i]]) >= j) {
    return(panels[[i]][[j]])
  }
  NULL
}

#' Build JASP's NxN correlation matrix grid (`selectable = FALSE`, non-colliding subcharts).
#'
#' 1:1 parity with Python `jasp_graphs.correlation_matrix_grid`:
#' - Diagonal Sturges histogram + KDE curve (`show_density = TRUE`) or bold variable label
#' - Lower-triangle (default) or upper-triangle (`scatter_upper = TRUE`) OLS scatterplots with `clip = TRUE`
#' - Opposite-triangle correlation text (`stat_mat` + optional `[ci_lo, ci_hi]`) or custom sub-panels
#'   (`lower_panels` / `upper_panels`, keyed by `"i,j"` 1-based or `"i-1,j-1"` 0-based or nested list)
#' - Rank transformation (`use_ranks = TRUE`) via average-tie ranks
#' @export
jg_correlation_matrix_grid <- function(columns, var_labels,
                                       show_density = TRUE,
                                       stat_mat = NULL,
                                       stat_prefix = "r",
                                       ci_lower_mat = NULL,
                                       ci_upper_mat = NULL,
                                       cell_size = 145L,
                                       max_vars = 6L,
                                       use_ranks = FALSE,
                                       lower_panels = NULL,
                                       upper_panels = NULL,
                                       scatter_upper = FALSE) {
  col_list <- if (is.matrix(columns)) {
    lapply(seq_len(ncol(columns)), function(k) as.numeric(columns[, k]))
  } else if (is.data.frame(columns)) {
    lapply(as.list(columns), as.numeric)
  } else {
    lapply(columns, as.numeric)
  }
  p <- length(col_list)
  if (p < 2L) return(NULL)

  eff_p <- min(p, max(2L, as.integer(max_vars)))
  if (!is.null(stat_mat) && !is.matrix(stat_mat)) stat_mat <- as.matrix(stat_mat)
  if (!is.null(ci_lower_mat) && !is.matrix(ci_lower_mat)) ci_lower_mat <- as.matrix(ci_lower_mat)
  if (!is.null(ci_upper_mat) && !is.matrix(ci_upper_mat)) ci_upper_mat <- as.matrix(ci_upper_mat)
  cs <- as.integer(cell_size)
  base_labels <- vapply(as.character(var_labels)[seq_len(eff_p)], .decode_lbl, character(1L), USE.NAMES = FALSE)
  labels <- if (isTRUE(use_ranks)) paste0("Ranks of ", base_labels) else base_labels

  scatter_cell <- function(xc, yc, ax_x_title, ax_y_title) {
    if (length(xc) < 3L) {
      return(
        vl_chart(data.frame(lbl = "n < 3", stringsAsFactors = FALSE)) |>
          vl_mark_text() |>
          vl_encode(text = vl_text("lbl")) |>
          vl_properties(width = cs, height = cs)
      )
    }
    if (isTRUE(use_ranks)) {
      xc <- rank(xc, ties.method = "average")
      yc <- rank(yc, ties.method = "average")
    }
    pt_df <- data.frame(x = xc, y = yc)
    x_e <- vl_q("x", title = if (!is.null(ax_x_title) && nzchar(ax_x_title)) ax_x_title else NULL, scale = vl_scale(zero = FALSE))
    y_e <- vl_q("y", title = if (!is.null(ax_y_title) && nzchar(ax_y_title)) ax_y_title else NULL, scale = vl_scale(zero = FALSE))
    sub_layers <- list(
      vl_chart(pt_df) |>
        vl_mark_circle(size = 22, opacity = 0.6, clip = TRUE) |>
        vl_encode(x = x_e, y = y_e)
    )
    if ((max(xc) - min(xc)) > 0.0) {
      sx <- .jg_safe_scale_vec(xc)
      sy <- .jg_safe_scale_vec(yc)
      if (sx$s > 0.0) {
        sxx <- sum(sx$u * sx$u)
        slope_s <- if (sxx > 0.0) sum(sx$u * sy$u) / sxx else 0.0
        gx <- c(min(xc), max(xc))
        gy <- c(
          sy$mu + sy$s * slope_s * ((gx[1L] - sx$mu) / sx$s),
          sy$mu + sy$s * slope_s * ((gx[2L] - sx$mu) / sx$s)
        )
        sub_layers[[length(sub_layers) + 1L]] <- vl_chart(data.frame(x = gx, y = gy)) |>
          vl_mark_line(strokeWidth = 1.5, clip = TRUE) |>
          vl_encode(x = x_e, y = y_e)
      }
    }
    vl_layer(sub_layers) |> vl_properties(width = cs, height = cs)
  }

  stat_text_cell <- function(i, j) {
    val <- if (!is.null(stat_mat)) {
      as.numeric(stat_mat[i, j])
    } else {
      xv <- col_list[[i]]
      yv <- col_list[[j]]
      ok <- is.finite(xv) & is.finite(yv)
      if (sum(ok) >= 3L) {
        xok <- xv[ok]
        yok <- yv[ok]
        if (isTRUE(use_ranks)) {
          xok <- rank(xok, ties.method = "average")
          yok <- rank(yok, ties.method = "average")
        }
        .jg_safe_corrcoef_pair(xok, yok)
      } else {
        NA_real_
      }
    }
    txt <- if (is.finite(val)) sprintf("%s = %.3f", stat_prefix, val) else "NA"
    has_ci <- !is.null(ci_lower_mat) && !is.null(ci_upper_mat) &&
      is.finite(as.numeric(ci_lower_mat[i, j])) && is.finite(as.numeric(ci_upper_mat[i, j]))
    if (has_ci) {
      lo_v <- as.numeric(ci_lower_mat[i, j])
      hi_v <- as.numeric(ci_upper_mat[i, j])
      txt <- sprintf("%s\n[%.3f, %.3f]", txt, lo_v, hi_v)
      return(
        vl_chart(data.frame(lbl = txt, stringsAsFactors = FALSE)) |>
          vl_mark_text(lineBreak = "\n") |>
          vl_encode(text = vl_text("lbl")) |>
          vl_properties(width = cs, height = cs)
      )
    }
    vl_chart(data.frame(lbl = txt, stringsAsFactors = FALSE)) |>
      vl_mark_text() |>
      vl_encode(text = vl_text("lbl")) |>
      vl_properties(width = cs, height = cs)
  }

  has_custom_panels <- (!is.null(lower_panels) && length(lower_panels) > 0L) ||
    (!is.null(upper_panels) && length(upper_panels) > 0L)

  vrows <- vector("list", eff_p)
  for (i in seq_len(eff_p)) {
    hcells <- vector("list", eff_p)
    for (j in seq_len(eff_p)) {
      if (i == j) {
        vals <- col_list[[i]]
        vals <- vals[is.finite(vals)]
        if (isTRUE(use_ranks) && length(vals) > 0L) vals <- rank(vals, ties.method = "average")
        if (isTRUE(show_density) && length(vals) >= 3L && (max(vals) - min(vals)) > 0.0) {
          sd_i <- .jg_safe_std(vals)
          edges_i <- if (length(vals) >= 2L && is.finite(sd_i) && sd_i > 0.0) {
            jg_histogram_bin_edges(vals, bin_width_type = "sturges")$edges
          } else {
            NULL
          }
          hcells[[j]] <- jg_histogram(
            vals,
            breaks       = edges_i,
            show_density = TRUE,
            x_label      = if (i == eff_p) labels[i] else "",
            y_label      = if (j == 1L) "Density" else "",
            width        = cs,
            height       = cs
          )
        } else {
          hcells[[j]] <- vl_chart(data.frame(lbl = labels[i], stringsAsFactors = FALSE)) |>
            vl_mark_text(fontWeight = "bold") |>
            vl_encode(text = vl_text("lbl")) |>
            vl_properties(width = cs, height = cs)
        }
      } else if ((i < j && isTRUE(scatter_upper)) || (i > j && !isTRUE(scatter_upper))) {
        xv <- col_list[[j]]
        yv <- col_list[[i]]
        ok <- is.finite(xv) & is.finite(yv)
        hcells[[j]] <- scatter_cell(
          xv[ok],
          yv[ok],
          if (i == eff_p) labels[j] else NULL,
          if (j == 1L) labels[i] else NULL
        )
      } else if (i > j && isTRUE(scatter_upper)) {
        panel <- .jg_lookup_panel(lower_panels, i, j)
        if (!is.null(panel)) {
          hcells[[j]] <- panel
        } else {
          hcells[[j]] <- vl_chart(data.frame(lbl = "", stringsAsFactors = FALSE)) |>
            vl_mark_text() |>
            vl_encode(text = vl_text("lbl")) |>
            vl_properties(width = cs, height = cs)
        }
      } else {
        panel <- .jg_lookup_panel(upper_panels, i, j)
        if (!is.null(panel)) {
          hcells[[j]] <- panel
        } else {
          hcells[[j]] <- stat_text_cell(i, j)
        }
      }
    }
    vrows[[i]] <- vl_hconcat(hcells, spacing = 6L)
  }

  grid <- vl_vconcat(vrows, spacing = 6L)
  if (has_custom_panels) {
    return(grid |> vl_resolve_scale(x = "independent", y = "independent", color = "independent"))
  }
  grid |> vl_resolve_scale(x = "independent", y = "independent")
}
