# Canonical theme-free descriptive & distribution plots for JASP NG (`jaspGraphsNg`).
# Parity with Python `jasp_graphs.descriptives` targeting Vega-Lite v6 & `@jasp/results-ui`.

.decode_lbl <- function(s) {
  if (is.null(s)) return("")
  jaspNg::jasp_decode(as.character(s)[1L])
}

.gaussian_kde <- function(vals, grid) {
  n <- length(vals)
  if (n < 2L) return(numeric(length(grid)))
  s <- stats::sd(vals)
  iqr <- stats::IQR(vals)
  sigma <- if (is.finite(s) && s > 0 && is.finite(iqr) && iqr > 0) min(s, iqr / 1.34) else max(s, 1e-6, na.rm = TRUE)
  bw <- max(0.9 * sigma * (n^(-0.2)), 1e-6)
  # Use base R's C FFT KDE (O(N + M log M), zero O(N*M) matrix allocation)
  d <- stats::density(vals, bw = bw, n = 256L, from = min(grid), to = max(grid))
  stats::approx(d$x, d$y, xout = grid, rule = 2L)$y
}

#' Build JASP's Descriptives Plot (group Mean/Median +/- CI/SE error bars + optional connecting line).
#' @export
jg_descriptives_interval <- function(groups, estimates, ci_lower, ci_upper,
                                     group_label = "Group",
                                     value_label = "Value",
                                     interval_label = "95% CI",
                                     connect_groups = TRUE,
                                     width = 420L, height = 300L) {
  groups <- as.character(groups)
  estimates <- as.numeric(estimates)
  ci_lower <- as.numeric(ci_lower)
  ci_upper <- as.numeric(ci_upper)
  n <- length(groups)
  if (n == 0L || length(estimates) != n || length(ci_lower) != n || length(ci_upper) != n) {
    stop("groups, estimates, ci_lower, and ci_upper must be non-empty and equal length", call. = FALSE)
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
      y2 = vl_q("ci_hi")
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
  if (isTRUE(connect_groups) && n >= 2L) {
    layers[[length(layers) + 1L]] <- vl_chart(df) |>
      vl_mark_line(strokeWidth = 1.5) |>
      vl_encode(x = x_enc, y = vl_q("estimate"))
  }
  layers <- c(layers, list(err, pts))
  vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build JASP's Bar Plot (bars with optional CI/SE error bars and optional zero-fixed axis).
#' @export
jg_bar_plot <- function(groups, estimates,
                        ci_lower = NULL, ci_upper = NULL,
                        group_label = "Group",
                        value_label = "Value",
                        interval_label = "",
                        fix_zero = TRUE,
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
    vl_mark_bar(width = list(band = 0.55), opacity = 0.85) |>
    vl_encode(
      x       = x_enc,
      y       = vl_q("estimate", title = y_title, scale = y_scale),
      color   = vl_n("group", legend = NULL),
      tooltip = tooltips
    )

  if (!has_err) {
    return(bars |> vl_properties(width = as.integer(width), height = as.integer(height)))
  }

  err <- vl_chart(df) |>
    vl_mark_errorbar(ticks = list(size = 12), rule = list(strokeWidth = 1.5)) |>
    vl_encode(
      x  = x_enc,
      y  = vl_q("ci_lo", title = y_title, scale = y_scale),
      y2 = vl_q("ci_hi")
    )
  vl_layer(bars, err) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build JASP's Q-Q Plot of (standardized) residuals against standard normal quantiles.
#' Emits `_row_id` and `jasp_select` when `selectable = TRUE` for brushing/filtering in `@jasp/results-ui`.
#' @export
jg_qq_plot <- function(residuals,
                       row_ids = NULL,
                       x_label = "Theoretical Quantiles",
                       y_label = "Standardized Residuals",
                       standardize = TRUE,
                       ci_level = NULL,
                       selectable = TRUE,
                       width = 440L, height = 320L) {
  x_label <- .decode_lbl(x_label)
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

  pts_df <- data.frame(
    `_row_id`   = rids_sorted,
    theoretical = theo,
    sample      = sample_sorted,
    check.names = FALSE
  )

  lo <- min(min(theo), min(sample_sorted))
  hi <- max(max(theo), max(sample_sorted))
  ref_df <- data.frame(x = c(lo, hi), y = c(lo, hi))

  ref_line <- vl_chart(ref_df) |>
    vl_mark_line(strokeDash = c(5, 4), strokeWidth = 1.5, opacity = 0.75) |>
    vl_encode(
      x = vl_q("x", title = x_label, scale = vl_scale(zero = FALSE)),
      y = vl_q("y", title = y_label, scale = vl_scale(zero = FALSE))
    )

  tooltips <- list(
    vl_tooltip("_row_id:Q", title = "Row"),
    vl_tooltip("theoretical:Q", format = ".3f", title = x_label),
    vl_tooltip("sample:Q", format = ".3f", title = y_label)
  )

  if (isTRUE(selectable)) {
    pts <- vl_chart(pts_df) |>
      vl_mark_circle(stroke = "#0f172a", strokeWidth = 0.6) |>
      vl_encode(
        x       = vl_q("theoretical", title = x_label, scale = vl_scale(zero = FALSE)),
        y       = vl_q("sample", title = y_label, scale = vl_scale(zero = FALSE)),
        opacity = vl_cond("jasp_select", 0.92, 0.25),
        size    = vl_cond("jasp_select", 65, 36),
        tooltip = tooltips
      ) |>
      vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
  } else {
    pts <- vl_chart(pts_df) |>
      vl_mark_circle(size = 40, opacity = 0.75) |>
      vl_encode(
        x       = vl_q("theoretical", title = x_label, scale = vl_scale(zero = FALSE)),
        y       = vl_q("sample", title = y_label, scale = vl_scale(zero = FALSE)),
        tooltip = tooltips
      )
  }

  layers <- list()
  if (!is.null(ci_level) && is.numeric(ci_level) && ci_level > 0 && ci_level < 1) {
    z_crit <- stats::qnorm(0.5 + 0.5 * ci_level)
    se_vals <- sqrt(probs * (1.0 - probs) / n) / pmax(stats::dnorm(theo), 1e-12)
    band_df <- data.frame(x = theo, lo = theo - z_crit * se_vals, hi = theo + z_crit * se_vals)
    layers[[length(layers) + 1L]] <- vl_chart(band_df) |>
      vl_mark_area(opacity = 0.18) |>
      vl_encode(
        x  = vl_q("x", title = x_label, scale = vl_scale(zero = FALSE)),
        y  = vl_q("lo", title = y_label, scale = vl_scale(zero = FALSE)),
        y2 = vl_q("hi")
      )
  }
  layers <- c(layers, list(ref_line, pts))
  vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build JASP's signature Raincloud Plot (half-violin KDE + boxplot + deterministic jittered points).
#' @export
jg_raincloud <- function(groups, values,
                         row_ids = NULL,
                         group_label = "Group",
                         value_label = "Value",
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

  unique_groups <- unique(grp_vec)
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
        pad <- max((hi - lo) * 0.15, 1e-3)
        grid <- seq(lo - pad, hi + pad, length.out = 64L)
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
        qs <- unname(stats::quantile(g_vals, probs = c(0.25, 0.50, 0.75), names = FALSE))
        iqr <- qs[3L] - qs[1L]
        in_lo <- g_vals[g_vals >= qs[1L] - 1.5 * iqr]
        in_hi <- g_vals[g_vals <= qs[3L] + 1.5 * iqr]
        box_parts[[length(box_parts) + 1L]] <- data.frame(
          group  = g_name,
          pos    = g_idx,
          pos_lo = g_idx - 0.045,
          pos_hi = g_idx + 0.045,
          w_lo   = if (length(in_lo) > 0L) min(in_lo) else min(g_vals),
          q1     = qs[1L],
          median = qs[2L],
          q3     = qs[3L],
          w_hi   = if (length(in_hi) > 0L) max(in_hi) else max(g_vals),
          stringsAsFactors = FALSE
        )
      }

      if (isTRUE(show_points)) {
        jit <- stats::runif(length(g_vals), -0.34, -0.10)
        pt_parts[[length(pt_parts) + 1L]] <- data.frame(
          `_row_id` = g_rids,
          group     = rep(g_name, length(g_vals)),
          value     = g_vals,
          pos       = g_idx + jit,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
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
      vl_tooltip("_row_id:Q", title = "Row"),
      vl_tooltip("group:N", title = group_label),
      vl_tooltip("value:Q", format = ".3f", title = value_label)
    )
    if (isTRUE(selectable)) {
      vl_chart(pt_df) |>
        vl_mark_circle(stroke = "#0f172a", strokeWidth = 0.6) |>
        vl_encode(
          x       = x_enc,
          y       = y_enc,
          color   = vl_n("group", legend = NULL),
          opacity = vl_cond("jasp_select", 0.90, 0.25),
          size    = vl_cond("jasp_select", 52, 28),
          tooltip = tooltips
        ) |>
        vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
    } else {
      vl_chart(pt_df) |>
        vl_mark_circle(size = 28, opacity = 0.55) |>
        vl_encode(x = x_enc, y = y_enc, color = vl_n("group", legend = NULL), tooltip = tooltips)
    }
  }

  layers <- list()
  axis_attached <- FALSE
  if (isTRUE(horizontal)) {
    if (length(kde_parts) > 0L) {
      kde_df <- do.call(rbind, kde_parts)
      layers[[length(layers) + 1L]] <- vl_chart(kde_df) |>
        vl_mark_area(opacity = 0.45, interpolate = "monotone") |>
        vl_encode(
          x     = vl_q("value", title = value_label, scale = vl_scale(zero = FALSE)),
          y     = vl_q("pos_base", axis = grp_axis, scale = grp_scale),
          y2    = vl_q("pos_top"),
          color = vl_n("group", title = group_label, legend = NULL)
        )
      axis_attached <- TRUE
    }
    if (length(box_parts) > 0L) {
      box_df <- do.call(rbind, box_parts)
      bx <- if (!axis_attached) vl_q("w_lo", title = value_label, scale = vl_scale(zero = FALSE)) else vl_q("w_lo")
      by <- if (!axis_attached) vl_q("pos", axis = grp_axis, scale = grp_scale) else vl_q("pos")
      axis_attached <- TRUE
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_rule(strokeWidth = 1.5) |>
        vl_encode(x = bx, x2 = vl_q("w_hi"), y = by, color = vl_n("group", legend = NULL))
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_rect(opacity = 0.8, strokeWidth = 1.0) |>
        vl_encode(
          x  = vl_q("q1"), x2 = vl_q("q3"), y = vl_q("pos_lo"), y2 = vl_q("pos_hi"),
          color = vl_n("group", legend = NULL),
          tooltip = list(
            vl_tooltip("group:N", title = group_label),
            vl_tooltip("q1:Q", format = ".3f", title = "Q1"),
            vl_tooltip("median:Q", format = ".3f", title = "Median"),
            vl_tooltip("q3:Q", format = ".3f", title = "Q3")
          )
        )
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_tick(thickness = 2.2, size = 12, orient = "vertical") |>
        vl_encode(x = vl_q("median"), y = vl_q("pos"))
    }
    if (length(pt_parts) > 0L) {
      pt_df <- do.call(rbind, pt_parts)
      px <- if (!axis_attached) vl_q("value", title = value_label, scale = vl_scale(zero = FALSE)) else vl_q("value")
      py <- if (!axis_attached) vl_q("pos", axis = grp_axis, scale = grp_scale) else vl_q("pos")
      layers[[length(layers) + 1L]] <- build_pts(pt_df, px, py)
    }
  } else {
    if (length(kde_parts) > 0L) {
      kde_df <- do.call(rbind, kde_parts)
      layers[[length(layers) + 1L]] <- vl_chart(kde_df) |>
        vl_mark_area(opacity = 0.45, orient = "horizontal", interpolate = "monotone") |>
        vl_encode(
          x     = vl_q("pos_base", axis = grp_axis, scale = grp_scale),
          x2    = vl_q("pos_top"),
          y     = vl_q("value", title = value_label, scale = vl_scale(zero = FALSE)),
          color = vl_n("group", title = group_label, legend = NULL)
        )
      axis_attached <- TRUE
    }
    if (length(box_parts) > 0L) {
      box_df <- do.call(rbind, box_parts)
      bx <- if (!axis_attached) vl_q("pos", axis = grp_axis, scale = grp_scale) else vl_q("pos")
      by <- if (!axis_attached) vl_q("w_lo", title = value_label, scale = vl_scale(zero = FALSE)) else vl_q("w_lo")
      axis_attached <- TRUE
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_rule(strokeWidth = 1.5) |>
        vl_encode(x = bx, y = by, y2 = vl_q("w_hi"), color = vl_n("group", legend = NULL))
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_rect(opacity = 0.8, strokeWidth = 1.0) |>
        vl_encode(
          x = vl_q("pos_lo"), x2 = vl_q("pos_hi"), y = vl_q("q1"), y2 = vl_q("q3"),
          color = vl_n("group", legend = NULL),
          tooltip = list(
            vl_tooltip("group:N", title = group_label),
            vl_tooltip("q1:Q", format = ".3f", title = "Q1"),
            vl_tooltip("median:Q", format = ".3f", title = "Median"),
            vl_tooltip("q3:Q", format = ".3f", title = "Q3")
          )
        )
      layers[[length(layers) + 1L]] <- vl_chart(box_df) |>
        vl_mark_tick(thickness = 2.2, size = 12, orient = "horizontal") |>
        vl_encode(x = vl_q("pos"), y = vl_q("median"))
    }
    if (length(pt_parts) > 0L) {
      pt_df <- do.call(rbind, pt_parts)
      px <- if (!axis_attached) vl_q("pos", axis = grp_axis, scale = grp_scale) else vl_q("pos")
      py <- if (!axis_attached) vl_q("value", title = value_label, scale = vl_scale(zero = FALSE)) else vl_q("value")
      layers[[length(layers) + 1L]] <- build_pts(pt_df, px, py)
    }
  }

  vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a theme-free scatter plot with `_row_id` selection hooks, optional OLS regression line + CI band,
#' and optional unstacked marginal KDE density plots.
#' @export
jg_scatter <- function(x, y,
                       row_ids = NULL,
                       groups = NULL,
                       x_label = "X",
                       y_label = "Y",
                       group_label = "Group",
                       selectable = TRUE,
                       regression = FALSE,
                       marginal = FALSE,
                       width = 460L, height = 340L) {
  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)
  group_label <- .decode_lbl(group_label)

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

  df <- data.frame(`_row_id` = rids_clean, x = x_clean, y = y_clean, check.names = FALSE)
  tooltips <- list(
    vl_tooltip("_row_id:Q", title = "Row"),
    vl_tooltip("x:Q", format = ".3f", title = x_label),
    vl_tooltip("y:Q", format = ".3f", title = y_label)
  )
  enc_args <- list(
    x       = vl_q("x", title = x_label, scale = vl_scale(zero = FALSE)),
    y       = vl_q("y", title = y_label, scale = vl_scale(zero = FALSE)),
    tooltip = tooltips
  )
  if (has_grp) {
    df$group <- grp_vals[ok]
    enc_args$color <- vl_n("group", title = group_label)
    enc_args$tooltip <- c(list(tooltips[[1L]], vl_tooltip("group:N", title = group_label)), tooltips[2:3])
  }
  if (isTRUE(selectable)) {
    enc_args$opacity <- vl_cond("jasp_select", 0.92, 0.20)
    enc_args$size    <- vl_cond("jasp_select", 65, 36)
  }

  pts <- do.call(vl_encode, c(list(vl_chart(df) |> vl_mark_circle(stroke = "#0f172a", strokeWidth = 0.6)), enc_args))
  if (isTRUE(selectable)) {
    pts <- pts |> vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
  }

  main_layers <- list(pts)
  if (isTRUE(regression) && length(x_clean) >= 3L) {
    fit_groups <- if (has_grp) unique(df$group) else "__all__"
    reg_parts <- list()
    for (fg in fit_groups) {
      sub_idx <- if (has_grp) (df$group == fg) else rep(TRUE, nrow(df))
      sx <- df$x[sub_idx]
      sy <- df$y[sub_idx]
      if (length(sx) < 3L || stats::sd(sx) == 0) next
      fit <- tryCatch(stats::lm(sy ~ sx), error = function(e) NULL)
      if (is.null(fit)) next
      gx <- seq(min(sx), max(sx), length.out = 50L)
      pred <- tryCatch(stats::predict(fit, newdata = data.frame(sx = gx), interval = "confidence"), error = function(e) NULL)
      if (is.null(pred)) next
      part <- data.frame(x = gx, fit = pred[, "fit"], lo = pred[, "lwr"], hi = pred[, "upr"], stringsAsFactors = FALSE)
      if (has_grp) part$group <- fg
      reg_parts[[length(reg_parts) + 1L]] <- part
    }
    if (length(reg_parts) > 0L) {
      reg_df <- do.call(rbind, reg_parts)
      band <- vl_chart(reg_df) |> vl_mark_area(opacity = 0.18) |>
        vl_encode(x = vl_q("x"), y = vl_q("lo"), y2 = vl_q("hi"),
                  color = if (has_grp) vl_n("group", legend = NULL) else NULL)
      line <- vl_chart(reg_df) |> vl_mark_line(strokeWidth = 2.0) |>
        vl_encode(x = vl_q("x"), y = vl_q("fit"),
                  color = if (has_grp) vl_n("group", legend = NULL) else NULL)
      main_layers <- c(list(band, line), main_layers)
    }
  }

  main_chart <- if (length(main_layers) == 1L) {
    main_layers[[1L]] |> vl_properties(width = as.integer(width), height = as.integer(height))
  } else {
    vl_layer(main_layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
  }

  if (!isTRUE(marginal) || length(x_clean) < 3L) return(main_chart)

  # Unstacked overlapping marginal KDE areas (stack = NULL + order on horizontal marginal)
  build_kde_df <- function(vals_vec, grp_vec_opt) {
    lo <- min(vals_vec); hi <- max(vals_vec)
    pad <- max((hi - lo) * 0.08, 1e-6)
    grid <- seq(lo - pad, hi + pad, length.out = 80L)
    if (is.null(grp_vec_opt)) {
      return(data.frame(val = grid, dens = .gaussian_kde(vals_vec, grid), stringsAsFactors = FALSE))
    }
    ugrps <- unique(grp_vec_opt)
    parts <- lapply(ugrps, function(g) {
      gv <- vals_vec[grp_vec_opt == g]
      if (length(gv) < 2L) return(NULL)
      data.frame(val = grid, dens = .gaussian_kde(gv, grid), group = g, stringsAsFactors = FALSE)
    })
    parts <- parts[!vapply(parts, is.null, logical(1L))]
    if (length(parts) == 0L) return(NULL)
    do.call(rbind, parts)
  }

  kx <- build_kde_df(df$x, if (has_grp) df$group else NULL)
  ky <- build_kde_df(df$y, if (has_grp) df$group else NULL)
  if (is.null(kx) || is.null(ky)) return(main_chart)

  top_kde <- vl_chart(kx) |>
    vl_mark_area(fillOpacity = 0.28, line = list(strokeWidth = 1.5), interpolate = "monotone") |>
    vl_encode(
      x     = vl_q("val", axis = NULL, scale = vl_scale(zero = FALSE)),
      y     = vl_q("dens", axis = NULL, stack = NULL),
      color = if (has_grp) vl_n("group", legend = NULL) else NULL
    ) |>
    vl_properties(width = as.integer(width), height = 65L)

  right_kde <- vl_chart(ky) |>
    vl_mark_area(orient = "horizontal", fillOpacity = 0.28, line = list(strokeWidth = 1.5), interpolate = "monotone") |>
    vl_encode(
      y     = vl_q("val", axis = NULL, scale = vl_scale(zero = FALSE)),
      x     = vl_q("dens", axis = NULL, stack = NULL),
      order = vl_q("val"),
      color = if (has_grp) vl_n("group", legend = NULL) else NULL
    ) |>
    vl_properties(width = 65L, height = as.integer(height))

  bottom_row <- vl_hconcat(main_chart, right_kde, spacing = 6L)
  vl_vconcat(top_kde, bottom_row, spacing = 6L)
}
