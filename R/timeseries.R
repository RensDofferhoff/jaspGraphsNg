# Shared theme-free Vega-Lite v6 time-series chart builders (`jaspGraphsNg`).
# 1:1 parity with Python `jasp_graphs.timeseries`.

.jg_format_time_one <- function(v) {
  if (is.character(v)) return(v)
  if (inherits(v, "Date")) return(format(v, "%Y-%m-%d"))
  if (inherits(v, c("POSIXct", "POSIXlt"))) {
    sec_num <- as.numeric(v)
    whole <- floor(sec_num)
    us <- as.integer(round((sec_num - whole) * 1e6))
    if (us >= 1000000L) {
      whole <- whole + 1.0
      us <- 0L
    }
    dt <- as.POSIXct(whole, origin = "1970-01-01", tz = "UTC")
    base_str <- format(dt, "%Y-%m-%dT%H:%M:%S", tz = "UTC")
    if (us > 0L) {
      frac <- sub("0+$", "", sprintf("%06d", us))
      return(paste0(base_str, ".", frac, "Z"))
    }
    return(paste0(base_str, "Z"))
  }
  sec_num <- as.numeric(v)
  whole <- floor(sec_num)
  us <- as.integer(round((sec_num - whole) * 1e6))
  if (us >= 1000000L) {
    whole <- whole + 1.0
    us <- 0L
  }
  dt <- as.POSIXct(whole, origin = "1970-01-01", tz = "UTC")
  base_str <- format(dt, "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  if (us > 0L) {
    frac <- sub("0+$", "", sprintf("%06d", us))
    return(paste0(base_str, ".", frac, "Z"))
  }
  paste0(base_str, "Z")
}

.jg_format_time_vec <- function(values, is_date) {
  if (!isTRUE(is_date)) return(as.numeric(values))
  if (is.character(values)) return(values)
  if (inherits(values, "Date")) return(format(values, "%Y-%m-%d"))
  if (is.list(values)) {
    return(vapply(values, .jg_format_time_one, character(1L), USE.NAMES = FALSE))
  }
  vapply(seq_along(values), function(i) .jg_format_time_one(values[i]), character(1L), USE.NAMES = FALSE)
}

.jg_ts_semantic_axis <- function(meta, title) {
  decoded <- .decode_lbl(title)
  if (is.null(meta) || !is.list(meta)) return(list(axis_kw = list(), title = decoded))
  sem <- if (is.character(meta$semantic) && length(meta$semantic) == 1L) tolower(trimws(meta$semantic)) else NULL
  dt_tag <- if (is.character(meta$data_type) && length(meta$data_type) == 1L) tolower(trimws(meta$data_type)) else NULL
  if ((!is.null(sem) && sem %in% c("currency", "percent", "unit", "fixed", "scientific")) ||
      (!is.null(dt_tag) && dt_tag %in% c("duration", "time", "time64"))) {
    ax <- vl_axis_format_for_meta(meta, title = decoded)
    eff_title <- if (!is.null(ax$title) && nzchar(ax$title)) ax$title else decoded
    ax$title <- NULL
    return(list(axis_kw = ax, title = eff_title))
  }
  list(axis_kw = list(), title = decoded)
}

.jg_ts_tooltip_fmt <- function(meta, default = ".4f") {
  if (is.null(meta) || !is.list(meta)) return(default)
  sem <- if (is.character(meta$semantic) && length(meta$semantic) == 1L) tolower(trimws(meta$semantic)) else NULL
  dec <- if (!is.null(meta$decimals) && !is.logical(meta$decimals) && !is.na(meta$decimals)) {
    v <- suppressWarnings(as.integer(meta$decimals)[1L])
    if (!is.na(v) && v >= 0L) v else NULL
  } else {
    NULL
  }
  if (identical(sem, "percent")) {
    return(sprintf(".%d%%", if (!is.null(dec)) dec else 1L))
  }
  if (identical(sem, "currency")) {
    if (!is.null(dec)) return(sprintf(",.%df", dec))
    cc <- if (is.character(meta$currency_code) && length(meta$currency_code) == 1L) toupper(trimws(meta$currency_code)) else ""
    return(if (cc %in% c("JPY", "KRW", "CLP", "ISK", "VND")) ",.0f" else ",.2f")
  }
  default
}

.jg_clean_num_vec <- function(x) {
  if (is.list(x)) {
    vapply(x, function(el) {
      if (is.null(el) || length(el) == 0L) return(NA_real_)
      v <- suppressWarnings(as.numeric(el)[1L])
      if (is.finite(v)) v else NA_real_
    }, numeric(1L))
  } else {
    v <- as.numeric(x)
    ifelse(is.finite(v), v, NA_real_)
  }
}

#' Return a consistent, theme-free `list(x = ..., tooltip = ...)` pair for temporal or numeric time axes.
#' 1:1 parity with Python `jasp_graphs.timeseries.time_axis_encoding`.
#' @export
jg_time_axis_encoding <- function(field, title,
                                  is_date = FALSE,
                                  time_meta = NULL,
                                  axis_format = NULL,
                                  domain = NULL,
                                  zero = FALSE) {
  eff_title <- .decode_lbl(title)
  is_native_temporal <- isTRUE(is_date) && !is.null(time_meta) &&
    identical(vl_type_for_column(time_meta), "temporal")

  if (is_native_temporal) {
    dom_fmt <- if (!is.null(domain)) .jg_format_time_vec(domain, TRUE) else NULL
    return(list(
      x = vl_temporal_x(field, title = eff_title, meta = time_meta, axis_format = axis_format, domain = dom_fmt),
      tooltip = vl_temporal_tooltip(field, title = eff_title, meta = time_meta, format = axis_format)
    ))
  }

  if (isTRUE(is_date)) {
    x_args <- list(field = field, title = eff_title)
    if (!is.null(axis_format)) x_args$axis <- vl_axis(format = axis_format)
    if (!is.null(domain)) x_args$scale <- vl_scale(domain = .jg_format_time_vec(domain, TRUE))
    tt <- vl_tooltip(field, type = "temporal", title = eff_title, format = axis_format)
    return(list(x = do.call(vl_temporal, x_args), tooltip = tt))
  }

  sc_args <- list(zero = isTRUE(zero))
  if (!is.null(domain)) sc_args$domain <- as.numeric(domain)
  x_args <- list(field = field, title = eff_title, scale = do.call(vl_scale, sc_args))
  if (!is.null(axis_format)) x_args$axis <- vl_axis(format = axis_format)
  list(
    x       = do.call(vl_q, x_args),
    tooltip = vl_tooltip(field, type = "quantitative", title = eff_title, format = axis_format %||% ".3f")
  )
}

#' Build a theme-free Vega-Lite v6 line chart with single or multi-level credible/confidence ribbons.
#'
#' 1:1 parity with Python `jasp_graphs.timeseries.ribbon_line_chart`:
#' - Single ribbon via `lo`/`hi`, or nested multi-level fan ribbons via `ribbons`
#' - Optional observed series overlay as selectable `_row_id` points (`"points"`),
#'   a separate line (`"line"`), or both (`"both"`)
#' - Optional vertical forecast/split divider (`split_x`), `vlines`, and `hlines`
#' @export
jg_ribbon_line <- function(t, mean,
                           lo = NULL, hi = NULL,
                           ribbons = NULL,
                           is_date = FALSE,
                           time_meta = NULL,
                           y_meta = NULL,
                           x_label = "Time",
                           y_label = "Value",
                           line_label = "Mean",
                           obs_t = NULL,
                           obs_y = NULL,
                           obs_label = "Observed",
                           obs_mode = c("points", "line", "both"),
                           row_ids = NULL,
                           selectable = TRUE,
                           split_x = NULL,
                           hlines = list(),
                           vlines = list(),
                           color_palette = NULL,
                           title = "",
                           width = 560L, height = 320L) {
  obs_mode <- match.arg(obs_mode)
  n <- length(t)
  mean_clean <- .jg_clean_num_vec(mean)
  if (n == 0L || length(mean_clean) != n) {
    stop("t and mean must be non-empty and equal length", call. = FALSE)
  }
  t_fmt <- .jg_format_time_vec(t, is_date)

  # Normalize ribbons list (outermost first -> innermost last)
  norm_ribbons <- list()
  if (!is.null(ribbons) && length(ribbons) > 0L) {
    n_rib <- length(ribbons)
    default_ops <- if (n_rib == 1L) 0.28 else seq(0.14, 0.28, length.out = n_rib)
    for (r_idx in seq_len(n_rib)) {
      item <- ribbons[[r_idx]]
      if (is.list(item) && !is.null(item$lo) && !is.null(item$hi)) {
        r_lo <- .jg_clean_num_vec(item$lo)
        r_hi <- .jg_clean_num_vec(item$hi)
        r_op <- as.numeric(item$opacity %||% default_ops[r_idx])[1L]
        r_t  <- if (!is.null(item$t)) .jg_format_time_vec(item$t, is_date) else t_fmt
      } else {
        r_lo <- .jg_clean_num_vec(item[[1L]])
        r_hi <- .jg_clean_num_vec(item[[2L]])
        r_op <- if (length(item) >= 3L) as.numeric(item[[3L]])[1L] else default_ops[r_idx]
        r_t  <- t_fmt
      }
      if (length(r_lo) != length(r_t) || length(r_hi) != length(r_t)) {
        stop("Each ribbon's lo and hi vectors must match t length", call. = FALSE)
      }
      norm_ribbons[[r_idx]] <- list(t = r_t, lo = r_lo, hi = r_hi, opacity = r_op)
    }
  } else if (!is.null(lo) && !is.null(hi)) {
    lo_clean <- .jg_clean_num_vec(lo)
    hi_clean <- .jg_clean_num_vec(hi)
    if (length(lo_clean) != n || length(hi_clean) != n) {
      stop("lo and hi must match t length", call. = FALSE)
    }
    norm_ribbons[[1L]] <- list(t = t_fmt, lo = lo_clean, hi = hi_clean, opacity = 0.28)
  }

  # Compute y-axis domain spanning line, ribbons, observed values, and hlines
  all_y <- mean_clean[is.finite(mean_clean)]
  for (rb in norm_ribbons) {
    all_y <- c(all_y, rb$lo[is.finite(rb$lo)], rb$hi[is.finite(rb$hi)])
  }
  obs_y_clean <- NULL
  obs_t_fmt <- NULL
  if (!is.null(obs_y)) {
    obs_y_clean <- .jg_clean_num_vec(obs_y)
    obs_t_raw <- if (!is.null(obs_t)) obs_t else t
    if (length(obs_t_raw) != length(obs_y_clean)) {
      stop("obs_t and obs_y must have equal length", call. = FALSE)
    }
    obs_t_fmt <- .jg_format_time_vec(obs_t_raw, is_date)
    all_y <- c(all_y, obs_y_clean[is.finite(obs_y_clean)])
  }
  hl_num <- if (length(hlines) > 0L) as.numeric(unlist(hlines)) else numeric(0)
  finite_hlines <- hl_num[is.finite(hl_num)]
  all_y <- c(all_y, finite_hlines)
  if (length(all_y) == 0L) all_y <- c(0.0, 1.0)

  y_lo <- min(all_y)
  y_hi <- max(all_y)
  y_pad <- if (y_hi > y_lo) 0.05 * (y_hi - y_lo) else 1.0
  y_scale <- vl_scale(domain = c(y_lo - y_pad, y_hi + y_pad), zero = FALSE)

  x_pair <- jg_time_axis_encoding("t", x_label, is_date = is_date, time_meta = time_meta)
  x_enc <- x_pair$x
  x_tt  <- x_pair$tooltip

  y_sem <- .jg_ts_semantic_axis(y_meta, y_label)
  y_ax_kw <- y_sem$axis_kw
  y_eff_title <- y_sem$title
  y_tt_fmt <- .jg_ts_tooltip_fmt(y_meta, default = ".4f")
  line_lbl <- .decode_lbl(line_label)
  obs_lbl  <- .decode_lbl(obs_label)

  make_y_enc <- function(field_name) {
    if (length(y_ax_kw) > 0L) {
      vl_q(field_name, title = y_eff_title, scale = y_scale, axis = do.call(vl_axis, y_ax_kw))
    } else {
      vl_q(field_name, title = y_eff_title, scale = y_scale)
    }
  }

  layers <- list()

  # 1. Shaded ribbons (outermost first)
  for (rb in norm_ribbons) {
    rb_df <- data.frame(t = rb$t, lo = rb$lo, hi = rb$hi, stringsAsFactors = FALSE)
    layers[[length(layers) + 1L]] <- vl_chart(rb_df) |>
      vl_mark_area(opacity = rb$opacity, clip = TRUE) |>
      vl_encode(x = x_enc, y = make_y_enc("lo"), y2 = vl_field("hi"))
  }

  # 2. Horizontal & vertical reference / split rules
  if (length(finite_hlines) > 0L) {
    hl_df <- data.frame(y_hl = finite_hlines)
    layers[[length(layers) + 1L]] <- vl_chart(hl_df) |>
      vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.75, clip = TRUE) |>
      vl_encode(y = make_y_enc("y_hl"))
  }

  v_vals_list <- list()
  if (!is.null(split_x)) v_vals_list[[length(v_vals_list) + 1L]] <- split_x
  if (length(vlines) > 0L) {
    if (is.list(vlines)) {
      for (el in vlines) v_vals_list[[length(v_vals_list) + 1L]] <- el
    } else {
      for (i in seq_along(vlines)) v_vals_list[[length(v_vals_list) + 1L]] <- vlines[i]
    }
  }
  if (length(v_vals_list) > 0L) {
    v_fmt <- if (isTRUE(is_date)) {
      vapply(v_vals_list, .jg_format_time_one, character(1L), USE.NAMES = FALSE)
    } else {
      as.numeric(unlist(v_vals_list))
    }
    vl_df <- data.frame(t = v_fmt, stringsAsFactors = FALSE)
    layers[[length(layers) + 1L]] <- vl_chart(vl_df) |>
      vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.7, clip = TRUE) |>
      vl_encode(x = x_enc)
  }

  # 3. Line(s) and optional observed overlay
  has_two_series <- !is.null(obs_y_clean) && (obs_mode %in% c("line", "both"))
  if (has_two_series) {
    series_domain <- if (!identical(obs_lbl, line_lbl)) c(obs_lbl, line_lbl) else obs_lbl
    pal <- jg_palette(color_palette)
    c_scale <- if (!is.null(pal)) {
      vl_scale(domain = series_domain, range = pal[seq_len(min(length(pal), length(series_domain)))])
    } else {
      vl_scale(domain = series_domain)
    }
    color_enc <- vl_n("series", title = "Series", sort = series_domain, scale = c_scale, legend = vl_legend(title = "Series"))

    n_obs <- length(obs_y_clean)
    comb_df <- data.frame(
      step   = seq.int(0L, length.out = n_obs + n),
      t      = c(obs_t_fmt, t_fmt),
      y      = c(obs_y_clean, mean_clean),
      series = c(rep(obs_lbl, n_obs), rep(line_lbl, n)),
      stringsAsFactors = FALSE
    )
    layers[[length(layers) + 1L]] <- vl_chart(comb_df) |>
      vl_mark_line(strokeWidth = 1.8, clip = TRUE) |>
      vl_encode(
        x     = x_enc,
        y     = make_y_enc("y"),
        color = color_enc,
        order = vl_q("step"),
        tooltip = list(
          vl_tooltip("series:N", title = "Series"),
          x_tt,
          vl_tooltip("y:Q", format = y_tt_fmt, title = y_eff_title)
        )
      )

    if (identical(obs_mode, "both")) {
      rids_eff <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length.out = n_obs)
      if (length(rids_eff) != n_obs) stop("row_ids must match obs_y length", call. = FALSE)
      ok_p <- is.finite(obs_y_clean)
      if (any(ok_p)) {
        pt_df <- if (isTRUE(selectable)) {
          data.frame(
            `_row_id` = rids_eff[ok_p],
            t         = obs_t_fmt[ok_p],
            y         = obs_y_clean[ok_p],
            series    = rep(obs_lbl, sum(ok_p)),
            check.names = FALSE,
            stringsAsFactors = FALSE
          )
        } else {
          data.frame(
            t      = obs_t_fmt[ok_p],
            y      = obs_y_clean[ok_p],
            series = rep(obs_lbl, sum(ok_p)),
            stringsAsFactors = FALSE
          )
        }
        tt_pt <- list(
          vl_tooltip("series:N", title = "Series"),
          x_tt,
          vl_tooltip("y:Q", format = y_tt_fmt, title = obs_lbl)
        )
        if (isTRUE(selectable)) {
          tt_pt <- c(list(vl_tooltip("_row_id:Q", title = "Row")), tt_pt)
          layers[[length(layers) + 1L]] <- vl_chart(pt_df) |>
            vl_mark_circle(size = 36, clip = TRUE) |>
            vl_encode(
              x       = x_enc,
              y       = make_y_enc("y"),
              color   = color_enc,
              opacity = vl_cond("jasp_select", 0.88, 0.25),
              tooltip = tt_pt
            ) |>
            vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
        } else {
          layers[[length(layers) + 1L]] <- vl_chart(pt_df) |>
            vl_mark_circle(size = 36, opacity = 0.85, clip = TRUE) |>
            vl_encode(x = x_enc, y = make_y_enc("y"), color = color_enc, tooltip = tt_pt)
        }
      }
    }

    chart <- vl_layer(layers) |>
      vl_resolve_scale(color = "shared") |>
      vl_resolve_legend(color = "shared") |>
      vl_properties(width = as.integer(width), height = as.integer(height))
    if (is.character(title) && nzchar(title)) {
      chart <- chart |> vl_properties(title = .decode_lbl(title))
    }
    return(chart)
  }

  # Single-series mean line (with lo/hi in tooltip when single ribbon aligns with t)
  has_aligned_rib <- (length(norm_ribbons) == 1L) && (length(norm_ribbons[[1L]]$lo) == n)
  line_df <- data.frame(
    step = seq.int(0L, length.out = n),
    t    = t_fmt,
    mean = mean_clean,
    stringsAsFactors = FALSE
  )
  line_tt <- list(x_tt, vl_tooltip("mean:Q", format = y_tt_fmt, title = line_lbl))
  if (has_aligned_rib) {
    line_df$lo <- norm_ribbons[[1L]]$lo
    line_df$hi <- norm_ribbons[[1L]]$hi
    line_tt <- c(line_tt, list(
      vl_tooltip("lo:Q", format = y_tt_fmt, title = "Lower"),
      vl_tooltip("hi:Q", format = y_tt_fmt, title = "Upper")
    ))
  }
  layers[[length(layers) + 1L]] <- vl_chart(line_df) |>
    vl_mark_line(strokeWidth = 1.8, clip = TRUE) |>
    vl_encode(x = x_enc, y = make_y_enc("mean"), order = vl_q("step"), tooltip = line_tt)

  # Optional observed points overlay (`obs_mode == "points"`)
  if (!is.null(obs_y_clean)) {
    n_obs <- length(obs_y_clean)
    rids_eff <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length.out = n_obs)
    if (length(rids_eff) != n_obs) stop("row_ids must match obs_y length", call. = FALSE)
    ok_p <- is.finite(obs_y_clean)
    if (any(ok_p)) {
      pt_df <- if (isTRUE(selectable)) {
        data.frame(
          `_row_id` = rids_eff[ok_p],
          t         = obs_t_fmt[ok_p],
          y         = obs_y_clean[ok_p],
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      } else {
        data.frame(t = obs_t_fmt[ok_p], y = obs_y_clean[ok_p], stringsAsFactors = FALSE)
      }
      pt_tt <- list(x_tt, vl_tooltip("y:Q", format = y_tt_fmt, title = obs_lbl))
      if (isTRUE(selectable)) {
        pt_tt <- c(list(vl_tooltip("_row_id:Q", title = "Row")), pt_tt)
        layers[[length(layers) + 1L]] <- vl_chart(pt_df) |>
          vl_mark_circle(size = 36, clip = TRUE) |>
          vl_encode(
            x       = x_enc,
            y       = make_y_enc("y"),
            opacity = vl_cond("jasp_select", 0.85, 0.25),
            tooltip = pt_tt
          ) |>
          vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
      } else {
        layers[[length(layers) + 1L]] <- vl_chart(pt_df) |>
          vl_mark_circle(size = 36, opacity = 0.82, clip = TRUE) |>
          vl_encode(x = x_enc, y = make_y_enc("y"), tooltip = pt_tt)
      }
    }
  }

  chart <- vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
  if (is.character(title) && nzchar(title)) {
    chart <- chart |> vl_properties(title = .decode_lbl(title))
  }
  chart
}

#' Build a theme-free Vega-Lite v6 Time Series Plot with optional smoother & right marginal distribution.
#' 1:1 parity with Python `jasp_graphs.timeseries.time_series_chart`.
#' @export
jg_time_series <- function(t, y,
                           row_ids = NULL,
                           is_date = FALSE,
                           time_meta = NULL,
                           y_meta = NULL,
                           x_label = "t",
                           y_label = "Value",
                           plot_type = c("both", "points", "line"),
                           distribution = c("none", "density", "histogram"),
                           smoother_xy = NULL,
                           selectable = TRUE,
                           title = "",
                           width = 620L, height = 320L) {
  plot_type <- match.arg(plot_type)
  distribution <- match.arg(distribution)

  n <- length(t)
  y_clean <- .jg_clean_num_vec(y)
  if (n == 0L || length(y_clean) != n) {
    stop("t and y must be non-empty and equal length", call. = FALSE)
  }
  rids_eff <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length.out = n)
  if (length(rids_eff) != n) stop("row_ids must match t and y length", call. = FALSE)

  t_fmt <- .jg_format_time_vec(t, is_date)
  ok_y <- is.finite(y_clean)
  if (!any(ok_y)) stop("jg_time_series requires at least one finite observation", call. = FALSE)

  y_fin <- y_clean[ok_y]
  y_lo <- min(y_fin)
  y_hi <- max(y_fin)
  y_pad <- if (y_hi > y_lo) 0.05 * (y_hi - y_lo) else 1.0
  y_scale <- vl_scale(domain = c(y_lo - y_pad, y_hi + y_pad), zero = FALSE)

  x_pair <- jg_time_axis_encoding("t", x_label, is_date = is_date, time_meta = time_meta)
  x_enc <- x_pair$x
  x_tt  <- x_pair$tooltip

  y_sem <- .jg_ts_semantic_axis(y_meta, y_label)
  y_ax_kw <- y_sem$axis_kw
  y_eff_title <- y_sem$title
  y_tt_fmt <- .jg_ts_tooltip_fmt(y_meta, default = ".3f")

  make_y_enc <- function(field_name) {
    if (length(y_ax_kw) > 0L) {
      vl_q(field_name, title = y_eff_title, scale = y_scale, axis = do.call(vl_axis, y_ax_kw))
    } else {
      vl_q(field_name, title = y_eff_title, scale = y_scale)
    }
  }
  y_enc <- make_y_enc("y")

  line_df <- data.frame(
    step = seq.int(0L, length.out = n),
    t    = t_fmt,
    y    = y_clean,
    stringsAsFactors = FALSE
  )
  pt_df <- if (isTRUE(selectable)) {
    data.frame(
      `_row_id` = rids_eff[ok_y],
      step      = seq.int(0L, length.out = n)[ok_y],
      t         = t_fmt[ok_y],
      y         = y_clean[ok_y],
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      step = seq.int(0L, length.out = n)[ok_y],
      t    = t_fmt[ok_y],
      y    = y_clean[ok_y],
      stringsAsFactors = FALSE
    )
  }

  main_layers <- list()
  sm_line_layer <- NULL
  if (!is.null(smoother_xy) && is.list(smoother_xy) && length(smoother_xy) >= 2L) {
    sm_x <- .jg_format_time_vec(smoother_xy[[1L]], is_date)
    sm_y <- .jg_clean_num_vec(smoother_xy[[2L]])
    if (length(smoother_xy) >= 4L) {
      sm_lo <- .jg_clean_num_vec(smoother_xy[[3L]])
      sm_hi <- .jg_clean_num_vec(smoother_xy[[4L]])
      sm_df <- data.frame(t = sm_x, y = sm_y, lo = sm_lo, hi = sm_hi, stringsAsFactors = FALSE)
      main_layers[[length(main_layers) + 1L]] <- vl_chart(sm_df) |>
        vl_mark_area(opacity = 0.2, clip = TRUE) |>
        vl_encode(x = x_enc, y = make_y_enc("lo"), y2 = vl_field("hi"))
    } else {
      sm_df <- data.frame(t = sm_x, y = sm_y, stringsAsFactors = FALSE)
    }
    sm_line_layer <- vl_chart(sm_df) |>
      vl_mark_line(strokeWidth = 2.0, strokeDash = c(5, 3), clip = TRUE) |>
      vl_encode(x = x_enc, y = y_enc)
  }

  if (plot_type %in% c("line", "both")) {
    main_layers[[length(main_layers) + 1L]] <- vl_chart(line_df) |>
      vl_mark_line(strokeWidth = 1.8, clip = TRUE) |>
      vl_encode(x = x_enc, y = y_enc, order = vl_q("step"))
  }
  if (plot_type %in% c("points", "both")) {
    tt <- list(x_tt, vl_tooltip("y:Q", format = y_tt_fmt, title = y_eff_title))
    if (isTRUE(selectable)) {
      tt <- c(list(vl_tooltip("_row_id:Q", title = "Row")), tt)
      main_layers[[length(main_layers) + 1L]] <- vl_chart(pt_df) |>
        vl_mark_circle(size = 42, clip = TRUE) |>
        vl_encode(
          x       = x_enc,
          y       = y_enc,
          opacity = vl_cond("jasp_select", 0.90, 0.25),
          tooltip = tt
        ) |>
        vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
    } else {
      main_layers[[length(main_layers) + 1L]] <- vl_chart(pt_df) |>
        vl_mark_circle(size = 42, opacity = 0.85, clip = TRUE) |>
        vl_encode(x = x_enc, y = y_enc, tooltip = tt)
    }
  }
  if (!is.null(sm_line_layer)) {
    main_layers[[length(main_layers) + 1L]] <- sm_line_layer
  }

  main_w <- if (!identical(distribution, "none")) as.integer(width) - 110L else as.integer(width)
  main_chart <- if (length(main_layers) > 1L) {
    vl_layer(main_layers) |> vl_properties(width = main_w, height = as.integer(height))
  } else {
    main_layers[[1L]] |> vl_properties(width = main_w, height = as.integer(height))
  }

  if (identical(distribution, "none") || length(y_fin) < 2L) {
    if (is.character(title) && nzchar(title)) {
      main_chart <- main_chart |> vl_properties(title = .decode_lbl(title))
    }
    return(main_chart)
  }

  right_w <- 96L
  no_ax <- vl_axis(labels = FALSE, ticks = FALSE, grid = FALSE)
  if (identical(distribution, "density") && (max(y_fin) - min(y_fin)) > 0.0) {
    kd <- jg_fft_kde(y_fin, n_grid = 128L)
    dens_df <- data.frame(y = kd$x, d = kd$y)
    area <- vl_chart(dens_df) |>
      vl_mark_area(orient = "horizontal", opacity = 0.35, clip = TRUE) |>
      vl_encode(
        x = vl_q("d", title = NULL, axis = no_ax),
        y = vl_q("y", title = NULL, axis = no_ax, scale = y_scale)
      )
    outline <- vl_chart(dens_df) |>
      vl_mark_line(strokeWidth = 1.5, clip = TRUE) |>
      vl_encode(
        x     = vl_q("d", title = NULL, axis = no_ax),
        y     = vl_q("y", title = NULL, axis = no_ax, scale = y_scale),
        order = vl_q("y")
      )
    right_panel <- vl_layer(area, outline) |> vl_properties(width = right_w, height = as.integer(height))
  } else {
    edges <- jg_histogram_bin_edges(y_fin, bin_width_type = "sturges")$edges
    h <- graphics::hist(y_fin, breaks = edges, plot = FALSE)
    hist_df <- data.frame(
      b0    = as.numeric(edges[-length(edges)]),
      b1    = as.numeric(edges[-1L]),
      count = as.integer(h$counts)
    )
    right_panel <- vl_chart(hist_df) |>
      vl_mark_bar(opacity = 0.65, clip = TRUE) |>
      vl_encode(
        x  = vl_q("count", title = NULL, axis = no_ax),
        y  = vl_q("b0", bin = list(binned = TRUE), title = NULL, axis = no_ax, scale = y_scale),
        y2 = vl_field("b1")
      ) |>
      vl_properties(width = right_w, height = as.integer(height))
  }

  combined <- vl_hconcat(main_chart, right_panel, spacing = 6L) |> vl_resolve_scale(y = "shared")
  if (is.character(title) && nzchar(title)) {
    combined <- combined |> vl_properties(title = .decode_lbl(title))
  }
  combined
}

#' Build a theme-free Vega-Lite v6 ACF / PACF correlogram with shaded & dashed ±CI bands.
#' 1:1 parity with Python `jasp_graphs.timeseries.acf_pacf_chart`.
#' @export
jg_acf_pacf <- function(lags, values,
                        ci_upper = NULL, ci_lower = NULL,
                        title = "",
                        y_title = "ACF",
                        x_title = "Lag",
                        ci_lags = NULL,
                        show_ci = TRUE,
                        style = c("stem", "bar"),
                        ci_color = "#0072B2",
                        width = 480L, height = 320L) {
  style <- match.arg(style)
  lag_arr <- as.numeric(lags)
  val_arr <- as.numeric(values)
  if (length(lag_arr) == 0L || length(lag_arr) != length(val_arr)) {
    stop("lags and values must be non-empty and equal length", call. = FALSE)
  }
  ok <- is.finite(lag_arr) & is.finite(val_arr)
  lag_arr <- lag_arr[ok]
  val_arr <- val_arr[ok]
  if (length(lag_arr) == 0L) stop("jg_acf_pacf requires at least one finite (lag, value) pair", call. = FALSE)

  x_lbl <- .decode_lbl(x_title)
  y_lbl <- .decode_lbl(y_title)

  band_lags <- numeric(0)
  band_upper <- numeric(0)
  band_lower <- numeric(0)
  if (isTRUE(show_ci) && !is.null(ci_upper)) {
    b_lags_arr <- if (!is.null(ci_lags)) as.numeric(ci_lags) else lag_arr
    up_raw <- as.numeric(ci_upper)
    up_arr <- if (length(up_raw) == 1L) rep(up_raw, length(b_lags_arr)) else up_raw
    if (length(up_arr) != length(b_lags_arr)) {
      stop("ci_upper length must match ci_lags (or lags) length", call. = FALSE)
    }
    lo_arr <- if (is.null(ci_lower)) {
      -up_arr
    } else {
      lo_raw <- as.numeric(ci_lower)
      if (length(lo_raw) == 1L) rep(lo_raw, length(b_lags_arr)) else lo_raw
    }
    if (length(lo_arr) != length(b_lags_arr)) {
      stop("ci_lower length must match ci_lags (or lags) length", call. = FALSE)
    }
    b_ok <- is.finite(b_lags_arr) & is.finite(up_arr) & is.finite(lo_arr)
    band_lags  <- b_lags_arr[b_ok]
    band_upper <- up_arr[b_ok]
    band_lower <- lo_arr[b_ok]
  }

  stem_df <- data.frame(
    lag  = as.integer(round(lag_arr)),
    val  = val_arr,
    zero = rep(0.0, length(lag_arr))
  )

  x_min <- min(lag_arr) - 0.4
  x_max <- max(lag_arr) + 0.4
  all_y <- c(val_arr, band_upper, band_lower, 0.0)
  y_lo <- min(-0.1, min(all_y) - 0.05)
  y_hi <- max(0.1, max(all_y) + 0.05)

  int_ticks <- as.integer(round(lag_arr))
  if (length(int_ticks) > 15L) {
    step <- max(1L, as.integer(ceiling(length(int_ticks) / 10.0)))
    int_ticks <- int_ticks[seq.int(1L, length(int_ticks), by = step)]
  }

  x_axis  <- vl_axis(values = int_ticks, format = "d", title = x_lbl)
  x_scale <- vl_scale(domain = c(x_min, x_max), zero = FALSE)
  y_scale <- vl_scale(domain = c(y_lo, y_hi), zero = FALSE)
  x_enc   <- vl_q("lag", axis = x_axis, scale = x_scale, title = x_lbl)

  layers <- list()
  if (isTRUE(show_ci) && length(band_lags) > 0L) {
    b_df <- if (length(band_lags) == 1L) {
      data.frame(
        lag   = c(band_lags[1L] - 0.35, band_lags[1L] + 0.35),
        lower = c(band_lower[1L], band_lower[1L]),
        upper = c(band_upper[1L], band_upper[1L])
      )
    } else {
      data.frame(lag = band_lags, lower = band_lower, upper = band_upper)
    }
    layers[[length(layers) + 1L]] <- vl_chart(b_df) |>
      vl_mark_area(opacity = 0.14, color = ci_color, clip = TRUE) |>
      vl_encode(x = x_enc, y = vl_q("lower", scale = y_scale, title = y_lbl), y2 = vl_field("upper"))
    layers[[length(layers) + 1L]] <- vl_chart(b_df) |>
      vl_mark_line(strokeDash = c(4, 3), strokeWidth = 1.2, opacity = 0.8, color = ci_color, clip = TRUE) |>
      vl_encode(x = x_enc, y = vl_q("upper", scale = y_scale, title = y_lbl))
    layers[[length(layers) + 1L]] <- vl_chart(b_df) |>
      vl_mark_line(strokeDash = c(4, 3), strokeWidth = 1.2, opacity = 0.8, color = ci_color, clip = TRUE) |>
      vl_encode(x = x_enc, y = vl_q("lower", scale = y_scale, title = y_lbl))
  }

  # Zero reference line
  layers[[length(layers) + 1L]] <- vl_chart(data.frame(y0 = 0.0)) |>
    vl_mark_rule(opacity = 0.5, strokeWidth = 1.0, clip = TRUE) |>
    vl_encode(y = vl_q("y0", scale = y_scale, title = y_lbl))

  tt <- list(
    vl_tooltip("lag:Q", format = "d", title = x_lbl),
    vl_tooltip("val:Q", format = ".4f", title = y_lbl)
  )
  if (identical(style, "bar")) {
    layers[[length(layers) + 1L]] <- vl_chart(stem_df) |>
      vl_mark_bar(size = 10, opacity = 0.85, clip = TRUE) |>
      vl_encode(x = x_enc, y = vl_q("val", scale = y_scale, title = y_lbl), tooltip = tt)
  } else {
    layers[[length(layers) + 1L]] <- vl_chart(stem_df) |>
      vl_mark_rule(strokeWidth = 2.0, clip = TRUE) |>
      vl_encode(x = x_enc, y = vl_q("zero", scale = y_scale, title = y_lbl), y2 = vl_field("val"), tooltip = tt)
    layers[[length(layers) + 1L]] <- vl_chart(stem_df) |>
      vl_mark_circle(size = 36, clip = TRUE) |>
      vl_encode(x = x_enc, y = vl_q("val", scale = y_scale, title = y_lbl), tooltip = tt)
  }

  chart <- vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
  if (is.character(title) && nzchar(title)) {
    chart <- chart |> vl_properties(title = .decode_lbl(title))
  }
  chart
}

#' Build a theme-free Vega-Lite v6 Lag Plot (`y_t` vs `y_{t - lag}`) with optional smoother & CI band.
#' 1:1 parity with Python `jasp_graphs.timeseries.lag_plot_chart`.
#' @export
jg_lag_plot <- function(x_lag, y_curr,
                        lag = 1L,
                        x_title = "",
                        y_title = "",
                        smoother_xy = NULL,
                        row_ids = NULL,
                        selectable = TRUE,
                        y_meta = NULL,
                        title = "",
                        width = 440L, height = 380L) {
  x_arr <- as.numeric(x_lag)
  y_arr <- as.numeric(y_curr)
  if (length(x_arr) != length(y_arr) || length(x_arr) == 0L) {
    stop("x_lag and y_curr must be non-empty and equal length", call. = FALSE)
  }
  rids <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length.out = length(x_arr))
  if (length(rids) != length(x_arr)) stop("row_ids must match x_lag length", call. = FALSE)

  ok <- is.finite(x_arr) & is.finite(y_arr)
  xc <- x_arr[ok]
  yc <- y_arr[ok]
  rids_c <- rids[ok]
  if (length(xc) < 1L) stop("jg_lag_plot requires at least one finite (x_lag, y_curr) pair", call. = FALSE)

  has_xt <- is.character(x_title) && nzchar(x_title)
  has_yt <- is.character(y_title) && nzchar(y_title)
  lag_i <- as.integer(lag)[1L]
  if (has_xt && has_yt) {
    sy <- .jg_ts_semantic_axis(y_meta, y_title)
    sx <- .jg_ts_semantic_axis(y_meta, x_title)
    ax_kw <- sy$axis_kw
    eff_y <- sy$title
    eff_x <- sx$title
  } else if (has_yt) {
    sy <- .jg_ts_semantic_axis(y_meta, y_title)
    ax_kw <- sy$axis_kw
    eff_x <- sprintf("%s (t - %d)", sy$title, lag_i)
    eff_y <- sprintf("%s (t)", sy$title)
  } else if (has_xt) {
    sx <- .jg_ts_semantic_axis(y_meta, x_title)
    ax_kw <- sx$axis_kw
    eff_x <- sx$title
    eff_y <- "y (t)"
  } else {
    sy <- .jg_ts_semantic_axis(y_meta, "y")
    ax_kw <- sy$axis_kw
    eff_x <- sprintf("y (t - %d)", lag_i)
    eff_y <- "y (t)"
  }

  tt_fmt <- .jg_ts_tooltip_fmt(y_meta, default = ".3f")
  lo <- min(min(xc), min(yc))
  hi <- max(max(xc), max(yc))
  pad <- if (hi > lo) 0.05 * (hi - lo) else 1.0
  dom <- c(lo - pad, hi + pad)
  x_scale <- vl_scale(domain = dom, zero = FALSE)
  y_scale <- vl_scale(domain = dom, zero = FALSE)

  x_enc <- if (length(ax_kw) > 0L) {
    vl_q("x", title = eff_x, scale = x_scale, axis = do.call(vl_axis, ax_kw))
  } else {
    vl_q("x", title = eff_x, scale = x_scale)
  }
  y_enc <- if (length(ax_kw) > 0L) {
    vl_q("y", title = eff_y, scale = y_scale, axis = do.call(vl_axis, ax_kw))
  } else {
    vl_q("y", title = eff_y, scale = y_scale)
  }

  df <- if (isTRUE(selectable)) {
    data.frame(`_row_id` = rids_c, x = xc, y = yc, check.names = FALSE)
  } else {
    data.frame(x = xc, y = yc)
  }
  tt <- list(
    vl_tooltip("x:Q", format = tt_fmt, title = eff_x),
    vl_tooltip("y:Q", format = tt_fmt, title = eff_y)
  )
  if (isTRUE(selectable)) {
    tt <- c(list(vl_tooltip("_row_id:Q", title = "Row")), tt)
    pts <- vl_chart(df) |>
      vl_mark_circle(size = 48, clip = TRUE) |>
      vl_encode(
        x       = x_enc,
        y       = y_enc,
        opacity = vl_cond("jasp_select", 0.85, 0.25),
        tooltip = tt
      ) |>
      vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
  } else {
    pts <- vl_chart(df) |>
      vl_mark_circle(size = 48, opacity = 0.82, clip = TRUE) |>
      vl_encode(x = x_enc, y = y_enc, tooltip = tt)
  }

  layers <- list(pts)
  if (!is.null(smoother_xy) && is.list(smoother_xy) && length(smoother_xy) >= 2L) {
    sm_x <- as.numeric(smoother_xy[[1L]])
    sm_y <- as.numeric(smoother_xy[[2L]])
    if (length(smoother_xy) >= 4L) {
      sm_lo <- as.numeric(smoother_xy[[3L]])
      sm_hi <- as.numeric(smoother_xy[[4L]])
      ok_sm <- is.finite(sm_x) & is.finite(sm_y) & is.finite(sm_lo) & is.finite(sm_hi)
      if (sum(ok_sm) >= 2L) {
        fit_df <- data.frame(x = sm_x[ok_sm], y = sm_y[ok_sm], lo = sm_lo[ok_sm], hi = sm_hi[ok_sm])
        y_lo_enc <- if (length(ax_kw) > 0L) {
          vl_q("lo", title = eff_y, scale = y_scale, axis = do.call(vl_axis, ax_kw))
        } else {
          vl_q("lo", title = eff_y, scale = y_scale)
        }
        ci_layer <- vl_chart(fit_df) |>
          vl_mark_area(opacity = 0.2, clip = TRUE) |>
          vl_encode(x = x_enc, y = y_lo_enc, y2 = vl_field("hi"))
        line_layer <- vl_chart(fit_df) |>
          vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
          vl_encode(x = x_enc, y = y_enc)
        layers <- c(list(ci_layer), layers, list(line_layer))
      }
    } else {
      ok_sm <- is.finite(sm_x) & is.finite(sm_y)
      if (sum(ok_sm) >= 2L) {
        fit_df <- data.frame(x = sm_x[ok_sm], y = sm_y[ok_sm])
        layers[[length(layers) + 1L]] <- vl_chart(fit_df) |>
          vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
          vl_encode(x = x_enc, y = y_enc)
      }
    }
  }

  chart <- if (length(layers) > 1L) {
    vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
  } else {
    layers[[1L]] |> vl_properties(width = as.integer(width), height = as.integer(height))
  }
  if (is.character(title) && nzchar(title)) {
    chart <- chart |> vl_properties(title = .decode_lbl(title))
  }
  chart
}
