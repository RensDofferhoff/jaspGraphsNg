# Specialized canonical theme-free Vega-Lite v6 chart builders (`jaspGraphsNg`):
#   jg_step_curve, jg_control_chart, jg_residual_diagnostics, jg_pp_plot,
#   jg_probability_paper, jg_contour_plot, jg_node_edge_graph, jg_curve_with_bands.

.jg_with_null_device <- function(expr) {
  opened <- FALSE
  if (grDevices::dev.cur() == 1L) {
    grDevices::pdf(NULL)
    opened <- TRUE
  }
  on.exit(
    if (opened && grDevices::dev.cur() > 1L) try(grDevices::dev.off(), silent = TRUE),
    add = TRUE
  )
  force(expr)
}

.jg_extract_col_or_scalar <- function(df, spec, n) {
  if (is.null(spec)) return(NULL)
  if (is.character(spec) && length(spec) == 1L && nzchar(spec) && (spec %in% names(df))) {
    return(as.numeric(df[[spec]]))
  }
  if (is.numeric(spec) && length(spec) == 1L) {
    return(rep(as.numeric(spec), n))
  }
  if (is.numeric(spec) && length(spec) == n) {
    return(as.numeric(spec))
  }
  NULL
}

.jg_resolve_axis_scale <- function(sc, default_zero = FALSE) {
  if (is.null(sc)) return(vl_scale(zero = default_zero))
  if (is.list(sc)) {
    if (identical(tolower(as.character(sc$type %||% "")[1L]), "log")) {
      sc$zero <- NULL
    }
    return(sc)
  }
  if (is.character(sc) && length(sc) == 1L && nzchar(trimws(sc))) {
    stype <- tolower(trimws(sc))
    if (identical(stype, "log")) return(vl_scale(type = "log"))
    return(vl_scale(type = stype, zero = default_zero))
  }
  vl_scale(zero = default_zero)
}

.jg_build_tick_axis <- function(ticks, title) {
  if (is.null(ticks)) return(vl_axis(title = title))
  vals <- NULL
  lbls <- NULL
  if (is.data.frame(ticks)) {
    vcol <- intersect(c("values", "value", "pos", "x", "y"), names(ticks))[1L]
    lcol <- intersect(c("labels", "label", "text"), names(ticks))[1L]
    if (!is.na(vcol)) vals <- as.numeric(ticks[[vcol]])
    if (!is.na(lcol)) lbls <- vapply(as.character(ticks[[lcol]]), .decode_lbl, character(1L), USE.NAMES = FALSE)
  } else if (is.list(ticks)) {
    vals <- as.numeric(ticks$values %||% ticks$value %||% ticks[[1L]])
    if (!is.null(ticks$labels %||% ticks$label)) {
      lbls <- vapply(as.character(ticks$labels %||% ticks$label), .decode_lbl, character(1L), USE.NAMES = FALSE)
    } else if (length(ticks) >= 2L && is.character(ticks[[2L]])) {
      lbls <- vapply(as.character(ticks[[2L]]), .decode_lbl, character(1L), USE.NAMES = FALSE)
    }
  } else if (is.numeric(ticks)) {
    vals <- as.numeric(ticks)
    if (!is.null(names(ticks)) && any(nzchar(names(ticks)))) {
      lbls <- vapply(names(ticks), .decode_lbl, character(1L), USE.NAMES = FALSE)
    }
  }
  if (is.null(vals) || length(vals) == 0L) return(vl_axis(title = title))
  ok <- is.finite(vals)
  vals <- vals[ok]
  if (!is.null(lbls)) lbls <- lbls[ok]
  if (length(vals) == 0L) return(vl_axis(title = title))

  vals_r <- signif(vals, 8L)
  if (is.null(lbls) || length(lbls) != length(vals_r)) {
    return(vl_axis(title = title, values = vals_r))
  }
  gaps <- diff(sort(unique(vals_r)))
  tol <- if (length(gaps) > 0L) max(1e-7, min(gaps) * 1e-3) else 1e-5
  expr <- "''"
  for (i in rev(seq_along(vals_r))) {
    q <- as.character(jsonlite::toJSON(lbls[i], auto_unbox = TRUE))
    v_str <- formatC(vals_r[i], digits = 8L, format = "g")
    t_str <- formatC(tol, digits = 4L, format = "g")
    expr <- sprintf("(abs(datum.value - (%s)) < %s ? %s : %s)", v_str, t_str, q, expr)
  }
  vl_axis(title = title, values = vals_r, labelExpr = expr)
}

# ── 1. Step Curve (Kaplan-Meier, Nelson-Aalen, MCF, ECDF) ────────────────────

#' Build a theme-free Vega-Lite v6 step curve chart with optional CI step ribbons,
#' censoring marks, reference drop lines, and stacked number-at-risk table.
#' @export
jg_step_curve <- function(df,
                          x = "time",
                          y = "estimate",
                          group = NULL,
                          ci_lower = NULL,
                          ci_upper = NULL,
                          censor_df = NULL,
                          risk_df = NULL,
                          reference_lines = NULL,
                          interpolate = "step-after",
                          x_label = "Time",
                          y_label = "Survival Probability",
                          group_label = "Group",
                          group_order = NULL,
                          y_domain = NULL,
                          width = 480L, height = 320L) {
  if (!is.data.frame(df) || nrow(df) == 0L) {
    stop("jg_step_curve requires a non-empty data.frame.", call. = FALSE)
  }
  if (!all(c(x, y) %in% names(df))) {
    stop(sprintf("jg_step_curve: columns '%s' and '%s' must exist in df.", x, y), call. = FALSE)
  }

  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)
  group_label <- .decode_lbl(group_label)

  xv <- as.numeric(df[[x]])
  yv <- as.numeric(df[[y]])
  has_grp <- !is.null(group) && is.character(group) && nzchar(group[1L]) && (group[1L] %in% names(df))

  if (has_grp) {
    g_raw <- df[[group[1L]]]
    if (is.null(group_order) && is.factor(g_raw)) {
      group_order <- levels(g_raw)
    }
    gv <- vapply(as.character(g_raw), .decode_lbl, character(1L), USE.NAMES = FALSE)
    g_ord_dec <- if (!is.null(group_order)) {
      vapply(as.character(group_order), .decode_lbl, character(1L), USE.NAMES = FALSE)
    } else {
      NULL
    }
    ok <- is.finite(xv) & is.finite(yv) & !is.na(g_raw)
  } else {
    gv <- NULL
    g_ord_dec <- NULL
    ok <- is.finite(xv) & is.finite(yv)
  }
  if (!any(ok)) stop("jg_step_curve requires at least one finite (x, y) observation.", call. = FALSE)

  plot_df <- data.frame(
    x          = xv[ok],
    y          = yv[ok],
    step_order = seq_len(sum(ok)),
    stringsAsFactors = FALSE
  )
  grp_levels <- NULL
  c_enc <- NULL
  if (has_grp) {
    plot_df$group <- gv[ok]
    grp_levels <- .order_groups(plot_df$group, g_ord_dec)
    c_enc <- vl_n("group", title = group_label, sort = grp_levels, legend = vl_legend(title = group_label))
  }

  has_ci <- !is.null(ci_lower) && !is.null(ci_upper) &&
    (ci_lower %in% names(df)) && (ci_upper %in% names(df))
  ci_df <- NULL
  if (has_ci) {
    lo_v <- as.numeric(df[[ci_lower]])[ok]
    hi_v <- as.numeric(df[[ci_upper]])[ok]
    cok <- is.finite(lo_v) & is.finite(hi_v)
    if (any(cok)) {
      ci_df <- data.frame(
        x      = plot_df$x[cok],
        ci_lo  = lo_v[cok],
        ci_hi  = hi_v[cok],
        stringsAsFactors = FALSE
      )
      if (has_grp) ci_df$group <- plot_df$group[cok]
      plot_df$ci_lo <- lo_v
      plot_df$ci_hi <- hi_v
    }
  }

  # Normalize censor_df
  cen_df <- NULL
  if (!is.null(censor_df) && is.data.frame(censor_df) && nrow(censor_df) > 0L) {
    cx_col <- intersect(c(x, "x", "time"), names(censor_df))[1L]
    cy_col <- intersect(c(y, "y", "estimate"), names(censor_df))[1L]
    if (!is.na(cx_col) && !is.na(cy_col)) {
      cx <- as.numeric(censor_df[[cx_col]])
      cy <- as.numeric(censor_df[[cy_col]])
      cok <- is.finite(cx) & is.finite(cy)
      if (any(cok)) {
        cen_df <- data.frame(x = cx[cok], y = cy[cok], stringsAsFactors = FALSE)
        if (has_grp) {
          cg_col <- intersect(c(group[1L], "group"), names(censor_df))[1L]
          if (!is.na(cg_col)) {
            cen_df$group <- vapply(as.character(censor_df[[cg_col]][cok]), .decode_lbl, character(1L), USE.NAMES = FALSE)
          }
        }
      }
    }
  }

  # Normalize risk_df
  rk_df <- NULL
  if (!is.null(risk_df) && is.data.frame(risk_df) && nrow(risk_df) > 0L) {
    rx_col <- intersect(c(x, "x", "time"), names(risk_df))[1L]
    rn_col <- intersect(c("n_risk", "at_risk", "risk", "n", "count", "label"), names(risk_df))[1L]
    if (!is.na(rx_col) && !is.na(rn_col)) {
      rx <- as.numeric(risk_df[[rx_col]])
      rl <- as.character(risk_df[[rn_col]])
      rg_col <- if (has_grp) intersect(c(group[1L], "group"), names(risk_df))[1L] else NA_character_
      rok <- is.finite(rx) & !is.na(rl)
      if (has_grp && !is.na(rg_col)) {
        rok <- rok & !is.na(risk_df[[rg_col]])
      }
      if (any(rok)) {
        rk_df <- data.frame(x = rx[rok], label = rl[rok], stringsAsFactors = FALSE)
        if (has_grp) {
          rk_df$group <- if (!is.na(rg_col)) {
            vapply(as.character(risk_df[[rg_col]][rok]), .decode_lbl, character(1L), USE.NAMES = FALSE)
          } else {
            rep("All", sum(rok))
          }
        } else {
          rk_df$group <- rep("At Risk", sum(rok))
        }
      }
    }
  }
  has_risk <- !is.null(rk_df) && nrow(rk_df) > 0L

  all_x <- c(plot_df$x, if (!is.null(cen_df)) cen_df$x, if (has_risk) rk_df$x)
  x_min <- min(all_x)
  x_max <- max(all_x)
  x_pad <- if (x_max > x_min) 0.03 * (x_max - x_min) else 0.5
  x_scale <- if (has_risk) {
    vl_scale(domain = c(x_min - x_pad, x_max + x_pad), zero = FALSE)
  } else {
    vl_scale(zero = FALSE)
  }

  y_scale <- if (!is.null(y_domain) && length(y_domain) == 2L) {
    vl_scale(domain = as.numeric(y_domain), zero = FALSE)
  } else {
    vl_scale(zero = FALSE)
  }

  x_enc <- vl_q("x", title = x_label, scale = x_scale)
  y_enc <- vl_q("y", title = y_label, scale = y_scale)

  layers <- list()

  # 1. CI step ribbons
  if (!is.null(ci_df) && nrow(ci_df) > 0L) {
    rib_enc <- list(
      x  = x_enc,
      y  = vl_q("ci_lo", title = y_label, scale = y_scale),
      y2 = vl_field("ci_hi")
    )
    if (has_grp) rib_enc$color <- c_enc
    layers[[length(layers) + 1L]] <- do.call(
      vl_encode,
      c(list(vl_chart(ci_df) |> vl_mark_area(interpolate = interpolate, opacity = 0.20, clip = TRUE)), rib_enc)
    )
  }

  # 2. Optional reference / median drop lines
  if (!is.null(reference_lines)) {
    min_y_ref <- if (!is.null(y_domain) && length(y_domain) == 2L) as.numeric(y_domain)[1L] else min(0.0, min(plot_df$y))
    if (is.data.frame(reference_lines) && nrow(reference_lines) > 0L) {
      rnms <- names(reference_lines)
      if (all(c("x", "x2", "y", "y2") %in% rnms)) {
        layers[[length(layers) + 1L]] <- vl_chart(reference_lines) |>
          vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
          vl_encode(x = vl_q("x", scale = x_scale), x2 = vl_field("x2"),
                    y = vl_q("y", scale = y_scale), y2 = vl_field("y2"))
      } else if (all(c("x", "y") %in% rnms)) {
        # Median drop lines: horizontal from x_min to x at y, and vertical from y down to min_y_ref at x
        rx_v <- as.numeric(reference_lines$x)
        ry_v <- as.numeric(reference_lines$y)
        rok <- is.finite(rx_v) & is.finite(ry_v)
        if (any(rok)) {
          seg_df <- data.frame(
            x  = c(rep(x_min, sum(rok)), rx_v[rok]),
            x2 = c(rx_v[rok], rx_v[rok]),
            y  = c(ry_v[rok], ry_v[rok]),
            y2 = c(ry_v[rok], rep(min_y_ref, sum(rok)))
          )
          layers[[length(layers) + 1L]] <- vl_chart(seg_df) |>
            vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
            vl_encode(x = vl_q("x", scale = x_scale), x2 = vl_field("x2"),
                      y = vl_q("y", scale = y_scale), y2 = vl_field("y2"))
        }
      } else if ("y" %in% rnms) {
        ry_v <- as.numeric(reference_lines$y)
        ry_v <- ry_v[is.finite(ry_v)]
        if (length(ry_v) > 0L) {
          layers[[length(layers) + 1L]] <- vl_chart(data.frame(y = ry_v)) |>
            vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
            vl_encode(y = vl_q("y", scale = y_scale))
        }
      } else if ("x" %in% rnms) {
        rx_v <- as.numeric(reference_lines$x)
        rx_v <- rx_v[is.finite(rx_v)]
        if (length(rx_v) > 0L) {
          layers[[length(layers) + 1L]] <- vl_chart(data.frame(x = rx_v)) |>
            vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
            vl_encode(x = vl_q("x", scale = x_scale))
        }
      }
    } else if (is.list(reference_lines) && length(reference_lines) > 0L) {
      rnms <- names(reference_lines)
      if (!is.null(rnms) && any(rnms %in% c("h", "v", "y", "x"))) {
        hv <- as.numeric(c(reference_lines$h, reference_lines$y))
        hv <- hv[is.finite(hv)]
        if (length(hv) > 0L) {
          layers[[length(layers) + 1L]] <- vl_chart(data.frame(y = hv)) |>
            vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
            vl_encode(y = vl_q("y", scale = y_scale))
        }
        vv <- as.numeric(c(reference_lines$v, reference_lines$x))
        vv <- vv[is.finite(vv)]
        if (length(vv) > 0L) {
          layers[[length(layers) + 1L]] <- vl_chart(data.frame(x = vv)) |>
            vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
            vl_encode(x = vl_q("x", scale = x_scale))
        }
      } else {
        for (el in reference_lines) {
          if (!is.list(el)) next
          if (!is.null(el$x) && !is.null(el$x2) && !is.null(el$y) && !is.null(el$y2)) {
            seg <- data.frame(x = as.numeric(el$x), x2 = as.numeric(el$x2),
                              y = as.numeric(el$y), y2 = as.numeric(el$y2))
            layers[[length(layers) + 1L]] <- vl_chart(seg) |>
              vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
              vl_encode(x = vl_q("x", scale = x_scale), x2 = vl_field("x2"),
                        y = vl_q("y", scale = y_scale), y2 = vl_field("y2"))
          } else if (!is.null(el$y)) {
            layers[[length(layers) + 1L]] <- vl_chart(data.frame(y = as.numeric(el$y))) |>
              vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
              vl_encode(y = vl_q("y", scale = y_scale))
          } else if (!is.null(el$x)) {
            layers[[length(layers) + 1L]] <- vl_chart(data.frame(x = as.numeric(el$x))) |>
              vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
              vl_encode(x = vl_q("x", scale = x_scale))
          }
        }
      }
    }
  }

  # 3. Step curve line
  tt <- list(
    vl_tooltip("x:Q", format = ".3f", title = x_label),
    vl_tooltip("y:Q", format = ".4f", title = y_label)
  )
  if (!is.null(ci_df)) {
    tt <- c(tt, list(
      vl_tooltip("ci_lo:Q", format = ".4f", title = "Lower CI"),
      vl_tooltip("ci_hi:Q", format = ".4f", title = "Upper CI")
    ))
  }
  if (has_grp) tt <- c(list(vl_tooltip("group:N", title = group_label)), tt)

  line_enc <- list(x = x_enc, y = y_enc, order = vl_q("step_order"), tooltip = tt)
  if (has_grp) line_enc$color <- c_enc
  layers[[length(layers) + 1L]] <- do.call(
    vl_encode,
    c(list(vl_chart(plot_df) |> vl_mark_line(interpolate = interpolate, strokeWidth = 2.0, clip = TRUE)), line_enc)
  )

  # 4. Censoring marks
  if (!is.null(cen_df) && nrow(cen_df) > 0L) {
    cen_tt <- list(
      vl_tooltip("x:Q", format = ".3f", title = paste(x_label, "(Censored)")),
      vl_tooltip("y:Q", format = ".4f", title = y_label)
    )
    cen_enc <- list(x = x_enc, y = y_enc, tooltip = cen_tt)
    if (has_grp && ("group" %in% names(cen_df))) {
      cen_enc$color <- c_enc
      cen_enc$tooltip <- c(list(vl_tooltip("group:N", title = group_label)), cen_tt)
    }
    layers[[length(layers) + 1L]] <- do.call(
      vl_encode,
      c(list(vl_chart(cen_df) |> vl_mark_point(shape = "cross", size = 55, strokeWidth = 1.6, clip = TRUE)), cen_enc)
    )
  }

  main_chart <- if (length(layers) == 1L) layers[[1L]] else vl_layer(layers)
  if (has_grp && length(layers) > 1L) {
    main_chart <- main_chart |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
  }
  main_chart <- main_chart |> vl_properties(width = as.integer(width), height = as.integer(height))

  if (!has_risk) return(main_chart)

  # 5. Stacked VL6 Number-at-Risk table
  rk_obs <- unique(as.character(rk_df$group))
  rk_pref <- unique(c(g_ord_dec, grp_levels))
  rk_levels <- .order_groups(rk_obs, if (length(rk_pref) > 0L) rk_pref else NULL)
  rk_h <- max(42L, 22L * length(rk_levels) + 14L)
  rk_enc <- list(
    x    = vl_q("x", title = NULL, scale = x_scale,
                axis = vl_axis(labels = FALSE, ticks = FALSE, grid = FALSE, domain = FALSE)),
    y    = vl_n("group", title = NULL, sort = rk_levels,
                axis = vl_axis(ticks = FALSE, grid = FALSE, domain = FALSE)),
    text = vl_text("label")
  )
  if (has_grp && all(rk_df$group %in% grp_levels)) {
    rk_enc$color <- c_enc
  }
  risk_panel <- do.call(
    vl_encode,
    c(list(vl_chart(rk_df) |> vl_mark_text(fontSize = 10.5, baseline = "middle")), rk_enc)
  ) |>
    vl_properties(width = as.integer(width), height = rk_h, title = "Number at Risk")

  combined <- vl_vconcat(main_chart, risk_panel, spacing = 8L)
  if (has_grp) {
    combined <- combined |>
      vl_resolve_scale(x = "shared", color = "shared") |>
      vl_resolve_legend(color = "shared")
  } else {
    combined <- combined |> vl_resolve_scale(x = "shared")
  }
  combined
}

# ── 2. Statistical Process Control (SPC) Chart ───────────────────────────────

.jg_decode_vec <- function(x) {
  chr <- as.character(x)
  chr[is.na(chr)] <- ""
  u <- unique(chr)
  dec_u <- vapply(u, .decode_lbl, character(1L), USE.NAMES = FALSE)
  dec_u[match(chr, u)]
}

.jg_build_categorical_x_axis <- function(x_ok, x_lbls, n, title, max_ticks = 12L) {
  max_ticks <- max(2L, as.integer(max_ticks))
  if (n <= max_ticks) {
    return(vl_axis(
      title     = title,
      values    = seq.int(0L, length.out = n),
      labelExpr = jg_build_label_expr(x_lbls),
      grid      = FALSE
    ))
  }

  avail <- sort(unique(as.integer(round(x_ok))))
  if (length(avail) <= max_ticks) {
    tick_vals <- avail
  } else {
    x_lo_i <- avail[1L]
    x_hi_i <- avail[length(avail)]
    raw_breaks <- unique(as.integer(round(jg_pretty_breaks(x_lo_i, x_hi_i, n = 8L))))
    tick_vals <- raw_breaks[raw_breaks %in% avail]
    if (length(tick_vals) > max_ticks) {
      raw_breaks2 <- unique(as.integer(round(jg_pretty_breaks(x_lo_i, x_hi_i, n = 6L))))
      cand2 <- raw_breaks2[raw_breaks2 %in% avail]
      if (length(cand2) >= 2L && length(cand2) <= max_ticks) {
        tick_vals <- cand2
      } else {
        sel <- unique(as.integer(round(seq(1L, length(tick_vals), length.out = max_ticks))))
        tick_vals <- tick_vals[sel]
      }
    }
    if (length(tick_vals) < 2L) {
      pick <- unique(as.integer(round(seq(1L, length(avail), length.out = min(length(avail), 8L)))))
      tick_vals <- avail[pick]
    }
  }

  tick_lbls <- x_lbls[tick_vals + 1L]
  vl_axis(
    title     = title,
    values    = tick_vals,
    labelExpr = jg_build_label_expr(tick_lbls, values = tick_vals),
    grid      = FALSE
  )
}

#' Build a theme-free Vega-Lite v6 Statistical Process Control (SPC) chart
#' with stepped control/warning limits, stage dividers, violation highlights,
#' optional specification limits, and `_row_id` brushing.
#' @export
jg_control_chart <- function(df,
                             x = "subgroup",
                             y = "value",
                             cl = "cl",
                             ucl = "ucl",
                             lcl = "lcl",
                             uwl = NULL,
                             lwl = NULL,
                             stage = NULL,
                             violation = NULL,
                             violation_label = NULL,
                             spec_limits = NULL,
                             x_label = "Subgroup",
                             y_label = "Value",
                             title = NULL,
                             selectable = TRUE,
                             width = 520L, height = 280L) {
  if (!is.data.frame(df) || nrow(df) == 0L) {
    stop("jg_control_chart requires a non-empty data.frame.", call. = FALSE)
  }
  if (!all(c(x, y) %in% names(df))) {
    stop(sprintf("jg_control_chart: columns '%s' and '%s' must exist in df.", x, y), call. = FALSE)
  }

  n <- nrow(df)
  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)

  x_raw <- df[[x]]
  is_cat_x <- is.character(x_raw) || is.factor(x_raw)
  if (is_cat_x) {
    x_lbls <- .jg_decode_vec(x_raw)
    x_num <- as.numeric(seq_len(n)) - 1.0
    x_axis <- NULL
  } else {
    x_num <- as.numeric(x_raw)
    is_int_x <- all(is.finite(x_num) & abs(x_num - round(x_num)) < 1e-9)
    x_axis <- if (is_int_x) vl_axis(title = x_label, tickMinStep = 1L) else vl_axis(title = x_label)
    x_lbls <- as.character(x_raw)
  }

  y_num <- as.numeric(df[[y]])
  cl_v  <- .jg_extract_col_or_scalar(df, cl, n)
  ucl_v <- .jg_extract_col_or_scalar(df, ucl, n)
  lcl_v <- .jg_extract_col_or_scalar(df, lcl, n)
  uwl_v <- .jg_extract_col_or_scalar(df, uwl, n)
  lwl_v <- .jg_extract_col_or_scalar(df, lwl, n)

  rids <- if ("__row_id" %in% names(df)) {
    as.integer(df[["__row_id"]])
  } else if ("_row_id" %in% names(df)) {
    as.integer(df[["_row_id"]])
  } else {
    seq.int(0L, length.out = n)
  }

  ok <- is.finite(x_num) & is.finite(y_num)
  if (!any(ok)) stop("jg_control_chart requires at least one finite observation.", call. = FALSE)

  x_ok <- x_num[ok]
  y_ok <- y_num[ok]
  rids_ok <- rids[ok]
  xlbl_ok <- x_lbls[ok]
  n_ok <- sum(ok)

  if (is_cat_x) {
    x_axis <- .jg_build_categorical_x_axis(x_ok, x_lbls, n = n, title = x_label, max_ticks = 12L)
  }

  # Stage handling
  has_stage <- !is.null(stage) && is.character(stage) && nzchar(stage[1L]) && (stage[1L] %in% names(df))
  stage_ok <- if (has_stage) {
    .jg_decode_vec(df[[stage[1L]]][ok])
  } else {
    NULL
  }
  stage_run <- if (has_stage && n_ok > 1L) {
    paste0("S", cumsum(c(TRUE, stage_ok[-1L] != stage_ok[-n_ok])))
  } else if (has_stage) {
    "S1"
  } else {
    rep("S1", n_ok)
  }

  # Violation handling
  has_viol <- FALSE
  viol_ok <- rep(FALSE, n_ok)
  if (!is.null(violation)) {
    if (is.character(violation) && length(violation) == 1L && (violation %in% names(df))) {
      viol_ok <- as.logical(df[[violation]][ok])
      viol_ok[is.na(viol_ok)] <- FALSE
      has_viol <- TRUE
    } else if (is.logical(violation) && length(violation) == n) {
      viol_ok <- violation[ok]
      viol_ok[is.na(viol_ok)] <- FALSE
      has_viol <- TRUE
    }
  }
  v_lbl_ok <- NULL
  if (!is.null(violation_label)) {
    if (is.character(violation_label) && length(violation_label) == 1L && (violation_label %in% names(df))) {
      v_lbl_ok <- .jg_decode_vec(df[[violation_label]][ok])
    } else if (is.character(violation_label) && length(violation_label) == n) {
      v_lbl_ok <- .jg_decode_vec(violation_label[ok])
    }
  }

  # Collect y range across observations, limits, and spec_limits
  all_y <- c(y_ok)
  for (lv in list(cl_v, ucl_v, lcl_v, uwl_v, lwl_v)) {
    if (!is.null(lv)) all_y <- c(all_y, lv[ok][is.finite(lv[ok])])
  }
  spec_df <- NULL
  if (!is.null(spec_limits) && length(spec_limits) > 0L) {
    sl_vals <- unlist(spec_limits)
    sl_names <- names(sl_vals)
    if (is.null(sl_names)) sl_names <- paste0("Spec ", seq_along(sl_vals))
    sl_num <- as.numeric(sl_vals)
    sok <- is.finite(sl_num)
    if (any(sok)) {
      spec_df <- data.frame(
        y     = sl_num[sok],
        label = toupper(vapply(sl_names[sok], .decode_lbl, character(1L), USE.NAMES = FALSE)),
        stringsAsFactors = FALSE
      )
      all_y <- c(all_y, spec_df$y)
    }
  }

  y_lo <- min(all_y)
  y_hi <- max(all_y)
  y_span <- if (y_hi > y_lo) y_hi - y_lo else max(1.0, abs(y_hi) * 0.1)
  top_pad <- if (has_stage) 0.16 * y_span else 0.08 * y_span
  y_scale <- vl_scale(domain = c(y_lo - 0.08 * y_span, y_hi + top_pad), zero = FALSE)

  x_lo <- min(x_ok)
  x_hi <- max(x_ok)
  x_pad <- if (x_hi > x_lo) max(0.5, 0.04 * (x_hi - x_lo)) else 0.5
  x_scale <- vl_scale(domain = c(x_lo - x_pad, x_hi + x_pad), zero = FALSE)

  x_enc <- vl_q("x", axis = x_axis, scale = x_scale)
  y_enc <- vl_q("y", title = y_label, scale = y_scale)

  layers <- list()

  # Helper for stepped limit line
  add_limit_line <- function(vec, lname, dash = NULL, sw = 1.5, op = 0.8) {
    if (is.null(vec)) return(invisible(NULL))
    lv <- vec[ok]
    lok <- is.finite(lv)
    if (!any(lok)) return(invisible(NULL))
    ldf <- data.frame(
      x     = x_ok[lok],
      y     = lv[lok],
      limit = rep(lname, sum(lok)),
      stage = stage_run[lok],
      order = seq_len(sum(lok)),
      stringsAsFactors = FALSE
    )
    mk_args <- list(interpolate = "step", strokeWidth = sw, opacity = op, clip = TRUE)
    if (!is.null(dash)) mk_args$strokeDash <- dash
    layers[[length(layers) + 1L]] <<- do.call(vl_mark_line, c(list(vl_chart(ldf)), mk_args)) |>
      vl_encode(
        x      = x_enc,
        y      = y_enc,
        detail = vl_n("stage"),
        order  = vl_q("order"),
        tooltip = list(
          vl_tooltip("limit:N", title = "Limit"),
          vl_tooltip("y:Q", format = ".4f", title = y_label)
        )
      )
  }

  add_limit_line(cl_v,  "CL",  dash = NULL,     sw = 1.6, op = 0.85)
  add_limit_line(ucl_v, "UCL", dash = c(6, 3),  sw = 1.5, op = 0.85)
  add_limit_line(lcl_v, "LCL", dash = c(6, 3),  sw = 1.5, op = 0.85)
  add_limit_line(uwl_v, "UWL", dash = c(2, 3),  sw = 1.2, op = 0.65)
  add_limit_line(lwl_v, "LWL", dash = c(2, 3),  sw = 1.2, op = 0.65)

  # Optional specification limits (LSL / Target / USL)
  if (!is.null(spec_df) && nrow(spec_df) > 0L) {
    spec_df$x_right <- rep(x_hi + x_pad * 0.85, nrow(spec_df))
    layers[[length(layers) + 1L]] <- vl_chart(spec_df) |>
      vl_mark_rule(strokeDash = c(3, 3), strokeWidth = 1.3, opacity = 0.75, clip = TRUE) |>
      vl_encode(
        y = vl_q("y", scale = y_scale),
        tooltip = list(
          vl_tooltip("label:N", title = "Specification"),
          vl_tooltip("y:Q", format = ".4f", title = y_label)
        )
      )
    layers[[length(layers) + 1L]] <- vl_chart(spec_df) |>
      vl_mark_text(align = "right", dx = -3, dy = -4, fontSize = 9.5, opacity = 0.80, clip = TRUE) |>
      vl_encode(x = vl_q("x_right", scale = x_scale), y = vl_q("y", scale = y_scale), text = vl_text("label"))
  }

  # Optional stage dividers + labels
  if (has_stage && n_ok >= 1L) {
    breaks_i <- if (n_ok > 1L) which(stage_ok[-1L] != stage_ok[-n_ok]) + 1L else integer(0)
    if (length(breaks_i) > 0L) {
      div_x <- 0.5 * (x_ok[breaks_i - 1L] + x_ok[breaks_i])
      layers[[length(layers) + 1L]] <- vl_chart(data.frame(x = div_x)) |>
        vl_mark_rule(strokeDash = c(4, 4), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
        vl_encode(x = vl_q("x", scale = x_scale))
    }
    starts <- c(1L, breaks_i)
    ends   <- c(breaks_i - 1L, n_ok)
    st_lbl_df <- data.frame(
      x     = vapply(seq_along(starts), function(k) 0.5 * (x_ok[starts[k]] + x_ok[ends[k]]), numeric(1L)),
      y     = rep(y_hi + top_pad * 0.78, length(starts)),
      label = stage_ok[starts],
      stringsAsFactors = FALSE
    )
    layers[[length(layers) + 1L]] <- vl_chart(st_lbl_df) |>
      vl_mark_text(fontSize = 10, fontWeight = "bold", baseline = "middle", clip = TRUE) |>
      vl_encode(x = vl_q("x", scale = x_scale), y = vl_q("y", scale = y_scale), text = vl_text("label"))
  }

  # Connecting line across observations (segmented by stage)
  line_df <- data.frame(
    x     = x_ok,
    y     = y_ok,
    stage = stage_run,
    order = seq_len(n_ok),
    stringsAsFactors = FALSE
  )
  layers[[length(layers) + 1L]] <- vl_chart(line_df) |>
    vl_mark_line(strokeWidth = 1.6, clip = TRUE) |>
    vl_encode(x = x_enc, y = y_enc, detail = vl_n("stage"), order = vl_q("order"))

  # Points layer (with optional violation status + _row_id brushing)
  pt_df <- if (isTRUE(selectable)) {
    data.frame(
      `_row_id` = rids_ok,
      x         = x_ok,
      x_disp    = xlbl_ok,
      y         = y_ok,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      x      = x_ok,
      x_disp = xlbl_ok,
      y      = y_ok,
      stringsAsFactors = FALSE
    )
  }
  tt_pt <- list(
    vl_tooltip("x_disp:N", title = x_label),
    vl_tooltip("y:Q", format = ".4f", title = y_label)
  )
  if (isTRUE(selectable)) {
    tt_pt <- c(list(vl_tooltip("_row_id:Q", title = "Row")), tt_pt)
  }
  if (has_stage) {
    pt_df$stage_lbl <- stage_ok
    tt_pt <- c(tt_pt, list(vl_tooltip("stage_lbl:N", title = "Stage")))
  }
  if (has_viol) {
    pt_df$status <- ifelse(viol_ok, "Violation", "In Control")
    tt_pt <- c(tt_pt, list(vl_tooltip("status:N", title = "Status")))
    if (!is.null(v_lbl_ok)) {
      pt_df$violation_rule <- ifelse(nzchar(v_lbl_ok), v_lbl_ok, ifelse(viol_ok, "Out of control", "None"))
      tt_pt <- c(tt_pt, list(vl_tooltip("violation_rule:N", title = "Rule")))
    }
  }

  pt_enc <- list(x = x_enc, y = y_enc, tooltip = tt_pt)
  if (has_viol) {
    status_dom <- c("In Control", "Violation")
    pt_enc$color <- vl_n(
      "status", title = "Status", sort = status_dom,
      scale = vl_scale(domain = status_dom, range = c("#0072B2", "#D55E00")),
      legend = vl_legend(title = "Status")
    )
    pt_enc$shape <- vl_n(
      "status", title = "Status", sort = status_dom,
      scale = vl_scale(domain = status_dom, range = c("circle", "diamond")),
      legend = vl_legend(title = "Status")
    )
  }
  if (isTRUE(selectable)) {
    pt_enc$opacity <- vl_cond("jasp_select", 0.95, 0.30)
    pt_enc$size    <- vl_cond("jasp_select", 72, 42)
    pt_layer <- do.call(
      vl_encode,
      c(list(vl_chart(pt_df) |> vl_mark_point(filled = TRUE, clip = TRUE)), pt_enc)
    ) |>
      vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
  } else {
    pt_layer <- do.call(
      vl_encode,
      c(list(vl_chart(pt_df) |> vl_mark_point(filled = TRUE, size = 56, opacity = 0.90, clip = TRUE)), pt_enc)
    )
  }
  layers[[length(layers) + 1L]] <- pt_layer

  chart <- vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
  if (!is.null(title) && nzchar(as.character(title)[1L])) {
    chart <- chart |> vl_properties(title = .decode_lbl(title))
  }
  chart
}

# ── 3. Residual Diagnostics 2x2 Grid ─────────────────────────────────────────

.jg_resid_scatter_loess <- function(x_vals, y_vals, row_ids, x_label, y_label,
                                    panel_title, zero_line = FALSE,
                                    selectable = FALSE, width = 300L, height = 210L) {
  pt_df <- if (isTRUE(selectable)) {
    data.frame(`_row_id` = row_ids, x = x_vals, y = y_vals, check.names = FALSE)
  } else {
    data.frame(x = x_vals, y = y_vals)
  }
  x_enc <- vl_q("x", title = x_label, scale = vl_scale(zero = FALSE))
  y_enc <- vl_q("y", title = y_label, scale = vl_scale(zero = !isTRUE(zero_line)))
  tt <- list(
    vl_tooltip("x:Q", format = ".3f", title = x_label),
    vl_tooltip("y:Q", format = ".3f", title = y_label)
  )
  if (isTRUE(selectable)) {
    tt <- c(list(vl_tooltip("_row_id:Q", title = "Row")), tt)
    pts <- vl_chart(pt_df) |>
      vl_mark_circle(clip = TRUE) |>
      vl_encode(
        x       = x_enc,
        y       = y_enc,
        opacity = vl_cond("jasp_select", 0.90, 0.25),
        size    = vl_cond("jasp_select", 55, 32),
        tooltip = tt
      ) |>
      vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
  } else {
    pts <- vl_chart(pt_df) |>
      vl_mark_circle(size = 36, opacity = 0.72, clip = TRUE) |>
      vl_encode(x = x_enc, y = y_enc, tooltip = tt)
  }

  layers <- list()
  if (isTRUE(zero_line)) {
    layers[[length(layers) + 1L]] <- vl_chart(data.frame(y = 0.0)) |>
      vl_mark_rule(strokeDash = c(5, 4), opacity = 0.65, strokeWidth = 1.2, clip = TRUE) |>
      vl_encode(y = vl_q("y", title = y_label))
  }
  layers[[length(layers) + 1L]] <- pts

  if (length(x_vals) >= 4L && length(unique(x_vals)) >= 3L && (max(x_vals) - min(x_vals)) > 0.0) {
    grid <- seq(min(x_vals), max(x_vals), length.out = 60L)
    sm <- .jg_loess_1d_smooth(x_vals, y_vals, grid, span = 0.75)
    sm_y <- as.numeric(sm$fit)
    sok <- is.finite(sm_y)
    if (sum(sok) >= 2L) {
      sm_df <- data.frame(x = grid[sok], y = sm_y[sok])
      layers[[length(layers) + 1L]] <- vl_chart(sm_df) |>
        vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
        vl_encode(x = x_enc, y = y_enc)
    }
  }

  chart <- if (length(layers) == 1L) layers[[1L]] else vl_layer(layers)
  chart |> vl_properties(width = as.integer(width), height = as.integer(height), title = panel_title)
}

#' Build a 2x2 (or subset) regression residual diagnostics grid:
#' Residuals Histogram, Residuals vs. Fitted + LOESS, Scale-Location + LOESS, and Normal Q-Q.
#' @export
jg_residual_diagnostics <- function(fitted, residuals,
                                    standardized = NULL,
                                    row_ids = NULL,
                                    panels = c("histogram", "resid_fitted", "scale_location", "qq"),
                                    width = 300L, height = 210L) {
  f_arr <- as.numeric(fitted)
  r_arr <- as.numeric(residuals)
  n <- length(f_arr)
  if (n < 2L || length(r_arr) != n) {
    stop("jg_residual_diagnostics requires equal-length fitted and residuals vectors of length >= 2.", call. = FALSE)
  }
  rids <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length.out = n)
  if (length(rids) != n) stop("row_ids must match fitted length.", call. = FALSE)

  chosen <- unique(match.arg(
    panels,
    choices = c("histogram", "resid_fitted", "scale_location", "qq"),
    several.ok = TRUE
  ))

  if (!is.null(standardized)) {
    s_arr <- as.numeric(standardized)
    if (length(s_arr) != n) stop("standardized must match residuals length.", call. = FALSE)
    ok <- is.finite(f_arr) & is.finite(r_arr) & is.finite(s_arr)
    f_ok <- f_arr[ok]
    r_ok <- r_arr[ok]
    s_ok <- s_arr[ok]
    rids_ok <- rids[ok]
  } else {
    ok <- is.finite(f_arr) & is.finite(r_arr)
    f_ok <- f_arr[ok]
    r_ok <- r_arr[ok]
    rids_ok <- rids[ok]
    sd_r <- if (length(r_ok) >= 2L) .jg_safe_std(r_ok) else 0.0
    s_ok <- if (is.finite(sd_r) && sd_r > 0.0) (r_ok - mean(r_ok)) / sd_r else (r_ok - mean(r_ok))
  }
  if (length(f_ok) < 2L) {
    stop("jg_residual_diagnostics requires at least 2 finite observations.", call. = FALSE)
  }

  # Avoid duplicate `jasp_select` parameter definitions across sibling panels in multi-panel grids
  sel_single <- (length(chosen) == 1L)

  panel_charts <- lapply(chosen, function(p) {
    if (identical(p, "histogram")) {
      jg_histogram(
        r_ok,
        x_label      = "Residuals",
        y_label      = "Density",
        show_density = TRUE,
        width        = width,
        height       = height
      ) |> vl_properties(title = "Residuals Histogram")
    } else if (identical(p, "resid_fitted")) {
      .jg_resid_scatter_loess(
        f_ok, r_ok, rids_ok,
        x_label     = "Fitted Values",
        y_label     = "Residuals",
        panel_title = "Residuals vs. Fitted",
        zero_line   = TRUE,
        selectable  = sel_single,
        width       = width,
        height      = height
      )
    } else if (identical(p, "scale_location")) {
      .jg_resid_scatter_loess(
        f_ok, sqrt(abs(s_ok)), rids_ok,
        x_label     = "Fitted Values",
        y_label     = "\u221a|Standardized Residuals|",
        panel_title = "Scale-Location",
        zero_line   = FALSE,
        selectable  = sel_single,
        width       = width,
        height      = height
      )
    } else {
      jg_qq_plot(
        s_ok,
        row_ids     = rids_ok,
        standardize = FALSE,
        y_label     = "Standardized Residuals",
        ci_level    = 0.95,
        selectable  = sel_single,
        width       = width,
        height      = height
      ) |> vl_properties(title = "Normal Q-Q")
    }
  })

  k <- length(panel_charts)
  if (k == 1L) return(panel_charts[[1L]])
  if (k == 2L) {
    return(
      vl_hconcat(panel_charts[[1L]], panel_charts[[2L]], spacing = 14L) |>
        vl_resolve_scale(x = "independent", y = "independent")
    )
  }
  if (k == 3L) {
    row1 <- vl_hconcat(panel_charts[[1L]], panel_charts[[2L]], spacing = 14L)
    return(
      vl_vconcat(row1, panel_charts[[3L]], spacing = 14L) |>
        vl_resolve_scale(x = "independent", y = "independent")
    )
  }
  row1 <- vl_hconcat(panel_charts[[1L]], panel_charts[[2L]], spacing = 14L)
  row2 <- vl_hconcat(panel_charts[[3L]], panel_charts[[4L]], spacing = 14L)
  vl_vconcat(row1, row2, spacing = 14L) |>
    vl_resolve_scale(x = "independent", y = "independent")
}

# ── 4. P-P Plot & Probability Paper Plot ─────────────────────────────────────

#' Build a theme-free Vega-Lite v6 Probability-Probability (P-P) plot with
#' identity diagonal, optional confidence band, and `_row_id` selection.
#' @export
jg_pp_plot <- function(theoretical, empirical,
                       ci_lower = NULL, ci_upper = NULL,
                       row_ids = NULL,
                       x_label = "Theoretical Probability",
                       y_label = "Empirical Probability",
                       width = 400L, height = 320L) {
  t_arr <- as.numeric(theoretical)
  e_arr <- as.numeric(empirical)
  n <- length(t_arr)
  if (n == 0L || length(e_arr) != n) {
    stop("jg_pp_plot requires non-empty equal-length theoretical and empirical vectors.", call. = FALSE)
  }
  rids <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length.out = n)
  if (length(rids) != n) stop("row_ids must match theoretical length.", call. = FALSE)

  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)

  ok <- is.finite(t_arr) & is.finite(e_arr)
  if (!any(ok)) stop("jg_pp_plot requires at least one finite probability pair.", call. = FALSE)

  t_ok <- t_arr[ok]
  e_ok <- e_arr[ok]
  rids_ok <- rids[ok]

  unit_scale <- vl_scale(domain = c(0.0, 1.0))
  x_enc <- vl_q("theoretical", title = x_label, scale = unit_scale)
  y_enc <- vl_q("empirical", title = y_label, scale = unit_scale)

  layers <- list()

  if (!is.null(ci_lower) && !is.null(ci_upper)) {
    lo_arr <- as.numeric(ci_lower)
    hi_arr <- as.numeric(ci_upper)
    if (length(lo_arr) != n || length(hi_arr) != n) {
      stop("ci_lower and ci_upper must match theoretical length.", call. = FALSE)
    }
    cok <- ok & is.finite(lo_arr) & is.finite(hi_arr)
    if (sum(cok) >= 2L) {
      ord <- order(t_arr[cok])
      band_df <- data.frame(
        theoretical = t_arr[cok][ord],
        lo          = lo_arr[cok][ord],
        hi          = hi_arr[cok][ord]
      )
      layers[[length(layers) + 1L]] <- vl_chart(band_df) |>
        vl_mark_area(opacity = 0.18, clip = TRUE) |>
        vl_encode(
          x  = x_enc,
          y  = vl_q("lo", title = y_label, scale = unit_scale),
          y2 = vl_field("hi")
        )
    }
  }

  ref_df <- data.frame(theoretical = c(0.0, 1.0), empirical = c(0.0, 1.0))
  layers[[length(layers) + 1L]] <- vl_chart(ref_df) |>
    vl_mark_line(strokeDash = c(5, 4), strokeWidth = 1.5, opacity = 0.75, clip = TRUE) |>
    vl_encode(x = x_enc, y = y_enc)

  pts_df <- data.frame(
    `_row_id`   = rids_ok,
    theoretical = t_ok,
    empirical   = e_ok,
    check.names = FALSE
  )
  layers[[length(layers) + 1L]] <- vl_chart(pts_df) |>
    vl_mark_circle(clip = TRUE) |>
    vl_encode(
      x       = x_enc,
      y       = y_enc,
      opacity = vl_cond("jasp_select", 0.92, 0.25),
      size    = vl_cond("jasp_select", 65, 36),
      tooltip = list(
        vl_tooltip("_row_id:Q", title = "Row"),
        vl_tooltip("theoretical:Q", format = ".4f", title = x_label),
        vl_tooltip("empirical:Q", format = ".4f", title = y_label)
      )
    ) |>
    vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))

  vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a theme-free Vega-Lite v6 Probability Paper plot (e.g. Weibull, Lognormal, Normal)
#' with transformed plotting coordinates, original-scale custom axis ticks (`labelExpr`/`values`),
#' optional fitted line + CI band, and grouped series legend.
#' @export
jg_probability_paper <- function(x, y,
                                 fit_df = NULL,
                                 ci_lower = NULL, ci_upper = NULL,
                                 group = NULL,
                                 x_ticks = NULL, y_ticks = NULL,
                                 x_label = "Time",
                                 y_label = "Percent",
                                 group_label = "Group",
                                 width = 460L, height = 320L) {
  x_arr <- as.numeric(x)
  y_arr <- as.numeric(y)
  n <- length(x_arr)
  if (n == 0L || length(y_arr) != n) {
    stop("jg_probability_paper requires non-empty equal-length x and y vectors.", call. = FALSE)
  }

  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)
  group_label <- .decode_lbl(group_label)

  has_grp <- !is.null(group)
  if (has_grp && length(group) != n) {
    stop("group must match x and y length.", call. = FALSE)
  }
  grp_order_in <- if (has_grp && is.factor(group)) levels(group) else NULL
  ok <- is.finite(x_arr) & is.finite(y_arr)
  if (has_grp) ok <- ok & !is.na(group)
  if (!any(ok)) stop("jg_probability_paper requires at least one finite (x, y) observation.", call. = FALSE)

  pts_df <- data.frame(x = x_arr[ok], y = y_arr[ok], stringsAsFactors = FALSE)
  grp_levels <- NULL
  c_enc <- NULL
  if (has_grp) {
    pts_df$group <- vapply(as.character(group[ok]), .decode_lbl, character(1L), USE.NAMES = FALSE)
    g_ord_dec <- if (!is.null(grp_order_in)) {
      vapply(grp_order_in, .decode_lbl, character(1L), USE.NAMES = FALSE)
    } else {
      NULL
    }
    grp_levels <- .order_groups(pts_df$group, g_ord_dec)
    c_enc <- vl_n("group", title = group_label, sort = grp_levels, legend = vl_legend(title = group_label))
  }

  # Normalize fit_df and CI band
  f_df <- NULL
  band_df <- NULL
  if (!is.null(fit_df) && is.data.frame(fit_df) && nrow(fit_df) > 0L) {
    if (!all(c("x", "y") %in% names(fit_df))) {
      stop("fit_df must contain columns 'x' and 'y'.", call. = FALSE)
    }
    fx <- as.numeric(fit_df$x)
    fy <- as.numeric(fit_df$y)
    fok <- is.finite(fx) & is.finite(fy)
    if (any(fok)) {
      f_df <- data.frame(x = fx[fok], y = fy[fok], order = seq_len(sum(fok)), stringsAsFactors = FALSE)
      if (has_grp && ("group" %in% names(fit_df))) {
        f_df$group <- vapply(as.character(fit_df$group[fok]), .decode_lbl, character(1L), USE.NAMES = FALSE)
      }
      lo_v <- .jg_extract_col_or_scalar(fit_df, ci_lower %||% if ("ci_lower" %in% names(fit_df)) "ci_lower" else if ("lo" %in% names(fit_df)) "lo" else NULL, nrow(fit_df))
      hi_v <- .jg_extract_col_or_scalar(fit_df, ci_upper %||% if ("ci_upper" %in% names(fit_df)) "ci_upper" else if ("hi" %in% names(fit_df)) "hi" else NULL, nrow(fit_df))
      if (!is.null(lo_v) && !is.null(hi_v)) {
        bok <- fok & is.finite(lo_v) & is.finite(hi_v)
        if (sum(bok) >= 2L) {
          band_df <- data.frame(x = fx[bok], lo = lo_v[bok], hi = hi_v[bok], stringsAsFactors = FALSE)
          if (has_grp && ("group" %in% names(fit_df))) {
            band_df$group <- vapply(as.character(fit_df$group[bok]), .decode_lbl, character(1L), USE.NAMES = FALSE)
          }
        }
      }
    }
  } else if (!is.null(ci_lower) && !is.null(ci_upper) && is.numeric(ci_lower) && is.numeric(ci_upper)) {
    if (length(ci_lower) == n && length(ci_upper) == n) {
      bok <- ok & is.finite(ci_lower) & is.finite(ci_upper)
      if (sum(bok) >= 2L) {
        ord <- order(x_arr[bok])
        band_df <- data.frame(x = x_arr[bok][ord], lo = ci_lower[bok][ord], hi = ci_upper[bok][ord], stringsAsFactors = FALSE)
        if (has_grp) {
          band_df$group <- vapply(as.character(group[bok][ord]), .decode_lbl, character(1L), USE.NAMES = FALSE)
        }
      }
    }
  }

  x_axis <- .jg_build_tick_axis(x_ticks, title = x_label)
  y_axis <- .jg_build_tick_axis(y_ticks, title = y_label)
  x_enc <- vl_q("x", axis = x_axis, scale = vl_scale(zero = FALSE))
  y_enc <- vl_q("y", axis = y_axis, scale = vl_scale(zero = FALSE))

  layers <- list()

  if (!is.null(band_df) && nrow(band_df) > 0L) {
    b_enc <- list(
      x  = x_enc,
      y  = vl_q("lo", axis = y_axis, scale = vl_scale(zero = FALSE)),
      y2 = vl_field("hi")
    )
    if (has_grp && ("group" %in% names(band_df))) b_enc$color <- c_enc
    layers[[length(layers) + 1L]] <- do.call(
      vl_encode,
      c(list(vl_chart(band_df) |> vl_mark_area(opacity = 0.20, clip = TRUE)), b_enc)
    )
  }

  if (!is.null(f_df) && nrow(f_df) > 0L) {
    f_enc <- list(x = x_enc, y = y_enc, order = vl_q("order"))
    if (has_grp && ("group" %in% names(f_df))) f_enc$color <- c_enc
    layers[[length(layers) + 1L]] <- do.call(
      vl_encode,
      c(list(vl_chart(f_df) |> vl_mark_line(strokeWidth = 2.0, clip = TRUE)), f_enc)
    )
  }

  pt_tt <- list(
    vl_tooltip("x:Q", format = ".3f", title = x_label),
    vl_tooltip("y:Q", format = ".3f", title = y_label)
  )
  pt_enc <- list(x = x_enc, y = y_enc, tooltip = pt_tt)
  if (has_grp) {
    pt_enc$color <- c_enc
    pt_enc$tooltip <- c(list(vl_tooltip("group:N", title = group_label)), pt_tt)
  }
  layers[[length(layers) + 1L]] <- do.call(
    vl_encode,
    c(list(vl_chart(pts_df) |> vl_mark_point(filled = TRUE, size = 50, opacity = 0.85, clip = TRUE)), pt_enc)
  )

  chart <- if (length(layers) == 1L) layers[[1L]] else vl_layer(layers)
  if (has_grp && length(layers) > 1L) {
    chart <- chart |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
  }
  chart |> vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── 5. 2D Contour Plot (Heatmap + contourLines + labels) ─────────────────────

.jg_cell_edges <- function(u) {
  k <- length(u)
  if (k == 1L) return(list(lo = u - 0.5, hi = u + 0.5))
  mids <- 0.5 * (u[-k] + u[-1L])
  lo <- c(u[1L] - 0.5 * (u[2L] - u[1L]), mids)
  hi <- c(mids, u[k] + 0.5 * (u[k] - u[k - 1L]))
  list(lo = lo, hi = hi)
}

#' Build a theme-free Vega-Lite v6 2D Contour Plot combining a quantitative-grid
#' heatmap with `grDevices::contourLines()` polylines and `vl_text()` contour labels.
#' @export
jg_contour_plot <- function(grid_df,
                            x = "x", y = "y", z = "z",
                            x_label = "X", y_label = "Y", z_label = "Value",
                            levels = NULL,
                            show_heatmap = TRUE,
                            show_lines = TRUE,
                            show_labels = TRUE,
                            color_scheme = "viridis",
                            width = 440L, height = 360L) {
  if (!is.data.frame(grid_df) || nrow(grid_df) == 0L) {
    stop("jg_contour_plot requires a non-empty grid_df data.frame.", call. = FALSE)
  }
  if (!all(c(x, y, z) %in% names(grid_df))) {
    stop(sprintf("jg_contour_plot: columns '%s', '%s', '%s' must exist in grid_df.", x, y, z), call. = FALSE)
  }
  if (!isTRUE(show_heatmap) && !isTRUE(show_lines)) {
    stop("jg_contour_plot requires at least one of show_heatmap or show_lines to be TRUE.", call. = FALSE)
  }

  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)
  z_label <- .decode_lbl(z_label)

  xv <- as.numeric(grid_df[[x]])
  yv <- as.numeric(grid_df[[y]])
  zv <- as.numeric(grid_df[[z]])
  ok <- is.finite(xv) & is.finite(yv) & is.finite(zv)
  if (!any(ok)) stop("jg_contour_plot requires finite (x, y, z) grid values.", call. = FALSE)

  xv <- xv[ok]; yv <- yv[ok]; zv <- zv[ok]
  ux <- sort(unique(xv))
  uy <- sort(unique(yv))
  nx <- length(ux)
  ny <- length(uy)

  xe <- .jg_cell_edges(ux)
  ye <- .jg_cell_edges(uy)
  x_scale <- vl_scale(domain = c(min(xe$lo), max(xe$hi)), zero = FALSE, nice = FALSE)
  y_scale <- vl_scale(domain = c(min(ye$lo), max(ye$hi)), zero = FALSE, nice = FALSE)

  eff_scheme <- {
    key <- tolower(trimws(as.character(color_scheme %||% "viridis")[1L]))
    if (key %in% names(JG_CONTINUOUS_SCHEME_MAP)) unname(JG_CONTINUOUS_SCHEME_MAP[[key]]) else key
  }

  layers <- list()

  # 1. Heatmap tiles aligned on quantitative (x, y)
  if (isTRUE(show_heatmap)) {
    ix <- match(xv, ux)
    iy <- match(yv, uy)
    tile_df <- data.frame(
      x0 = xe$lo[ix],
      x1 = xe$hi[ix],
      y0 = ye$lo[iy],
      y1 = ye$hi[iy],
      x  = xv,
      y  = yv,
      z  = zv
    )
    layers[[length(layers) + 1L]] <- vl_chart(tile_df) |>
      vl_mark_rect(clip = TRUE) |>
      vl_encode(
        x     = vl_q("x0", title = x_label, scale = x_scale),
        x2    = vl_field("x1"),
        y     = vl_q("y0", title = y_label, scale = y_scale),
        y2    = vl_field("y1"),
        color = vl_q("z", title = z_label, scale = vl_scale(scheme = eff_scheme), legend = vl_legend(title = z_label)),
        tooltip = list(
          vl_tooltip("x:Q", format = ".3f", title = x_label),
          vl_tooltip("y:Q", format = ".3f", title = y_label),
          vl_tooltip("z:Q", format = ".4f", title = z_label)
        )
      )
  }

  # 2. Contour polylines + labels via grDevices::contourLines (device-safe)
  if ((isTRUE(show_lines) || isTRUE(show_labels)) && nx >= 2L && ny >= 2L && (max(zv) > min(zv))) {
    z_mat <- matrix(NA_real_, nrow = nx, ncol = ny)
    ix <- match(xv, ux)
    iy <- match(yv, uy)
    for (k in seq_along(zv)) {
      z_mat[ix[k], iy[k]] <- zv[k]
    }

    eff_levels <- if (is.null(levels)) {
      base::pretty(range(zv), n = 8L)
    } else if (length(levels) == 1L && is.finite(as.numeric(levels)) && as.numeric(levels) >= 1) {
      base::pretty(range(zv), n = max(2L, as.integer(round(as.numeric(levels)))))
    } else {
      as.numeric(levels)
    }
    eff_levels <- eff_levels[is.finite(eff_levels)]

    cl <- if (length(eff_levels) > 0L) {
      .jg_with_null_device(grDevices::contourLines(x = ux, y = uy, z = z_mat, levels = eff_levels))
    } else {
      list()
    }

    if (length(cl) > 0L) {
      line_parts <- vector("list", length(cl))
      lbl_rows <- list()
      seen_lbl_levels <- character(0)
      for (k in seq_along(cl)) {
        ck <- cl[[k]]
        cx <- as.numeric(ck$x)
        cy <- as.numeric(ck$y)
        lv <- as.numeric(ck$level)[1L]
        lv_txt <- sprintf("%.3g", lv)
        line_parts[[k]] <- data.frame(
          path_id = rep(paste0("c", k), length(cx)),
          order   = seq_along(cx),
          x       = cx,
          y       = cy,
          level   = rep(lv, length(cx)),
          label   = rep(lv_txt, length(cx)),
          stringsAsFactors = FALSE
        )
        if (isTRUE(show_labels) && length(cx) >= 2L && !(lv_txt %in% seen_lbl_levels)) {
          mid_i <- max(1L, as.integer(ceiling(length(cx) / 2L)))
          lbl_rows[[length(lbl_rows) + 1L]] <- data.frame(
            x     = cx[mid_i],
            y     = cy[mid_i],
            label = lv_txt,
            level = lv,
            stringsAsFactors = FALSE
          )
          seen_lbl_levels <- c(seen_lbl_levels, lv_txt)
        }
      }
      line_df <- do.call(rbind, line_parts)
      x_enc_c <- vl_q("x", title = x_label, scale = x_scale)
      y_enc_c <- vl_q("y", title = y_label, scale = y_scale)

      if (isTRUE(show_lines)) {
        if (isTRUE(show_heatmap)) {
          layers[[length(layers) + 1L]] <- vl_chart(line_df) |>
            vl_mark_line(strokeWidth = 1.2, opacity = 0.78, color = "#ffffff", clip = TRUE) |>
            vl_encode(
              x      = x_enc_c,
              y      = y_enc_c,
              detail = vl_n("path_id"),
              order  = vl_q("order"),
              tooltip = list(vl_tooltip("level:Q", format = ".4g", title = z_label))
            )
        } else {
          layers[[length(layers) + 1L]] <- vl_chart(line_df) |>
            vl_mark_line(strokeWidth = 1.6, clip = TRUE) |>
            vl_encode(
              x      = x_enc_c,
              y      = y_enc_c,
              detail = vl_n("path_id"),
              order  = vl_q("order"),
              color  = vl_q("level", title = z_label, scale = vl_scale(scheme = eff_scheme),
                            legend = vl_legend(title = z_label)),
              tooltip = list(vl_tooltip("level:Q", format = ".4g", title = z_label))
            )
        }
      }

      if (isTRUE(show_labels) && length(lbl_rows) > 0L) {
        lbl_df <- do.call(rbind, lbl_rows)
        lbl_mark <- if (isTRUE(show_heatmap)) {
          vl_mark_text(vl_chart(lbl_df), fontSize = 9.5, fontWeight = "bold", color = "#ffffff", dy = -4, clip = TRUE)
        } else {
          vl_mark_text(vl_chart(lbl_df), fontSize = 9.5, fontWeight = "bold", dy = -4, clip = TRUE)
        }
        layers[[length(layers) + 1L]] <- lbl_mark |>
          vl_encode(x = x_enc_c, y = y_enc_c, text = vl_text("label"))
      }
    }
  }

  chart <- if (length(layers) == 1L) layers[[1L]] else vl_layer(layers)
  chart |> vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── 6. Coordinate-Based Node-Edge Graph ──────────────────────────────────────

#' Build a theme-free Vega-Lite v6 coordinate-based directed or undirected node-edge graph
#' with optional directional arrowheads, weighted/signed edges, edge labels,
#' node grouping/sizing legends, and a clean axis-free canvas.
#' @export
jg_node_edge_graph <- function(nodes_df, edges_df,
                               directed = FALSE,
                               node_label = "label",
                               node_group = NULL,
                               node_size = NULL,
                               edge_weight = NULL,
                               edge_label = NULL,
                               edge_sign = NULL,
                               x_domain = NULL,
                               y_domain = NULL,
                               width = 480L, height = 400L) {
  if (!is.data.frame(nodes_df) || nrow(nodes_df) == 0L) {
    stop("jg_node_edge_graph requires a non-empty nodes_df data.frame.", call. = FALSE)
  }
  if (!all(c("x", "y") %in% names(nodes_df))) {
    stop("nodes_df must contain numeric columns 'x' and 'y'.", call. = FALSE)
  }

  id_col <- intersect(c("id", "name", "node"), names(nodes_df))[1L]
  n_ids <- if (!is.na(id_col)) as.character(nodes_df[[id_col]]) else as.character(seq_len(nrow(nodes_df)))
  nx <- as.numeric(nodes_df$x)
  ny <- as.numeric(nodes_df$y)
  nok <- is.finite(nx) & is.finite(ny)
  if (!any(nok)) stop("nodes_df must contain at least one finite (x, y) node.", call. = FALSE)

  n_ids <- n_ids[nok]; nx <- nx[nok]; ny <- ny[nok]
  n_lbl <- if (!is.null(node_label) && (node_label %in% names(nodes_df))) {
    vapply(as.character(nodes_df[[node_label]][nok]), .decode_lbl, character(1L), USE.NAMES = FALSE)
  } else {
    vapply(n_ids, .decode_lbl, character(1L), USE.NAMES = FALSE)
  }

  ndf <- data.frame(id = n_ids, x = nx, y = ny, label = n_lbl, stringsAsFactors = FALSE)

  has_ngrp <- !is.null(node_group) && is.character(node_group) && nzchar(node_group[1L]) && (node_group[1L] %in% names(nodes_df))
  ngrp_levels <- NULL
  ngrp_title <- if (has_ngrp) .decode_lbl(node_group[1L]) else "Group"
  if (has_ngrp) {
    gr_raw <- nodes_df[[node_group[1L]]][nok]
    g_ord <- if (is.factor(gr_raw)) vapply(levels(gr_raw), .decode_lbl, character(1L), USE.NAMES = FALSE) else NULL
    ndf$node_group <- vapply(as.character(gr_raw), .decode_lbl, character(1L), USE.NAMES = FALSE)
    ngrp_levels <- .order_groups(ndf$node_group, g_ord)
  }

  has_nsize <- !is.null(node_size) && is.character(node_size) && nzchar(node_size[1L]) && (node_size[1L] %in% names(nodes_df))
  nsize_title <- if (has_nsize) .decode_lbl(node_size[1L]) else "Size"
  if (has_nsize) {
    ns_v <- as.numeric(nodes_df[[node_size[1L]]][nok])
    ns_v[!is.finite(ns_v)] <- 1.0
    ndf$node_size <- ns_v
  }

  # Compute padded domains for clean axis-free canvas
  x_span <- max(nx) - min(nx)
  y_span <- max(ny) - min(ny)
  x_pad <- if (x_span > 0) 0.16 * x_span else 1.0
  y_pad <- if (y_span > 0) 0.18 * y_span else 1.0
  x_dom <- if (!is.null(x_domain) && length(x_domain) == 2L) as.numeric(x_domain) else c(min(nx) - x_pad, max(nx) + x_pad)
  y_dom <- if (!is.null(y_domain) && length(y_domain) == 2L) as.numeric(y_domain) else c(min(ny) - y_pad, max(ny) + y_pad * 1.15)
  x_sc <- vl_scale(domain = x_dom, zero = FALSE, nice = FALSE)
  y_sc <- vl_scale(domain = y_dom, zero = FALSE, nice = FALSE)

  x_enc_n <- vl_q("x", axis = NULL, scale = x_sc)
  y_enc_n <- vl_q("y", axis = NULL, scale = y_sc)

  # Build edges data
  edf <- NULL
  has_ew <- FALSE
  has_elbl <- FALSE
  has_esign <- FALSE
  esign_levels <- NULL
  if (!is.null(edges_df) && is.data.frame(edges_df) && nrow(edges_df) > 0L) {
    f_col <- intersect(c("from", "source"), names(edges_df))[1L]
    t_col <- intersect(c("to", "target"), names(edges_df))[1L]
    if (!is.na(f_col) && !is.na(t_col)) {
      ef <- as.character(edges_df[[f_col]])
      et <- as.character(edges_df[[t_col]])
      i_from <- match(ef, ndf$id)
      i_to   <- match(et, ndf$id)
      eok <- !is.na(i_from) & !is.na(i_to) & (i_from != i_to)
      if (any(eok)) {
        idx_e <- which(eok)
        edf <- data.frame(
          from      = ndf$label[i_from[idx_e]],
          to        = ndf$label[i_to[idx_e]],
          x1        = ndf$x[i_from[idx_e]],
          y1        = ndf$y[i_from[idx_e]],
          x2        = ndf$x[i_to[idx_e]],
          y2        = ndf$y[i_to[idx_e]],
          stringsAsFactors = FALSE
        )
        if (!is.null(edge_weight) && is.character(edge_weight) && nzchar(edge_weight[1L]) && (edge_weight[1L] %in% names(edges_df))) {
          ew <- as.numeric(edges_df[[edge_weight[1L]]][idx_e])
          ew[!is.finite(ew)] <- 1.0
          edf$weight <- ew
          edf$abs_weight <- pmax(abs(ew), 1e-6)
          has_ew <- TRUE
        }
        if (!is.null(edge_label) && is.character(edge_label) && nzchar(edge_label[1L]) && (edge_label[1L] %in% names(edges_df))) {
          edf$edge_lbl <- vapply(as.character(edges_df[[edge_label[1L]]][idx_e]), function(s) {
            if (is.na(s)) "" else .decode_lbl(s)
          }, character(1L), USE.NAMES = FALSE)
          has_elbl <- any(nzchar(edf$edge_lbl))
        }
        if (!is.null(edge_sign)) {
          if (is.character(edge_sign) && nzchar(edge_sign[1L]) && (edge_sign[1L] %in% names(edges_df))) {
            es_raw <- edges_df[[edge_sign[1L]]][idx_e]
            if (is.numeric(es_raw)) {
              edf$edge_sign <- ifelse(es_raw < 0, "Negative", "Positive")
            } else {
              edf$edge_sign <- vapply(as.character(es_raw), .decode_lbl, character(1L), USE.NAMES = FALSE)
            }
            has_esign <- TRUE
          } else if (isTRUE(edge_sign) && has_ew) {
            edf$edge_sign <- ifelse(edf$weight < 0, "Negative", "Positive")
            has_esign <- TRUE
          }
          if (has_esign) {
            esign_levels <- .order_groups(edf$edge_sign, c("Positive", "Negative"))
          }
        }
      }
    }
  }

  layers <- list()

  # 1. Edges + optional arrowheads + edge labels
  if (!is.null(edf) && nrow(edf) > 0L) {
    e_tt <- list(
      vl_tooltip("from:N", title = "From"),
      vl_tooltip("to:N", title = "To")
    )
    if (has_ew) e_tt <- c(e_tt, list(vl_tooltip("weight:Q", format = ".3f", title = .decode_lbl(edge_weight[1L]))))
    if (has_esign) e_tt <- c(e_tt, list(vl_tooltip("edge_sign:N", title = "Sign")))

    esign_color_scale <- if (has_esign && all(esign_levels %in% c("Positive", "Negative"))) {
      vl_scale(domain = esign_levels, range = ifelse(esign_levels == "Positive", "#0072B2", "#D55E00"))
    } else if (has_esign) {
      jg_discrete_color_scale(esign_levels, "colorblind")
    } else {
      NULL
    }

    edge_enc <- list(
      x       = vl_q("x1", axis = NULL, scale = x_sc),
      x2      = vl_field("x2"),
      y       = vl_q("y1", axis = NULL, scale = y_sc),
      y2      = vl_field("y2"),
      tooltip = e_tt
    )
    if (has_ew) {
      edge_enc$strokeWidth <- vl_q("abs_weight", scale = vl_scale(range = c(1.0, 4.5)), legend = NULL)
    }
    if (has_esign) {
      edge_enc$color <- vl_n("edge_sign", title = "Edge Sign", sort = esign_levels,
                             scale = esign_color_scale, legend = vl_legend(title = "Edge Sign"))
    }
    edge_mark <- if (has_ew) {
      vl_mark_rule(vl_chart(edf), opacity = 0.78, clip = TRUE)
    } else {
      vl_mark_rule(vl_chart(edf), strokeWidth = 1.8, opacity = 0.78, clip = TRUE)
    }
    edge_layer <- do.call(vl_encode, c(list(edge_mark), edge_enc))
    edge_layers <- list(edge_layer)

    if (isTRUE(directed)) {
      w_px <- as.numeric(width)
      h_px <- as.numeric(height)
      dx_px <- (edf$x2 - edf$x1) / diff(x_dom) * w_px
      dy_px <- -(edf$y2 - edf$y1) / diff(y_dom) * h_px
      len_px <- sqrt(dx_px^2 + dy_px^2)
      backoff <- pmin(16.0, len_px * 0.35)
      frac <- ifelse(len_px > 1e-6, pmax(0.5, 1.0 - backoff / len_px), 0.85)
      ang <- (atan2(dy_px, dx_px) * 180.0 / pi + 90.0) %% 360.0

      arr_df <- data.frame(
        ax    = edf$x1 + frac * (edf$x2 - edf$x1),
        ay    = edf$y1 + frac * (edf$y2 - edf$y1),
        angle = ang,
        stringsAsFactors = FALSE
      )
      arr_enc <- list(
        x     = vl_q("ax", axis = NULL, scale = x_sc),
        y     = vl_q("ay", axis = NULL, scale = y_sc),
        angle = vl_q("angle", scale = NULL)
      )
      if (has_esign) {
        arr_df$edge_sign <- edf$edge_sign
        arr_enc$color <- vl_n("edge_sign", title = "Edge Sign", sort = esign_levels,
                              scale = esign_color_scale, legend = vl_legend(title = "Edge Sign"))
      }
      edge_layers[[length(edge_layers) + 1L]] <- do.call(
        vl_encode,
        c(list(vl_chart(arr_df) |> vl_mark_point(shape = "triangle-up", filled = TRUE, size = 85, opacity = 0.90, clip = TRUE)), arr_enc)
      )
    }

    if (has_elbl) {
      el_df <- data.frame(
        mx       = 0.5 * (edf$x1 + edf$x2),
        my       = 0.5 * (edf$y1 + edf$y2),
        edge_lbl = edf$edge_lbl,
        stringsAsFactors = FALSE
      )
      edge_layers[[length(edge_layers) + 1L]] <- vl_chart(el_df) |>
        vl_mark_text(fontSize = 9.5, dy = -6, clip = TRUE) |>
        vl_encode(
          x    = vl_q("mx", axis = NULL, scale = x_sc),
          y    = vl_q("my", axis = NULL, scale = y_sc),
          text = vl_text("edge_lbl")
        )
    }

    if (length(edge_layers) == 1L) {
      layers[[length(layers) + 1L]] <- edge_layers[[1L]]
    } else {
      eg <- vl_layer(edge_layers)
      if (has_esign) {
        eg <- eg |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
      }
      layers[[length(layers) + 1L]] <- eg
    }
  }

  # 2. Nodes layer
  n_tt <- list(vl_tooltip("label:N", title = "Node"))
  if (has_ngrp) n_tt <- c(n_tt, list(vl_tooltip("node_group:N", title = ngrp_title)))
  if (has_nsize) n_tt <- c(n_tt, list(vl_tooltip("node_size:Q", format = ".3g", title = nsize_title)))

  node_enc <- list(x = x_enc_n, y = y_enc_n, tooltip = n_tt)
  if (has_ngrp) {
    node_enc$color <- vl_n("node_group", title = ngrp_title, sort = ngrp_levels,
                           legend = vl_legend(title = ngrp_title))
  }
  if (has_nsize) {
    node_enc$size <- vl_q("node_size", title = nsize_title,
                          scale = vl_scale(range = c(160, 800)),
                          legend = vl_legend(title = nsize_title))
  }
  node_mark <- if (has_nsize) {
    vl_mark_point(vl_chart(ndf), filled = TRUE, strokeWidth = 1.5, opacity = 0.95, clip = TRUE)
  } else {
    vl_mark_point(vl_chart(ndf), filled = TRUE, size = 380, strokeWidth = 1.5, opacity = 0.95, clip = TRUE)
  }
  layers[[length(layers) + 1L]] <- do.call(vl_encode, c(list(node_mark), node_enc))

  # 3. Node labels
  layers[[length(layers) + 1L]] <- vl_chart(ndf) |>
    vl_mark_text(fontSize = 11, fontWeight = "bold", dy = -16, baseline = "bottom", clip = TRUE) |>
    vl_encode(x = x_enc_n, y = y_enc_n, text = vl_text("label"))

  chart <- vl_layer(layers)
  if (has_esign && has_ngrp) {
    chart <- chart |> vl_resolve_scale(color = "independent") |> vl_resolve_legend(color = "independent")
  }
  chart |> vl_properties(width = as.integer(width), height = as.integer(height), view = list(stroke = NULL))
}

# ── 7. Multi-Series Curve with Bands & Thresholds ────────────────────────────

.jg_normalize_ref_lines <- function(refs, coord_name = "y") {
  if (is.null(refs) || length(refs) == 0L) return(NULL)
  if (is.data.frame(refs) && nrow(refs) > 0L) {
    vcol <- intersect(c(coord_name, "value", names(refs)[1L]), names(refs))[1L]
    vals <- as.numeric(refs[[vcol]])
    lbls <- if ("label" %in% names(refs)) {
      vapply(as.character(refs$label), function(s) if (is.na(s)) "" else .decode_lbl(s), character(1L), USE.NAMES = FALSE)
    } else {
      rep("", length(vals))
    }
  } else {
    vals <- as.numeric(unlist(refs))
    nms <- names(unlist(refs))
    lbls <- if (!is.null(nms)) {
      vapply(nms, .decode_lbl, character(1L), USE.NAMES = FALSE)
    } else {
      rep("", length(vals))
    }
  }
  ok <- is.finite(vals)
  if (!any(ok)) return(NULL)
  out <- data.frame(val = vals[ok], label = lbls[ok], stringsAsFactors = FALSE)
  names(out)[1L] <- coord_name
  out
}

#' Build a theme-free Vega-Lite v6 multi-series curve chart with optional confidence/credible
#' bands, horizontal/vertical reference thresholds, highlighted points, and shared legend.
#' @export
jg_curve_with_bands <- function(df,
                                x = "x", y = "y",
                                group = NULL,
                                ci_lower = NULL, ci_upper = NULL,
                                hlines = NULL, vlines = NULL,
                                points_df = NULL,
                                x_label = "X", y_label = "Y",
                                group_label = "Series",
                                group_order = NULL,
                                x_scale = NULL, y_scale = NULL,
                                width = 460L, height = 300L,
                                show_legend = TRUE) {
  if (!is.data.frame(df) || nrow(df) == 0L) {
    stop("jg_curve_with_bands requires a non-empty data.frame.", call. = FALSE)
  }
  if (!all(c(x, y) %in% names(df))) {
    stop(sprintf("jg_curve_with_bands: columns '%s' and '%s' must exist in df.", x, y), call. = FALSE)
  }

  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)
  group_label <- .decode_lbl(group_label)

  xv <- as.numeric(df[[x]])
  yv <- as.numeric(df[[y]])
  has_grp <- !is.null(group) && is.character(group) && nzchar(group[1L]) && (group[1L] %in% names(df))
  if (has_grp) {
    g_raw <- df[[group[1L]]]
    if (is.null(group_order) && is.factor(g_raw)) group_order <- levels(g_raw)
    gv <- vapply(as.character(g_raw), .decode_lbl, character(1L), USE.NAMES = FALSE)
    g_ord_dec <- if (!is.null(group_order)) {
      vapply(as.character(group_order), .decode_lbl, character(1L), USE.NAMES = FALSE)
    } else {
      NULL
    }
    ok <- is.finite(xv) & is.finite(yv) & !is.na(g_raw)
  } else {
    gv <- NULL
    g_ord_dec <- NULL
    ok <- is.finite(xv) & is.finite(yv)
  }
  if (!any(ok)) stop("jg_curve_with_bands requires at least one finite (x, y) point.", call. = FALSE)

  plot_df <- data.frame(
    x        = xv[ok],
    y        = yv[ok],
    pt_order = seq_len(sum(ok)),
    stringsAsFactors = FALSE
  )
  grp_levels <- NULL
  c_enc <- NULL
  if (has_grp) {
    plot_df$group <- gv[ok]
    grp_levels <- .order_groups(plot_df$group, g_ord_dec)
    c_leg <- if (isTRUE(show_legend)) vl_legend(title = group_label) else NULL
    c_enc <- vl_n("group", title = group_label, sort = grp_levels, legend = c_leg)
  }

  ci_df <- NULL
  if (!is.null(ci_lower) && !is.null(ci_upper) && (ci_lower %in% names(df)) && (ci_upper %in% names(df))) {
    lo_v <- as.numeric(df[[ci_lower]])[ok]
    hi_v <- as.numeric(df[[ci_upper]])[ok]
    cok <- is.finite(lo_v) & is.finite(hi_v)
    if (any(cok)) {
      ci_df <- data.frame(x = plot_df$x[cok], ci_lo = lo_v[cok], ci_hi = hi_v[cok], stringsAsFactors = FALSE)
      if (has_grp) ci_df$group <- plot_df$group[cok]
      plot_df$ci_lo <- lo_v
      plot_df$ci_hi <- hi_v
    }
  }

  x_sc <- .jg_resolve_axis_scale(x_scale, default_zero = FALSE)
  y_sc <- .jg_resolve_axis_scale(y_scale, default_zero = FALSE)
  x_enc <- vl_q("x", title = x_label, scale = x_sc)
  y_enc <- vl_q("y", title = y_label, scale = y_sc)

  layers <- list()

  # 1. CI bands
  if (!is.null(ci_df) && nrow(ci_df) > 0L) {
    b_enc <- list(
      x  = x_enc,
      y  = vl_q("ci_lo", title = y_label, scale = y_sc),
      y2 = vl_field("ci_hi")
    )
    if (has_grp) b_enc$color <- c_enc
    layers[[length(layers) + 1L]] <- do.call(
      vl_encode,
      c(list(vl_chart(ci_df) |> vl_mark_area(opacity = 0.22, clip = TRUE)), b_enc)
    )
  }

  # 2. Horizontal & vertical threshold rules
  hl_df <- .jg_normalize_ref_lines(hlines, coord_name = "y")
  if (!is.null(hl_df)) {
    layers[[length(layers) + 1L]] <- vl_chart(hl_df) |>
      vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.70, clip = TRUE) |>
      vl_encode(y = vl_q("y", scale = y_sc))
    hl_lbl <- hl_df[nzchar(hl_df$label), , drop = FALSE]
    if (nrow(hl_lbl) > 0L) {
      hl_lbl$x_edge <- rep(max(plot_df$x), nrow(hl_lbl))
      layers[[length(layers) + 1L]] <- vl_chart(hl_lbl) |>
        vl_mark_text(align = "right", dx = -4, dy = -4, fontSize = 9.5, opacity = 0.80, clip = TRUE) |>
        vl_encode(x = vl_q("x_edge", scale = x_sc), y = vl_q("y", scale = y_sc), text = vl_text("label"))
    }
  }

  vl_df <- .jg_normalize_ref_lines(vlines, coord_name = "x")
  if (!is.null(vl_df)) {
    layers[[length(layers) + 1L]] <- vl_chart(vl_df) |>
      vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.2, opacity = 0.70, clip = TRUE) |>
      vl_encode(x = vl_q("x", scale = x_sc))
    vl_lbl <- vl_df[nzchar(vl_df$label), , drop = FALSE]
    if (nrow(vl_lbl) > 0L) {
      vl_lbl$y_edge <- rep(max(plot_df$y), nrow(vl_lbl))
      layers[[length(layers) + 1L]] <- vl_chart(vl_lbl) |>
        vl_mark_text(align = "left", dx = 4, dy = 10, fontSize = 9.5, opacity = 0.80, clip = TRUE) |>
        vl_encode(x = vl_q("x", scale = x_sc), y = vl_q("y_edge", scale = y_sc), text = vl_text("label"))
    }
  }

  # 3. Main curves
  tt <- list(
    vl_tooltip("x:Q", format = ".4g", title = x_label),
    vl_tooltip("y:Q", format = ".4g", title = y_label)
  )
  if (!is.null(ci_df)) {
    tt <- c(tt, list(
      vl_tooltip("ci_lo:Q", format = ".4g", title = "Lower"),
      vl_tooltip("ci_hi:Q", format = ".4g", title = "Upper")
    ))
  }
  if (has_grp) tt <- c(list(vl_tooltip("group:N", title = group_label)), tt)

  line_enc <- list(x = x_enc, y = y_enc, order = vl_q("pt_order"), tooltip = tt)
  if (has_grp) line_enc$color <- c_enc
  layers[[length(layers) + 1L]] <- do.call(
    vl_encode,
    c(list(vl_chart(plot_df) |> vl_mark_line(strokeWidth = 2.0, clip = TRUE)), line_enc)
  )

  # 4. Optional highlighted points
  if (!is.null(points_df) && is.data.frame(points_df) && nrow(points_df) > 0L) {
    px_col <- intersect(c(x, "x"), names(points_df))[1L]
    py_col <- intersect(c(y, "y"), names(points_df))[1L]
    if (!is.na(px_col) && !is.na(py_col)) {
      px <- as.numeric(points_df[[px_col]])
      py <- as.numeric(points_df[[py_col]])
      pok <- is.finite(px) & is.finite(py)
      if (any(pok)) {
        pdf <- data.frame(x = px[pok], y = py[pok], stringsAsFactors = FALSE)
        p_tt <- list(
          vl_tooltip("x:Q", format = ".4g", title = x_label),
          vl_tooltip("y:Q", format = ".4g", title = y_label)
        )
        p_enc <- list(x = x_enc, y = y_enc, tooltip = p_tt)
        if (has_grp) {
          pg_col <- intersect(c(group[1L], "group"), names(points_df))[1L]
          if (!is.na(pg_col)) {
            pdf$group <- vapply(as.character(points_df[[pg_col]][pok]), .decode_lbl, character(1L), USE.NAMES = FALSE)
            p_enc$color <- c_enc
            p_enc$tooltip <- c(list(vl_tooltip("group:N", title = group_label)), p_tt)
          }
        }
        has_plbl <- "label" %in% names(points_df)
        if (has_plbl) {
          pdf$label <- vapply(as.character(points_df$label[pok]), function(s) {
            if (is.na(s)) "" else .decode_lbl(s)
          }, character(1L), USE.NAMES = FALSE)
          p_enc$tooltip <- c(list(vl_tooltip("label:N", title = "Point")), p_enc$tooltip)
        }
        layers[[length(layers) + 1L]] <- do.call(
          vl_encode,
          c(list(vl_chart(pdf) |> vl_mark_point(filled = TRUE, size = 72, clip = TRUE)), p_enc)
        )
        if (has_plbl && any(nzchar(pdf$label))) {
          layers[[length(layers) + 1L]] <- vl_chart(pdf[nzchar(pdf$label), , drop = FALSE]) |>
            vl_mark_text(align = "left", dx = 6, dy = -6, fontSize = 10, clip = TRUE) |>
            vl_encode(x = x_enc, y = y_enc, text = vl_text("label"))
        }
      }
    }
  }

  chart <- if (length(layers) == 1L) layers[[1L]] else vl_layer(layers)
  if (has_grp && length(layers) > 1L) {
    chart <- chart |> vl_resolve_scale(color = "shared")
    if (isTRUE(show_legend)) {
      chart <- chart |> vl_resolve_legend(color = "shared")
    }
  }
  chart |> vl_properties(width = as.integer(width), height = as.integer(height))
}
