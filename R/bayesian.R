# Signature JASP Bayesian statistical plots (`jaspGraphsNg`).
# Parity with Python `jasp_graphs.bayesian` targeting Vega-Lite v6 & `@jasp/results-ui`.

#' Build JASP's signature Bayes factor probability wheel (`data | H₁` vs `data | H₀`).
#' @export
jg_bf_pizza <- function(bf10, hypothesis = c("two-sided", "greater", "less"), size = 84L) {
  hypothesis <- match.arg(hypothesis)
  probs <- jg_bf_posterior_probs(bf10)
  lbls <- jg_hypothesis_labels(hypothesis)
  df <- data.frame(
    hypothesis = c(paste("data |", lbls[1L]), paste("data |", lbls[2L])),
    prob       = probs,
    order      = c(0L, 1L),
    stringsAsFactors = FALSE
  )
  radius <- max(16L, as.integer(floor(size * 0.44)))
  vl_chart(df) |>
    vl_mark_arc(outerRadius = radius, strokeWidth = 1.0) |>
    vl_encode(
      theta = vl_q("prob", stack = TRUE),
      order = vl_q("order"),
      color = vl_n("hypothesis", title = NULL, legend = vl_legend(orient = "right", labelFontSize = 10, symbolSize = 60)),
      tooltip = list(
        vl_tooltip("hypothesis:N", title = "Evidence"),
        vl_tooltip("prob:Q", format = ".1%", title = "P(H | data)")
      )
    ) |>
    vl_properties(width = as.integer(size), height = as.integer(size))
}

.summary_header <- function(lines, bf10, hypothesis, show_pizza, width) {
  text_df <- data.frame(
    line = as.character(lines),
    row  = seq.int(0L, length.out = length(lines)),
    stringsAsFactors = FALSE
  )
  text_width <- if (isTRUE(show_pizza)) max(180L, as.integer(width) - 190L) else as.integer(width)
  summary <- vl_chart(text_df) |>
    vl_mark_text(align = "left", baseline = "middle", fontSize = 11) |>
    vl_encode(
      x    = vl_value(6),
      y    = vl_o("row", axis = NULL),
      text = vl_n("line")
    ) |>
    vl_properties(width = text_width, height = max(64L, length(lines) * 18L))

  if (!isTRUE(show_pizza)) return(summary)
  pizza <- jg_bf_pizza(bf10, hypothesis = hypothesis, size = 76L)
  vl_hconcat(summary, pizza, spacing = 12L) |> vl_resolve_scale(color = "independent")
}

.add_jeffreys_layers <- function(base_layers, x_max, y_min, y_max, bf_type, hypothesis) {
  th <- jg_jeffreys_thresholds_df(y_min, y_max, bf_type = bf_type, hypothesis = hypothesis)
  out <- base_layers
  if (nrow(th$rules) > 0L) {
    null_df  <- th$rules[th$rules$is_null, , drop = FALSE]
    other_df <- th$rules[!th$rules$is_null, , drop = FALSE]
    if (nrow(other_df) > 0L) {
      out <- c(list(
        vl_chart(other_df) |>
          vl_mark_rule(strokeDash = c(3, 3), opacity = 0.35, strokeWidth = 1.0) |>
          vl_encode(y = vl_q("y"))
      ), out)
    }
    if (nrow(null_df) > 0L) {
      out <- c(list(
        vl_chart(null_df) |>
          vl_mark_rule(opacity = 0.6, strokeWidth = 1.2) |>
          vl_encode(y = vl_q("y"))
      ), out)
    }
  }
  if (nrow(th$labels) > 0L) {
    lbl_df <- th$labels
    lbl_df$x_edge <- rep(as.numeric(x_max), nrow(lbl_df))
    out[[length(out) + 1L]] <- vl_chart(lbl_df) |>
      vl_mark_text(align = "right", baseline = "middle", dx = -4, fontSize = 9.5, opacity = 0.65) |>
      vl_encode(x = vl_q("x_edge"), y = vl_q("y"), text = vl_n("evidence"))
  }
  out
}

.jg_normalize_bayesian_spike <- function(sp, curve_name) {
  if (is.null(sp)) return(NULL)
  if (is.data.frame(sp) || is.list(sp)) {
    sx <- as.numeric(sp$x %||% sp[[1L]])
    sy <- as.numeric(sp$y %||% sp$density %||% sp[[2L]])
    if (length(sx) == 0L || length(sx) != length(sy)) return(NULL)
    ok <- is.finite(sx) & is.finite(sy)
    if (!any(ok)) return(NULL)
    return(data.frame(
      x       = sx[ok],
      y0      = rep(0.0, sum(ok)),
      density = sy[ok],
      curve   = rep(curve_name, sum(ok)),
      stringsAsFactors = FALSE
    ))
  }
  NULL
}

.jg_normalize_extra_curves <- function(extra_curves, x_default) {
  if (is.null(extra_curves)) return(NULL)
  if (is.data.frame(extra_curves)) {
    if (nrow(extra_curves) == 0L) return(NULL)
    xc <- as.numeric(extra_curves$x)
    dc <- as.numeric(extra_curves$density %||% extra_curves$y)
    if (length(xc) != length(dc) || length(xc) == 0L) {
      stop("extra_curves data.frame must contain equal-length 'x' and 'density' (or 'y') columns.", call. = FALSE)
    }
    cc_raw <- if ("curve" %in% names(extra_curves)) {
      extra_curves$curve
    } else if ("series" %in% names(extra_curves)) {
      extra_curves$series
    } else {
      rep("Overlay", length(xc))
    }
    cc <- vapply(as.character(cc_raw), .decode_lbl, character(1L), USE.NAMES = FALSE)
    ok <- is.finite(xc) & is.finite(dc) & !is.na(cc_raw)
    if (!any(ok)) return(NULL)
    return(data.frame(x = xc[ok], density = dc[ok], curve = cc[ok], stringsAsFactors = FALSE))
  }
  if (is.list(extra_curves) && length(extra_curves) > 0L) {
    nms <- names(extra_curves)
    if (is.null(nms)) nms <- paste("Curve", seq_along(extra_curves))
    parts <- list()
    for (i in seq_along(extra_curves)) {
      el <- extra_curves[[i]]
      if (is.null(el)) next
      cname <- .decode_lbl(nms[i])
      if (is.data.frame(el) || is.list(el)) {
        ex <- as.numeric(el$x %||% x_default)
        ed <- as.numeric(el$density %||% el$y %||% if (length(el) >= 2L) el[[2L]] else el[[1L]])
      } else {
        ex <- x_default
        ed <- as.numeric(el)
      }
      if (length(ex) != length(ed) || length(ex) == 0L) next
      ok <- is.finite(ex) & is.finite(ed)
      if (any(ok)) {
        parts[[length(parts) + 1L]] <- data.frame(
          x = ex[ok], density = ed[ok], curve = rep(cname, sum(ok)),
          stringsAsFactors = FALSE
        )
      }
    }
    if (length(parts) > 0L) return(do.call(rbind, parts))
  }
  NULL
}

#' Build JASP's signature Prior and Posterior plot (curves, optional Savage-Dickey dots,
#' optional point-mass spikes, optional extra curve overlays, CrI bar, and optional BF pizza wheel).
#' @export
jg_prior_and_posterior <- function(x, prior_density, posterior_density,
                                   bf10 = NULL,
                                   log_bf10 = NULL,
                                   median = NULL,
                                   ci_lower = NULL,
                                   ci_upper = NULL,
                                   ci_level = 0.95,
                                   prior_at_zero = NULL,
                                   posterior_at_zero = NULL,
                                   null_x = 0.0,
                                   median_prefix = "median",
                                   parameter_label = "Effect size \u03b4",
                                   hypothesis = c("two-sided", "greater", "less"),
                                   bf_type = c("BF10", "BF01", "LogBF10"),
                                   show_pizza = TRUE,
                                   show_savage_dickey = TRUE,
                                   show_cri = TRUE,
                                   width = 480L, height = 300L,
                                   prior_spike = NULL,
                                   posterior_spike = NULL,
                                   extra_curves = NULL) {
  hypothesis <- match.arg(hypothesis)
  bf_type <- match.arg(bf_type)
  parameter_label <- .decode_lbl(parameter_label)

  x_arr <- as.numeric(x)
  prior_arr <- as.numeric(prior_density)
  post_arr <- as.numeric(posterior_density)
  n <- length(x_arr)
  if (n < 2L || length(prior_arr) != n || length(post_arr) != n) {
    stop("x, prior_density, and posterior_density must be same-length vectors of length >= 2", call. = FALSE)
  }

  curves_df <- data.frame(
    x       = c(x_arr, x_arr),
    density = c(prior_arr, post_arr),
    curve   = c(rep("Prior", n), rep("Posterior", n)),
    stringsAsFactors = FALSE
  )

  extra_df <- .jg_normalize_extra_curves(extra_curves, x_arr)
  has_extra <- !is.null(extra_df) && nrow(extra_df) > 0L
  if (has_extra) {
    curves_df <- rbind(curves_df, extra_df)
    curve_order <- unique(c("Posterior", "Prior", unique(extra_df$curve)))
    dash_pal <- list(
      I(list(1, 0)), I(list(6, 4)), I(list(2, 2)),
      I(list(8, 3, 2, 3)), I(list(4, 2)), I(list(10, 4))
    )
    dash_range <- I(lapply(seq_along(curve_order), function(k) {
      dash_pal[[((k - 1L) %% length(dash_pal)) + 1L]]
    }))
  } else {
    curve_order <- c("Posterior", "Prior")
    dash_range <- I(list(I(list(1, 0)), I(list(6, 4))))
  }

  p_sp <- .jg_normalize_bayesian_spike(prior_spike, "Prior")
  q_sp <- .jg_normalize_bayesian_spike(posterior_spike, "Posterior")
  spikes_df <- if (!is.null(p_sp) && !is.null(q_sp)) {
    rbind(p_sp, q_sp)
  } else if (!is.null(p_sp)) {
    p_sp
  } else {
    q_sp
  }

  max_y <- max(c(curves_df$density, if (!is.null(spikes_df)) spikes_df$density, 1e-9), na.rm = TRUE)
  y_top <- max_y * if (isTRUE(show_cri) && !is.null(ci_lower) && !is.null(ci_upper)) 1.22 else 1.10

  dash_enc <- vl_n(
    "curve",
    title = NULL,
    sort  = curve_order,
    scale = vl_scale(
      domain = curve_order,
      range  = dash_range
    )
  )
  color_enc <- vl_n("curve", title = NULL, sort = curve_order)

  lines <- vl_chart(curves_df) |>
    vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
    vl_encode(
      x          = vl_q("x", title = parameter_label),
      y          = vl_q("density", title = "Density", scale = vl_scale(domain = c(0.0, y_top))),
      strokeDash = dash_enc,
      color      = color_enc,
      tooltip = list(
        vl_tooltip("curve:N", title = "Distribution"),
        vl_tooltip("x:Q", format = ".3f", title = parameter_label),
        vl_tooltip("density:Q", format = ".4f", title = "Density")
      )
    )

  layers <- list(lines)

  if (!is.null(spikes_df) && nrow(spikes_df) > 0L) {
    sp_tt <- list(
      vl_tooltip("curve:N", title = "Point Mass"),
      vl_tooltip("x:Q", format = ".3f", title = parameter_label),
      vl_tooltip("density:Q", format = ".4f", title = "Mass / Height")
    )
    layers[[length(layers) + 1L]] <- vl_chart(spikes_df) |>
      vl_mark_rule(strokeWidth = 2.2, clip = TRUE) |>
      vl_encode(
        x          = vl_q("x"),
        y          = vl_q("y0", scale = vl_scale(domain = c(0.0, y_top))),
        y2         = vl_field("density"),
        color      = color_enc,
        strokeDash = dash_enc,
        tooltip    = sp_tt
      )
    layers[[length(layers) + 1L]] <- vl_chart(spikes_df) |>
      vl_mark_point(filled = TRUE, size = 75, clip = TRUE) |>
      vl_encode(
        x       = vl_q("x"),
        y       = vl_q("density"),
        color   = color_enc,
        tooltip = sp_tt
      )
  }

  if (isTRUE(show_savage_dickey)) {
    nx <- as.numeric(null_x)[1L]
    p0 <- prior_at_zero
    q0 <- posterior_at_zero
    if (is.null(p0) && min(x_arr) <= nx && max(x_arr) >= nx) p0 <- stats::approx(x_arr, prior_arr, xout = nx)$y
    if (is.null(q0) && min(x_arr) <= nx && max(x_arr) >= nx) q0 <- stats::approx(x_arr, post_arr, xout = nx)$y
    if (!is.null(p0) && !is.null(q0) && is.finite(p0) && is.finite(q0)) {
      null_lbl <- if (nx == 0.0) "0" else sprintf("%g", nx)
      sd_df <- data.frame(
        x       = c(nx, nx),
        density = c(p0, q0),
        point   = c(paste("Prior at", null_lbl), paste("Posterior at", null_lbl)),
        stringsAsFactors = FALSE
      )
      layers[[length(layers) + 1L]] <- vl_chart(sd_df) |>
        vl_mark_point(size = 75, filled = TRUE, strokeWidth = 1.5, clip = TRUE) |>
        vl_encode(
          x     = vl_q("x"),
          y     = vl_q("density"),
          shape = vl_n("point", legend = NULL),
          tooltip = list(
            vl_tooltip("point:N", title = "Savage\u2013Dickey"),
            vl_tooltip("density:Q", format = ".4f", title = "Density")
          )
        )
    }
  }

  if (isTRUE(show_cri) && !is.null(ci_lower) && !is.null(ci_upper)) {
    bar_y <- max_y * 1.12
    ci_pct <- as.integer(round(ci_level * 100))
    ci_df <- data.frame(lo = as.numeric(ci_lower), hi = as.numeric(ci_upper), y = bar_y)
    layers[[length(layers) + 1L]] <- vl_chart(ci_df) |>
      vl_mark_rule(strokeWidth = 2.0, clip = TRUE) |>
      vl_encode(x = vl_q("lo"), x2 = vl_field("hi"), y = vl_q("y"))

    ticks_df <- data.frame(
      x     = c(as.numeric(ci_lower), as.numeric(ci_upper)),
      y     = c(bar_y, bar_y),
      label = c(sprintf("%d%% CI Lower", ci_pct), sprintf("%d%% CI Upper", ci_pct)),
      stringsAsFactors = FALSE
    )
    layers[[length(layers) + 1L]] <- vl_chart(ticks_df) |>
      vl_mark_tick(thickness = 2.0, size = 10, orient = "vertical", clip = TRUE) |>
      vl_encode(
        x = vl_q("x"), y = vl_q("y"),
        tooltip = list(vl_tooltip("label:N"), vl_tooltip("x:Q", format = ".3f", title = "Value"))
      )

    if (!is.null(median)) {
      med_df <- data.frame(x = as.numeric(median), y = bar_y, label = "Posterior Median", stringsAsFactors = FALSE)
      layers[[length(layers) + 1L]] <- vl_chart(med_df) |>
        vl_mark_point(filled = TRUE, size = 65, clip = TRUE) |>
        vl_encode(
          x = vl_q("x"), y = vl_q("y"),
          tooltip = list(vl_tooltip("label:N"), vl_tooltip("x:Q", format = ".3f", title = "Median"))
        )
    }
  }

  main_chart <- vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))

  has_bf <- !is.null(bf10) && length(bf10) >= 1L && !is.na(as.numeric(bf10)[1L])
  if (!has_bf) {
    if (!isTRUE(show_cri) || is.null(median)) return(main_chart)
    mp <- as.character(median_prefix)[1L]
    cri_line <- if (!is.null(ci_lower) && !is.null(ci_upper)) {
      ci_pct <- as.integer(round(ci_level * 100))
      sprintf("%s = %.3f, %d%% CI: [%.3f, %.3f]",
              mp, as.numeric(median), ci_pct, as.numeric(ci_lower), as.numeric(ci_upper))
    } else {
      sprintf("%s = %.3f", mp, as.numeric(median))
    }
    header <- .summary_header(cri_line, bf10 = NULL, hypothesis = hypothesis,
                              show_pizza = FALSE, width = width)
    return(
      vl_vconcat(header, main_chart, spacing = 6L) |>
        vl_resolve_scale(color = "shared", strokeDash = "shared") |>
        vl_resolve_legend(color = "shared", strokeDash = "shared")
    )
  }

  if (!isTRUE(show_pizza) && !isTRUE(show_cri)) return(main_chart)

  sym <- jg_bf_symbol(bf_type, hypothesis)
  lines_text <- sprintf("%s = %s  (%s)", sym, jg_format_bf_text(bf10, bf_type, log_bf10 = log_bf10),
                        jg_jeffreys_evidence_label(bf10, hypothesis))
  if (bf_type == "BF10") {
    lines_text <- c(lines_text, sprintf("%s = %s", jg_bf_symbol("BF01", hypothesis),
                                        jg_format_bf_text(bf10, "BF01", log_bf10 = log_bf10)))
  }
  if (isTRUE(show_cri) && !is.null(median)) {
    mp <- as.character(median_prefix)[1L]
    if (!is.null(ci_lower) && !is.null(ci_upper)) {
      ci_pct <- as.integer(round(ci_level * 100))
      lines_text <- c(lines_text, sprintf("%s = %.3f, %d%% CI: [%.3f, %.3f]",
                                          mp, as.numeric(median), ci_pct, as.numeric(ci_lower), as.numeric(ci_upper)))
    } else {
      lines_text <- c(lines_text, sprintf("%s = %.3f", mp, as.numeric(median)))
    }
  }

  header <- .summary_header(lines_text, bf10 = bf10, hypothesis = hypothesis,
                            show_pizza = show_pizza, width = width)
  vl_vconcat(header, main_chart, spacing = 6L) |>
    vl_resolve_scale(color = "independent", shape = "independent", strokeDash = "independent")
}

#' Build JASP's signature Bayes Factor Robustness Check plot (curve + markers + Jeffreys bands).
#' @export
jg_bf_robustness <- function(rscale, bf10,
                             log_bf10 = NULL,
                             user_rscale = sqrt(0.5),
                             user_bf10 = NULL,
                             user_log_bf10 = NULL,
                             hypothesis = c("two-sided", "greater", "less"),
                             bf_type = c("BF10", "BF01", "LogBF10"),
                             show_evidence_bands = TRUE,
                             show_max_bf = TRUE,
                             show_pizza = TRUE,
                             width = 480L, height = 320L) {
  hypothesis <- match.arg(hypothesis)
  bf_type <- match.arg(bf_type)

  r_arr <- as.numeric(rscale)
  bf_arr <- as.numeric(bf10)
  if (length(r_arr) != length(bf_arr) || length(r_arr) < 2L) {
    stop("rscale and bf10 must be same-length vectors of length >= 2", call. = FALSE)
  }
  ord <- order(r_arr)
  r_arr <- r_arr[ord]
  bf_arr <- bf_arr[ord]
  log_arr <- if (!is.null(log_bf10)) as.numeric(log_bf10)[ord] else NULL

  plot_bf_type <- bf_type
  y_vals <- vapply(seq_along(bf_arr), function(i) {
    jg_bf_display_value(bf_arr[i], bf_type = plot_bf_type,
                        log_bf10 = if (!is.null(log_arr)) log_arr[i] else NULL)
  }, numeric(1L))
  if (plot_bf_type != "LogBF10" && any(!is.finite(y_vals) | y_vals <= 0) && !is.null(log_arr)) {
    plot_bf_type <- "LogBF10"
    y_vals <- log_arr
  }

  curve_df <- data.frame(
    rscale = r_arr,
    y      = y_vals,
    bf10   = ifelse(is.finite(bf_arr), bf_arr, NA_real_)
  )
  y_title <- jg_bf_symbol(plot_bf_type, hypothesis)
  y_scale <- if (plot_bf_type == "LogBF10") vl_scale(type = "linear") else vl_scale(type = "log")

  line <- vl_chart(curve_df) |>
    vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
    vl_encode(
      x = vl_q("rscale", title = "Cauchy prior width r"),
      y = vl_q("y", title = y_title, scale = y_scale),
      tooltip = list(
        vl_tooltip("rscale:Q", format = ".3f", title = "r"),
        vl_tooltip("y:Q", format = ".3f", title = y_title)
      )
    )

  m_labels <- c("User prior", "Wide (r = 1)", "Ultrawide (r = \u221a2)")
  m_targets <- c(as.numeric(user_rscale), 1.0, sqrt(2.0))
  m_idx <- vapply(m_targets, function(tr) which.min(abs(r_arr - tr)), integer(1L))
  if (isTRUE(show_max_bf)) {
    metric_arr <- if (!is.null(log_arr)) log_arr else bf_arr
    best_i <- if (bf_type == "BF01") which.min(metric_arr) else which.max(metric_arr)
    max_sym <- jg_bf_symbol(if (bf_type == "BF01") "BF01" else "BF10", hypothesis)
    m_labels <- c(m_labels, sprintf("Max %s (r = %.3f)", max_sym, r_arr[best_i]))
    m_idx <- c(m_idx, best_i)
  }

  markers_df <- data.frame(
    label  = m_labels,
    rscale = r_arr[m_idx],
    y      = y_vals[m_idx],
    stringsAsFactors = FALSE
  )
  pts <- vl_chart(markers_df) |>
    vl_mark_point(filled = TRUE, size = 90, clip = TRUE) |>
    vl_encode(
      x     = vl_q("rscale"),
      y     = vl_q("y"),
      color = vl_n("label", title = "Prior"),
      shape = vl_n("label", title = "Prior"),
      tooltip = list(
        vl_tooltip("label:N", title = "Marker"),
        vl_tooltip("rscale:Q", format = ".3f", title = "r"),
        vl_tooltip("y:Q", format = ".3f", title = y_title)
      )
    )

  layers <- list(line, pts)
  if (isTRUE(show_evidence_bands)) {
    null_y <- if (plot_bf_type == "LogBF10") 0.0 else 1.0
    layers <- .add_jeffreys_layers(
      layers,
      x_max = max(r_arr),
      y_min = min(min(y_vals), null_y),
      y_max = max(max(y_vals), null_y),
      bf_type = plot_bf_type,
      hypothesis = hypothesis
    )
  }

  main_chart <- vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
  if (!isTRUE(show_pizza)) return(main_chart)

  ui <- which.min(abs(r_arr - as.numeric(user_rscale)))
  ref_bf10 <- if (!is.null(user_bf10)) as.numeric(user_bf10) else bf_arr[ui]
  ref_lbf  <- if (!is.null(user_log_bf10)) as.numeric(user_log_bf10) else if (!is.null(log_arr)) log_arr[ui] else NULL
  hdr_sym  <- jg_bf_symbol(bf_type, hypothesis)
  header <- .summary_header(
    c(
      sprintf("User prior (r = %.3f): %s = %s", as.numeric(user_rscale), hdr_sym,
              jg_format_bf_text(ref_bf10, bf_type, log_bf10 = ref_lbf)),
      jg_jeffreys_evidence_label(ref_bf10, hypothesis)
    ),
    bf10 = ref_bf10, hypothesis = hypothesis, show_pizza = TRUE, width = width
  )
  vl_vconcat(header, main_chart, spacing = 6L) |>
    vl_resolve_scale(color = "independent", shape = "independent")
}

#' Build JASP's signature Sequential Analysis plot (cumulative BF + Jeffreys bands + pizza wheel).
#' @export
jg_bf_sequential <- function(n, bf10,
                             log_bf10 = NULL,
                             hypothesis = c("two-sided", "greater", "less"),
                             bf_type = c("BF10", "BF01", "LogBF10"),
                             robustness_curves = NULL,
                             show_evidence_bands = TRUE,
                             show_pizza = TRUE,
                             width = 480L, height = 320L) {
  hypothesis <- match.arg(hypothesis)
  bf_type <- match.arg(bf_type)

  n_arr <- as.integer(n)
  bf_arr <- as.numeric(bf10)
  if (length(n_arr) != length(bf_arr) || length(n_arr) < 1L) {
    stop("n and bf10 must be same-length non-empty vectors", call. = FALSE)
  }
  log_arr <- if (!is.null(log_bf10)) as.numeric(log_bf10) else NULL

  plot_bf_type <- bf_type
  y_vals <- vapply(seq_along(bf_arr), function(i) {
    jg_bf_display_value(bf_arr[i], bf_type = plot_bf_type,
                        log_bf10 = if (!is.null(log_arr)) log_arr[i] else NULL)
  }, numeric(1L))
  if (plot_bf_type != "LogBF10" && any(!is.finite(y_vals) | y_vals <= 0) && !is.null(log_arr)) {
    plot_bf_type <- "LogBF10"
    y_vals <- log_arr
  }

  y_title <- jg_bf_symbol(plot_bf_type, hypothesis)
  y_scale <- if (plot_bf_type == "LogBF10") vl_scale(type = "linear") else vl_scale(type = "log")

  all_y <- y_vals
  all_n <- n_arr
  has_rob <- !is.null(robustness_curves) && is.list(robustness_curves) && length(robustness_curves) > 0L
  if (has_rob) {
    parts <- list(data.frame(n = n_arr, y = y_vals, prior = "User prior", stringsAsFactors = FALSE))
    for (nm in names(robustness_curves)) {
      rc <- robustness_curves[[nm]]
      if (is.null(rc) || length(rc$n) < 1L) next
      rc_n <- as.integer(rc$n)
      rc_bf <- as.numeric(rc$bf10)
      rc_lbf <- if (!is.null(rc$log_bf10)) as.numeric(rc$log_bf10) else NULL
      rc_y <- vapply(seq_along(rc_bf), function(i) {
        jg_bf_display_value(rc_bf[i], bf_type = plot_bf_type,
                            log_bf10 = if (!is.null(rc_lbf)) rc_lbf[i] else NULL)
      }, numeric(1L))
      parts[[length(parts) + 1L]] <- data.frame(n = rc_n, y = rc_y, prior = nm, stringsAsFactors = FALSE)
      all_y <- c(all_y, rc_y)
      all_n <- c(all_n, rc_n)
    }
    seq_df <- do.call(rbind, parts)
    line <- vl_chart(seq_df) |>
      vl_mark_line(point = length(n_arr) <= 80L, strokeWidth = 2.0, clip = TRUE) |>
      vl_encode(
        x          = vl_q("n", title = "n"),
        y          = vl_q("y", title = y_title, scale = y_scale),
        color      = vl_n("prior", title = "Prior"),
        strokeDash = vl_n("prior", title = "Prior"),
        tooltip = list(
          vl_tooltip("prior:N", title = "Prior"),
          vl_tooltip("n:Q", title = "n"),
          vl_tooltip("y:Q", format = ".3f", title = y_title)
        )
      )
  } else {
    seq_df <- data.frame(n = n_arr, y = y_vals)
    line <- vl_chart(seq_df) |>
      vl_mark_line(point = length(n_arr) <= 80L, strokeWidth = 2.0, clip = TRUE) |>
      vl_encode(
        x = vl_q("n", title = "n"),
        y = vl_q("y", title = y_title, scale = y_scale),
        tooltip = list(
          vl_tooltip("n:Q", title = "n"),
          vl_tooltip("y:Q", format = ".3f", title = y_title)
        )
      )
  }

  layers <- list(line)
  if (isTRUE(show_evidence_bands)) {
    null_y <- if (plot_bf_type == "LogBF10") 0.0 else 1.0
    fin_y <- all_y[is.finite(all_y)]
    layers <- .add_jeffreys_layers(
      layers,
      x_max = max(all_n),
      y_min = min(min(fin_y), null_y),
      y_max = max(max(fin_y), null_y),
      bf_type = plot_bf_type,
      hypothesis = hypothesis
    )
  }

  main_chart <- vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
  if (!isTRUE(show_pizza)) return(main_chart)

  last_i <- length(bf_arr)
  final_bf10 <- bf_arr[last_i]
  final_lbf  <- if (!is.null(log_arr)) log_arr[last_i] else NULL
  hdr_sym    <- jg_bf_symbol(bf_type, hypothesis)
  header <- .summary_header(
    c(
      sprintf("Final (n = %d): %s = %s", n_arr[last_i], hdr_sym,
              jg_format_bf_text(final_bf10, bf_type, log_bf10 = final_lbf)),
      jg_jeffreys_evidence_label(final_bf10, hypothesis)
    ),
    bf10 = final_bf10, hypothesis = hypothesis, show_pizza = TRUE, width = width
  )
  if (has_rob) {
    return(
      vl_vconcat(header, main_chart, spacing = 6L) |>
        vl_resolve_scale(color = "independent", strokeDash = "independent")
    )
  }
  vl_vconcat(header, main_chart, spacing = 6L) |>
    vl_resolve_scale(color = "independent")
}

#' Build a theme-free marginal / model-averaged posterior density chart with CrI bar & point estimate.
#' 1:1 parity with Python `jasp_graphs.marginal_posterior`.
#' @export
jg_marginal_posterior <- function(x, density,
                                  point_estimate = NULL,
                                  point_label = "Median",
                                  ci_lower = NULL,
                                  ci_upper = NULL,
                                  ci_level = 0.95,
                                  zero_line = TRUE,
                                  reference_value = 0.0,
                                  parameter_label = "Parameter",
                                  y_label = "Posterior Density",
                                  x_domain = NULL,
                                  width = 460L, height = 300L) {
  x_arr <- as.numeric(x)
  d_arr <- as.numeric(density)
  if (length(x_arr) != length(d_arr) || length(x_arr) < 2L) {
    stop("x and density must be equal length with >= 2 points", call. = FALSE)
  }
  ok <- is.finite(x_arr) & is.finite(d_arr)
  x_arr <- x_arr[ok]
  d_arr <- d_arr[ok]
  if (length(x_arr) < 2L) stop("jg_marginal_posterior requires at least 2 finite points", call. = FALSE)

  parameter_label <- .decode_lbl(parameter_label)
  y_label <- .decode_lbl(y_label)
  point_label <- .decode_lbl(point_label)

  peak_y <- max(d_arr)
  if (!is.finite(peak_y) || peak_y <= 0) peak_y <- 1.0

  x_scale <- if (!is.null(x_domain) && length(x_domain) == 2L) {
    vl_scale(domain = as.numeric(x_domain), zero = FALSE)
  } else {
    vl_scale(zero = FALSE)
  }
  x_enc <- vl_q("x", title = parameter_label, scale = x_scale)
  y_enc <- vl_q("density", title = y_label, scale = vl_scale(zero = TRUE))

  df <- data.frame(x = x_arr, density = d_arr)
  layers <- list(
    vl_chart(df) |>
      vl_mark_area(opacity = 0.28, clip = TRUE) |>
      vl_encode(x = x_enc, y = y_enc),
    vl_chart(df) |>
      vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
      vl_encode(
        x = x_enc,
        y = y_enc,
        tooltip = list(
          vl_tooltip("x:Q", format = ".4f", title = parameter_label),
          vl_tooltip("density:Q", format = ".4f", title = y_label)
        )
      )
  )

  if (isTRUE(zero_line) && is.finite(as.numeric(reference_value)[1L])) {
    layers[[length(layers) + 1L]] <- vl_chart(data.frame(x = as.numeric(reference_value)[1L])) |>
      vl_mark_rule(strokeDash = c(5, 4), opacity = 0.65, strokeWidth = 1.2, clip = TRUE) |>
      vl_encode(x = vl_q("x", scale = x_scale))
  }

  ci_y <- peak_y * 1.06
  ci_pct <- if (ci_level <= 1.0) as.integer(round(ci_level * 100)) else as.integer(round(ci_level))
  if (!is.null(ci_lower) && !is.null(ci_upper) &&
      is.finite(as.numeric(ci_lower)[1L]) && is.finite(as.numeric(ci_upper)[1L])) {
    ci_df <- data.frame(x = as.numeric(ci_lower)[1L], x2 = as.numeric(ci_upper)[1L], y = ci_y)
    layers[[length(layers) + 1L]] <- vl_chart(ci_df) |>
      vl_mark_rule(strokeWidth = 2.2, clip = TRUE) |>
      vl_encode(
        x  = vl_q("x", scale = x_scale),
        x2 = vl_field("x2"),
        y  = vl_q("y"),
        tooltip = list(
          vl_tooltip("x:Q", format = ".4f", title = sprintf("%d%% CrI Lower", ci_pct)),
          vl_tooltip("x2:Q", format = ".4f", title = sprintf("%d%% CrI Upper", ci_pct))
        )
      )
  }

  if (!is.null(point_estimate) && is.finite(as.numeric(point_estimate)[1L])) {
    pt_df <- data.frame(x = as.numeric(point_estimate)[1L], y = ci_y)
    layers[[length(layers) + 1L]] <- vl_chart(pt_df) |>
      vl_mark_point(filled = TRUE, size = 75, clip = TRUE) |>
      vl_encode(
        x = vl_q("x", scale = x_scale),
        y = vl_q("y"),
        tooltip = list(vl_tooltip("x:Q", format = ".4f", title = point_label))
      )
  }

  vl_layer(layers) |> vl_properties(width = as.integer(width), height = as.integer(height))
}
