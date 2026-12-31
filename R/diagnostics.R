# Standard diagnostic, model-evaluation, and specialized module charts (`jaspGraphsNg`).
# 1:1 parity with Python `jasp-graphs`:
#   jg_heatmap, jg_residuals_plot, jg_roc_curve, jg_scree_plot, jg_forest_plot,
#   jg_trace_plot, jg_likert, jg_pareto, jg_pie, jg_correlation_matrix.

.fmt_num_spec <- function(v, value_format = ".2f") {
  if (!is.finite(v)) return("")
  # Convert Python-style format spec (".2f", ".3g", ".1%", "d") to sprintf
  vf <- as.character(value_format)[1L]
  if (grepl("^\\.?[0-9]*%$", vf)) {
    prec <- sub("^\\.?([0-9]*)%$", "\\1", vf)
    p <- if (nzchar(prec)) as.integer(prec) else 1L
    return(sprintf(paste0("%.", p, "f%%"), v * 100.0))
  }
  fmt <- if (startsWith(vf, "%")) vf else paste0("%", vf)
  tryCatch(sprintf(fmt, v), error = function(e) sprintf("%.2f", v))
}

#' Build a theme-free matrix heatmap for correlations, contingency tables, loadings, or BF robustness grids.
#' Supports adaptive domain, optional log10 diverging color scale, and contrast-safe auto text color.
#' @export
jg_heatmap <- function(row_labels, col_labels, values,
                       value_label = "Value",
                       x_label = "",
                       y_label = "",
                       annotate = TRUE,
                       value_format = ".2f",
                       color_scheme = "redblue",
                       domain_mid = 0.0,
                       domain = NULL,
                       log_scale = FALSE,
                       auto_text_color = TRUE,
                       font_size = 11L,
                       width = 440L, height = 360L) {
  r_labels <- vapply(as.character(row_labels), .decode_lbl, character(1L), USE.NAMES = FALSE)
  c_labels <- vapply(as.character(col_labels), .decode_lbl, character(1L), USE.NAMES = FALSE)
  nr <- length(r_labels)
  nc <- length(c_labels)
  if (nr == 0L || nc == 0L) stop("jg_heatmap requires non-empty row_labels and col_labels", call. = FALSE)

  if (is.matrix(values)) {
    mat <- matrix(as.numeric(values), nrow = nrow(values), ncol = ncol(values))
    if (nrow(mat) != nr || ncol(mat) != nc) {
      stop(sprintf("values matrix dim (%d x %d) != (%d x %d)", nrow(mat), ncol(mat), nr, nc), call. = FALSE)
    }
  } else {
    vec <- as.numeric(values)
    if (length(vec) != nr * nc) {
      stop(sprintf("values length %d != %d * %d", length(vec), nr, nc), call. = FALSE)
    }
    mat <- matrix(vec, nrow = nr, ncol = nc, byrow = TRUE)
  }

  value_label <- .decode_lbl(value_label)
  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)

  plot_mat <- if (isTRUE(log_scale)) {
    ifelse(is.finite(mat) & mat > 0, log10(pmax(mat, 1e-300)), NA_real_)
  } else {
    mat
  }
  fin_plot <- plot_mat[is.finite(plot_mat)]
  if (!is.null(domain) && length(domain) == 2L) {
    d_lo <- as.numeric(domain[1L])
    d_hi <- as.numeric(domain[2L])
    if (isTRUE(log_scale) && d_lo > 0 && d_hi > 0) {
      d_lo <- log10(d_lo)
      d_hi <- log10(d_hi)
    }
  } else if (length(fin_plot) > 0L) {
    d_lo <- min(fin_plot)
    d_hi <- max(fin_plot)
  } else {
    d_lo <- 0.0
    d_hi <- 1.0
  }

  scale_args <- list(scheme = color_scheme)
  eff_mid <- NULL
  if (!is.null(domain) && length(domain) == 2L) {
    scale_args$domain <- c(d_lo, d_hi)
    if (!is.null(domain_mid) && is.finite(domain_mid)) {
      mv <- if (isTRUE(log_scale) && domain_mid > 0) log10(domain_mid) else as.numeric(domain_mid)
      if (d_lo < mv && mv < d_hi) {
        scale_args$domainMid <- mv
        eff_mid <- mv
      }
    }
  } else if (!is.null(domain_mid) && is.finite(domain_mid)) {
    mv <- if (isTRUE(log_scale)) 0.0 else as.numeric(domain_mid)
    if (length(fin_plot) > 0L && d_lo < mv && mv < d_hi) {
      scale_args$domainMid <- mv
      eff_mid <- mv
    }
  }

  tile_txt_col <- function(pv) {
    if (!is.finite(pv)) return("#0f172a")
    span <- d_hi - d_lo
    if (!is.finite(span) || span <= 0) return("#0f172a")
    if (!is.null(eff_mid)) {
      half <- max(abs(d_hi - eff_mid), abs(eff_mid - d_lo), 1e-12)
      return(if (abs(pv - eff_mid) / half >= 0.58) "#ffffff" else "#0f172a")
    }
    rel <- (pv - d_lo) / span
    if (rel >= 0.62) "#ffffff" else "#0f172a"
  }

  n_tot <- nr * nc
  row_v <- character(n_tot)
  col_v <- character(n_tot)
  val_v <- numeric(n_tot)
  pv_v  <- numeric(n_tot)
  txt_v <- character(n_tot)
  tc_v  <- character(n_tot)
  k <- 1L
  for (ri in seq_len(nr)) {
    for (ci in seq_len(nc)) {
      v <- mat[ri, ci]
      pv <- plot_mat[ri, ci]
      row_v[k] <- r_labels[ri]
      col_v[k] <- c_labels[ci]
      if (is.finite(v) && is.finite(pv)) {
        val_v[k] <- v
        pv_v[k]  <- pv
        txt_v[k] <- .fmt_num_spec(v, value_format)
        tc_v[k]  <- tile_txt_col(pv)
      } else {
        val_v[k] <- NA_real_
        pv_v[k]  <- NA_real_
        txt_v[k] <- ""
        tc_v[k]  <- "#0f172a"
      }
      k <- k + 1L
    }
  }

  df <- data.frame(
    row        = row_v,
    col        = col_v,
    value      = val_v,
    plot_val   = pv_v,
    text       = txt_v,
    text_color = tc_v,
    stringsAsFactors = FALSE
  )

  x_enc <- vl_n("col", title = if (nzchar(x_label)) x_label else NULL, sort = c_labels)
  y_enc <- vl_n("row", title = if (nzchar(y_label)) y_label else NULL, sort = r_labels)
  c_title <- if (isTRUE(log_scale)) sprintf("log\u2081\u2080(%s)", value_label) else value_label

  tiles <- vl_chart(df) |>
    vl_mark_rect() |>
    vl_encode(
      x     = x_enc,
      y     = y_enc,
      color = vl_q("plot_val", title = c_title, scale = do.call(vl_scale, scale_args)),
      tooltip = list(
        vl_tooltip("row:N", title = if (nzchar(y_label)) y_label else "Row"),
        vl_tooltip("col:N", title = if (nzchar(x_label)) x_label else "Column"),
        vl_tooltip("value:Q", format = value_format, title = value_label)
      )
    )

  if (!isTRUE(annotate)) {
    return(tiles |> vl_properties(width = as.integer(width), height = as.integer(height)))
  }

  if (isTRUE(auto_text_color)) {
    labels <- vl_chart(df) |>
      vl_mark_text(baseline = "middle", fontSize = as.integer(font_size)) |>
      vl_encode(
        x     = x_enc,
        y     = y_enc,
        text  = vl_text("text"),
        color = vl_field("text_color", type = "nominal", scale = NULL, legend = NULL)
      )
    return(
      vl_layer(tiles, labels) |>
        vl_resolve_scale(color = "independent") |>
        vl_properties(width = as.integer(width), height = as.integer(height))
    )
  }

  labels <- vl_chart(df) |>
    vl_mark_text(baseline = "middle", fontSize = as.integer(font_size)) |>
    vl_encode(x = x_enc, y = y_enc, text = vl_text("text"))
  vl_layer(tiles, labels) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a Residuals vs. Fitted diagnostic scatter plot with optional smoother and `_row_id` selection.
#' @export
jg_residuals_plot <- function(fitted, residuals,
                              row_ids = NULL,
                              x_label = "Predicted Value",
                              y_label = "Residuals",
                              add_smooth = TRUE,
                              zero_line = TRUE,
                              selectable = TRUE,
                              width = 460L, height = 320L) {
  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)
  x_arr <- as.numeric(fitted)
  y_arr <- as.numeric(residuals)
  if (length(x_arr) != length(y_arr) || length(x_arr) == 0L) {
    stop("fitted and residuals must be non-empty and equal length", call. = FALSE)
  }
  rids <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length.out = length(x_arr))
  if (length(rids) != length(x_arr)) stop("row_ids must match fitted length", call. = FALSE)

  ok <- is.finite(x_arr) & is.finite(y_arr)
  xc <- x_arr[ok]
  yc <- y_arr[ok]
  rids_c <- rids[ok]
  if (length(xc) == 0L) stop("jg_residuals_plot requires at least one finite pair", call. = FALSE)

  pt_df <- if (isTRUE(selectable)) {
    data.frame(`_row_id` = rids_c, fitted = xc, residual = yc, check.names = FALSE)
  } else {
    data.frame(fitted = xc, residual = yc, check.names = FALSE)
  }
  x_enc <- vl_q("fitted", title = x_label, scale = vl_scale(zero = FALSE))
  y_enc <- vl_q("residual", title = y_label, scale = vl_scale(zero = FALSE))
  tt <- list(
    vl_tooltip("fitted:Q", format = ".3f", title = x_label),
    vl_tooltip("residual:Q", format = ".3f", title = y_label)
  )
  if (isTRUE(selectable)) {
    tt <- c(list(vl_tooltip("_row_id:Q", title = "Row")), tt)
    pts <- vl_chart(pt_df) |>
      vl_mark_circle(clip = TRUE) |>
      vl_encode(
        x       = x_enc,
        y       = y_enc,
        opacity = vl_cond("jasp_select", 0.90, 0.25),
        size    = vl_cond("jasp_select", 65, 36),
        tooltip = tt
      ) |>
      vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
  } else {
    pts <- vl_chart(pt_df) |>
      vl_mark_circle(size = 42, opacity = 0.75, clip = TRUE) |>
      vl_encode(x = x_enc, y = y_enc, tooltip = tt)
  }

  layers <- list()
  if (isTRUE(zero_line)) {
    layers[[length(layers) + 1L]] <- vl_chart(data.frame(y = 0.0)) |>
      vl_mark_rule(strokeDash = c(5, 4), opacity = 0.65, strokeWidth = 1.2) |>
      vl_encode(y = vl_q("y", title = y_label))
  }
  layers[[length(layers) + 1L]] <- pts

  if (isTRUE(add_smooth) && length(xc) >= 4L && (max(xc) - min(xc)) > 0) {
    span <- max(xc) - min(xc)
    bw <- max(span * 0.25, 1e-9)
    grid <- seq(min(xc), max(xc), length.out = 60L)
    ys <- vapply(grid, function(g) {
      w <- exp(-0.5 * ((g - xc) / bw)^2)
      sum(w * yc) / max(sum(w), 1e-12)
    }, numeric(1L))
    sm_df <- data.frame(fitted = grid, residual = ys)
    layers[[length(layers) + 1L]] <- vl_chart(sm_df) |>
      vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
      vl_encode(x = x_enc, y = y_enc)
  }

  chart <- if (length(layers) == 1L) layers[[1L]] else vl_layer(layers)
  chart |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a theme-free ROC (or Precision-Recall) curve with optional chance diagonal/baseline,
#' AUC annotation, and marked optimal threshold points.
#' @export
jg_roc_curve <- function(fpr = NULL, tpr = NULL,
                         curves = NULL,
                         x_label = NULL,
                         y_label = NULL,
                         diagonal = TRUE,
                         width = 420L, height = 340L,
                         auc = NULL,
                         thresholds_df = NULL,
                         mode = c("roc", "pr"),
                         legend_title = "Model") {
  mode <- match.arg(mode)
  leg_title <- if (is.null(legend_title)) NULL else .decode_lbl(legend_title)
  if (is.null(x_label)) {
    x_label <- if (identical(mode, "pr")) "Recall" else "1 - Specificity (False Positive Rate)"
  }
  if (is.null(y_label)) {
    y_label <- if (identical(mode, "pr")) "Precision" else "Sensitivity (True Positive Rate)"
  }
  x_label <- .decode_lbl(x_label)
  y_label <- .decode_lbl(y_label)
  metric_lbl <- if (identical(mode, "pr")) "PR-AUC" else "AUC"

  parts <- list()
  multi <- FALSE
  curve_label_map <- character(0)
  single_auc <- NULL

  if (!is.null(curves) && is.list(curves) && length(curves) > 0L) {
    cnms <- names(curves)
    if (is.null(cnms)) cnms <- paste0("Curve ", seq_along(curves))
    cnms_dec <- vapply(cnms, .decode_lbl, character(1L), USE.NAMES = FALSE)
    multi <- length(curves) > 1L

    auc_vals <- rep(NA_real_, length(curves))
    if (!is.null(auc) && length(auc) > 0L) {
      auc_num <- as.numeric(auc)
      if (!is.null(names(auc))) {
        anms <- vapply(names(auc), .decode_lbl, character(1L), USE.NAMES = FALSE)
        for (i in seq_along(curves)) {
          mi <- match(cnms_dec[i], anms)
          if (is.na(mi)) mi <- match(cnms[i], names(auc))
          if (!is.na(mi) && is.finite(auc_num[mi])) auc_vals[i] <- auc_num[mi]
        }
      } else if (length(auc_num) == length(curves)) {
        auc_vals <- auc_num
      } else if (length(auc_num) == 1L && !multi) {
        auc_vals[1L] <- auc_num[1L]
      }
    }

    for (i in seq_along(curves)) {
      cobj <- curves[[i]]
      xa <- as.numeric(cobj$x %||% cobj$fpr %||% cobj$recall %||% cobj[[1L]])
      ya <- as.numeric(cobj$y %||% cobj$tpr %||% cobj$precision %||% cobj[[2L]])
      if (length(xa) != length(ya) || length(xa) == 0L) {
        stop(sprintf("ROC curve '%s' must have equal non-empty x/y vectors", cnms[i]), call. = FALSE)
      }
      disp_nm <- if (isTRUE(multi) && is.finite(auc_vals[i])) {
        sprintf("%s (%s = %.3f)", cnms_dec[i], metric_lbl, auc_vals[i])
      } else {
        cnms_dec[i]
      }
      curve_label_map[cnms[i]] <- disp_nm
      curve_label_map[cnms_dec[i]] <- disp_nm
      if (!multi && is.finite(auc_vals[i])) single_auc <- auc_vals[i]
      ok <- is.finite(xa) & is.finite(ya)
      if (any(ok)) {
        parts[[length(parts) + 1L]] <- data.frame(
          curve = rep(disp_nm, sum(ok)),
          x     = xa[ok],
          y     = ya[ok],
          order = seq_len(sum(ok)),
          stringsAsFactors = FALSE
        )
      }
    }
  } else if (!is.null(fpr) && !is.null(tpr)) {
    xa <- as.numeric(fpr)
    ya <- as.numeric(tpr)
    if (length(xa) != length(ya) || length(xa) == 0L) {
      stop("fpr and tpr must be non-empty and equal length", call. = FALSE)
    }
    if (!is.null(auc) && length(auc) >= 1L && is.finite(as.numeric(auc)[1L])) {
      single_auc <- as.numeric(auc)[1L]
    }
    ok <- is.finite(xa) & is.finite(ya)
    if (any(ok)) {
      parts[[1L]] <- data.frame(
        curve = rep(if (identical(mode, "pr")) "PR" else "ROC", sum(ok)),
        x     = xa[ok],
        y     = ya[ok],
        order = seq_len(sum(ok)),
        stringsAsFactors = FALSE
      )
    }
  } else {
    stop("Provide either (fpr, tpr) or curves = list(name = list(x = ..., y = ...))", call. = FALSE)
  }

  if (length(parts) == 0L) stop("jg_roc_curve requires at least one finite point", call. = FALSE)
  df <- do.call(rbind, parts)
  x_enc <- vl_q("x", title = x_label, scale = vl_scale(domain = c(0.0, 1.0)))
  y_enc <- vl_q("y", title = y_label, scale = vl_scale(domain = c(0.0, 1.0)))

  layers <- list()
  if (identical(mode, "roc") && isTRUE(diagonal)) {
    layers[[length(layers) + 1L]] <- vl_chart(data.frame(x = c(0.0, 1.0), y = c(0.0, 1.0))) |>
      vl_mark_line(strokeDash = c(5, 4), opacity = 0.6, strokeWidth = 1.2) |>
      vl_encode(x = x_enc, y = y_enc)
  } else if (identical(mode, "pr") && (isTRUE(diagonal) || (is.numeric(diagonal) && is.finite(diagonal[1L])))) {
    base_y <- if (is.numeric(diagonal) && !is.logical(diagonal)) as.numeric(diagonal)[1L] else 0.5
    layers[[length(layers) + 1L]] <- vl_chart(data.frame(x = c(0.0, 1.0), y = c(base_y, base_y))) |>
      vl_mark_line(strokeDash = c(5, 4), opacity = 0.6, strokeWidth = 1.2, clip = TRUE) |>
      vl_encode(x = x_enc, y = y_enc)
  }

  c_enc <- if (isTRUE(multi)) {
    if (is.null(leg_title)) {
      vl_n("curve", title = NULL)
    } else {
      vl_n("curve", title = leg_title, legend = vl_legend(title = leg_title))
    }
  } else {
    NULL
  }

  enc_args <- list(
    x     = x_enc,
    y     = y_enc,
    order = vl_q("order"),
    tooltip = list(
      vl_tooltip("curve:N", title = "Curve"),
      vl_tooltip("x:Q", format = ".3f", title = x_label),
      vl_tooltip("y:Q", format = ".3f", title = y_label)
    )
  )
  if (isTRUE(multi)) {
    enc_args$color <- c_enc
  }
  layers[[length(layers) + 1L]] <- do.call(vl_encode, c(list(vl_chart(df) |> vl_mark_line(strokeWidth = 2.0, clip = TRUE)), enc_args))

  # Optional optimal threshold markers
  if (!is.null(thresholds_df) && is.data.frame(thresholds_df) && nrow(thresholds_df) > 0L) {
    tx_col <- intersect(c("x", "fpr", "recall"), names(thresholds_df))[1L]
    ty_col <- intersect(c("y", "tpr", "precision"), names(thresholds_df))[1L]
    if (!is.na(tx_col) && !is.na(ty_col)) {
      tx <- as.numeric(thresholds_df[[tx_col]])
      ty <- as.numeric(thresholds_df[[ty_col]])
      tok <- is.finite(tx) & is.finite(ty)
      if (any(tok)) {
        tdf <- data.frame(x = tx[tok], y = ty[tok], stringsAsFactors = FALSE)
        th_tt <- list(
          vl_tooltip("x:Q", format = ".3f", title = x_label),
          vl_tooltip("y:Q", format = ".3f", title = y_label)
        )
        tl_col <- intersect(c("label", "threshold"), names(thresholds_df))[1L]
        has_tlbl <- !is.na(tl_col)
        if (has_tlbl) {
          raw_tl <- thresholds_df[[tl_col]][tok]
          tdf$lbl <- if (is.numeric(raw_tl)) {
            sprintf("t = %.2f", raw_tl)
          } else {
            vapply(as.character(raw_tl), function(s) if (is.na(s)) "" else .decode_lbl(s), character(1L), USE.NAMES = FALSE)
          }
          th_tt <- c(list(vl_tooltip("lbl:N", title = "Threshold")), th_tt)
        }
        th_enc <- list(x = x_enc, y = y_enc, tooltip = th_tt)
        if (isTRUE(multi) && ("curve" %in% names(thresholds_df))) {
          rc_raw <- as.character(thresholds_df$curve[tok])
          tdf$curve <- vapply(rc_raw, function(nm) {
            if (nm %in% names(curve_label_map)) unname(curve_label_map[[nm]]) else .decode_lbl(nm)
          }, character(1L), USE.NAMES = FALSE)
          th_enc$color <- c_enc
          th_title <- if (!is.null(leg_title) && nzchar(leg_title)) leg_title else "Curve"
          th_enc$tooltip <- c(list(vl_tooltip("curve:N", title = th_title)), th_tt)
        }
        layers[[length(layers) + 1L]] <- do.call(
          vl_encode,
          c(list(vl_chart(tdf) |> vl_mark_point(filled = TRUE, size = 80, shape = "diamond", clip = TRUE)), th_enc)
        )
        if (has_tlbl && any(nzchar(tdf$lbl))) {
          layers[[length(layers) + 1L]] <- vl_chart(tdf[nzchar(tdf$lbl), , drop = FALSE]) |>
            vl_mark_text(align = "left", dx = 6, dy = -6, fontSize = 10, clip = TRUE) |>
            vl_encode(x = x_enc, y = y_enc, text = vl_text("lbl"))
        }
      }
    }
  }

  chart <- vl_layer(layers)
  if (isTRUE(multi)) {
    chart <- chart |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
  }
  chart <- chart |> vl_properties(width = as.integer(width), height = as.integer(height))
  if (!is.null(single_auc) && is.finite(single_auc)) {
    chart <- chart |> vl_properties(title = sprintf("%s = %.3f", metric_lbl, single_auc))
  }
  chart
}

#' Build a theme-free Scree Plot with optional Parallel Analysis curve and Kaiser reference line.
#' @export
jg_scree_plot <- function(eigenvalues,
                          simulated_eigenvalues = NULL,
                          kaiser_threshold = 1.0,
                          component_label = "Component / Factor",
                          y_label = "Eigenvalue",
                          data_label = "Data",
                          sim_label = "Simulated (Parallel Analysis)",
                          width = 460L, height = 320L) {
  eig <- as.numeric(eigenvalues)
  if (length(eig) == 0L) stop("jg_scree_plot requires at least one eigenvalue", call. = FALSE)
  component_label <- .decode_lbl(component_label)
  y_label <- .decode_lbl(y_label)

  ok <- is.finite(eig)
  parts <- list(data.frame(
    component  = seq_along(eig)[ok],
    eigenvalue = eig[ok],
    series     = rep(data_label, sum(ok)),
    stringsAsFactors = FALSE
  ))
  has_sim <- !is.null(simulated_eigenvalues)
  if (has_sim) {
    sim <- as.numeric(simulated_eigenvalues)
    if (length(sim) != length(eig)) stop("simulated_eigenvalues must match eigenvalues length", call. = FALSE)
    oks <- is.finite(sim)
    parts[[2L]] <- data.frame(
      component  = seq_along(sim)[oks],
      eigenvalue = sim[oks],
      series     = rep(sim_label, sum(oks)),
      stringsAsFactors = FALSE
    )
  }
  df <- do.call(rbind, parts)
  leg <- if (has_sim) vl_legend(title = "Source") else NULL
  x_enc <- vl_q("component", title = component_label, axis = vl_axis(tickMinStep = 1L))
  y_enc <- vl_q("eigenvalue", title = y_label)
  c_enc <- vl_n("series", title = "Source", legend = leg)
  d_enc <- vl_n("series", title = "Source", legend = leg)
  tt <- list(
    vl_tooltip("series:N", title = "Source"),
    vl_tooltip("component:Q", title = component_label),
    vl_tooltip("eigenvalue:Q", format = ".3f", title = y_label)
  )

  layers <- list()
  if (!is.null(kaiser_threshold) && is.finite(kaiser_threshold)) {
    layers[[length(layers) + 1L]] <- vl_chart(data.frame(y = as.numeric(kaiser_threshold))) |>
      vl_mark_rule(strokeDash = c(5, 4), opacity = 0.65, strokeWidth = 1.2) |>
      vl_encode(y = vl_q("y", title = y_label))
  }
  layers[[length(layers) + 1L]] <- vl_chart(df) |>
    vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
    vl_encode(x = x_enc, y = y_enc, color = c_enc, strokeDash = d_enc, tooltip = tt)
  layers[[length(layers) + 1L]] <- vl_chart(df) |>
    vl_mark_point(filled = TRUE, size = 65, clip = TRUE) |>
    vl_encode(x = x_enc, y = y_enc, color = c_enc, tooltip = tt)

  chart <- vl_layer(layers)
  if (has_sim) {
    chart <- chart |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
  }
  chart |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a horizontal Forest Plot of point estimates and credible/confidence intervals,
#' with optional study weights, pooled summary diamond (+ prediction interval), and right-hand
#' formatted estimate/CI annotation panel.
#' @export
jg_forest_plot <- function(labels, estimates, ci_lower, ci_upper,
                           groups = NULL,
                           zero_line = TRUE,
                           reference_value = 0.0,
                           value_label = "Estimate",
                           label_title = "Term",
                           interval_label = "95% CI",
                           width = 460L, height = NULL,
                           weights = NULL,
                           pooled = NULL,
                           annotate = FALSE) {
  n <- length(labels)
  if (n == 0L || length(estimates) != n || length(ci_lower) != n || length(ci_upper) != n) {
    stop("labels, estimates, ci_lower, and ci_upper must be non-empty and equal length", call. = FALSE)
  }
  if (!is.null(groups) && length(groups) != n) stop("groups must match labels length", call. = FALSE)
  has_weights <- !is.null(weights)
  if (has_weights && length(weights) != n) stop("weights must match labels length", call. = FALSE)

  lbls <- vapply(as.character(labels), .decode_lbl, character(1L), USE.NAMES = FALSE)
  value_label <- .decode_lbl(value_label)
  label_title <- .decode_lbl(label_title)
  interval_label <- .decode_lbl(interval_label)
  x_title <- if (nzchar(interval_label)) sprintf("%s (%s)", value_label, interval_label) else value_label

  est_num <- as.numeric(estimates)
  lo_num  <- as.numeric(ci_lower)
  hi_num  <- as.numeric(ci_upper)

  df <- data.frame(
    label    = lbls,
    estimate = est_num,
    ci_lo    = lo_num,
    ci_hi    = hi_num,
    stringsAsFactors = FALSE
  )
  has_grp <- !is.null(groups)
  tt <- list(
    vl_tooltip("label:N", title = label_title),
    vl_tooltip("estimate:Q", format = ".3f", title = value_label),
    vl_tooltip("ci_lo:Q", format = ".3f", title = "Lower"),
    vl_tooltip("ci_hi:Q", format = ".3f", title = "Upper")
  )
  c_enc <- NULL
  if (has_grp) {
    df$group <- vapply(as.character(groups), .decode_lbl, character(1L), USE.NAMES = FALSE)
    c_enc <- vl_n("group", title = "Group", legend = vl_legend(title = "Group"))
    tt <- c(list(tt[[1L]], vl_tooltip("group:N", title = "Group")), tt[2:4])
  }
  if (has_weights) {
    w_num <- as.numeric(weights)
    pos_w <- w_num[is.finite(w_num) & w_num > 0]
    w_fill <- if (length(pos_w) > 0L) min(pos_w) else 1.0
    w_num[!is.finite(w_num) | w_num <= 0] <- w_fill
    df$weight <- w_num
    tt <- c(tt, list(vl_tooltip("weight:Q", format = ".2f", title = "Weight")))
  }

  has_pooled <- !is.null(pooled) && is.list(pooled)
  p_lbl <- NULL
  p_est <- NA_real_
  p_lo  <- NA_real_
  p_hi  <- NA_real_
  all_lbls <- lbls
  if (has_pooled) {
    p_est <- as.numeric(pooled$estimate)[1L]
    p_lo  <- as.numeric(pooled$ci_lower)[1L]
    p_hi  <- as.numeric(pooled$ci_upper)[1L]
    if (!is.finite(p_est) || !is.finite(p_lo) || !is.finite(p_hi)) {
      stop("pooled must provide finite estimate, ci_lower, and ci_upper.", call. = FALSE)
    }
    p_lbl <- .decode_lbl(pooled$label %||% "Pooled")
    all_lbls <- c(lbls, p_lbl)
  }

  y_enc <- vl_n("label", title = label_title, sort = all_lbls)
  layers <- list()
  if (isTRUE(zero_line)) {
    layers[[length(layers) + 1L]] <- vl_chart(data.frame(x = as.numeric(reference_value))) |>
      vl_mark_rule(strokeDash = c(5, 4), opacity = 0.65, strokeWidth = 1.2) |>
      vl_encode(x = vl_q("x", title = x_title))
  }
  err_args <- list(
    y  = y_enc,
    x  = vl_q("ci_lo", title = x_title, scale = vl_scale(zero = FALSE)),
    x2 = vl_field("ci_hi")
  )
  pts_args <- list(
    y       = y_enc,
    x       = vl_q("estimate", title = x_title, scale = vl_scale(zero = FALSE)),
    tooltip = tt
  )
  if (has_grp) {
    err_args$color <- c_enc
    pts_args$color <- c_enc
  }
  layers[[length(layers) + 1L]] <- do.call(vl_encode, c(list(vl_chart(df) |> vl_mark_errorbar(ticks = list(size = 10), rule = list(strokeWidth = 1.6))), err_args))
  if (has_weights) {
    pts_args$size <- vl_q("weight", title = "Weight", scale = vl_scale(range = c(45, 260)), legend = NULL)
    layers[[length(layers) + 1L]] <- do.call(vl_encode, c(list(vl_chart(df) |> vl_mark_point(shape = "square", filled = TRUE, clip = TRUE)), pts_args))
  } else {
    layers[[length(layers) + 1L]] <- do.call(vl_encode, c(list(vl_chart(df) |> vl_mark_point(filled = TRUE, size = 80, clip = TRUE)), pts_args))
  }

  if (has_pooled) {
    pred_lo <- if (!is.null(pooled$pred_lower)) as.numeric(pooled$pred_lower)[1L] else NA_real_
    pred_hi <- if (!is.null(pooled$pred_upper)) as.numeric(pooled$pred_upper)[1L] else NA_real_
    if (is.finite(pred_lo) && is.finite(pred_hi)) {
      pred_df <- data.frame(label = p_lbl, pred_lo = pred_lo, pred_hi = pred_hi, stringsAsFactors = FALSE)
      layers[[length(layers) + 1L]] <- vl_chart(pred_df) |>
        vl_mark_rule(strokeDash = c(4, 3), strokeWidth = 1.4, opacity = 0.75, clip = TRUE) |>
        vl_encode(
          y  = y_enc,
          x  = vl_q("pred_lo", title = x_title, scale = vl_scale(zero = FALSE)),
          x2 = vl_field("pred_hi"),
          tooltip = list(
            vl_tooltip("label:N", title = label_title),
            vl_tooltip("pred_lo:Q", format = ".3f", title = "Pred. Lower"),
            vl_tooltip("pred_hi:Q", format = ".3f", title = "Pred. Upper")
          )
        )
      ptick_df <- data.frame(label = c(p_lbl, p_lbl), x = c(pred_lo, pred_hi), stringsAsFactors = FALSE)
      layers[[length(layers) + 1L]] <- vl_chart(ptick_df) |>
        vl_mark_tick(orient = "vertical", thickness = 1.4, size = 8, opacity = 0.75, clip = TRUE) |>
        vl_encode(y = y_enc, x = vl_q("x", title = x_title, scale = vl_scale(zero = FALSE)))
    }
    pool_df <- data.frame(
      label    = p_lbl,
      estimate = p_est,
      ci_lo    = p_lo,
      ci_hi    = p_hi,
      stringsAsFactors = FALSE
    )
    pool_tt <- list(
      vl_tooltip("label:N", title = label_title),
      vl_tooltip("estimate:Q", format = ".3f", title = value_label),
      vl_tooltip("ci_lo:Q", format = ".3f", title = "Lower"),
      vl_tooltip("ci_hi:Q", format = ".3f", title = "Upper")
    )
    layers[[length(layers) + 1L]] <- vl_chart(pool_df) |>
      vl_mark_rule(strokeWidth = 2.8, clip = TRUE) |>
      vl_encode(
        y  = y_enc,
        x  = vl_q("ci_lo", title = x_title, scale = vl_scale(zero = FALSE)),
        x2 = vl_field("ci_hi"),
        tooltip = pool_tt
      )
    layers[[length(layers) + 1L]] <- vl_chart(pool_df) |>
      vl_mark_point(shape = "diamond", filled = TRUE, size = 180, clip = TRUE) |>
      vl_encode(
        y       = y_enc,
        x       = vl_q("estimate", title = x_title, scale = vl_scale(zero = FALSE)),
        tooltip = pool_tt
      )
  }

  chart <- vl_layer(layers)
  if (has_grp) {
    chart <- chart |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
  }
  n_rows <- length(all_lbls)
  eff_h <- if (!is.null(height)) as.integer(height) else max(180L, min(640L, 42L * n_rows + 60L))
  chart <- chart |> vl_properties(width = as.integer(width), height = eff_h)

  if (!isTRUE(annotate)) {
    return(chart)
  }

  est_all <- if (has_pooled) c(est_num, p_est) else est_num
  lo_all  <- if (has_pooled) c(lo_num, p_lo) else lo_num
  hi_all  <- if (has_pooled) c(hi_num, p_hi) else hi_num
  ann_txt <- sprintf("%.2f [%.2f, %.2f]", est_all, lo_all, hi_all)
  ann_df <- data.frame(label = all_lbls, text = ann_txt, stringsAsFactors = FALSE)

  annot_panel <- vl_chart(ann_df) |>
    vl_mark_text(align = "left", baseline = "middle", fontSize = 10.5) |>
    vl_encode(
      x    = vl_value(4),
      y    = vl_n("label", title = NULL, sort = all_lbls, axis = NULL),
      text = vl_text("text")
    ) |>
    vl_properties(width = 128L, height = eff_h)

  vl_hconcat(chart, annot_panel, spacing = 8L) |>
    vl_resolve_scale(y = "shared")
}

#' Build a multi-chain MCMC Trace Plot.
#' @export
jg_trace_plot <- function(chains,
                          parameter_label = "Parameter",
                          x_label = "Iteration",
                          width = 480L, height = 280L) {
  parameter_label <- .decode_lbl(parameter_label)
  x_label <- .decode_lbl(x_label)

  chain_list <- if (is.matrix(chains)) {
    lapply(seq_len(ncol(chains)), function(j) as.numeric(chains[, j]))
  } else if (is.list(chains)) {
    lapply(chains, as.numeric)
  } else {
    list(as.numeric(chains))
  }
  if (length(chain_list) == 0L || any(vapply(chain_list, length, integer(1L)) == 0L)) {
    stop("jg_trace_plot requires non-empty chain sequences", call. = FALSE)
  }

  parts <- lapply(seq_along(chain_list), function(ci) {
    vals <- chain_list[[ci]]
    ok <- is.finite(vals)
    data.frame(
      iter  = seq_along(vals)[ok],
      value = vals[ok],
      chain = rep(paste("Chain", ci), sum(ok)),
      stringsAsFactors = FALSE
    )
  })
  df <- do.call(rbind, parts)
  vl_chart(df) |>
    vl_mark_line(strokeWidth = 1.1, opacity = 0.8, clip = TRUE) |>
    vl_encode(
      x     = vl_q("iter", title = x_label),
      y     = vl_q("value", title = parameter_label, scale = vl_scale(zero = FALSE)),
      color = vl_n("chain", title = "Chain"),
      tooltip = list(
        vl_tooltip("chain:N", title = "Chain"),
        vl_tooltip("iter:Q", title = x_label),
        vl_tooltip("value:Q", format = ".4f", title = parameter_label)
      )
    ) |>
    vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build JASP's centered diverging stacked Likert Plot with 0% reference rule and Low/Mid/High labels.
#' @export
jg_likert <- function(items, categories, percentages,
                      item_order = NULL,
                      category_order = NULL,
                      color_palette = NULL,
                      show_labels = TRUE,
                      x_label = "Percentage",
                      y_label = "",
                      width = 520L, height = NULL) {
  item_list <- vapply(as.character(items), .decode_lbl, character(1L), USE.NAMES = FALSE)
  cat_list  <- vapply(as.character(categories), .decode_lbl, character(1L), USE.NAMES = FALSE)
  n_items <- length(item_list)
  n_cats  <- length(cat_list)
  if (n_items == 0L || n_cats < 2L) stop("jg_likert requires non-empty items and >= 2 categories", call. = FALSE)

  mat <- if (is.matrix(percentages)) {
    matrix(as.numeric(percentages), nrow = nrow(percentages), ncol = ncol(percentages))
  } else {
    matrix(as.numeric(percentages), nrow = n_items, ncol = n_cats, byrow = TRUE)
  }
  if (nrow(mat) != n_items || ncol(mat) != n_cats) {
    stop(sprintf("percentages shape (%d x %d) != (%d x %d)", nrow(mat), ncol(mat), n_items, n_cats), call. = FALSE)
  }
  mat[!is.finite(mat) | mat < 0] <- 0.0
  rsums <- rowSums(mat)
  if (max(rsums) > 0 && max(rsums) <= 1.05) mat <- mat * 100.0

  y_order <- if (!is.null(item_order)) vapply(as.character(item_order), .decode_lbl, character(1L), USE.NAMES = FALSE) else item_list
  c_order <- if (!is.null(category_order)) vapply(as.character(category_order), .decode_lbl, character(1L), USE.NAMES = FALSE) else cat_list
  perm <- match(c_order, cat_list)
  if (any(is.na(perm))) {
    perm <- seq_len(n_cats)
    c_order <- cat_list
  }
  mat <- mat[, perm, drop = FALSE]

  has_mid <- (n_cats %% 2L) == 1L
  mid_idx <- as.integer(floor(n_cats / 2L)) + if (has_mid) 1L else 0L
  seg_parts <- list()
  left_parts <- list()
  mid_parts  <- list()
  right_parts <- list()
  max_abs <- 0.0

  for (ri in seq_len(n_items)) {
    row_v <- mat[ri, ]
    low_sum <- if (has_mid) sum(row_v[seq_len(mid_idx - 1L)]) else sum(row_v[seq_len(mid_idx)])
    mid_val <- if (has_mid) row_v[mid_idx] else 0.0
    high_start <- if (has_mid) mid_idx + 1L else mid_idx + 1L
    high_sum <- if (high_start <= n_cats) sum(row_v[high_start:n_cats]) else 0.0

    cursor <- -(low_sum + 0.5 * mid_val)
    max_abs <- max(max_abs, abs(cursor), abs(high_sum + 0.5 * mid_val))
    for (ci in seq_len(n_cats)) {
      v <- row_v[ci]
      x0 <- cursor
      x1 <- cursor + v
      cursor <- x1
      seg_parts[[length(seg_parts) + 1L]] <- data.frame(
        item = item_list[ri], category = c_order[ci], order = ci - 1L,
        pct = v, x0 = x0, x1 = x1, stringsAsFactors = FALSE
      )
    }
    if (isTRUE(show_labels)) {
      left_parts[[length(left_parts) + 1L]] <- data.frame(item = item_list[ri], x = -102.0, label = sprintf("%.0f%%", low_sum), stringsAsFactors = FALSE)
      if (has_mid) {
        mid_parts[[length(mid_parts) + 1L]] <- data.frame(item = item_list[ri], x = 0.0, label = sprintf("%.0f%%", mid_val), stringsAsFactors = FALSE)
      }
      right_parts[[length(right_parts) + 1L]] <- data.frame(item = item_list[ri], x = 102.0, label = sprintf("%.0f%%", high_sum), stringsAsFactors = FALSE)
    }
  }

  seg_df <- do.call(rbind, seg_parts)
  dom_lim <- max(100.0, ceiling(max_abs / 10.0) * 10.0)
  pad_x <- if (isTRUE(show_labels)) 12.0 else 0.0
  x_enc <- vl_q("x0", title = .decode_lbl(x_label), scale = vl_scale(domain = c(-dom_lim - pad_x, dom_lim + pad_x)))
  y_enc <- vl_n("item", title = if (nzchar(y_label)) .decode_lbl(y_label) else NULL, sort = y_order)

  pal <- jg_palette(color_palette)
  c_args <- list(field = "category", title = NULL, sort = c_order, legend = vl_legend(orient = "bottom"))
  if (!is.null(pal)) c_args$scale <- vl_scale(domain = c_order, range = pal)

  bars <- vl_chart(seg_df) |>
    vl_mark_bar(height = list(band = 0.65)) |>
    vl_encode(
      x     = x_enc,
      x2    = vl_field("x1"),
      y     = y_enc,
      color = do.call(vl_n, c_args),
      order = vl_q("order"),
      tooltip = list(
        vl_tooltip("item:N", title = "Item"),
        vl_tooltip("category:N", title = "Response"),
        vl_tooltip("pct:Q", format = ".1f", title = "%")
      )
    )
  zero_rule <- vl_chart(data.frame(x = 0.0)) |>
    vl_mark_rule(strokeDash = c(4, 4), strokeWidth = 1.2, opacity = 0.7) |>
    vl_encode(x = vl_q("x"))

  layers <- list(bars, zero_rule)
  if (isTRUE(show_labels)) {
    if (length(left_parts) > 0L) {
      layers[[length(layers) + 1L]] <- vl_chart(do.call(rbind, left_parts)) |>
        vl_mark_text(align = "right", dx = -4, fontSize = 10) |>
        vl_encode(x = vl_q("x"), y = y_enc, text = vl_text("label"))
    }
    if (length(mid_parts) > 0L) {
      layers[[length(layers) + 1L]] <- vl_chart(do.call(rbind, mid_parts)) |>
        vl_mark_text(align = "center", fontSize = 10, fontWeight = "bold") |>
        vl_encode(x = vl_q("x"), y = y_enc, text = vl_text("label"))
    }
    if (length(right_parts) > 0L) {
      layers[[length(layers) + 1L]] <- vl_chart(do.call(rbind, right_parts)) |>
        vl_mark_text(align = "left", dx = 4, fontSize = 10) |>
        vl_encode(x = vl_q("x"), y = y_enc, text = vl_text("label"))
    }
  }

  eff_h <- if (!is.null(height)) as.integer(height) else max(180L, min(640L, 44L * n_items + 60L))
  vl_layer(layers) |> vl_properties(width = as.integer(width), height = eff_h)
}

#' Build a Pareto Chart (descending frequency bars + independent right-axis cumulative % curve).
#' @export
jg_pareto <- function(categories, counts,
                      category_label = "Category",
                      count_label = "Count",
                      cum_label = "Cumulative %",
                      show_rule_80 = TRUE,
                      width = 480L, height = 320L) {
  cat_list <- vapply(as.character(categories), .decode_lbl, character(1L), USE.NAMES = FALSE)
  cnt_arr <- as.numeric(counts)
  if (length(cat_list) != length(cnt_arr) || length(cat_list) == 0L) {
    stop("categories and counts must be non-empty and equal length", call. = FALSE)
  }
  category_label <- .decode_lbl(category_label)
  count_label <- .decode_lbl(count_label)
  cum_label <- .decode_lbl(cum_label)

  ord <- order(-cnt_arr)
  scats <- cat_list[ord]
  scnts <- cnt_arr[ord]
  tot <- sum(pmax(scnts, 0.0), na.rm = TRUE)
  cum_pct <- if (tot > 0) cumsum(pmax(scnts, 0.0)) / tot * 100.0 else rep(0.0, length(scnts))

  df <- data.frame(category = scats, count = scnts, cum_pct = cum_pct, stringsAsFactors = FALSE)
  x_enc <- vl_n("category", title = category_label, sort = scats)

  bars <- vl_chart(df) |>
    vl_mark_bar(width = list(band = 0.65), opacity = 0.82) |>
    vl_encode(
      x = x_enc,
      y = vl_q("count", title = count_label, axis = vl_axis(orient = "left")),
      tooltip = list(
        vl_tooltip("category:N", title = category_label),
        vl_tooltip("count:Q", format = ".3g", title = count_label),
        vl_tooltip("cum_pct:Q", format = ".1f", title = cum_label)
      )
    )

  cum_line <- vl_chart(df) |>
    vl_mark_line(point = TRUE, strokeWidth = 2.0, color = "#d55e00", clip = TRUE) |>
    vl_encode(
      x = x_enc,
      y = vl_q("cum_pct", title = cum_label, scale = vl_scale(domain = c(0.0, 100.0)), axis = vl_axis(orient = "right")),
      tooltip = list(
        vl_tooltip("category:N", title = category_label),
        vl_tooltip("cum_pct:Q", format = ".1f", title = cum_label)
      )
    )

  right_layer <- if (isTRUE(show_rule_80)) {
    rule80 <- vl_chart(data.frame(y = 80.0)) |>
      vl_mark_rule(strokeDash = c(5, 4), opacity = 0.65, strokeWidth = 1.2, color = "#d55e00") |>
      vl_encode(y = vl_q("y", scale = vl_scale(domain = c(0.0, 100.0)), axis = NULL))
    vl_layer(rule80, cum_line)
  } else {
    cum_line
  }

  vl_layer(bars, right_layer) |>
    vl_resolve_scale(y = "independent") |>
    vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a theme-free Pie / Donut Chart with percentage tooltips and optional slice labels.
#' @export
jg_pie <- function(categories, counts,
                   category_order = NULL,
                   category_label = "Category",
                   color_palette = NULL,
                   show_labels = TRUE,
                   donut_inner_radius = 0L,
                   width = 380L, height = 300L) {
  cat_list <- vapply(as.character(categories), .decode_lbl, character(1L), USE.NAMES = FALSE)
  cnt_arr <- as.numeric(counts)
  if (length(cat_list) != length(cnt_arr) || length(cat_list) == 0L) {
    stop("categories and counts must be non-empty and equal length", call. = FALSE)
  }
  category_label <- .decode_lbl(category_label)
  ok <- is.finite(cnt_arr) & cnt_arr > 0
  if (!any(ok)) stop("jg_pie requires at least one positive finite slice", call. = FALSE)
  cat_list <- cat_list[ok]
  cnt_arr <- cnt_arr[ok]

  cat_order <- if (!is.null(category_order)) {
    .order_groups(cat_list, vapply(as.character(category_order), .decode_lbl, character(1L), USE.NAMES = FALSE))
  } else {
    unique(cat_list)
  }
  tot <- sum(cnt_arr)
  pct <- cnt_arr / tot
  df <- data.frame(
    category = cat_list,
    count    = cnt_arr,
    pct      = pct,
    label    = ifelse(pct >= 0.04, sprintf("%.1f%%", pct * 100.0), ""),
    order    = match(cat_list, cat_order) - 1L,
    stringsAsFactors = FALSE
  )

  outer_r <- max(40L, as.integer(floor(min(width, height) * 0.40)))
  pal <- jg_palette(color_palette)
  c_args <- list(field = "category", title = category_label, sort = cat_order)
  if (!is.null(pal)) c_args$scale <- vl_scale(domain = cat_order, range = pal)

  arc <- vl_chart(df) |>
    vl_mark_arc(outerRadius = outer_r, innerRadius = max(0L, as.integer(donut_inner_radius)),
                strokeWidth = 1.0) |>
    vl_encode(
      theta = vl_q("count", stack = TRUE),
      order = vl_q("order"),
      color = do.call(vl_n, c_args),
      tooltip = list(
        vl_tooltip("category:N", title = category_label),
        vl_tooltip("count:Q", format = ".3g", title = "Count"),
        vl_tooltip("pct:Q", format = ".1%", title = "Share")
      )
    )
  if (!isTRUE(show_labels)) {
    return(arc |> vl_properties(width = as.integer(width), height = as.integer(height)))
  }

  text_r <- max(24L, as.integer(floor(outer_r * 1.15)))
  lbl <- vl_chart(df) |>
    vl_mark_text(radius = text_r, fontSize = 10) |>
    vl_encode(
      theta = vl_q("count", stack = TRUE),
      order = vl_q("order"),
      text  = vl_text("label")
    )
  vl_layer(arc, lbl) |> vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build JASP's SPLOM Correlation Matrix (upper scatter + regression, diagonal hist/KDE, lower r tiles)
#' with independent x/y scales across all subpanels.
#' @export
jg_correlation_matrix <- function(data,
                                  variables = NULL,
                                  method = c("pearson", "spearman"),
                                  show_density = TRUE,
                                  show_regression = TRUE,
                                  width = 150L, height = 130L) {
  method <- match.arg(method)
  df_in <- as.data.frame(data, check.names = FALSE)
  col_names <- if (!is.null(variables)) as.character(variables) else names(df_in)
  p <- length(col_names)
  if (p < 2L) stop("jg_correlation_matrix requires at least 2 variables", call. = FALSE)
  disp_names <- vapply(col_names, .decode_lbl, character(1L), USE.NAMES = FALSE)

  grid_rows <- vector("list", p)
  for (i in seq_len(p)) {
    yi <- as.numeric(df_in[[col_names[i]]])
    row_panels <- vector("list", p)
    for (j in seq_len(p)) {
      xj <- as.numeric(df_in[[col_names[j]]])
      x_title <- if (i == p) disp_names[j] else NULL
      y_title <- if (j == 1L) disp_names[i] else NULL

      if (i == j) {
        clean <- yi[is.finite(yi)]
        if (length(clean) < 2L || stats::sd(clean) == 0) {
          panel <- vl_chart(data.frame(t = disp_names[i], stringsAsFactors = FALSE)) |>
            vl_mark_text(fontSize = 11, fontWeight = "bold") |>
            vl_encode(text = vl_text("t")) |>
            vl_properties(width = as.integer(width), height = as.integer(height))
        } else {
          nb <- .auto_hist_bins(clean)
          edges <- seq(min(clean), max(clean), length.out = nb + 1L)
          h <- graphics::hist(clean, breaks = edges, plot = FALSE)
          y_h <- if (isTRUE(show_density)) as.numeric(h$density) else as.numeric(h$counts)
          hdf <- data.frame(b0 = edges[-length(edges)], b1 = edges[-1L], y = y_h)
          bars <- vl_chart(hdf) |>
            vl_mark_bar(opacity = 0.75) |>
            vl_encode(
              x  = vl_q("b0", bin = list(binned = TRUE), title = x_title),
              x2 = vl_field("b1"),
              y  = vl_q("y", title = y_title)
            )
          if (isTRUE(show_density)) {
            d <- stats::density(clean, n = 80L, from = edges[1L], to = edges[length(edges)])
            kdf <- data.frame(x = as.numeric(d$x), y = as.numeric(d$y))
            kl <- vl_chart(kdf) |>
              vl_mark_line(strokeWidth = 1.8, clip = TRUE) |>
              vl_encode(x = vl_q("x"), y = vl_q("y"))
            panel <- vl_layer(bars, kl) |> vl_properties(width = as.integer(width), height = as.integer(height))
          } else {
            panel <- bars |> vl_properties(width = as.integer(width), height = as.integer(height))
          }
        }
      } else if (i < j) {
        ok <- is.finite(xj) & is.finite(yi)
        xs <- xj[ok]
        ys <- yi[ok]
        if (length(xs) == 0L) {
          panel <- vl_chart(data.frame(t = "\u2014", stringsAsFactors = FALSE)) |>
            vl_mark_text(fontSize = 11) |>
            vl_encode(text = vl_text("t")) |>
            vl_properties(width = as.integer(width), height = as.integer(height))
        } else {
          sdf <- data.frame(x = xs, y = ys)
          x_e <- vl_q("x", title = x_title, scale = vl_scale(zero = FALSE))
          y_e <- vl_q("y", title = y_title, scale = vl_scale(zero = FALSE))
          pts <- vl_chart(sdf) |>
            vl_mark_circle(size = 24, opacity = 0.65, clip = TRUE) |>
            vl_encode(
              x = x_e,
              y = y_e,
              tooltip = list(
                vl_tooltip("x:Q", format = ".3f", title = disp_names[j]),
                vl_tooltip("y:Q", format = ".3f", title = disp_names[i])
              )
            )
          if (isTRUE(show_regression) && length(xs) >= 2L && stats::sd(xs) > 0) {
            fit <- stats::lm(ys ~ xs)
            gx <- c(min(xs), max(xs))
            gy <- as.numeric(stats::coef(fit)[1L] + stats::coef(fit)[2L] * gx)
            reg <- vl_chart(data.frame(x = gx, y = gy)) |>
              vl_mark_line(strokeWidth = 1.6, clip = TRUE) |>
              vl_encode(x = x_e, y = y_e)
            panel <- vl_layer(pts, reg) |> vl_properties(width = as.integer(width), height = as.integer(height))
          } else {
            panel <- pts |> vl_properties(width = as.integer(width), height = as.integer(height))
          }
        }
      } else {
        ok <- is.finite(xj) & is.finite(yi)
        r_val <- if (sum(ok) >= 2L && stats::sd(xj[ok]) > 0 && stats::sd(yi[ok]) > 0) {
          suppressWarnings(stats::cor(xj[ok], yi[ok], method = method))
        } else {
          NA_real_
        }
        lbl <- if (is.finite(r_val)) sprintf("r = %.3f", r_val) else "r = NaN"
        tdf <- data.frame(x = 0.5, y = 0.5, label = lbl, stringsAsFactors = FALSE)
        panel <- vl_chart(tdf) |>
          vl_mark_text(fontSize = 12, fontWeight = "bold") |>
          vl_encode(
            x = vl_q("x",
                     axis = vl_axis(title = x_title, labels = FALSE, ticks = FALSE, grid = FALSE, domain = FALSE),
                     scale = vl_scale(domain = c(0, 1))),
            y = vl_q("y",
                     axis = vl_axis(title = y_title, labels = FALSE, ticks = FALSE, grid = FALSE, domain = FALSE),
                     scale = vl_scale(domain = c(0, 1))),
            text = vl_text("label")
          ) |>
          vl_properties(width = as.integer(width), height = as.integer(height))
      }
      row_panels[[j]] <- panel
    }
    grid_rows[[i]] <- vl_hconcat(row_panels, spacing = 6L)
  }

  vl_vconcat(grid_rows, spacing = 6L) |>
    vl_resolve_scale(x = "independent", y = "independent")
}
