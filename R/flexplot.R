# Shared theme-free Vega-Lite v6 Flexplot rendering core (`jaspGraphsNg`).
# 1:1 parity with Python `jasp_graphs.flexplot`.

#' Build a safe Vega-Lite axis `labelExpr` mapping integer ticks (`0..k-1` or explicit `values`)
#' to decoded level names in O(M) time.
#'
#' For small axes (`<= 12` mapped ticks), emits a compact ternary chain matching Python
#' `jasp_graphs.flexplot.build_label_expr` bit-for-bit. For larger axes (`> 12` mapped ticks),
#' emits an O(1)-AST-depth array/object lookup so Vega's expression parser never hits call-stack
#' overflow even at high cardinality.
#'
#' @param levels Character vector of axis labels.
#' @param values Optional integer/numeric vector of tick positions corresponding to `levels`
#'   (defaults to `0..(length(levels) - 1L)`).
#' @param max_labels Optional positive integer upper bound on mapped ticks. When non-`NULL`
#'   and `length(levels) > max_labels`, thins evenly (preserving endpoints). Default `NULL`
#'   preserves all labels for full backwards compatibility with discrete factor axes.
#' @export
jg_build_label_expr <- function(levels, values = NULL, max_labels = NULL) {
  lvls <- as.character(levels)
  n <- length(lvls)
  if (n == 0L) return("''")
  lvls[is.na(lvls)] <- ""

  if (is.null(values)) {
    vals <- seq.int(0L, length.out = n)
    is_seq_0 <- TRUE
  } else {
    vals <- as.integer(round(as.numeric(values)))
    if (length(vals) != n) {
      stop("jg_build_label_expr: 'values' must have the same length as 'levels'.", call. = FALSE)
    }
    keep <- !is.na(vals)
    vals <- vals[keep]
    lvls <- lvls[keep]
    n <- length(lvls)
    if (n == 0L) return("''")
    keep_u <- !duplicated(vals)
    vals <- vals[keep_u]
    lvls <- lvls[keep_u]
    n <- length(lvls)
    is_seq_0 <- identical(vals, seq.int(0L, length.out = n))
  }

  if (!is.null(max_labels)) {
    cap <- suppressWarnings(as.integer(max_labels)[1L])
    if (is.na(cap) || cap < 1L) {
      stop("jg_build_label_expr: 'max_labels' must be a positive integer.", call. = FALSE)
    }
    if (n > cap) {
      idx <- if (cap == 1L) 1L else unique(as.integer(round(seq(1L, n, length.out = cap))))
      lvls <- lvls[idx]
      vals <- vals[idx]
      n <- length(lvls)
      is_seq_0 <- identical(vals, seq.int(0L, length.out = n))
    }
  }

  if (n <= 12L) {
    quoted <- vapply(
      lvls,
      function(s) as.character(jsonlite::toJSON(s, auto_unbox = TRUE)),
      character(1L),
      USE.NAMES = FALSE
    )
    return(paste0(
      paste0(sprintf("(datum.value == %d ? %s : ", vals, quoted), collapse = ""),
      "''",
      strrep(")", n)
    ))
  }

  if (is_seq_0) {
    arr_json <- as.character(jsonlite::toJSON(lvls, auto_unbox = FALSE))
    return(paste0("(", arr_json, "[datum.value] || '')"))
  }

  obj_map <- stats::setNames(as.list(lvls), as.character(vals))
  obj_json <- as.character(jsonlite::toJSON(obj_map, auto_unbox = TRUE))
  paste0("(", obj_json, "[datum.value] || '')")
}

#' Bin a numeric vector into ordered quantile intervals (`[a, b]`, `(b, c]`, `(c, d]`).
#'
#' Uses R type-7 quantiles with equal-width fallback when ties collapse cuts.
#' Returns `list(values = character(), labels = character())`.
#' 1:1 parity with Python `jasp_graphs.flexplot.bin_continuous`.
#' @export
jg_bin_continuous <- function(values, n_bins = 3L) {
  arr <- as.numeric(values)
  fin <- arr[is.finite(arr)]
  if (length(fin) == 0L) {
    return(list(values = rep("", length(arr)), labels = character(0)))
  }
  lo <- min(fin)
  hi <- max(fin)
  if (hi <= lo) {
    lbl <- sprintf("%.3g", lo)
    return(list(values = rep(lbl, length(arr)), labels = lbl))
  }

  nb <- max(2L, as.integer(n_bins))
  probs <- seq_len(nb - 1L) / nb
  cuts <- unname(stats::quantile(fin, probs = probs, type = 7L, names = FALSE))
  edges <- c(lo, as.numeric(cuts), hi)
  dedup <- edges[1L]
  for (e in edges[-1L]) {
    if (e > dedup[length(dedup)] + 1e-12) dedup <- c(dedup, e)
  }
  if (length(dedup) < 3L) {
    dedup <- seq(lo, hi, length.out = nb + 1L)
  }

  k <- length(dedup) - 1L
  labels <- vapply(seq_len(k), function(i) {
    sprintf("%s%.3g, %.3g]", if (i == 1L) "[" else "(", dedup[i], dedup[i + 1L])
  }, character(1L))

  out <- vapply(arr, function(v) {
    if (!is.finite(v)) return("")
    b_idx <- k
    for (i in seq_len(k)) {
      if (v <= dedup[i + 1L]) {
        b_idx <- i
        break
      }
    }
    labels[b_idx]
  }, character(1L), USE.NAMES = FALSE)

  list(values = out, labels = labels)
}

#' Density-proportional deterministic horizontal jitter matching Flexplot's beeswarm points.
#' 1:1 parity with Python `jasp_graphs.flexplot.beeswarm_offsets`.
#' @export
jg_beeswarm_offsets <- function(values, max_jitter, seed = 42L) {
  arr <- as.numeric(values)
  n <- length(arr)
  mj <- as.numeric(max_jitter)[1L]
  if (n == 0L || !is.finite(mj) || mj <= 0.0) return(numeric(n))
  raw <- jaspNg::jasp_with_seed(as.integer(seed), stats::runif(n, -mj, mj))
  fin <- arr[is.finite(arr)]
  if (length(fin) < 3L || (max(fin) - min(fin)) == 0.0) return(raw)
  res <- tryCatch({
    kd <- jg_fft_kde(fin, n_grid = 128L)
    peak <- max(kd$y)
    if (is.finite(peak) && peak > 0.0) {
      w <- stats::approx(kd$x, kd$y, xout = arr, rule = 2L)$y / peak
      w[!is.finite(w)] <- 0.5
      raw * pmin(1.0, pmax(0.15, w))
    } else {
      raw
    }
  }, error = function(e) raw)
  res
}

#' Return `list(center, lo, hi)` for categorical predictor summaries matching Flexplot.
#'
#' - `"Quartiles"`: `(median, Q1, Q3)` via R type-7 quantile
#' - `"Standard deviations"`: `(mean, mean - sd, mean + sd)`
#' - `"Standard errors"`: `(mean, mean - t_crit * se, mean + t_crit * se)` (95% CI by default)
#' 1:1 parity with Python `jasp_graphs.flexplot.compute_panel_summary`.
#' @export
jg_compute_panel_summary <- function(values,
                                     intervals = c("Quartiles", "Standard errors", "Standard deviations"),
                                     ci_level = 0.95) {
  intervals <- match.arg(intervals)
  arr <- as.numeric(values)
  arr <- arr[is.finite(arr)]
  n <- length(arr)
  if (n == 0L) return(list(center = NA_real_, lo = NA_real_, hi = NA_real_))
  if (identical(intervals, "Quartiles")) {
    qs <- unname(stats::quantile(arr, probs = c(0.25, 0.50, 0.75), type = 7L, names = FALSE))
    return(list(center = qs[2L], lo = qs[1L], hi = qs[3L]))
  }
  ms <- .jg_safe_mean_and_std(arr)
  mu <- ms$mean
  sd_v <- ms$sd
  if (n < 2L || !is.finite(sd_v)) return(list(center = mu, lo = mu, hi = mu))
  if (identical(intervals, "Standard deviations")) {
    return(list(center = mu, lo = mu - sd_v, hi = mu + sd_v))
  }
  se_v <- sd_v / sqrt(n)
  crit <- stats::qt(0.5 + 0.5 * as.numeric(ci_level)[1L], df = max(n - 1L, 1L))
  list(center = mu, lo = mu - crit * se_v, hi = mu + crit * se_v)
}

# Pure-R tricube local linear regression (LOESS) matching Python `_loess_1d_smooth`
.jg_loess_1d_smooth <- function(x, y, x_eval, span = 0.75) {
  n <- length(x)
  q <- max(3L, min(n, as.integer(floor(span * n))))
  y_scale <- if (n > 0L) max(abs(y)) else 1.0
  if (!is.finite(y_scale) || y_scale == 0.0 || (y_scale > 1e-100 && y_scale < 1e100)) y_scale <- 1.0
  y_s <- if (y_scale != 1.0) y / y_scale else y
  m <- length(x_eval)
  y_hat <- numeric(m)
  se_hat <- numeric(m)
  for (idx in seq_len(m)) {
    x0 <- x_eval[idx]
    dist <- abs(x - x0)
    ord <- order(dist)[seq_len(q)]
    d_max <- max(dist[ord])
    if (d_max <= 0.0) {
      ms <- .jg_safe_mean_and_std(y_s[ord])
      y_hat[idx] <- ms$mean * y_scale
      se_hat[idx] <- if (q > 1L && is.finite(ms$sd)) (ms$sd / sqrt(q)) * y_scale else 0.0
      next
    }
    u <- dist[ord] / (d_max * 1.0001)
    w <- (1.0 - u^3)^3
    xw <- (x[ord] - x0) / d_max
    yw <- y_s[ord]
    X <- cbind(1.0, xw)
    XtW <- t(X) * rep(w, each = 2L)
    reg <- XtW %*% X + diag(1e-12, 2L)
    xtwy <- as.numeric(XtW %*% yw)
    fit_ok <- tryCatch({
      beta <- as.numeric(solve(reg, xtwy))
      resid <- yw - as.numeric(X %*% beta)
      eff_df <- max(1.0, sum(w) - 2.0)
      s2 <- sum(w * resid * resid) / eff_df
      inv <- solve(reg)
      XtW2 <- t(X) * rep(w * w, each = 2L)
      cov_m <- inv %*% (XtW2 %*% X) %*% inv
      y_hat[idx] <<- beta[1L] * y_scale
      se_hat[idx] <<- sqrt(max(0.0, s2 * cov_m[1L, 1L])) * y_scale
      TRUE
    }, error = function(e) FALSE)
    if (!fit_ok) {
      w_sum <- sum(w)
      y_hat[idx] <- (if (w_sum > 0) sum(w * yw) / w_sum else mean(yw)) * y_scale
      se_hat[idx] <- 0.0
    }
  }
  list(fit = y_hat, se = se_hat)
}

.jg_flexplot_default_smoother <- function(x, y, method = "loess", ci_level = 0.95, n_grid = 80L, span = 0.75) {
  x_arr <- as.numeric(x)
  y_arr <- as.numeric(y)
  ok <- is.finite(x_arr) & is.finite(y_arr)
  x_arr <- x_arr[ok]
  y_arr <- y_arr[ok]
  n <- length(x_arr)
  if (n < 2L) return(NULL)
  x_min <- min(x_arr)
  x_max <- max(x_arr)
  if (x_max <= x_min) return(NULL)
  m <- tolower(trimws(as.character(method)[1L]))
  if (identical(m, "none")) return(NULL)

  x_grid <- seq(x_min, x_max, length.out = as.integer(n_grid))
  n_uniq <- length(unique(x_arr))

  if (m %in% c("loess", "smooth", "gam")) {
    if (n < 4L || n_uniq < 3L) {
      m <- "lm"
    } else {
      sm <- .jg_loess_1d_smooth(x_arr, y_arr, x_grid, span = span)
      crit <- stats::qt(0.5 + 0.5 * ci_level, df = max(1L, n - 3L))
      return(list(x = x_grid, y = sm$fit, lo = sm$fit - crit * sm$se, hi = sm$fit + crit * sm$se))
    }
  }

  deg <- 1L
  if (identical(m, "quadratic")) deg <- min(2L, n_uniq - 1L)
  if (identical(m, "cubic")) deg <- min(3L, n_uniq - 1L)

  x_mid <- 0.5 * (x_min + x_max)
  x_half <- 0.5 * (x_max - x_min)
  xs <- (x_arr - x_mid) / x_half
  xg <- (x_grid - x_mid) / x_half
  y_mid <- 0.5 * (min(y_arr) + max(y_arr))
  y_scale <- max(abs(y_arr - y_mid))
  ys <- if (is.finite(y_scale) && y_scale > 0.0) (y_arr - y_mid) / y_scale else numeric(n)

  X <- sapply(seq.int(0L, deg), function(p) xs^p)
  Xg <- sapply(seq.int(0L, deg), function(p) xg^p)
  qr_x <- qr(X)
  beta <- as.numeric(qr.coef(qr_x, ys))
  beta[!is.finite(beta)] <- 0.0
  y_hat_s <- as.numeric(Xg %*% beta)
  y_hat <- y_mid + y_hat_s * y_scale
  if (n <= deg + 1L) {
    return(list(x = x_grid, y = y_hat, lo = y_hat, hi = y_hat))
  }

  resid <- ys - as.numeric(X %*% beta)
  df_resid <- max(1L, n - (deg + 1L))
  s2 <- sum(resid * resid) / df_resid
  se_hat <- tryCatch({
    sv <- svd(crossprod(X))
    tol <- max(sv$d) * 1e-12
    d_inv <- ifelse(sv$d > tol, 1.0 / sv$d, 0.0)
    xtx_inv <- sv$v %*% (d_inv * t(sv$u))
    var_pred <- pmax(0.0, s2 * rowSums((Xg %*% xtx_inv) * Xg))
    sqrt(var_pred) * y_scale
  }, error = function(e) numeric(length(y_hat)))
  crit <- stats::qt(0.5 + 0.5 * ci_level, df = df_resid)
  list(x = x_grid, y = y_hat, lo = y_hat - crit * se_hat, hi = y_hat + crit * se_hat)
}

.jg_flexplot_method_key <- function(fit_type) {
  k <- tolower(trimws(as.character(fit_type)[1L]))
  switch(k,
    loess      = "loess",
    regression = "lm",
    lm         = "lm",
    linear     = "lm",
    quadratic  = "quadratic",
    cubic      = "cubic",
    none       = "none",
    "loess"
  )
}

.jg_flexplot_label_override <- function(override, default_val) {
  ov <- if (!is.null(override)) trimws(as.character(override)[1L]) else ""
  if (nzchar(ov)) .decode_lbl(ov) else .decode_lbl(default_val)
}

.jg_flexplot_infer_numeric <- function(vec, numeric_cols, col_name) {
  if (!is.null(numeric_cols) && col_name %in% names(numeric_cols)) {
    return(isTRUE(numeric_cols[[col_name]]))
  }
  is.numeric(vec) || is.integer(vec)
}

.jg_flexplot_infer_levels <- function(vec, level_orders, col_name) {
  raw_s <- as.character(vec)
  present_set <- unique(raw_s)
  ordered <- character(0)
  if (!is.null(level_orders) && col_name %in% names(level_orders)) {
    for (lv in as.character(level_orders[[col_name]])) {
      if (lv %in% present_set && !(lv %in% ordered)) ordered <- c(ordered, lv)
    }
  } else if (is.factor(vec)) {
    for (lv in levels(vec)) {
      if (lv %in% present_set && !(lv %in% ordered)) ordered <- c(ordered, lv)
    }
  }
  for (v in present_set) {
    if (!(v %in% ordered)) ordered <- c(ordered, v)
  }
  list(values = raw_s, levels = ordered)
}

.jg_flexplot_lookup_override_curve <- function(override_smooth_curves, rl, cl, gl) {
  if (is.null(override_smooth_curves) || length(override_smooth_curves) == 0L) return(NULL)
  nms <- names(override_smooth_curves)
  if (!is.null(nms)) {
    k1 <- paste(rl, cl, gl, sep = "|")
    if (k1 %in% nms) return(override_smooth_curves[[k1]])
    k2 <- paste(rl, cl, gl, sep = ",")
    if (k2 %in% nms) return(override_smooth_curves[[k2]])
    k3 <- paste(rl, cl, gl, sep = "::")
    if (k3 %in% nms) return(override_smooth_curves[[k3]])
  }
  NULL
}

.jg_render_flexplot_core <- function(df, dependent,
                                     variables = character(0),
                                     paneled_vars = character(0),
                                     display_names = NULL,
                                     numeric_cols = NULL,
                                     level_orders = NULL,
                                     row_ids = NULL,
                                     selectable = TRUE,
                                     alpha = 0.4,
                                     jitx = 0.1,
                                     jity = 0.0,
                                     confidence = FALSE,
                                     ci_level = 0.95,
                                     fit_type = "Loess",
                                     intervals = "Quartiles",
                                     palette = "GGplot Default",
                                     bw = FALSE,
                                     ghost = TRUE,
                                     related = FALSE,
                                     pair_ids = NULL,
                                     name_x = "",
                                     name_y = "",
                                     name_legend = "",
                                     name_cols = "",
                                     name_rows = "",
                                     n_bins = 3L,
                                     width = 600L,
                                     height = 450L,
                                     seed = 42L,
                                     smoother_fn = NULL,
                                     override_smooth_curves = NULL) {
  df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
  if (nrow(df) == 0L) stop("Dataset contains no rows.", call. = FALSE)

  vars_t <- as.character(variables)
  if (length(vars_t) > 2L) vars_t <- vars_t[1:2]
  panels_t <- as.character(paneled_vars)
  if (length(panels_t) > 2L) panels_t <- panels_t[1:2]
  used_cols <- unique(c(as.character(dependent)[1L], vars_t, panels_t))
  for (c_nm in used_cols) {
    if (!(c_nm %in% names(df))) stop(sprintf("Column '%s' not found in DataFrame.", c_nm), call. = FALSE)
  }

  n_raw <- nrow(df)
  rid_col_vals <- if (!is.null(row_ids)) {
    if (length(row_ids) != n_raw) stop("row_ids must match DataFrame height", call. = FALSE)
    as.integer(row_ids)
  } else if ("__row_id" %in% names(df)) {
    as.integer(df[["__row_id"]])
  } else if ("_row_id" %in% names(df)) {
    as.integer(df[["_row_id"]])
  } else {
    seq.int(0L, length.out = n_raw)
  }

  if (!is.null(pair_ids) && length(pair_ids) != n_raw) {
    stop("pair_ids must match DataFrame height", call. = FALSE)
  }

  keep <- rep(TRUE, n_raw)
  for (c_nm in used_cols) {
    col_v <- df[[c_nm]]
    if (is.double(col_v)) {
      keep <- keep & !is.na(col_v) & is.finite(col_v)
    } else {
      keep <- keep & !is.na(col_v)
    }
  }
  work <- df[keep, used_cols, drop = FALSE]
  if (nrow(work) == 0L) stop("No complete observations available for the selected variables.", call. = FALSE)

  rids_all <- rid_col_vals[keep]
  pair_all <- if (!is.null(pair_ids)) as.character(pair_ids)[keep] else NULL

  disp_fn <- function(col) {
    if (!is.null(display_names) && col %in% names(display_names)) {
      return(.decode_lbl(display_names[[col]]))
    }
    .decode_lbl(col)
  }

  dep_col <- as.character(dependent)[1L]
  dep_s <- work[[dep_col]]
  dep_is_num <- .jg_flexplot_infer_numeric(dep_s, numeric_cols, dep_col)
  dep_disp <- disp_fn(dep_col)

  # ── Case 1: Univariate (0 predictors and 0 panels) ─────────────────────────
  if (length(vars_t) == 0L && length(panels_t) == 0L) {
    x_lbl <- .jg_flexplot_label_override(name_x, dep_disp)
    y_lbl <- .jg_flexplot_label_override(name_y, "Count")
    if (dep_is_num) {
      y_arr <- as.numeric(dep_s)
      y_arr <- y_arr[is.finite(y_arr)]
      if (length(y_arr) < 1L) stop(sprintf("Variable '%s' has no finite observations.", dep_disp), call. = FALSE)
      edges <- jg_histogram_bin_edges(y_arr, bin_width_type = "sturges")$edges
      chart <- jg_histogram(y_arr, breaks = edges, x_label = x_lbl, y_label = y_lbl, width = width, height = height)
      return(list(chart = chart, width = as.integer(width), height = as.integer(height)))
    }
    lv <- .jg_flexplot_infer_levels(dep_s, level_orders, dep_col)
    cnts <- vapply(lv$levels, function(c_l) sum(lv$values == c_l), numeric(1L))
    chart <- jg_frequency_bar(
      lv$levels, cnts,
      category_order = lv$levels,
      category_label = x_lbl,
      y_label        = y_lbl,
      width          = width,
      height         = height
    )
    return(list(chart = chart, width = as.integer(width), height = as.integer(height)))
  }

  # Panel columns (up to 2: col_panel, row_panel)
  col_var <- if (length(panels_t) >= 1L) panels_t[1L] else ""
  row_var <- if (length(panels_t) >= 2L) panels_t[2L] else ""
  col_title <- .jg_flexplot_label_override(name_cols, if (nzchar(col_var)) disp_fn(col_var) else "")
  row_title <- .jg_flexplot_label_override(name_rows, if (nzchar(row_var)) disp_fn(row_var) else "")

  extract_binned_or_cat <- function(col_name) {
    s <- work[[col_name]]
    if (.jg_flexplot_infer_numeric(s, numeric_cols, col_name)) {
      return(jg_bin_continuous(as.numeric(s), n_bins = n_bins))
    }
    lv <- .jg_flexplot_infer_levels(s, level_orders, col_name)
    list(values = lv$values, labels = lv$levels)
  }

  if (nzchar(col_var)) {
    cv <- extract_binned_or_cat(col_var)
    col_vals <- cv$values; col_levels <- cv$labels
  } else {
    col_vals <- rep("__all__", nrow(work)); col_levels <- "__all__"
  }
  if (nzchar(row_var)) {
    rv <- extract_binned_or_cat(row_var)
    row_vals <- rv$values; row_levels <- rv$labels
  } else {
    row_vals <- rep("__all__", nrow(work)); row_levels <- "__all__"
  }
  is_paneled <- nzchar(col_var) || nzchar(row_var)
  multi_panel <- length(col_levels) > 1L || length(row_levels) > 1L

  panel_title_str <- function(cl, rl) {
    parts <- character(0)
    if (nzchar(col_var)) parts <- c(parts, sprintf("%s: %s", col_title, cl))
    if (nzchar(row_var)) parts <- c(parts, sprintf("%s: %s", row_title, rl))
    if (length(parts) > 0L) paste(parts, collapse = " | ") else ""
  }

  # ── Case 2: 0 predictors + paneled_vars -> paneled univariate ──────────────
  if (length(vars_t) == 0L && is_paneled) {
    x_lbl <- .jg_flexplot_label_override(name_x, dep_disp)
    y_lbl <- .jg_flexplot_label_override(name_y, "Count")
    cell_w <- max(180L, min(320L, as.integer(width %/% max(1L, length(col_levels)))))
    cell_h <- max(160L, min(280L, as.integer(height %/% max(1L, length(row_levels)))))

    if (dep_is_num) {
      all_y <- as.numeric(dep_s)
      edges <- jg_histogram_bin_edges(all_y, bin_width_type = "sturges")$edges
      x_dom <- c(edges[1L], edges[length(edges)])
      vrows <- list()
      for (rl in row_levels) {
        hcells <- list()
        for (cl in col_levels) {
          idx_p <- which(col_vals == cl & row_vals == rl)
          sub_y <- all_y[idx_p]
          cnts <- if (length(sub_y) > 0L) {
            as.integer(graphics::hist(sub_y, breaks = edges, plot = FALSE)$counts)
          } else {
            integer(length(edges) - 1L)
          }
          hdf <- data.frame(b0 = edges[-length(edges)], b1 = edges[-1L], count = cnts)
          p <- vl_chart(hdf) |>
            vl_mark_bar(opacity = 0.82, clip = TRUE) |>
            vl_encode(
              x  = vl_q("b0", bin = list(binned = TRUE), title = x_lbl, scale = vl_scale(domain = x_dom)),
              x2 = vl_field("b1"),
              y  = vl_q("count", title = y_lbl)
            ) |>
            vl_properties(width = cell_w, height = cell_h)
          pt <- panel_title_str(cl, rl)
          if (nzchar(pt)) p <- p |> vl_properties(title = pt)
          hcells[[length(hcells) + 1L]] <- p
        }
        vrows[[length(vrows) + 1L]] <- if (length(hcells) > 1L) vl_hconcat(hcells, spacing = 10L) else hcells[[1L]]
      }
      chart <- if (length(vrows) > 1L) vl_vconcat(vrows, spacing = 10L) else vrows[[1L]]
      if (multi_panel) chart <- chart |> vl_resolve_scale(x = "shared", y = "shared")
      return(list(chart = chart, width = cell_w * length(col_levels) + 60L, height = cell_h * length(row_levels) + 60L))
    }

    lv_all <- .jg_flexplot_infer_levels(dep_s, level_orders, dep_col)
    all_s <- lv_all$values; cats <- lv_all$levels
    vrows_c <- list()
    for (rl in row_levels) {
      hcells_c <- list()
      for (cl in col_levels) {
        idx_p <- which(col_vals == cl & row_vals == rl)
        sub_s <- all_s[idx_p]
        cnts <- vapply(cats, function(c_l) sum(sub_s == c_l), integer(1L))
        cdf <- data.frame(cat = cats, count = cnts, stringsAsFactors = FALSE)
        p <- vl_chart(cdf) |>
          vl_mark_bar(opacity = 0.85, clip = TRUE) |>
          vl_encode(x = vl_n("cat", title = x_lbl, sort = cats), y = vl_q("count", title = y_lbl)) |>
          vl_properties(width = cell_w, height = cell_h)
        pt <- panel_title_str(cl, rl)
        if (nzchar(pt)) p <- p |> vl_properties(title = pt)
        hcells_c[[length(hcells_c) + 1L]] <- p
      }
      vrows_c[[length(vrows_c) + 1L]] <- if (length(hcells_c) > 1L) vl_hconcat(hcells_c, spacing = 10L) else hcells_c[[1L]]
    }
    chart <- if (length(vrows_c) > 1L) vl_vconcat(vrows_c, spacing = 10L) else vrows_c[[1L]]
    if (multi_panel) chart <- chart |> vl_resolve_scale(y = "shared")
    return(list(chart = chart, width = cell_w * length(col_levels) + 60L, height = cell_h * length(row_levels) + 60L))
  }

  # Predictors (1 or 2)
  x_var <- vars_t[1L]
  x_s <- work[[x_var]]
  x_is_num <- .jg_flexplot_infer_numeric(x_s, numeric_cols, x_var)
  x_label <- .jg_flexplot_label_override(name_x, disp_fn(x_var))
  y_label <- .jg_flexplot_label_override(name_y, dep_disp)

  grp_var <- if (length(vars_t) >= 2L) vars_t[2L] else ""
  grp_label <- .jg_flexplot_label_override(name_legend, if (nzchar(grp_var)) disp_fn(grp_var) else "")
  has_grp <- nzchar(grp_var)
  if (has_grp) {
    gv_ext <- extract_binned_or_cat(grp_var)
    grp_vals <- gv_ext$values; grp_levels <- gv_ext$labels
  } else {
    grp_vals <- rep("__all__", nrow(work)); grp_levels <- "__all__"
  }

  # ── Case 3: Categorical DV + Predictors (Association Plot) ─────────────────
  if (!dep_is_num) {
    dv_inf <- .jg_flexplot_infer_levels(dep_s, level_orders, dep_col)
    y_str <- dv_inf$values; dep_levels <- dv_inf$levels
    x_cat <- if (x_is_num) jg_bin_continuous(as.numeric(x_s), n_bins = n_bins) else extract_binned_or_cat(x_var)
    x_cat_vals <- x_cat$values; x_cat_levels <- x_cat$labels

    c_scale <- jg_discrete_color_scale(dep_levels, palette, grayscale = isTRUE(bw))
    cell_w <- max(220L, min(460L, as.integer(width %/% max(1L, length(col_levels)))))
    cell_h <- max(200L, min(360L, as.integer(height %/% max(1L, length(row_levels)))))

    vrows_cat <- list()
    for (rl in row_levels) {
      hcells_cat <- list()
      for (cl in col_levels) {
        idx_p <- which(col_vals == cl & row_vals == rl)
        bar_parts <- list()
        for (xv in x_cat_levels) {
          sub_idx <- idx_p[x_cat_vals[idx_p] == xv]
          tot <- max(1L, length(sub_idx))
          for (dv_lvl in dep_levels) {
            cnt <- sum(y_str[sub_idx] == dv_lvl)
            bar_parts[[length(bar_parts) + 1L]] <- data.frame(
              x = xv, y_lvl = dv_lvl, prop = cnt / tot, count = cnt, stringsAsFactors = FALSE
            )
          }
        }
        bdf <- do.call(rbind, bar_parts)
        p <- vl_chart(bdf) |>
          vl_mark_bar(opacity = 0.88, clip = TRUE) |>
          vl_encode(
            x       = vl_n("x", title = x_label, sort = x_cat_levels),
            xOffset = vl_n("y_lvl", sort = dep_levels),
            y       = vl_q("prop", title = sprintf("Proportion (%s)", y_label), scale = vl_scale(domain = c(0.0, 1.0))),
            color   = vl_n("y_lvl", title = y_label, sort = dep_levels, scale = c_scale, legend = vl_legend(title = y_label)),
            tooltip = list(
              vl_tooltip("x:N", title = x_label),
              vl_tooltip("y_lvl:N", title = y_label),
              vl_tooltip("count:Q", title = "Count"),
              vl_tooltip("prop:Q", format = ".3f", title = "Proportion")
            )
          ) |>
          vl_properties(width = cell_w, height = cell_h)
        pt <- panel_title_str(cl, rl)
        if (nzchar(pt)) p <- p |> vl_properties(title = pt)
        hcells_cat[[length(hcells_cat) + 1L]] <- p
      }
      vrows_cat[[length(vrows_cat) + 1L]] <- if (length(hcells_cat) > 1L) vl_hconcat(hcells_cat, spacing = 10L) else hcells_cat[[1L]]
    }
    chart <- if (length(vrows_cat) > 1L) vl_vconcat(vrows_cat, spacing = 10L) else vrows_cat[[1L]]
    if (multi_panel) {
      chart <- chart |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
    }
    return(list(chart = chart, width = cell_w * length(col_levels) + 80L, height = cell_h * length(row_levels) + 60L))
  }

  # ── Case 4: Continuous DV + Predictors (+ Optional Panels) ─────────────────
  y_all <- as.numeric(dep_s)
  y_min <- min(y_all); y_max <- max(y_all)
  y_span <- if (y_max > y_min) (y_max - y_min) else 1.0
  y_dom <- c(y_min - 0.08 * y_span, y_max + 0.08 * y_span)
  y_scale <- vl_scale(domain = y_dom, zero = FALSE)

  color_scale <- if (has_grp) jg_discrete_color_scale(grp_levels, palette, grayscale = isTRUE(bw)) else NULL
  single_color <- if (isTRUE(bw)) jg_resolve_discrete_palette(palette, 1L, grayscale = TRUE)[1L] else "#333333"
  method_key <- .jg_flexplot_method_key(fit_type)
  eff_selectable <- isTRUE(selectable) && !multi_panel

  cell_w <- if (!is_paneled) as.integer(width) else max(220L, min(360L, as.integer(width %/% max(1L, length(col_levels)))))
  cell_h <- if (!is_paneled) as.integer(height) else max(200L, min(320L, as.integer(height %/% max(1L, length(row_levels)))))

  panel_coords <- list()
  for (rl in row_levels) {
    for (cl in col_levels) panel_coords[[length(panel_coords) + 1L]] <- c(rl, cl)
  }
  ref_idx_p <- as.integer(length(panel_coords) %/% 2L) + 1L
  ref_panel <- panel_coords[[ref_idx_p]]
  is_ref_panel <- function(rl, cl) identical(rl, ref_panel[1L]) && identical(cl, ref_panel[2L])

  # ── Subcase 4A: Categorical Primary X Predictor (Beeswarm + Intervals) ─────
  if (!x_is_num) {
    x_ext <- extract_binned_or_cat(x_var)
    x_vals <- x_ext$values; x_levels <- x_ext$labels
    tick_vals <- seq.int(0L, length.out = length(x_levels))
    x_axis <- vl_axis(values = tick_vals, labelExpr = jg_build_label_expr(x_levels), grid = FALSE, title = x_label)
    x_scale <- vl_scale(domain = c(-0.5, length(x_levels) - 0.5))

    ref_sum_parts <- list()
    if (isTRUE(ghost) && multi_panel) {
      ref_idx <- which(row_vals == ref_panel[1L] & col_vals == ref_panel[2L])
      for (gl in grp_levels) {
        for (xi in seq_along(x_levels)) {
          xl <- x_levels[xi]
          sub_y <- y_all[ref_idx[x_vals[ref_idx] == xl & grp_vals[ref_idx] == gl]]
          if (length(sub_y) > 0L) {
            sm <- jg_compute_panel_summary(sub_y, intervals = intervals, ci_level = ci_level)
            ref_sum_parts[[length(ref_sum_parts) + 1L]] <- data.frame(
              x_pos = as.numeric(xi - 1L), center = sm$center, grp = gl, stringsAsFactors = FALSE
            )
          }
        }
      }
    }
    ref_summary_df <- if (length(ref_sum_parts) > 0L) do.call(rbind, ref_sum_parts) else NULL

    vrows_b <- list()
    seed_step <- 0L
    jaspNg::jasp_with_seed(as.integer(seed), {
      for (rl in row_levels) {
        hcells_b <- list()
        for (cl in col_levels) {
          idx_p <- which(row_vals == rl & col_vals == cl)
          pt_parts <- list()
          sum_parts <- list()
          rel_parts <- list()
          n_g <- max(1L, length(grp_levels))

          for (g_i in seq_along(grp_levels)) {
            gl <- grp_levels[g_i]
            dodge <- if (has_grp) ((g_i - 1L) - 0.5 * (n_g - 1.0)) * (0.24 / max(1.0, n_g - 0.5)) else 0.0
            for (xi in seq_along(x_levels)) {
              xl <- x_levels[xi]
              cell_i <- idx_p[x_vals[idx_p] == xl & grp_vals[idx_p] == gl]
              if (length(cell_i) == 0L) next
              gv <- y_all[cell_i]
              max_j <- min(0.28 / max(1L, n_g), as.numeric(jitx))
              seed_step <- seed_step + 1L
              j_x <- jg_beeswarm_offsets(gv, max_j, seed = as.integer(seed) + seed_step)
              j_y <- if (jity > 0.0) stats::runif(length(cell_i), -jity * 0.1 * y_span, jity * 0.1 * y_span) else numeric(length(cell_i))

              px_vals <- (xi - 1.0) + dodge + j_x
              py_vals <- gv + j_y
              if (eff_selectable) {
                pt_parts[[length(pt_parts) + 1L]] <- data.frame(
                  `_row_id` = rids_all[cell_i],
                  x_pos     = px_vals,
                  x_lbl     = rep(xl, length(cell_i)),
                  y         = py_vals,
                  raw_y     = gv,
                  grp       = rep(gl, length(cell_i)),
                  check.names = FALSE,
                  stringsAsFactors = FALSE
                )
              } else {
                pt_parts[[length(pt_parts) + 1L]] <- data.frame(
                  x_pos = px_vals,
                  x_lbl = rep(xl, length(cell_i)),
                  y     = py_vals,
                  raw_y = gv,
                  grp   = rep(gl, length(cell_i)),
                  stringsAsFactors = FALSE
                )
              }
              if (isTRUE(related)) {
                pids <- if (!is.null(pair_all)) pair_all[cell_i] else paste0(gl, "::", seq_along(cell_i) - 1L)
                rel_parts[[length(rel_parts) + 1L]] <- data.frame(
                  x_pos = px_vals,
                  x_idx = rep(xi - 1L, length(cell_i)),
                  y     = py_vals,
                  pair  = pids,
                  grp   = rep(gl, length(cell_i)),
                  stringsAsFactors = FALSE
                )
              }
              sm <- jg_compute_panel_summary(gv, intervals = intervals, ci_level = ci_level)
              sum_parts[[length(sum_parts) + 1L]] <- data.frame(
                x_pos  = (xi - 1.0) + dodge,
                x_idx  = xi - 1L,
                x_lbl  = xl,
                center = sm$center,
                lo     = sm$lo,
                hi     = sm$hi,
                grp    = gl,
                stringsAsFactors = FALSE
              )
            }
          }

          layers_p <- list()
          grp_c_enc <- if (has_grp && !is.null(color_scale)) {
            vl_n("grp", title = grp_label, sort = grp_levels, scale = color_scale, legend = vl_legend(title = grp_label))
          } else {
            NULL
          }

          if (isTRUE(related) && length(rel_parts) > 0L && length(x_levels) > 1L) {
            rel_df <- do.call(rbind, rel_parts)
            layers_p[[length(layers_p) + 1L]] <- vl_chart(rel_df) |>
              vl_mark_line(opacity = 0.28, strokeWidth = 1.0, clip = TRUE) |>
              vl_encode(
                x      = vl_q("x_pos", axis = x_axis, scale = x_scale, title = x_label),
                y      = vl_q("y", scale = y_scale, title = y_label),
                detail = vl_n("pair"),
                order  = vl_q("x_idx"),
                color  = if (!is.null(grp_c_enc)) grp_c_enc else vl_value(single_color)
              )
          }

          if (isTRUE(ghost) && multi_panel && !is_ref_panel(rl, cl) && !is.null(ref_summary_df)) {
            layers_p[[length(layers_p) + 1L]] <- vl_chart(ref_summary_df) |>
              vl_mark_line(color = "#C30000", opacity = 0.35, strokeDash = c(5, 4), strokeWidth = 1.8, clip = TRUE) |>
              vl_encode(
                x      = vl_q("x_pos", axis = x_axis, scale = x_scale, title = x_label),
                y      = vl_q("center", scale = y_scale, title = y_label),
                detail = vl_n("grp")
              )
          }

          if (length(pt_parts) > 0L) {
            pdf <- do.call(rbind, pt_parts)
            pt_tt <- list(
              vl_tooltip("x_lbl:N", title = x_label),
              vl_tooltip("raw_y:Q", format = ".3f", title = y_label)
            )
            if (eff_selectable) pt_tt <- c(list(vl_tooltip("_row_id:Q", title = "Row")), pt_tt)
            if (has_grp) {
              if (eff_selectable) {
                pt_tt <- c(pt_tt[1:2], list(vl_tooltip("grp:N", title = grp_label)), pt_tt[3])
              } else {
                pt_tt <- c(pt_tt[1], list(vl_tooltip("grp:N", title = grp_label)), pt_tt[2])
              }
            }
            if (eff_selectable) {
              layers_p[[length(layers_p) + 1L]] <- vl_chart(pdf) |>
                vl_mark_circle(size = 40, clip = TRUE) |>
                vl_encode(
                  x       = vl_q("x_pos", axis = x_axis, scale = x_scale, title = x_label),
                  y       = vl_q("y", scale = y_scale, title = y_label),
                  color   = if (!is.null(grp_c_enc)) grp_c_enc else vl_value(single_color),
                  opacity = vl_cond("jasp_select", max(0.1, alpha), max(0.05, alpha * 0.25)),
                  tooltip = pt_tt
                ) |>
                vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
            } else {
              layers_p[[length(layers_p) + 1L]] <- vl_chart(pdf) |>
                vl_mark_circle(size = 34, opacity = max(0.1, alpha), clip = TRUE) |>
                vl_encode(
                  x       = vl_q("x_pos", axis = x_axis, scale = x_scale, title = x_label),
                  y       = vl_q("y", scale = y_scale, title = y_label),
                  color   = if (!is.null(grp_c_enc)) grp_c_enc else vl_value(single_color),
                  tooltip = pt_tt
                )
            }
          }

          if (length(sum_parts) > 0L) {
            sdf <- do.call(rbind, sum_parts)
            s_col <- if (!is.null(grp_c_enc)) grp_c_enc else vl_value(if (!isTRUE(bw)) "#B22222" else "#111111")
            if (length(x_levels) > 1L) {
              layers_p[[length(layers_p) + 1L]] <- vl_chart(sdf) |>
                vl_mark_line(strokeWidth = 1.8, opacity = 0.85, clip = TRUE) |>
                vl_encode(
                  x     = vl_q("x_pos", axis = x_axis, scale = x_scale, title = x_label),
                  y     = vl_q("center", scale = y_scale, title = y_label),
                  color = s_col,
                  order = vl_q("x_idx")
                )
            }
            layers_p[[length(layers_p) + 1L]] <- vl_chart(sdf) |>
              vl_mark_rule(strokeWidth = 2.2, clip = TRUE) |>
              vl_encode(
                x     = vl_q("x_pos", axis = x_axis, scale = x_scale, title = x_label),
                y     = vl_q("lo", scale = y_scale, title = y_label),
                y2    = vl_field("hi"),
                color = s_col
              )
            layers_p[[length(layers_p) + 1L]] <- vl_chart(sdf) |>
              vl_mark_point(filled = TRUE, size = 90, clip = TRUE) |>
              vl_encode(
                x     = vl_q("x_pos", axis = x_axis, scale = x_scale, title = x_label),
                y     = vl_q("center", scale = y_scale, title = y_label),
                color = s_col,
                tooltip = list(
                  vl_tooltip("x_lbl:N", title = x_label),
                  vl_tooltip("center:Q", format = ".3f", title = "Center"),
                  vl_tooltip("lo:Q", format = ".3f", title = "Lower"),
                  vl_tooltip("hi:Q", format = ".3f", title = "Upper")
                )
              )
          }

          if (length(layers_p) == 0L) {
            layers_p[[1L]] <- vl_chart(data.frame(t = "No data", stringsAsFactors = FALSE)) |>
              vl_mark_text() |>
              vl_encode(text = vl_text("t"))
          }
          panel_ch <- vl_layer(layers_p) |> vl_properties(width = cell_w, height = cell_h)
          pt <- panel_title_str(cl, rl)
          if (nzchar(pt)) panel_ch <- panel_ch |> vl_properties(title = pt)
          hcells_b[[length(hcells_b) + 1L]] <- panel_ch
        }
        vrows_b[[length(vrows_b) + 1L]] <- if (length(hcells_b) > 1L) vl_hconcat(hcells_b, spacing = 12L) else hcells_b[[1L]]
      }
    })

    chart <- if (length(vrows_b) > 1L) vl_vconcat(vrows_b, spacing = 12L) else vrows_b[[1L]]
    if (has_grp) {
      chart <- chart |> vl_resolve_scale(color = "shared") |> vl_resolve_legend(color = "shared")
    }
    return(list(chart = chart, width = cell_w * length(col_levels) + 80L, height = cell_h * length(row_levels) + 60L))
  }

  # ── Subcase 4B: Continuous Primary X Predictor (Scatter + Smoother + Ghost) ─
  x_all <- as.numeric(x_s)
  x_min <- min(x_all); x_max <- max(x_all)
  x_span <- if (x_max > x_min) (x_max - x_min) else 1.0
  x_dom <- c(x_min - 0.05 * x_span, x_max + 0.05 * x_span)
  x_scale_q <- vl_scale(domain = x_dom, zero = FALSE)

  smooth_by_panel <- list()
  p_key <- function(rl, cl) paste(rl, cl, sep = "\x1f")

  if (!is.null(override_smooth_curves)) {
    for (pc in panel_coords) {
      rl <- pc[1L]; cl <- pc[2L]
      s_parts <- list()
      for (gl in grp_levels) {
        curve <- .jg_flexplot_lookup_override_curve(override_smooth_curves, rl, cl, gl)
        if (is.null(curve)) next
        xg <- as.numeric(curve$x %||% curve[[1L]])
        yh <- as.numeric(curve$y %||% curve[[2L]])
        ok_c <- is.finite(xg) & is.finite(yh)
        if (any(ok_c)) {
          s_parts[[length(s_parts) + 1L]] <- data.frame(
            x = xg[ok_c], y = yh[ok_c], lo = yh[ok_c], hi = yh[ok_c],
            grp = rep(gl, sum(ok_c)), stringsAsFactors = FALSE
          )
        }
      }
      if (length(s_parts) > 0L) smooth_by_panel[[p_key(rl, cl)]] <- do.call(rbind, s_parts)
    }
  } else if (!identical(method_key, "none")) {
    for (pc in panel_coords) {
      rl <- pc[1L]; cl <- pc[2L]
      idx_p <- which(row_vals == rl & col_vals == cl)
      s_parts <- list()
      for (gl in grp_levels) {
        g_i <- idx_p[grp_vals[idx_p] == gl]
        if (length(g_i) < 2L) next
        fit <- if (is.null(smoother_fn)) {
          .jg_flexplot_default_smoother(x_all[g_i], y_all[g_i], method = method_key, ci_level = ci_level)
        } else {
          tryCatch(
            smoother_fn(x_all[g_i], y_all[g_i], method = method_key, ci_level = ci_level),
            error = function(e) smoother_fn(x_all[g_i], y_all[g_i], method_key, ci_level)
          )
        }
        if (is.null(fit)) next
        xg  <- as.numeric(fit$x %||% fit[[1L]])
        yh  <- as.numeric(fit$y %||% fit[[2L]])
        clo <- as.numeric(fit$lo %||% fit[[3L]])
        chi <- as.numeric(fit$hi %||% fit[[4L]])
        ok_f <- is.finite(xg) & is.finite(yh) & is.finite(clo) & is.finite(chi)
        if (any(ok_f)) {
          s_parts[[length(s_parts) + 1L]] <- data.frame(
            x = xg[ok_f], y = yh[ok_f], lo = clo[ok_f], hi = chi[ok_f],
            grp = rep(gl, sum(ok_f)), stringsAsFactors = FALSE
          )
        }
      }
      if (length(s_parts) > 0L) smooth_by_panel[[p_key(rl, cl)]] <- do.call(rbind, s_parts)
    }
  }

  ref_ghost_df <- if (isTRUE(ghost) && multi_panel && (!identical(method_key, "none") || !is.null(override_smooth_curves))) {
    smooth_by_panel[[p_key(ref_panel[1L], ref_panel[2L])]]
  } else {
    NULL
  }

  grp_c_enc <- if (has_grp && !is.null(color_scale)) {
    vl_n("grp", title = grp_label, sort = grp_levels, scale = color_scale, legend = vl_legend(title = grp_label))
  } else {
    NULL
  }
  grp_s_enc <- if (has_grp) {
    vl_n("grp", title = grp_label, sort = grp_levels, legend = vl_legend(title = grp_label))
  } else {
    NULL
  }

  vrows_s <- list()
  jaspNg::jasp_with_seed(as.integer(seed), {
    for (rl in row_levels) {
      hcells_s <- list()
      for (cl in col_levels) {
        idx_p <- which(row_vals == rl & col_vals == cl)
        layers_q <- list()

        if (!is.null(ref_ghost_df) && !is_ref_panel(rl, cl)) {
          layers_q[[length(layers_q) + 1L]] <- vl_chart(ref_ghost_df) |>
            vl_mark_line(color = "#C30000", opacity = 0.35, strokeDash = c(5, 4), strokeWidth = 1.8, clip = TRUE) |>
            vl_encode(
              x      = vl_q("x", title = x_label, scale = x_scale_q),
              y      = vl_q("y", title = y_label, scale = y_scale),
              detail = vl_n("grp")
            )
        }

        if (length(idx_p) > 0L) {
          jx <- if (jitx > 0.0) stats::runif(length(idx_p), -jitx * 0.08 * x_span, jitx * 0.08 * x_span) else numeric(length(idx_p))
          jy <- if (jity > 0.0) stats::runif(length(idx_p), -jity * 0.08 * y_span, jity * 0.08 * y_span) else numeric(length(idx_p))
          pdf <- if (eff_selectable) {
            data.frame(
              `_row_id` = rids_all[idx_p],
              x         = x_all[idx_p] + jx,
              y         = y_all[idx_p] + jy,
              raw_x     = x_all[idx_p],
              raw_y     = y_all[idx_p],
              grp       = grp_vals[idx_p],
              check.names = FALSE,
              stringsAsFactors = FALSE
            )
          } else {
            data.frame(
              x     = x_all[idx_p] + jx,
              y     = y_all[idx_p] + jy,
              raw_x = x_all[idx_p],
              raw_y = y_all[idx_p],
              grp   = grp_vals[idx_p],
              stringsAsFactors = FALSE
            )
          }
          p_tt <- list(
            vl_tooltip("raw_x:Q", format = ".3f", title = x_label),
            vl_tooltip("raw_y:Q", format = ".3f", title = y_label)
          )
          if (eff_selectable) p_tt <- c(list(vl_tooltip("_row_id:Q", title = "Row")), p_tt)
          if (has_grp) p_tt[[length(p_tt) + 1L]] <- vl_tooltip("grp:N", title = grp_label)

          p_enc <- list(
            x       = vl_q("x", title = x_label, scale = x_scale_q),
            y       = vl_q("y", title = y_label, scale = y_scale),
            color   = if (!is.null(grp_c_enc)) grp_c_enc else vl_value(single_color),
            tooltip = p_tt
          )
          if (!is.null(grp_s_enc)) p_enc$shape <- grp_s_enc

          if (eff_selectable) {
            p_enc$opacity <- vl_cond("jasp_select", max(0.1, alpha), max(0.05, alpha * 0.25))
            layers_q[[length(layers_q) + 1L]] <- do.call(
              vl_encode,
              c(list(vl_chart(pdf) |> vl_mark_point(filled = TRUE, size = 46, clip = TRUE)), p_enc)
            ) |> vl_params(vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
          } else {
            layers_q[[length(layers_q) + 1L]] <- do.call(
              vl_encode,
              c(list(vl_chart(pdf) |> vl_mark_point(filled = TRUE, size = 38, opacity = max(0.1, alpha), clip = TRUE)), p_enc)
            )
          }
        }

        sdf <- smooth_by_panel[[p_key(rl, cl)]]
        if (!is.null(sdf) && nrow(sdf) > 0L) {
          if (isTRUE(confidence) && is.null(override_smooth_curves)) {
            layers_q[[length(layers_q) + 1L]] <- vl_chart(sdf) |>
              vl_mark_area(opacity = 0.2, clip = TRUE) |>
              vl_encode(
                x     = vl_q("x", title = x_label, scale = x_scale_q),
                y     = vl_q("lo", title = y_label, scale = y_scale),
                y2    = vl_field("hi"),
                color = if (!is.null(grp_c_enc)) grp_c_enc else vl_value("#444444")
              )
          }
          layers_q[[length(layers_q) + 1L]] <- vl_chart(sdf) |>
            vl_mark_line(strokeWidth = 2.2, clip = TRUE) |>
            vl_encode(
              x     = vl_q("x", title = x_label, scale = x_scale_q),
              y     = vl_q("y", title = y_label, scale = y_scale),
              color = if (!is.null(grp_c_enc)) grp_c_enc else vl_value(if (!isTRUE(bw)) "#1F5A9C" else "#111111")
            )
        }

        if (length(layers_q) == 0L) {
          layers_q[[1L]] <- vl_chart(data.frame(t = "No data", stringsAsFactors = FALSE)) |>
            vl_mark_text() |>
            vl_encode(text = vl_text("t"))
        }
        panel_ch <- vl_layer(layers_q) |> vl_properties(width = cell_w, height = cell_h)
        pt <- panel_title_str(cl, rl)
        if (nzchar(pt)) panel_ch <- panel_ch |> vl_properties(title = pt)
        hcells_s[[length(hcells_s) + 1L]] <- panel_ch
      }
      vrows_s[[length(vrows_s) + 1L]] <- if (length(hcells_s) > 1L) vl_hconcat(hcells_s, spacing = 12L) else hcells_s[[1L]]
    }
  })

  chart <- if (length(vrows_s) > 1L) vl_vconcat(vrows_s, spacing = 12L) else vrows_s[[1L]]
  if (has_grp) {
    chart <- chart |>
      vl_resolve_scale(color = "shared", shape = "shared") |>
      vl_resolve_legend(color = "shared", shape = "shared")
  }
  list(chart = chart, width = cell_w * length(col_levels) + 80L, height = cell_h * length(row_levels) + 60L)
}

#' Build a theme-free Vega-Lite v6 Flexplot covering 0/1/2 predictors and 0/1/2 panel variables.
#' 1:1 parity with Python `jasp_graphs.flexplot.build_flexplot_chart`.
#' @export
jg_build_flexplot <- function(df, dependent,
                              variables = character(0),
                              paneled_vars = character(0),
                              display_names = NULL,
                              numeric_cols = NULL,
                              level_orders = NULL,
                              row_ids = NULL,
                              selectable = TRUE,
                              alpha = 0.4,
                              jitx = 0.1,
                              jity = 0.0,
                              confidence = FALSE,
                              ci_level = 0.95,
                              fit_type = "Loess",
                              intervals = "Quartiles",
                              palette = "GGplot Default",
                              bw = FALSE,
                              ghost = TRUE,
                              related = FALSE,
                              pair_ids = NULL,
                              name_x = "",
                              name_y = "",
                              name_legend = "",
                              name_cols = "",
                              name_rows = "",
                              n_bins = 3L,
                              width = 600L,
                              height = 450L,
                              seed = 42L,
                              smoother_fn = NULL,
                              override_smooth_curves = NULL) {
  .jg_render_flexplot_core(
    df = df, dependent = dependent,
    variables = variables, paneled_vars = paneled_vars,
    display_names = display_names, numeric_cols = numeric_cols,
    level_orders = level_orders, row_ids = row_ids,
    selectable = selectable, alpha = alpha, jitx = jitx, jity = jity,
    confidence = confidence, ci_level = ci_level, fit_type = fit_type,
    intervals = intervals, palette = palette, bw = bw, ghost = ghost,
    related = related, pair_ids = pair_ids,
    name_x = name_x, name_y = name_y, name_legend = name_legend,
    name_cols = name_cols, name_rows = name_rows,
    n_bins = n_bins, width = width, height = height, seed = seed,
    smoother_fn = smoother_fn, override_smooth_curves = override_smooth_curves
  )$chart
}

#' Convenience wrapper around `jg_build_flexplot` returning `list(chart, width, height)` or `list(error)`.
#' 1:1 parity with Python `jasp_graphs.flexplot.render_flexplot`.
#' @export
jg_render_flexplot <- function(df, dependent,
                               variables = character(0),
                               paneled_vars = character(0),
                               ...) {
  tryCatch(
    .jg_render_flexplot_core(df = df, dependent = dependent, variables = variables, paneled_vars = paneled_vars, ...),
    error = function(e) list(error = conditionMessage(e))
  )
}
