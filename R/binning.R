# Shared R-parity histogram binning, nice break helpers, and Gaussian / FFT KDE
# matching Python `jasp_graphs.binning`.

.jg_safe_mean_and_std <- function(arr) {
  n <- length(arr)
  if (n == 0L) return(list(mean = NA_real_, sd = NA_real_))
  scale <- max(abs(arr))
  if (!is.finite(scale)) return(list(mean = NA_real_, sd = NA_real_))
  if (scale == 0.0) {
    return(list(mean = 0.0, sd = if (n > 1L) 0.0 else NA_real_))
  }
  if (scale > 1e-100 && scale < 1e100) {
    m <- mean(arr)
    if (n <= 1L) return(list(mean = m, sd = NA_real_))
    return(list(mean = m, sd = stats::sd(arr)))
  }
  scaled <- arr / scale
  mean_s <- mean(scaled)
  m <- mean_s * scale
  if (n <= 1L) return(list(mean = m, sd = NA_real_))
  dev <- scaled - mean_s
  dev_scale <- max(abs(dev))
  if (dev_scale == 0.0) return(list(mean = m, sd = 0.0))
  list(mean = m, sd = stats::sd(dev / dev_scale) * dev_scale * scale)
}

.jg_safe_std <- function(arr) {
  .jg_safe_mean_and_std(arr)$sd
}

#' Compute nice round break points via R `base::pretty`.
#'
#' @param lo Numeric lower bound.
#' @param hi Numeric upper bound.
#' @param n Target number of intervals (default 5L).
#' @param min_n Minimum number of intervals (default 1L).
#' @return Numeric vector of nice break points covering `[lo, hi]`.
#' @export
jg_pretty_breaks <- function(lo, hi, n = 5L, min_n = 1L) {
  lo <- as.numeric(lo)[1L]
  hi <- as.numeric(hi)[1L]
  if (!is.finite(lo) || !is.finite(hi)) {
    stop("jg_pretty_breaks requires finite lo and hi", call. = FALSE)
  }
  base::pretty(c(lo, hi), n = max(1L, as.integer(n)), min.n = max(0L, as.integer(min_n)))
}

#' Compute Classic JASP / R `graphics::hist` bin edges across Sturges, Scott, Doane, FD, and manual rules.
#'
#' Returns `list(edges = numeric(), capped = logical(1))`.
#'
#' @param x Numeric vector.
#' @param bin_width_type One of `"sturges"`, `"scott"`, `"doane"`, `"fd"`, `"manual"`.
#' @param manual_bins Number of bins when `bin_width_type == "manual"`.
#' @param use_pretty Logical; snap automatic rules via `base::pretty()` (default TRUE).
#' @return Named list with `edges` and `capped`.
#' @export
jg_histogram_bin_edges <- function(x, bin_width_type = "sturges", manual_bins = 30L, use_pretty = TRUE) {
  arr <- as.numeric(x)
  arr <- arr[is.finite(arr)]
  n <- length(arr)
  if (n == 0L) {
    return(list(edges = c(0.0, 1.0), capped = FALSE))
  }
  lo <- min(arr)
  hi <- max(arr)
  if (lo == hi) {
    pad <- if (lo != 0.0) abs(lo) * 0.1 else 0.5
    return(list(edges = c(lo - pad, hi + pad), capped = FALSE))
  }

  capped <- FALSE
  kind <- tolower(as.character(bin_width_type)[1L])
  if (identical(kind, "manual")) {
    k <- max(3L, min(10000L, as.integer(round(manual_bins))))
    return(list(edges = seq(lo, hi, length.out = k + 1L), capped = FALSE))
  }

  k <- switch(kind,
    scott = {
      sdv <- if (n > 1L) .jg_safe_std(arr) else 0.0
      h <- if (is.finite(sdv) && sdv > 0.0) 3.5 * sdv * (n ^ (-1.0 / 3.0)) else 0.0
      if (h > 0.0) as.integer(min(10000, max(1, ceiling((hi - lo) / h)))) else 1L
    },
    fd = {
      qs <- unname(stats::quantile(arr, probs = c(0.75, 0.25), type = 7L, names = FALSE))
      iqr <- qs[1L] - qs[2L]
      h <- if (is.finite(iqr) && iqr > 0.0) 2.0 * iqr * (n ^ (-1.0 / 3.0)) else 0.0
      if (h <= 0.0) {
        sdv <- if (n > 1L) .jg_safe_std(arr) else 0.0
        h <- if (is.finite(sdv) && sdv > 0.0) 3.5 * sdv * (n ^ (-1.0 / 3.0)) else 0.0
      }
      raw_k <- if (h > 0.0) ceiling((hi - lo) / h) else 1.0
      if (!is.finite(raw_k) || raw_k > 10000) {
        capped <- TRUE
        10000L
      } else {
        max(1L, as.integer(raw_k))
      }
    },
    doane = {
      if (n <= 2L) {
        1L
      } else {
        sg1 <- sqrt((6.0 * (n - 2.0)) / ((n + 1.0) * (n + 3.0)))
        ms <- .jg_safe_mean_and_std(arr)
        g1 <- if (is.finite(ms$sd) && ms$sd > 0.0) abs(mean(((arr - ms$mean) / ms$sd) ^ 3)) else 0.0
        max(1L, as.integer(ceiling(1.0 + log2(n) + log2(1.0 + g1 / sg1))))
      }
    },
    max(1L, as.integer(ceiling(log2(n) + 1.0)))
  )

  k <- max(1L, min(10000L, as.integer(k)))
  if (isTRUE(use_pretty) && !isTRUE(capped)) {
    edges <- base::pretty(c(lo, hi), n = k, min.n = 1L)
    if (length(edges) >= 2L && edges[1L] <= lo && edges[length(edges)] >= hi) {
      return(list(edges = as.numeric(edges), capped = FALSE))
    }
  }
  list(edges = seq(lo, hi, length.out = k + 1L), capped = isTRUE(capped))
}

#' Scale-invariant Silverman rule-of-thumb Gaussian KDE bandwidth matching `stats::bw.nrd0` and Python `bw_nrd0`.
#'
#' Safe across extreme floating-point scales (e.g. `1e-200` to `1e200`) and constant arrays.
#'
#' @param values Numeric vector.
#' @return Positive finite scalar numeric bandwidth.
#' @export
jg_bw_nrd0 <- function(values) {
  arr <- as.numeric(values)
  arr <- arr[is.finite(arr)]
  n <- length(arr)
  if (n < 2L) return(1.0)
  if (all(arr == arr[1L])) {
    lo <- if (abs(arr[1L]) > 0.0) abs(arr[1L]) else 1.0
    return(0.9 * lo * (n ^ (-0.2)))
  }

  mu <- .jg_safe_mean_and_std(arr)$mean
  if (!is.finite(mu)) return(1.0)
  d <- arr - mu
  scale <- max(abs(d))
  if (!is.finite(scale) || scale == 0.0) {
    lo <- if (abs(arr[1L]) > 0.0) abs(arr[1L]) else 1.0
    return(0.9 * lo * (n ^ (-0.2)))
  }

  u <- d / scale
  hi <- stats::sd(u)
  qs <- unname(stats::quantile(u, probs = c(0.75, 0.25), type = 7L, names = FALSE))
  iqr_scale <- (qs[1L] - qs[2L]) / 1.34
  lo_u <- if (is.finite(iqr_scale) && iqr_scale > 0.0) min(hi, iqr_scale) else hi
  if (!is.finite(lo_u) || lo_u <= 0.0) {
    if (is.finite(hi) && hi > 0.0) {
      lo_u <- hi
    } else {
      lo <- if (abs(arr[1L]) > 0.0) abs(arr[1L]) else 1.0
      return(0.9 * lo * (n ^ (-0.2)))
    }
  }
  as.numeric(0.9 * lo_u * (n ^ (-0.2)) * scale)
}

# Internal: scale-invariant Gaussian KDE evaluated on an explicit grid (mirrors Python `gaussian_kde`).
.jg_gaussian_kde_at <- function(vals, grid, bw = NULL) {
  v <- as.numeric(vals)
  v <- v[is.finite(v)]
  g <- as.numeric(grid)
  n <- length(v)
  if (n < 2L || length(g) == 0L) return(numeric(length(g)))

  h <- if (!is.null(bw) && is.finite(as.numeric(bw)[1L]) && as.numeric(bw)[1L] > 0.0) {
    as.numeric(bw)[1L]
  } else {
    jg_bw_nrd0(v)
  }
  if (!is.finite(h) || h <= 0.0) h <- 1e-6

  mu <- .jg_safe_mean_and_std(v)$mean
  if (!is.finite(mu)) mu <- 0.0
  d <- v - mu
  scale <- max(max(abs(d)), max(abs(g - mu)), h)
  if (!is.finite(scale) || scale <= 0.0) scale <- 1.0

  u <- d / scale
  ug <- (g - mu) / scale
  bw_u <- h / scale
  denom <- bw_u * sqrt(2.0 * pi) * scale
  vapply(ug, function(pt) {
    z <- (pt - u) / bw_u
    mean(exp(-0.5 * z * z)) / denom
  }, numeric(1L))
}

#' Exact Silverman-rule (`jg_bw_nrd0`) Gaussian KDE on a regular grid (matching Python `gaussian_kde`).
#'
#' @param values Numeric vector of observations.
#' @param n_grid Number of evaluation grid points (default `200L`).
#' @param bw Optional positive numeric bandwidth override (default `NULL` uses `jg_bw_nrd0(values)`).
#' @param cut Grid extension in bandwidth units beyond `range(values)` (default `3.0`).
#' @return Named list `list(x = numeric(), y = numeric(), bw = numeric(1))`.
#' @export
jg_gaussian_kde <- function(values, n_grid = 200L, bw = NULL, cut = 3.0) {
  arr <- as.numeric(values)
  arr <- arr[is.finite(arr)]
  n <- length(arr)
  if (n < 2L) stop("KDE requires at least 2 finite values", call. = FALSE)

  h <- if (!is.null(bw) && is.finite(as.numeric(bw)[1L]) && as.numeric(bw)[1L] > 0.0) {
    as.numeric(bw)[1L]
  } else {
    jg_bw_nrd0(arr)
  }
  if (!is.finite(h) || h <= 0.0) stop("KDE bandwidth must be positive and finite", call. = FALSE)

  mu <- .jg_safe_mean_and_std(arr)$mean
  if (!is.finite(mu)) mu <- 0.0
  d <- arr - mu
  scale <- max(max(abs(d)), h)
  if (!is.finite(scale) || scale <= 0.0) scale <- 1.0

  u <- d / scale
  bw_u <- h / scale
  lo <- min(u) - as.numeric(cut)[1L] * bw_u
  hi <- max(u) + as.numeric(cut)[1L] * bw_u
  if (hi <= lo) hi <- lo + 1.0

  m <- max(2L, as.integer(n_grid))
  ug <- seq(lo, hi, length.out = m)
  denom <- bw_u * sqrt(2.0 * pi) * scale
  y_grid <- vapply(ug, function(pt) {
    z <- (pt - u) / bw_u
    mean(exp(-0.5 * z * z)) / denom
  }, numeric(1L))
  x_grid <- mu + ug * scale
  list(x = x_grid, y = y_grid, bw = h)
}

#' Fast O(N + M log M) binned FFT Gaussian KDE matching `stats::density.default` & Python `fft_gaussian_kde`.
#'
#' Uses linear binning onto a `2 * M`-padded power-of-two grid with analytical Gaussian FFT
#' convolution and scale-invariant standardization so extreme scales (`1e-200` .. `1e200`) never overflow.
#'
#' @param values Numeric vector of observations.
#' @param n_grid Target grid size (rounded up to next power of 2; default `512L`).
#' @param bw Optional positive numeric bandwidth override (default `NULL` uses `jg_bw_nrd0(values)`).
#' @param cut Grid extension in bandwidth units beyond `range(values)` (default `3.0`).
#' @param adjust Positive bandwidth multiplier (default `1.0`).
#' @return Named list `list(x = numeric(), y = numeric(), bw = numeric(1))`.
#' @export
jg_fft_kde <- function(values, n_grid = 512L, bw = NULL, cut = 3.0, adjust = 1.0) {
  arr <- as.numeric(values)
  arr <- arr[is.finite(arr)]
  n <- length(arr)
  if (n < 2L) stop("KDE requires at least 2 finite values", call. = FALSE)
  adj <- as.numeric(adjust)[1L]
  if (!is.finite(adj) || adj <= 0.0) stop("KDE adjust must be positive and finite", call. = FALSE)

  base_bw <- if (!is.null(bw) && is.finite(as.numeric(bw)[1L]) && as.numeric(bw)[1L] > 0.0) {
    as.numeric(bw)[1L]
  } else {
    jg_bw_nrd0(arr)
  }
  bandwidth <- adj * base_bw
  if (!is.finite(bandwidth) || bandwidth <= 0.0) {
    stop("KDE bandwidth must be positive and finite", call. = FALSE)
  }

  mu <- .jg_safe_mean_and_std(arr)$mean
  if (!is.finite(mu)) mu <- 0.0
  d <- arr - mu
  scale <- max(max(abs(d)), bandwidth)
  if (!is.finite(scale) || scale <= 0.0) scale <- 1.0
  u <- d / scale
  bw_u <- bandwidth / scale

  lo <- min(u) - as.numeric(cut)[1L] * bw_u
  hi <- max(u) + as.numeric(cut)[1L] * bw_u
  if (hi <= lo) hi <- lo + 1.0

  target <- max(2L, as.integer(n_grid))
  m <- 1L
  while (m < target) m <- m * 2L
  step <- (hi - lo) / (m - 1.0)

  # Linear binning onto 1-based R grid indices [1..m] inside 2*m padded array
  pos <- (u - lo) / step
  idx_lo <- as.integer(floor(pos))
  frac <- pos - idx_lo
  weights <- numeric(2L * m)

  valid_lo <- idx_lo >= 0L & idx_lo < m
  if (any(valid_lo)) {
    bins_lo <- idx_lo[valid_lo] + 1L
    w_lo <- (1.0 - frac[valid_lo]) / n
    agg_lo <- tapply(w_lo, bins_lo, sum)
    weights[as.integer(names(agg_lo))] <- weights[as.integer(names(agg_lo))] + as.numeric(agg_lo)
  }
  valid_hi <- (idx_lo + 1L) >= 0L & (idx_lo + 1L) < m
  if (any(valid_hi)) {
    bins_hi <- idx_lo[valid_hi] + 2L
    w_hi <- frac[valid_hi] / n
    agg_hi <- tapply(w_hi, bins_hi, sum)
    weights[as.integer(names(agg_hi))] <- weights[as.integer(names(agg_hi))] + as.numeric(agg_hi)
  }

  # Exact Gaussian kernel in frequency domain (mirrors R `density.default` & Python `fft_gaussian_kde`)
  n_fft <- 2L * m
  kords <- c(seq.int(0L, m - 1L), seq.int(-m, -1L)) / (n_fft * step)
  kernel_ft <- exp(-2.0 * (pi * bw_u * kords)^2)
  y_full <- Re(stats::fft(stats::fft(weights) * kernel_ft, inverse = TRUE)) / (n_fft * step)
  y_grid <- pmax(0.0, y_full[seq_len(m)]) / scale
  x_grid <- mu + seq(lo, hi, length.out = m) * scale
  list(x = x_grid, y = y_grid, bw = bandwidth)
}
