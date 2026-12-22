# Shared R-parity histogram binning & nice break helpers matching jasp-graphs.binning.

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
    stop("jg_pretty_breaks requires finite lo and hi")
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
      sdv <- if (n > 1L) stats::sd(arr) else 0.0
      h <- if (is.finite(sdv) && sdv > 0.0) 3.5 * sdv * (n ^ (-1.0 / 3.0)) else 0.0
      if (h > 0.0) as.integer(min(10000, max(1, ceiling((hi - lo) / h)))) else 1L
    },
    fd = {
      qs <- unname(stats::quantile(arr, probs = c(0.75, 0.25), type = 7L, names = FALSE))
      iqr <- qs[1L] - qs[2L]
      h <- if (is.finite(iqr) && iqr > 0.0) 2.0 * iqr * (n ^ (-1.0 / 3.0)) else 0.0
      if (h <= 0.0) {
        sdv <- if (n > 1L) stats::sd(arr) else 0.0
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
        sdv <- stats::sd(arr)
        g1 <- if (is.finite(sdv) && sdv > 0.0) abs(mean(((arr - mean(arr)) / sdv) ^ 3)) else 0.0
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
