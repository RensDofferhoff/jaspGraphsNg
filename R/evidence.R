# Bayes factor transforms, Jeffreys evidence thresholds, and hypothesis labels for `jaspGraphsNg`.

.JEFFREYS_CUTOFFS <- c(1 / 100, 1 / 30, 1 / 10, 1 / 3, 1, 3, 10, 30, 100)

#' Return `c(alt_label, null_label)` matching JASP notation (`H₁`/`H₊`/`H₋` vs `H₀`).
#' @export
jg_hypothesis_labels <- function(hypothesis = c("two-sided", "greater", "less")) {
  hypothesis <- match.arg(hypothesis)
  if (hypothesis == "greater") return(c("H\u208a", "H\u2080"))
  if (hypothesis == "less") return(c("H\u208b", "H\u2080"))
  c("H\u2081", "H\u2080")
}

#' Return formatted Bayes factor symbol for titles and axes.
#' @export
jg_bf_symbol <- function(bf_type = c("BF10", "BF01", "LogBF10"),
                         hypothesis = c("two-sided", "greater", "less")) {
  bf_type <- match.arg(bf_type)
  hypothesis <- match.arg(hypothesis)
  h1 <- if (hypothesis == "greater") "\u208a" else if (hypothesis == "less") "\u208b" else "\u2081"
  if (bf_type == "BF01") return(paste0("BF\u2080", h1))
  if (bf_type == "LogBF10") return(paste0("log(BF", h1, "\u2080)"))
  paste0("BF", h1, "\u2080")
}

#' Return formatted inclusion Bayes factor symbol (`BFᵢₙcₗ`, `BFₑₓcₗ`, or `log(BFᵢₙcₗ)`).
#' @export
jg_bf_incl_symbol <- function(bf_type = c("BF10", "BF01", "LogBF10")) {
  bf_type <- match.arg(bf_type)
  if (bf_type == "BF01") return("BF\u2091\u2093c\u2097")
  if (bf_type == "LogBF10") return("log(BF\u1d62\u2099c\u2097)")
  "BF\u1d62\u2099c\u2097"
}

.jg_safe_exp <- function(x) {
  if (is.na(x)) return(NA_real_)
  if (x >= 709.78) return(Inf)
  if (x <= -745.0) return(0.0)
  exp(x)
}

#' Convert raw `BF10` into requested display scale (`BF10`, `BF01`, or `LogBF10`) safely.
#'
#' Prefers `log_bf10` whenever finite/non-NA to avoid float64 overflow/underflow.
#' Pass `allow_nan = TRUE` for table cells that should return `NA_real_` instead of erroring.
#' @export
jg_bf_display_value <- function(bf10,
                                bf_type = c("BF10", "BF01", "LogBF10"),
                                log_bf10 = NULL,
                                allow_nan = FALSE) {
  bf_type <- match.arg(bf_type)
  bf10 <- as.numeric(bf10)[1L]
  has_log <- !is.null(log_bf10) && length(log_bf10) >= 1L && !is.na(as.numeric(log_bf10)[1L])
  lbf <- if (has_log) as.numeric(log_bf10)[1L] else NA_real_

  if (is.na(bf10) || bf10 < 0) {
    if (has_log) {
      bf10 <- .jg_safe_exp(lbf)
    } else if (isTRUE(allow_nan)) {
      return(NA_real_)
    } else {
      stop(sprintf("bf10 must be non-negative and non-NaN (got %s)", as.character(bf10)), call. = FALSE)
    }
  }
  if (bf_type == "LogBF10") {
    if (has_log) return(lbf)
    if (is.infinite(bf10)) return(Inf)
    if (bf10 == 0) return(-Inf)
    return(log(bf10))
  }
  if (bf_type == "BF01") {
    if (has_log) return(.jg_safe_exp(-lbf))
    if (is.infinite(bf10)) return(0.0)
    if (bf10 == 0) return(Inf)
    return(1.0 / bf10)
  }
  if (has_log) return(.jg_safe_exp(lbf))
  bf10
}

#' Return `c(p_h1, p_h0)` posterior probabilities under equal prior odds without float overflow.
#' @export
jg_bf_posterior_probs <- function(bf10, log_bf10 = NULL) {
  bf10 <- as.numeric(bf10)[1L]
  if (is.na(bf10) || bf10 < 0) {
    stop(sprintf("bf10 must be non-negative and non-NaN (got %s)", as.character(bf10)), call. = FALSE)
  }
  if (is.infinite(bf10)) return(c(1.0, 0.0))
  if (bf10 == 0) return(c(0.0, 1.0))
  lbf <- if (!is.null(log_bf10) && is.finite(log_bf10)) as.numeric(log_bf10)[1L] else log(bf10)
  if (lbf >= 0) {
    inv <- if (lbf < 745) exp(-lbf) else 0.0
    c(1.0 / (1.0 + inv), inv / (1.0 + inv))
  } else {
    ev <- if (lbf > -745) exp(lbf) else 0.0
    c(ev / (1.0 + ev), 1.0 / (1.0 + ev))
  }
}

#' Return Jeffreys (1961) evidence classification string for a given `BF10`.
#' @export
jg_jeffreys_evidence_label <- function(bf10, hypothesis = c("two-sided", "greater", "less")) {
  hypothesis <- match.arg(hypothesis)
  lbls <- jg_hypothesis_labels(hypothesis)
  h1_lbl <- lbls[1L]
  h0_lbl <- lbls[2L]
  if (bf10 == 1.0) return("No evidence")
  if (bf10 == 0.0) return(paste("Extreme for", h0_lbl))
  if (bf10 > 1.0) {
    mag <- bf10
    target <- h1_lbl
  } else {
    mag <- 1.0 / bf10
    target <- h0_lbl
  }
  strength <- if (mag < 3.0) "Anecdotal"
              else if (mag < 10.0) "Moderate"
              else if (mag < 30.0) "Strong"
              else if (mag < 100.0) "Very strong"
              else "Extreme"
  paste(strength, "for", target)
}

#' Return `list(rules = data.frame, labels = data.frame)` for Jeffreys evidence bands within `[y_min, y_max]`.
#' @export
jg_jeffreys_thresholds_df <- function(y_min, y_max,
                                      bf_type = c("BF10", "BF01", "LogBF10"),
                                      hypothesis = c("two-sided", "greater", "less")) {
  bf_type <- match.arg(bf_type)
  hypothesis <- match.arg(hypothesis)
  lbls <- jg_hypothesis_labels(hypothesis)
  h1_lbl <- lbls[1L]
  h0_lbl <- lbls[2L]
  top_lbl <- if (bf_type == "BF01") h0_lbl else h1_lbl
  bot_lbl <- if (bf_type == "BF01") h1_lbl else h0_lbl

  to_y <- function(bf_pos) if (bf_type == "LogBF10") log(bf_pos) else bf_pos
  lo_bound <- min(y_min, y_max)
  hi_bound <- max(y_min, y_max)

  cut_y <- vapply(.JEFFREYS_CUTOFFS, to_y, numeric(1L))
  in_range <- cut_y >= lo_bound & cut_y <= hi_bound
  rules_df <- data.frame(
    y       = cut_y[in_range],
    is_null = abs(.JEFFREYS_CUTOFFS[in_range] - 1.0) < 1e-12,
    stringsAsFactors = FALSE
  )

  band_lo <- c(1, 3, 10, 30, 100, 1 / 3, 1 / 10, 1 / 30, 1 / 100, 1e-6)
  band_hi <- c(3, 10, 30, 100, 1e6, 1, 1 / 3, 1 / 10, 1 / 30, 1 / 100)
  band_bounded <- c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE)
  band_lbl <- c(
    sprintf("Anecdotal (%s)", top_lbl),
    sprintf("Moderate (%s)", top_lbl),
    sprintf("Strong (%s)", top_lbl),
    sprintf("Very strong (%s)", top_lbl),
    sprintf("Extreme (%s)", top_lbl),
    sprintf("Anecdotal (%s)", bot_lbl),
    sprintf("Moderate (%s)", bot_lbl),
    sprintf("Strong (%s)", bot_lbl),
    sprintf("Very strong (%s)", bot_lbl),
    sprintf("Extreme (%s)", bot_lbl)
  )

  lbl_y <- numeric(0)
  lbl_txt <- character(0)
  for (i in seq_along(band_lo)) {
    b_lo <- band_lo[i]
    b_hi <- band_hi[i]
    band_y_lo <- to_y(b_lo)
    band_y_hi <- to_y(b_hi)
    y_lo <- max(band_y_lo, lo_bound)
    y_hi <- min(band_y_hi, hi_bound)
    if (y_hi <= y_lo + 1e-12) next
    if (isTRUE(band_bounded[i])) {
      y_mid <- if (bf_type == "LogBF10") 0.5 * (band_y_lo + band_y_hi) else sqrt(b_lo * b_hi)
    } else if (bf_type == "LogBF10") {
      y_mid <- 0.5 * (y_lo + y_hi)
    } else if (b_lo >= 1.0) {
      eff_hi <- if (hi_bound >= b_hi) {
        b_hi
      } else if (hi_bound > 0.0) {
        min(b_hi, max(y_hi, 10.0^ceiling(log10(hi_bound))))
      } else {
        y_hi
      }
      y_mid <- sqrt(b_lo * eff_hi)
    } else {
      eff_lo <- if (lo_bound <= b_lo) {
        b_lo
      } else if (lo_bound > 0.0) {
        max(b_lo, min(y_lo, 10.0^floor(log10(lo_bound))))
      } else {
        y_lo
      }
      y_mid <- sqrt(eff_lo * b_hi)
    }
    lbl_y <- c(lbl_y, y_mid)
    lbl_txt <- c(lbl_txt, band_lbl[i])
  }
  labels_df <- data.frame(y = lbl_y, evidence = lbl_txt, stringsAsFactors = FALSE)
  list(rules = rules_df, labels = labels_df)
}

#' Format a Bayes factor cleanly for compact plot summary annotations.
#' @export
jg_format_bf_text <- function(bf10, bf_type = c("BF10", "BF01", "LogBF10"), log_bf10 = NULL) {
  bf_type <- match.arg(bf_type)
  val <- jg_bf_display_value(bf10, bf_type = bf_type, log_bf10 = log_bf10)
  if (is.infinite(val)) return(if (val > 0) "\u221e" else "-\u221e")
  if (bf_type == "LogBF10") return(sprintf("%.3f", val))
  if (val == 0) return("< 1e-300")
  if (val >= 1000 || val < 0.001) return(sprintf("%.2e", val))
  sprintf("%.3f", val)
}
