# Theme-free Vega-Lite v6 MCMC diagnostic charts (`jaspGraphsNg`).
# Complements `jg_trace_plot()` with autocorrelation, per-chain KDE density,
# and stacked multi-panel MCMC diagnostics sharing a single chain legend.

.jg_normalize_mcmc_chains <- function(chains, caller = "jg_mcmc_diagnostics") {
  chain_list <- if (is.matrix(chains)) {
    lapply(seq_len(ncol(chains)), function(j) as.numeric(chains[, j]))
  } else if (is.list(chains)) {
    lapply(chains, as.numeric)
  } else {
    list(as.numeric(chains))
  }
  if (length(chain_list) == 0L || any(vapply(chain_list, length, integer(1L)) == 0L)) {
    stop(sprintf("%s requires non-empty chain sequences.", caller), call. = FALSE)
  }
  clean_list <- lapply(chain_list, function(v) v[is.finite(v)])
  if (any(vapply(clean_list, length, integer(1L)) == 0L)) {
    stop(sprintf("%s requires at least one finite value in each chain.", caller), call. = FALSE)
  }
  chain_names <- paste("Chain", seq_along(clean_list))
  list(raw = chain_list, clean = clean_list, names = chain_names)
}

.jg_mcmc_trace_panel <- function(norm, parameter_label, width, height) {
  parts <- lapply(seq_along(norm$raw), function(ci) {
    vals <- norm$raw[[ci]]
    ok <- is.finite(vals)
    data.frame(
      iter  = seq_along(vals)[ok],
      value = vals[ok],
      chain = rep(norm$names[ci], sum(ok)),
      stringsAsFactors = FALSE
    )
  })
  df <- do.call(rbind, parts)
  vl_chart(df) |>
    vl_mark_line(strokeWidth = 1.1, opacity = 0.8, clip = TRUE) |>
    vl_encode(
      x     = vl_q("iter", title = "Iteration"),
      y     = vl_q("value", title = parameter_label, scale = vl_scale(zero = FALSE)),
      color = vl_n("chain", title = "Chain", sort = norm$names, legend = vl_legend(title = "Chain")),
      tooltip = list(
        vl_tooltip("chain:N", title = "Chain"),
        vl_tooltip("iter:Q", title = "Iteration"),
        vl_tooltip("value:Q", format = ".4f", title = parameter_label)
      )
    ) |>
    vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a theme-free multi-chain MCMC Autocorrelation plot using `stats::acf()`.
#' @export
jg_mcmc_autocorr <- function(chains,
                             parameter_label = "Parameter",
                             max_lag = 30L,
                             width = 460L, height = 220L) {
  parameter_label <- .decode_lbl(parameter_label)
  norm <- .jg_normalize_mcmc_chains(chains, caller = "jg_mcmc_autocorr")
  n_chains <- length(norm$clean)
  req_lag <- max(1L, as.integer(max_lag)[1L])

  offsets <- if (n_chains == 1L) {
    0.0
  } else {
    seq(-0.26, 0.26, length.out = n_chains)
  }

  parts <- vector("list", n_chains)
  actual_max_lag <- 1L
  for (ci in seq_len(n_chains)) {
    vals <- norm$clean[[ci]]
    eff_lag <- min(req_lag, max(1L, length(vals) - 1L))
    actual_max_lag <- max(actual_max_lag, eff_lag)
    sd_v <- if (length(vals) >= 2L) .jg_safe_std(vals) else 0.0
    if (length(vals) < 2L || !is.finite(sd_v) || sd_v <= 0.0) {
      lags_i <- seq.int(0L, eff_lag)
      acf_v <- c(1.0, rep(0.0, eff_lag))
    } else {
      ac <- stats::acf(vals, lag.max = eff_lag, plot = FALSE)
      lags_i <- as.integer(round(as.numeric(ac$lag[, 1L, 1L])))
      acf_v <- as.numeric(ac$acf[, 1L, 1L])
      acf_v[!is.finite(acf_v)] <- 0.0
    }
    parts[[ci]] <- data.frame(
      lag     = lags_i,
      lag_pos = as.numeric(lags_i) + offsets[ci],
      acf     = acf_v,
      zero    = rep(0.0, length(lags_i)),
      chain   = rep(norm$names[ci], length(lags_i)),
      stringsAsFactors = FALSE
    )
  }
  df <- do.call(rbind, parts)

  y_lo <- min(-0.1, min(df$acf) - 0.05)
  y_hi <- max(1.05, max(df$acf) + 0.05)
  x_scale <- vl_scale(domain = c(-0.5, actual_max_lag + 0.5), zero = FALSE)
  y_scale <- vl_scale(domain = c(y_lo, y_hi), zero = FALSE)
  x_enc <- vl_q("lag_pos", title = "Lag", scale = x_scale, axis = vl_axis(tickMinStep = 1L))
  c_enc <- vl_n("chain", title = "Chain", sort = norm$names, legend = vl_legend(title = "Chain"))

  tt <- list(
    vl_tooltip("chain:N", title = "Chain"),
    vl_tooltip("lag:Q", format = "d", title = "Lag"),
    vl_tooltip("acf:Q", format = ".3f", title = "Autocorrelation")
  )

  zero_rule <- vl_chart(data.frame(y0 = 0.0)) |>
    vl_mark_rule(opacity = 0.5, strokeWidth = 1.0, clip = TRUE) |>
    vl_encode(y = vl_q("y0", title = "Autocorrelation", scale = y_scale))

  stems <- vl_chart(df) |>
    vl_mark_rule(strokeWidth = if (n_chains > 2L) 1.6 else 2.0, opacity = 0.85, clip = TRUE) |>
    vl_encode(
      x     = x_enc,
      y     = vl_q("zero", title = "Autocorrelation", scale = y_scale),
      y2    = vl_field("acf"),
      color = c_enc,
      tooltip = tt
    )

  dots <- vl_chart(df) |>
    vl_mark_circle(size = if (n_chains > 2L) 24 else 34, clip = TRUE) |>
    vl_encode(
      x     = x_enc,
      y     = vl_q("acf", title = "Autocorrelation", scale = y_scale),
      color = c_enc,
      tooltip = tt
    )

  vl_layer(zero_rule, stems, dots) |>
    vl_resolve_scale(color = "shared") |>
    vl_resolve_legend(color = "shared") |>
    vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a theme-free multi-chain MCMC posterior density overlay using `jg_fft_kde()`.
#' @export
jg_mcmc_density <- function(chains,
                            parameter_label = "Parameter",
                            width = 460L, height = 220L) {
  parameter_label <- .decode_lbl(parameter_label)
  norm <- .jg_normalize_mcmc_chains(chains, caller = "jg_mcmc_density")
  n_chains <- length(norm$clean)

  parts <- vector("list", n_chains)
  for (ci in seq_len(n_chains)) {
    vals <- norm$clean[[ci]]
    if (length(vals) >= 2L) {
      kd <- jg_fft_kde(vals, n_grid = 256L)
      gx <- kd$x
      gy <- kd$y
    } else {
      v0 <- vals[1L]
      gx <- c(v0 - 0.5, v0, v0 + 0.5)
      gy <- c(0.0, 1.0, 0.0)
    }
    parts[[ci]] <- data.frame(
      x       = gx,
      density = gy,
      chain   = rep(norm$names[ci], length(gx)),
      order   = seq_along(gx),
      stringsAsFactors = FALSE
    )
  }
  df <- do.call(rbind, parts)

  x_enc <- vl_q("x", title = parameter_label, scale = vl_scale(zero = FALSE))
  c_enc <- vl_n("chain", title = "Chain", sort = norm$names, legend = vl_legend(title = "Chain"))
  tt <- list(
    vl_tooltip("chain:N", title = "Chain"),
    vl_tooltip("x:Q", format = ".4f", title = parameter_label),
    vl_tooltip("density:Q", format = ".4f", title = "Density")
  )

  areas <- vl_chart(df) |>
    vl_mark_area(opacity = 0.16, clip = TRUE) |>
    vl_encode(
      x     = x_enc,
      y     = vl_q("density", title = "Density", stack = NULL),
      color = c_enc
    )

  lines <- vl_chart(df) |>
    vl_mark_line(strokeWidth = 1.8, clip = TRUE) |>
    vl_encode(
      x     = x_enc,
      y     = vl_q("density", title = "Density"),
      color = c_enc,
      order = vl_q("order"),
      tooltip = tt
    )

  vl_layer(areas, lines) |>
    vl_resolve_scale(color = "shared") |>
    vl_resolve_legend(color = "shared") |>
    vl_properties(width = as.integer(width), height = as.integer(height))
}

#' Build a vertically stacked multi-panel MCMC diagnostic chart (Trace, Autocorrelation, Density)
#' with a shared chain color scale and legend across all panels.
#' @export
jg_mcmc_diagnostics <- function(chains,
                                parameter_label = "Parameter",
                                panels = c("trace", "autocorr", "density"),
                                max_lag = 30L,
                                width = 460L, height = 200L) {
  parameter_label <- .decode_lbl(parameter_label)
  norm <- .jg_normalize_mcmc_chains(chains, caller = "jg_mcmc_diagnostics")
  chosen <- unique(match.arg(panels, choices = c("trace", "autocorr", "density"), several.ok = TRUE))
  if (length(chosen) == 0L) {
    stop("jg_mcmc_diagnostics requires at least one panel.", call. = FALSE)
  }

  panel_list <- lapply(chosen, function(p) {
    if (identical(p, "trace")) {
      .jg_mcmc_trace_panel(norm, parameter_label = parameter_label, width = width, height = height) |>
        vl_properties(title = "Trace")
    } else if (identical(p, "autocorr")) {
      jg_mcmc_autocorr(chains, parameter_label = parameter_label, max_lag = max_lag,
                       width = width, height = height) |>
        vl_properties(title = "Autocorrelation")
    } else {
      jg_mcmc_density(chains, parameter_label = parameter_label, width = width, height = height) |>
        vl_properties(title = "Posterior Density")
    }
  })

  if (length(panel_list) == 1L) {
    return(panel_list[[1L]])
  }

  vl_vconcat(panel_list, spacing = 14L) |>
    vl_resolve_scale(x = "independent", y = "independent", color = "shared") |>
    vl_resolve_legend(color = "shared")
}
