# Shared JASP color palettes, continuous schemes, and CSS color sanitizer helpers (`jaspGraphsNg`).
# 1:1 parity with Python `jasp_graphs._palettes`.

#' Core JASP color palettes (matching Python `JASP_PALETTES`).
#' @export
JG_JASP_PALETTES <- list(
  colorblind = c(
    "#E69F00", "#56B4E9", "#009E73", "#F0E442",
    "#0072B2", "#D55E00", "#CC79A7", "#999999"
  ),
  colorblindalt = c(
    "#332288", "#88CCEE", "#44AA99", "#117733",
    "#999933", "#DDCC77", "#CC6677", "#882255", "#AA4499"
  ),
  viridis = c(
    "#440154", "#46327E", "#365C8D", "#277F8E",
    "#1FA187", "#4AC16D", "#A0DA39", "#FDE725"
  ),
  ggplot2 = c(
    "#F8766D", "#CD9600", "#7CAE00", "#00BE67",
    "#00BFC4", "#00A9FF", "#C77CFF", "#FF61CC"
  ),
  gray = c("#222222", "#525252", "#737373", "#969696", "#BDBDBD", "#D9D9D9"),
  grey = c("#222222", "#525252", "#737373", "#969696", "#BDBDBD", "#D9D9D9")
)

.JASP_PALETTES <- JG_JASP_PALETTES

#' Superset discrete color palettes covering JASP, ggsci/Flexplot, and tidyplots
#' (matching Python `EXTRA_DISCRETE_PALETTES`).
#' @export
JG_EXTRA_DISCRETE_PALETTES <- list(
  # JASP palettes
  jasppalette = c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#D55E00", "#F0E442", "#000000"),
  jasp = c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#D55E00", "#F0E442", "#333333"),
  blue = c("#08519C", "#3182BD", "#6BAED6", "#9ECAE1", "#C6DBEF", "#EFF3FF"),
  colorblind = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "#999999"),
  colorblind2 = c("#332288", "#88CCEE", "#44AA99", "#117733", "#999933", "#DDCC77", "#CC6677", "#882255", "#AA4499"),
  colorblind3 = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#333333"),
  grandbudapest = c("#F1BB7B", "#FD6467", "#5B1A18", "#D67236", "#E6A0C4", "#C6CDF7", "#D8A499", "#7294D4"),
  sportsteamsnba = c("#1D428A", "#CE1141", "#007A33", "#FDB927", "#552583", "#007AC1", "#EF3B24", "#002B5C"),
  # ggsci / Flexplot palettes
  `ggplot default` = c("#F8766D", "#00BA38", "#619CFF", "#C77CFF", "#00BFC4", "#B79F00", "#F564E3", "#00B0F6"),
  nature = c("#E64B35", "#4DBBD5", "#00A087", "#3C5488", "#F39B7F", "#8491B4", "#91D1C2", "#DC0000"),
  aaas = c("#3B4992", "#EE0000", "#008B45", "#631879", "#008280", "#BB0021", "#5F559B", "#A20056"),
  lancet = c("#00468B", "#ED0000", "#42B540", "#0099B4", "#925E9F", "#FDAF91", "#AD002A", "#ADB6B6"),
  jco = c("#0073C2", "#EFC000", "#868686", "#CD534C", "#7AA6DC", "#003C67", "#8F7700", "#3B3B3B"),
  tron = c("#FF410D", "#6EE2FF", "#F7C530", "#95CC5E", "#D0DFE6", "#F79D1E", "#748AA6", "#2CA02C"),
  dark = c("#FF410D", "#6EE2FF", "#F7C530", "#95CC5E", "#D0DFE6", "#F79D1E"),
  # tidyplots discrete palettes
  colors_discrete_friendly = c("#0072B2", "#56B4E9", "#009E73", "#F5C710", "#E69F00", "#D55E00", "#CC79A7"),
  colors_discrete_friendly_long = c(
    "#0072B2", "#56B4E9", "#009E73", "#F5C710", "#E69F00",
    "#D55E00", "#CC79A7", "#999999", "#000000"
  ),
  colors_discrete_seaside = c("#8D99AE", "#2B2D42", "#EF233C", "#D90429", "#EDF2F4", "#457B9D", "#1D3557"),
  colors_discrete_apple = c("#FF3B30", "#007AFF", "#34C759", "#FF9500", "#AF52DE", "#5AC8FA", "#FF2D55", "#FFCC00"),
  colors_discrete_okabeito = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "#000000"),
  colors_discrete_ibm = c("#648FFF", "#785EF0", "#DC267F", "#FE6100", "#FFB000"),
  colors_discrete_metro = c("#0078D4", "#E74856", "#00CC6A", "#FFB900", "#8764B8", "#00B7C3", "#F7630C"),
  colors_discrete_candy = c("#3B82F6", "#EC4899", "#10B981", "#F59E0B", "#8B5CF6", "#06B6D4", "#EF4444"),
  colors_discrete_alger = c("#000000", "#1A5B5B", "#ACC8BE", "#F4AB5C", "#D1422F"),
  colors_discrete_rainbow = c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#A65628", "#F781BF"),
  gray = c("#222222", "#555555", "#7F7F7F", "#A6A6A6", "#C7C7C7", "#E0E0E0"),
  grey = c("#222222", "#555555", "#7F7F7F", "#A6A6A6", "#C7C7C7", "#E0E0E0")
)

#' Mapping from JASP / tidyplots / Flexplot palette names to Vega-Lite continuous color schemes
#' (matching Python `CONTINUOUS_SCHEME_MAP`).
#' @export
JG_CONTINUOUS_SCHEME_MAP <- c(
  viridis = "viridis",
  colors_continuous_viridis = "viridis",
  colors_continuous_magma = "magma",
  colors_continuous_inferno = "inferno",
  colors_continuous_plasma = "plasma",
  colors_continuous_cividis = "cividis",
  colors_continuous_rocket = "inferno",
  colors_continuous_mako = "tealblues",
  colors_continuous_turbo = "turbo",
  colors_continuous_bluepinkyellow = "plasma",
  colors_diverging_blue2red = "redblue",
  colors_diverging_blue2brown = "brownbluegreen",
  colors_diverging_burd = "redblue",
  colors_diverging_buylrd = "redyellowblue",
  colors_diverging_spectral = "spectral",
  colors_diverging_icefire = "blueorange",
  gray = "greys",
  grey = "greys",
  blue = "blues",
  colorblind = "viridis",
  colorblind2 = "viridis",
  colorblind3 = "viridis",
  colorblindalt = "viridis",
  ggplot2 = "blues",
  grandbudapest = "magma",
  jasppalette = "viridis",
  jasp = "viridis"
)

#' Canonical R named colors mapped to hex strings (matching Python `R_NAMED_COLORS`).
#' @export
JG_R_NAMED_COLORS <- c(
  black = "#000000",
  white = "#FFFFFF",
  gray = "#808080",
  grey = "#808080",
  lightgray = "#D3D3D3",
  lightgrey = "#D3D3D3",
  darkgray = "#A9A9A9",
  darkgrey = "#A9A9A9",
  red = "#E41A1C",
  blue = "#377EB8",
  green = "#4DAF4A",
  orange = "#FF7F00",
  purple = "#984EA3",
  yellow = "#FFD92F",
  pink = "#F781BF",
  brown = "#A65628",
  cyan = "#00CED1",
  magenta = "#FF00FF",
  navy = "#000080",
  teal = "#008080",
  gold = "#FFD700",
  darkred = "#8B0000",
  darkblue = "#00008B",
  darkgreen = "#006400",
  steelblue = "#4682B4",
  firebrick = "#B22222",
  forestgreen = "#228B22",
  royalblue = "#4169E1",
  tomato = "#FF6347",
  coral = "#FF7F50",
  salmon = "#FA8072",
  khaki = "#F0E68C",
  violet = "#EE82EE",
  indigo = "#4B0082",
  turquoise = "#40E0D0",
  skyblue = "#87CEEB",
  dodgerblue = "#1E90FF",
  seagreen = "#2E8B57",
  grey50 = "#7F7F7F",
  gray50 = "#7F7F7F",
  grey70 = "#B3B3B3",
  gray70 = "#B3B3B3",
  grey80 = "#CCCCCC",
  gray80 = "#CCCCCC"
)

#' Resolve a named JASP color palette (or explicit hex vector), returning `NULL` for theme-free default.
#' @export
jg_palette <- function(palette = NULL) {
  if (is.null(palette) || length(palette) == 0L) return(NULL)
  p <- as.character(palette)
  p <- p[!is.na(p) & nzchar(trimws(p))]
  if (length(p) == 0L) return(NULL)
  if (length(p) == 1L) {
    key <- tolower(trimws(p[1L]))
    if (key == "default") return(NULL)
    if (!is.null(JG_JASP_PALETTES[[key]])) return(JG_JASP_PALETTES[[key]])
    if (startsWith(trimws(p[1L]), "#")) return(trimws(p[1L]))
    return(NULL)
  }
  p
}

#' Resolve a CSS / R named or hex color string safely (`#RGB`, `#RRGGBB`, `#RRGGBBAA`, R names, `greyNN`/`grayNN`).
#' 1:1 parity with Python `jasp_graphs.sanitize_css_color`.
#' @export
jg_sanitize_css_color <- function(color, fallback = "#000000") {
  if (is.null(color) || length(color) == 0L || is.na(color[1L])) return(fallback)
  s <- trimws(as.character(color)[1L])
  if (!nzchar(s)) return(fallback)
  if (grepl("^#(?:[0-9A-Fa-f]{3}|[0-9A-Fa-f]{6}|[0-9A-Fa-f]{8})$", s, perl = TRUE)) {
    return(s)
  }
  low <- tolower(s)
  if (low %in% names(JG_R_NAMED_COLORS)) {
    return(unname(JG_R_NAMED_COLORS[[low]]))
  }
  if (grepl("^gr[ae]y[0-9]{1,3}$", low, perl = TRUE)) {
    pct <- max(0L, min(100L, as.integer(sub("^gr[ae]y", "", low))))
    v <- as.integer(round(pct * 2.55))
    return(sprintf("#%02X%02X%02X", v, v, v))
  }
  if (grepl("^[a-zA-Z]+$", s, perl = TRUE)) {
    return(low)
  }
  fallback
}

#' Return `n` hex colors for discrete groups (honoring JASP/ggsci/tidyplots palettes, custom colors, and grayscale).
#' 1:1 parity with Python `jasp_graphs.resolve_discrete_palette`.
#' @export
jg_resolve_discrete_palette <- function(name, n, custom_colors = NULL, grayscale = FALSE) {
  n_eff <- max(1L, as.integer(n))
  if (isTRUE(grayscale)) {
    if (n_eff == 1L) return("#404040")
    shades <- seq(35, 200, length.out = n_eff)
    vals <- as.integer(round(shades))
    return(sprintf("#%02X%02X%02X", vals, vals, vals))
  }
  if (!is.null(custom_colors) && length(custom_colors) > 0L) {
    raw_c <- as.character(custom_colors)
    raw_c <- raw_c[!is.na(raw_c) & nzchar(trimws(raw_c))]
    if (length(raw_c) > 0L) {
      cleaned <- vapply(raw_c, jg_sanitize_css_color, character(1L), USE.NAMES = FALSE)
      return(cleaned[((seq_len(n_eff) - 1L) %% length(cleaned)) + 1L])
    }
  }
  if (!is.null(name) && length(name) > 1L) {
    raw_n <- as.character(name)
    raw_n <- raw_n[!is.na(raw_n) & nzchar(trimws(raw_n))]
    if (length(raw_n) > 0L) {
      cleaned <- vapply(raw_n, jg_sanitize_css_color, character(1L), USE.NAMES = FALSE)
      return(cleaned[((seq_len(n_eff) - 1L) %% length(cleaned)) + 1L])
    }
  }
  key <- if (is.null(name) || length(name) == 0L || is.na(name[1L]) || !nzchar(trimws(as.character(name)[1L]))) {
    "colorblind"
  } else {
    tolower(trimws(as.character(name)[1L]))
  }
  if (!is.null(JG_EXTRA_DISCRETE_PALETTES[[key]])) {
    pal <- JG_EXTRA_DISCRETE_PALETTES[[key]]
    return(pal[((seq_len(n_eff) - 1L) %% length(pal)) + 1L])
  }
  pal_jg <- jg_palette(if (identical(key, "colorblind2")) "colorblindalt" else key)
  if (!is.null(pal_jg)) {
    return(pal_jg[((seq_len(n_eff) - 1L) %% length(pal_jg)) + 1L])
  }
  if (key %in% names(JG_CONTINUOUS_SCHEME_MAP)) {
    scheme_name <- unname(JG_CONTINUOUS_SCHEME_MAP[[key]])
    pal_s <- JG_EXTRA_DISCRETE_PALETTES[[if (grepl("grey", scheme_name, fixed = TRUE)) "gray" else "colorblind"]]
    if (!is.null(pal_s)) {
      return(pal_s[((seq_len(n_eff) - 1L) %% length(pal_s)) + 1L])
    }
  }
  fallback <- JG_EXTRA_DISCRETE_PALETTES[["colorblind"]]
  fallback[((seq_len(n_eff) - 1L) %% length(fallback)) + 1L]
}

#' Map JASP / tidyplots / Flexplot palette name to a valid Vega-Lite continuous color scheme.
#' 1:1 parity with Python `jasp_graphs.resolve_continuous_scheme`.
#' @export
jg_resolve_continuous_scheme <- function(name, grayscale = FALSE) {
  if (isTRUE(grayscale)) return("greys")
  key <- if (is.null(name) || length(name) == 0L || is.na(name[1L]) || !nzchar(trimws(as.character(name)[1L]))) {
    "viridis"
  } else {
    tolower(trimws(as.character(name)[1L]))
  }
  if (key %in% names(JG_CONTINUOUS_SCHEME_MAP)) {
    return(unname(JG_CONTINUOUS_SCHEME_MAP[[key]]))
  }
  "viridis"
}

#' Build an explicit Vega-Lite scale (`domain` + `range`) for discrete groups.
#' 1:1 parity with Python `jasp_graphs.discrete_color_scale`.
#' @export
jg_discrete_color_scale <- function(domain, palette_name = "colorblind", custom_colors = NULL, grayscale = FALSE) {
  dom <- as.character(domain)
  rng <- jg_resolve_discrete_palette(
    palette_name, length(dom),
    custom_colors = custom_colors, grayscale = grayscale
  )
  vl_scale(domain = dom, range = rng)
}
