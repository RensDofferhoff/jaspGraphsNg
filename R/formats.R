# Theme-free Vega-Lite v6 field-type, axis-format, and temporal encoding helpers (`jaspGraphsNg`).
# 1:1 parity with Python `jasp_graphs.formats`.

.JG_CURRENCY_SYMBOLS <- c(
  AED = "\u062f.\u0625", ARS = "$", AUD = "A$", BHD = ".\u062f.\u0628",
  BRL = "R$", CAD = "CA$", CHF = "CHF", CLP = "$", CNY = "\u00a5",
  COP = "$", CZK = "K\u010d", DKK = "kr", EUR = "\u20ac", GBP = "\u00a3",
  HKD = "HK$", HUF = "Ft", IDR = "Rp", ILS = "\u20aa", INR = "\u20b9",
  ISK = "kr", JOD = "JD", JPY = "\u00a5", KRW = "\u20a9", KWD = "\u062f.\u0643",
  MXN = "MX$", MYR = "RM", NOK = "kr", NZD = "NZ$", OMR = "\u0631.\u0639.",
  PHP = "\u20b1", PLN = "z\u0142", RON = "lei", RUB = "\u20bd", SAR = "\ufdfc",
  SEK = "kr", SGD = "S$", THB = "\u0e3f", TND = "\u062f.\u062a", TRY = "\u20ba",
  TWD = "NT$", UAH = "\u20b4", USD = "$", VND = "\u20ab", ZAR = "R"
)

.JG_ZERO_MINOR_CURRENCIES <- c(
  "BIF", "CLP", "DJF", "GNF", "ISK", "JPY", "KMF", "KRW",
  "PYG", "RWF", "UGX", "VND", "VUV", "XAF", "XOF", "XPF"
)

.JG_THREE_MINOR_CURRENCIES <- c("BHD", "IQD", "JOD", "KWD", "LYD", "OMR", "TND")

.JG_FIXED_DURATION_UNITS <- c("ms", "s", "min", "h", "d")

.jg_currency_minor_units <- function(code) {
  if (is.null(code) || !nzchar(code)) return(2L)
  u <- toupper(trimws(as.character(code)[1L]))
  if (u %in% .JG_ZERO_MINOR_CURRENCIES) return(0L)
  if (u %in% .JG_THREE_MINOR_CURRENCIES) return(3L)
  2L
}

.jg_currency_display_prefix <- function(code) {
  if (is.null(code) || !nzchar(code)) return("$")
  u <- toupper(trimws(as.character(code)[1L]))
  sym <- if (u %in% names(.JG_CURRENCY_SYMBOLS)) unname(.JG_CURRENCY_SYMBOLS[[u]]) else u
  if (grepl("[A-Za-z]$", sym)) paste0(sym, " ") else sym
}

.jg_json_quote <- function(s) {
  as.character(jsonlite::toJSON(as.character(s)[1L], auto_unbox = TRUE))
}

.jg_append_unit_hint <- function(title, hint) {
  if (is.null(hint) || !nzchar(hint)) return(title)
  if (is.null(title) || !nzchar(title)) return(hint)
  if (grepl(paste0("(", hint, ")"), title, fixed = TRUE)) return(title)
  sprintf("%s (%s)", title, hint)
}

#' Map a `column_meta` list, R vector, or wire type name to a Vega-Lite v6 field type.
#'
#' - `date` / `datetime` (`Date` / `POSIXct`) -> `"temporal"`
#' - `float64` / `int64` / `decimal` / `duration` / `time` (`numeric` / `integer` / `difftime` / `hms`) -> `"quantitative"`
#' - `categorical` / `boolean` / `text` (`factor` / `logical` / `character`) -> `"ordinal"` if ordered/ordinal, else `"nominal"`
#' @export
vl_type_for_column <- function(meta) {
  if (is.null(meta)) return("quantitative")

  if (is.character(meta) && length(meta) == 1L && is.null(names(meta))) {
    s <- tolower(trimws(meta))
    if (s %in% c("date", "date32", "date64", "datetime", "timestamp", "temporal")) return("temporal")
    if (s %in% c("float64", "float32", "double", "int64", "int32", "decimal", "decimal128",
                 "duration", "time", "time64", "quantitative", "scale")) {
      return("quantitative")
    }
    if (identical(s, "ordinal")) return("ordinal")
    return("nominal")
  }

  if (is.list(meta) && (!is.null(meta$data_type) || !is.null(meta$measure))) {
    dt <- if (is.character(meta$data_type) && length(meta$data_type) == 1L) tolower(trimws(meta$data_type)) else NULL
    m <- if (is.character(meta$measure) && length(meta$measure) == 1L) tolower(trimws(meta$measure)) else NULL
    if (!is.null(dt)) {
      if (dt %in% c("date", "date32", "date64", "datetime", "timestamp")) return("temporal")
      if (dt %in% c("float64", "int64", "decimal", "decimal128", "duration", "time", "time64")) return("quantitative")
      if (dt %in% c("categorical", "dictionary", "boolean", "text", "utf8")) {
        return(if (identical(m, "ordinal")) "ordinal" else "nominal")
      }
    }
    if (identical(m, "ordinal")) return("ordinal")
    if (identical(m, "nominal")) return("nominal")
    return("quantitative")
  }

  if (inherits(meta, c("Date", "POSIXct", "POSIXlt"))) return("temporal")
  if (inherits(meta, c("difftime", "hms", "integer64")) || is.numeric(meta) || is.integer(meta)) {
    return("quantitative")
  }
  if (is.ordered(meta)) return("ordinal")
  if (is.factor(meta) || is.logical(meta) || is.character(meta)) return("nominal")
  "quantitative"
}

#' Build clean, theme-free Vega-Lite v6 `axis` options (`format`, `labelExpr`, `title`) from `column_meta`.
#'
#' Never emits theme styling properties (`labelColor`, `titleColor`, `gridColor`, fonts, etc.).
#' @export
vl_axis_format_for_meta <- function(meta, title = NULL) {
  raw_title <- if (!is.null(title)) title else if (is.list(meta)) meta$display_name else NULL
  base_title <- if (is.character(raw_title) && length(raw_title) == 1L && nzchar(raw_title)) {
    jaspNg::jasp_decode(raw_title)
  } else {
    NULL
  }

  if (is.null(meta) || !is.list(meta)) {
    return(if (!is.null(base_title)) list(title = base_title) else list())
  }

  sem <- if (is.character(meta$semantic) && length(meta$semantic) == 1L && nzchar(trimws(meta$semantic))) {
    tolower(trimws(meta$semantic))
  } else {
    NULL
  }
  dt <- if (is.character(meta$data_type) && length(meta$data_type) == 1L && nzchar(trimws(meta$data_type))) {
    tolower(trimws(meta$data_type))
  } else {
    NULL
  }
  dec <- if (!is.null(meta$decimals) && !is.logical(meta$decimals) && !is.na(meta$decimals)) {
    v <- suppressWarnings(as.integer(meta$decimals)[1L])
    if (!is.na(v) && v >= 0L) v else NULL
  } else {
    NULL
  }

  axis <- list()

  if (identical(sem, "currency")) {
    cc <- if (is.character(meta$currency_code) && length(meta$currency_code) == 1L && nzchar(trimws(meta$currency_code))) {
      toupper(trimws(meta$currency_code))
    } else {
      NULL
    }
    prefix <- .jg_currency_display_prefix(cc)
    d <- if (!is.null(dec)) dec else .jg_currency_minor_units(cc)
    fmt_spec <- sprintf(",.%df", d)
    axis$labelExpr <- sprintf(
      "(datum.value < 0 ? '-' : '') + %s + format(abs(datum.value), %s)",
      .jg_json_quote(prefix),
      .jg_json_quote(fmt_spec)
    )
    eff_title <- .jg_append_unit_hint(base_title, cc)
    if (!is.null(eff_title)) axis$title <- eff_title
    return(axis)
  }

  if (identical(sem, "percent")) {
    d <- if (!is.null(dec)) dec else 1L
    axis$format <- sprintf(".%d%%", d)
    if (!is.null(base_title)) axis$title <- base_title
    return(axis)
  }

  if (identical(sem, "scientific")) {
    d <- if (!is.null(dec)) dec else 2L
    axis$format <- sprintf(".%de", d)
    if (!is.null(base_title)) axis$title <- base_title
    return(axis)
  }

  if (identical(sem, "fixed")) {
    d <- if (!is.null(dec)) dec else 2L
    axis$format <- sprintf(".%df", d)
    if (!is.null(base_title)) axis$title <- base_title
    return(axis)
  }

  if (identical(sem, "unit")) {
    ul <- if (is.character(meta$unit_label) && length(meta$unit_label) == 1L && nzchar(trimws(meta$unit_label))) {
      trimws(meta$unit_label)
    } else {
      NULL
    }
    if (!is.null(dec)) axis$format <- sprintf(".%df", dec)
    eff_title <- .jg_append_unit_hint(base_title, ul)
    if (!is.null(eff_title)) axis$title <- eff_title
    return(axis)
  }

  if (!is.null(dt) && dt %in% c("date", "date32", "date64")) {
    dfmt <- meta$date_format
    axis$format <- if (is.character(dfmt) && length(dfmt) == 1L && startsWith(trimws(dfmt), "%")) {
      trimws(dfmt)
    } else {
      "%Y-%m-%d"
    }
    if (!is.null(base_title)) axis$title <- base_title
    return(axis)
  }

  if (!is.null(dt) && dt %in% c("datetime", "timestamp")) {
    dfmt <- meta$date_format
    axis$format <- if (is.character(dfmt) && length(dfmt) == 1L && startsWith(trimws(dfmt), "%")) {
      trimws(dfmt)
    } else {
      "%Y-%m-%d %H:%M"
    }
    tz <- if (is.character(meta$timezone) && length(meta$timezone) == 1L && nzchar(trimws(meta$timezone))) {
      trimws(meta$timezone)
    } else {
      NULL
    }
    eff_title <- .jg_append_unit_hint(base_title, tz)
    if (!is.null(eff_title)) axis$title <- eff_title
    return(axis)
  }

  if (!is.null(dt) && dt %in% c("time", "time64")) {
    axis$labelExpr <- paste0(
      "pad(floor(((datum.value % 86400) + 86400) % 86400 / 3600), 2, '0', 'left') + ':' + ",
      "pad(floor((((datum.value % 86400) + 86400) % 86400 % 3600) / 60), 2, '0', 'left')"
    )
    if (!is.null(base_title)) axis$title <- base_title
    return(axis)
  }

  if (identical(dt, "duration")) {
    du <- if (is.character(meta$duration_unit) && length(meta$duration_unit) == 1L && nzchar(trimws(meta$duration_unit))) {
      tolower(trimws(meta$duration_unit))
    } else {
      NULL
    }
    if (!is.null(du) && du %in% .JG_FIXED_DURATION_UNITS) {
      if (!is.null(dec)) {
        axis$labelExpr <- sprintf(
          "format(datum.value, %s) + %s",
          .jg_json_quote(sprintf(".%df", dec)),
          .jg_json_quote(paste0(" ", du))
        )
      } else {
        axis$labelExpr <- sprintf("datum.label + %s", .jg_json_quote(paste0(" ", du)))
      }
      eff_title <- .jg_append_unit_hint(base_title, du)
      if (!is.null(eff_title)) axis$title <- eff_title
    } else {
      if (!is.null(dec)) axis$format <- sprintf(".%df", dec)
      if (!is.null(base_title)) axis$title <- base_title
    }
    return(axis)
  }

  if (!is.null(dec)) axis$format <- sprintf(".%df", dec)
  if (!is.null(base_title)) axis$title <- base_title
  axis
}

#' Build a theme-free temporal X-axis encoding channel for `vl_encode(x = ...)`.
#' @export
vl_temporal_x <- function(field, title = NULL, meta = NULL, axis_format = NULL,
                          time_unit = NULL, nice = NULL, domain = NULL, ...) {
  ax <- vl_axis_format_for_meta(meta, title = title)
  if (!is.null(axis_format)) {
    ax$format <- as.character(axis_format)[1L]
  } else if (is.null(ax$format)) {
    dt_m <- if (is.list(meta) && is.character(meta$data_type)) tolower(trimws(meta$data_type[1L])) else ""
    ax$format <- if (dt_m %in% c("datetime", "timestamp")) "%Y-%m-%d %H:%M" else "%Y-%m-%d"
  }
  eff_title <- ax$title
  ax$title <- NULL
  if (is.null(eff_title) && !is.null(title)) eff_title <- jaspNg::jasp_decode(as.character(title)[1L])

  extra <- list(...)
  if (!is.null(time_unit)) extra$timeUnit <- time_unit
  sc_args <- list()
  if (!is.null(nice)) sc_args$nice <- nice
  if (!is.null(domain)) sc_args$domain <- domain
  if (length(sc_args) > 0L && is.null(extra$scale)) {
    extra$scale <- do.call(vl_scale, sc_args)
  }

  do.call(vl_temporal, c(
    list(
      field = field,
      title = if (!is.null(eff_title)) eff_title else waiver(),
      axis  = if (length(ax) > 0L) do.call(vl_axis, ax) else waiver()
    ),
    extra
  ))
}

#' Build a Vega-Lite v6 temporal tooltip with clean ISO date/datetime formatting.
#' @export
vl_temporal_tooltip <- function(field, title = NULL, meta = NULL, format = NULL) {
  eff_title <- if (!is.null(title)) {
    jaspNg::jasp_decode(as.character(title)[1L])
  } else if (is.list(meta) && is.character(meta$display_name) && nzchar(meta$display_name)) {
    jaspNg::jasp_decode(meta$display_name)
  } else {
    jaspNg::jasp_decode(as.character(field)[1L])
  }
  dt_m <- if (is.list(meta) && is.character(meta$data_type)) tolower(trimws(meta$data_type[1L])) else ""
  fmt <- if (!is.null(format)) {
    as.character(format)[1L]
  } else if (is.list(meta) && is.character(meta$date_format) && startsWith(trimws(meta$date_format), "%")) {
    trimws(meta$date_format)
  } else if (dt_m %in% c("datetime", "timestamp")) {
    "%Y-%m-%d %H:%M"
  } else {
    "%Y-%m-%d"
  }
  vl_tooltip(field, type = "temporal", title = eff_title, format = fmt)
}
