# Pure-R zero-JS pipe-friendly lazy Vega-Lite v6 DSL (`vl_*`).
# Emits clean theme-free `jasp_vl_spec` S3 lists compatible with `jaspNg::jasp_report()$plot()`,
# automatic uncompressed Arrow IPC sidecar externalization (>3,000 rows), and `@jasp/results-ui`.

.VL_SCHEMA_V6 <- "https://vega.github.io/schema/vega-lite/v6.json"

`%||%` <- function(a, b) if (is.null(a)) b else a

.drop_nulls <- function(x) {
  if (!is.list(x) || length(x) == 0L) return(x)
  keep <- !vapply(x, is.null, logical(1L))
  x[keep]
}

.as_json_array <- function(x) {
  if (is.null(x)) return(NULL)
  if (inherits(x, "AsIs")) return(x)
  if (is.list(x)) return(I(unname(x)))
  I(as.list(x))
}

#' Escape special Vega-Lite field path characters (`.`, `[`, `]`, `\`) in column names.
#' @export
vl_escape_field <- function(name) {
  gsub("([\\\\.\\[\\]])", "\\\\\\1", as.character(name)[1L], perl = TRUE)
}

.wrap_spec <- function(spec) {
  if (is.null(spec[["$schema"]])) {
    spec <- c(list(`$schema` = .VL_SCHEMA_V6), spec)
  }
  structure(spec, class = "jasp_vl_spec")
}

.strip_child_schema <- function(spec) {
  s <- unclass(spec)
  s[["$schema"]] <- NULL
  s
}

.normalize_mark_args <- function(args) {
  args <- .drop_nulls(args)
  if (!is.null(args$strokeDash)) args$strokeDash <- .as_json_array(as.numeric(args$strokeDash))
  if (!is.null(args$cornerRadius)) args$cornerRadius <- args$cornerRadius
  args
}

#' Start a lazy Vega-Lite v6 chart spec, optionally attaching a `data.frame` lazily
#' (externalized to uncompressed `.arrow` sidecar by `report$plot()` when rows > 3,000).
#' @export
vl_chart <- function(data = NULL, ...) {
  spec <- list(`$schema` = .VL_SCHEMA_V6)
  if (!is.null(data)) {
    if (is.data.frame(data)) {
      spec$data <- list(values = data)
    } else if (is.list(data)) {
      spec$data <- data
    } else {
      stop("vl_chart(): `data` must be a data.frame, list, or NULL.", call. = FALSE)
    }
  }
  extra <- .drop_nulls(list(...))
  for (nm in names(extra)) spec[[nm]] <- extra[[nm]]
  structure(spec, class = "jasp_vl_spec")
}

#' Set the Vega-Lite mark on a chart spec (supports arbitrary Vega-Lite v6 mark properties via `...`).
#' @export
vl_mark <- function(chart, type, ...) {
  extra <- .normalize_mark_args(list(...))
  s <- unclass(chart)
  if (length(extra) == 0L) {
    s$mark <- as.character(type)[1L]
  } else {
    s$mark <- c(list(type = as.character(type)[1L]), extra)
  }
  .wrap_spec(s)
}

#' @export
vl_mark_point <- function(chart, ...) vl_mark(chart, "point", ...)
#' @export
vl_mark_circle <- function(chart, ...) vl_mark(chart, "circle", ...)
#' @export
vl_mark_line <- function(chart, ...) vl_mark(chart, "line", ...)
#' @export
vl_mark_area <- function(chart, ...) vl_mark(chart, "area", ...)
#' @export
vl_mark_bar <- function(chart, ...) vl_mark(chart, "bar", ...)
#' @export
vl_mark_rect <- function(chart, ...) vl_mark(chart, "rect", ...)
#' @export
vl_mark_rule <- function(chart, ...) vl_mark(chart, "rule", ...)
#' @export
vl_mark_tick <- function(chart, ...) vl_mark(chart, "tick", ...)
#' @export
vl_mark_text <- function(chart, ...) vl_mark(chart, "text", ...)
#' @export
vl_mark_arc <- function(chart, ...) vl_mark(chart, "arc", ...)
#' @export
vl_mark_errorbar <- function(chart, ...) vl_mark(chart, "errorbar", ...)
#' @export
vl_mark_boxplot <- function(chart, ...) vl_mark(chart, "boxplot", ...)

#' Build a Vega-Lite axis object (passing arbitrary v6 properties via `...`).
#' @export
vl_axis <- function(title = waiver(), values = NULL, labelExpr = NULL, grid = NULL, format = NULL, ...) {
  out <- .drop_nulls(c(
    list(labelExpr = labelExpr, grid = grid, format = format),
    list(...)
  ))
  if (!inherits(title, "jasp_vl_waiver")) {
    if (is.null(title)) out["title"] <- list(NULL) else out$title <- as.character(title)[1L]
  }
  if (!is.null(values)) out$values <- .as_json_array(values)
  out
}

#' Build a Vega-Lite scale object (passing arbitrary v6 properties via `...`).
#' @export
vl_scale <- function(type = NULL, domain = NULL, range = NULL, zero = NULL, nice = NULL, ...) {
  out <- .drop_nulls(c(
    list(type = type, zero = zero, nice = nice),
    list(...)
  ))
  if (!is.null(domain)) out$domain <- .as_json_array(domain)
  if (!is.null(range)) out$range <- .as_json_array(range)
  out
}

#' Build a Vega-Lite legend object (pass `NULL` directly to channel `legend = NULL` to hide legend).
#' @export
vl_legend <- function(title = NULL, orient = NULL, ...) {
  .drop_nulls(c(list(title = title, orient = orient), list(...)))
}

.parse_shorthand_field <- function(field, type = NULL) {
  if (!is.character(field) || length(field) != 1L) {
    stop("Field must be a single character string.", call. = FALSE)
  }
  if (is.null(type) && grepl(":(Q|N|O|T|G)$", field)) {
    code <- substr(field, nchar(field), nchar(field))
    fname <- substr(field, 1L, nchar(field) - 2L)
    tmap <- c(Q = "quantitative", N = "nominal", O = "ordinal", T = "temporal", G = "geojson")
    return(list(field = fname, type = unname(tmap[[code]])))
  }
  list(field = field, type = type)
}

.is_vl_sort_keyword <- function(s) {
  if (inherits(s, "AsIs")) return(FALSE)
  is.character(s) && length(s) == 1L && !is.na(s) &&
    (s %in% c("ascending", "descending") ||
     grepl("^-?(x|y|color|fill|stroke|size|shape|opacity|theta|radius|xOffset|yOffset)$", s, perl = TRUE))
}

#' Build a Vega-Lite field encoding channel (supports `"col:Q"` shorthand + explicit `NULL` axis/legend/stack/title!).
#' @export
vl_field <- function(field, type = NULL, title = waiver(), axis = waiver(),
                     scale = waiver(), legend = waiver(), sort = waiver(),
                     stack = waiver(), format = NULL, aggregate = waiver(),
                     bin = waiver(), ...) {
  parsed <- .parse_shorthand_field(field, type)
  ch <- list(field = parsed$field)
  if (!is.null(parsed$type)) ch$type <- parsed$type

  if (!inherits(title, "jasp_vl_waiver")) {
    if (is.null(title)) ch["title"] <- list(NULL) else ch$title <- as.character(title)[1L]
  }
  if (!inherits(axis, "jasp_vl_waiver")) {
    if (is.null(axis)) ch["axis"] <- list(NULL) else ch$axis <- axis
  }
  if (!inherits(scale, "jasp_vl_waiver")) {
    if (is.null(scale)) ch["scale"] <- list(NULL) else ch$scale <- scale
  }
  if (!inherits(legend, "jasp_vl_waiver")) {
    if (is.null(legend)) ch["legend"] <- list(NULL) else ch$legend <- legend
  }
  if (!inherits(sort, "jasp_vl_waiver")) {
    if (is.null(sort)) {
      ch["sort"] <- list(NULL)
    } else if (is.list(sort) && !is.null(names(sort)) && !inherits(sort, "AsIs")) {
      ch$sort <- sort
    } else if (.is_vl_sort_keyword(sort)) {
      ch$sort <- sort
    } else {
      ch$sort <- .as_json_array(sort)
    }
  }
  if (!inherits(stack, "jasp_vl_waiver")) {
    if (is.null(stack)) ch["stack"] <- list(NULL) else ch$stack <- stack
  }
  if (!is.null(format)) ch$format <- as.character(format)[1L]
  if (!inherits(aggregate, "jasp_vl_waiver")) {
    if (is.null(aggregate)) ch["aggregate"] <- list(NULL) else ch$aggregate <- aggregate
  }
  if (!inherits(bin, "jasp_vl_waiver")) {
    if (is.null(bin)) ch["bin"] <- list(NULL) else ch$bin <- bin
  }

  extra <- list(...)
  for (nm in names(extra)) {
    if (is.null(extra[[nm]])) ch[nm] <- list(NULL) else ch[[nm]] <- extra[[nm]]
  }
  ch
}

waiver <- function() structure(list(), class = "jasp_vl_waiver")

#' Quantitative field encoding helper.
#' @export
vl_q <- function(field, ...) vl_field(field, type = "quantitative", ...)

#' Nominal field encoding helper.
#' @export
vl_n <- function(field, ...) vl_field(field, type = "nominal", ...)

#' Ordinal field encoding helper.
#' @export
vl_o <- function(field, ...) vl_field(field, type = "ordinal", ...)

#' Text label field encoding helper (nominal string channel; use for `vl_encode(text = ...)`).
#' @export
vl_text <- function(field, ...) vl_field(field, type = "nominal", ...)

#' Temporal field encoding helper (date/time axis). Prefer `vl_temporal()` over `vl_t()` for clarity.
#' @export
vl_temporal <- function(field, ...) vl_field(field, type = "temporal", ...)

#' Temporal field encoding helper (alias of `vl_temporal()`; NOT for text labels — use `vl_text()` or `vl_n()`).
#' @export
vl_t <- function(field, ...) vl_field(field, type = "temporal", ...)

#' Constant visual channel value (`{"value": v}`).
#' @export
vl_value <- function(v) list(value = v)

#' Constant data-space datum channel (`{"datum": d}`).
#' @export
vl_datum <- function(d, type = NULL) {
  out <- list(datum = d)
  if (!is.null(type)) out$type <- type
  out
}

#' Conditional encoding backed by a Vega-Lite selection parameter (`{"condition": ..., "value": ...}`).
#' @export
vl_cond <- function(param, then_value, otherwise_value, empty = NULL) {
  cond <- list(param = as.character(param)[1L], value = then_value)
  if (!is.null(empty)) cond$empty <- isTRUE(empty)
  list(condition = cond, value = otherwise_value)
}

#' Build a tooltip field specification.
#' @export
vl_tooltip <- function(field, type = NULL, title = NULL, format = NULL, ...) {
  parsed <- .parse_shorthand_field(field, type)
  out <- list(field = parsed$field)
  if (!is.null(parsed$type)) out$type <- parsed$type
  if (!is.null(title)) out$title <- as.character(title)[1L]
  if (!is.null(format)) out$format <- as.character(format)[1L]
  extra <- .drop_nulls(list(...))
  for (nm in names(extra)) out[[nm]] <- extra[[nm]]
  out
}

#' Attach or merge encoding channels on a chart spec.
#' String shorthands like `"x:Q"` are automatically parsed into `{field, type}` objects.
#' @export
vl_encode <- function(chart, ...) {
  s <- unclass(chart)
  enc <- s$encoding %||% list()
  args <- list(...)
  for (nm in names(args)) {
    val <- args[[nm]]
    if (is.null(val)) next
    if (identical(nm, "tooltip")) {
      if (is.character(val) && length(val) == 1L) {
        enc[[nm]] <- vl_tooltip(val)
      } else if (is.list(val)) {
        # Ensure tooltip list is serialized as a JSON array even when length 1
        items <- lapply(val, function(el) if (is.character(el)) vl_tooltip(el) else el)
        enc[[nm]] <- I(unname(items))
      } else {
        enc[[nm]] <- val
      }
    } else if (is.character(val) && length(val) == 1L) {
      ch <- vl_field(val)
      if (identical(nm, "text") && identical(ch$type, "temporal")) {
        stop(
          "vl_encode(text = ...): received type='temporal' (e.g. ':T' or vl_t()). Use vl_text() or vl_n() for text labels.",
          call. = FALSE
        )
      }
      enc[[nm]] <- ch
    } else {
      if (identical(nm, "text") && is.list(val) && identical(val$type, "temporal")) {
        stop(
          "vl_encode(text = ...): received type='temporal' (likely from vl_t()). Use vl_text() or vl_n() for text labels; use vl_temporal() only for date/time axes.",
          call. = FALSE
        )
      }
      enc[[nm]] <- val
    }
  }
  s$encoding <- enc
  .wrap_spec(s)
}

#' Create a Vega-Lite v6 point selection parameter (defaults to JASP's standard `jasp_select` on `_row_id`).
#' @export
vl_select_points <- function(name = "jasp_select", fields = "_row_id", toggle = TRUE, ...) {
  sel <- c(
    list(type = "point", fields = .as_json_array(as.character(fields)), toggle = toggle),
    .drop_nulls(list(...))
  )
  list(name = as.character(name)[1L], select = sel)
}

#' Attach Vega-Lite `params` (e.g. `vl_select_points()`) to a chart spec.
#' @export
vl_params <- function(chart, ...) {
  s <- unclass(chart)
  existing <- if (!is.null(s$params)) unclass(s$params) else list()
  added <- list(...)
  if (length(added) == 1L && is.list(added[[1L]]) && is.null(added[[1L]]$name)) {
    added <- added[[1L]]
  }
  s$params <- I(unname(c(existing, added)))
  .wrap_spec(s)
}

#' Append Vega-Lite `transform` steps (e.g. `list(calculate = ..., as = ...)`).
#' @export
vl_transform <- function(chart, ...) {
  s <- unclass(chart)
  existing <- if (!is.null(s$transform)) unclass(s$transform) else list()
  added <- list(...)
  s$transform <- I(unname(c(existing, added)))
  .wrap_spec(s)
}

#' Compose multiple charts into a layered Vega-Lite spec.
#' @export
vl_layer <- function(..., data = NULL) {
  dots <- list(...)
  if (length(dots) == 1L && is.list(dots[[1L]]) && !inherits(dots[[1L]], "jasp_vl_spec")) {
    dots <- dots[[1L]]
  }
  dots <- dots[!vapply(dots, is.null, logical(1L))]
  children <- lapply(dots, .strip_child_schema)
  spec <- list(`$schema` = .VL_SCHEMA_V6, layer = I(unname(children)))
  if (!is.null(data)) {
    spec$data <- if (is.data.frame(data)) list(values = data) else data
  }
  structure(spec, class = "jasp_vl_spec")
}

#' Vertically concatenate multiple charts (`vconcat`).
#' @export
vl_vconcat <- function(..., spacing = NULL) {
  dots <- list(...)
  if (length(dots) == 1L && is.list(dots[[1L]]) && !inherits(dots[[1L]], "jasp_vl_spec")) {
    dots <- dots[[1L]]
  }
  dots <- dots[!vapply(dots, is.null, logical(1L))]
  children <- lapply(dots, .strip_child_schema)
  spec <- list(`$schema` = .VL_SCHEMA_V6, vconcat = I(unname(children)))
  if (!is.null(spacing)) spec$spacing <- spacing
  structure(spec, class = "jasp_vl_spec")
}

#' Horizontally concatenate multiple charts (`hconcat`).
#' @export
vl_hconcat <- function(..., spacing = NULL) {
  dots <- list(...)
  if (length(dots) == 1L && is.list(dots[[1L]]) && !inherits(dots[[1L]], "jasp_vl_spec")) {
    dots <- dots[[1L]]
  }
  dots <- dots[!vapply(dots, is.null, logical(1L))]
  children <- lapply(dots, .strip_child_schema)
  spec <- list(`$schema` = .VL_SCHEMA_V6, hconcat = I(unname(children)))
  if (!is.null(spacing)) spec$spacing <- spacing
  structure(spec, class = "jasp_vl_spec")
}

#' Facet a chart by `row`, `column`, or wrapping `facet` field.
#' @export
vl_facet <- function(chart, row = NULL, column = NULL, facet = NULL, columns = NULL, spacing = NULL) {
  child <- .strip_child_schema(chart)
  parent_data <- child$data
  child$data <- NULL
  fobj <- if (!is.null(facet)) {
    if (is.character(facet)) vl_field(facet) else facet
  } else {
    .drop_nulls(list(
      row    = if (is.character(row)) vl_field(row) else row,
      column = if (is.character(column)) vl_field(column) else column
    ))
  }
  spec <- list(`$schema` = .VL_SCHEMA_V6)
  if (!is.null(parent_data)) spec$data <- parent_data
  spec$facet <- fobj
  spec$spec <- child
  if (!is.null(columns)) spec$columns <- as.integer(columns)
  if (!is.null(spacing)) spec$spacing <- spacing
  structure(spec, class = "jasp_vl_spec")
}

#' Configure scale resolution (`"shared"` or `"independent"`) on layered/concatenated specs.
#' @export
vl_resolve_scale <- function(chart, ...) {
  s <- unclass(chart)
  res <- s$resolve %||% list()
  sc <- res$scale %||% list()
  args <- .drop_nulls(list(...))
  for (nm in names(args)) sc[[nm]] <- args[[nm]]
  res$scale <- sc
  s$resolve <- res
  .wrap_spec(s)
}

#' Configure legend resolution (`"shared"` or `"independent"`) on layered/concatenated specs.
#' @export
vl_resolve_legend <- function(chart, ...) {
  s <- unclass(chart)
  res <- s$resolve %||% list()
  lg <- res$legend %||% list()
  args <- .drop_nulls(list(...))
  for (nm in names(args)) lg[[nm]] <- args[[nm]]
  res$legend <- lg
  s$resolve <- res
  .wrap_spec(s)
}

#' Set top-level Vega-Lite properties (`width`, `height`, `title`, `padding`, `bounds`, ...).
#' @export
vl_properties <- function(chart, width = NULL, height = NULL, title = NULL, ...) {
  s <- unclass(chart)
  args <- .drop_nulls(c(list(width = width, height = height, title = title), list(...)))
  for (nm in names(args)) s[[nm]] <- args[[nm]]
  .wrap_spec(s)
}

#' Finalize a `jasp_vl_spec` into an inline Vega-Lite v6 list (converting any lazy data.frames to records).
#' @export
vl_spec <- function(chart) {
  if (!inherits(chart, "jasp_vl_spec") && !is.list(chart)) {
    stop("vl_spec() expects a jasp_vl_spec or list.", call. = FALSE)
  }
  jaspNg:::.externalize_vl_spec(chart, plot_id = "inline", output_dir = NULL)$spec
}

#' @export
print.jasp_vl_spec <- function(x, ...) {
  if (interactive() && requireNamespace("vegawidget", quietly = TRUE)) {
    spec_json <- jaspNg::jasp_to_json(vl_spec(x))
    print(vegawidget::as_vegaspec(spec_json))
  } else {
    s <- unclass(x)
    kind <- if (!is.null(s$layer)) sprintf("layered (%d layers)", length(s$layer))
            else if (!is.null(s$vconcat)) sprintf("vconcat (%d views)", length(s$vconcat))
            else if (!is.null(s$hconcat)) sprintf("hconcat (%d views)", length(s$hconcat))
            else if (!is.null(s$facet)) "faceted"
            else if (is.list(s$mark)) as.character(s$mark$type %||% "unknown")
            else as.character(s$mark %||% "empty")
    cat(sprintf("<jasp_vl_spec [Vega-Lite v6: %s]>\n", kind))
  }
  invisible(x)
}
