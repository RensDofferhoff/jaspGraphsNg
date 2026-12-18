# Shared JASP color palettes for `jaspGraphsNg`.

.JASP_PALETTES <- list(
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
    if (!is.null(.JASP_PALETTES[[key]])) return(.JASP_PALETTES[[key]])
    if (startsWith(trimws(p[1L]), "#")) return(trimws(p[1L]))
    return(NULL)
  }
  p
}
