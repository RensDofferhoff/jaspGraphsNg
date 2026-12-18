# jaspGraphsNg

Pure-R, zero-JavaScript Vega-Lite v6 chart DSL (`vl_*`) and 21 canonical theme-free JASP statistical plots (`jg_*`) for NEO JASP (`neo-v2` results and `@jasp/results-ui`).

- **Documentation:** Read the **[R NG Plotting Guide](docs/PLOTTING_GUIDE.md)** for the plot architecture, full 21-chart catalog, `vl_*` pipe DSL cookbook, and Level 2 custom SVG/PNG examples.
- **Companion SDK:** [`RensDofferhoff/jaspNg`](https://github.com/RensDofferhoff/jaspNg) ([R NG Quickstart](https://github.com/RensDofferhoff/jaspNg/blob/main/docs/QUICKSTART.md)).

## Highlights
- **Theme-free Vega-Lite v6 JSON specs:** All APA / Dark theming, interactive Plot Editor controls (ranges, custom ticks, significant/decimal digits, tick rotation, eliding/truncation, reference lines in <16 ms), and point selection → Exclude/Subset filters happen automatically in the NEO JASP frontend.
- **Lazy Arrow IPC sidecars:** Data frames stay lazy inside `spec$data$values` so `jaspNg::jasp_report()$plot()` automatically writes datasets >3,000 rows to uncompressed `.arrow` sidecars instead of giant JSON blobs.
- **Canonical JASP statistical plots (`jg_*`):**
  - Classical / descriptives: `jg_descriptives_interval()`, `jg_bar_plot()`, `jg_histogram()`, `jg_boxplot()`, `jg_qq_plot()`, `jg_raincloud()`, `jg_scatter()` (with optional regression & marginal densities), `jg_likert()`, `jg_pareto()`, `jg_pie()`, `jg_correlation_matrix()`, and `jg_palette()`.
  - Diagnostics & model evaluation: `jg_heatmap()`, `jg_residuals_plot()`, `jg_roc_curve()`, `jg_scree_plot()`, `jg_forest_plot()`, `jg_trace_plot()`.
  - Bayesian: `jg_prior_and_posterior()`, `jg_bf_robustness()`, `jg_bf_sequential()`, `jg_bf_pizza()`, plus Jeffreys evidence helpers.
- **Thin pipe-friendly Vega-Lite v6 builder (`vl_*`):** 1:1 sugar over Vega-Lite JSON (`vl_chart()`, `vl_mark_*()`, `vl_encode()`, `vl_escape_field()`, `vl_q()`, `vl_n()`, `vl_o()`, `vl_t()`, `vl_temporal()`, `vl_text()`, `vl_layer()`, `vl_hconcat()`, `vl_vconcat()`, etc.). Plain R lists and `vegawidget::as_vegaspec()` specs are also accepted directly by `report$plot()`.
- **Level 2 escape hatch:** `jg_render_custom_plot(..., format = c("svg", "png"))` for specialized `ggplot2` / base-R plots (e.g., SEM path diagrams, network graphs).

## Installation

```r
# Install jaspNg first (or let remotes resolve Remotes automatically)
remotes::install_github("RensDofferhoff/jaspNg")
remotes::install_github("RensDofferhoff/jaspGraphsNg")
```

## Quick Example

```r
library(jaspNg)
library(jaspGraphsNg)

# 1. Canonical JASP plot (1 call: tooltips, theming, Plot Editor & point selection)
spec <- jg_raincloud(
  groups      = df$group,
  values      = df$score,
  row_ids     = df$`__row_id`,
  group_label = "Group",
  value_label = "Score",
  selectable  = TRUE
)

# 2. Custom Vega-Lite v6 plot via thin pipe DSL (same Plot Editor & theming)
spec2 <- vl_chart(df) |>
  vl_mark_point(filled = TRUE, size = 60) |>
  vl_encode(
    x       = vl_q("fitted", title = "Fitted values"),
    y       = vl_q("resid",  title = "Residuals"),
    color   = vl_n("group",  title = "Group"),
    tooltip = list(
      vl_tooltip("group:N"),
      vl_tooltip("fitted:Q", format = ".3f"),
      vl_tooltip("resid:Q",  format = ".3f")
    )
  )

# Local preview in RStudio (optional Suggests: vegawidget)
if (requireNamespace("vegawidget", quietly = TRUE)) {
  vegawidget::vegawidget(vegawidget::as_vegaspec(jaspNg::jasp_to_json(spec2)))
}
```

## Testing

```r
testthat::test_local(".")
```
