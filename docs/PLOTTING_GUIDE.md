# R NG Plotting Guide (`jaspGraphsNg`)

`jaspGraphsNg` is a pure-R, zero-JavaScript **Vega-Lite v6** chart DSL (`vl_*`), **21 canonical statistical plot builders** (`jg_*`), and a **Level 2 custom SVG/PNG escape hatch** (`jg_render_custom_plot`) targeting NEO JASP's `neo-v2` results engine.

---

## 1. How the Plot Architecture Works

```text
jaspGraphsNg (Pure R)               jaspNg::jasp_report()$plot()       @jasp/results-ui (WebEngine)
────────────────────────────── ───► ───────────────────────────── ───► ───────────────────────────────
Theme-free Vega-Lite v6 spec        • Strict RFC 8259 jasp_to_json()   • APA Light / Dark / Compact theme
• Lazy data.frame in data$values    • >3,000 rows -> .arrow sidecar    • Live Plot Editor (<16 ms, no rerun)
• clip = TRUE on curves/points      • D11 label decoding               • Auto-injected jasp_zoom & pan
• _row_id + vl_select_points()      • Unnames row arrays cleanly       • SVG (<=3k) / WebGPU -> Canvas (>3k)
• Optional jg_palette()                                                • Point brushing -> Desktop Filter
```

### Critical Vega-Lite v6 Rules in `jaspGraphsNg`
1. **Stay theme-free:** Never hardcode backgrounds, font families, or global `config` colors — `@jasp/results-ui` applies APA Light / Dark / Compact themes automatically.
2. **Never emit `jasp_zoom`:** `@jasp/results-ui` injects and hoists `jasp_zoom` automatically across unit, layered, and marginal `vconcat`/`hconcat` layouts.
3. **Always set `clip = TRUE`** on curves, KDE/violin areas, regression lines, CI ribbons, and point layers so user zoom and axis-range edits never bleed past axes.
4. **Never pass `vl_t()` for text!** `vl_t()` means **temporal** (`type = "temporal"`). Use `vl_text()` for text annotations and `vl_temporal()` for dates (`vl_encode()` raises an error if `text = vl_t(...)` is passed).
5. **Escape dynamic field names:** Wrap user/column-derived field names with `vl_escape_field(name)` so dots, brackets, or backslashes (e.g. `Sepal.Length`, `Score [ms]`) never break Vega-Lite nested path resolution.
6. **Keep `data.frame`s lazy:** Pass `data.frame` objects straight into `vl_chart(df)` or `jg_*()` — do **not** call `vl_spec()` before `report$plot()`, otherwise `report$plot()` cannot externalize tables with `> 3,000` rows to uncompressed `.arrow` IPC sidecars!
7. **Preserve factor level order:** Pass `group_order = jaspNg::jasp_factor_levels(x)` (never alphabetically sorted). Single-element custom `sort` vectors are automatically wrapped with `I()` by `vl_field()` so Vega-Lite receives a JSON array.
8. **Enable brushing via `_row_id`:** Pass `row_ids = df[["__row_id"]]` and `selectable = TRUE` on `jg_*` builders (or include `_row_id` + `vl_params(vl_select_points())` on custom `vl_*` charts).

---

## 2. Canonical & Diagnostic Chart Catalog (21 Builders)

### Descriptives & Distributions (`R/descriptives.R`, `R/diagnostics.R`)

| Function | Purpose & Key Arguments | Brushing (`_row_id`) |
|---|---|---|
| `jg_descriptives_interval(groups, estimates, ci_lower, ci_upper, ...)` | Group estimates + CI error bars + optional connecting line | — |
| `jg_bar_plot(groups, estimates, ci_lower = NULL, ci_upper = NULL, fix_zero = TRUE, ...)` | Bar chart with optional CI error bars | — |
| `jg_qq_plot(residuals, row_ids = NULL, standardize = TRUE, ci_level = NULL, ...)` | Normal Q-Q plot with exact asymmetric Beta order-statistic CI bands | Yes |
| `jg_raincloud(groups, values, row_ids = NULL, group_order = NULL, horizontal = FALSE, ...)` | Half-violin KDE + box + deterministic jittered points | Yes |
| `jg_scatter(x, y, row_ids = NULL, groups = NULL, regression = FALSE, regression_type = c("linear", "smooth"), marginal = FALSE, ...)` | Scatter with optional linear/LOESS fit, CI ribbon & top/right marginal densities | Yes |
| `jg_histogram(values, breaks = NULL, show_density = FALSE, show_rug = FALSE, ...)` | Pre-binned histogram with optional density curve & rug | — |
| `jg_boxplot(groups, values, row_ids = NULL, show_violin = FALSE, show_jitter = FALSE, label_outliers = FALSE, ...)` | Boxplot with optional violin, jitter, and outlier labels | Yes |
| `jg_likert(items, categories, percentages, ...)` | Stacked/diverging Likert percentage bars | — |
| `jg_pareto(categories, counts, show_rule_80 = TRUE, ...)` | Sorted Pareto bars + cumulative % + 80% rule | — |
| `jg_pie(categories, counts, donut_inner_radius = 0L, ...)` | Pie / donut chart | — |
| `jg_correlation_matrix(data, variables = NULL, method = c("pearson", "spearman"), ...)` | Scatterplot matrix (SPLOM) with diagonal densities & regression lines | — |

### Diagnostics & Model Evaluation (`R/diagnostics.R`)

| Function | Purpose & Key Arguments | Brushing (`_row_id`) |
|---|---|---|
| `jg_heatmap(row_labels, col_labels, values, color_scheme = "redblue", domain_mid = 0.0, log_scale = FALSE, ...)` | Annotated matrix heatmap with auto-contrast text | — |
| `jg_residuals_plot(fitted, residuals, row_ids = NULL, add_smooth = TRUE, zero_line = TRUE, ...)` | Residuals vs. fitted with smooth curve & zero rule | Yes |
| `jg_roc_curve(fpr = NULL, tpr = NULL, curves = NULL, diagonal = TRUE, ...)` | Single or multi-model ROC curve | — |
| `jg_scree_plot(eigenvalues, simulated_eigenvalues = NULL, kaiser_threshold = 1.0, ...)` | Scree plot with optional parallel-analysis curve | — |
| `jg_forest_plot(labels, estimates, ci_lower, ci_upper, groups = NULL, zero_line = TRUE, ...)` | Coefficient / effect-size forest plot | — |
| `jg_trace_plot(chains, parameter_label = "Parameter", ...)` | Multi-chain MCMC trace plot | — |

### Bayesian Plots, Palettes & Helpers (`R/bayesian.R`, `R/palettes.R`, `R/evidence.R`)

| Function | Purpose |
|---|---|
| `jg_prior_and_posterior(x, prior_density, posterior_density, bf10, ...)` | Prior vs. posterior with Savage-Dickey dots, CrI whisker & BF pizza |
| `jg_bf_robustness(rscale, bf10, user_rscale = sqrt(0.5), show_evidence_bands = TRUE, ...)` | Prior-width robustness curve + Jeffreys bands + max BF |
| `jg_bf_sequential(n, bf10, robustness_curves = NULL, show_evidence_bands = TRUE, ...)` | Sequential BF trajectory with optional robustness overlays |
| `jg_bf_pizza(bf10, hypothesis = "two-sided", size = 84L)` | Standalone Bayesian evidence wheel |
| `jg_palette(palette = NULL)` | Shared palettes: `"colorblind"`, `"colorblindalt"`, `"viridis"`, `"ggplot2"`, `"gray"`/`"grey"`, hex vector, or `NULL` |
| `jg_jeffreys_evidence_label()`, `jg_bf_symbol()`, `jg_format_bf_text()`, `jg_bf_posterior_probs()` | Jeffreys evidence helpers |

---

## 3. `vl_*` Pipe DSL Cookbook

### Core Building Blocks (`R/vl_dsl.R`)
- **Marks:** `vl_mark_point`, `vl_mark_circle`, `vl_mark_line`, `vl_mark_area`, `vl_mark_bar`, `vl_mark_rect`, `vl_mark_rule`, `vl_mark_tick`, `vl_mark_text`, `vl_mark_arc`, `vl_mark_errorbar`, `vl_mark_boxplot`.
- **Encodings:** `vl_q` (quantitative), `vl_n` (nominal), `vl_o` (ordinal), `vl_text` (nominal text), `vl_temporal` (temporal), `vl_value`, `vl_datum`, `vl_cond`, `vl_tooltip`, `vl_axis`, `vl_scale`, `vl_legend`.
- **Composition:** `vl_layer(..., data = NULL)`, `vl_hconcat(...)`, `vl_vconcat(...)`, `vl_facet(...)`, `vl_resolve_scale(...)`, `vl_resolve_legend(...)`, `vl_properties(width = ..., height = ..., title = ...)`.

### Example: Layered Ribbon + Selectable Points

```r
library(jaspGraphsNg)

df_plot <- data.frame(
  x         = x_vals,
  y         = y_vals,
  lo        = ci_lo,
  hi        = ci_hi,
  `_row_id` = row_ids,
  check.names = FALSE
)

ribbon <- vl_chart() |>
  vl_mark_area(opacity = 0.2, clip = TRUE) |>
  vl_encode(
    x  = vl_q("x", title = "Predictor"),
    y  = vl_q("lo", title = "Outcome"),
    y2 = vl_field("hi")
  )

pts <- vl_chart() |>
  vl_mark_circle(size = 50, clip = TRUE) |>
  vl_params(vl_select_points()) |>
  vl_encode(
    x       = vl_q("x"),
    y       = vl_q("y"),
    opacity = vl_cond("jasp_select", 0.9, 0.2),
    tooltip = list(vl_tooltip("x:Q", format = ".3f"), vl_tooltip("y:Q", format = ".3f"))
  )

spec <- vl_layer(ribbon, pts, data = df_plot) |>
  vl_properties(width = 460L, height = 320L)

report$plot("custom_fit", "Custom Model Fit", spec)
```

---

## 4. Level-2 Custom Plot Recipes (SVG, PNG & Extensible Formats)

For specialized diagrams that do not map naturally to Vega-Lite (e.g., SEM path diagrams, `qgraph` networks, smooth raster heatmaps, base-R/`grid`/`ggplot2` figures, or future 3D formats), use the **generalized closure-free recipe API** in `jaspNg` (mirrored 1:1 with Python `jasp-sdk`; see the runnable zero-`ggplot2` demo in `r/modules/jaspDataDemoNg/R/custom_plots_demo.R`):

- **Rendering-library agnostic:** R recipes do **not** have to use `ggplot2`. Return raw SVG text or PNG bytes from any library, or use the clearly-named optional convenience helpers in `jaspGraphsNg`:
  - `jg_base_plot_render_helper(draw_fn, ctx)` — wraps any base-R, `grid`, `qgraph`, or `semPlot` zero-arg closure using `svglite`/`grDevices::svg` for `"svg"` and `ragg::agg_png`/`grDevices::png` for `"png"`.
  - `jg_ggplot_render_helper(plot_obj, ctx)` — wraps a `ggplot2` (or printable `lattice`/`grid`) object at `(ctx$width, ctx$height, ctx$dpi, ctx$format)`.
- **Zero closures / zero RDS:** Small inputs go in `args` (strictly plain JSON — passing closures or `data.frame`s errors fast); tabular data goes in `data` (stored as LZ4 Arrow IPC sidecars and reloaded as `data.frame`s on re-render).
- **Resize by default:** `resizable = TRUE` by default (ensuring crisp PNG re-renders on resize and 300-DPI export); pass `resizable = FALSE` to opt out.

```r
# Example A: Resizable PNG recipe using base R / ragg + Arrow sidecar (zero ggplot2!)
draw_density_heatmap <- jaspNg::jasp_plot_recipe(
  "density_heatmap",
  format    = "png",
  resizable = TRUE,
  params    = list(
    jaspNg::jasp_plot_param("palette", "Palette", choices = c("viridis", "plasma", "blues"), default = "viridis"),
    jaspNg::jasp_plot_param("show_points", "Overlay points", default = TRUE)
  )
) %jasp% function(args, data, ctx) {
  pts <- data$points  # reloaded from recipes/<key>_points.arrow
  jaspGraphsNg::jg_base_plot_render_helper(function() {
    graphics::plot(pts$x, pts$y, pch = 16, main = sprintf("%s (%d DPI)", args$title, ctx$dpi))
  }, ctx)
}

# Example B: Optional ggplot2 recipe using the explicitly-named `jg_ggplot_render_helper()`
draw_gg_custom <- jaspNg::jasp_plot_recipe(
  "gg_custom",
  format    = "svg",
  resizable = TRUE,
  params    = list(jaspNg::jasp_plot_param("show_smooth", "Show smooth", default = TRUE))
) %jasp% function(args, data, ctx) {
  p <- ggplot2::ggplot(data$points, ggplot2::aes(x, y)) + ggplot2::geom_point()
  if (isTRUE(ctx$params$show_smooth)) p <- p + ggplot2::geom_smooth(method = "loess")
  jaspGraphsNg::jg_ggplot_render_helper(p, ctx)
}

# Register recipes on MODULE in R/zzz.R:
# MODULE <- jaspNg::jasp_module(..., plot_recipes = list(density_heatmap = draw_density_heatmap))

# Inside your analysis:
report$custom_plot(
  id     = "density_heatmap",
  title  = "Bivariate Density Heatmap",
  recipe = draw_density_heatmap,
  args   = list(title = "Bivariate Density"),
  data   = list(points = sim_df),
  width  = 440L,
  height = 340L
)
```

*(Note: `jg_render_custom_plot()` remains exported for one-shot static custom assets without re-rendering.)*
