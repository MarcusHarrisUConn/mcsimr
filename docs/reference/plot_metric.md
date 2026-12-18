# Plot simulation performance metrics and diagnostics

`plot_metric()` draws a metric against sample size (or the primary
varying numeric design factor for custom specifications) with one line
per parameter (splitting by other varying design factors when up to 12
series result, or averaging over them otherwise).
`plot_metric_heatmap()` shows the same metric as a sample size by
parameter heatmap, averaging over any other design factors.
`plot_diagnostics()` draws a bar chart of diagnostic severities.

## Usage

``` r
plot_metric(
  summary,
  metric = "bias",
  term = NULL,
  path = NULL,
  width = 900,
  height = 650
)

plot_metric_heatmap(
  summary,
  metric = "bias",
  term = NULL,
  path = NULL,
  width = 900,
  height = 650
)

plot_diagnostics(diagnostics, path = NULL, width = 900, height = 650)
```

## Arguments

- summary:

  Metric summary from
  [`summarize_ols_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md),
  [`summarize_sem_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md),
  or
  [`summarize_custom_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md).

- metric:

  Name of the metric column to plot.

- term:

  Optional parameter names to keep.

- path:

  Optional PNG file to write instead of drawing on the current device.
  Missing parent directories are created.

- width, height:

  PNG size in pixels.

- diagnostics:

  Diagnostics data frame from
  [`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md).

## Value

`path`, invisibly (`NULL` when the plot was drawn on the current
device). Called for the side effect of drawing a plot.

## Details

The plots use base graphics. With `path = NULL` they are drawn on the
current graphics device; otherwise they are written to a PNG file.

## See also

[`save_metric_plots()`](https://marcusharrisphd.com/mcsimr/reference/save_metric_plots.md)

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100, 200), reps = 20, betas = c(0.2, 0))
raw <- run_ols_simulation(spec)
summary <- summarize_ols_results(raw)

plot_metric(summary, metric = "rmse")

plot_metric_heatmap(summary, metric = "bias")

plot_diagnostics(simulation_diagnostics(raw, summary, spec))
```
