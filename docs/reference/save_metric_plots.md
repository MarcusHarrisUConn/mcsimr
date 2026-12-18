# Save a set of simulation figures as PNG files

`save_metric_plots()` writes one line plot per metric.
`save_publication_plots()` writes a line plot and a heatmap per metric
plus the diagnostic severity plot.

## Usage

``` r
save_metric_plots(summary, path, metrics = default_plot_metrics(summary))

save_publication_plots(
  summary,
  diagnostics,
  path,
  metrics = default_plot_metrics(summary)
)
```

## Arguments

- summary:

  Metric summary from
  [`summarize_ols_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md),
  [`summarize_sem_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md),
  or
  [`summarize_custom_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md).

- path:

  Directory in which to write the PNG files. It is created when it does
  not exist.

- metrics:

  Metrics to plot. Defaults to whichever of bias, RMSE, coverage, power,
  and Type I error are present in `summary`.

- diagnostics:

  Diagnostics data frame from
  [`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md).

## Value

A named character vector of the PNG file paths written, invisibly.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
raw <- run_ols_simulation(spec)
summary <- summarize_ols_results(raw)

figures <- file.path(tempdir(), "mcsimr-figures")
files <- save_metric_plots(summary, figures)
basename(files)
#> [1] "bias.png"         "rmse.png"         "coverage.png"     "power.png"       
#> [5] "type_i_error.png"
unlink(figures, recursive = TRUE)
```
