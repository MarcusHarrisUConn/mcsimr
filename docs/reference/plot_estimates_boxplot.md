# Publication-grade simulation plots: boxplots, zip plots, and MCSE forest plots

Extends
[`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)
with three diagnostic and comparative plots widely recommended for
reporting Monte Carlo simulation studies (Morris, White, & Crowther,
2019):

- `plot_estimates_boxplot()` draws box-and-whisker plots of the
  replication-level estimates across conditions or competing models,
  overlaid with a dashed reference line at the true population value
  (when constant across shown conditions).

- `plot_zip()` draws a Morris, White, and Crowther (2019) zip plot of
  confidence intervals ranked by distance from the population truth,
  highlighting covering versus non-covering intervals alongside nominal
  coverage.

- `plot_metric_forest()` draws a horizontal dot-and-whisker (forest)
  plot of a summary performance metric with \\\pm 1.96 \times
  \text{MCSE}\\ error bars and a dashed benchmark reference line (0 for
  bias, 0.95 for coverage, 0.05 for Type I error, 0.80 for power).

## Usage

``` r
plot_estimates_boxplot(
  results,
  term = NULL,
  path = NULL,
  width = 950,
  height = 650
)

plot_zip(
  results,
  term = NULL,
  condition_id = NULL,
  path = NULL,
  width = 900,
  height = 650
)

plot_metric_forest(
  summary,
  metric = "bias",
  term = NULL,
  path = NULL,
  width = 950,
  height = 650
)
```

## Arguments

- results:

  Raw replication-level results data frame (`study$raw_results`, or
  output from
  [`run_ols_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md),
  [`run_sem_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md),
  or
  [`run_custom_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md)).

- term:

  Character string naming one parameter/estimand to display. Defaults to
  the first available `term`.

- path:

  Optional PNG file path to write instead of drawing on the current
  graphics device.

- width, height:

  PNG dimensions in pixels when `path` is provided.

- condition_id:

  Optional single condition identifier for `plot_zip()`. Defaults to the
  first condition with finite confidence intervals.

- summary:

  Metric summary data frame (`study$summary`).

- metric:

  Name of the metric column to display in `plot_metric_forest()`.

## Value

`path`, invisibly (`NULL` when drawn on the current graphics device).

## References

Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
studies to evaluate statistical methods. *Statistics in Medicine*,
38(11), 2074-2102.
[doi:10.1002/sim.8086](https://doi.org/10.1002/sim.8086)

## See also

[`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md),
[`plot_metric_heatmap()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md),
[`plot_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 150), reps = 30, betas = c(0.3, 0))
study <- run_simulation_study(spec)
plot_estimates_boxplot(study$raw_results, term = "x1")

plot_zip(study$raw_results, term = "x1", condition_id = 1)

plot_metric_forest(study$summary, metric = "bias", term = "x1")
```
