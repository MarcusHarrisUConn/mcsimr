# Print, summarize, and plot simulation objects

Compact console summaries for the objects returned by
[`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md),
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md),
[`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md),
and
[`plan_replications()`](https://marcusharrisphd.com/mcsimr/reference/plan_replications.md),
plus [`summary()`](https://rdrr.io/r/base/summary.html) and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods for
study bundles. The underlying objects are ordinary lists, so individual
elements remain available with `$`.

## Usage

``` r
# S3 method for class 'mcsimr_spec'
print(x, ...)

# S3 method for class 'mcsimr_study'
print(x, ...)

# S3 method for class 'mcsimr_study'
summary(object, metrics = NULL, ...)

# S3 method for class 'mcsimr_study'
plot(
  x,
  metric = NULL,
  type = c("line", "heatmap", "boxplot", "zip", "forest", "diagnostics"),
  ...
)

# S3 method for class 'mcsimr_replication_plan'
print(x, ...)
```

## Arguments

- x, object:

  A simulation specification, simulation study bundle, or replication
  plan.

- ...:

  Additional arguments passed to the underlying plot function (unused by
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html)).

- metrics:

  Optional character vector of performance metrics to compute in
  [`summary()`](https://rdrr.io/r/base/summary.html). When `NULL`,
  returns the summary already stored in `object$summary`.

- metric:

  Metric column to draw in
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) when `type`
  is `"line"` or `"heatmap"`. Defaults to the first available metric in
  `x$summary`.

- type:

  Plot type for
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html): `"line"`
  (calls
  [`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)),
  `"heatmap"` (calls
  [`plot_metric_heatmap()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)),
  `"boxplot"` (calls
  [`plot_estimates_boxplot()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)),
  `"zip"` (calls
  [`plot_zip()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)),
  `"forest"` (calls
  [`plot_metric_forest()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)),
  or `"diagnostics"` (calls
  [`plot_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)).

## Value

[`print()`](https://rdrr.io/r/base/print.html) returns `x` invisibly.
[`summary()`](https://rdrr.io/r/base/summary.html) returns a metric
summary data frame.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) returns the
plotted file path (or `NULL`) invisibly.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 5, betas = c(0.2, 0))
spec
#> <mcsimr OLS simulation specification>
#>   Study:                 OLS Monte Carlo Simulation
#>   Sample sizes:          50, 100
#>   Fitted formula:        y ~ x1 + x2
#>   True coefficients:     0.2, 0
#>   Predictor correlations: 0
#>   Residual SDs:          1
#>   Conditions:            2
#>   Replications:          5 per condition
#>   Total model fits:      10
#>   Seed:                  20260608
#>   Readiness mode:        teaching

study <- run_simulation_study(spec)
study
#> <mcsimr simulation study>
#>   Study:                 OLS Monte Carlo Simulation
#>   Model:                 OLS
#>   Conditions run:        2
#>   Replications:          5 per condition
#>   Raw result rows:       30
#>   Summary rows:          4
#>   Readiness decision:    Use as a pilot or document
#>   Components: spec, equations_latex, raw_results, summary, apa_tables, run_manifest, failure_summary, runtime_estimate, diagnostics, missingness_diagnostics, truth_map, reporting_checklist, readiness, readiness_decision, reproducibility, publication_recommendations, publication_summary, methods_text, metric_catalog, created_at
summary(study)
#>   condition_id   n predictor_correlation error_sd term true_value reps
#> 1            1  50                     0        1   x1        0.2    5
#> 3            1  50                     0        1   x2        0.0    5
#> 2            2 100                     0        1   x1        0.2    5
#> 4            2 100                     0        1   x2        0.0    5
#>   mean_estimate        bias relative_bias        mse       rmse coverage
#> 1    0.24373946  0.04373946     0.2186973 0.02117862 0.14552876        1
#> 3   -0.02976194 -0.02976194            NA 0.01903136 0.13795420        1
#> 2    0.24556372  0.04556372     0.2278186 0.00560199 0.07484644        1
#> 4   -0.02933974 -0.02933974            NA 0.01303480 0.11417005        1
#>   rejection_rate power type_i_error mcse_rejection convergence_rate
#> 1            0.4   0.4           NA       0.219089                1
#> 3            0.0    NA            0       0.000000                1
#> 2            1.0   1.0           NA       0.000000                1
#> 4            0.0    NA            0       0.000000                1
#>   mean_runtime_sec
#> 1            2e-04
#> 3            2e-04
#> 2            2e-04
#> 4            2e-04
plot(study, metric = "rmse")


plan_replications(target_mcse = 0.01, metric = "coverage")
#> <mcsimr replication plan>
#>   Target metric:         coverage
#>   Target MCSE:           0.01
#>   Expected proportion:   0.95
#>   Convergence rate:      1
#>   Required converged:    475
#>   Recommended reps:      475 per condition
#> 
#> To estimate confidence interval coverage (expected = 0.95) with a Monte Carlo standard error of at most 0.01 (Morris, White, & Crowther, 2019), at least 475 converged replications per condition are needed.
```
