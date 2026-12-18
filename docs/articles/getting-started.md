# Getting Started with mcsimr

`mcsimr` organizes a Monte Carlo simulation study around one explicit
specification object. The specification records the design, the run uses
it, and every table, figure, and report is generated from it. This
vignette walks through a small study from start to finish.

``` r

library(mcsimr)
```

## Specify the design

You can start from a built-in template with
[`ols_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/ols_model_presets.md)
(for example `"power_and_type_i"` or `"omitted_variable_bias"`) or build
a custom specification directly with
[`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md).

``` r

ols_model_presets()[c("name", "title")]
#>                     name                                title
#> 1       power_and_type_i      Power and Type I error across N
#> 2 collinearity_precision Collinearity and estimator precision
#> 3  omitted_variable_bias                Omitted-variable bias
#> 4     small_sample_noise      Residual noise in small samples
```

Suppose we want to know how well ordinary least squares recovers two
regression coefficients, one of them truly zero, as the sample size and
the correlation between the predictors change.
[`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
crosses every factor that is given more than one value.

``` r

spec <- ols_sim_spec(
  n = c(50, 100, 200),
  reps = 200,
  betas = c(0.30, 0.00),
  predictor_correlation = c(0.00, 0.50),
  research_question = "How do power and Type I error change with N and collinearity?",
  seed = 20260608
)
spec
#> <mcsimr OLS simulation specification>
#>   Study:                 OLS Monte Carlo Simulation
#>   Sample sizes:          50, 100, 200
#>   Fitted formula:        y ~ x1 + x2
#>   True coefficients:     0.3, 0
#>   Predictor correlations: 0, 0.5
#>   Residual SDs:          1
#>   Conditions:            6
#>   Replications:          200 per condition
#>   Total model fits:      1200
#>   Seed:                  20260608
#>   Readiness mode:        teaching
```

This vignette uses 200 replications so that it builds quickly. A real
study needs more, and the readiness review says so.

``` r

simulation_readiness(spec)[c("level", "check", "message")]
#>   level        check
#> 1    ok replications
#> 2    ok     run size
#> 3    ok    rationale
#>                                                                                       message
#> 1                                                             200 replications per condition.
#> 2                                                              1200 model fits are scheduled.
#> 3 Research question, design rationale, metric rationale, and interpretation plan are present.
```

## Run the study

[`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md)
runs every replication, summarizes the results, and returns a bundle
with everything needed to report the study.

``` r

study <- run_simulation_study(spec)
study
#> <mcsimr simulation study>
#>   Study:                 OLS Monte Carlo Simulation
#>   Model:                 OLS
#>   Conditions run:        6
#>   Replications:          200 per condition
#>   Raw result rows:       3600
#>   Summary rows:          12
#>   Readiness decision:    Use as a pilot or document
#>   Components: spec, equations_latex, raw_results, summary, apa_tables, run_manifest, failure_summary, runtime_estimate, diagnostics, missingness_diagnostics, truth_map, reporting_checklist, readiness, readiness_decision, reproducibility, publication_recommendations, publication_summary, methods_text, metric_catalog, created_at
```

The summary has one row per condition and parameter. You can access it
directly or through `summary(study)`.

``` r

summary(study)[c("n", "predictor_correlation", "term", "bias", "coverage", "power", "type_i_error")]
#>      n predictor_correlation term          bias coverage power type_i_error
#> 1   50                   0.0   x1  0.0034043685    0.955 0.555           NA
#> 7   50                   0.0   x2  0.0032412134    0.925    NA        0.075
#> 2  100                   0.0   x1 -0.0036519230    0.940 0.820           NA
#> 8  100                   0.0   x2 -0.0005271832    0.930    NA        0.070
#> 3  200                   0.0   x1 -0.0006959099    0.965 0.970           NA
#> 9  200                   0.0   x2  0.0041313476    0.950    NA        0.050
#> 4   50                   0.5   x1  0.0016893950    0.950 0.440           NA
#> 10  50                   0.5   x2  0.0024991986    0.970    NA        0.030
#> 5  100                   0.5   x1  0.0024643348    0.950 0.715           NA
#> 11 100                   0.5   x2  0.0021108729    0.965    NA        0.035
#> 6  200                   0.5   x1 -0.0038965048    0.950 0.935           NA
#> 12 200                   0.5   x2  0.0020365008    0.935    NA        0.065
```

Every metric in
[`metric_catalog()`](https://marcusharrisphd.com/mcsimr/reference/metric_catalog.md)
can be requested, including Monte Carlo standard errors that show how
much of a difference between conditions could be simulation noise.

``` r

summary(
  study,
  metrics = c("bias", "mcse_bias", "coverage", "mcse_coverage")
)[1:4, ]
#>   condition_id   n predictor_correlation error_sd term true_value reps
#> 1            1  50                     0        1   x1        0.3  200
#> 7            1  50                     0        1   x2        0.0  200
#> 2            2 100                     0        1   x1        0.3  200
#> 8            2 100                     0        1   x2        0.0  200
#>            bias   mcse_bias coverage mcse_coverage
#> 1  0.0034043685 0.010363487    0.955    0.01465862
#> 7  0.0032412134 0.010880081    0.925    0.01862458
#> 2 -0.0036519230 0.007312222    0.940    0.01679286
#> 8 -0.0005271832 0.007569693    0.930    0.01804162
```

## Plan replications for a final study

Use
[`plan_replications()`](https://marcusharrisphd.com/mcsimr/reference/plan_replications.md)
to justify how many replications a final dissertation or manuscript
study needs to achieve a target Monte Carlo standard error (Morris,
White, & Crowther, 2019). It works both analytically and from a fast
pilot study:

``` r

plan_replications(target_mcse = 0.005, metric = "coverage")
#> <mcsimr replication plan>
#>   Target metric:         coverage
#>   Target MCSE:           0.005
#>   Expected proportion:   0.95
#>   Convergence rate:      1
#>   Required converged:    1900
#>   Recommended reps:      1900 per condition
#> 
#> To estimate confidence interval coverage (expected = 0.95) with a Monte Carlo standard error of at most 0.005 (Morris, White, & Crowther, 2019), at least 1900 converged replications per condition are needed.
plan_replications(target_mcse = 0.01, metric = "bias", pilot = study)
#> <mcsimr replication plan>
#>   Target metric:         bias
#>   Target MCSE:           0.01
#>   Max empirical SE:      0.1663
#>   Convergence rate:      1
#>   Required converged:    277
#>   Recommended reps:      277 per condition
#> 
#> To keep the Monte Carlo standard error of bias at or below 0.01 given a maximum empirical standard error of 0.1663 (Morris, White, & Crowther, 2019), at least 277 converged replications per condition are needed.
```

## Look at the results

`plot(study)` delegates to
[`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md),
[`plot_metric_heatmap()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md),
or
[`plot_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md).
When additional design factors vary alongside sample size,
[`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)
draws separate labeled curves for each condition series.

``` r

plot(study, metric = "power", term = "x1")
```

![](getting-started_files/figure-html/plot-1.png)

Automated diagnostics screen the run for common problems.

``` r

study$diagnostics[c("severity", "check", "value")]
#>   severity                      check value
#> 1       ok        failed replications     0
#> 2       ok        minimum convergence     1
#> 3       ok         coverage deviation 0.025
#> 4   review Monte Carlo standard error 0.035
#> 5       ok               replications   200
```

## Report the study

The bundle already holds a formatted table, a draft methods paragraph,
and the metadata needed to reproduce the run.

``` r

apa <- apa_metric_table(study$summary, metrics = c("bias", "rmse", "coverage"))
head(apa$table, 4)
#>   Condition   N Predictor r Residual SD Parameter Population Replications
#> 1         1  50       0.000       1.000        x1      0.300          200
#> 7         1  50       0.000       1.000        x2      0.000          200
#> 2         2 100       0.000       1.000        x1      0.300          200
#> 8         2 100       0.000       1.000        x2      0.000          200
#>     Bias  RMSE Coverage
#> 1  0.003 0.146    0.955
#> 7  0.003 0.154    0.925
#> 2 -0.004 0.103    0.940
#> 8 -0.001 0.107    0.930

cat(study$methods_text)
#> A Monte Carlo simulation study was specified for ordinary least squares regression. The design crossed sample size values (50, 100, 200), predictor correlations (0, 0.5), and residual standard deviations (1). The design contained 6 condition(s), with 200 replications per condition. The base random seed was 20260608.

study$reproducibility$spec_checksum
#> [1] "8156dde2563375f21de33b86b77b3d5e"
```

## Reproducibility

Each replication is seeded from the base seed, its condition, and its
replication number. The same specification therefore gives the same
results with one worker or many, and a single replication can be rerun
on its own.

``` r

again <- run_ols_simulation(spec, condition_ids = 3)
original <- study$raw_results[study$raw_results$condition_id == 3, ]
all.equal(again$estimate, original$estimate)
#> [1] TRUE
```

The functions also leave the random number generator of your session
untouched.

## Longer runs

For a full-size study, add parallel workers and a checkpoint directory.
An interrupted run picks up where it stopped when the same call is
repeated.

``` r

study <- run_simulation_study(
  spec,
  workers = available_cores(),
  checkpoint_dir = "results/checkpoints",
  output_dir = "results"
)

read_run_manifest("results/checkpoints")
```

`output_dir` writes the raw results, summaries, tables, figures, and
text to disk.
[`simulation_code()`](https://marcusharrisphd.com/mcsimr/reference/simulation_code.md)
turns any specification into a standalone R script, and
[`export_quarto_project()`](https://marcusharrisphd.com/mcsimr/reference/export_quarto_project.md)
creates a self-contained project that reruns the study and renders a
report.

``` r

cat(simulation_code(spec, workers = 4))
export_quarto_project(spec, path = "mcsimr-report", workers = 4)
```

## The Shiny workbench

The same workflow (including quick-start SEM and OLS templates, a
20-replication quick pilot button, the Morris, White, and Crowther
(2019) replication planner, APA Word/HTML downloads, and one-click R
script and Quarto exports) is available without writing code:

``` r

use_mcsimr_app()
```

Structural equation model simulations follow the same steps with
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
(see
[`vignette("sem-conditions")`](https://marcusharrisphd.com/mcsimr/articles/sem-conditions.md)).
For ordinal/categorical SEM, reliability (alpha vs. omega), multilevel
Rights and Sterba (2019) \\R^2\\, location-scale models, and arbitrary
custom R models, see
[`vignette("custom-models")`](https://marcusharrisphd.com/mcsimr/articles/custom-models.md).
