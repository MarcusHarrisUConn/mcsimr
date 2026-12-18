# Specify a custom Monte Carlo simulation study

Creates a general specification for simulating and evaluating any
statistical model in R, including multilevel models, reliability
estimators (alpha and omega), location-scale models, ordinal/categorical
regression, or estimators from external packages. You supply the
condition grid, a data-generating function, and an analysis function;
`mcsimr` handles deterministic worker-invariant seeding, parallel
clusters, atomic checkpointing, run manifests, sharding, Morris, White,
and Crowther (2019) performance summaries, APA tables, plots,
diagnostics, and Quarto export.

## Usage

``` r
custom_sim_spec(
  conditions,
  generate,
  analyze,
  truth = NULL,
  reps = 1000L,
  alpha = 0.05,
  seed = 20260608L,
  packages = character(),
  metrics = default_metrics("custom"),
  model_label = "custom statistical model",
  study_name = "Custom Monte Carlo Simulation",
  research_question = "How does estimator performance vary across simulation conditions?",
  design_rationale = default_design_rationale("custom"),
  metric_rationale = default_metric_rationale("custom"),
  interpretation_plan = default_interpretation_plan("custom"),
  readiness_mode = c("teaching", "publication")
)
```

## Arguments

- conditions:

  Either a named list of factor vectors (which are fully crossed via
  [`expand.grid()`](https://rdrr.io/r/base/expand.grid.html)) or a data
  frame with one row per condition. Reserved column names
  (`condition_id`, `rep_id`, `term`, `estimate`, `std_error`,
  `statistic`, `p_value`, `conf_low`, `conf_high`, `true_value`,
  `alpha`, `converged`, `error`) must not be used as condition factors.

- generate:

  A function `function(condition)` that generates one simulated data set
  given a one-row data frame `condition` from the condition grid.

- analyze:

  Either a single `function(data, condition)` fitting one analysis
  model, or a named list of `function(data, condition)` functions
  comparing multiple competing models/methods on the exact same
  simulated data sets (adding a `method` condition column with paired
  data-generation seeds). Each function must return either:

  - A named numeric vector of parameter estimates (for example
    `c(alpha = 0.81, omega = 0.84)`).

  - A data frame with one row per estimand containing at least `term`
    and `estimate`, and optionally `std_error`, `statistic`, `p_value`,
    `conf_low`, `conf_high`, `true_value`, and `converged`. When
    `std_error` is provided without `conf_low`/`conf_high` or `p_value`,
    normal-theory Wald intervals at level `1 - alpha` and two-sided Wald
    p-values are computed automatically.

- truth:

  Optional population truth values: `NULL` (if `analyze()` returns a
  `true_value` column or no truth-based metrics are needed), a named
  numeric vector matching `term`, or a function `function(condition)`
  returning a named numeric vector.

- reps:

  Number of replications per condition.

- alpha:

  Nominal significance level used for rejection rates and for
  `1 - alpha` confidence intervals.

- seed:

  Base random seed. Every replication derives its own seed from this
  value, the condition identifier, and the replication identifier, so
  results do not depend on the number of workers or on which conditions
  are run together.

- packages:

  Optional character vector of package names required by `generate()` or
  `analyze()`. Parallel workers attach these packages before running
  replications.

- metrics:

  Performance metrics to keep in summaries and tables. See
  [`metric_catalog()`](https://marcusharrisphd.com/mcsimr/reference/metric_catalog.md)
  for the available names.

- model_label:

  Short human-readable label for the model family used in summaries and
  draft methods text (for example `"multilevel model"` or
  `"location-scale regression"`).

- study_name:

  Human-readable study name used in reports.

- research_question:

  The motivating question, used in reports and in the reporting
  checklist.

- design_rationale:

  Why these conditions and factor levels were chosen.

- metric_rationale:

  Why these performance metrics were chosen.

- interpretation_plan:

  How the results will be interpreted, written before the results are
  inspected.

- readiness_mode:

  Standard applied by
  [`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md):
  `"teaching"` for pilots and classroom use, or `"publication"` for the
  stricter manuscript-oriented review.

## Value

A list of class `c("mcsimr_custom_spec", "mcsimr_spec", "list")` holding
the validated specification. Pass it to
[`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md),
[`run_custom_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md),
[`validate_simulation_design()`](https://marcusharrisphd.com/mcsimr/reference/validate_simulation_design.md),
or
[`export_quarto_project()`](https://marcusharrisphd.com/mcsimr/reference/export_quarto_project.md).

## References

Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
studies to evaluate statistical methods. *Statistics in Medicine*,
38(11), 2074-2102.
[doi:10.1002/sim.8086](https://doi.org/10.1002/sim.8086)

## See also

[`custom_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md),
[`run_custom_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md),
[`summarize_custom_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md),
[`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md),
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)

## Examples

``` r
spec <- custom_sim_spec(
  conditions = list(n = c(30, 80), mu = c(0, 0.5)),
  generate = function(condition) stats::rnorm(condition$n, mean = condition$mu),
  analyze = function(data, condition) {
    fit <- stats::t.test(data, conf.level = 1 - 0.05)
    data.frame(
      term = "mean",
      estimate = unname(fit$estimate),
      std_error = stats::sd(data) / sqrt(length(data)),
      p_value = fit$p.value,
      conf_low = fit$conf.int[1],
      conf_high = fit$conf.int[2]
    )
  },
  truth = function(condition) c(mean = condition$mu),
  reps = 20,
  model_label = "one-sample t-test"
)
study <- run_simulation_study(spec)
summary(study)
#>   condition_id  n  mu term true_value reps mean_estimate         bias
#> 1            1 30 0.0 mean        0.0   20    0.04380263  0.043802628
#> 2            2 80 0.0 mean        0.0   20   -0.02474214 -0.024742137
#> 3            3 30 0.5 mean        0.5   20    0.51174460  0.011744604
#> 4            4 80 0.5 mean        0.5   20    0.50608142  0.006081425
#>   relative_bias        mse      rmse coverage rejection_rate power type_i_error
#> 1            NA 0.03709543 0.1926017     0.90            0.1    NA          0.1
#> 2            NA 0.01030603 0.1015186     1.00            0.0    NA          0.0
#> 3    0.02348921 0.02994414 0.1730438     0.95            0.8   0.8           NA
#> 4    0.01216285 0.01471770 0.1213165     0.90            1.0   1.0           NA
#>   mcse_rejection convergence_rate mean_runtime_sec
#> 1     0.06708204                1            3e-04
#> 2     0.00000000                1            1e-04
#> 3     0.08944272                1            2e-04
#> 4     0.00000000                1            1e-04
```
