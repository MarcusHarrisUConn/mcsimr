# Specify an ordinary least squares simulation study

Creates the specification for a Monte Carlo study of linear regression.
Predictors `x1`, `x2`, ... are drawn from a multivariate normal
distribution with unit variances and a common correlation, and the
outcome `y` is generated from `intercept`, `betas`, and normal errors.
Sample sizes, predictor correlations, and residual standard deviations
are fully crossed to form the condition grid.

## Usage

``` r
ols_sim_spec(
  n = c(100, 250, 500),
  reps = 1000,
  betas = c(0.2, 0.3, 0),
  intercept = 0,
  predictor_correlation = 0,
  error_sd = 1,
  alpha = 0.05,
  seed = 20260608,
  fitted_formula = NULL,
  metrics = default_metrics("ols"),
  study_name = "OLS Monte Carlo Simulation",
  research_question = "How does OLS coefficient recovery vary across sample sizes?",
  design_rationale = default_design_rationale("ols"),
  metric_rationale = default_metric_rationale("ols"),
  interpretation_plan = default_interpretation_plan("ols"),
  readiness_mode = c("teaching", "publication")
)
```

## Arguments

- n:

  Sample size condition or conditions. Each value must exceed 1.

- reps:

  Number of replications per condition.

- betas:

  True regression coefficients, one per predictor. Predictors are named
  `x1`, `x2`, and so on, in the order given.

- intercept:

  Population intercept.

- predictor_correlation:

  Common correlation among the predictors. Supply several values to
  cross them as conditions.

- error_sd:

  Residual standard deviation. Supply several values to cross them as
  conditions.

- alpha:

  Nominal significance level used for rejection rates and for
  `1 - alpha` confidence intervals.

- seed:

  Base random seed. Every replication derives its own seed from this
  value, the condition identifier, and the replication identifier, so
  results do not depend on the number of workers or on which conditions
  are run together.

- fitted_formula:

  Formula, as a string, for the model fitted to each generated data set.
  Defaults to regressing `y` on every predictor. Supply a different
  formula to study a misspecified analysis model.

- metrics:

  Performance metrics to keep in summaries and tables. See
  [`metric_catalog()`](https://marcusharrisphd.com/mcsimr/reference/metric_catalog.md)
  for the available names.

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

A list of class `c("mcsimr_ols_spec", "mcsimr_spec")` holding the
validated design. Its elements mirror the arguments, plus `type`
(`"ols"`) and `created_at`. Pass it to
[`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md)
or
[`run_ols_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md).

## See also

[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
for structural equation models,
[`validate_simulation_design()`](https://marcusharrisphd.com/mcsimr/reference/validate_simulation_design.md)
to review a design before running it.

## Examples

``` r
spec <- ols_sim_spec(
  n = c(50, 100),
  reps = 20,
  betas = c(0.2, 0.3, 0),
  predictor_correlation = c(0, 0.3)
)
spec
#> <mcsimr OLS simulation specification>
#>   Study:                 OLS Monte Carlo Simulation
#>   Sample sizes:          50, 100
#>   Fitted formula:        y ~ x1 + x2 + x3
#>   True coefficients:     0.2, 0.3, 0
#>   Predictor correlations: 0, 0.3
#>   Residual SDs:          1
#>   Conditions:            4
#>   Replications:          20 per condition
#>   Total model fits:      80
#>   Seed:                  20260608
#>   Readiness mode:        teaching
```
