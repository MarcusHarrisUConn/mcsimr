# Specify a structural equation model simulation study

Creates the specification for a Monte Carlo study in which data are
generated from a population model with
[`lavaan::simulateData()`](https://rdrr.io/pkg/lavaan/man/simulateData.html)
and analyzed with
[`lavaan::sem()`](https://rdrr.io/pkg/lavaan/man/sem.html). Sample
sizes, estimators, missing-data rates, missing-data mechanisms,
skewness, kurtosis, and any varied population parameters are fully
crossed to form the condition grid.

## Usage

``` r
sem_sim_spec(
  population_model,
  fitted_model = population_model,
  n = c(100, 250, 500),
  reps = 1000,
  estimator = "ML",
  parameter_conditions = NULL,
  missing_rate = 0,
  missing_mechanism = "mcar",
  missing_targets = NULL,
  missing_driver = NULL,
  missing_slope = 1,
  misspecification = "none",
  group_variable = NULL,
  group_labels = NULL,
  group_proportions = NULL,
  skewness = 0,
  kurtosis = 0,
  missing = "listwise",
  ordered = NULL,
  ordered_categories = NULL,
  ordered_thresholds = NULL,
  std_lv = TRUE,
  alpha = 0.05,
  seed = 20260608,
  metrics = default_metrics("sem"),
  study_name = "lavaan Monte Carlo Simulation",
  research_question = "How does SEM parameter recovery vary across sample sizes?",
  design_rationale = default_design_rationale("sem"),
  metric_rationale = default_metric_rationale("sem"),
  interpretation_plan = default_interpretation_plan("sem"),
  readiness_mode = c("teaching", "publication")
)
```

## Arguments

- population_model:

  lavaan model syntax, as a single string, with numeric population
  values. Used to generate the data.

- fitted_model:

  Either a single lavaan model syntax string fitted to each simulated
  data set, or a named character vector of two or more competing lavaan
  models (for example `c(correct = "...", misspecified = "...")`). When
  multiple named models are provided, `fitted_model` becomes a
  manipulated condition factor and all competing models are fitted to
  the exact same simulated data sets.

- n:

  Sample size condition or conditions. Each value must exceed 1.

- reps:

  Number of replications per condition.

- estimator:

  lavaan estimator condition or conditions, such as `"ML"` or `"MLR"`.

- parameter_conditions:

  Optional population parameters to vary across conditions, created by
  [`sem_parameter_conditions()`](https://marcusharrisphd.com/mcsimr/reference/sem_parameter_conditions.md).

- missing_rate:

  Proportion of target cells set to missing. Supply several values to
  cross them as conditions.

- missing_mechanism:

  Missing-data mechanism condition or conditions: `"none"`, `"mcar"`,
  `"mar"`, or `"mnar"`.

- missing_targets:

  Observed variables that receive missing values. When `NULL`, all
  generated indicator variables are targets (excluding any
  `group_variable`, and excluding the driver variable for `"mar"`).

- missing_driver:

  Observed variable that drives `"mar"` missingness. When `NULL`, the
  first generated variable that is not a target is used.

- missing_slope:

  Logistic slope controlling how strongly the driver (`"mar"`) or the
  target itself (`"mnar"`) affects missingness.

- misspecification:

  Fitted-model misspecification preset applied to `fitted_model`. See
  [`sem_misspecification_presets()`](https://marcusharrisphd.com/mcsimr/reference/sem_misspecification_presets.md).

- group_variable:

  Optional name of a grouping variable. When set, the population model
  is simulated separately in each group and a multiple-group model is
  fitted.

- group_labels:

  Group labels for a multiple-group design. Defaults to two groups when
  `group_variable` is set.

- group_proportions:

  Positive group proportions, normalized to sum to one. Defaults to
  equal group sizes.

- skewness, kurtosis:

  Observed-variable skewness and excess kurtosis condition or
  conditions, passed to
  [`lavaan::simulateData()`](https://rdrr.io/pkg/lavaan/man/simulateData.html).

- missing:

  lavaan missing-data handling, such as `"listwise"` or `"fiml"`.

- ordered:

  Optional ordinal/categorical indicator setting passed to
  [`lavaan::sem()`](https://rdrr.io/pkg/lavaan/man/sem.html). Supply
  `NULL` (or `FALSE`) for continuous indicators, `TRUE` to treat all
  observed indicators as ordered categorical, or a character vector of
  indicator names. When the population model does not include explicit
  lavaan threshold syntax (`|`), simulated continuous indicators are
  discretized into ordered categories using `ordered_thresholds` or
  equal-probability normal quantiles for `ordered_categories`. Use a
  categorical estimator such as `"WLSMV"` or `"DWLS"`.

- ordered_categories:

  Optional integer (\>= 2) number of ordered categories used when
  `ordered` is set and `ordered_thresholds` is `NULL` (defaults to `5L`
  when `ordered` is active).

- ordered_thresholds:

  Optional strictly increasing numeric vector of population thresholds
  used to categorize ordered indicators (for example
  `c(-1.5, -0.5, 0.5, 1.5)` for symmetric 5-category items).

- std_lv:

  Whether latent variables are identified by fixing their variances to
  one (`std.lv = TRUE` in lavaan).

- alpha:

  Nominal significance level used for rejection rates and for
  `1 - alpha` confidence intervals.

- seed:

  Base random seed. Every replication derives its own seed from this
  value, the condition identifier, and the replication identifier, so
  results do not depend on the number of workers or on which conditions
  are run together.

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

A list of class `c("mcsimr_sem_spec", "mcsimr_spec")` holding the
validated design. Its elements mirror the arguments, plus `type`
(`"sem"`), `equations_latex`, and `created_at`. The stored
`fitted_model` already has the misspecification preset applied.

## Details

Population values are read from the numeric constants in
`population_model` (for example `0.7*y1`). Only parameters with an
explicit population value are scored for bias, coverage, and rejection
rates; use
[`sem_truth_map()`](https://marcusharrisphd.com/mcsimr/reference/sem_truth_map.md)
to see which fitted parameters have a known truth.

Missing values are imposed after data generation. With `"mcar"` every
target cell is deleted with probability `missing_rate`. With `"mar"` the
deletion probability follows a logistic function of the standardized
`missing_driver`, and with `"mnar"` of the standardized target variable
itself. In both cases the logistic intercept is calibrated so the
expected proportion missing equals `missing_rate`.

## References

Rosseel, Y. (2012). lavaan: An R package for structural equation
modeling. *Journal of Statistical Software*, 48(2), 1-36.
[doi:10.18637/jss.v048.i02](https://doi.org/10.18637/jss.v048.i02)

## See also

[`sem_model_preset()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_presets.md)
for ready-made models,
[`validate_simulation_design()`](https://marcusharrisphd.com/mcsimr/reference/validate_simulation_design.md)
to review a design before running it.

## Examples

``` r
preset <- sem_model_preset("one_factor_cfa")
spec <- sem_sim_spec(
  population_model = preset$population_model,
  fitted_model = preset$fitted_model,
  n = c(100, 200),
  reps = 10,
  missing_rate = c(0, 0.1),
  missing = "fiml"
)
spec
#> <mcsimr SEM simulation specification>
#>   Study:                 lavaan Monte Carlo Simulation
#>   Sample sizes:          100, 200
#>   Estimators:            ML
#>   Missing rates:         0, 0.1
#>   Missing mechanisms:    mcar
#>   Conditions:            4
#>   Replications:          10 per condition
#>   Total model fits:      40
#>   Seed:                  20260608
#>   Readiness mode:        teaching
```
