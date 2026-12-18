# SEM Parameter Conditions

For `lavaan` simulations, `mcsimr` lets users vary population parameters
across conditions. This is useful when a Monte Carlo study asks how
performance changes as loadings, factor variances, structural paths,
residual variances, or residual covariances change.

## Define parameters to vary

Use
[`sem_parameter_conditions()`](https://marcusharrisphd.com/mcsimr/reference/sem_parameter_conditions.md)
with lavaan’s usual parameter language:

``` r

pc <- sem_parameter_conditions(
  lhs = c("f", "f", "y1"),
  op = c("=~", "=~", "~~"),
  rhs = c("y2", "y3", "y1"),
  values = list(
    c(0.60, 0.80),
    c(0.70, 0.90),
    c(0.40, 0.60)
  )
)
pc
#>   lhs op rhs    label   group   values
#> 1   f =~  y2  f =~ y2 param_1 0.6, 0.8
#> 2   f =~  y3  f =~ y3 param_2 0.7, 0.9
#> 3  y1 ~~  y1 y1 ~~ y1 param_3 0.4, 0.6
```

The function crosses the supplied values, so the example above creates a
full condition grid across the two loadings and the residual variance.

Take care with parameters that the fitted model fixes for
identification. With `std_lv = TRUE` every latent variance is fixed to
one, so a population model with a different latent variance puts the
loadings on a different scale and the summary would report that scaling
difference as bias.
[`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md)
warns when the population values and the identification constraint
disagree, and fixed parameters are never scored.

## Add missingness and nonnormality factors

[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
can also cross lavaan parameter conditions with missing-data rates,
missing-data mechanisms, and nonnormality settings. Missing values are
imposed after data generation, so use an appropriate lavaan missing-data
option such as FIML when the design includes missingness.

Supported missing-data mechanisms are:

- `none`: do not impose missing values even when crossing placeholder
  conditions;
- `mcar`: missing completely at random for the target variables;
- `mar`: missingness in target variables depends on a separate observed
  driver;
- `mnar`: missingness in each target variable depends on that variable’s
  own value.

The preset catalog is a quick way to start from common SEM templates:

``` r

sem_model_presets()[c("name", "title")]
#>                             name
#> 1                 one_factor_cfa
#> 2                    ordinal_cfa
#> 3                 two_factor_cfa
#> 4          structural_regression
#> 5               latent_mediation
#> 6                  latent_growth
#> 7 longitudinal_growth_comparison
#> 8     bollen_political_democracy
#>                                                                        title
#> 1                                                             One-factor CFA
#> 2                                             Ordinal CFA (5-category WLSMV)
#> 3                                                             Two-factor CFA
#> 4                                               Latent structural regression
#> 5                                                           Latent mediation
#> 6                                                        Latent growth model
#> 7 Longitudinal growth comparison (Linear vs. Quadratic vs. Spline vs. Basis)
#> 8                                                 Bollen political democracy
preset <- sem_model_preset("latent_mediation")
cat(preset$population_model)
#> x =~ 0.80*x1 + 0.75*x2 + 0.70*x3
#> m =~ 0.75*m1 + 0.80*m2 + 0.70*m3
#> y =~ 0.70*y1 + 0.80*y2 + 0.75*y3
#> m ~ 0.40*x
#> y ~ 0.35*m + 0.20*x
#> x ~~ 1*x
#> m ~~ 1*m
#> y ~~ 1*y
#> x1 ~~ 0.36*x1
#> x2 ~~ 0.4375*x2
#> x3 ~~ 0.51*x3
#> m1 ~~ 0.4375*m1
#> m2 ~~ 0.36*m2
#> m3 ~~ 0.51*m3
#> y1 ~~ 0.51*y1
#> y2 ~~ 0.36*y2
#> y3 ~~ 0.4375*y3
```

## Build the simulation specification

``` r

spec <- sem_sim_spec(
  population_model = preset$population_model,
  fitted_model = preset$fitted_model,
  std_lv = preset$std_lv,
  n = c(100, 250, 500),
  reps = 1000,
  parameter_conditions = preset$parameter_conditions,
  missing = "fiml",
  missing_rate = c(0, 0.10, 0.20),
  missing_mechanism = c("mcar", "mar", "mnar"),
  missing_targets = c("m1", "m2", "m3", "y1", "y2", "y3"),
  missing_driver = "x1",
  missing_slope = 1,
  skewness = c(0, 1),
  kurtosis = c(0, 2),
  seed = 20260608
)

spec
#> <mcsimr SEM simulation specification>
#>   Study:                 lavaan Monte Carlo Simulation
#>   Sample sizes:          100, 250, 500
#>   Estimators:            ML
#>   Missing rates:         0, 0.1, 0.2
#>   Missing mechanisms:    mcar, mar, mnar
#>   Conditions:            1296
#>   Replications:          1000 per condition
#>   Total model fits:      1296000
#>   Seed:                  20260608
#>   Readiness mode:        teaching
head(sem_condition_grid(spec)[1:8])
#>   condition_id   n estimator missing_rate missing_mechanism skewness kurtosis
#> 1            1 100        ML            0              mcar        0        0
#> 2            2 100        ML            0              mcar        0        0
#> 3            3 100        ML            0              mcar        0        0
#> 4            4 100        ML            0              mcar        0        0
#> 5            5 100        ML            0              mcar        0        0
#> 6            6 100        ML            0              mcar        0        0
#>                    parameter_conditions
#> 1  m ~ x = 0.25; y ~ m = 0.2; y ~ x = 0
#> 2   m ~ x = 0.4; y ~ m = 0.2; y ~ x = 0
#> 3 m ~ x = 0.25; y ~ m = 0.35; y ~ x = 0
#> 4  m ~ x = 0.4; y ~ m = 0.35; y ~ x = 0
#> 5  m ~ x = 0.25; y ~ m = 0.5; y ~ x = 0
#> 6   m ~ x = 0.4; y ~ m = 0.5; y ~ x = 0
sem_design_summary(spec)
#>                      factor  levels                              values
#> 1              Sample sizes       3                       100, 250, 500
#> 2                Estimators       1                                  ML
#> 3             Missing rates       3                         0, 0.1, 0.2
#> 4        Missing mechanisms       3                     mcar, mar, mnar
#> 5           Skewness values       2                                0, 1
#> 6           Kurtosis values       2                                0, 2
#> 7  Varied lavaan parameters       3                 m ~ x; y ~ m; y ~ x
#> 8    Parameter combinations      12 0.25, 0.4 x 0.2, 0.35, 0.5 x 0, 0.2
#> 9          Total conditions    1296                                1296
#> 10         Total model fits 1296000                             1296000
sem_design_warnings(spec)
#>     level
#> 1 warning
#> 2 warning
#>                                                                                                                   message
#> 1 This design schedules 1296000 fitted models. Use checkpoints, parallel workers, and preferably targets or HPC sharding.
#> 2    The condition grid is large. Run a small pilot first, then use checkpoints or a targets pipeline for the full study.
```

[`sem_model_parameters()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_parameters.md)
lists the parameters of a model that can be varied, and
[`validate_simulation_design()`](https://marcusharrisphd.com/mcsimr/reference/validate_simulation_design.md)
checks that the design can be run.

``` r

head(sem_model_parameters(preset$population_model))
#>   lhs op rhs   label value  free
#> 1   x =~  x1 x =~ x1  0.80 FALSE
#> 2   x =~  x2 x =~ x2  0.75 FALSE
#> 3   x =~  x3 x =~ x3  0.70 FALSE
#> 4   m =~  m1 m =~ m1  0.75 FALSE
#> 5   m =~  m2 m =~ m2  0.80 FALSE
#> 6   m =~  m3 m =~ m3  0.70 FALSE
validate_simulation_design(spec)[c("level", "check")]
#>      level                     check
#> 1       ok          population model
#> 2       ok              fitted model
#> 3       ok            condition grid
#> 4       ok      parameter conditions
#> 5       ok              replications
#> 6  warning            factorial size
#> 7  warning                  run size
#> 8     info sample size per parameter
#> 9       ok      identification scale
#> 10      ok                 rationale
```

## Run a small pilot

Before committing to the full grid, run a few replications of a handful
of conditions. The seeds of a condition do not depend on which other
conditions are run, so pilot results are a true preview of the full
study.

``` r

pilot_spec <- spec
pilot_spec$reps <- 10L
pilot <- run_simulation_study(pilot_spec, condition_ids = c(1, 2))
pilot$summary[1:6, c("n", "term", "true_value", "mean_estimate", "bias", "coverage")]
#>      n     term true_value mean_estimate        bias coverage
#> 1  100  m =~ m1     0.7500     0.7319638 -0.01803619      0.9
#> 3  100  m =~ m2     0.8000     0.7835999 -0.01640009      1.0
#> 5  100  m =~ m3     0.7000     0.6714049 -0.02859511      1.0
#> 7  100    m ~ x     0.2500     0.2629748  0.01297480      1.0
#> 9  100 m1 ~~ m1     0.4375     0.4205170 -0.01698298      0.9
#> 11 100 m2 ~~ m2     0.3600     0.3234449 -0.03655510      1.0

truth <- sem_truth_map(spec$population_model, spec$fitted_model, std_lv = spec$std_lv)
truth[truth$op == "~~" & truth$lhs %in% c("x", "m", "y"), c("lhs", "op", "rhs", "free", "true_value")]
#>    lhs op rhs  free true_value
#> 22   x ~~   x FALSE          1
#> 23   m ~~   m FALSE          1
#> 24   y ~~   y FALSE          1

# Use the pilot's empirical SEs and convergence to plan final replications
plan_replications(target_mcse = 0.01, metric = "bias", pilot = pilot)
#> <mcsimr replication plan>
#>   Target metric:         bias
#>   Target MCSE:           0.01
#>   Max empirical SE:      0.162
#>   Convergence rate:      1
#>   Required converged:    263
#>   Recommended reps:      263 per condition
#> 
#> To keep the Monte Carlo standard error of bias at or below 0.01 given a maximum empirical standard error of 0.162 (Morris, White, & Crowther, 2019), at least 263 converged replications per condition are needed.
```

## Add misspecification and groups

Misspecification presets create common fitted-model deviations while
keeping the population model explicit. Multiple-group starters simulate
the same population model in labeled groups and fit a lavaan
multiple-group model.

``` r

sem_misspecification_presets()

grouped <- sem_sim_spec(
  population_model = preset$population_model,
  fitted_model = preset$fitted_model,
  n = c(200, 400),
  reps = 500,
  parameter_conditions = preset$parameter_conditions,
  misspecification = "omit_structural_path",
  group_variable = "study_group",
  group_labels = c("reference", "comparison"),
  group_proportions = c(.60, .40),
  seed = 20260608
)

validate_simulation_design(grouped)
```

## Run with checkpoints

``` r

study <- run_simulation_study(
  spec,
  workers = available_cores(),
  checkpoint_dir = "results/checkpoints/sem-demo",
  resume = TRUE,
  output_dir = "results/sem-demo"
)

study$run_manifest
cat(study$methods_text)
read_run_manifest("results/checkpoints/sem-demo")

retry_failed_conditions(
  spec,
  checkpoint_dir = "results/checkpoints/sem-demo",
  workers = 4
)
```

## Split large designs into shards

For HPC systems or multiple desktop sessions, split the condition grid
into deterministic shards. Each shard writes to its own checkpoint
subdirectory.

``` r

condition_shards(spec, shards = 8)

run_simulation_shard(
  spec,
  shard_id = 1,
  shards = 8,
  workers = 8,
  checkpoint_dir = "results/checkpoints/sem-shards",
  output_dir = "results/sem-shards"
)

all_raw <- collect_checkpoint_results("results/checkpoints/sem-shards")
run_failure_summary("results/checkpoints/sem-shards/shard-001-of-008")
runtime_estimate_from_manifest("results/checkpoints/sem-shards/shard-001-of-008")
```

The summary includes the parameter-condition label, missing rate,
missing-data mechanism, skewness, and kurtosis so APA-style tables and
plots can be interpreted by condition, not only by numeric condition id.
