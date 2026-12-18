# Ready-made OLS simulation templates

`ols_model_presets()` lists built-in linear regression simulation
designs for teaching, method courses, and dissertation pilots.
`ols_model_preset()` returns one preset together with a ready-to-run
[`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
specification and rationale text.

## Usage

``` r
ols_model_presets()

ols_model_preset(name = "power_and_type_i")
```

## Arguments

- name:

  Preset name, one of the values in the `name` column of
  `ols_model_presets()`.

## Value

`ols_model_presets()` returns a data frame with the character columns
`name`, `title`, and `description`.

`ols_model_preset()` returns a list of class `"mcsimr_ols_preset"` with
`name`, `title`, `description`, `spec` (an
[`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
object), and the individual design fields (`n`, `reps`, `betas`,
`intercept`, `predictor_correlation`, `error_sd`, `fitted_formula`,
`study_name`, `research_question`, `design_rationale`,
`metric_rationale`, `interpretation_plan`).

## See also

[`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md),
[`sem_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_presets.md)

## Examples

``` r
ols_model_presets()
#>                     name                                title
#> 1       power_and_type_i      Power and Type I error across N
#> 2 collinearity_precision Collinearity and estimator precision
#> 3  omitted_variable_bias                Omitted-variable bias
#> 4     small_sample_noise      Residual noise in small samples
#>                                                                                      description
#> 1    Compare power for nonzero slopes and Type I error for a null predictor across sample sizes.
#> 2 Examine how increasing correlation among predictors inflates standard errors and lowers power.
#> 3  Fit a misspecified model that omits a correlated predictor to see bias and CI under-coverage.
#> 4     Evaluate parameter recovery and RMSE across small-to-moderate N under increasing error SD.

preset <- ols_model_preset("omitted_variable_bias")
preset$spec
#> <mcsimr OLS simulation specification>
#>   Study:                 OLS Omitted-Variable Bias Study
#>   Sample sizes:          50, 150, 400
#>   Fitted formula:        y ~ x1
#>   True coefficients:     0.3, 0.4
#>   Predictor correlations: 0, 0.3, 0.6
#>   Residual SDs:          1
#>   Conditions:            9
#>   Replications:          200 per condition
#>   Total model fits:      1800
#>   Seed:                  20260608
#>   Readiness mode:        teaching
```
