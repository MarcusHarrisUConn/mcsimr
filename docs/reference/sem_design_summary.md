# Summarize and sanity-check an SEM design

`sem_design_summary()` reports the size of each design factor and of the
whole condition grid. `sem_design_warnings()` flags designs that are
very large, use few replications, or combine missing data with listwise
deletion.

## Usage

``` r
sem_design_summary(spec)

sem_design_warnings(spec)
```

## Arguments

- spec:

  A simulation specification created by
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

## Value

`sem_design_summary()` returns a data frame with one row per design
factor and the columns `factor`, `levels` (a count), and `values` (a
readable listing).

`sem_design_warnings()` returns a data frame with the character columns
`level` (`"ok"`, `"info"`, or `"warning"`) and `message`.

## See also

[`validate_simulation_design()`](https://marcusharrisphd.com/mcsimr/reference/validate_simulation_design.md),
[`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md)

## Examples

``` r
preset <- sem_model_preset("one_factor_cfa")
spec <- sem_sim_spec(
  preset$population_model,
  preset$fitted_model,
  n = c(100, 200),
  reps = 50,
  missing_rate = c(0, 0.2),
  parameter_conditions = preset$parameter_conditions
)
sem_design_summary(spec)
#>                      factor levels               values
#> 1              Sample sizes      2             100, 200
#> 2                Estimators      1                   ML
#> 3             Missing rates      2               0, 0.2
#> 4        Missing mechanisms      1                 mcar
#> 5           Skewness values      1                    0
#> 6           Kurtosis values      1                    0
#> 7  Varied lavaan parameters      2    f =~ y2; y4 ~~ y4
#> 8    Parameter combinations      4 0.6, 0.8 x 0.6, 0.75
#> 9          Total conditions     16                   16
#> 10         Total model fits    800                  800
sem_design_warnings(spec)
#>     level
#> 1    info
#> 2 warning
#>                                                                                                                            message
#> 1     Fewer than 100 replications is useful for a smoke test, but final Monte Carlo evidence usually needs many more replications.
#> 2 Missingness is enabled while lavaan uses listwise deletion. Consider FIML when the estimand and mechanism make that appropriate.
```
