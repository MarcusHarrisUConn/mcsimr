# Compare requested and observed missing-data rates

Summarizes, for each condition of an SEM simulation, how closely the
proportion of values actually deleted matched the requested missing-data
rate.

## Usage

``` r
missingness_diagnostics(results)
```

## Arguments

- results:

  Raw SEM results from
  [`run_sem_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md).

## Value

A data frame with one row per condition and the columns `condition_id`,
`requested_missing_rate`, `missing_mechanism`, `replications`,
`mean_observed_missing_rate` (over all cells),
`mean_observed_target_missing_rate` (over targeted cells only),
`min_observed_missing_rate`, and `max_observed_missing_rate`. An empty
data frame is returned when `results` has no missingness columns, as for
OLS results.

## Examples

``` r
preset <- sem_model_preset("one_factor_cfa")
spec <- sem_sim_spec(
  preset$population_model,
  preset$fitted_model,
  n = 200,
  reps = 3,
  missing_rate = 0.1,
  missing = "fiml"
)
raw <- run_sem_simulation(spec)
missingness_diagnostics(raw)
#>   condition_id requested_missing_rate missing_mechanism replications
#> 1            1                    0.1              mcar            3
#>   mean_observed_missing_rate mean_observed_target_missing_rate
#> 1                 0.09208333                        0.09208333
#>   min_observed_missing_rate max_observed_missing_rate
#> 1                    0.0825                   0.09875
```
