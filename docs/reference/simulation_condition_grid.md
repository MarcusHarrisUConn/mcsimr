# List the conditions in a simulation design

Returns one row per condition for either an OLS or a SEM specification.
The `condition_id` column is the identifier used by
[`run_condition()`](https://marcusharrisphd.com/mcsimr/reference/run_replication.md),
[`condition_shards()`](https://marcusharrisphd.com/mcsimr/reference/condition_shards.md),
checkpoints and the run manifest.

## Usage

``` r
simulation_condition_grid(spec)
```

## Arguments

- spec:

  A specification from
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

## Value

A data frame with one row per condition. It always has a `condition_id`
column, followed by the design factors of the study type.

## See also

[`sem_condition_grid()`](https://marcusharrisphd.com/mcsimr/reference/sem_condition_grid.md)
for the SEM-specific grid.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 10, betas = c(0.3, 0),
                     error_sd = c(1, 2))
simulation_condition_grid(spec)
#>   condition_id   n predictor_correlation error_sd
#> 1            1  50                     0        1
#> 2            2 100                     0        1
#> 3            3  50                     0        2
#> 4            4 100                     0        2
```
