# Run a single replication or condition

Low-level building blocks behind
[`run_ols_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md).
They are exported so individual replications can be reproduced and
inspected, for example when debugging a surprising result.

## Usage

``` r
run_replication(spec, n, rep_id, condition_id = 1L)

run_condition(spec, condition, workers = 1L)
```

## Arguments

- spec:

  A simulation specification. `run_replication()` needs one created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md).
  `run_condition()` also accepts one created by
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

- n:

  Sample size for the replication.

- rep_id:

  Replication identifier.

- condition_id:

  Condition identifier.

- condition:

  A one-row data frame taken from
  [`simulation_condition_grid()`](https://marcusharrisphd.com/mcsimr/reference/simulation_condition_grid.md).

- workers:

  Number of local parallel workers.

## Value

A data frame with one row per fitted coefficient (and per replication,
for `run_condition()`), in the format described in
[`run_ols_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md).

## Details

Each replication sets its own seed, derived from the base seed, the
condition identifier, and the replication identifier. The caller's
random number generator state is restored afterwards.

## Examples

``` r
spec <- ols_sim_spec(n = 50, reps = 3, betas = c(0.2, 0))
run_replication(spec, n = 50, rep_id = 1)
#>   condition_id  n rep_id        term    estimate std_error
#> 1            1 50      1 (Intercept)  0.07666705 0.1386949
#> 2            1 50      1          x1  0.16715750 0.1332561
#> 3            1 50      1          x2 -0.22204183 0.1551241
#>   predictor_correlation error_sd  statistic   p_value   conf_low  conf_high
#> 1                     0        1  0.5527748 0.5830373 -0.2023511 0.35568521
#> 2                     0        1  1.2544077 0.2158965 -0.1009192 0.43523423
#> 3                     0        1 -1.4313823 0.1589371 -0.5341112 0.09002753
#>   true_value alpha converged runtime_sec error
#> 1         NA  0.05      TRUE           0  <NA>
#> 2        0.2  0.05      TRUE           0  <NA>
#> 3        0.0  0.05      TRUE           0  <NA>

grid <- simulation_condition_grid(spec)
run_condition(spec, grid[1, ])
#>   condition_id  n rep_id        term      estimate std_error
#> 1            1 50      1 (Intercept)  7.666705e-02 0.1386949
#> 2            1 50      1          x1  1.671575e-01 0.1332561
#> 3            1 50      1          x2 -2.220418e-01 0.1551241
#> 4            1 50      2 (Intercept)  7.986531e-02 0.1598672
#> 5            1 50      2          x1  3.190111e-01 0.1555920
#> 6            1 50      2          x2 -1.434577e-01 0.1555283
#> 7            1 50      3 (Intercept) -2.562876e-01 0.1484175
#> 8            1 50      3          x1  2.926527e-02 0.1461108
#> 9            1 50      3          x2 -9.424284e-05 0.1479699
#>   predictor_correlation error_sd     statistic    p_value     conf_low
#> 1                     0        1  0.5527748493 0.58303726 -0.202351099
#> 2                     0        1  1.2544076868 0.21589653 -0.100919232
#> 3                     0        1 -1.4313822667 0.15893705 -0.534111187
#> 4                     0        1  0.4995727752 0.61970666 -0.241746045
#> 5                     0        1  2.0503054929 0.04593521  0.006000402
#> 6                     0        1 -0.9223898799 0.36103624 -0.456340314
#> 7                     0        1 -1.7268017855 0.09077130 -0.554865197
#> 8                     0        1  0.2002950000 0.84211405 -0.264671810
#> 9                     0        1 -0.0006369056 0.99949452 -0.297771243
#>    conf_high true_value alpha converged runtime_sec error
#> 1 0.35568521         NA  0.05      TRUE       0.001  <NA>
#> 2 0.43523423        0.2  0.05      TRUE       0.001  <NA>
#> 3 0.09002753        0.0  0.05      TRUE       0.001  <NA>
#> 4 0.40147666         NA  0.05      TRUE       0.000  <NA>
#> 5 0.63202188        0.2  0.05      TRUE       0.000  <NA>
#> 6 0.16942485        0.0  0.05      TRUE       0.000  <NA>
#> 7 0.04228990         NA  0.05      TRUE       0.001  <NA>
#> 8 0.32320235        0.2  0.05      TRUE       0.001  <NA>
#> 9 0.29758276        0.0  0.05      TRUE       0.001  <NA>
```
