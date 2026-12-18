# Run the raw replications of a simulation

Runs every replication of every condition and returns the raw,
replication-level estimates. Most users should call
[`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md),
which also summarizes and documents the run.

## Usage

``` r
run_custom_simulation(
  spec,
  workers = 1L,
  checkpoint_dir = NULL,
  resume = TRUE,
  condition_ids = NULL
)

run_sem_simulation(
  spec,
  workers = 1L,
  checkpoint_dir = NULL,
  resume = TRUE,
  condition_ids = NULL
)

run_ols_simulation(
  spec,
  workers = 1L,
  checkpoint_dir = NULL,
  resume = TRUE,
  condition_ids = NULL
)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  (for `run_ols_simulation()`) or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
  (for `run_sem_simulation()`).

- workers:

  Number of local parallel workers. Values above 1 start a socket
  cluster with
  [`parallel::makeCluster()`](https://rdrr.io/r/parallel/makeCluster.html)
  that is reused across conditions and stopped when the run ends. See
  [`available_cores()`](https://marcusharrisphd.com/mcsimr/reference/available_cores.md).

- checkpoint_dir:

  Directory for checkpointed condition results and the run manifest, or
  `NULL` (the default) to keep everything in memory.

- resume:

  Whether valid checkpoint files already in `checkpoint_dir` are reused
  instead of rerun.

- condition_ids:

  Optional condition identifiers to run. Defaults to the whole condition
  grid.

## Value

A data frame with one row per estimated parameter per replication. Both
engines return `condition_id`, `n`, `rep_id`, `term`, `estimate`,
`std_error`, `statistic`, `p_value`, `conf_low`, `conf_high`,
`true_value` (`NA` when the population value is unknown), `alpha`,
`converged`, and `error` (the error message for a failed replication,
otherwise `NA`).

OLS results add `predictor_correlation` and `error_sd`. SEM results add
the design columns `estimator`, `missing_rate`, `missing_mechanism`,
`skewness`, `kurtosis`, and `parameter_conditions`; the lavaan parameter
columns `group`, `lhs`, `op`, and `rhs`; `improper_solution`; the
observed missingness counts and rates; and the fit indices `cfi`, `tli`,
`rmsea`, and `srmr`.

## Details

With `checkpoint_dir` set, each completed condition is saved as
`condition_NNN.rds` alongside a `run-manifest.csv` and a copy of the
specification. An interrupted run can then be continued by calling the
function again with `resume = TRUE`. Nothing is written to disk when
`checkpoint_dir` is `NULL`.

Replication seeds depend only on the base seed, the condition
identifier, and the replication identifier, so results are identical for
any number of workers and for any subset of conditions. The caller's
random number generator state is left unchanged.

## See also

[`summarize_ols_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md),
[`collect_checkpoint_results()`](https://marcusharrisphd.com/mcsimr/reference/collect_checkpoint_results.md),
[`retry_failed_conditions()`](https://marcusharrisphd.com/mcsimr/reference/retry_failed_conditions.md)

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 10, betas = c(0.2, 0))
raw <- run_ols_simulation(spec)
head(raw)
#>   condition_id  n rep_id        term    estimate std_error
#> 1            1 50      1 (Intercept)  0.07666705 0.1386949
#> 2            1 50      1          x1  0.16715750 0.1332561
#> 3            1 50      1          x2 -0.22204183 0.1551241
#> 4            1 50      2 (Intercept)  0.07986531 0.1598672
#> 5            1 50      2          x1  0.31901114 0.1555920
#> 6            1 50      2          x2 -0.14345773 0.1555283
#>   predictor_correlation error_sd  statistic    p_value     conf_low  conf_high
#> 1                     0        1  0.5527748 0.58303726 -0.202351099 0.35568521
#> 2                     0        1  1.2544077 0.21589653 -0.100919232 0.43523423
#> 3                     0        1 -1.4313823 0.15893705 -0.534111187 0.09002753
#> 4                     0        1  0.4995728 0.61970666 -0.241746045 0.40147666
#> 5                     0        1  2.0503055 0.04593521  0.006000402 0.63202188
#> 6                     0        1 -0.9223899 0.36103624 -0.456340314 0.16942485
#>   true_value alpha converged runtime_sec error
#> 1         NA  0.05      TRUE           0  <NA>
#> 2        0.2  0.05      TRUE           0  <NA>
#> 3        0.0  0.05      TRUE           0  <NA>
#> 4         NA  0.05      TRUE           0  <NA>
#> 5        0.2  0.05      TRUE           0  <NA>
#> 6        0.0  0.05      TRUE           0  <NA>

preset <- sem_model_preset("one_factor_cfa")
sem_spec <- sem_sim_spec(
  preset$population_model,
  preset$fitted_model,
  n = 200,
  reps = 3
)
sem_raw <- run_sem_simulation(sem_spec)
head(sem_raw[c("rep_id", "term", "estimate", "true_value", "converged")])
#>   rep_id     term  estimate true_value converged
#> 1      1  f =~ y1 0.7252693       0.70      TRUE
#> 2      1  f =~ y2 0.7341808       0.80      TRUE
#> 3      1  f =~ y3 0.8767396       0.90      TRUE
#> 4      1  f =~ y4 0.4677341       0.50      TRUE
#> 5      1 y1 ~~ y1 0.4974451       0.51      TRUE
#> 6      1 y2 ~~ y2 0.3711147       0.36      TRUE
```
