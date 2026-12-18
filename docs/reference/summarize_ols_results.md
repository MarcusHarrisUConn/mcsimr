# Summarize raw simulation results into performance metrics

Aggregates replication-level estimates into performance measures for
each condition and parameter. Parameter-level measures and SEM fit-index
means use converged replications only, and only parameters with a known
population value are summarized. Convergence and improper-solution rates
count each replication once.

## Usage

``` r
summarize_custom_results(results, metrics = default_metrics("custom"))

summarize_ols_results(results, metrics = default_metrics("ols"))

summarize_sem_results(results, metrics = default_metrics("sem"))
```

## Arguments

- results:

  Raw results from
  [`run_ols_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md)
  (for `summarize_ols_results()`) or
  [`run_sem_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md)
  (for `summarize_sem_results()`).

- metrics:

  Names of the performance metrics to return.

## Value

A data frame with one row per condition and parameter. It holds the
design columns of the condition, `term`, `true_value`, `reps` (the
number of converged replications analyzed), and one numeric column per
requested metric. `power` and `relative_bias` are `NA` for parameters
whose population value is zero, and `type_i_error` is `NA` for all other
parameters.

## Details

Every metric listed by
[`metric_catalog()`](https://marcusharrisphd.com/mcsimr/reference/metric_catalog.md)
can be requested, including the empirical and model-based standard
errors and the Monte Carlo standard errors of bias and coverage, which
are not part of the defaults.

## References

Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
studies to evaluate statistical methods. *Statistics in Medicine*,
38(11), 2074-2102.
[doi:10.1002/sim.8086](https://doi.org/10.1002/sim.8086)

## See also

[`apa_metric_table()`](https://marcusharrisphd.com/mcsimr/reference/apa_metric_table.md),
[`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md),
[`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md)

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
raw <- run_ols_simulation(spec)
summarize_ols_results(raw)
#>   condition_id   n predictor_correlation error_sd term true_value reps
#> 1            1  50                     0        1   x1        0.2   20
#> 3            1  50                     0        1   x2        0.0   20
#> 2            2 100                     0        1   x1        0.2   20
#> 4            2 100                     0        1   x2        0.0   20
#>   mean_estimate         bias relative_bias         mse       rmse coverage
#> 1   0.226656469  0.026656469     0.1332823 0.021990332 0.14829138     0.95
#> 3  -0.026378626 -0.026378626            NA 0.026353023 0.16233614     0.90
#> 2   0.221290371  0.021290371     0.1064519 0.009486136 0.09739679     0.95
#> 4  -0.007284035 -0.007284035            NA 0.014773816 0.12154759     0.90
#>   rejection_rate power type_i_error mcse_rejection convergence_rate
#> 1           0.30  0.30           NA     0.10246951                1
#> 3           0.10    NA          0.1     0.06708204                1
#> 2           0.65  0.65           NA     0.10665365                1
#> 4           0.10    NA          0.1     0.06708204                1
#>   mean_runtime_sec
#> 1          0.00035
#> 3          0.00035
#> 2          0.00025
#> 4          0.00025

# Request Monte Carlo standard errors for bias and coverage
summarize_ols_results(
  raw,
  metrics = c("bias", "mcse_bias", "coverage", "mcse_coverage")
)
#>   condition_id   n predictor_correlation error_sd term true_value reps
#> 1            1  50                     0        1   x1        0.2   20
#> 3            1  50                     0        1   x2        0.0   20
#> 2            2 100                     0        1   x1        0.2   20
#> 4            2 100                     0        1   x2        0.0   20
#>           bias  mcse_bias coverage mcse_coverage
#> 1  0.026656469 0.03346622     0.95    0.04873397
#> 3 -0.026378626 0.03674750     0.90    0.06708204
#> 2  0.021290371 0.02180398     0.95    0.04873397
#> 4 -0.007284035 0.02783481     0.90    0.06708204
```
