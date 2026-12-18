# Automated diagnostics for simulation results

Screens a completed run for common problems: failed replications, low
convergence, confidence interval coverage far from nominal, large Monte
Carlo standard errors, too few analyzed replications, improper SEM
solutions, and missing-data rates that drifted from the requested rate.
The thresholds are screening heuristics, not substitutes for judgment.

## Usage

``` r
simulation_diagnostics(results, summary, spec = NULL)
```

## Arguments

- results:

  Raw simulation results from
  [`run_ols_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md)
  or
  [`run_sem_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md).

- summary:

  Metric summary from
  [`summarize_ols_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md)
  or
  [`summarize_sem_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md).

- spec:

  Optional simulation specification, used for the nominal coverage
  level. Coverage is compared with 0.95 when it is `NULL`.

## Value

A data frame with one row per check and the character columns `severity`
(`"ok"`, `"review"`, `"warning"`, or `"error"`), `check`, `value`, and
`message`.

## See also

[`publication_recommendations()`](https://marcusharrisphd.com/mcsimr/reference/publication_recommendations.md),
[`plot_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
raw <- run_ols_simulation(spec)
summary <- summarize_ols_results(raw)
simulation_diagnostics(raw, summary, spec = spec)
#>   severity                      check value
#> 1       ok        failed replications     0
#> 2       ok        minimum convergence     1
#> 3       ok         coverage deviation  0.05
#> 4   review Monte Carlo standard error 0.107
#> 5   review               replications    20
#>                                                                          message
#> 1                                           No replication errors were recorded.
#> 2    Conditions with convergence below .95 usually need explanation or redesign.
#> 3                       Largest absolute deviation from nominal coverage (0.95).
#> 4   Large MCSE suggests increasing replications for publication-grade estimates.
#> 5 Fewer than 100 analyzed replications is best treated as a smoke test or pilot.
```
