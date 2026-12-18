# Plan the number of Monte Carlo replications for a target precision

Computes the number of replications per condition needed to achieve a
desired Monte Carlo standard error (MCSE), following Morris, White, and
Crowther (2019). Pass a completed pilot study or metric summary to
`pilot` to base the calculation on observed empirical standard errors
and convergence rates, or supply analytic inputs directly before running
a simulation.

## Usage

``` r
plan_replications(
  target_mcse = 0.005,
  metric = c("coverage", "power", "type_i_error", "rejection_rate", "bias"),
  expected = NULL,
  empirical_se = NULL,
  convergence_rate = NULL,
  pilot = NULL
)
```

## Arguments

- target_mcse:

  Positive target Monte Carlo standard error (for example `0.005` for
  coverage or `0.01` for power).

- metric:

  Target performance measure: `"coverage"`, `"power"`, `"type_i_error"`,
  `"rejection_rate"`, or `"bias"`.

- expected:

  Expected proportion for proportion-based metrics (`"coverage"`,
  `"power"`, `"type_i_error"`, or `"rejection_rate"`). Defaults to
  `0.95` for `"coverage"`, `0.05` for `"type_i_error"`, and `0.50` (the
  conservative worst case) for `"power"` and `"rejection_rate"`. Ignored
  when `metric = "bias"`.

- empirical_se:

  Expected empirical standard error of the parameter estimate, required
  when `metric = "bias"` and `pilot` is `NULL`.

- convergence_rate:

  Expected proportion of replications that will converge, in `(0, 1]`.
  Planned replications are inflated by `1 / convergence_rate` so enough
  converged replications remain.

- pilot:

  Optional pilot study from
  [`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md)
  or summary data frame from
  [`summarize_ols_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md)
  /
  [`summarize_sem_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md).
  When supplied, `empirical_se` (for `"bias"`) and `convergence_rate`
  are estimated from the pilot, and a per-row breakdown is returned
  alongside the overall recommendation.

## Value

A list of class `c("mcsimr_replication_plan", "list")` with:

- `metric`:

  Target metric name.

- `target_mcse`:

  Requested target MCSE.

- `required_converged`:

  Minimum converged replications needed.

- `recommended_reps`:

  Total replications to schedule after adjusting for `convergence_rate`.

- `convergence_rate`:

  Convergence rate used for adjustment.

- `expected`:

  Expected proportion used (`NA` for `"bias"`).

- `empirical_se`:

  Empirical SE used (`NA` for proportion metrics).

- `details`:

  Data frame with the per-condition/parameter calculation when `pilot`
  is supplied, or a one-row summary data frame otherwise.

- `justification`:

  Plain-language sentence suitable for a dissertation or manuscript
  methods section.

## Details

Following Morris, White, and Crowther (2019, Section 5.3):

- For proportion metrics (coverage, power, Type I error, rejection
  rate), the required number of converged replications is \\\lceil
  p(1 - p) / \mathrm{MCSE}^2 \rceil\\.

- For bias, the required number of converged replications is \\\lceil
  (\mathrm{EmpSE} / \mathrm{MCSE})^2 \rceil\\.

- When `convergence_rate < 1`, the total scheduled replications are
  inflated to \\\lceil n\_{\mathrm{converged}} / c \rceil\\.

## References

Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
studies to evaluate statistical methods. *Statistics in Medicine*,
38(11), 2074-2102.
[doi:10.1002/sim.8086](https://doi.org/10.1002/sim.8086)

## See also

[`metric_catalog()`](https://marcusharrisphd.com/mcsimr/reference/metric_catalog.md),
[`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md),
[`simulation_methods_text()`](https://marcusharrisphd.com/mcsimr/reference/simulation_methods_text.md)

## Examples

``` r
# Analytic planning for 95% CI coverage with MCSE <= 0.005
plan_replications(target_mcse = 0.005, metric = "coverage")
#> <mcsimr replication plan>
#>   Target metric:         coverage
#>   Target MCSE:           0.005
#>   Expected proportion:   0.95
#>   Convergence rate:      1
#>   Required converged:    1900
#>   Recommended reps:      1900 per condition
#> 
#> To estimate confidence interval coverage (expected = 0.95) with a Monte Carlo standard error of at most 0.005 (Morris, White, & Crowther, 2019), at least 1900 converged replications per condition are needed.

# Conservative worst-case power precision with 90% expected convergence
plan_replications(
  target_mcse = 0.01,
  metric = "power",
  convergence_rate = 0.90
)
#> <mcsimr replication plan>
#>   Target metric:         power
#>   Target MCSE:           0.01
#>   Expected proportion:   0.5
#>   Convergence rate:      0.9
#>   Required converged:    2500
#>   Recommended reps:      2778 per condition
#> 
#> To estimate statistical power (expected = 0.5) with a Monte Carlo standard error of at most 0.01 (Morris, White, & Crowther, 2019), at least 2500 converged replications per condition are needed (2778 scheduled replications assuming 90% convergence).

# Pilot-based planning for bias precision
spec <- ols_sim_spec(n = c(50, 100), reps = 30, betas = c(0.3, 0))
pilot <- run_simulation_study(spec)
plan_replications(target_mcse = 0.01, metric = "bias", pilot = pilot)
#> <mcsimr replication plan>
#>   Target metric:         bias
#>   Target MCSE:           0.01
#>   Max empirical SE:      0.1846
#>   Convergence rate:      1
#>   Required converged:    341
#>   Recommended reps:      341 per condition
#> 
#> To keep the Monte Carlo standard error of bias at or below 0.01 given a maximum empirical standard error of 0.1846 (Morris, White, & Crowther, 2019), at least 341 converged replications per condition are needed.
```
