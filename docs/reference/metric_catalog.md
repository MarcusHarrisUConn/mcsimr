# Performance metrics available for simulation summaries

`metric_catalog()` lists every performance metric that the summary
functions can compute, with a plain-language definition.
`default_metrics()` returns the subset used when a specification does
not request particular metrics.

## Usage

``` r
metric_catalog(model = c("ols", "sem", "custom"))

default_metrics(model = c("ols", "sem", "custom"))
```

## Arguments

- model:

  Simulation model family: `"ols"`, `"sem"`, or `"custom"`.

## Value

`metric_catalog()` returns a data frame with the character columns
`metric` (the name to use in `metrics` arguments) and `description`.
`default_metrics()` returns a character vector of metric names.

## Details

Empirical and model-based standard errors and the Monte Carlo standard
errors of bias, coverage, and rejection rates follow the definitions in
Morris, White, and Crowther (2019).

## References

Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
studies to evaluate statistical methods. *Statistics in Medicine*,
38(11), 2074-2102.
[doi:10.1002/sim.8086](https://doi.org/10.1002/sim.8086)

## Examples

``` r
metric_catalog("ols")
#>               metric
#> 1      mean_estimate
#> 2               bias
#> 3      relative_bias
#> 4                mse
#> 5               rmse
#> 6       empirical_se
#> 7           model_se
#> 8           coverage
#> 9     rejection_rate
#> 10             power
#> 11      type_i_error
#> 12         mcse_bias
#> 13     mcse_coverage
#> 14    mcse_rejection
#> 15  convergence_rate
#> 16  mean_runtime_sec
#> 17 total_runtime_sec
#>                                                                             description
#> 1                                          Mean parameter estimate across replications.
#> 2                                          Average estimate minus the population value.
#> 3            Bias divided by the population value when the population value is nonzero.
#> 4                                                   Mean squared error of the estimate.
#> 5                                                                   Square root of MSE.
#> 6    Empirical standard error: standard deviation of the estimates across replications.
#> 7               Model-based standard error: root mean squared estimated standard error.
#> 8                   Proportion of confidence intervals containing the population value.
#> 9                                                   Proportion of p-values below alpha.
#> 10                                       Rejection rate for nonzero population effects.
#> 11                                          Rejection rate for zero population effects.
#> 12                                              Monte Carlo standard error of the bias.
#> 13                                          Monte Carlo standard error of the coverage.
#> 14                                    Monte Carlo standard error of the rejection rate.
#> 15                         Proportion of replications that produced analyzable results.
#> 16                        Average elapsed model-fitting time per replication (seconds).
#> 17 Total elapsed model-fitting time across all replications in the condition (seconds).
default_metrics("sem")
#>  [1] "mean_estimate"          "bias"                   "relative_bias"         
#>  [4] "mse"                    "rmse"                   "coverage"              
#>  [7] "rejection_rate"         "power"                  "type_i_error"          
#> [10] "mcse_rejection"         "convergence_rate"       "improper_solution_rate"
#> [13] "mean_cfi"               "mean_tli"               "mean_rmsea"            
#> [16] "mean_srmr"              "mean_runtime_sec"      
```
