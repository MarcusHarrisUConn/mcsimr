# Reporting checklist for a simulation study

Builds a checklist of what a reader or reviewer needs in order to
evaluate a simulation study, and marks each item as documented or still
needing review based on the specification.

## Usage

``` r
publication_checklist(spec)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

## Value

A data frame with one row per checklist item and the character columns
`section`, `item`, `status` (`"complete"` or `"review"`), and `detail`.

## References

Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
studies to evaluate statistical methods. *Statistics in Medicine*,
38(11), 2074-2102.
[doi:10.1002/sim.8086](https://doi.org/10.1002/sim.8086)

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 500, betas = c(0.2, 0))
publication_checklist(spec)
#>             section                                                        item
#> 1 Research question           State the substantive or methodological question.
#> 2            Design             Document the data-generating and fitted models.
#> 3            Design       Justify all manipulated conditions and factor levels.
#> 4   Reproducibility   Record the seed, software versions, and package versions.
#> 5   Reproducibility      Archive raw results, summaries, checkpoints, and code.
#> 6        Evaluation     Define performance metrics before interpreting results.
#> 7        Evaluation     State the interpretation plan before reviewing results.
#> 8         Reporting   Report convergence, failures, and inadmissible estimates.
#> 9         Reporting Tie conclusions to the research question and design limits.
#>     status
#> 1 complete
#> 2 complete
#> 3 complete
#> 4 complete
#> 5 complete
#> 6 complete
#> 7 complete
#> 8 complete
#> 9   review
#>                                                                                                                                                                                                                                                                                           detail
#> 1                                                                                                                                                                                                                                    How does OLS coefficient recovery vary across sample sizes?
#> 2                                                                                                                                                                                                                                                                    Fitted formula: y ~ x1 + x2
#> 3                                                              Crossed conditions include sample size, predictor correlation, and residual SD. Sample size, predictor correlation, and residual SD conditions were selected to evaluate estimator performance across realistic design scenarios.
#> 4                                                                                                                                                                                                                                                                     Base random seed: 20260608
#> 5                                                                                                                                                                  Exported studies write raw results, metric summaries, manifests, methods text, tables, figures, and reproducibility metadata.
#> 6 Requested metrics: mean_estimate, bias, relative_bias, mse, rmse, coverage, rejection_rate, power, type_i_error, mcse_rejection, convergence_rate, mean_runtime_sec | Bias, precision, coverage, rejection behavior, and convergence summarize parameter recovery and inferential performance.
#> 7                                                                                                                                                                         Interpret results by comparing performance metrics across conditions and tying patterns back to the research question.
#> 8                                                                                                                                                                                                                 Use simulation_diagnostics() and run manifests to identify fragile conditions.
#> 9                                                                                                                                                                                                                                                                500 replications per condition.
```
