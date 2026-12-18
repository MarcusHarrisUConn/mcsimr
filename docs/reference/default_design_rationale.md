# Default rationale text for simulation specifications

Starter wording for the three rationale fields stored in every
simulation specification. The text is deliberately generic; replace it
with study-specific reasoning before treating a study as final, because
the rationale is carried into the reporting checklist and the exported
reports.

## Usage

``` r
default_design_rationale(model = c("ols", "sem", "custom"))

default_metric_rationale(model = c("ols", "sem", "custom"))

default_interpretation_plan(model = c("ols", "sem", "custom"))
```

## Arguments

- model:

  Simulation model family: `"ols"`, `"sem"`, or `"custom"`.

## Value

A character string of length one.

## See also

[`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md),
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md),
[`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md),
[`publication_checklist()`](https://marcusharrisphd.com/mcsimr/reference/publication_checklist.md)

## Examples

``` r
default_design_rationale("ols")
#> [1] "Sample size, predictor correlation, and residual SD conditions were selected to evaluate estimator performance across realistic design scenarios."
default_metric_rationale("sem")
#> [1] "Bias, precision, coverage, convergence, improper solutions, and fit indices summarize parameter recovery and model performance."
default_interpretation_plan("custom")
#> [1] "Interpret performance metrics across crossed design factors, distinguishing finite-sample bias, precision, and inferential calibration."
```
