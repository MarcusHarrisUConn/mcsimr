# Draft a methods paragraph from a simulation specification

Produces a plain-language description of the design (the crossed
factors, the number of conditions and replications, missing-data
handling, and the seed) that can be edited into a manuscript.

## Usage

``` r
simulation_methods_text(spec)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

## Value

A character string of length one. It may contain Markdown code
formatting.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 500, betas = c(0.2, 0))
cat(simulation_methods_text(spec))
#> A Monte Carlo simulation study was specified for ordinary least squares regression. The design crossed sample size values (50, 100), predictor correlations (0), and residual standard deviations (1). The design contained 2 condition(s), with 500 replications per condition. The base random seed was 20260608.
```
