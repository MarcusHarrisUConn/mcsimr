# Validate a simulation design before running it

Checks that a specification can be run: that the lavaan syntax parses,
that the condition grid can be built, and that varied parameters exist
in the population model. The readiness checks from
[`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md)
are appended.

## Usage

``` r
validate_simulation_design(spec)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

## Value

A data frame with one row per check and the character columns `level`
(`"ok"`, `"info"`, `"warning"`, or `"error"`), `check`, and `message`.
Rows with level `"error"` mean the design cannot be run as specified.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
validate_simulation_design(spec)
#>   level          check
#> 1    ok condition grid
#> 2  info   replications
#> 3    ok       run size
#> 4    ok      rationale
#>                                                                                       message
#> 1                                                                     2 condition(s) defined.
#> 2                                              The design uses 20 replications per condition.
#> 3                                                                40 model fits are scheduled.
#> 4 Research question, design rationale, metric rationale, and interpretation plan are present.
```
