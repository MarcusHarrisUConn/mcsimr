# Review whether a design is ready for its intended use

Applies rule-of-thumb checks to a specification before it is run: the
number of replications, the total number of model fits, sample size
relative to the number of parameters, missing-data settings, and whether
the rationale fields are filled in. `"publication"` mode uses stricter
thresholds than `"teaching"` mode, for example at least 500 rather than
100 replications per condition. The thresholds are screening heuristics
and should not replace a justification based on the Monte Carlo standard
error a study needs.

## Usage

``` r
simulation_readiness(spec, mode = NULL)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

- mode:

  Readiness standard, either `"teaching"` or `"publication"`. Defaults
  to the `readiness_mode` stored in the specification.

## Value

A data frame with one row per check and the character columns `mode`,
`level` (`"ok"`, `"info"`, or `"warning"`), `check`, `message`, and
`action` (the suggested next step).

## See also

[`readiness_decision()`](https://marcusharrisphd.com/mcsimr/reference/readiness_decision.md)

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 200, betas = c(0.2, 0))
simulation_readiness(spec)
#>       mode level        check
#> 1 teaching    ok replications
#> 2 teaching    ok     run size
#> 3 teaching    ok    rationale
#>                                                                                       message
#> 1                                                             200 replications per condition.
#> 2                                                               400 model fits are scheduled.
#> 3 Research question, design rationale, metric rationale, and interpretation plan are present.
#>                                                action
#> 1 Replication count meets the current mode threshold.
#> 2        Run size is reasonable for the current mode.
#> 3       Keep these aligned with the final manuscript.
simulation_readiness(spec, mode = "publication")
#>          mode   level        check
#> 1 publication warning replications
#> 2 publication      ok     run size
#> 3 publication      ok    rationale
#>                                                                                       message
#> 1                                             The design uses 200 replications per condition.
#> 2                                                               400 model fits are scheduled.
#> 3 Research question, design rationale, metric rationale, and interpretation plan are present.
#>                                                                                           action
#> 1 Use at least 500 replications for publication mode, or document why a smaller pilot is enough.
#> 2                                                   Run size is reasonable for the current mode.
#> 3                                                  Keep these aligned with the final manuscript.
```
