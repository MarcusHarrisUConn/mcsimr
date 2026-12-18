# Turn diagnostics into recommended next steps

Converts flagged diagnostics and unfinished checklist items into a
prioritized list of actions.

## Usage

``` r
publication_recommendations(diagnostics, checklist = NULL)
```

## Arguments

- diagnostics:

  Diagnostics data frame from
  [`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md).

- checklist:

  Optional checklist data frame from
  [`publication_checklist()`](https://marcusharrisphd.com/mcsimr/reference/publication_checklist.md).

## Value

A data frame ordered from high to low priority, with the character
columns `priority` (`"high"`, `"medium"`, or `"low"`), `area`,
`recommendation`, and `rationale`.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
raw <- run_ols_simulation(spec)
diagnostics <- simulation_diagnostics(raw, summarize_ols_results(raw), spec)
publication_recommendations(diagnostics, publication_checklist(spec))
#>   priority                       area
#> 1   medium Monte Carlo standard error
#> 2   medium                  Reporting
#> 3   medium               replications
#>                                                                               recommendation
#> 1      Increase replications until Monte Carlo error is small enough for the intended claim.
#> 2                                Tie conclusions to the research question and design limits.
#> 3 Treat the current run as a pilot or increase replications for publication-grade estimates.
#>                                                                        rationale
#> 1   Large MCSE suggests increasing replications for publication-grade estimates.
#> 2           20 replications per condition; use this as a pilot unless justified.
#> 3 Fewer than 100 analyzed replications is best treated as a smoke test or pilot.
```
