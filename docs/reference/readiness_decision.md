# Reduce readiness checks to a single decision

Combines the readiness review with, optionally, post-run diagnostics and
the reporting checklist into one overall recommendation.

## Usage

``` r
readiness_decision(readiness, diagnostics = NULL, checklist = NULL)
```

## Arguments

- readiness:

  Readiness data frame from
  [`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md).

- diagnostics:

  Optional diagnostics data frame from
  [`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md).

- checklist:

  Optional checklist data frame from
  [`publication_checklist()`](https://marcusharrisphd.com/mcsimr/reference/publication_checklist.md).

## Value

A one-row data frame with the columns `decision`
(`"revise_before_claims"`, `"pilot_or_document"`,
`"ready_for_publication_review"`, or `"run_review"`), `decision_label`,
`level`, `issues` (the number of flagged items), `message`, and
`next_step`.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 200, betas = c(0.2, 0))
readiness_decision(simulation_readiness(spec))
#>                       decision               decision_label level issues
#> 1 ready_for_publication_review Ready for publication review    ok      0
#>                                                                                 message
#> 1 Automated readiness, diagnostics, and checklist items did not flag unresolved issues.
#>                                                                           next_step
#> 1 Proceed to manuscript review, sensitivity checks, and substantive interpretation.
```
