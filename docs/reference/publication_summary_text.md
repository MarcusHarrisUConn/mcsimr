# Draft a plain-language summary of a simulation study

`publication_summary_text()` combines the research question, design,
rationale, readiness decision, diagnostics, and top recommendations into
a short narrative. `write_publication_summary()` saves it to a file.

## Usage

``` r
publication_summary_text(
  spec,
  diagnostics,
  checklist = NULL,
  recommendations = NULL
)

write_publication_summary(text, path)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

- diagnostics:

  Diagnostics data frame from
  [`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md).

- checklist:

  Optional checklist data frame from
  [`publication_checklist()`](https://marcusharrisphd.com/mcsimr/reference/publication_checklist.md).

- recommendations:

  Optional recommendations data frame from
  [`publication_recommendations()`](https://marcusharrisphd.com/mcsimr/reference/publication_recommendations.md).
  Computed when `NULL`.

- text:

  Summary text to write.

- path:

  File to write.

## Value

`publication_summary_text()` returns a character string of length one,
with paragraphs separated by blank lines.

`write_publication_summary()` returns `path`, invisibly, and is called
for the side effect of writing the file.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
raw <- run_ols_simulation(spec)
diagnostics <- simulation_diagnostics(raw, summarize_ols_results(raw), spec)

text <- publication_summary_text(spec, diagnostics)
cat(text)
#> This simulation study evaluated a ordinary least squares regression model design for the research question: How does OLS coefficient recovery vary across sample sizes?
#> 
#> The design used 2 sample-size level(s), 20 replication(s) per condition, alpha = 0.05, and seed = 20260608.
#> 
#> Design rationale: Sample size, predictor correlation, and residual SD conditions were selected to evaluate estimator performance across realistic design scenarios.
#> 
#> Metric rationale: Bias, precision, coverage, rejection behavior, and convergence summarize parameter recovery and inferential performance.
#> 
#> Interpretation plan: Interpret results by comparing performance metrics across conditions and tying patterns back to the research question.
#> 
#> Readiness decision: Use as a pilot or document. 3 review item(s) remain before treating this as a final study. Next step: Use the run as a pilot or complete the rationale, reporting checklist, and interpretation notes.
#> 
#> Automated publication diagnostics were summarized as: ok: 3; review: 2.
#> 
#> Recommended next steps: Increase replications until Monte Carlo error is small enough for the intended claim. Treat the current run as a pilot or increase replications for publication-grade estimates.

path <- tempfile(fileext = ".md")
write_publication_summary(text, path)
unlink(path)
```
