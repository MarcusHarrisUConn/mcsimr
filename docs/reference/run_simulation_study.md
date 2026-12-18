# Run, summarize, and document a simulation study

The main entry point of the package. It runs the raw replications for an
OLS or SEM specification, summarizes them, and assembles everything
needed to report the study: tables, diagnostics, a reporting checklist,
methods text, and reproducibility metadata.

## Usage

``` r
run_simulation_study(
  spec,
  workers = 1L,
  checkpoint_dir = NULL,
  resume = TRUE,
  output_dir = NULL,
  condition_ids = NULL
)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

- workers:

  Number of local parallel workers. Values above 1 start a socket
  cluster with
  [`parallel::makeCluster()`](https://rdrr.io/r/parallel/makeCluster.html)
  that is reused across conditions and stopped when the run ends. See
  [`available_cores()`](https://marcusharrisphd.com/mcsimr/reference/available_cores.md).

- checkpoint_dir:

  Directory for checkpointed condition results and the run manifest, or
  `NULL` (the default) to keep everything in memory.

- resume:

  Whether valid checkpoint files already in `checkpoint_dir` are reused
  instead of rerun.

- output_dir:

  Optional directory in which to write the study bundle, CSV files,
  tables, text, and figures.

- condition_ids:

  Optional condition identifiers to run. Defaults to the whole condition
  grid.

## Value

A list of class `"mcsimr_study"` with the elements:

- `spec`:

  The simulation specification.

- `equations_latex`:

  Model equations as LaTeX strings.

- `raw_results`:

  Replication-level estimates; see
  [`run_ols_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md).

- `summary`:

  Performance metrics by condition and parameter; see
  [`summarize_ols_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md).

- `apa_tables`:

  Formatted table from
  [`apa_metric_table()`](https://marcusharrisphd.com/mcsimr/reference/apa_metric_table.md).

- `run_manifest`, `failure_summary`, `runtime_estimate`:

  Run status data frames; empty unless `checkpoint_dir` was used.

- `diagnostics`:

  Checks from
  [`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md).

- `missingness_diagnostics`, `truth_map`:

  SEM audit tables from
  [`missingness_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/missingness_diagnostics.md)
  and
  [`sem_truth_map()`](https://marcusharrisphd.com/mcsimr/reference/sem_truth_map.md);
  empty data frames for OLS studies.

- `reporting_checklist`:

  From
  [`publication_checklist()`](https://marcusharrisphd.com/mcsimr/reference/publication_checklist.md).

- `readiness`, `readiness_decision`:

  From
  [`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md)
  and
  [`readiness_decision()`](https://marcusharrisphd.com/mcsimr/reference/readiness_decision.md).

- `reproducibility`:

  From
  [`reproducibility_manifest()`](https://marcusharrisphd.com/mcsimr/reference/reproducibility_manifest.md).

- `publication_recommendations`, `publication_summary`:

  From
  [`publication_recommendations()`](https://marcusharrisphd.com/mcsimr/reference/publication_recommendations.md)
  and
  [`publication_summary_text()`](https://marcusharrisphd.com/mcsimr/reference/publication_summary_text.md).

- `methods_text`:

  From
  [`simulation_methods_text()`](https://marcusharrisphd.com/mcsimr/reference/simulation_methods_text.md).

- `metric_catalog`:

  From
  [`metric_catalog()`](https://marcusharrisphd.com/mcsimr/reference/metric_catalog.md).

- `created_at`:

  Time the bundle was created.

## Details

Nothing is written to disk unless `checkpoint_dir` or `output_dir` is
supplied. With `output_dir` set, the bundle is saved as
`simulation-study.rds` together with CSV files of the raw results and
summaries, the tables in Markdown, HTML, and Word-readable form, the
methods text, the reproducibility manifest, and PNG figures.

## See also

[`run_simulation_shard()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_shard.md)
to split a large design across jobs,
[`export_quarto_project()`](https://marcusharrisphd.com/mcsimr/reference/export_quarto_project.md)
to create a rerunnable report.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
study <- run_simulation_study(spec)
study
#> <mcsimr simulation study>
#>   Study:                 OLS Monte Carlo Simulation
#>   Model:                 OLS
#>   Conditions run:        2
#>   Replications:          20 per condition
#>   Raw result rows:       120
#>   Summary rows:          4
#>   Readiness decision:    Use as a pilot or document
#>   Components: spec, equations_latex, raw_results, summary, apa_tables, run_manifest, failure_summary, runtime_estimate, diagnostics, missingness_diagnostics, truth_map, reporting_checklist, readiness, readiness_decision, reproducibility, publication_recommendations, publication_summary, methods_text, metric_catalog, created_at
study$summary
#>   condition_id   n predictor_correlation error_sd term true_value reps
#> 1            1  50                     0        1   x1        0.2   20
#> 3            1  50                     0        1   x2        0.0   20
#> 2            2 100                     0        1   x1        0.2   20
#> 4            2 100                     0        1   x2        0.0   20
#>   mean_estimate         bias relative_bias         mse       rmse coverage
#> 1   0.226656469  0.026656469     0.1332823 0.021990332 0.14829138     0.95
#> 3  -0.026378626 -0.026378626            NA 0.026353023 0.16233614     0.90
#> 2   0.221290371  0.021290371     0.1064519 0.009486136 0.09739679     0.95
#> 4  -0.007284035 -0.007284035            NA 0.014773816 0.12154759     0.90
#>   rejection_rate power type_i_error mcse_rejection convergence_rate
#> 1           0.30  0.30           NA     0.10246951                1
#> 3           0.10    NA          0.1     0.06708204                1
#> 2           0.65  0.65           NA     0.10665365                1
#> 4           0.10    NA          0.1     0.06708204                1
#>   mean_runtime_sec
#> 1          0.00035
#> 3          0.00035
#> 2          0.00030
#> 4          0.00030
study$diagnostics
#>   severity                      check value
#> 1       ok        failed replications     0
#> 2       ok        minimum convergence     1
#> 3       ok         coverage deviation  0.05
#> 4   review Monte Carlo standard error 0.107
#> 5   review               replications    20
#>                                                                          message
#> 1                                           No replication errors were recorded.
#> 2    Conditions with convergence below .95 usually need explanation or redesign.
#> 3                       Largest absolute deviation from nominal coverage (0.95).
#> 4   Large MCSE suggests increasing replications for publication-grade estimates.
#> 5 Fewer than 100 analyzed replications is best treated as a smoke test or pilot.

# Checkpoint the run and write every report file to a directory
out <- file.path(tempdir(), "mcsimr-example")
study <- run_simulation_study(
  spec,
  checkpoint_dir = file.path(out, "checkpoints"),
  output_dir = file.path(out, "results")
)
list.files(file.path(out, "results"))
#>  [1] "apa-tables.doc"                  "apa-tables.html"                
#>  [3] "apa-tables.md"                   "diagnostics.csv"                
#>  [5] "failure-summary.csv"             "figures"                        
#>  [7] "methods-text.md"                 "metric-summary.csv"             
#>  [9] "publication-figures"             "publication-recommendations.csv"
#> [11] "publication-summary.md"          "raw-results.csv"                
#> [13] "readiness-decision.csv"          "readiness.csv"                  
#> [15] "reporting-checklist.csv"         "reproducibility.yml"            
#> [17] "run-manifest.csv"                "runtime-estimate.csv"           
#> [19] "simulation-study.rds"           
unlink(out, recursive = TRUE)
```
