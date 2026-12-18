# Generate a standalone reproducible R script from a specification

Converts an OLS or SEM specification into a self-contained R script that
recreates the specification, runs
[`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md),
and extracts the main reporting objects. The Shiny workbench uses this
function to keep its **R Code** tab synchronized with the active design.

## Usage

``` r
simulation_code(
  spec,
  workers = 1L,
  checkpoint_dir = NULL,
  output_dir = NULL,
  resume = TRUE,
  include_exports = FALSE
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

- output_dir:

  Optional directory in which to write the study bundle, CSV files,
  tables, text, and figures.

- resume:

  Whether valid checkpoint files already in `checkpoint_dir` are reused
  instead of rerun.

- include_exports:

  Whether to append lines that write APA tables, methods text, and
  publication plots when `output_dir` is `NULL`.

## Value

A single character string containing runnable R code.

## See also

[`export_quarto_project()`](https://marcusharrisphd.com/mcsimr/reference/export_quarto_project.md),
[`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md),
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.3, 0))
cat(simulation_code(spec))
#> library(mcsimr)
#> 
#> spec <- ols_sim_spec(
#>   n = c(50, 100),
#>   reps = 20L,
#>   betas = c(0.3, 0),
#>   intercept = 0,
#>   predictor_correlation = 0,
#>   error_sd = 1,
#>   alpha = 0.05,
#>   seed = 20260608L,
#>   fitted_formula = "y ~ x1 + x2",
#>   metrics = c("mean_estimate", "bias", "relative_bias", "mse", "rmse", "coverage", "rejection_rate", "power", "type_i_error", "mcse_rejection", "convergence_rate", "mean_runtime_sec"),
#>   study_name = "OLS Monte Carlo Simulation",
#>   research_question = "How does OLS coefficient recovery vary across sample sizes?",
#>   design_rationale = "Sample size, predictor correlation, and residual SD conditions were selected to evaluate estimator performance across realistic design scenarios.",
#>   metric_rationale = "Bias, precision, coverage, rejection behavior, and convergence summarize parameter recovery and inferential performance.",
#>   interpretation_plan = "Interpret results by comparing performance metrics across conditions and tying patterns back to the research question.",
#>   readiness_mode = "teaching"
#> )
#> 
#> validate_simulation_design(spec)
#> 
#> study <- run_simulation_study(
#>   spec,
#>   workers = 1L,
#>   checkpoint_dir = NULL,
#>   resume = TRUE
#> )
#> 
#> summary(study)
#> study$diagnostics
#> cat(study$methods_text, "\n")
```
