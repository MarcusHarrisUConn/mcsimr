# Export a simulation as a rerunnable Quarto project

Writes a self-contained project directory containing the specification,
a `run.R` script that reruns the study, and a Quarto report that sources
it. The simulation is not run during the export. Rendering the report
requires the Quarto command line tool.

## Usage

``` r
export_quarto_project(
  spec,
  path,
  overwrite = FALSE,
  workers = 1L,
  checkpoint_dir = "results/checkpoints"
)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

- path:

  Directory to create for the exported project.

- overwrite:

  Whether an existing directory at `path` may be written into. Existing
  template files are replaced.

- workers:

  Number of parallel workers written into the generated `run.R` script.

- checkpoint_dir:

  Checkpoint directory written into the generated `run.R` script,
  relative to the project directory.

## Value

The normalized path of the project directory, invisibly. Called for the
side effect of writing the project files to `path`.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
project <- file.path(tempdir(), "mcsimr-report")
export_quarto_project(spec, project)
list.files(project)
#> [1] "R"           "_quarto.yml" "index.qmd"   "results"     "run.R"      
#> [6] "spec.rds"    "spec.yml"   
unlink(project, recursive = TRUE)
```
