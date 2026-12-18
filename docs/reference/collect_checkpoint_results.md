# Collect raw results from checkpoint files

Reads every valid `condition_NNN.rds` checkpoint under a directory and
row binds them. Use it to combine sharded runs or to recover results
from an interrupted run. Unreadable or invalid checkpoint files are
skipped.

## Usage

``` r
collect_checkpoint_results(checkpoint_dir, recursive = TRUE)
```

## Arguments

- checkpoint_dir:

  Directory containing checkpoint files.

- recursive:

  Whether to search subdirectories, which is needed for sharded runs.

## Value

A data frame of raw results in the format described in
[`run_ols_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md),
or an empty data frame when no valid checkpoint is found.

## Examples

``` r
checkpoints <- file.path(tempdir(), "mcsimr-collect")
spec <- ols_sim_spec(n = c(50, 100), reps = 5, betas = 0.2)
raw <- run_ols_simulation(spec, checkpoint_dir = checkpoints)

collected <- collect_checkpoint_results(checkpoints)
nrow(collected) == nrow(raw)
#> [1] TRUE
unlink(checkpoints, recursive = TRUE)
```
