# Locate and read a run manifest

Checkpointed runs keep a `run-manifest.csv` file in the checkpoint
directory that records the status of every condition.

## Usage

``` r
run_manifest_path(checkpoint_dir)

read_run_manifest(checkpoint_dir)
```

## Arguments

- checkpoint_dir:

  Checkpoint directory used for a run.

## Value

`run_manifest_path()` returns the path to the manifest file as a
character string, or `NULL` when `checkpoint_dir` is `NULL` or empty.

`read_run_manifest()` returns a data frame with one row per condition
and the columns `condition_id`, `status` (`"queued"`, `"running"`,
`"completed"`, `"resumed"`, or `"failed"`), `checkpoint_file`,
`started_at`, `finished_at`, `duration_seconds`, `attempts`, `n_rows`,
`error`, `resumed_from_checkpoint`, and `updated_at`, followed by the
design columns of the condition grid. An empty data frame is returned
when no manifest exists.

## See also

[`run_failure_summary()`](https://marcusharrisphd.com/mcsimr/reference/run_failure_summary.md),
[`retry_failed_conditions()`](https://marcusharrisphd.com/mcsimr/reference/retry_failed_conditions.md)

## Examples

``` r
checkpoints <- file.path(tempdir(), "mcsimr-manifest")
spec <- ols_sim_spec(n = c(50, 100), reps = 5, betas = 0.2)
raw <- run_ols_simulation(spec, checkpoint_dir = checkpoints)

run_manifest_path(checkpoints)
#> [1] "/var/folders/0f/799cy7757xs4c0y_f61qh1rw0000gn/T//Rtmpy9vD0c/mcsimr-manifest/run-manifest.csv"
read_run_manifest(checkpoints)
#>   condition_id    status
#> 1            1 completed
#> 2            2 completed
#>                                                                                  checkpoint_file
#> 1 /var/folders/0f/799cy7757xs4c0y_f61qh1rw0000gn/T//Rtmpy9vD0c/mcsimr-manifest/condition_001.rds
#> 2 /var/folders/0f/799cy7757xs4c0y_f61qh1rw0000gn/T//Rtmpy9vD0c/mcsimr-manifest/condition_002.rds
#>            started_at         finished_at duration_seconds attempts n_rows
#> 1 2026-12-18 11:51:46 2026-12-18 11:51:46      0.003838778        1     10
#> 2 2026-12-18 11:51:46 2026-12-18 11:51:46      0.003695011        1     10
#>   error resumed_from_checkpoint          updated_at   n predictor_correlation
#> 1  <NA>                   FALSE 2026-12-18 11:51:46  50                     0
#> 2  <NA>                   FALSE 2026-12-18 11:51:46 100                     0
#>   error_sd
#> 1        1
#> 2        1
unlink(checkpoints, recursive = TRUE)
```
