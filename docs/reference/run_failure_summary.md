# Summarize run status and estimate remaining runtime

`run_failure_summary()` counts conditions by status.
`runtime_estimate_from_manifest()` uses the durations of completed
conditions, for example from a pilot run, to project the time still
needed.

## Usage

``` r
run_failure_summary(manifest)

runtime_estimate_from_manifest(manifest, total_conditions = NULL)
```

## Arguments

- manifest:

  A run manifest data frame from
  [`read_run_manifest()`](https://marcusharrisphd.com/mcsimr/reference/run_manifest_path.md),
  or the path to a checkpoint directory.

- total_conditions:

  Total number of conditions in the full design. Defaults to the number
  of rows in the manifest.

## Value

`run_failure_summary()` returns a data frame with one row per status and
the columns `status`, `conditions`, `attempts`,
`median_duration_seconds`, and `total_duration_seconds`.

`runtime_estimate_from_manifest()` returns a one-row data frame with the
columns `total_conditions`, `completed_conditions`, `failed_conditions`,
`remaining_conditions`, `mean_seconds_per_condition`,
`estimated_seconds_remaining`, and `estimated_finish_at`.

Both return an empty data frame when the manifest is empty.

## Examples

``` r
checkpoints <- file.path(tempdir(), "mcsimr-status")
spec <- ols_sim_spec(n = c(50, 100, 200), reps = 5, betas = 0.2)

# Pilot two of the three conditions, then project the full design
raw <- run_ols_simulation(spec, checkpoint_dir = checkpoints,
                          condition_ids = 1:2)
manifest <- read_run_manifest(checkpoints)
run_failure_summary(manifest)
#>      status conditions attempts median_duration_seconds total_duration_seconds
#> 1 completed          2        2             0.003623009            0.007246017
runtime_estimate_from_manifest(manifest, total_conditions = 3)
#>   total_conditions completed_conditions failed_conditions remaining_conditions
#> 1                3                    2                 0                    1
#>   mean_seconds_per_condition estimated_seconds_remaining
#> 1                0.003623009                 0.003623009
#>          estimated_finish_at
#> 1 2026-12-18 11:51:45.996111
unlink(checkpoints, recursive = TRUE)
```
