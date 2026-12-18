# Rerun the failed conditions of a checkpointed simulation

Reads the run manifest in `checkpoint_dir`, reruns every condition
marked `"failed"`, and updates the checkpoints and the manifest.

## Usage

``` r
retry_failed_conditions(
  spec,
  checkpoint_dir,
  workers = 1L,
  condition_ids = NULL
)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

- checkpoint_dir:

  Checkpoint directory used for the original run.

- workers:

  Number of local parallel workers. Values above 1 start a socket
  cluster with
  [`parallel::makeCluster()`](https://rdrr.io/r/parallel/makeCluster.html)
  that is reused across conditions and stopped when the run ends. See
  [`available_cores()`](https://marcusharrisphd.com/mcsimr/reference/available_cores.md).

- condition_ids:

  Optional subset of failed condition identifiers to retry.

## Value

A data frame of raw results for the conditions that succeeded on retry,
in the format described in
[`run_ols_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md).
When no condition needed a retry, or none succeeded, an empty data frame
is returned invisibly.

## Examples

``` r
checkpoints <- file.path(tempdir(), "mcsimr-retry")
spec <- ols_sim_spec(n = c(50, 100), reps = 5, betas = 0.2)
raw <- run_ols_simulation(spec, checkpoint_dir = checkpoints)

# Nothing failed, so there is nothing to retry
retry_failed_conditions(spec, checkpoint_dir = checkpoints)
unlink(checkpoints, recursive = TRUE)
```
