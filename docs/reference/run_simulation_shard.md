# Run one shard of a simulation study

Runs only the conditions assigned to one shard by
[`condition_shards()`](https://marcusharrisphd.com/mcsimr/reference/condition_shards.md).
Checkpoints and outputs are written to a shard-specific subdirectory,
such as `shard-001-of-004`, so shards can run at the same time without
overwriting each other. Combine the shards afterwards with
[`collect_checkpoint_results()`](https://marcusharrisphd.com/mcsimr/reference/collect_checkpoint_results.md).

## Usage

``` r
run_simulation_shard(
  spec,
  shard_id,
  shards,
  workers = 1L,
  checkpoint_dir = NULL,
  resume = TRUE,
  output_dir = NULL,
  strategy = c("round_robin", "contiguous")
)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

- shard_id:

  One-based identifier of the shard to run.

- shards:

  Number of shards to split the condition grid into.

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

- strategy:

  How conditions are assigned: `"round_robin"` deals conditions out in
  turn, which balances slow and fast conditions; `"contiguous"` keeps
  neighboring conditions together.

## Value

A list of class `"mcsimr_study"` for the conditions in the shard; see
[`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md).

## Examples

``` r
root <- file.path(tempdir(), "mcsimr-shards")
spec <- ols_sim_spec(n = c(50, 100), reps = 5, betas = 0.2)

for (shard in 1:2) {
  run_simulation_shard(spec, shard_id = shard, shards = 2,
                       checkpoint_dir = root)
}
raw <- collect_checkpoint_results(root)
summarize_ols_results(raw)
#>   condition_id   n predictor_correlation error_sd term true_value reps
#> 1            1  50                     0        1   x1        0.2    5
#> 2            2 100                     0        1   x1        0.2    5
#>   mean_estimate        bias relative_bias         mse       rmse coverage
#> 1     0.1395608 -0.06043923   -0.30219616 0.062019533 0.24903721      0.6
#> 2     0.2178156  0.01781558    0.08907789 0.002281856 0.04776877      1.0
#>   rejection_rate power type_i_error mcse_rejection convergence_rate
#> 1            0.4   0.4           NA       0.219089                1
#> 2            0.4   0.4           NA       0.219089                1
#>   mean_runtime_sec
#> 1            2e-04
#> 2            4e-04
unlink(root, recursive = TRUE)
```
