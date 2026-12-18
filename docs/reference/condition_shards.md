# Assign simulation conditions to shards

Splits the condition grid into a fixed number of shards so a large
design can be spread across cluster array jobs or several R sessions.
The assignment is deterministic, and every condition keeps its original
`condition_id` (and therefore its random seeds).

## Usage

``` r
condition_shards(spec, shards, strategy = c("round_robin", "contiguous"))
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

- shards:

  Number of shards to split the condition grid into.

- strategy:

  How conditions are assigned: `"round_robin"` deals conditions out in
  turn, which balances slow and fast conditions; `"contiguous"` keeps
  neighboring conditions together.

## Value

The condition grid as a data frame, with the columns `shard_id`,
`shard_label` (such as `"shard-001-of-004"`), and `total_shards` placed
first.

## See also

[`run_simulation_shard()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_shard.md)

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100, 200), reps = 5, betas = 0.2,
                     error_sd = c(1, 2))
condition_shards(spec, shards = 2)
#>   shard_id      shard_label total_shards condition_id   n predictor_correlation
#> 1        1 shard-001-of-002            2            1  50                     0
#> 2        2 shard-002-of-002            2            2 100                     0
#> 3        1 shard-001-of-002            2            3 200                     0
#> 4        2 shard-002-of-002            2            4  50                     0
#> 5        1 shard-001-of-002            2            5 100                     0
#> 6        2 shard-002-of-002            2            6 200                     0
#>   error_sd
#> 1        1
#> 2        1
#> 3        1
#> 4        2
#> 5        2
#> 6        2
```
