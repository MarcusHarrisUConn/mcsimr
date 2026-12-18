# Count the CPU cores available for simulation workers

A thin wrapper around
[`parallelly::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html)
that leaves some cores free for other work. It respects container,
scheduler, and `R CMD check` core limits, so it is a safer default for
`workers` than
[`parallel::detectCores()`](https://rdrr.io/r/parallel/detectCores.html).

## Usage

``` r
available_cores(reserve = 1L)
```

## Arguments

- reserve:

  Number of CPU cores to keep free for other work.

## Value

A single integer of at least 1: the number of cores that can be passed
as `workers` to the `run_*()` functions.

## Examples

``` r
available_cores()
#> [1] 17
available_cores(reserve = 2)
#> [1] 16
```
