# Build the crossed condition grid for an SEM simulation

Build the crossed condition grid for an SEM simulation

## Usage

``` r
sem_condition_grid(spec)
```

## Arguments

- spec:

  A simulation specification created by
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

## Value

A data frame with one row per simulation condition and the columns
`condition_id`, `n`, `estimator`, `missing_rate`, `missing_mechanism`,
`skewness`, `kurtosis`, and `parameter_conditions` (a readable label of
the varied parameter values, or `"none"`). One further column,
`param_1`, `param_2`, ..., is added for each varied population
parameter.

## See also

[`sem_design_summary()`](https://marcusharrisphd.com/mcsimr/reference/sem_design_summary.md),
[`condition_shards()`](https://marcusharrisphd.com/mcsimr/reference/condition_shards.md)

## Examples

``` r
preset <- sem_model_preset("one_factor_cfa")
spec <- sem_sim_spec(
  preset$population_model,
  preset$fitted_model,
  n = c(100, 200),
  reps = 10,
  parameter_conditions = preset$parameter_conditions
)
sem_condition_grid(spec)
#>   condition_id   n estimator missing_rate missing_mechanism skewness kurtosis
#> 1            1 100        ML            0              mcar        0        0
#> 2            2 100        ML            0              mcar        0        0
#> 3            3 100        ML            0              mcar        0        0
#> 4            4 100        ML            0              mcar        0        0
#> 5            5 200        ML            0              mcar        0        0
#> 6            6 200        ML            0              mcar        0        0
#> 7            7 200        ML            0              mcar        0        0
#> 8            8 200        ML            0              mcar        0        0
#>             parameter_conditions param_1 param_2
#> 1  f =~ y2 = 0.6; y4 ~~ y4 = 0.6     0.6    0.60
#> 2  f =~ y2 = 0.8; y4 ~~ y4 = 0.6     0.8    0.60
#> 3 f =~ y2 = 0.6; y4 ~~ y4 = 0.75     0.6    0.75
#> 4 f =~ y2 = 0.8; y4 ~~ y4 = 0.75     0.8    0.75
#> 5  f =~ y2 = 0.6; y4 ~~ y4 = 0.6     0.6    0.60
#> 6  f =~ y2 = 0.8; y4 ~~ y4 = 0.6     0.8    0.60
#> 7 f =~ y2 = 0.6; y4 ~~ y4 = 0.75     0.6    0.75
#> 8 f =~ y2 = 0.8; y4 ~~ y4 = 0.75     0.8    0.75
```
