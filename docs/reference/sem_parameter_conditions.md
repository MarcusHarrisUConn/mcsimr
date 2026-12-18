# Vary population parameters across SEM simulation conditions

Describes which parameters of the population model take several values.
Each parameter is identified in lavaan's `lhs op rhs` form and paired
with a vector of population values.
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
fully crosses those values with each other and with the other design
factors.

## Usage

``` r
sem_parameter_conditions(
  lhs = character(),
  op = character(),
  rhs = character(),
  values = list(),
  label = NULL,
  group = NULL
)
```

## Arguments

- lhs, op, rhs:

  Character vectors of equal length identifying each parameter. For
  example `lhs = "f"`, `op = "=~"`, `rhs = "y2"` is the loading of `y2`
  on `f`.

- values:

  A list with one numeric vector of population values per parameter.

- label:

  Optional display labels. Defaults to `"lhs op rhs"`.

- group:

  Optional character vector of group names of the same length as `lhs`.
  Parameters that share the same `group` name vary together in lockstep
  as a single experimental factor (and must have the same number of
  values), rather than being crossed into all combinations. For example,
  giving all factor loadings `group = "loading_level"` varies them
  jointly across low, medium, and high levels (3 conditions instead of
  \\3^p\\). When `NULL` (the default), each parameter varies
  independently.

## Value

A data frame with one row per varied parameter and the columns `lhs`,
`op`, `rhs`, `label`, `group`, and `values` (a list column of numeric
vectors). Calling the function with no arguments returns a zero-row data
frame, meaning no parameter is varied.

## Details

Avoid varying a parameter that the fitted model fixes for
identification, such as a latent variance when `std_lv = TRUE` or a
first loading when `std_lv = FALSE`. The other parameters of that latent
variable would then be estimated on a different scale than their
population values.
[`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md)
warns when this happens.

## See also

[`sem_model_parameters()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_parameters.md)
to list the parameters that can be varied.

## Examples

``` r
# Cross two loadings of y2 with two residual variances of y4: four
# combinations
sem_parameter_conditions(
  lhs = c("f", "y4"),
  op = c("=~", "~~"),
  rhs = c("y2", "y4"),
  values = list(c(0.6, 0.8), c(0.6, 0.75))
)
#>   lhs op rhs    label   group    values
#> 1   f =~  y2  f =~ y2 param_1  0.6, 0.8
#> 2  y4 ~~  y4 y4 ~~ y4 param_2 0.6, 0.75
```
