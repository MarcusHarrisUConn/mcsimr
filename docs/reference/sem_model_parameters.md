# List the parameters of a lavaan model

Parses lavaan syntax and returns its parameters, which is useful for
finding the `lhs`, `op`, and `rhs` values needed by
[`sem_parameter_conditions()`](https://marcusharrisphd.com/mcsimr/reference/sem_parameter_conditions.md).

## Usage

``` r
sem_model_parameters(
  model,
  operators = c("=~", "~", "~~", "~1"),
  include_fixed = TRUE
)
```

## Arguments

- model:

  lavaan model syntax as a single string.

- operators:

  lavaan operators to keep.

- include_fixed:

  Whether parameters fixed to a value in the syntax are returned.
  Population models usually fix every parameter.

## Value

A data frame with one row per parameter and the columns `lhs`, `op`,
`rhs`, `label`, `value` (the value given in the syntax, otherwise `NA`),
and `free` (logical).

## Examples

``` r
preset <- sem_model_preset("one_factor_cfa")
sem_model_parameters(preset$population_model)
#>   lhs op rhs    label value  free
#> 1   f =~  y1  f =~ y1  0.70 FALSE
#> 2   f =~  y2  f =~ y2  0.80 FALSE
#> 3   f =~  y3  f =~ y3  0.90 FALSE
#> 4   f =~  y4  f =~ y4  0.50 FALSE
#> 5   f ~~   f   f ~~ f  1.00 FALSE
#> 6  y1 ~~  y1 y1 ~~ y1  0.51 FALSE
#> 7  y2 ~~  y2 y2 ~~ y2  0.36 FALSE
#> 8  y3 ~~  y3 y3 ~~ y3  0.19 FALSE
#> 9  y4 ~~  y4 y4 ~~ y4  0.75 FALSE
sem_model_parameters(preset$fitted_model, operators = "=~")
#>   lhs op rhs   label value free
#> 1   f =~  y1 f =~ y1    NA TRUE
#> 2   f =~  y2 f =~ y2    NA TRUE
#> 3   f =~  y3 f =~ y3    NA TRUE
#> 4   f =~  y4 f =~ y4    NA TRUE
```
