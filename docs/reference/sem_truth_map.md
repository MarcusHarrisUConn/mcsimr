# Map fitted SEM parameters to their population values

Shows which parameters of the fitted model have an explicit population
value in the population model. Only those parameters are scored for
bias, coverage, and rejection rates, so the table is a quick audit of
what a simulation can and cannot say about parameter recovery.

## Usage

``` r
sem_truth_map(population_model, fitted_model = NULL, std_lv = TRUE)
```

## Arguments

- population_model:

  lavaan model syntax with numeric population values.

- fitted_model:

  lavaan model syntax for the fitted model. Defaults to the population
  model.

- std_lv:

  Whether the fitted model identifies latent variables by fixing their
  variances to one, as in
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

## Value

A data frame with one row per fitted parameter, including the variances
and covariances that lavaan adds automatically, and the columns `lhs`,
`op`, `rhs`, `key` (the three joined by `|`), `free` (whether the fitted
model estimates the parameter; `NA` when no fitted model is given),
`truth_available` (logical), `true_value` (`NA` when no population value
was found), and `truth_note`.

## Details

Parameters that the fitted model fixes, such as marker loadings or the
latent variances under `std_lv = TRUE`, are not estimates and are never
scored. If a fixed value differs from the population value, the
remaining parameters of that latent variable are estimated on a
different scale than their population values.
[`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md)
warns about this.

## Examples

``` r
preset <- sem_model_preset("one_factor_cfa")
sem_truth_map(preset$population_model, preset$fitted_model)
#>   lhs op rhs      key  free truth_available true_value
#> 1   f =~  y1  f|=~|y1  TRUE            TRUE       0.70
#> 2   f =~  y2  f|=~|y2  TRUE            TRUE       0.80
#> 3   f =~  y3  f|=~|y3  TRUE            TRUE       0.90
#> 4   f =~  y4  f|=~|y4  TRUE            TRUE       0.50
#> 5  y1 ~~  y1 y1|~~|y1  TRUE            TRUE       0.51
#> 6  y2 ~~  y2 y2|~~|y2  TRUE            TRUE       0.36
#> 7  y3 ~~  y3 y3|~~|y3  TRUE            TRUE       0.19
#> 8  y4 ~~  y4 y4|~~|y4  TRUE            TRUE       0.75
#> 9   f ~~   f   f|~~|f FALSE            TRUE       1.00
#>                                                                          truth_note
#> 1                                                   explicit population value found
#> 2                                                   explicit population value found
#> 3                                                   explicit population value found
#> 4                                                   explicit population value found
#> 5                                                   explicit population value found
#> 6                                                   explicit population value found
#> 7                                                   explicit population value found
#> 8                                                   explicit population value found
#> 9 fixed in the fitted model; not estimated, so omitted from bias/coverage summaries
```
