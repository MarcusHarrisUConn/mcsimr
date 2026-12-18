# Ready-made SEM population and analysis models

`sem_model_presets()` lists the built-in starting points and
`sem_model_preset()` returns one of them: confirmatory factor models, a
latent structural regression, latent mediation, a latent growth model,
and the political democracy model of Bollen (1989).

## Usage

``` r
sem_model_presets()

sem_model_preset(name = "one_factor_cfa")
```

## Arguments

- name:

  Preset name, one of the values in the `name` column of
  `sem_model_presets()`.

## Value

`sem_model_presets()` returns a data frame with the character columns
`name`, `title`, and `description`.

`sem_model_preset()` returns a list with the elements `name`, `title`,
`description`, `population_model` and `fitted_model` (lavaan syntax),
`std_lv` (the latent-variable identification that matches the scale of
the population values; pass it to
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)),
`parameter_conditions` (a suggested set of varied parameters; see
[`sem_parameter_conditions()`](https://marcusharrisphd.com/mcsimr/reference/sem_parameter_conditions.md)),
and `builder` (text fields used by the Shiny app's model builder).

## References

Bollen, K. A. (1989). *Structural Equations with Latent Variables*.
Wiley.
[doi:10.1002/9781118619179](https://doi.org/10.1002/9781118619179)

## Examples

``` r
sem_model_presets()
#>                             name
#> 1                 one_factor_cfa
#> 2                    ordinal_cfa
#> 3                 two_factor_cfa
#> 4          structural_regression
#> 5               latent_mediation
#> 6                  latent_growth
#> 7 longitudinal_growth_comparison
#> 8     bollen_political_democracy
#>                                                                        title
#> 1                                                             One-factor CFA
#> 2                                             Ordinal CFA (5-category WLSMV)
#> 3                                                             Two-factor CFA
#> 4                                               Latent structural regression
#> 5                                                           Latent mediation
#> 6                                                        Latent growth model
#> 7 Longitudinal growth comparison (Linear vs. Quadratic vs. Spline vs. Basis)
#> 8                                                 Bollen political democracy
#>                                                                                                                                    description
#> 1                                                     A single latent factor measured by four indicators with standardized residual variances.
#> 2                                          A single latent factor measured by four 5-point ordered categorical Likert items fitted with WLSMV.
#> 3                                                                            Two correlated latent factors, each measured by three indicators.
#> 4                                                                                      Two latent variables with a structural regression path.
#> 5                                                                            Three latent variables with indirect and direct structural paths.
#> 6                                                                            A four-wave linear growth model with intercept and slope factors.
#> 7 A five-wave nonlinear growth population model comparing Linear, Quadratic, Piecewise Spline, and Latent Basis specifications on paired data.
#> 8                                                                                     The classic Political Democracy SEM example from lavaan.

preset <- sem_model_preset("latent_mediation")
cat(preset$population_model)
#> x =~ 0.80*x1 + 0.75*x2 + 0.70*x3
#> m =~ 0.75*m1 + 0.80*m2 + 0.70*m3
#> y =~ 0.70*y1 + 0.80*y2 + 0.75*y3
#> m ~ 0.40*x
#> y ~ 0.35*m + 0.20*x
#> x ~~ 1*x
#> m ~~ 1*m
#> y ~~ 1*y
#> x1 ~~ 0.36*x1
#> x2 ~~ 0.4375*x2
#> x3 ~~ 0.51*x3
#> m1 ~~ 0.4375*m1
#> m2 ~~ 0.36*m2
#> m3 ~~ 0.51*m3
#> y1 ~~ 0.51*y1
#> y2 ~~ 0.36*y2
#> y3 ~~ 0.4375*y3
cat(preset$fitted_model)
#> x =~ x1 + x2 + x3
#> m =~ m1 + m2 + m3
#> y =~ y1 + y2 + y3
#> m ~ x
#> y ~ m + x
```
