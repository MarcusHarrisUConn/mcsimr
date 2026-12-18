# Fitted-model misspecification presets

`sem_misspecification_presets()` lists the available presets.
`apply_sem_misspecification()` rewrites fitted-model syntax so it
departs from the population model in one specific way, for example by
omitting a cross-loading.
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
applies a preset through its `misspecification` argument.

## Usage

``` r
sem_misspecification_presets()

apply_sem_misspecification(
  fitted_model,
  preset = "none",
  population_model = fitted_model
)
```

## Arguments

- fitted_model:

  lavaan model syntax to modify.

- preset:

  Name of a misspecification preset.

- population_model:

  lavaan population model, used to tell latent from observed variables.

## Value

`sem_misspecification_presets()` returns a data frame with the character
columns `name`, `title`, and `description`.

`apply_sem_misspecification()` returns the modified lavaan syntax as a
character string of length one.

## Details

The presets edit the model syntax line by line. They expect one
statement per line and warn when a preset finds nothing to change.

## Examples

``` r
sem_misspecification_presets()
#>                       name                    title
#> 1                     none      No misspecification
#> 2 omit_residual_covariance Omit residual covariance
#> 3       omit_cross_loading       Omit cross-loading
#> 4     omit_structural_path     Omit structural path
#> 5   omit_factor_covariance   Omit factor covariance
#> 6             omit_loading             Omit loading
#> 7   wrong_factor_structure   Wrong factor structure
#>                                                                           description
#> 1                                                 Fit the analysis model as supplied.
#> 2       Remove the first observed-variable residual covariance from the fitted model.
#> 3                           Remove the first secondary loading from the fitted model.
#> 4                  Remove the first structural regression path from the fitted model.
#> 5                           Remove the first latent covariance from the fitted model.
#> 6       Remove the last loading from the first measurement block in the fitted model.
#> 7 Move the last indicator from the first factor onto the second factor when possible.

preset <- sem_model_preset("two_factor_cfa")
cat(apply_sem_misspecification(
  preset$fitted_model,
  preset = "wrong_factor_structure",
  population_model = preset$population_model
))
#> f1 =~ y1 + y2
#> f2 =~ y4 + y5 + y6 + y3
#> f1 ~~ f2
```
