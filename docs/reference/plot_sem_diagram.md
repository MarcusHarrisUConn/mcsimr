# Visual path and conceptual diagrams for simulation models

Draws clean, publication-ready diagrams of statistical models directly
from a `lavaan` syntax string or an `mcsimr` simulation specification:

- `plot_sem_diagram()` draws a textbook structural equation model (SEM)
  path diagram with latent factor ovals, observed indicator rectangles,
  measurement loading arrows, structural regressions, curved factor
  correlation arcs, residual error nodes, and curved correlated residual
  arcs (highlighting pairs omitted from a competing fitted model as
  dashed crimson arcs).

- `plot_model_diagram()` dispatches automatically for
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md),
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md),
  and
  [`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md)
  objects, visualizing SEM path models, OLS regression paths with
  collinearity arcs, or custom model structures.

## Usage

``` r
plot_sem_diagram(
  model,
  title = "SEM Path Diagram",
  fitted_model = NULL,
  show_values = TRUE,
  path = NULL,
  width = 950,
  height = 600
)

plot_model_diagram(
  spec,
  model_name = NULL,
  title = NULL,
  path = NULL,
  width = 950,
  height = 600
)
```

## Arguments

- model:

  Either a `lavaan` model syntax string or an `mcsimr_sem_spec` object.

- title:

  Optional plot title.

- fitted_model:

  Optional `lavaan` syntax string of a fitted model. When supplied to
  `plot_sem_diagram()`, correlated residuals present in `model` but
  omitted from `fitted_model` are highlighted as dashed crimson arcs.

- show_values:

  Logical; whether to display parameter values or equality labels on
  paths and arcs.

- path:

  Optional PNG file path to write instead of drawing on the current
  graphics device.

- width, height:

  PNG dimensions in pixels when `path` is provided.

- spec:

  An `mcsimr` simulation specification created by
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md),
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md),
  or
  [`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md).

- model_name:

  Optional character string for
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
  objects: `"population"` (default) draws the population model,
  `"fitted"` draws the baseline fitted model, or pass the name of any
  competing model in `spec$fitted_models`.

## Value

`path`, invisibly (`NULL` when drawn on the current graphics device).

## See also

[`plot_irt_curves()`](https://marcusharrisphd.com/mcsimr/reference/irt_information_summary.md),
[`spec_equations()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_latex.md),
[`sem_model_latex()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_latex.md)

## Examples

``` r
preset <- sem_model_preset("two_factor_cfa")
plot_sem_diagram(preset$population_model, fitted_model = preset$fitted_model)


ols_sp <- ols_sim_spec(
  n = 150, reps = 20, betas = c(0.35, 0.25, 0.0),
  predictor_correlation = 0.45, fitted_formula = "y ~ x1 + x3"
)
plot_model_diagram(ols_sp)
```
