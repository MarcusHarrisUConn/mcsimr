# Functional Form & Link Function Comparison Visuals and Simulation Preset

Visualizes and compares how predictor(s) \\X\\ and outcome \\Y\\ relate
across linear-in-parameters models (identity-link OLS, quadratic
polynomial OLS), generalized linear link-function models (logistic /
linear in the logit, probit, complementary log-log, and log-link
exponential GLM), log-transformed OLS, and truly nonlinear-in-parameters
exponential saturation models.

## Usage

``` r
plot_functional_forms(
  dgm = c("logit", "probit", "exponential", "nonlinear_exp", "quadratic", "linear"),
  beta0 = 0,
  beta1 = 1.2,
  beta2 = 0.5,
  methods = NULL,
  path = NULL,
  width = 980,
  height = 520
)
```

## Arguments

- dgm:

  True data-generating functional form / link relationship: `"logit"`
  (Bernoulli linear-in-the-logit), `"probit"` (Bernoulli probit link),
  `"exponential"` (positive log-link exponential GLM, \\\log E\[Y \mid
  X\] = \beta_0 + \beta_1 X\\), `"nonlinear_exp"` (truly
  nonlinear-in-parameters asymptotic saturation, \\E\[Y \mid X\] =
  \beta_0 + \alpha(1 - \exp(-\gamma X))\\), `"quadratic"`
  (linear-in-parameters curvilinear \\\beta_0 + \beta_1 X + \beta_2
  X^2\\), or `"linear"` (Gaussian identity link).

- beta0:

  Intercept / baseline parameter (default `0.0`).

- beta1:

  Focal slope or rate parameter (default `1.2` for logit/probit, or
  user-supplied numeric value; for `"nonlinear_exp"`, controls rate
  \\\gamma \> 0\\).

- beta2:

  Curvature / asymptote parameter: quadratic coefficient \\\beta_2\\ for
  `"quadratic"` (default `0.40`), or upper asymptote \\\alpha\\ for
  `"nonlinear_exp"` (default `3.0`).

- methods:

  Character vector of competing fitted functional forms to overlay: any
  subset of `"Linear_OLS"`, `"Quadratic_OLS"`, `"Logistic_Logit"`,
  `"Probit_Link"`, `"Cloglog_Link"`, `"LogLink_Exp_GLM"`,
  `"LogTransformed_OLS"`, and `"Nonlinear_Exp_NLS"`. When `NULL`,
  selects the most informative competing models for `dgm`.

- path:

  Optional PNG file path to write instead of drawing on the current
  graphics device.

- width, height:

  PNG dimensions in pixels when `path` is provided.

## Value

A list (invisibly) containing `dgm`, `true_ame`, `x`, `mu_true`,
`dmu_true`, and `path`.

## Details

`plot_functional_forms()` draws a two-panel diagnostic figure comparing
the true data-generating conditional mean curve \\E\[Y \mid X\]\\ and
its exact marginal effect curve \\dE\[Y \mid X\] / dX\\ against
population projections of competing functional forms on the same
predictor distribution.

## See also

[`custom_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md),
[`plot_irt_curves()`](https://marcusharrisphd.com/mcsimr/reference/irt_information_summary.md),
[`plot_model_diagram()`](https://marcusharrisphd.com/mcsimr/reference/plot_sem_diagram.md)

## Examples

``` r
plot_functional_forms(dgm = "logit", beta0 = -0.3, beta1 = 1.4)

plot_functional_forms(dgm = "exponential", beta0 = 0.5, beta1 = 0.6)

plot_functional_forms(dgm = "nonlinear_exp", beta0 = 0.2, beta1 = 0.9, beta2 = 3.0)
```
