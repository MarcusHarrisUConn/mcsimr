# Item Response Theory (1PL-4PL, GRM, PCM, RSM, NRM, MIRT, and NIRT) curves and information

Computes and visualizes textbook Item Response Theory (IRT) psychometric
functions across the latent trait continuum \\\theta\\ for dichotomous
(**1PL / Rasch**, **2PL**, **3PL**, **4PL**), polytomous (**Graded
Response Model / GRM**, **Partial Credit Model / PCM**, **Rating Scale
Model / RSM**, **Nominal Response Model / NRM**), **2D Multidimensional
IRT (MIRT)**, and **Nonparametric Kernel-Smoothed IRT (NIRT)** without
requiring external IRT packages:

- `irt_information_summary()` returns item probabilities (or category
  response probabilities for polytomous models, 2D surfaces for MIRT,
  and kernel-smoothed curves with 95% pointwise confidence bands for
  NIRT), Fisher Item Information Functions (IIF), Test Information
  Function (TIF), Standard Error of Measurement (\\\text{SEM}(\theta) =
  1 / \sqrt{\text{TIF}(\theta)}\\), Test Characteristic Curve (TCC), and
  population marginal reliability under \\\theta \sim N(0, 1)\\.

- `plot_irt_curves()` plots Item / Category Response Curves (or 2D item
  probability contours for MIRT and kernel confidence bands for NIRT;
  `"icc"`), Item Information Functions (or MDISC vector biplot for MIRT;
  `"iif"`), Test Information and Standard Error of Measurement
  (`"tif_sem"`), the Test Characteristic Curve (`"tcc"`), or all four
  together in a 2x2 psychometric dashboard (`"all"`).

## Usage

``` r
irt_information_summary(
  model = c("2PL", "1PL", "3PL", "4PL", "GRM", "PCM", "RSM", "NRM", "MIRT", "NIRT"),
  a = c(0.8, 1.1, 1.4, 1.7, 2),
  b = c(-1.5, -0.75, 0, 0.75, 1.5),
  c = 0.2,
  d = 0.92,
  thresholds = NULL,
  categories = 5L,
  a2 = NULL,
  bandwidth = 0.45,
  theta = seq(-4, 4, length.out = 201L)
)

plot_irt_curves(
  model = c("2PL", "1PL", "3PL", "4PL", "GRM", "PCM", "RSM", "NRM", "MIRT", "NIRT"),
  a = c(0.8, 1.1, 1.4, 1.7, 2),
  b = c(-1.5, -0.75, 0, 0.75, 1.5),
  c = 0.2,
  d = 0.92,
  thresholds = NULL,
  categories = 5L,
  a2 = NULL,
  bandwidth = 0.45,
  type = c("all", "icc", "iif", "tif_sem", "tcc"),
  item = 1L,
  theta = seq(-4, 4, length.out = 201L),
  path = NULL,
  width = 980,
  height = 720
)
```

## Arguments

- model:

  IRT model family: `"2PL"`, `"1PL"`, `"3PL"`, `"4PL"`, `"GRM"` (Graded
  Response Model), `"PCM"` (Partial Credit Model), `"RSM"` (Rating Scale
  Model), `"NRM"` (Nominal Response Model), `"MIRT"` (2D compensatory
  multidimensional 2PL), or `"NIRT"` (nonparametric kernel-smoothed
  IRT).

- a:

  Numeric vector of item discrimination parameters (positive). For
  `"1PL"`, `"PCM"`, and `"RSM"`, all items share `a[1]`. For `"MIRT"`,
  `a` supplies item multidimensional discrimination (or dimension-1
  slopes when `a2` is provided).

- b:

  Numeric vector of item difficulty / location parameters.

- c:

  Numeric vector of lower-asymptote (pseudo-guessing) parameters in
  `[0, 0.49]` used for `"3PL"` and `"4PL"` (recycled to the number of
  items; ignored for other models).

- d:

  Numeric vector of upper-asymptote (slipping / inattention ceiling)
  parameters in `(c, 1]` used for `"4PL"` (default `0.92`; ignored for
  other models).

- thresholds:

  Optional category thresholds / step difficulties for `"GRM"`, `"PCM"`,
  or `"RSM"`, either a numeric vector of length `categories - 1` or a
  matrix with one row per item and `categories - 1` columns.

- categories:

  Integer number of response categories for polytomous models (`"GRM"`,
  `"PCM"`, `"RSM"`, `"NRM"`; at least 3; default `5L`).

- a2:

  Optional numeric vector of dimension-2 discrimination slopes for
  `"MIRT"`. When `NULL`, items are distributed across angles in the
  \\(\theta_1, \theta_2)\\ plane with \\\text{MDISC}\_j = a_j\\.

- bandwidth:

  Positive Gaussian kernel bandwidth for `"NIRT"` (default `0.45`).

- theta:

  Numeric grid of latent trait values (default 201 points from `-4` to
  `4`).

- type:

  Which psychometric curve(s) to draw in `plot_irt_curves()`: `"all"`
  (2x2 dashboard), `"icc"` (Item / Category Response Curves), `"iif"`
  (Item Information Functions / MIRT MDISC biplot), `"tif_sem"` (Test
  Information & Standard Error of Measurement), or `"tcc"` (Test
  Characteristic Curve).

- item:

  Integer focal item index displayed for polytomous Category Response
  Curves, MIRT 2D item contour, and NIRT 95% confidence band (default
  `1L`).

- path:

  Optional PNG file path to write instead of drawing on the current
  graphics device.

- width, height:

  PNG dimensions in pixels when `path` is provided.

## Value

`irt_information_summary()` returns a list with `model`, `n_items`,
`categories`, `a`, `b`, `c`, `d`, `thresholds`, `theta`, `item_prob`,
`iif`, `tif`, `sem`, `tcc`, `marginal_reliability`, `peak_theta`,
`peak_tif`, `min_sem`, plus model-specific details (`nrm`, `mirt`,
`nirt`) when applicable.

`plot_irt_curves()` returns `path`, invisibly (`NULL` when drawn on the
current graphics device).

## References

Andrich, D. (1978). A rating formulation for ordered response
categories. *Psychometrika*, 43(4), 561-573.

Baker, F. B., & Kim, S.-H. (2004). *Item Response Theory: Parameter
Estimation Techniques* (second ed.). Marcel Dekker.

Barton, M. A., & Lord, F. M. (1981). An upper asymptote for the
three-parameter logistic item-response model. *ETS Research Report
Series*, 1981(1), i-8.

Bock, R. D. (1972). Estimating item parameters and latent ability when
responses are scored in two or more nominal categories. *Psychometrika*,
37(1), 29-51.

Masters, G. N. (1982). A Rasch model for partial credit scoring.
*Psychometrika*, 47(2), 149-174.

Ramsay, J. O. (1991). Kernel smoothing approaches to nonparametric item
characteristic curve estimation. *Psychometrika*, 56(4), 611-630.

Reckase, M. D. (2009). *Multidimensional Item Response Theory*.
Springer.

Samejima, F. (1969). Estimation of latent ability using a response
pattern of graded scores. *Psychometrika Monograph Supplement*, 34(4,
Pt. 2), 1-100.

## See also

[`plot_sem_diagram()`](https://marcusharrisphd.com/mcsimr/reference/plot_sem_diagram.md),
[`plot_model_diagram()`](https://marcusharrisphd.com/mcsimr/reference/plot_sem_diagram.md),
[`custom_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md)

## Examples

``` r
info <- irt_information_summary(
  model = "4PL",
  a = c(0.9, 1.2, 1.5, 1.8, 1.1),
  b = c(-1.5, -0.7, 0.0, 0.8, 1.5),
  c = 0.20,
  d = 0.92
)
info$marginal_reliability
#> [1] 0.3709179

plot_irt_curves(model = "2PL", type = "tif_sem")

plot_irt_curves(model = "PCM", categories = 5L, type = "icc")

plot_irt_curves(model = "MIRT", type = "iif")
```
