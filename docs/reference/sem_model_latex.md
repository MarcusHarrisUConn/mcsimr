# Convert model syntax to LaTeX equations

`sem_model_latex()` converts lavaan model syntax into LaTeX equations
for reports. `spec_equations()` returns the equations for the fitted
model of any simulation specification.

## Usage

``` r
sem_model_latex(model, std_lv = NULL)

spec_equations(spec)
```

## Arguments

- model:

  lavaan model syntax as a single string.

- std_lv:

  How the latent scale is identified. `NULL`, the default, shows the
  syntax as written. `TRUE` adds the latent variances that are fixed to
  1, and `FALSE` fixes the first loading of each factor to 1, as lavaan
  does when the model is fitted. Specifications created by
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
  store equations that use their own `std_lv` setting.

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

## Value

A character vector of LaTeX equation strings without math delimiters.
Syntax that lavaan cannot parse is returned line by line as `\texttt{}`
text so that report generation does not fail.

## Details

The model is parsed with lavaan, and one equation is written for every
dependent variable. An indicator in a measurement statement (`=~`) is
written as a function of its factors, so `f =~ y1 + y2` gives \\y1 =
\lambda\_{y1,f} f + \varepsilon\_{y1}\\ and a matching equation for
`y2`. Regressions (`~`) and intercepts (`~1`) on the same variable are
collected into the same equation. Variances and covariances (`~~`)
follow as separate statements, and they refer to the residual when the
variable is a dependent variable. Fixed numeric values are printed as
numbers and free parameters as symbols. Only statements written in the
syntax are shown, so variances that lavaan adds automatically do not
appear.

## Examples

``` r
sem_model_latex("f =~ y1 + y2 + y3\nf ~ x")
#> [1] "y1 = \\lambda_{y1,f} f + \\varepsilon_{y1}"
#> [2] "y2 = \\lambda_{y2,f} f + \\varepsilon_{y2}"
#> [3] "y3 = \\lambda_{y3,f} f + \\varepsilon_{y3}"
#> [4] "f = \\beta_{f,x} x + \\zeta_{f}"           
sem_model_latex("f =~ 0.7*y1 + 0.8*y2\nf ~~ 1*f\ny1 ~~ 0.51*y1")
#> [1] "y1 = 0.7 f + \\varepsilon_{y1}"         
#> [2] "y2 = 0.8 f + \\varepsilon_{y2}"         
#> [3] "\\mathrm{Var}(f) = 1"                   
#> [4] "\\mathrm{Var}(\\varepsilon_{y1}) = 0.51"
sem_model_latex("f =~ y1 + y2 + y3", std_lv = FALSE)
#> [1] "y1 = f + \\varepsilon_{y1}"                
#> [2] "y2 = \\lambda_{y2,f} f + \\varepsilon_{y2}"
#> [3] "y3 = \\lambda_{y3,f} f + \\varepsilon_{y3}"

spec <- ols_sim_spec(n = 50, reps = 5, betas = c(0.2, 0.3))
spec_equations(spec)
#> [1] "y = \\beta_0 + \\beta_{1}x1 + \\beta_{2}x2 + \\varepsilon"
```
