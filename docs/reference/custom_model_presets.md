# Ready-made custom simulation templates for advanced models

`custom_model_presets()` lists built-in custom simulation templates for
common methodological research and dissertation topics beyond OLS and
continuous SEM: reliability estimation (coefficient alpha vs. McDonald's
omega), multilevel variance decomposition (Rights & Sterba, 2019),
location-scale regression, and proportional-odds ordinal logistic
regression. `custom_model_preset()` returns one preset together with a
ready-to-run
[`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md)
and editable source code strings for the Shiny workbench.

## Usage

``` r
custom_model_presets()

custom_model_preset(name = "reliability_alpha_omega")
```

## Arguments

- name:

  Preset name, one of the values in the `name` column of
  `custom_model_presets()`.

## Value

`custom_model_presets()` returns a data frame with the character columns
`name`, `title`, and `description`.

`custom_model_preset()` returns a list of class `"mcsimr_custom_preset"`
with `name`, `title`, `description`, `spec` (a
[`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md)
object), and `builder` (character source strings `conditions_code`,
`generate_code`, `analyze_code`, and `truth_code` used by the Shiny
app).

## References

Harris, M. A., & McCoach, D. B. (2025). Classify with caution: An
illustrative example using mixture models and machine learning. *Journal
of Research in Personality*, 116, 104602.
[doi:10.1016/j.jrp.2025.104602](https://doi.org/10.1016/j.jrp.2025.104602)

Rights, J. D., & Sterba, S. K. (2019). Quantifying explained variance in
multilevel models: An integrative framework for defining R-squared
measures. *Psychological Methods*, 24(3), 309-338.
[doi:10.1037/met0000184](https://doi.org/10.1037/met0000184)

## See also

[`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md),
[`sem_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_presets.md),
[`ols_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/ols_model_presets.md)

## Examples

``` r
custom_model_presets()
#>                       name
#> 1  reliability_alpha_omega
#> 2 multilevel_rights_sterba
#> 3           location_scale
#> 4         ordinal_logistic
#> 5               irt_models
#> 6   functional_forms_links
#> 7               irt_vs_sem
#> 8            mixture_vs_ml
#>                                                                                         title
#> 1                                         Reliability: Coefficient alpha vs. McDonald's omega
#> 2                                                Multilevel R-squared (Rights & Sterba, 2019)
#> 3                                             Location-scale regression (heteroscedastic MLE)
#> 4                                             Ordinal logistic regression (proportional odds)
#> 5                                      IRT Suite: 1PL-4PL, GRM, PCM, RSM, NRM, MIRT, and NIRT
#> 6 Functional Forms & Links: Linear vs. Logit / Probit / Exponential / Nonlinear-in-Parameters
#> 7                                            Cross-paradigm: SEM Data to IRT vs. WLSMV vs. ML
#> 8    Cross-model: Mixture Models & Bayesian LCA vs. Machine Learning (Harris & McCoach, 2025)
#>                                                                                                                                                                                                                                                                                                     description
#> 1                                                                                                                                                                                                         Compare Cronbach's alpha and McDonald's omega under tau-equivalent versus congeneric factor loadings.
#> 2                                                                                                                                                                   Estimate a two-level random-intercept and random-slope model via REML and evaluate Rights & Sterba (2019) R-squared variance decomposition.
#> 3                                                                                                                                                                                                       Jointly model both the conditional mean (location) and log residual SD (scale) of a continuous outcome.
#> 4                                                                                                                                                                                                                 Recover proportional-odds slopes under symmetric versus skewed 4-category ordinal thresholds.
#> 5                                                                                                           Simulate and recover 1PL, 2PL, 3PL, 4PL, GRM, PCM, RSM, NRM, 2D MIRT, and nonparametric NIRT parameters alongside marginal reliability, Standard Error of Measurement, EAP trait RMSE, and runtime.
#> 6                                                                         Compare how variables relate across linear OLS, linear-in-parameters polynomial, logistic (logit), probit, cloglog, log-link exponential GLM, log-transformed OLS, and nonlinear-in-parameters exponential models on paired datasets.
#> 7                                                                                                                                                             Compare Marginal Maximum Likelihood 2PL/Graded IRT against categorical SEM (WLSMV) and continuous SEM (ML) on identical simulated item responses.
#> 8 Full 10-method, 8-condition Big Five benchmark of Harris & McCoach (2025): compares LCA, 90/10 LCA, Bayesian Gibbs LCA, 5-Factor Mixture, Complete-Linkage Hierarchical, K-means, K-medians, CART, Conditional Inference Tree, and Evolutionary Tree on Accuracy, PPV, Sensitivity, Specificity, and Runtime.

preset <- custom_model_preset("location_scale")
spec <- preset$spec
spec$reps <- 5L
study <- run_simulation_study(spec)
summary(study)[c("n", "gamma_1", "term", "bias", "coverage")]
#>      n gamma_1    term          bias coverage
#> 1  150     0.0  beta_0  0.0542528224      0.8
#> 2  150     0.0  beta_1 -0.0418357670      0.8
#> 3  150     0.0 gamma_0 -0.0405851334      1.0
#> 4  150     0.0 gamma_1 -0.0745816841      0.8
#> 5  400     0.0  beta_0  0.0005926002      1.0
#> 6  400     0.0  beta_1 -0.0085909019      1.0
#> 7  400     0.0 gamma_0 -0.0197734090      0.6
#> 8  400     0.0 gamma_1 -0.0064935144      0.6
#> 9  150     0.4  beta_0 -0.0156268054      1.0
#> 10 150     0.4  beta_1 -0.0141953430      1.0
#> 11 150     0.4 gamma_0 -0.0180804565      1.0
#> 12 150     0.4 gamma_1  0.0078932790      1.0
#> 13 400     0.4  beta_0 -0.0206688514      1.0
#> 14 400     0.4  beta_1 -0.0063724708      1.0
#> 15 400     0.4 gamma_0 -0.0196222482      1.0
#> 16 400     0.4 gamma_1 -0.0250719021      0.8
```
