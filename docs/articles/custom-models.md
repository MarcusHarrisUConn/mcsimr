# Ordinal SEM and Custom Statistical Models

Methodological research and dissertations often move beyond linear
regression and continuous normal structural equation models. Studies
routinely evaluate ordinal Likert indicators, reliability coefficients
(Cronbach’s alpha versus McDonald’s omega), multilevel variance
decomposition such as the Rights and Sterba (2019) \\R^2\\ framework,
location-scale models, proportional-odds regression, or specialized
estimators implemented in external R packages.

`mcsimr` supports these designs in two ways:

1.  **Ordinal and categorical SEM** built directly into
    [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
    and `lavaan`, with automatic threshold discretization and
    categorical estimators such as `WLSMV` and `DWLS`.
2.  **A general-purpose simulation engine**,
    [`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md),
    that wraps any user-defined R data generator and model estimator in
    the same deterministic seeding, parallel execution, checkpointing,
    sharding, Morris, White, and Crowther (2019) performance metrics,
    APA reporting, and Quarto export pipeline.

``` r

library(mcsimr)
```

## Ordinal and categorical SEM

When observed indicators are ordered categories (such as 4- or 5-point
Likert items), pass `ordered = TRUE` (all observed indicators) or a
character vector of specific indicator names to
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).
By default `ordered_categories` cuts the latent continuous response at
equal-probability standard normal quantiles; you can also supply exact
cutpoints with `ordered_thresholds`.

The built-in `"ordinal_cfa"` preset configures a five-category
one-factor CFA estimated with `WLSMV`.

``` r

ord_preset <- sem_model_preset("ordinal_cfa")
ord_spec <- sem_sim_spec(
  population_model = ord_preset$population_model,
  fitted_model = ord_preset$fitted_model,
  n = c(150, 300),
  reps = 15,
  estimator = "WLSMV",
  ordered = TRUE,
  ordered_categories = 5,
  std_lv = TRUE,
  seed = 20260608
)

ord_study <- run_simulation_study(ord_spec)
summary(ord_study)[
  summary(ord_study)$term %in% c("f =~ y1", "f =~ y2", "f =~ y3"),
  c("n", "term", "true_value", "mean_estimate", "bias", "coverage", "convergence_rate")
]
#>     n    term true_value mean_estimate          bias  coverage convergence_rate
#> 1 150 f =~ y1       0.70     0.6818720 -0.0181279641 1.0000000                1
#> 3 150 f =~ y2       0.80     0.8016494  0.0016493542 1.0000000                1
#> 5 150 f =~ y3       0.85     0.8502486  0.0002486281 0.9333333                1
#> 2 300 f =~ y1       0.70     0.6832606 -0.0167394090 1.0000000                1
#> 4 300 f =~ y2       0.80     0.7994066 -0.0005934236 0.9333333                1
#> 6 300 f =~ y3       0.85     0.8527871  0.0027871331 0.8666667                1
```

If you pair `ordered` indicators with a continuous estimator such as
`"ML"`,
[`sem_design_warnings()`](https://marcusharrisphd.com/mcsimr/reference/sem_design_summary.md)
and
[`validate_simulation_design()`](https://marcusharrisphd.com/mcsimr/reference/validate_simulation_design.md)
alert you so that an intended robustness comparison is explicit rather
than accidental.

## Universal custom simulations with `custom_sim_spec()`

Any statistical model that can be generated and fitted in R can run
inside `mcsimr` through
[`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md).
You supply four pieces:

- `conditions`: a named list of factor vectors (crossed automatically
  into a condition grid) or an explicit `data.frame` of conditions.
- `generate`: `function(condition)` returning one simulated dataset for
  a single-row condition data frame.
- `analyze`: `function(data, condition)` returning either:
  - a named numeric vector of parameter estimates (for bias, empirical
    SE, relative bias, and RMSE), or
  - a data frame with columns `term` and `estimate`, plus optional
    `std_error`, `p_value`, `conf_low`, `conf_high`, `converged`, and
    `true_value`. When `std_error` is returned without explicit
    confidence limits or p-values, `mcsimr` computes normal-theory Wald
    intervals and two-sided p-values at level `1 - alpha` automatically.
- `truth`: `NULL` (when no population truth exists or truth is supplied
  per replication), a named numeric vector, or `function(condition)`
  returning a named numeric vector of true parameter values.

Every replication receives an independent deterministic seed derived
from the base seed, condition ID, and replication ID, so results are
identical across sequential runs, parallel PSOCK clusters, resumed
checkpoints, and HPC shards.

## Built-in dissertation templates

[`custom_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md)
ships four self-contained templates that run with base R and `lavaan`
alone (no extra packages required).

``` r

custom_model_presets()[c("name", "title")]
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
```

### 1. Reliability: Coefficient alpha vs. McDonald’s omega

Coefficient alpha equals true composite reliability only under essential
tau-equivalence (equal factor loadings). Under congeneric loadings,
alpha systematically underestimates reliability while McDonald’s total
omega remains consistent.

``` r

rel_spec <- custom_model_preset("reliability_alpha_omega")$spec
rel_spec$reps <- 20L
rel_study <- run_simulation_study(rel_spec)

summary(rel_study)[
  ,
  c("n", "loading_pattern", "term", "true_value", "mean_estimate", "bias", "rmse")
]
#>     n loading_pattern  term true_value mean_estimate          bias       rmse
#> 1 100  tau_equivalent alpha  0.8372093     0.8321318 -0.0050775389 0.03025299
#> 2 100  tau_equivalent omega  0.8372093     0.8342977 -0.0029115745 0.02938085
#> 3 300  tau_equivalent alpha  0.8372093     0.8366716 -0.0005377460 0.01057675
#> 4 300  tau_equivalent omega  0.8372093     0.8375874  0.0003780975 0.01047745
#> 5 100      congeneric alpha  0.7387707     0.7085030 -0.0302677077 0.06000137
#> 6 100      congeneric omega  0.7387707     0.7560310  0.0172603430 0.03861075
#> 7 300      congeneric alpha  0.7387707     0.6807009 -0.0580697661 0.07386724
#> 8 300      congeneric omega  0.7387707     0.7228578 -0.0159129053 0.03572997
```

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) works
automatically on custom studies, choosing `n` or the primary numeric
design factor as the horizontal axis and splitting crossed conditions
into labeled curves.

``` r

plot(rel_study, metric = "bias")
```

![](custom-models_files/figure-html/plot-reliability-1.png)

### 2. Multilevel variance decomposition: Rights and Sterba (2019) \\R^2\\

Rights and Sterba (2019) decompose total outcome variance in two-level
models into variance explained by level-1 predictors via fixed slopes
(\\R^{2(f_1)}\_t\\), level-2 predictors via fixed slopes
(\\R^{2(f_2)}\_t\\), all fixed slopes combined (\\R^{2(f)}\_t\\), random
slope variation (\\R^{2(v)}\_t\\), cluster-specific random intercepts
(\\R^{2(m)}\_t\\), and total explained variance (\\R^{2(fvm)}\_t\\).

The `"multilevel_rights_sterba"` template generates clustered two-level
data with random intercepts and random slopes, estimates variance
components via exact profile REML, and evaluates recovery of all six
Rights and Sterba measures across cluster counts (`n_clusters`), cluster
sizes (`cluster_size`), and random-slope variance (`tau11`).

``` r

mlm_spec <- custom_model_preset("multilevel_rights_sterba")$spec
mlm_spec$conditions <- mlm_spec$conditions[
  mlm_spec$conditions$cluster_size == 15 & mlm_spec$conditions$tau11 == 0.20,
  ,
  drop = FALSE
]
mlm_spec$conditions$condition_id <- seq_len(nrow(mlm_spec$conditions))
mlm_spec$reps <- 12L

mlm_study <- run_simulation_study(mlm_spec)
summary(mlm_study)[
  mlm_study$summary$term %in% c("r2_f1", "r2_f2", "r2_v", "r2_m", "r2_fvm"),
  c("n_clusters", "term", "true_value", "mean_estimate", "bias", "rmse")
]
#>    n_clusters   term true_value mean_estimate          bias       rmse
#> 2          30  r2_f1 0.15527950    0.15578539  0.0005058882 0.03809013
#> 3          30  r2_f2 0.09937888    0.11494272  0.0155638380 0.06558235
#> 4          30 r2_fvm 0.56521739    0.58362427  0.0184068753 0.03848477
#> 5          30   r2_m 0.18633540    0.18368984 -0.0026455635 0.05195196
#> 6          30   r2_v 0.12422360    0.12920632  0.0049827126 0.05143220
#> 8          80  r2_f1 0.15527950    0.15337609 -0.0019034172 0.03464650
#> 9          80  r2_f2 0.09937888    0.09382187 -0.0055570092 0.03245101
#> 10         80 r2_fvm 0.56521739    0.55211237 -0.0131050163 0.03477163
#> 11         80   r2_m 0.18633540    0.18738838  0.0010529749 0.03083953
#> 12         80   r2_v 0.12422360    0.11752604 -0.0066975648 0.02733758
```

### 3. Location-scale regression

Location-scale models allow predictors to influence both the conditional
mean (location) and the conditional log standard deviation (scale). The
`"location_scale"` template fits joint maximum likelihood estimates with
Hessian-based standard errors, so bias, empirical SE, model-based SE,
confidence-interval coverage, and power are all evaluated together.

``` r

ls_spec <- custom_model_preset("location_scale")$spec
ls_spec$conditions <- ls_spec$conditions[
  ls_spec$conditions$gamma_1 == 0.4,
  ,
  drop = FALSE
]
ls_spec$conditions$condition_id <- seq_len(nrow(ls_spec$conditions))
ls_spec$reps <- 15L

ls_study <- run_simulation_study(ls_spec)
summary(
  ls_study,
  metrics = c("bias", "empirical_se", "coverage", "power")
)[, c("n", "term", "true_value", "bias", "empirical_se", "coverage", "power")]
#>     n    term true_value         bias empirical_se  coverage power
#> 1 150  beta_0        1.0  0.010665029   0.08535955 0.9333333     1
#> 2 150  beta_1        0.5 -0.018417921   0.05907041 1.0000000     1
#> 3 150 gamma_0        0.0 -0.025087441   0.06052747 0.9333333    NA
#> 4 150 gamma_1        0.4 -0.020526728   0.08772441 0.8666667     1
#> 5 400  beta_0        1.0 -0.001635128   0.04135305 1.0000000     1
#> 6 400  beta_1        0.5 -0.001036515   0.03942128 1.0000000     1
#> 7 400 gamma_0        0.0  0.003647237   0.04074375 0.8666667    NA
#> 8 400 gamma_1        0.4  0.003146060   0.05023348 0.9333333     1
```

### 4. Ordinal logistic (proportional-odds) regression

The `"ordinal_logistic"` template evaluates proportional-odds cumulative
logit estimation across symmetric and skewed category thresholds.

``` r

olog_spec <- custom_model_preset("ordinal_logistic")$spec
olog_spec$conditions <- olog_spec$conditions[
  olog_spec$conditions$n == 200,
  ,
  drop = FALSE
]
olog_spec$conditions$condition_id <- seq_len(nrow(olog_spec$conditions))
olog_spec$reps <- 15L

olog_study <- run_simulation_study(olog_spec)
summary(olog_study)[
  ,
  c("thresholds", "term", "true_value", "bias", "rmse", "coverage", "power")
]
#>   thresholds   term true_value         bias      rmse  coverage     power
#> 1  symmetric beta_1        0.6 -0.015838979 0.1967104 0.8000000 0.9333333
#> 2  symmetric beta_2       -0.3 -0.044030772 0.1574171 0.9333333 0.6666667
#> 3     skewed beta_1        0.6  0.006239097 0.1134277 1.0000000 1.0000000
#> 4     skewed beta_2       -0.3  0.033166464 0.1151732 1.0000000 0.4000000
```

### 5. Full 10-model Item Response Theory suite (1PL–4PL, GRM, PCM, RSM, NRM, MIRT, NIRT)

For psychometric researchers designing Item Response Theory simulations,
`mcsimr` includes the `"irt_models"` preset together with
[`irt_information_summary()`](https://marcusharrisphd.com/mcsimr/reference/irt_information_summary.md)
and
[`plot_irt_curves()`](https://marcusharrisphd.com/mcsimr/reference/irt_information_summary.md).
Without requiring external IRT packages, you can visualize dichotomous
(**1PL / Rasch**, **2PL**, **3PL** with pseudo-guessing \\c\\, **4PL**
with guessing \\c\\ and upper slipping \\d\\), polytomous (**GRM**,
**PCM**, **RSM**, **NRM**), **2D Multidimensional IRT (MIRT)** contours
and MDISC biplots, and **Nonparametric Kernel-Smoothed IRT (NIRT)**
curves alongside Item Information Functions (IIF), Test Information
overlaid with **Standard Error of Measurement** (\\\text{SEM}(\theta) =
1 / \sqrt{\text{TIF}(\theta)}\\), and Test Characteristic Curves (TCC):

``` r

plot_irt_curves(model = "4PL", c = 0.20, d = 0.92, type = "tif_sem")
```

![](custom-models_files/figure-html/preset-irt-suite-1.png)

``` r

plot_irt_curves(model = "PCM", categories = 5L, type = "icc")
```

![](custom-models_files/figure-html/preset-irt-suite-2.png)

``` r

plot_irt_curves(model = "MIRT", type = "iif")
```

![](custom-models_files/figure-html/preset-irt-suite-3.png)

### 6. Cross-model comparison: IRT vs. categorical SEM vs. continuous SEM

Many methodological studies compare **competing analysis models** on the
exact same simulated datasets, making the **model or method itself an
experimental condition**. Both
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
(via a named vector of competing `fitted_model` strings and coupled
`group` parameter conditions) and
[`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md)
(via a named `list` of `analyze` functions) support paired multi-model
comparisons automatically: every competing method receives the identical
generated dataset for each replication, reducing Monte Carlo comparison
variance (Morris, White, & Crowther, 2019).

The `"irt_vs_sem"` template compares Marginal Maximum Likelihood
2PL/Graded Response IRT (`IRT_MML`), categorical SEM (`SEM_WLSMV`), and
continuous SEM (`SEM_ML`) on binary and Likert items:

``` r

irt_spec <- custom_model_preset("irt_vs_sem")$spec
irt_spec$conditions <- irt_spec$conditions[
  irt_spec$conditions$n == 200 & irt_spec$conditions$loading == 0.80 & irt_spec$conditions$categories == 2L,
  ,
  drop = FALSE
]
irt_spec$conditions$condition_id <- seq_len(nrow(irt_spec$conditions))
irt_spec$data_condition_ids <- rep(1L, nrow(irt_spec$conditions))
irt_spec$reps <- 8L

irt_study <- run_simulation_study(irt_spec)
summary(irt_study)[, c("method", "true_value", "mean_estimate", "bias", "rmse")]
#>      method true_value mean_estimate          bias       rmse
#> 1   IRT_MML        0.8     0.7963980 -0.0036019535 0.01525856
#> 2 SEM_WLSMV        0.8     0.7991497 -0.0008502832 0.01277182
#> 3    SEM_ML        0.8     0.6590834 -0.1409166288 0.14151931
```

### 7. Cross-method classification: Full Harris & McCoach (2025) 10-method Big Five benchmark

Implementing the Big Five study design of Harris and McCoach (2025)
natively in R, the `"mixture_vs_ml"` template generates data from the
5-factor Big Five (`N`, `C`, `E`, `A`, `O`; 25 or 40 variables; 90%/10%
prevalence; loadings 0.70; \\\pm 0.30\\ factor correlations; `A2`/`C2`
indicator intercept shifts; and `SmallVar` residual-variance reduction)
across all 8 published conditions (`C2E5V25` through
`C2E15V40_SmallVar`) and compares all 10 classification methods on
identical paired samples: 4 probabilistic mixture models (`LCA`,
`LCA_90_10`, `Bayesian_LCA`, `Factor_Mixture`), 3 unsupervised
clustering methods (`Hierarchical_Clustering` with complete linkage,
`Kmeans`, `Kmedians`), and 3 supervised tree models on 70/30 holdout
splits (`Classification_Tree`, `Conditional_Inference_Tree`,
`Evolutionary_Tree`):

``` r

mix_spec <- custom_model_preset("mixture_vs_ml")$spec
mix_spec$conditions <- mix_spec$conditions[
  mix_spec$conditions$condition_code == "C2E15V25_SmallVar",
  ,
  drop = FALSE
]
mix_spec$conditions$n <- 400L
mix_spec$conditions$condition_id <- seq_len(nrow(mix_spec$conditions))
mix_spec$data_condition_ids <- rep(1L, nrow(mix_spec$conditions))
mix_spec$reps <- 1L

mix_study <- run_simulation_study(mix_spec)
sm_mix <- summary(mix_study)
sm_mix[sm_mix$term %in% c("accuracy", "ppv", "sensitivity"), c("method", "term", "mean_estimate")]
#>                        method        term mean_estimate
#> 1                         LCA    accuracy     0.6150000
#> 2                         LCA         ppv     0.1935484
#> 4                         LCA sensitivity     0.9000000
#> 6                   LCA_90_10    accuracy     0.7600000
#> 7                   LCA_90_10         ppv     0.2627119
#> 9                   LCA_90_10 sensitivity     0.7750000
#> 11               Bayesian_LCA    accuracy     0.6125000
#> 12               Bayesian_LCA         ppv     0.1925134
#> 14               Bayesian_LCA sensitivity     0.9000000
#> 16             Factor_Mixture    accuracy     0.8850000
#> 17             Factor_Mixture         ppv     0.4250000
#> 19             Factor_Mixture sensitivity     0.4250000
#> 21    Hierarchical_Clustering    accuracy     0.6375000
#> 22    Hierarchical_Clustering         ppv     0.1929825
#> 24    Hierarchical_Clustering sensitivity     0.8250000
#> 26                     Kmeans    accuracy     0.5925000
#> 27                     Kmeans         ppv     0.1846154
#> 29                     Kmeans sensitivity     0.9000000
#> 31                   Kmedians    accuracy     0.6125000
#> 32                   Kmedians         ppv     0.1957672
#> 34                   Kmedians sensitivity     0.9250000
#> 36        Classification_Tree    accuracy     0.9250000
#> 37        Classification_Tree         ppv     0.5000000
#> 39        Classification_Tree sensitivity     0.3333333
#> 41 Conditional_Inference_Tree    accuracy     0.9250000
#> 42 Conditional_Inference_Tree         ppv     0.8000000
#> 44 Conditional_Inference_Tree sensitivity     0.3333333
#> 46          Evolutionary_Tree    accuracy     0.8833333
#> 47          Evolutionary_Tree         ppv     0.3333333
#> 49          Evolutionary_Tree sensitivity     0.4000000
```

When comparing competing models at a single sample size,
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws a labeled
horizontal comparison bar chart automatically:

``` r

plot(mix_study, metric = "mean_estimate", term = "ppv")
```

![](custom-models_files/figure-html/plot-mixture-ml-1.png)

## Writing your own custom study

Writing a new simulation study from scratch takes only a few lines.
Below we compare the sample mean against a 20% trimmed mean under clean
normal versus heavy-tailed contaminated errors, returning both estimates
and standard errors so `mcsimr` computes bias, RMSE, empirical SE, and
95% CI coverage automatically.

``` r

robust_spec <- custom_sim_spec(
  conditions = list(
    n = c(30, 100),
    contamination = c(0, 0.10)
  ),
  generate = function(condition) {
    n <- condition$n
    is_outlier <- stats::rbinom(n, 1, condition$contamination) == 1
    stats::rnorm(n, mean = 0, sd = ifelse(is_outlier, 5, 1))
  },
  analyze = function(data, condition) {
    n <- length(data)
    m <- mean(data)
    se_m <- stats::sd(data) / sqrt(n)
    # 20% trimmed mean with Winsorized SE
    k <- floor(0.20 * n)
    xs <- sort(data)
    tm <- mean(data, trim = 0.20)
    xw <- xs
    if (k > 0L) {
      xw[seq_len(k)] <- xs[k + 1L]
      xw[seq.int(n - k + 1L, n)] <- xs[n - k]
    }
    se_tm <- stats::sd(xw) / ((1 - 0.40) * sqrt(n))
    data.frame(
      term = c("sample_mean", "trimmed_mean"),
      estimate = c(m, tm),
      std_error = c(se_m, se_tm),
      stringsAsFactors = FALSE
    )
  },
  truth = c(sample_mean = 0, trimmed_mean = 0),
  reps = 30,
  seed = 20260608,
  model_label = "location estimator comparison"
)

robust_study <- run_simulation_study(robust_spec)
summary(
  robust_study,
  metrics = c("bias", "empirical_se", "rmse", "coverage")
)[, c("n", "contamination", "term", "bias", "empirical_se", "rmse", "coverage")]
#>     n contamination         term         bias empirical_se       rmse  coverage
#> 1  30           0.0  sample_mean -0.012790713    0.2023605 0.19937000 0.9000000
#> 2  30           0.0 trimmed_mean -0.016598461    0.2189693 0.21592783 0.8666667
#> 3 100           0.0  sample_mean  0.004383403    0.1014263 0.09981783 0.9333333
#> 4 100           0.0 trimmed_mean  0.010412976    0.1054437 0.10419301 0.9666667
#> 5  30           0.1  sample_mean -0.020569582    0.3488451 0.34359798 0.9333333
#> 6  30           0.1 trimmed_mean -0.042965858    0.2009938 0.20223240 0.9333333
#> 7 100           0.1  sample_mean  0.044275527    0.1924876 0.19436244 0.9666667
#> 8 100           0.1 trimmed_mean  0.022771884    0.1208628 0.12099355 0.9333333
```

All reporting, planning, and visualization tools (including
box-and-whisker estimate distributions
([`plot_estimates_boxplot()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)),
Morris, White, and Crowther (2019) confidence-interval zip plots
([`plot_zip()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)),
and \\\pm 1.96 \times \text{MCSE}\\ forest plots
([`plot_metric_forest()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)))
work identically on custom, OLS, and SEM studies:

``` r

plan_replications(target_mcse = 0.01, metric = "bias", pilot = robust_study)
#> <mcsimr replication plan>
#>   Target metric:         bias
#>   Target MCSE:           0.01
#>   Max empirical SE:      0.3488
#>   Convergence rate:      1
#>   Required converged:    1217
#>   Recommended reps:      1217 per condition
#> 
#> To keep the Monte Carlo standard error of bias at or below 0.01 given a maximum empirical standard error of 0.3488 (Morris, White, & Crowther, 2019), at least 1217 converged replications per condition are needed.
apa <- apa_metric_table(robust_study$summary, metrics = c("bias", "rmse", "coverage"))
head(apa$table, 4)
#>   Condition   N contamination    Parameter Population Replications   Bias  RMSE
#> 1         1  30         0.000  sample_mean      0.000           30 -0.013 0.199
#> 2         1  30         0.000 trimmed_mean      0.000           30 -0.017 0.216
#> 3         2 100         0.000  sample_mean      0.000           30  0.004 0.100
#> 4         2 100         0.000 trimmed_mean      0.000           30  0.010 0.104
#>   Coverage
#> 1    0.900
#> 2    0.867
#> 3    0.933
#> 4    0.967
plot_estimates_boxplot(robust_study$raw_results, term = "sample_mean")
```

![](custom-models_files/figure-html/custom-reporting-1.png)

``` r

plot_zip(robust_study$raw_results, term = "trimmed_mean", condition_id = 3)
```

![](custom-models_files/figure-html/custom-reporting-2.png)

``` r

plot_metric_forest(robust_study$summary, metric = "coverage", term = c("sample_mean", "trimmed_mean"))
```

![](custom-models_files/figure-html/custom-reporting-3.png)

## Plugging in external CRAN packages and scaling up

When your model lives in an external package (such as `lme4`, `ordinal`,
`glmmTMB`, or `psych`), list those packages in `packages = c(...)` so
parallel PSOCK workers attach them automatically, and call
[`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md),
[`run_simulation_shard()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_shard.md),
or
[`export_quarto_project()`](https://marcusharrisphd.com/mcsimr/reference/export_quarto_project.md)
just as you would for OLS or SEM.

``` r

lme4_spec <- custom_sim_spec(
  conditions = list(n_clusters = c(30, 60), cluster_size = c(10, 25)),
  packages = "lme4",
  generate = function(condition) {
    g <- rep(seq_len(condition$n_clusters), each = condition$cluster_size)
    u0 <- stats::rnorm(condition$n_clusters, 0, 0.7)[g]
    x <- stats::rnorm(length(g))
    y <- 0.5 * x + u0 + stats::rnorm(length(g))
    data.frame(y = y, x = x, g = factor(g))
  },
  analyze = function(data, condition) {
    fit <- lme4::lmer(y ~ x + (1 | g), data = data)
    cf <- summary(fit)$coefficients
    data.frame(
      term = "beta_x",
      estimate = cf["x", "Estimate"],
      std_error = cf["x", "Std. Error"],
      stringsAsFactors = FALSE
    )
  },
  truth = c(beta_x = 0.5),
  reps = 500,
  seed = 20260608,
  model_label = "two-level linear mixed model"
)

# Run in parallel with resumable checkpoints
study <- run_simulation_study(
  lme4_spec,
  workers = available_cores(),
  checkpoint_dir = "results/checkpoints/lme4",
  output_dir = "results/lme4"
)

# Generate a standalone script or reproducible Quarto report
cat(simulation_code(lme4_spec, workers = 4))
export_quarto_project(lme4_spec, path = "lme4-report", workers = 4)
```

## Using ordinal SEM and custom models in the Shiny workbench

Launch the interactive workbench with
[`use_mcsimr_app()`](https://marcusharrisphd.com/mcsimr/reference/use_mcsimr_app.md).
On **Step 1: Model**, clickable cards let you configure **SEM
(`lavaan`)** (1–6 factors, unlimited correlated residuals, continuous or
ordinal Likert), **IRT vs. SEM**, **OLS Regression**, **Reliability
(Alpha vs. Omega)**, **Multilevel R-Squared (Rights & Sterba, 2019)**,
**Location-Scale Model**, and **Ordinal Logistic** simulations through
plain-English form controls without hand-coding. A secondary bar below
the main cards opens the **Harris & McCoach (2025) Mixture Models
vs. ML** benchmark or **Advanced: Custom R Code** for plugging in
external R packages directly. Move linearly through **2. Conditions**
(with unlimited factor-specific parameter rules, unlimited competing
fitted SEM models, a live **Factor Audit Table**, and large-grid
guardrails), **3. Plan & Check**, **4. Results & Plots** (line/bar
charts, box-and-whisker plots, MCSE forest plots, zip plots, heatmaps,
and APA Word/HTML tables), and **5. Export** to download standalone R
scripts or a complete Quarto project.

## References

- Harris, M. A., & McCoach, D. B. (2025). Classify with caution: An
  illustrative example using mixture models and machine learning.
  *Journal of Research in Personality*, 116, 104602.
- Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using
  simulation studies to evaluate statistical methods. *Statistics in
  Medicine*, 38(11), 2074–2102.
- Rights, J. D., & Sterba, S. K. (2019). Quantifying explained variance
  in multilevel models: An integrative framework for defining R-squared
  measures. *Psychological Methods*, 24(3), 309–338.
- Rosseel, Y. (2012). lavaan: An R package for structural equation
  modeling. *Journal of Statistical Software*, 48(2), 1–36.
