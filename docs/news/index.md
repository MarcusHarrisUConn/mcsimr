# Changelog

## mcsimr 0.1.0

### First CRAN submission

#### Correctness

- SEM confidence intervals now respect `spec$alpha`
  (`level = 1 - spec$alpha`) instead of always computing 95% intervals.
- `sem_improper_solution()` now checks both negative variances and
  `lavaan::lavInspect(fit, "post.check")`, catching inadmissible
  solutions such as non-positive-definite covariance matrices and latent
  correlations exceeding 1.
- Multi-group SEM missingness now excludes the grouping variable from
  missing-data targets, MAR drivers, and missingness denominators, and
  `sem_group_sample_sizes()` guarantees positive group counts that sum
  exactly to `n`.
- MAR missingness with an explicit `missing_driver` and
  `missing_targets = NULL` now excludes the driver from missingness
  targets, and logistic missingness calibration widens root-finding
  brackets automatically for steep slopes and heavy-tailed
  distributions.
- Symmetric SEM covariances (`~~`) now match population truth values,
  free-parameter masks, parameter conditions, scale checks, and design
  validation regardless of variable declaration order.
- Multi-group SEM runs now map group labels using
  `lavaan::lavInspect(fit, "group.label")` when available.
- `extract_ols_estimates()` now aligns confidence intervals by estimated
  term name so rank-deficient or linearly dependent OLS formulas do not
  error.
- [`summarize_ols_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md)
  and
  [`summarize_sem_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md)
  now validate requested metric names, guard against `NA` convergence
  flags, compute Monte Carlo standard errors using the non-missing
  replication count for each metric, return `NA_real_` instead of `NaN`
  when all values are missing, and average SEM fit indices over
  converged replications only.
- [`apa_metric_table()`](https://marcusharrisphd.com/mcsimr/reference/apa_metric_table.md)
  now auto-detects SEM summaries when `metrics` is omitted, and
  HTML/Word APA exports plus the Shiny app preserve full multi-line
  captions instead of truncating at the first line.
- [`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)
  now separates or averages varying non-`n` design factors cleanly
  instead of drawing jagged lines across crossed conditions, and
  [`plot_metric_heatmap()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)
  adjusts left margins for long labels while restoring
  [`par()`](https://rdrr.io/r/graphics/par.html).
- [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md),
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md),
  [`sem_parameter_conditions()`](https://marcusharrisphd.com/mcsimr/reference/sem_parameter_conditions.md),
  [`available_cores()`](https://marcusharrisphd.com/mcsimr/reference/available_cores.md),
  and
  [`export_quarto_project()`](https://marcusharrisphd.com/mcsimr/reference/export_quarto_project.md)
  now validate arguments strictly with clear error messages.
- Checkpointed runs now preserve prior manifest history (`attempts`,
  `duration_seconds`, and completed conditions) when resuming, write
  checkpoints and run manifests atomically, and
  [`retry_failed_conditions()`](https://marcusharrisphd.com/mcsimr/reference/retry_failed_conditions.md)
  reuses a single parallel cluster.
- `condition_shards(..., strategy = "contiguous")` now balances
  conditions across all shards without leaving trailing shards empty,
  and
  [`collect_checkpoint_results()`](https://marcusharrisphd.com/mcsimr/reference/collect_checkpoint_results.md)
  returns rows ordered by `condition_id` and `rep_id`.
- [`export_quarto_project()`](https://marcusharrisphd.com/mcsimr/reference/export_quarto_project.md)
  now handles `checkpoint_dir = NULL` cleanly, and the Quarto report
  template renders APA Markdown tables with `results='asis'`.
- [`apply_sem_misspecification()`](https://marcusharrisphd.com/mcsimr/reference/sem_misspecification_presets.md)
  now matches exact indicator names when removing cross-loadings
  (preventing partial matches like `y1` in `y10`), strips inline
  comments, and supports multi-term covariance lines.
- `ols_formula_latex()` now respects no-intercept formulas,
  `sem_latex_verbatim()` safely escapes special LaTeX characters,
  [`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md)
  avoids `Inf`/`-Inf` values on all-`NA` metrics,
  [`reproducibility_manifest()`](https://marcusharrisphd.com/mcsimr/reference/reproducibility_manifest.md)
  produces timestamp-independent `spec_checksum` hashes, and
  [`validate_simulation_design()`](https://marcusharrisphd.com/mcsimr/reference/validate_simulation_design.md)
  flags MAR drivers included in `missing_targets` without duplicate
  warnings.
- Hardened the packaged Shiny app, core specs, and browser demo:
  comprehensive AST-level security validation blocking unsafe OS/shell,
  filesystem read/write, environment/secret disclosure (`Sys.getenv`),
  denial-of-service sleeps (`Sys.sleep`), internal `:::` namespace
  access, computed/indexed call heads (`[[`/`[`/`$`), file-writing
  `cat(..., file = ...)`, network, and reflection calls in Custom R Code
  (`eval_custom_expr()`, configurable via
  `options(mcsimr.allow_custom_code)` and
  `options(mcsimr.allow_unsafe_code)`), strict R package-name validation
  in
  [`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md),
  control-character/path-traversal guards on
  [`export_quarto_project()`](https://marcusharrisphd.com/mcsimr/reference/export_quarto_project.md)
  and Shiny checkpoint/export directories
  (`validate_safe_output_path()`, configurable via
  `options(mcsimr.restrict_paths)`), safe
  [`deparse1()`](https://rdrr.io/r/base/deparse.html) code generation,
  HTML-escaped APA tables, safe handling of empty `workers` inputs, and
  dynamic plot-metric choices matching the completed study.
- SEM summaries now score only parameters that the fitted model
  estimates. Parameters fixed for identification, such as marker
  loadings or latent variances under `std_lv = TRUE`, were previously
  reported with bias and zero coverage.
- [`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md),
  [`validate_simulation_design()`](https://marcusharrisphd.com/mcsimr/reference/validate_simulation_design.md),
  and
  [`sem_design_warnings()`](https://marcusharrisphd.com/mcsimr/reference/sem_design_summary.md)
  now warn when the fitted model fixes a parameter to a value that
  differs from the population model, which would make the summaries
  report a scaling difference as bias.
- SEM presets now match their identification constraint and carry a
  recommended `std_lv` value. The structural regression and latent
  mediation presets use residual latent variances of 1, the latent
  growth and Bollen presets use `std_lv = FALSE`, and the default varied
  parameters no longer include a fixed latent variance.
- Corrected the residual covariances of the Bollen political democracy
  preset, which previously defined a population covariance matrix that
  was not positive definite, and added the missing `y6 ~~ y8`
  covariance.
- Replication seeds are now computed without integer overflow, so
  designs with several thousand conditions no longer fall back to an
  unseeded random state. Seeds for smaller designs are unchanged.
- Simulation functions restore the random number generator state of the
  calling session.
- [`sem_model_latex()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_latex.md)
  now writes correct equations. A measurement statement such as
  `f =~ y1 + y2` was printed as `f = y1 + y2`, with the factor as the
  outcome. Each indicator now gets its own equation, regressions and
  intercepts on the same variable are combined, variances and
  covariances are written as statements about the residual where that
  applies, and underscores are escaped correctly. The new `std_lv`
  argument shows the identification constraint, and specifications store
  equations that match their own setting.
- [`run_condition()`](https://marcusharrisphd.com/mcsimr/reference/run_replication.md)
  now accepts SEM specifications as its help page implied.
- The Shiny app can run studies again. Its input check stopped with
  “subscript out of bounds” whenever every input was valid, and the OLS
  mode called a function the package did not export.
- The Shiny app now writes checkpoints and Quarto exports to a temporary
  folder by default instead of a path inside the installed package. Set
  `options(mcsimr.app_output_dir = )` or type a project folder to keep
  results.
- [`sem_truth_map()`](https://marcusharrisphd.com/mcsimr/reference/sem_truth_map.md)
  gains a `std_lv` argument and a `free` column, and lists the variances
  and covariances that lavaan adds automatically.

#### New features

- Added automatic per-replication computational timing across all three
  simulation engines (`runtime_sec` in raw results, plus
  `mean_runtime_sec` and `total_runtime_sec` in
  [`metric_catalog()`](https://marcusharrisphd.com/mcsimr/reference/metric_catalog.md),
  [`default_metrics()`](https://marcusharrisphd.com/mcsimr/reference/metric_catalog.md),
  APA tables, forest/bar plots, and Step 4 KPI + model runtime
  comparison tables in the Shiny workbench).
- Expanded the Item Response Theory psychometric curve and simulation
  suite
  ([`irt_information_summary()`](https://marcusharrisphd.com/mcsimr/reference/irt_information_summary.md),
  [`plot_irt_curves()`](https://marcusharrisphd.com/mcsimr/reference/irt_information_summary.md),
  `"irt_models"` preset, and Steps 1, 2, and 4 of the Shiny workbench)
  to all 10 major IRT families: dichotomous **1PL (Rasch)**, **2PL**,
  **3PL (lower pseudo-guessing \\c\\)**, and **4PL (lower guessing \\c\\
  & upper slipping asymptote \\d\\)**; polytomous **Graded Response
  Model (GRM)**, **Partial Credit Model (PCM)**, **Rating Scale Model
  (RSM)**, and **Nominal Response Model (NRM)**; **2D Multidimensional
  Compensatory IRT (MIRT)** with 2D probability/information/score
  contours and Reckase MDISC vector biplots; and **Nonparametric
  Kernel-Smoothed IRT (NIRT)** with pointwise 95% confidence bands.
- Upgraded the Shiny SEM workbench
  ([`use_mcsimr_app()`](https://marcusharrisphd.com/mcsimr/reference/use_mcsimr_app.md))
  with **per-factor indicator counts and distinct per-factor base factor
  loadings**, a **Direct Covariance / Correlation Matrix + Means
  (Numerical DGM)** option (with automatic population covariance heatmap
  visualization and direct SEM fitting without assuming a latent
  population model), clearly visible curved correlated-residual arcs
  underneath error circles in
  [`plot_sem_diagram()`](https://marcusharrisphd.com/mcsimr/reference/plot_sem_diagram.md),
  truly customizable competing SEM models (**Standard**, **Bifactor**,
  **Second-order**, point-and-click **Parameter Constraint Overrides**
  \[`Fix to 0`, `Fix to 1`, `Fix to value`, `Equal label`\], plus an
  optional live editable syntax refinement drawer), and clarified step
  labels (**1. Data & Models** vs. **2. Study Conditions**) and
  cross-paradigm framing (**Cross-Paradigm: SEM Data -\> IRT vs. SEM**).
- Added live visual model diagrams
  ([`plot_sem_diagram()`](https://marcusharrisphd.com/mcsimr/reference/plot_sem_diagram.md)
  and
  [`plot_model_diagram()`](https://marcusharrisphd.com/mcsimr/reference/plot_sem_diagram.md))
  supporting textbook SEM path diagrams (latent factor ovals, observed
  indicator rectangles, loading arrows, cross-loadings, structural
  regressions, curved factor correlation arcs, residual error nodes, and
  non-occluding curved correlated residuals with dashed crimson
  highlighting for omitted pairs), direct population covariance matrix
  heatmaps, OLS path diagrams with collinearity arcs, and conceptual
  visuals for every model family inside Step 1 of the Shiny workbench.
- Added three publication-grade diagnostic plots recommended by Morris,
  White, and Crowther (2019):
  [`plot_estimates_boxplot()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)
  (horizontal box-and-whisker distribution of replication estimates with
  population truth line/diamonds),
  [`plot_zip()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)
  (confidence interval coverage zip plot ranked by \\\|z\|\\), and
  [`plot_metric_forest()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)
  (dot-and-whisker forest plot with \\\pm 1.96 \times \text{MCSE}\\
  error bars and target benchmark lines), also exposed via
  `plot(study, type = "boxplot" | "zip" | "forest")` and Step 4 of the
  Shiny workbench.
- Added the `"longitudinal_growth_comparison"` SEM preset comparing four
  competing longitudinal functional forms (`Quadratic`, `Linear`,
  `Piecewise_Spline`, and `Latent_Basis`) on paired 5-wave simulated
  data, and added factorial-size guardrail warnings (`>= 36` conditions)
  in
  [`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md)
  and the Shiny workbench.
- Added
  [`plot_functional_forms()`](https://marcusharrisphd.com/mcsimr/reference/plot_functional_forms.md)
  and the `"functional_forms_links"` preset (plus a dedicated
  **Functional Forms & Links** card in the Shiny workbench) to compare
  how variables relate across linear OLS (identity link),
  linear-in-parameters quadratic polynomial OLS, logistic (linear in the
  logit), probit, complementary log-log, log-link exponential GLM,
  log-transformed OLS, and truly nonlinear-in-parameters asymptotic
  exponential models on paired datasets using exact Average Marginal
  Effects (AME), curve RMSE, out-of-bounds prediction rates, and
  runtime.
- Added per-parameter custom test values in Step 2 of the Shiny SEM
  workbench so researchers selecting multiple individual factor loadings
  or measurement errors can assign distinct values (and even distinct
  level counts when varied separately) to each selected parameter.
- Upgraded the Shiny SEM workbench
  ([`use_mcsimr_app()`](https://marcusharrisphd.com/mcsimr/reference/use_mcsimr_app.md))
  to scale from 1 to 6 latent factors with flexible per-factor indicator
  counts (3–10), unlimited point-and-click population correlated
  residuals and a **Visual No-Code Competing Fitted Model Builder** in
  Step 1 (allowing researchers to build 2+ custom competing SEM
  specifications via factor-count, per-factor indicator chips,
  cross-loadings, equality constraints \[congeneric / tau-equivalent /
  parallel\], orthogonal or directed structural paths, and fitted
  residual-pair checkboxes without writing raw `lavaan` syntax), a
  plain-English 3-step manipulated parameter selector with live
  condition math and paired-dataset accounting in Step 2, a **Factor
  Audit Table** and large-design guardrail banner in Steps 2 and 3, a
  cleanly wrapped, easy-to-copy **Methods paragraph** prose chunk in
  Step 5, and a secondary Published Benchmarks bar housing the Harris
  and McCoach (2025) mixture vs. ML study alongside Custom R Code.
- Added paired multi-model and cross-method comparison support across
  both simulation engines:
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
  now accepts a named character vector of competing `fitted_model`
  specifications, and
  [`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md)
  now accepts a named list of competing `analyze` functions (adding a
  `fitted_model` or `method` condition column while pairing competing
  models on identical generated data sets).
- Added coupled multi-parameter condition groups via
  `sem_parameter_conditions(..., group = ...)`, allowing researchers to
  vary all factor loadings (optionally with auto-standardized residual
  variances), all measurement errors, or multiple correlated residuals
  in lockstep as a single condition factor rather than crossing them
  exponentially.
- Upgraded the `"mixture_vs_ml"` preset and Shiny benchmark workbench to
  an R-native implementation of the Harris and McCoach (2025, *Journal
  of Research in Personality*, 116, 104602) Big Five study design:
  **single large pseudo-population paradigm (`N = 100,000`, `reps = 1`,
  no repeated-sample replications, with automatic recognition in
  [`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md),
  [`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md),
  and
  [`simulation_methods_text()`](https://marcusharrisphd.com/mcsimr/reference/simulation_methods_text.md))**,
  5-factor Big Five (`N`, `C`, `E`, `A`, `O`) mixture DGM across 25 and
  40 variables (90%/10% split, loadings 0.70, \\\pm 0.30\\ factor
  correlations, `A2`/`C2` indicator intercept shifts, and `SmallVar`
  variance/residual reductions), all 8 published conditions (`C2E5V25`
  through `C2E15V40_SmallVar`), and all 10 classification method
  families in R (`LCA`, `LCA_90_10`, `Bayesian_LCA`, `Factor_Mixture`,
  `Hierarchical_Clustering` \[complete linkage with warning-free
  micro-cluster BLAS assignment for `N = 100,000`\], `Kmeans`,
  `Kmedians`, `Classification_Tree`, `Conditional_Inference_Tree`, and
  `Evolutionary_Tree`), with optional CRAN engines (`rpart`, `partykit`,
  `evtree`, `fastcluster`).
- Streamlined Step 1 of the Shiny workbench
  ([`use_mcsimr_app()`](https://marcusharrisphd.com/mcsimr/reference/use_mcsimr_app.md))
  and the Overview guide into a clean 2-level **4-Domain Card → Inline
  Sub-Model Pill** navigation (`Latent Variable & Psychometrics`,
  `Regression & Functional Forms`, `Multilevel & Classification`, and
  `Custom R Study`), eliminating the cluttered 11-item flat card wall
  while keeping every model one click away.
- Major engine and Shiny performance optimizations: paired
  multi-model/multi-method dataset caching in `run_condition_grid()`
  (eliminating redundant synthetic data generation across competing
  models while preserving exact seeds, checkpoints, and manifests),
  condition-level SEM caching (eliminating repeated `lavaanify()` and
  grid calls per replication), direct OLS CI/Cholesky optimization,
  exact closed-form 2x2 vectorized REML for Rights and Sterba (2019),
  BLAS-vectorized E-steps with exact analytical BFGS gradients across
  IRT, location-scale, and ordinal logistic estimators, single-pass
  [`split()`](https://rdrr.io/r/base/split.html) aggregation in
  `summarize_*_results()`, method-preserving multi-model plots in
  [`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md),
  and cached reactive grid, audit, and design-validation graphs in the
  Shiny workbench.
- Added two cross-model comparison templates to
  [`custom_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md):
  `"irt_vs_sem"` (comparing Marginal ML 2PL/Graded Response IRT,
  categorical SEM `WLSMV`, and continuous SEM `ML`) and
  `"mixture_vs_ml"` (full 10-method, 8-condition Big Five benchmark of
  Harris and McCoach, 2025).
- Upgraded
  [`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)
  to draw a labeled horizontal comparison bar chart automatically when
  comparing competing models or methods at a single sample size.
- Added a universal custom-model simulation engine via
  [`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md),
  [`run_custom_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md),
  and
  [`summarize_custom_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md),
  allowing users to plug any R data generator and model estimator
  (including external packages attached on parallel workers via
  `packages`) into `mcsimr`’s deterministic seeding, checkpointing,
  sharding, Morris, White, and Crowther (2019) metrics, plotting, APA
  tables, methods text, standalone R code, and Quarto export pipeline.
- Added
  [`custom_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md)
  and
  [`custom_model_preset()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md)
  with four ready-to-run dissertation templates requiring no extra CRAN
  dependencies: `"reliability_alpha_omega"` (Cronbach’s alpha
  vs. McDonald’s omega), `"multilevel_rights_sterba"` (two-level Rights
  and Sterba, 2019 R-squared variance decomposition via profile REML),
  `"location_scale"` (joint location and log-scale regression MLE), and
  `"ordinal_logistic"` (proportional-odds cumulative logit regression).
- Added ordinal and categorical SEM support to
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
  (`ordered`, `ordered_categories`, and `ordered_thresholds`) for latent
  threshold discretization and `WLSMV`/`DWLS` estimation, along with the
  `"ordinal_cfa"` template in
  [`sem_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_presets.md)
  and automatic warnings when ordinal indicators are paired with
  continuous ML/GLS estimators.
- Added
  [`plan_replications()`](https://marcusharrisphd.com/mcsimr/reference/plan_replications.md)
  to compute and justify Monte Carlo replication counts for a target
  Monte Carlo standard error (Morris, White, & Crowther, 2019),
  supporting both analytic planning and pilot-study inputs with
  convergence-rate inflation.
- Added
  [`ols_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/ols_model_presets.md)
  and
  [`ols_model_preset()`](https://marcusharrisphd.com/mcsimr/reference/ols_model_presets.md)
  providing ready-made OLS simulation templates for power and Type I
  error, predictor collinearity, omitted-variable bias, and small-sample
  residual noise.
- Added
  [`simulation_code()`](https://marcusharrisphd.com/mcsimr/reference/simulation_code.md)
  to generate a self-contained, runnable R script from any OLS, SEM, or
  custom specification without double-applying misspecification presets.
- Added [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) S3 methods
  for `mcsimr_study` objects and a
  [`print()`](https://rdrr.io/r/base/print.html) method for
  `mcsimr_replication_plan` objects.
- Redesigned the local Shiny workbench
  ([`use_mcsimr_app()`](https://marcusharrisphd.com/mcsimr/reference/use_mcsimr_app.md))
  into a linear **Overview** + 5-step, no-code workflow (**Overview**,
  **1. Model**, **2. Conditions**, **3. Plan & Check**, **4. Results &
  Plots**, **5. Export**) with a prominent top-of-sidebar light/dark
  mode switch and high-contrast theme palette: an educational opening
  guide explaining Monte Carlo simulation methodology and factorial
  condition design, clickable model-family cards with plain-English form
  builders for SEM (including visual factor/indicator setup, measurement
  error, correlated-residual misspecification toggles, and ordinal
  Likert categories), OLS, Reliability (alpha vs. omega), Multilevel
  Rights & Sterba (2019) R-squared, Location-Scale, and Ordinal Logistic
  models (plus an optional Advanced Custom R Code mode), a live
  factorial condition-multiplier formula and human-labeled condition
  grid, a **Quick Pilot (20 reps)** button, an interactive Morris,
  White, and Crowther (2019) MCSE replication planner, APA
  Word/HTML/Markdown/CSV/PNG downloads, and standalone R script and
  Quarto project exports.
- Added the performance metrics `empirical_se`, `model_se`, `mcse_bias`,
  and `mcse_coverage` (Morris, White, & Crowther, 2019). They are
  available through the `metrics` argument and are not part of the
  defaults.
- Added
  [`simulation_condition_grid()`](https://marcusharrisphd.com/mcsimr/reference/simulation_condition_grid.md),
  which lists the conditions and condition identifiers of an OLS or SEM
  design.
- Added [`print()`](https://rdrr.io/r/base/print.html) methods for
  simulation specifications and study bundles.
- Parallel runs now reuse one worker cluster for the whole run instead
  of starting a new cluster for every condition.
- Every exported function now has its own help page with a described
  return value and a runnable example.
- [`available_cores()`](https://marcusharrisphd.com/mcsimr/reference/available_cores.md)
  uses `parallelly`, which replaces the dependency on `future`.

#### Earlier development

- Added a local Shiny workbench for designing, running, and exporting
  Monte Carlo simulation studies.
- Added OLS simulation specifications with sample size, predictor
  correlation, residual SD, seed, replication count, checkpointing,
  parallel workers, and APA-style summaries.
- Added lavaan SEM simulation specifications with population and fitted
  model syntax, estimator conditions, convergence/improper-solution
  summaries, fit indices, model-equation LaTeX, and Quarto export.
- Added SEM parameter condition grids through
  [`sem_parameter_conditions()`](https://marcusharrisphd.com/mcsimr/reference/sem_parameter_conditions.md),
  allowing users to vary loadings, factor variances, residual
  variances/covariances, regressions, and intercepts across simulation
  conditions.
- Added
  [`sem_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_presets.md)
  and
  [`sem_model_preset()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_presets.md)
  with CFA, structural regression, mediation, growth, and Bollen
  political democracy starting points.
- Added MCAR, MAR, and MNAR missing-data mechanisms with missing target,
  driver, and slope controls for SEM simulations.
- Added SEM design-inspection helpers for extracting lavaan parameters,
  summarizing crossed condition grids, and warning users about large or
  fragile designs before long runs.
- Added formal design validation with lavaan parse checks,
  parameter-condition checks, missing-data compatibility warnings, and
  large-run warnings.
- Added initial SEM misspecification presets for omitted residual
  covariances, cross-loadings, structural paths, factor covariances,
  loadings, and factor-structure changes.
- Added initial multiple-group SEM support with generated group
  variables, group labels, group proportions, and group-tagged parameter
  summaries.
- Added persistent run manifests for checkpointed simulations, including
  completed, resumed, running, and failed condition status plus
  checkpoint validation before reuse.
- Added retry support for failed checkpointed conditions.
- Added deterministic condition sharding for HPC/SLURM array workflows,
  plus checkpoint collection helpers.
- Added failed-condition summaries and pilot-run runtime estimates from
  run manifests.
- Added APA HTML and Word-ready table exports.
- Added generated methods text from the simulation specification for
  Quarto reports.
- Added reproducible Quarto project export with serialized simulation
  specs, runnable code, APA table markdown/HTML/Word files, generated
  methods text, model equations, raw results, summaries, and figures.
- Added publication-readiness helpers for reproducibility manifests,
  reviewer-facing reporting checklists, and automated simulation
  diagnostics.
- Added recommendation and publication-summary helpers that turn
  diagnostics into next steps for students.
- Added design, metric, and interpretation rationale fields to
  simulation specifications and the Shiny app.
- Added teaching/publication readiness modes with stricter
  publication-oriented preliminary checks.
- Added a one-row readiness decision summary for GUI, Quarto, and
  manuscript workflows.
- Added Shiny input checks, design size summaries, and readiness
  downloads to reduce setup confusion.
- Added friendlier readiness labels, publication-summary readiness
  language, and Shiny error handling for run/export failures.
- Fixed convergence-rate summaries to count unique replications rather
  than parameter rows.
- Added SEM truth-map and missingness diagnostics for reviewer-facing
  audit trails.
- Fixed replication seeding so OLS and SEM simulations are stable across
  worker counts.
- Added publication-focused plots, including metric heatmaps and
  diagnostic severity plots.
- Added a Shinylive browser demo and GitHub Pages deployment.
- Added an explicit lavaan runtime diagnostic for R sessions where
  CPU-core detection is unavailable.
