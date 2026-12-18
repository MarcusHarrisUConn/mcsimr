# mcsimr

`mcsimr` is a local-first R package and 5-step Shiny workbench
([`use_mcsimr_app()`](https://marcusharrisphd.com/mcsimr/reference/use_mcsimr_app.md))
for designing, running, and reporting reproducible Monte Carlo
simulation studies across structural equation modeling (`lavaan`), item
response theory, regression, multilevel modeling, classification, and
custom R models.

- **Documentation, Tutorials & PDFs:**
  <https://marcusharrisphd.com/mcsimr/> (includes the Reference Manual
  PDF and downloadable PDF vignettes in the **PDFs** menu)
- **Source Code on GitHub:**
  <https://github.com/MarcusHarrisUConn/mcsimr>

## Where to Start

| What you want to do | Starting point |
|----|----|
| Run your first OLS or SEM Monte Carlo study with MCSE replication planning | [`vignette("getting-started", package = "mcsimr")`](https://marcusharrisphd.com/mcsimr/articles/getting-started.md) |
| Vary SEM factor loadings, correlated residuals, missingness, nonnormality, or competing models | [`vignette("sem-conditions", package = "mcsimr")`](https://marcusharrisphd.com/mcsimr/articles/sem-conditions.md) |
| Run ordinal WLSMV SEM, the 10-model IRT suite, Rights & Sterba MLM R-squared, or custom R models | [`vignette("custom-models", package = "mcsimr")`](https://marcusharrisphd.com/mcsimr/articles/custom-models.md) |
| Design and run simulations point-and-click with live diagrams, ETA, and code export | [`mcsimr::use_mcsimr_app()`](https://marcusharrisphd.com/mcsimr/reference/use_mcsimr_app.md) |
| Install optional CRAN engines (`rpart`, `partykit`, `evtree`, `fastcluster`, `lme4`, `mirt`, `ordinal`) | [`mcsimr::install_mcsimr_extras()`](https://marcusharrisphd.com/mcsimr/reference/mcsimr_optional_packages.md) |

## Supported Model Families

| Modeling domain & model family | Methodological foundation | Status |
|----|----|----|
| Continuous & ordinal `lavaan` SEM (1–6 factors, competing models, longitudinal growth, missingness, nonnormality, multi-group) | Rosseel (2012); Morris, White, & Crowther (2019) | Validated |
| 10-Model IRT Suite (1PL–4PL, GRM, PCM, RSM, NRM, 2D MIRT, Nonparametric NIRT + ICC/TIF/SEM) & Cross-Paradigm SEM to IRT | Samejima (1969); Masters (1982); Reckase (2009) | Validated |
| Reliability (Cronbach’s alpha vs. McDonald’s omega, continuous & ordinal) | McDonald (1999); McNeish (2018) | Validated |
| OLS regression, Functional Forms & Link Comparisons (linear, logit, probit, cloglog, exponential GLM/nonlinear), Ordinal Logistic & Location-Scale MLE | Agresti (2013); Morris et al. (2019) | Validated |
| Two-level Multilevel Variance Decomposition (\\R^2\\) | Rights & Sterba (2019) | Validated |
| Big Five Mixture vs. Machine Learning (R-native adaptation using fast approximations or CRAN packages `rpart`, `partykit`, `evtree`, `fastcluster`; note: published study fitted mixture models in Mplus) | Harris & McCoach (2025) Big Five DGM | Validated (R-native) |
| Universal Custom R Studies (any generator, single or paired multi-method analyzer list, external CRAN packages) | Worker-invariant seeding, checkpoints, HPC sharding | Validated |

Both **Repeated-Sample Monte Carlo** (`reps > 1`,
bias/RMSE/coverage/power/MCSE) and **Single Large Pseudo-Population**
(`reps = 1`, e.g., `N = 100,000` with confusion matrices, PPV,
sensitivity, and specificity) paradigms are supported.

## What the Workbench Looks Like

Launch the interactive 5-step Shiny workbench locally with:

``` r

mcsimr::use_mcsimr_app()
```

![mcsimr 4-domain model picker and Big Five
visual](reference/figures/mcsimr-domains-and-models.png)

mcsimr 4-domain model picker and Big Five visual

![mcsimr Dark Mode factor audit and pre-flight design
check](reference/figures/mcsimr-preflight-dark.png)

mcsimr Dark Mode factor audit and pre-flight design check

![mcsimr live per-condition progress bar and parallel
execution](reference/figures/mcsimr-live-progress.png)

mcsimr live per-condition progress bar and parallel execution

## Why this exists

Monte Carlo simulation studies are powerful, but they can easily become
opaque: undocumented condition choices, hidden data-generating
mechanisms, unclear performance metrics, and results that are hard to
reproduce.

`mcsimr` is built around a different contract:

- the simulation design is an explicit R object;
- users specify the model, conditions, seed, replications, and desired
  metrics;
- each condition can be checkpointed to disk;
- local runs can use multiple workers;
- Shiny choices generate reproducible R code;
- results, APA-style tables, plots, and code can be exported into a
  Quarto project;
- the design vocabulary follows reviewer-facing Monte Carlo reporting
  guidance.

## Installation

Install the released version from CRAN:

``` r

install.packages("mcsimr")
```

Or install the development version from GitHub:

``` r

install.packages("remotes")
remotes::install_github("MarcusHarrisUConn/mcsimr")
```

The Shiny workbench and paper-faithful external engines use optional
CRAN packages. Check what is installed on your machine and download any
missing suite packages in one command (or click the **Optional CRAN
packages** installer inside the Shiny workbench):

``` r

mcsimr::mcsimr_optional_packages()
mcsimr::install_mcsimr_extras()
```

## Run a lavaan simulation

``` r

library(mcsimr)

preset <- sem_model_preset("latent_mediation")

sem_model_presets()

spec <- sem_sim_spec(
  population_model = preset$population_model,
  fitted_model = preset$fitted_model,
  std_lv = preset$std_lv,
  n = c(100, 250, 500),
  reps = 1000,
  estimator = c("ML"),
  parameter_conditions = preset$parameter_conditions,
  missing = "fiml",
  missing_rate = c(0, 0.10),
  missing_mechanism = c("mcar", "mar", "mnar"),
  missing_targets = c("m1", "m2", "m3", "y1", "y2", "y3"),
  missing_driver = "x1",
  missing_slope = 1,
  skewness = c(0, 1),
  kurtosis = c(0, 2),
  alpha = 0.05,
  seed = 20260608,
  design_rationale = "Vary sample size, missingness, nonnormality, and focal parameters to evaluate SEM recovery under realistic applied conditions.",
  metric_rationale = "Bias, RMSE, coverage, convergence, improper solutions, and fit indices summarize estimation and inferential performance.",
  interpretation_plan = "Interpret results by condition and emphasize patterns that remain stable across design factors."
)

sem_model_parameters(preset$population_model)
sem_design_summary(spec)
sem_design_warnings(spec)
validate_simulation_design(spec)

study <- run_simulation_study(
  spec,
  workers = 4,
  checkpoint_dir = "results/checkpoints/sem-demo",
  resume = TRUE,
  output_dir = "results/sem-demo"
)

study$summary
study$run_manifest
study$diagnostics
study$reporting_checklist
study$publication_recommendations
study$publication_summary
study$reproducibility
cat(study$methods_text)
cat(paste(study$equations_latex, collapse = "\n"))
cat(paste(study$apa_tables$markdown, collapse = "\n"))
```

## Publication-ready workflow

`mcsimr` is intended to be useful in classrooms and in real
methodological work. In addition to raw simulation results, each
[`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md)
bundle includes:

- `readiness`: mode-aware teaching/publication checks before
  interpreting a run;
- `readiness_decision`: a one-row decision summary that labels the study
  as needing revision, usable as a documented pilot, or ready for
  publication review;
- `diagnostics`: convergence, failure, coverage, Monte Carlo error,
  replication, and inadmissible-solution checks that identify fragile
  design cells;
- `truth_map`: SEM parameter-level audit showing which fitted parameters
  had explicit population truth values for bias and coverage summaries;
- `missingness_diagnostics`: observed missingness rates by condition for
  SEM designs with imposed missing data;
- `reporting_checklist`: reviewer-facing items students should address
  before treating a simulation as publishable evidence;
- `publication_recommendations`: prioritized next steps generated from
  the diagnostics and checklist;
- `publication_summary`: a short narrative summary for draft reports;
- `reproducibility`: seed, R version, platform, package versions, row
  counts, session information, and a checksum of the simulation
  specification.

Replications are seeded from the base seed, condition ID, and
replication ID, so changing worker counts or running deterministic
condition shards does not change the random draws for a given design
cell.

When an output directory is supplied, these are written as
`diagnostics.csv`, `truth-map.csv`, `missingness-diagnostics.csv`,
`reporting-checklist.csv`, `readiness.csv`, `readiness-decision.csv`,
and `reproducibility.yml`. Publication figures are also written to
`publication-figures/`, including line plots, heatmaps, and a diagnostic
severity plot. The Quarto export also includes them in the generated
report so a project can move from GUI exploration to transparent,
rerunnable manuscript support.

## SEM design features

The SEM engine is intended to grow into a broad simulation-design
workbench. The current API already supports cross-classified condition
factors for sample size, estimator, missing-data rate and mechanism,
nonnormality, and arbitrary lavaan population parameters. It also
includes starter support for common reviewer-facing design choices:

``` r

sem_misspecification_presets()

spec <- sem_sim_spec(
  population_model = preset$population_model,
  fitted_model = preset$fitted_model,
  std_lv = preset$std_lv,
  n = c(100, 250),
  reps = 500,
  parameter_conditions = preset$parameter_conditions,
  misspecification = "omit_structural_path",
  group_variable = "condition",
  group_labels = c("control", "treatment"),
  group_proportions = c(.50, .50),
  seed = 20260608
)

validate_simulation_design(spec)
study <- run_simulation_study(spec, checkpoint_dir = "results/checkpoints/sem-demo")

write_apa_html(study$apa_tables, "results/apa-table.html")
write_apa_word(study$apa_tables, "results/apa-table.doc")
cat(study$methods_text)
```

If a long run fails partway through, failed manifest rows can be retried
without rerunning completed conditions:

``` r

retry_failed_conditions(
  spec,
  checkpoint_dir = "results/checkpoints/sem-demo",
  workers = 4
)
```

For HPC work, the condition grid can be split into deterministic shards.
Each shard keeps the original condition IDs but writes to its own
checkpoint/output subfolder, which is friendlier for SLURM array jobs:

``` r

condition_shards(spec, shards = 8)

study <- run_simulation_shard(
  spec,
  shard_id = 1,
  shards = 8,
  workers = 8,
  checkpoint_dir = "results/checkpoints/sem-shards",
  output_dir = "results/sem-shards"
)

all_raw <- collect_checkpoint_results("results/checkpoints/sem-shards")
run_failure_summary(study$run_manifest)
runtime_estimate_from_manifest(study$run_manifest)
```

## Ordinal SEM and custom R models

Ordinal Likert indicators work directly inside
[`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md):

``` r

ord <- sem_model_preset("ordinal_cfa")
ord_spec <- sem_sim_spec(
  population_model = ord$population_model,
  fitted_model = ord$fitted_model,
  n = c(150, 300),
  reps = 500,
  estimator = "WLSMV",
  ordered = TRUE,
  ordered_categories = 5,
  std_lv = TRUE,
  seed = 20260608
)
```

For models beyond `lavaan` and OLS (such as reliability coefficients,
multilevel variance decomposition, location-scale models,
proportional-odds regression, or estimators from external packages like
`lme4` or `ordinal`), use
[`custom_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md)
or
[`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md):

``` r

custom_model_presets()

# Ready-to-run Rights & Sterba (2019) multilevel R-squared simulation
mlm_spec <- custom_model_preset("multilevel_rights_sterba")$spec
mlm_study <- run_simulation_study(mlm_spec, workers = 4)

# Or write any custom R generator and estimator
my_spec <- custom_sim_spec(
  conditions = list(n = c(50, 150)),
  generate = function(condition) stats::rnorm(condition$n, mean = 0.25),
  analyze = function(data, condition) {
    data.frame(
      term = "mu",
      estimate = mean(data),
      std_error = stats::sd(data) / sqrt(length(data))
    )
  },
  truth = c(mu = 0.25),
  reps = 500,
  seed = 20260608
)
```

## Run an OLS simulation

``` r

library(mcsimr)

spec <- ols_sim_spec(
  n = c(100, 250, 500),
  reps = 1000,
  betas = c(0.20, 0.30, 0.00),
  predictor_correlation = c(0.00, 0.30),
  error_sd = c(1, 2),
  alpha = 0.05,
  seed = 20260608,
  fitted_formula = "y ~ x1 + x2 + x3",
  research_question = "How does OLS coefficient recovery vary across sample sizes?"
)

study <- run_simulation_study(
  spec,
  workers = 4,
  checkpoint_dir = "results/checkpoints/ols-demo",
  resume = TRUE,
  output_dir = "results/ols-demo"
)

study$summary
study$run_manifest
cat(paste(study$apa_tables$markdown, collapse = "\n"))
```

The summary includes automatically generated parameter-level performance
metrics:

- mean estimate;
- bias;
- relative bias where defined;
- mean squared error;
- RMSE;
- confidence interval coverage;
- rejection rate;
- power for nonzero population effects;
- Type I error for zero population effects;
- Monte Carlo standard error for rejection rates.
- convergence rate;
- improper-solution rate for SEM;
- fit summaries for SEM, including CFI, TLI, RMSEA, and SRMR.

## Launch the local desktop app

``` r

library(mcsimr)
use_mcsimr_app()
```

The local app is built for graduate students, methodology courses, and
dissertation simulations: it uses the package engine, writes checkpoints
to disk, offers a one-click high-contrast light/dark theme switch, and
guides users through a linear **Overview** + 5-step, no-code workflow:

- **Overview**: plain-English introduction to Monte Carlo simulation
  logic (why researchers run them, how factorial conditions multiply,
  and a quick-reference guide to all built-in statistical models).
- **1. Model**: pick a model family from clickable cards (**SEM
  (`lavaan`)**, **OLS Regression**, **Reliability (\\\alpha\\
  vs. \\\omega\\)**, **Multilevel Rights & Sterba \\R^2\\**,
  **Location-Scale**, or **Ordinal Logistic**) and configure its
  structure with plain-English form controls, including visual
  factor/indicator setup, correlated residuals, and ordinal Likert
  scales (with raw `lavaan` syntax and an optional **Custom R Code**
  mode tucked cleanly under Advanced).
- **2. Conditions**: toggle only the methodological factors you want to
  vary (such as sample size, factor loading levels, measurement error /
  residual variance, correlated residuals with an omit-from-fitted
  misspecification toggle, estimators, missingness, nonnormality, or
  multiple groups) while watching a live factorial multiplier formula
  (`Factor A × Factor B = N conditions`) and human-labeled condition
  grid update in real time.
- **3. Plan & Check**: justify replication counts with the built-in
  Morris, White, and Crowther (2019) MCSE planner
  ([`plan_replications()`](https://marcusharrisphd.com/mcsimr/reference/plan_replications.md)),
  choose performance metrics with a plain-English glossary, and review
  automated design validation checks before launching a **Quick Pilot
  (20 reps)** or full run.
- **4. Results & Plots**: inspect summary metrics, line plots and
  heatmaps (with PNG export), formatted APA tables (Word `.doc`, HTML,
  Markdown, and CSV downloads), convergence/readiness diagnostics, and
  the checkpoint run manifest.
- **5. Export**: copy or download the standalone reproducible R script
  ([`simulation_code()`](https://marcusharrisphd.com/mcsimr/reference/simulation_code.md)),
  draft methods paragraph, or a complete rerunnable Quarto project
  (`.zip`).

A **Quick pilot (20)** button in the sidebar lets users test any design
in seconds without modifying their planned replication count or
overwriting full run checkpoints.

For simulations that may run for days or weeks, use checkpoint
directories and rerun with `resume = TRUE`. Each checkpoint directory
now includes `run-manifest.csv`, which can be read with
[`read_run_manifest()`](https://marcusharrisphd.com/mcsimr/reference/run_manifest_path.md):

Because each replication has a deterministic seed, a pilot run with one
worker, a later local run with multiple workers, and condition shards
submitted to a cluster all target the same replication-level random
draws for the same condition IDs.

``` r

read_run_manifest("results/checkpoints/sem-demo")
```

## Export a reproducible Quarto project

``` r

export_quarto_project(
  spec,
  path = "ols-simulation-report",
  workers = 4,
  checkpoint_dir = "results/checkpoints"
)
```

The exported project contains:

- `_quarto.yml`;
- `index.qmd`;
- `spec.yml`;
- `run.R`;
- an `R/` helper folder;
- a `results/` folder for raw results, metric summaries, APA-style table
  markdown, the run manifest, failure summary, runtime estimate, raw
  LaTeX model equations, and figures. The main run script also writes
  APA HTML/Word-ready tables and generated methods text.

The goal is that an app-launched simulation never stays trapped inside
the app. It should become a transparent, rerunnable research artifact.

## `targets` workflow

A starter pipeline lives in
[`examples/ols-targets/_targets.R`](https://github.com/MarcusHarrisUConn/mcsimr/blob/main/examples/ols-targets/_targets.R).
An SEM pipeline starter lives in
[`examples/sem-targets/_targets.R`](https://github.com/MarcusHarrisUConn/mcsimr/blob/main/examples/sem-targets/_targets.R),
and a SLURM template lives in
[`examples/hpc/slurm-mcsimr.sh`](https://github.com/MarcusHarrisUConn/mcsimr/blob/main/examples/hpc/slurm-mcsimr.sh).

``` r

install.packages("targets")
targets::tar_make()
```

This is the preferred direction for serious long-running studies because
`targets` gives dependency tracking, resumability, and a clean bridge to
scheduled HPC jobs.

## Design checklist

The project design follows the Monte Carlo simulation reporting logic
described by McNeish, Lane, and Curran in *The Reviewer’s Guide to
Quantitative Methods in the Social Sciences*. A simulation should
document:

1.  motivating research question;
2.  relevant analytic theory and prior findings;
3.  hypotheses or performance expectations;
4.  why simulation is needed;
5.  manipulated conditions and justified levels;
6.  dependent variables or performance metrics;
7.  data-generating model and population values;
8.  exact data-generation procedures and code;
9.  fitted model and software details;
10. how performance metrics are analyzed;
11. concise tables and figures;
12. conclusions tied back to the motivating question.

Planning notes and the development roadmap are maintained in
`dev/design.md` and `dev/roadmap.md` in the GitHub repository.

## Roadmap

### Phase 1: OLS foundation

Package scaffold

OLS simulation specification

Data generation and model fitting

Condition-level checkpointing

Local parallel execution

Summary metrics

APA-style metric tables

Figure export

Local Shiny app

Browser demo with Shinylive

Quarto export template

`targets` starter workflow

### Phase 2: Better long-run ergonomics

Background job launcher from Shiny

First progress log and run dashboard

Persistent condition-level run manifest

Safer resume/restart controls

Failed-condition summaries and pilot-based runtime estimates

Batch-size controls for very large replication counts

Generic lavaan parameter condition grid

Bollen Political Democracy example preset

SEM preset catalog for CFA, structural regression, mediation, growth,
and Bollen examples

First visual condition editor for SEM parameter conditions

Saved condition presets

More APA table layouts for parameter-level and condition-level summaries

Initial R package tests

Public package overview page

Initial pkgdown article scaffold

Full pkgdown reference site deployment

### Phase 3: SEM/lavaan simulations

SEM simulation specification

Population model syntax

Fitted model syntax

`lavaan` fit extraction

convergence and improper-solution summaries

parameter bias, coverage, power, and fit-index behavior

model equation LaTeX export

SEM Quarto report template

loadings, factor variances, regressions, covariances, and residuals as
condition factors through lavaan parameter conditions

MCAR missing-data rate conditions

MAR and MNAR missing-data mechanisms with target and driver controls

Nonnormality conditions through lavaan skewness and excess kurtosis

initial model misspecification presets

initial multiple-group SEM support

### Phase 4: HPC-ready execution

`targets` plus scheduler examples

SEM `targets` example

SLURM template

condition sharding

checkpoint validation

reproducible environment lockfiles

## Development status

`mcsimr` is ready for its first CRAN submission (`0.1.0`). Continuous
and ordinal `lavaan` SEM, OLS regression, and the universal custom R
simulation engine
([`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md)
/
[`custom_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md)),
along with checkpointed and sharded execution, Morris, White, and
Crowther (2019) replication planning, reporting helpers, Quarto export,
and the local Shiny workbench are implemented and tested.

## License

MIT.
