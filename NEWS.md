# mcsimr 0.1.0

## First CRAN submission

### Correctness

- SEM summaries now score only parameters that the fitted model estimates. Parameters fixed for identification, such as marker loadings or latent variances under `std_lv = TRUE`, were previously reported with bias and zero coverage.
- `simulation_readiness()`, `validate_simulation_design()`, and `sem_design_warnings()` now warn when the fitted model fixes a parameter to a value that differs from the population model, which would make the summaries report a scaling difference as bias.
- SEM presets now match their identification constraint and carry a recommended `std_lv` value. The structural regression and latent mediation presets use residual latent variances of 1, the latent growth and Bollen presets use `std_lv = FALSE`, and the default varied parameters no longer include a fixed latent variance.
- Corrected the residual covariances of the Bollen political democracy preset, which previously defined a population covariance matrix that was not positive definite, and added the missing `y6 ~~ y8` covariance.
- Replication seeds are now computed without integer overflow, so designs with several thousand conditions no longer fall back to an unseeded random state. Seeds for smaller designs are unchanged.
- Simulation functions restore the random number generator state of the calling session.
- `sem_model_latex()` now writes correct equations. A measurement statement such as `f =~ y1 + y2` was printed as `f = y1 + y2`, with the factor as the outcome. Each indicator now gets its own equation, regressions and intercepts on the same variable are combined, variances and covariances are written as statements about the residual where that applies, and underscores are escaped correctly. The new `std_lv` argument shows the identification constraint, and specifications store equations that match their own setting.
- `run_condition()` now accepts SEM specifications as its help page implied.
- The Shiny app can run studies again. Its input check stopped with "subscript out of bounds" whenever every input was valid, and the OLS mode called a function the package did not export.
- The Shiny app now writes checkpoints and Quarto exports to a temporary folder by default instead of a path inside the installed package. Set `options(mcsimr.app_output_dir = )` or type a project folder to keep results.
- `sem_truth_map()` gains a `std_lv` argument and a `free` column, and lists the variances and covariances that lavaan adds automatically.

### New features

- Added the performance metrics `empirical_se`, `model_se`, `mcse_bias`, and `mcse_coverage` (Morris, White, & Crowther, 2019). They are available through the `metrics` argument and are not part of the defaults.
- Added `simulation_condition_grid()`, which lists the conditions and condition identifiers of an OLS or SEM design.
- Added `print()` methods for simulation specifications and study bundles.
- Parallel runs now reuse one worker cluster for the whole run instead of starting a new cluster for every condition.
- Every exported function now has its own help page with a described return value and a runnable example.
- `available_cores()` uses `parallelly`, which replaces the dependency on `future`.

### Earlier development

- Added a local Shiny workbench for designing, running, and exporting Monte Carlo simulation studies.
- Added OLS simulation specifications with sample size, predictor correlation, residual SD, seed, replication count, checkpointing, parallel workers, and APA-style summaries.
- Added lavaan SEM simulation specifications with population and fitted model syntax, estimator conditions, convergence/improper-solution summaries, fit indices, model-equation LaTeX, and Quarto export.
- Added SEM parameter condition grids through `sem_parameter_conditions()`, allowing users to vary loadings, factor variances, residual variances/covariances, regressions, and intercepts across simulation conditions.
- Added `sem_model_presets()` and `sem_model_preset()` with CFA, structural regression, mediation, growth, and Bollen political democracy starting points.
- Added MCAR, MAR, and MNAR missing-data mechanisms with missing target, driver, and slope controls for SEM simulations.
- Added SEM design-inspection helpers for extracting lavaan parameters, summarizing crossed condition grids, and warning users about large or fragile designs before long runs.
- Added formal design validation with lavaan parse checks, parameter-condition checks, missing-data compatibility warnings, and large-run warnings.
- Added initial SEM misspecification presets for omitted residual covariances, cross-loadings, structural paths, factor covariances, loadings, and factor-structure changes.
- Added initial multiple-group SEM support with generated group variables, group labels, group proportions, and group-tagged parameter summaries.
- Added persistent run manifests for checkpointed simulations, including completed, resumed, running, and failed condition status plus checkpoint validation before reuse.
- Added retry support for failed checkpointed conditions.
- Added deterministic condition sharding for HPC/SLURM array workflows, plus checkpoint collection helpers.
- Added failed-condition summaries and pilot-run runtime estimates from run manifests.
- Added APA HTML and Word-ready table exports.
- Added generated methods text from the simulation specification for Quarto reports.
- Added reproducible Quarto project export with serialized simulation specs, runnable code, APA table markdown/HTML/Word files, generated methods text, model equations, raw results, summaries, and figures.
- Added publication-readiness helpers for reproducibility manifests, reviewer-facing reporting checklists, and automated simulation diagnostics.
- Added recommendation and publication-summary helpers that turn diagnostics into next steps for students.
- Added design, metric, and interpretation rationale fields to simulation specifications and the Shiny app.
- Added teaching/publication readiness modes with stricter publication-oriented preliminary checks.
- Added a one-row readiness decision summary for GUI, Quarto, and manuscript workflows.
- Added Shiny input checks, design size summaries, and readiness downloads to reduce setup confusion.
- Added friendlier readiness labels, publication-summary readiness language, and Shiny error handling for run/export failures.
- Fixed convergence-rate summaries to count unique replications rather than parameter rows.
- Added SEM truth-map and missingness diagnostics for reviewer-facing audit trails.
- Fixed replication seeding so OLS and SEM simulations are stable across worker counts.
- Added publication-focused plots, including metric heatmaps and diagnostic severity plots.
- Added a Shinylive browser demo and GitHub Pages deployment.
- Added an explicit lavaan runtime diagnostic for R sessions where CPU-core detection is unavailable.
