# Package index

## Package overview & Shiny workbench

- [`mcsimr`](https://marcusharrisphd.com/mcsimr/reference/mcsimr-package.md)
  [`mcsimr-package`](https://marcusharrisphd.com/mcsimr/reference/mcsimr-package.md)
  : mcsimr: Design, Run, and Report Monte Carlo Simulation Studies
- [`use_mcsimr_app()`](https://marcusharrisphd.com/mcsimr/reference/use_mcsimr_app.md)
  : Launch the mcsimr Shiny workbench
- [`mcsimr_optional_packages()`](https://marcusharrisphd.com/mcsimr/reference/mcsimr_optional_packages.md)
  [`install_mcsimr_extras()`](https://marcusharrisphd.com/mcsimr/reference/mcsimr_optional_packages.md)
  : Inspect and install optional CRAN packages used across the mcsimr
  suite

## Simulation specifications & model presets

- [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  : Specify an ordinary least squares simulation study
- [`ols_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/ols_model_presets.md)
  [`ols_model_preset()`](https://marcusharrisphd.com/mcsimr/reference/ols_model_presets.md)
  : Ready-made OLS simulation templates
- [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
  : Specify a structural equation model simulation study
- [`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md)
  : Specify a custom Monte Carlo simulation study
- [`custom_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md)
  [`custom_model_preset()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md)
  : Ready-made custom simulation templates for advanced models
- [`print(`*`<mcsimr_spec>`*`)`](https://marcusharrisphd.com/mcsimr/reference/print.mcsimr_spec.md)
  [`print(`*`<mcsimr_study>`*`)`](https://marcusharrisphd.com/mcsimr/reference/print.mcsimr_spec.md)
  [`summary(`*`<mcsimr_study>`*`)`](https://marcusharrisphd.com/mcsimr/reference/print.mcsimr_spec.md)
  [`plot(`*`<mcsimr_study>`*`)`](https://marcusharrisphd.com/mcsimr/reference/print.mcsimr_spec.md)
  [`print(`*`<mcsimr_replication_plan>`*`)`](https://marcusharrisphd.com/mcsimr/reference/print.mcsimr_spec.md)
  : Print, summarize, and plot simulation objects
- [`metric_catalog()`](https://marcusharrisphd.com/mcsimr/reference/metric_catalog.md)
  [`default_metrics()`](https://marcusharrisphd.com/mcsimr/reference/metric_catalog.md)
  : Performance metrics available for simulation summaries
- [`default_design_rationale()`](https://marcusharrisphd.com/mcsimr/reference/default_design_rationale.md)
  [`default_metric_rationale()`](https://marcusharrisphd.com/mcsimr/reference/default_design_rationale.md)
  [`default_interpretation_plan()`](https://marcusharrisphd.com/mcsimr/reference/default_design_rationale.md)
  : Default rationale text for simulation specifications

## SEM models & parameter conditions

- [`sem_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_presets.md)
  [`sem_model_preset()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_presets.md)
  : Ready-made SEM population and analysis models
- [`sem_parameter_conditions()`](https://marcusharrisphd.com/mcsimr/reference/sem_parameter_conditions.md)
  : Vary population parameters across SEM simulation conditions
- [`sem_model_parameters()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_parameters.md)
  : List the parameters of a lavaan model
- [`sem_misspecification_presets()`](https://marcusharrisphd.com/mcsimr/reference/sem_misspecification_presets.md)
  [`apply_sem_misspecification()`](https://marcusharrisphd.com/mcsimr/reference/sem_misspecification_presets.md)
  : Fitted-model misspecification presets
- [`sem_condition_grid()`](https://marcusharrisphd.com/mcsimr/reference/sem_condition_grid.md)
  : Build the crossed condition grid for an SEM simulation
- [`sem_truth_map()`](https://marcusharrisphd.com/mcsimr/reference/sem_truth_map.md)
  : Map fitted SEM parameters to their population values

## Design review & replication planning

- [`validate_simulation_design()`](https://marcusharrisphd.com/mcsimr/reference/validate_simulation_design.md)
  : Validate a simulation design before running it
- [`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md)
  : Review whether a design is ready for its intended use
- [`readiness_decision()`](https://marcusharrisphd.com/mcsimr/reference/readiness_decision.md)
  : Reduce readiness checks to a single decision
- [`plan_replications()`](https://marcusharrisphd.com/mcsimr/reference/plan_replications.md)
  : Plan the number of Monte Carlo replications for a target precision
- [`sem_design_summary()`](https://marcusharrisphd.com/mcsimr/reference/sem_design_summary.md)
  [`sem_design_warnings()`](https://marcusharrisphd.com/mcsimr/reference/sem_design_summary.md)
  : Summarize and sanity-check an SEM design

## Execution, parallelism, checkpoints & HPC sharding

- [`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md)
  : Run, summarize, and document a simulation study
- [`run_custom_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md)
  [`run_sem_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md)
  [`run_ols_simulation()`](https://marcusharrisphd.com/mcsimr/reference/run_ols_simulation.md)
  : Run the raw replications of a simulation
- [`run_replication()`](https://marcusharrisphd.com/mcsimr/reference/run_replication.md)
  [`run_condition()`](https://marcusharrisphd.com/mcsimr/reference/run_replication.md)
  : Run a single replication or condition
- [`available_cores()`](https://marcusharrisphd.com/mcsimr/reference/available_cores.md)
  : Count the CPU cores available for simulation workers
- [`simulation_condition_grid()`](https://marcusharrisphd.com/mcsimr/reference/simulation_condition_grid.md)
  : List the conditions in a simulation design
- [`condition_shards()`](https://marcusharrisphd.com/mcsimr/reference/condition_shards.md)
  : Assign simulation conditions to shards
- [`run_simulation_shard()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_shard.md)
  : Run one shard of a simulation study
- [`collect_checkpoint_results()`](https://marcusharrisphd.com/mcsimr/reference/collect_checkpoint_results.md)
  : Collect raw results from checkpoint files
- [`retry_failed_conditions()`](https://marcusharrisphd.com/mcsimr/reference/retry_failed_conditions.md)
  : Rerun the failed conditions of a checkpointed simulation
- [`run_manifest_path()`](https://marcusharrisphd.com/mcsimr/reference/run_manifest_path.md)
  [`read_run_manifest()`](https://marcusharrisphd.com/mcsimr/reference/run_manifest_path.md)
  : Locate and read a run manifest
- [`run_failure_summary()`](https://marcusharrisphd.com/mcsimr/reference/run_failure_summary.md)
  [`runtime_estimate_from_manifest()`](https://marcusharrisphd.com/mcsimr/reference/run_failure_summary.md)
  : Summarize run status and estimate remaining runtime

## Summaries, tables & visual diagnostics

- [`summarize_custom_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md)
  [`summarize_ols_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md)
  [`summarize_sem_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md)
  : Summarize raw simulation results into performance metrics
- [`apa_metric_table()`](https://marcusharrisphd.com/mcsimr/reference/apa_metric_table.md)
  : Format a metric summary as an APA-style table
- [`write_apa_tables()`](https://marcusharrisphd.com/mcsimr/reference/write_apa_tables.md)
  [`write_apa_html()`](https://marcusharrisphd.com/mcsimr/reference/write_apa_tables.md)
  [`write_apa_word()`](https://marcusharrisphd.com/mcsimr/reference/write_apa_tables.md)
  : Write an APA-style table to a file
- [`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)
  [`plot_metric_heatmap()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)
  [`plot_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md)
  : Plot simulation performance metrics and diagnostics
- [`plot_estimates_boxplot()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)
  [`plot_zip()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)
  [`plot_metric_forest()`](https://marcusharrisphd.com/mcsimr/reference/plot_estimates_boxplot.md)
  : Publication-grade simulation plots: boxplots, zip plots, and MCSE
  forest plots
- [`plot_sem_diagram()`](https://marcusharrisphd.com/mcsimr/reference/plot_sem_diagram.md)
  [`plot_model_diagram()`](https://marcusharrisphd.com/mcsimr/reference/plot_sem_diagram.md)
  : Visual path and conceptual diagrams for simulation models
- [`plot_functional_forms()`](https://marcusharrisphd.com/mcsimr/reference/plot_functional_forms.md)
  : Functional Form & Link Function Comparison Visuals and Simulation
  Preset
- [`irt_information_summary()`](https://marcusharrisphd.com/mcsimr/reference/irt_information_summary.md)
  [`plot_irt_curves()`](https://marcusharrisphd.com/mcsimr/reference/irt_information_summary.md)
  : Item Response Theory (1PL-4PL, GRM, PCM, RSM, NRM, MIRT, and NIRT)
  curves and information
- [`save_metric_plots()`](https://marcusharrisphd.com/mcsimr/reference/save_metric_plots.md)
  [`save_publication_plots()`](https://marcusharrisphd.com/mcsimr/reference/save_metric_plots.md)
  : Save a set of simulation figures as PNG files

## Diagnostics, equations & publication reporting

- [`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md)
  : Automated diagnostics for simulation results
- [`missingness_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/missingness_diagnostics.md)
  : Compare requested and observed missing-data rates
- [`publication_checklist()`](https://marcusharrisphd.com/mcsimr/reference/publication_checklist.md)
  : Reporting checklist for a simulation study
- [`publication_recommendations()`](https://marcusharrisphd.com/mcsimr/reference/publication_recommendations.md)
  : Turn diagnostics into recommended next steps
- [`publication_summary_text()`](https://marcusharrisphd.com/mcsimr/reference/publication_summary_text.md)
  [`write_publication_summary()`](https://marcusharrisphd.com/mcsimr/reference/publication_summary_text.md)
  : Draft a plain-language summary of a simulation study
- [`simulation_methods_text()`](https://marcusharrisphd.com/mcsimr/reference/simulation_methods_text.md)
  : Draft a methods paragraph from a simulation specification
- [`sem_model_latex()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_latex.md)
  [`spec_equations()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_latex.md)
  : Convert model syntax to LaTeX equations

## Reproducibility & Quarto export

- [`reproducibility_manifest()`](https://marcusharrisphd.com/mcsimr/reference/reproducibility_manifest.md)
  [`write_reproducibility_manifest()`](https://marcusharrisphd.com/mcsimr/reference/reproducibility_manifest.md)
  : Record the metadata needed to reproduce a simulation
- [`simulation_code()`](https://marcusharrisphd.com/mcsimr/reference/simulation_code.md)
  : Generate a standalone reproducible R script from a specification
- [`export_quarto_project()`](https://marcusharrisphd.com/mcsimr/reference/export_quarto_project.md)
  : Export a simulation as a rerunnable Quarto project
