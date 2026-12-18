#' mcsimr: Design, Run, and Report Monte Carlo Simulation Studies
#'
#' mcsimr organizes a Monte Carlo simulation study around an explicit
#' specification object, so that the design, the run, and the report stay in
#' step with one another.
#'
#' @section Workflow:
#' 1. Start from a template with [sem_model_presets()], [ols_model_presets()],
#'    or [custom_model_presets()], or build a specification directly with
#'    [sem_sim_spec()] (continuous or ordinal/categorical), [ols_sim_spec()],
#'    or [custom_sim_spec()] (any R data generator and model estimator).
#' 2. Review the design with [validate_simulation_design()] and
#'    [simulation_readiness()], and justify replication counts with
#'    [plan_replications()].
#' 3. Run a quick pilot or full study with [run_simulation_study()], optionally
#'    with parallel workers and checkpoints. Large designs can be split with
#'    [run_simulation_shard()].
#' 4. Inspect `summary(study)`, [simulation_diagnostics()], and `plot(study)` /
#'    [plot_metric()].
#' 5. Report and share the study with [apa_metric_table()],
#'    [simulation_methods_text()], [reproducibility_manifest()],
#'    [simulation_code()], or a rerunnable project from
#'    [export_quarto_project()].
#'
#' The same workflow is available without code through the interactive 'shiny'
#' workbench started by [use_mcsimr_app()].
#'
#' @section Reproducibility:
#' Every replication is seeded from the base seed, its condition identifier,
#' and its replication identifier. Results therefore do not depend on the
#' number of parallel workers, on resuming from checkpoints, or on how
#' conditions are split into shards. The functions never change the random
#' number generator state of the calling session.
#'
#' @keywords internal
"_PACKAGE"
