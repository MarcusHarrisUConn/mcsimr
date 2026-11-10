#' mcsimr: Design, Run, and Report Monte Carlo Simulation Studies
#'
#' mcsimr organizes a Monte Carlo simulation study around an explicit
#' specification object, so that the design, the run, and the report stay in
#' step with one another.
#'
#' @section Workflow:
#' 1. Describe the design with [ols_sim_spec()] or [sem_sim_spec()].
#' 2. Review it with [validate_simulation_design()] and
#'    [simulation_readiness()].
#' 3. Run it with [run_simulation_study()], optionally with parallel workers
#'    and checkpoints. Large designs can be split with
#'    [run_simulation_shard()].
#' 4. Inspect `study$summary`, [simulation_diagnostics()], and the plots from
#'    [plot_metric()].
#' 5. Report it with [apa_metric_table()], [simulation_methods_text()],
#'    [reproducibility_manifest()], or a complete rerunnable project from
#'    [export_quarto_project()].
#'
#' The same workflow is available without code through the Shiny app started
#' by [use_mcsimr_app()].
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
