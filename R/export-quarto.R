#' Export a simulation as a rerunnable Quarto project
#'
#' Writes a self-contained project directory containing the specification, a
#' `run.R` script that reruns the study, and a Quarto report that sources it.
#' The simulation is not run during the export. Rendering the report requires
#' the Quarto command line tool.
#'
#' @inheritParams run_simulation_study
#' @param path Directory to create for the exported project.
#' @param overwrite Whether an existing directory at `path` may be written
#'   into. Existing template files are replaced.
#' @param workers Number of parallel workers written into the generated
#'   `run.R` script.
#' @param checkpoint_dir Checkpoint directory written into the generated
#'   `run.R` script, relative to the project directory.
#'
#' @return The normalized path of the project directory, invisibly. Called
#'   for the side effect of writing the project files to `path`.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
#' project <- file.path(tempdir(), "mcsimr-report")
#' export_quarto_project(spec, project)
#' list.files(project)
#' unlink(project, recursive = TRUE)
#' @export
export_quarto_project <- function(spec,
                                  path,
                                  overwrite = FALSE,
                                  workers = 1L,
                                  checkpoint_dir = "results/checkpoints") {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) {
    stop("`path` must be a non-empty directory path.", call. = FALSE)
  }
  if (any(charToRaw(path) == as.raw(0L)) || grepl("[[:cntrl:]]", path)) {
    stop("`path` contains an invalid control character.", call. = FALSE)
  }
  if (is_sem_spec(spec)) {
    validate_sem_spec(spec)
  } else if (is_custom_spec(spec)) {
    validate_custom_spec(spec)
  } else {
    validate_ols_spec(spec)
  }
  workers <- normalize_workers(workers)
  if (!is.null(checkpoint_dir)) {
    checkpoint_dir <- validate_scalar_string(checkpoint_dir, "checkpoint_dir")
  }
  if (dir.exists(path) && !overwrite) {
    stop("Export path already exists. Use overwrite = TRUE to replace template files.", call. = FALSE)
  }
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(path, "R"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(path, "results"), recursive = TRUE, showWarnings = FALSE)

  template_dir <- system.file("templates", "quarto", package = "mcsimr")
  if (nzchar(template_dir)) {
    file.copy(list.files(template_dir, full.names = TRUE, all.files = FALSE), path, recursive = TRUE, overwrite = TRUE)
  } else {
    writeLines(c("project:", "  type: website"), file.path(path, "_quarto.yml"))
    writeLines(default_index_qmd(), file.path(path, "index.qmd"))
    writeLines(default_simulation_script(), file.path(path, "R", "simulation.R"))
  }

  yaml::write_yaml(spec_for_yaml(spec), file.path(path, "spec.yml"))
  saveRDS(spec, file.path(path, "spec.rds"))
  writeLines(c(
    "library(mcsimr)",
    "",
    "spec <- readRDS('spec.rds')",
    "dir.create('results', showWarnings = FALSE)",
    sprintf(
      "study <- run_simulation_study(spec, workers = %dL, checkpoint_dir = %s, output_dir = 'results')",
      workers,
      deparse1(checkpoint_dir)
    ),
    "results <- study$raw_results",
    "summary <- study$summary",
    "apa_table <- study$apa_tables",
    "run_manifest <- study$run_manifest",
    "failure_summary <- study$failure_summary",
    "runtime_estimate <- study$runtime_estimate",
    "diagnostics <- study$diagnostics",
    "missingness_diagnostics <- study$missingness_diagnostics",
    "truth_map <- study$truth_map",
    "reporting_checklist <- study$reporting_checklist",
    "readiness <- study$readiness",
    "readiness_decision <- study$readiness_decision",
    "reproducibility <- study$reproducibility",
    "publication_recommendations <- study$publication_recommendations",
    "publication_summary <- study$publication_summary",
    "methods_text <- study$methods_text",
    "equations_latex <- study$equations_latex",
    "writeLines(equations_latex, 'results/model-equations.tex')",
    "writeLines(apa_table$markdown, 'results/apa-table.md')",
    "write_apa_html(apa_table, 'results/apa-table.html')",
    "write_apa_word(apa_table, 'results/apa-table.doc')",
    "writeLines(methods_text, 'results/methods-text.md')",
    "if (nrow(run_manifest)) utils::write.csv(run_manifest, 'results/run-manifest.csv', row.names = FALSE)",
    "if (nrow(failure_summary)) utils::write.csv(failure_summary, 'results/failure-summary.csv', row.names = FALSE)",
    "if (nrow(runtime_estimate)) utils::write.csv(runtime_estimate, 'results/runtime-estimate.csv', row.names = FALSE)",
    "utils::write.csv(diagnostics, 'results/diagnostics.csv', row.names = FALSE)",
    "if (nrow(missingness_diagnostics)) utils::write.csv(missingness_diagnostics, 'results/missingness-diagnostics.csv', row.names = FALSE)",
    "if (nrow(truth_map)) utils::write.csv(truth_map, 'results/truth-map.csv', row.names = FALSE)",
    "utils::write.csv(reporting_checklist, 'results/reporting-checklist.csv', row.names = FALSE)",
    "utils::write.csv(readiness, 'results/readiness.csv', row.names = FALSE)",
    "utils::write.csv(readiness_decision, 'results/readiness-decision.csv', row.names = FALSE)",
    "utils::write.csv(publication_recommendations, 'results/publication-recommendations.csv', row.names = FALSE)",
    "write_reproducibility_manifest(reproducibility, 'results/reproducibility.yml')",
    "write_publication_summary(publication_summary, 'results/publication-summary.md')",
    "save_publication_plots(summary, diagnostics, 'results/publication-figures')"
  ), file.path(path, "run.R"))

  invisible(normalizePath(path, winslash = "/", mustWork = FALSE))
}

default_index_qmd <- function() {
  c(
    "---",
    "title: 'Monte Carlo Simulation Report'",
    "format: html",
    "execute:",
    "  echo: true",
    "---",
    "",
    "```{r}",
    "source('run.R')",
    "summary",
    "```"
  )
}

default_simulation_script <- function() {
  c(
    "# Custom helper functions for exported simulations can be placed here.",
    "# The default project uses mcsimr directly."
  )
}

#' Launch the mcsimr Shiny workbench
#'
#' Opens the point-and-click interface for designing, running, and exporting
#' simulation studies. The app needs the suggested packages \pkg{shiny} and
#' \pkg{bslib}.
#'
#' @param ... Arguments passed to [shiny::runApp()], such as `port` or
#'   `launch.browser`.
#'
#' @return Called for its side effect of running the app. The function
#'   normally does not return until the app is stopped; it then returns the
#'   value of [shiny::runApp()], invisibly.
#'
#' @examples
#' if (interactive()) {
#'   use_mcsimr_app()
#' }
#' @export
use_mcsimr_app <- function(...) {
  needed <- c("shiny", "bslib")
  absent <- needed[!vapply(needed, requireNamespace, logical(1L), quietly = TRUE)]
  if (length(absent)) {
    stop(
      "The mcsimr app needs the following package(s): ",
      paste(absent, collapse = ", "),
      ". Install them with install.packages().",
      call. = FALSE
    )
  }
  app_dir <- system.file("shiny", package = "mcsimr")
  if (!nzchar(app_dir)) {
    stop("Could not find the installed Shiny app directory.", call. = FALSE)
  }
  invisible(shiny::runApp(app_dir, ...))
}
