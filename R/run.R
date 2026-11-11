#' Run a single replication or condition
#'
#' Low-level building blocks behind [run_ols_simulation()]. They are exported
#' so individual replications can be reproduced and inspected, for example
#' when debugging a surprising result.
#'
#' Each replication sets its own seed, derived from the base seed, the
#' condition identifier, and the replication identifier. The caller's random
#' number generator state is restored afterwards.
#'
#' @param spec A simulation specification. `run_replication()` needs one
#'   created by [ols_sim_spec()]. `run_condition()` also accepts one created
#'   by [sem_sim_spec()].
#' @param n Sample size for the replication.
#' @param rep_id Replication identifier.
#' @param condition_id Condition identifier.
#' @param condition A one-row data frame taken from
#'   [simulation_condition_grid()].
#' @param workers Number of local parallel workers.
#'
#' @return A data frame with one row per fitted coefficient (and per
#'   replication, for `run_condition()`), in the format described in
#'   [run_ols_simulation()].
#'
#' @examples
#' spec <- ols_sim_spec(n = 50, reps = 3, betas = c(0.2, 0))
#' run_replication(spec, n = 50, rep_id = 1)
#'
#' grid <- simulation_condition_grid(spec)
#' run_condition(spec, grid[1, ])
#' @export
run_replication <- function(spec, n, rep_id, condition_id = 1L) {
  validate_ols_spec(spec)
  withr::local_preserve_seed()
  set_replication_seed(spec$seed, condition_id, rep_id)
  if (is.null(spec$current_predictor_correlation)) {
    spec$current_predictor_correlation <- spec$predictor_correlation[1L]
  }
  if (is.null(spec$current_error_sd)) {
    spec$current_error_sd <- spec$error_sd[1L]
  }
  dat <- generate_ols_data(
    n = n,
    betas = spec$betas,
    intercept = spec$intercept,
    predictor_correlation = spec$current_predictor_correlation,
    error_sd = spec$current_error_sd
  )

  fit <- tryCatch(fit_ols_model(dat, spec$fitted_formula), error = identity)
  if (inherits(fit, "error")) {
    return(data.frame(
      condition_id = condition_id,
      n = n,
      predictor_correlation = spec$current_predictor_correlation,
      error_sd = spec$current_error_sd,
      rep_id = rep_id,
      term = NA_character_,
      estimate = NA_real_,
      std_error = NA_real_,
      statistic = NA_real_,
      p_value = NA_real_,
      conf_low = NA_real_,
      conf_high = NA_real_,
      true_value = NA_real_,
      alpha = spec$alpha,
      converged = FALSE,
      error = conditionMessage(fit),
      stringsAsFactors = FALSE
    ))
  }

  estimates <- extract_ols_estimates(fit, spec$betas, spec$alpha)
  estimates$condition_id <- condition_id
  estimates$n <- n
  estimates$predictor_correlation <- spec$current_predictor_correlation
  estimates$error_sd <- spec$current_error_sd
  estimates$rep_id <- rep_id
  estimates$alpha <- spec$alpha
  estimates$converged <- TRUE
  estimates$error <- NA_character_
  estimates[c("condition_id", "n", "rep_id", "term", "estimate", "std_error",
              "predictor_correlation", "error_sd", "statistic", "p_value",
              "conf_low", "conf_high", "true_value", "alpha", "converged",
              "error")]
}

#' @rdname run_replication
#' @export
run_condition <- function(spec, condition, workers = 1L) {
  if (is_sem_spec(spec)) validate_sem_spec(spec) else validate_ols_spec(spec)
  run_condition_replications(spec, condition, workers = workers)
}

is_sem_spec <- function(spec) {
  identical(spec$type, "sem") || inherits(spec, "mcsimr_sem_spec")
}

normalize_workers <- function(workers) {
  workers <- suppressWarnings(as.integer(workers)[1L])
  if (is.na(workers) || workers < 1L) {
    stop("`workers` must be a positive whole number.", call. = FALSE)
  }
  workers
}

# One replication of either engine. This is the function shipped to parallel
# workers, so it must only depend on its arguments and the mcsimr namespace.
replication_task <- function(rep_id, spec, condition) {
  if (is_sem_spec(spec)) {
    return(run_sem_replication(spec, condition, rep_id))
  }
  spec$current_predictor_correlation <- condition$predictor_correlation
  spec$current_error_sd <- condition$error_sd
  run_replication(spec, condition$n, rep_id, condition$condition_id)
}

# Run every replication of one condition. When `cluster` is supplied it is
# reused (and left running); otherwise a temporary cluster is created when
# `workers > 1`.
run_condition_replications <- function(spec, condition, workers = 1L, cluster = NULL) {
  reps <- seq_len(spec$reps)
  if (is.null(cluster)) {
    workers <- normalize_workers(workers)
    if (workers > 1L) {
      cluster <- parallel::makeCluster(workers)
      on.exit(parallel::stopCluster(cluster), add = TRUE)
    }
  }

  pieces <- if (is.null(cluster)) {
    lapply(reps, replication_task, spec = spec, condition = condition)
  } else {
    parallel::parLapply(cluster, reps, replication_task, spec = spec, condition = condition)
  }

  do.call(rbind, pieces)
}

# Seeds are derived in double precision so large condition or replication
# identifiers cannot overflow R's 32-bit integers (which would yield NA and a
# silently random seed).
replication_seed <- function(seed, condition_id, rep_id) {
  value <- as.numeric(seed)[1L] +
    as.numeric(condition_id)[1L] * 1000003 +
    as.numeric(rep_id)[1L] * 9176
  if (!is.finite(value)) {
    stop("`seed`, `condition_id`, and `rep_id` must be finite numbers.", call. = FALSE)
  }
  as.integer(value %% .Machine$integer.max)
}

set_replication_seed <- function(seed, condition_id, rep_id) {
  value <- replication_seed(seed, condition_id, rep_id)
  set.seed(
    value,
    kind = "Mersenne-Twister",
    normal.kind = "Inversion",
    sample.kind = "Rejection"
  )
  invisible(value)
}

#' Run the raw replications of a simulation
#'
#' Runs every replication of every condition and returns the raw,
#' replication-level estimates. Most users should call
#' [run_simulation_study()], which also summarizes and documents the run.
#'
#' With `checkpoint_dir` set, each completed condition is saved as
#' `condition_NNN.rds` alongside a `run-manifest.csv` and a copy of the
#' specification. An interrupted run can then be continued by calling the
#' function again with `resume = TRUE`. Nothing is written to disk when
#' `checkpoint_dir` is `NULL`.
#'
#' Replication seeds depend only on the base seed, the condition identifier,
#' and the replication identifier, so results are identical for any number of
#' workers and for any subset of conditions. The caller's random number
#' generator state is left unchanged.
#'
#' @param spec A simulation specification created by [ols_sim_spec()] (for
#'   `run_ols_simulation()`) or [sem_sim_spec()] (for `run_sem_simulation()`).
#' @param workers Number of local parallel workers. Values above 1 start a
#'   socket cluster with [parallel::makeCluster()] that is reused across
#'   conditions and stopped when the run ends. See [available_cores()].
#' @param checkpoint_dir Directory for checkpointed condition results and the
#'   run manifest, or `NULL` (the default) to keep everything in memory.
#' @param resume Whether valid checkpoint files already in `checkpoint_dir`
#'   are reused instead of rerun.
#' @param condition_ids Optional condition identifiers to run. Defaults to
#'   the whole condition grid.
#'
#' @return A data frame with one row per estimated parameter per replication.
#'   Both engines return `condition_id`, `n`, `rep_id`, `term`, `estimate`,
#'   `std_error`, `statistic`, `p_value`, `conf_low`, `conf_high`,
#'   `true_value` (`NA` when the population value is unknown), `alpha`,
#'   `converged`, and `error` (the error message for a failed replication,
#'   otherwise `NA`).
#'
#'   OLS results add `predictor_correlation` and `error_sd`. SEM results add
#'   the design columns `estimator`, `missing_rate`, `missing_mechanism`,
#'   `skewness`, `kurtosis`, and `parameter_conditions`; the lavaan parameter
#'   columns `group`, `lhs`, `op`, and `rhs`; `improper_solution`; the
#'   observed missingness counts and rates; and the fit indices `cfi`, `tli`,
#'   `rmsea`, and `srmr`.
#'
#' @seealso [summarize_ols_results()], [collect_checkpoint_results()],
#'   [retry_failed_conditions()]
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 10, betas = c(0.2, 0))
#' raw <- run_ols_simulation(spec)
#' head(raw)
#'
#' preset <- sem_model_preset("one_factor_cfa")
#' sem_spec <- sem_sim_spec(
#'   preset$population_model,
#'   preset$fitted_model,
#'   n = 200,
#'   reps = 3
#' )
#' sem_raw <- run_sem_simulation(sem_spec)
#' head(sem_raw[c("rep_id", "term", "estimate", "true_value", "converged")])
#' @export
run_ols_simulation <- function(spec,
                               workers = 1L,
                               checkpoint_dir = NULL,
                               resume = TRUE,
                               condition_ids = NULL) {
  validate_ols_spec(spec)
  grid <- subset_condition_grid(condition_grid(spec), condition_ids = condition_ids)
  run_condition_grid(spec, grid, workers = workers, checkpoint_dir = checkpoint_dir, resume = resume)
}

# Shared engine loop: runs each condition in `grid`, reusing one parallel
# cluster for the whole run and writing checkpoints plus the run manifest.
run_condition_grid <- function(spec, grid, workers = 1L, checkpoint_dir = NULL, resume = TRUE) {
  workers <- normalize_workers(workers)

  if (!is.null(checkpoint_dir)) {
    dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)
    yaml::write_yaml(spec, file.path(checkpoint_dir, "spec.yml"))
    initialize_run_manifest(grid, checkpoint_dir)
  }

  cluster <- NULL
  on.exit(if (!is.null(cluster)) parallel::stopCluster(cluster), add = TRUE)

  results <- vector("list", nrow(grid))
  for (i in seq_len(nrow(grid))) {
    condition <- grid[i, , drop = FALSE]
    checkpoint_file <- if (!is.null(checkpoint_dir)) {
      condition_checkpoint_path(checkpoint_dir, condition$condition_id)
    } else {
      NULL
    }

    if (resume && !is.null(checkpoint_file) && file.exists(checkpoint_file)) {
      checkpoint_result <- tryCatch(
        read_condition_checkpoint(checkpoint_file, condition_id = condition$condition_id),
        error = identity
      )
      if (!inherits(checkpoint_result, "error")) {
        update_run_manifest(
          checkpoint_dir = checkpoint_dir,
          condition_id = condition$condition_id,
          status = "resumed",
          finished_at = current_manifest_time(),
          n_rows = nrow(checkpoint_result),
          error = NA_character_,
          resumed_from_checkpoint = TRUE
        )
        results[[i]] <- checkpoint_result
        next
      }
      update_run_manifest(
        checkpoint_dir = checkpoint_dir,
        condition_id = condition$condition_id,
        status = "queued",
        error = paste("Invalid checkpoint, rerunning:", conditionMessage(checkpoint_result)),
        resumed_from_checkpoint = FALSE
      )
    }

    started <- Sys.time()
    update_run_manifest(
      checkpoint_dir = checkpoint_dir,
      condition_id = condition$condition_id,
      status = "running",
      started_at = format(started, "%Y-%m-%d %H:%M:%S"),
      error = NA_character_,
      resumed_from_checkpoint = FALSE,
      increment_attempt = TRUE
    )
    condition_result <- tryCatch(
      {
        if (workers > 1L && is.null(cluster)) {
          cluster <- parallel::makeCluster(workers)
        }
        run_condition_replications(spec, condition, cluster = cluster)
      },
      error = identity
    )
    if (inherits(condition_result, "error")) {
      update_run_manifest(
        checkpoint_dir = checkpoint_dir,
        condition_id = condition$condition_id,
        status = "failed",
        finished_at = current_manifest_time(),
        duration_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
        error = conditionMessage(condition_result),
        resumed_from_checkpoint = FALSE
      )
      stop(conditionMessage(condition_result), call. = FALSE)
    }
    if (!is.null(checkpoint_file)) {
      saveRDS(condition_result, checkpoint_file)
    }
    update_run_manifest(
      checkpoint_dir = checkpoint_dir,
      condition_id = condition$condition_id,
      status = "completed",
      finished_at = current_manifest_time(),
      duration_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
      n_rows = nrow(condition_result),
      error = NA_character_,
      resumed_from_checkpoint = FALSE
    )
    results[[i]] <- condition_result
  }

  out <- do.call(rbind, results)
  rownames(out) <- NULL
  out
}

#' Run, summarize, and document a simulation study
#'
#' The main entry point of the package. It runs the raw replications for an
#' OLS or SEM specification, summarizes them, and assembles everything needed
#' to report the study: tables, diagnostics, a reporting checklist, methods
#' text, and reproducibility metadata.
#'
#' Nothing is written to disk unless `checkpoint_dir` or `output_dir` is
#' supplied. With `output_dir` set, the bundle is saved as
#' `simulation-study.rds` together with CSV files of the raw results and
#' summaries, the tables in Markdown, HTML, and Word-readable form, the
#' methods text, the reproducibility manifest, and PNG figures.
#'
#' @inheritParams run_ols_simulation
#' @param spec A simulation specification created by [ols_sim_spec()] or
#'   [sem_sim_spec()].
#' @param output_dir Optional directory in which to write the study bundle,
#'   CSV files, tables, text, and figures.
#'
#' @return A list of class `"mcsimr_study"` with the elements:
#'   \describe{
#'     \item{`spec`}{The simulation specification.}
#'     \item{`equations_latex`}{Model equations as LaTeX strings.}
#'     \item{`raw_results`}{Replication-level estimates; see
#'       [run_ols_simulation()].}
#'     \item{`summary`}{Performance metrics by condition and parameter; see
#'       [summarize_ols_results()].}
#'     \item{`apa_tables`}{Formatted table from [apa_metric_table()].}
#'     \item{`run_manifest`, `failure_summary`, `runtime_estimate`}{Run
#'       status data frames; empty unless `checkpoint_dir` was used.}
#'     \item{`diagnostics`}{Checks from [simulation_diagnostics()].}
#'     \item{`missingness_diagnostics`, `truth_map`}{SEM audit tables from
#'       [missingness_diagnostics()] and [sem_truth_map()]; empty data frames
#'       for OLS studies.}
#'     \item{`reporting_checklist`}{From [publication_checklist()].}
#'     \item{`readiness`, `readiness_decision`}{From [simulation_readiness()]
#'       and [readiness_decision()].}
#'     \item{`reproducibility`}{From [reproducibility_manifest()].}
#'     \item{`publication_recommendations`, `publication_summary`}{From
#'       [publication_recommendations()] and [publication_summary_text()].}
#'     \item{`methods_text`}{From [simulation_methods_text()].}
#'     \item{`metric_catalog`}{From [metric_catalog()].}
#'     \item{`created_at`}{Time the bundle was created.}
#'   }
#'
#' @seealso [run_simulation_shard()] to split a large design across jobs,
#'   [export_quarto_project()] to create a rerunnable report.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
#' study <- run_simulation_study(spec)
#' study
#' study$summary
#' study$diagnostics
#'
#' # Checkpoint the run and write every report file to a directory
#' out <- file.path(tempdir(), "mcsimr-example")
#' study <- run_simulation_study(
#'   spec,
#'   checkpoint_dir = file.path(out, "checkpoints"),
#'   output_dir = file.path(out, "results")
#' )
#' list.files(file.path(out, "results"))
#' unlink(out, recursive = TRUE)
#' @export
run_simulation_study <- function(spec,
                                 workers = 1L,
                                 checkpoint_dir = NULL,
                                 resume = TRUE,
                                 output_dir = NULL,
                                 condition_ids = NULL) {
  if (identical(spec$type, "sem") || inherits(spec, "mcsimr_sem_spec")) {
    validate_sem_spec(spec)
    raw <- run_sem_simulation(
      spec = spec,
      workers = workers,
      checkpoint_dir = checkpoint_dir,
      resume = resume,
      condition_ids = condition_ids
    )
    summary <- summarize_sem_results(raw, metrics = spec$metrics)
    truth_map <- sem_truth_map(spec$population_model, spec$fitted_model, std_lv = spec$std_lv)
    missingness <- missingness_diagnostics(raw)
  } else {
    validate_ols_spec(spec)
    raw <- run_ols_simulation(
      spec = spec,
      workers = workers,
      checkpoint_dir = checkpoint_dir,
      resume = resume,
      condition_ids = condition_ids
    )
    summary <- summarize_ols_results(raw, metrics = spec$metrics)
    truth_map <- data.frame()
    missingness <- data.frame()
  }
  apa <- apa_metric_table(summary, metrics = spec$metrics)

  manifest <- if (!is.null(checkpoint_dir)) read_run_manifest(checkpoint_dir) else data.frame()
  failure_summary <- run_failure_summary(manifest)
  runtime_estimate <- runtime_estimate_from_manifest(
    manifest,
    total_conditions = if (is.null(condition_ids)) nrow(simulation_condition_grid(spec)) else length(condition_ids)
  )
  diagnostics <- simulation_diagnostics(raw, summary, spec = spec)
  reporting_checklist <- publication_checklist(spec)
  readiness <- simulation_readiness(spec)
  readiness_summary <- readiness_decision(readiness, diagnostics, reporting_checklist)
  reproducibility <- reproducibility_manifest(spec, raw_results = raw, summary = summary)
  publication_recommendations_tbl <- publication_recommendations(diagnostics, reporting_checklist)
  publication_summary <- publication_summary_text(
    spec,
    diagnostics,
    reporting_checklist,
    publication_recommendations_tbl
  )

  bundle <- list(
    spec = spec,
    equations_latex = spec_equations(spec),
    raw_results = raw,
    summary = summary,
    apa_tables = apa,
    run_manifest = manifest,
    failure_summary = failure_summary,
    runtime_estimate = runtime_estimate,
    diagnostics = diagnostics,
    missingness_diagnostics = missingness,
    truth_map = truth_map,
    reporting_checklist = reporting_checklist,
    readiness = readiness,
    readiness_decision = readiness_summary,
    reproducibility = reproducibility,
    publication_recommendations = publication_recommendations_tbl,
    publication_summary = publication_summary,
    methods_text = simulation_methods_text(spec),
    metric_catalog = metric_catalog(spec$type),
    created_at = as.character(Sys.time())
  )
  class(bundle) <- c("mcsimr_study", "list")

  if (!is.null(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    saveRDS(bundle, file.path(output_dir, "simulation-study.rds"))
    utils::write.csv(raw, file.path(output_dir, "raw-results.csv"), row.names = FALSE)
    utils::write.csv(summary, file.path(output_dir, "metric-summary.csv"), row.names = FALSE)
    if (nrow(bundle$run_manifest)) {
      utils::write.csv(bundle$run_manifest, file.path(output_dir, "run-manifest.csv"), row.names = FALSE)
    }
    if (nrow(bundle$failure_summary)) {
      utils::write.csv(bundle$failure_summary, file.path(output_dir, "failure-summary.csv"), row.names = FALSE)
    }
    if (nrow(bundle$runtime_estimate)) {
      utils::write.csv(bundle$runtime_estimate, file.path(output_dir, "runtime-estimate.csv"), row.names = FALSE)
    }
    utils::write.csv(diagnostics, file.path(output_dir, "diagnostics.csv"), row.names = FALSE)
    if (nrow(missingness)) {
      utils::write.csv(missingness, file.path(output_dir, "missingness-diagnostics.csv"), row.names = FALSE)
    }
    if (nrow(truth_map)) {
      utils::write.csv(truth_map, file.path(output_dir, "truth-map.csv"), row.names = FALSE)
    }
    utils::write.csv(reporting_checklist, file.path(output_dir, "reporting-checklist.csv"), row.names = FALSE)
    utils::write.csv(readiness, file.path(output_dir, "readiness.csv"), row.names = FALSE)
    utils::write.csv(readiness_summary, file.path(output_dir, "readiness-decision.csv"), row.names = FALSE)
    utils::write.csv(publication_recommendations_tbl, file.path(output_dir, "publication-recommendations.csv"), row.names = FALSE)
    write_reproducibility_manifest(reproducibility, file.path(output_dir, "reproducibility.yml"))
    write_publication_summary(publication_summary, file.path(output_dir, "publication-summary.md"))
    write_apa_tables(apa, file.path(output_dir, "apa-tables.md"))
    write_apa_html(apa, file.path(output_dir, "apa-tables.html"))
    write_apa_word(apa, file.path(output_dir, "apa-tables.doc"))
    writeLines(bundle$methods_text, file.path(output_dir, "methods-text.md"))
    save_metric_plots(summary, file.path(output_dir, "figures"))
    save_publication_plots(summary, diagnostics, file.path(output_dir, "publication-figures"))
  }

  bundle
}
