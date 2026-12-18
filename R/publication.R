#' Reporting checklist for a simulation study
#'
#' Builds a checklist of what a reader or reviewer needs in order to evaluate
#' a simulation study, and marks each item as documented or still needing
#' review based on the specification.
#'
#' @inheritParams run_simulation_study
#'
#' @return A data frame with one row per checklist item and the character
#'   columns `section`, `item`, `status` (`"complete"` or `"review"`), and
#'   `detail`.
#'
#' @references
#' Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
#' studies to evaluate statistical methods. *Statistics in Medicine*, 38(11),
#' 2074-2102. \doi{10.1002/sim.8086}
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 500, betas = c(0.2, 0))
#' publication_checklist(spec)
#' @export
publication_checklist <- function(spec) {
  if (is_sem_spec(spec)) {
    validate_sem_spec(spec)
    model_detail <- "Population and fitted lavaan model syntax are stored in the simulation spec."
    condition_detail <- paste(
      "Crossed conditions include sample size, estimator, missingness, nonnormality,",
      "and any SEM parameter conditions."
    )
  } else if (is_custom_spec(spec)) {
    validate_custom_spec(spec)
    model_detail <- paste("Custom model (`generate` and `analyze` functions stored in spec):", spec$model_label)
    condition_detail <- paste(
      "Manipulated condition factors:",
      paste(spec$condition_cols, collapse = ", ")
    )
  } else {
    validate_ols_spec(spec)
    model_detail <- paste("Fitted formula:", spec$fitted_formula)
    condition_detail <- "Crossed conditions include sample size, predictor correlation, and residual SD."
  }

  reps_status <- if (spec$reps >= 100L) "complete" else "review"
  reps_detail <- if (identical(reps_status, "complete")) {
    paste(spec$reps, "replications per condition.")
  } else {
    paste(spec$reps, "replications per condition; use this as a pilot unless justified.")
  }

  data.frame(
    section = c(
      "Research question", "Design", "Design", "Reproducibility",
      "Reproducibility", "Evaluation", "Evaluation", "Reporting", "Reporting"
    ),
    item = c(
      "State the substantive or methodological question.",
      "Document the data-generating and fitted models.",
      "Justify all manipulated conditions and factor levels.",
      "Record the seed, software versions, and package versions.",
      "Archive raw results, summaries, checkpoints, and code.",
      "Define performance metrics before interpreting results.",
      "State the interpretation plan before reviewing results.",
      "Report convergence, failures, and inadmissible estimates.",
      "Tie conclusions to the research question and design limits."
    ),
    status = c(
      if (has_text(spec$research_question)) "complete" else "review",
      "complete",
      if (has_text(spec$design_rationale)) "complete" else "review",
      if (!is.null(spec$seed) && length(spec$seed) == 1L && is.finite(spec$seed)) "complete" else "review",
      "complete",
      if (length(spec$metrics) && has_text(spec$metric_rationale)) "complete" else "review",
      if (has_text(spec$interpretation_plan)) "complete" else "review",
      "complete",
      "review"
    ),
    detail = c(
      spec$research_question,
      model_detail,
      paste(condition_detail, spec$design_rationale),
      paste("Base random seed:", spec$seed),
      "Exported studies write raw results, metric summaries, manifests, methods text, tables, figures, and reproducibility metadata.",
      paste("Requested metrics:", paste(spec$metrics, collapse = ", "), "|", spec$metric_rationale),
      spec$interpretation_plan,
      "Use simulation_diagnostics() and run manifests to identify fragile conditions.",
      reps_detail
    ),
    stringsAsFactors = FALSE
  )
}

#' Record the metadata needed to reproduce a simulation
#'
#' `reproducibility_manifest()` gathers the seed, a checksum of the
#' specification, the R version, the platform, and the versions of the
#' packages involved. `write_reproducibility_manifest()` saves it as YAML.
#'
#' @inheritParams run_simulation_study
#' @param raw_results,summary Optional raw results and metric summary, used
#'   only to record their row counts.
#' @param manifest A manifest created by `reproducibility_manifest()`.
#' @param path File to write.
#'
#' @return `reproducibility_manifest()` returns a named list with the
#'   elements `generated_at`, `study_name`, `study_type`, the rationale
#'   fields, `seed`, `spec_checksum`, `raw_results_rows`, `summary_rows`, `r`
#'   (R version, platform, and operating system), `packages` (installed
#'   versions, `NA` when a package is absent), and `session_info`.
#'
#'   `write_reproducibility_manifest()` returns `path`, invisibly, and is
#'   called for the side effect of writing the file.
#'
#' @examples
#' spec <- ols_sim_spec(n = 50, reps = 5, betas = 0.2)
#' manifest <- reproducibility_manifest(spec)
#' manifest$seed
#' manifest$r
#'
#' path <- tempfile(fileext = ".yml")
#' write_reproducibility_manifest(manifest, path)
#' unlink(path)
#' @export
reproducibility_manifest <- function(spec, raw_results = NULL, summary = NULL) {
  if (is_sem_spec(spec)) {
    validate_sem_spec(spec)
  } else if (is_custom_spec(spec)) {
    validate_custom_spec(spec)
  } else {
    validate_ols_spec(spec)
  }

  extra_pkgs <- if (is_custom_spec(spec)) spec$packages else character()
  package_names <- unique(c(
    "mcsimr", "lavaan", "parallelly", "withr", "yaml", "shiny", "bslib",
    "knitr", "rmarkdown", "targets", "quarto", "testthat", extra_pkgs
  ))
  package_versions <- stats::setNames(
    lapply(package_names, function(pkg) {
      tryCatch(
        as.character(utils::packageVersion(pkg)),
        error = function(e) NA_character_
      )
    }),
    package_names
  )

  list(
    generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    study_name = spec$study_name,
    study_type = spec$type,
    research_question = spec$research_question,
    design_rationale = spec$design_rationale,
    metric_rationale = spec$metric_rationale,
    interpretation_plan = spec$interpretation_plan,
    seed = spec$seed,
    spec_checksum = object_checksum(spec),
    raw_results_rows = if (is.null(raw_results)) NA_integer_ else nrow(raw_results),
    summary_rows = if (is.null(summary)) NA_integer_ else nrow(summary),
    r = list(
      version = paste(R.version$major, R.version$minor, sep = "."),
      platform = R.version$platform,
      os = paste(Sys.info()[["sysname"]], Sys.info()[["release"]])
    ),
    packages = package_versions,
    session_info = utils::capture.output(utils::sessionInfo())
  )
}

#' @rdname reproducibility_manifest
#' @export
write_reproducibility_manifest <- function(manifest, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(manifest, path)
  invisible(path)
}

#' Automated diagnostics for simulation results
#'
#' Screens a completed run for common problems: failed replications, low
#' convergence, confidence interval coverage far from nominal, large Monte
#' Carlo standard errors, too few analyzed replications, improper SEM
#' solutions, and missing-data rates that drifted from the requested rate.
#' The thresholds are screening heuristics, not substitutes for judgment.
#'
#' @param results Raw simulation results from [run_ols_simulation()] or
#'   [run_sem_simulation()].
#' @param summary Metric summary from [summarize_ols_results()] or
#'   [summarize_sem_results()].
#' @param spec Optional simulation specification, used for the nominal
#'   coverage level. Coverage is compared with 0.95 when it is `NULL`.
#'
#' @return A data frame with one row per check and the character columns
#'   `severity` (`"ok"`, `"review"`, `"warning"`, or `"error"`), `check`,
#'   `value`, and `message`.
#'
#' @seealso [publication_recommendations()], [plot_diagnostics()]
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
#' raw <- run_ols_simulation(spec)
#' summary <- summarize_ols_results(raw)
#' simulation_diagnostics(raw, summary, spec = spec)
#' @export
simulation_diagnostics <- function(results, summary, spec = NULL) {
  rows <- list()
  add <- function(severity, check, value, message) {
    rows[[length(rows) + 1L]] <<- data.frame(
      severity = severity,
      check = check,
      value = as.character(value),
      message = message,
      stringsAsFactors = FALSE
    )
  }

  if (is.null(results) || !nrow(results)) {
    add("error", "results", 0L, "No simulation results were available.")
    return(do.call(rbind, rows))
  }

  failed <- if ("error" %in% names(results)) sum(!is.na(results$error) & nzchar(results$error)) else 0L
  add(
    if (failed > 0L) "warning" else "ok",
    "failed replications",
    failed,
    if (failed > 0L) "Some replications returned errors; inspect raw results and run manifests." else "No replication errors were recorded."
  )

  safe_stat <- function(x, fn) {
    vals <- x[is.finite(x)]
    if (!length(vals)) return(NA_real_)
    fn(vals)
  }
  fmt_stat <- function(x, digits = 3L) {
    if (!is.finite(x)) return("NA")
    as.character(round(x, digits))
  }

  if ("convergence_rate" %in% names(summary)) {
    min_convergence <- safe_stat(summary$convergence_rate, min)
    add(
      if (is.finite(min_convergence) && min_convergence >= 0.95) "ok" else "warning",
      "minimum convergence",
      fmt_stat(min_convergence, 3L),
      "Conditions with convergence below .95 usually need explanation or redesign."
    )
  }

  if ("coverage" %in% names(summary)) {
    nominal <- if (!is.null(spec) && !is.null(spec$alpha)) 1 - spec$alpha else 0.95
    max_deviation <- safe_stat(abs(summary$coverage - nominal), max)
    add(
      if (is.finite(max_deviation) && max_deviation <= 0.05) "ok" else "review",
      "coverage deviation",
      fmt_stat(max_deviation, 3L),
      paste0("Largest absolute deviation from nominal coverage (", nominal, ").")
    )
  }

  if ("mcse_rejection" %in% names(summary)) {
    max_mcse <- safe_stat(summary$mcse_rejection, max)
    add(
      if (is.finite(max_mcse) && max_mcse <= 0.025) "ok" else "review",
      "Monte Carlo standard error",
      fmt_stat(max_mcse, 3L),
      "Large MCSE suggests increasing replications for publication-grade estimates."
    )
  }

  if ("reps" %in% names(summary)) {
    min_reps <- safe_stat(summary$reps, min)
    min_n_sp <- if (!is.null(spec) && !is.null(spec$n) && length(spec$n)) suppressWarnings(min(spec$n, na.rm = TRUE)) else NA_real_
    is_large_pop <- is.finite(min_reps) && identical(as.integer(min_reps), 1L) && is.finite(min_n_sp) && min_n_sp >= 10000
    add(
      if (is_large_pop || (is.finite(min_reps) && min_reps >= 100L)) "ok" else "review",
      "replications",
      if (is.finite(min_reps)) as.integer(min_reps) else "NA",
      if (is_large_pop) {
        "Single large pseudo-population draw (N >= 10,000); repeated-sample replications were not used."
      } else {
        "Fewer than 100 analyzed replications is best treated as a smoke test or pilot."
      }
    )
  }

  if ("improper_solution_rate" %in% names(summary)) {
    max_improper <- safe_stat(summary$improper_solution_rate, max)
    add(
      if (is.finite(max_improper) && max_improper == 0) "ok" else "warning",
      "improper solutions",
      fmt_stat(max_improper, 3L),
      "SEM inadmissible solutions should be reported and interpreted by condition."
    )
  }

  missingness <- missingness_diagnostics(results)
  if (nrow(missingness)) {
    calibration_rate <- if ("mean_observed_target_missing_rate" %in% names(missingness)) {
      missingness$mean_observed_target_missing_rate
    } else {
      missingness$mean_observed_missing_rate
    }
    max_missing_deviation <- safe_stat(
      abs(calibration_rate - missingness$requested_missing_rate),
      max
    )
    add(
      if (is.finite(max_missing_deviation) && max_missing_deviation <= 0.05) "ok" else "review",
      "missingness calibration",
      fmt_stat(max_missing_deviation, 3L),
      "Observed missingness should be checked against the requested missing-data rate by condition."
    )
  }

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Turn diagnostics into recommended next steps
#'
#' Converts flagged diagnostics and unfinished checklist items into a
#' prioritized list of actions.
#'
#' @param diagnostics Diagnostics data frame from [simulation_diagnostics()].
#' @param checklist Optional checklist data frame from
#'   [publication_checklist()].
#'
#' @return A data frame ordered from high to low priority, with the character
#'   columns `priority` (`"high"`, `"medium"`, or `"low"`), `area`,
#'   `recommendation`, and `rationale`.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
#' raw <- run_ols_simulation(spec)
#' diagnostics <- simulation_diagnostics(raw, summarize_ols_results(raw), spec)
#' publication_recommendations(diagnostics, publication_checklist(spec))
#' @export
publication_recommendations <- function(diagnostics, checklist = NULL) {
  rows <- list()
  add <- function(priority, area, recommendation, rationale) {
    rows[[length(rows) + 1L]] <<- data.frame(
      priority = priority,
      area = area,
      recommendation = recommendation,
      rationale = rationale,
      stringsAsFactors = FALSE
    )
  }

  if (is.null(diagnostics) || !nrow(diagnostics)) {
    add("high", "Diagnostics", "Run the simulation before interpreting results.", "No diagnostic rows were available.")
  } else {
    flagged <- diagnostics[diagnostics$severity %in% c("review", "warning", "error"), , drop = FALSE]
    if (nrow(flagged)) {
      for (i in seq_len(nrow(flagged))) {
        priority <- switch(
          flagged$severity[[i]],
          error = "high",
          warning = "high",
          review = "medium",
          "medium"
        )
        add(
          priority,
          flagged$check[[i]],
          recommendation_for_check(flagged$check[[i]]),
          flagged$message[[i]]
        )
      }
    } else {
      add("low", "Diagnostics", "Document that automated diagnostics did not flag the pilot run.", "No review, warning, or error diagnostics were detected.")
    }
  }

  if (!is.null(checklist) && nrow(checklist)) {
    needs_review <- checklist[checklist$status %in% c("review", "missing"), , drop = FALSE]
    for (i in seq_len(nrow(needs_review))) {
      add(
        "medium",
        needs_review$section[[i]],
        needs_review$item[[i]],
        needs_review$detail[[i]]
      )
    }
  }

  out <- do.call(rbind, rows)
  out$priority <- factor(out$priority, levels = c("high", "medium", "low"), ordered = TRUE)
  out <- out[order(out$priority, out$area), , drop = FALSE]
  out$priority <- as.character(out$priority)
  rownames(out) <- NULL
  out
}

#' Draft a plain-language summary of a simulation study
#'
#' `publication_summary_text()` combines the research question, design,
#' rationale, readiness decision, diagnostics, and top recommendations into a
#' short narrative. `write_publication_summary()` saves it to a file.
#'
#' @inheritParams run_simulation_study
#' @inheritParams publication_recommendations
#' @param recommendations Optional recommendations data frame from
#'   [publication_recommendations()]. Computed when `NULL`.
#' @param text Summary text to write.
#' @param path File to write.
#'
#' @return `publication_summary_text()` returns a character string of length
#'   one, with paragraphs separated by blank lines.
#'
#'   `write_publication_summary()` returns `path`, invisibly, and is called
#'   for the side effect of writing the file.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
#' raw <- run_ols_simulation(spec)
#' diagnostics <- simulation_diagnostics(raw, summarize_ols_results(raw), spec)
#'
#' text <- publication_summary_text(spec, diagnostics)
#' cat(text)
#'
#' path <- tempfile(fileext = ".md")
#' write_publication_summary(text, path)
#' unlink(path)
#' @export
publication_summary_text <- function(spec, diagnostics, checklist = NULL, recommendations = NULL) {
  if (is_sem_spec(spec)) {
    validate_sem_spec(spec)
    model_family <- "structural equation model"
  } else if (is_custom_spec(spec)) {
    validate_custom_spec(spec)
    model_family <- spec$model_label
  } else {
    validate_ols_spec(spec)
    model_family <- "ordinary least squares regression model"
  }
  if (is.null(recommendations)) {
    recommendations <- publication_recommendations(diagnostics, checklist)
  }
  decision <- readiness_decision(
    simulation_readiness(spec),
    diagnostics = diagnostics,
    checklist = checklist
  )

  severity_counts <- if (!is.null(diagnostics) && nrow(diagnostics)) {
    counts <- table(diagnostics$severity, useNA = "ifany")
    paste(paste(names(counts), as.integer(counts), sep = ": "), collapse = "; ")
  } else {
    "no diagnostics available"
  }
  top_recommendations <- if (nrow(recommendations)) {
    paste(utils::head(recommendations$recommendation, 3L), collapse = " ")
  } else {
    "No additional recommendations were generated."
  }

  design_sentence <- if (is_custom_spec(spec)) {
    paste0(
      "The design evaluated ", nrow(spec$conditions), " condition(s) across ",
      paste(spec$condition_cols, collapse = ", "), ", with ",
      spec$reps, " replication(s) per condition, alpha = ", spec$alpha,
      ", and seed = ", spec$seed, "."
    )
  } else {
    paste0(
      "The design used ", length(spec$n), " sample-size level(s), ",
      spec$reps, " replication(s) per condition, alpha = ", spec$alpha,
      ", and seed = ", spec$seed, "."
    )
  }

  paste(
    paste0(
      "This simulation study evaluated a ", model_family, " design for the research question: ",
      spec$research_question
    ),
    design_sentence,
    paste0("Design rationale: ", spec$design_rationale),
    paste0("Metric rationale: ", spec$metric_rationale),
    paste0("Interpretation plan: ", spec$interpretation_plan),
    paste0(
      "Readiness decision: ", decision$decision_label[[1L]], ". ",
      decision$message[[1L]], " Next step: ", decision$next_step[[1L]]
    ),
    paste0("Automated publication diagnostics were summarized as: ", severity_counts, "."),
    paste0("Recommended next steps: ", top_recommendations),
    sep = "\n\n"
  )
}

#' @rdname publication_summary_text
#' @export
write_publication_summary <- function(text, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(text, path)
  invisible(path)
}

recommendation_for_check <- function(check) {
  switch(
    check,
    "failed replications" = "Inspect failed conditions, retry checkpointed failures, and report any persistent failure pattern.",
    "minimum convergence" = "Increase sample size, simplify fragile model features, or report convergence problems by condition.",
    "coverage deviation" = "Review confidence interval behavior and explain conditions with poor coverage.",
    "Monte Carlo standard error" = "Increase replications until Monte Carlo error is small enough for the intended claim.",
    "replications" = "Treat the current run as a pilot or increase replications for publication-grade estimates.",
    "improper solutions" = "Report inadmissible SEM solutions and consider design changes that reduce improper estimates.",
    "missingness calibration" = "Inspect missingness_diagnostics(), verify missing_targets and missing_driver, and increase replications or sample size if realized rates drift from requested rates.",
    "results" = "Run the simulation and verify that result files were created.",
    "Review this diagnostic before treating the simulation as publication-ready."
  )
}

object_checksum <- function(x) {
  if (inherits(x, "mcsimr_spec") && is.list(x)) {
    x$created_at <- NULL
    if (is_custom_spec(x)) {
      x <- spec_for_yaml(x)
    }
  }
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path), add = TRUE)
  saveRDS(x, path, compress = FALSE)
  unname(tools::md5sum(path))
}
