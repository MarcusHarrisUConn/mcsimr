#' Generate a standalone reproducible R script from a specification
#'
#' Converts an OLS or SEM specification into a self-contained R script that
#' recreates the specification, runs [run_simulation_study()], and extracts
#' the main reporting objects. The Shiny workbench uses this function to keep
#' its **R Code** tab synchronized with the active design.
#'
#' @inheritParams run_simulation_study
#' @param include_exports Whether to append lines that write APA tables,
#'   methods text, and publication plots when `output_dir` is `NULL`.
#'
#' @return A single character string containing runnable R code.
#'
#' @seealso [export_quarto_project()], [ols_sim_spec()], [sem_sim_spec()]
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.3, 0))
#' cat(simulation_code(spec))
#' @export
simulation_code <- function(spec,
                            workers = 1L,
                            checkpoint_dir = NULL,
                            output_dir = NULL,
                            resume = TRUE,
                            include_exports = FALSE) {
  workers <- normalize_workers(workers)
  if (!is.null(checkpoint_dir)) {
    checkpoint_dir <- validate_scalar_string(checkpoint_dir, "checkpoint_dir")
  }
  if (!is.null(output_dir)) {
    output_dir <- validate_scalar_string(output_dir, "output_dir")
  }

  fmt_vec <- function(x) {
    if (is.null(x) || !length(x)) return("NULL")
    deparse1(x)
  }

  if (is_sem_spec(spec)) {
    validate_sem_spec(spec)
    pc <- normalize_sem_parameter_conditions(spec$parameter_conditions)
    pc_code <- if (!nrow(pc)) {
      "NULL"
    } else {
      has_custom_grp <- !identical(pc$group, paste0("param_", seq_len(nrow(pc))))
      parts <- c(
        "sem_parameter_conditions(",
        paste0("    lhs = ", deparse1(pc$lhs), ","),
        paste0("    op = ", deparse1(pc$op), ","),
        paste0("    rhs = ", deparse1(pc$rhs), ","),
        paste0(
          "    values = list(",
          paste(vapply(pc$values, deparse1, character(1L)), collapse = ", "),
          ")",
          if (has_custom_grp) "," else ""
        )
      )
      if (has_custom_grp) {
        parts <- c(parts, paste0("    group = ", deparse1(pc$group)))
      }
      paste(c(parts, "  )"), collapse = "\n")
    }

    base_fitted <- attr(spec, "base_fitted_model")
    if (!is.null(spec$fitted_models) && length(spec$fitted_models) > 1L) {
      fitted_for_code <- spec$fitted_models
      misspec_for_code <- "none"
    } else if (!identical(spec$misspecification, "none") && !is.null(base_fitted)) {
      fitted_for_code <- base_fitted
      misspec_for_code <- spec$misspecification
    } else {
      fitted_for_code <- spec$fitted_model
      misspec_for_code <- "none"
    }

    spec_lines <- c(
      "spec <- sem_sim_spec(",
      paste0("  population_model = ", deparse1(spec$population_model), ","),
      paste0("  fitted_model = ", deparse1(fitted_for_code), ","),
      paste0("  n = ", fmt_vec(as.numeric(spec$n)), ","),
      paste0("  reps = ", spec$reps, "L,"),
      paste0("  estimator = ", fmt_vec(spec$estimator), ","),
      paste0("  parameter_conditions = ", pc_code, ","),
      paste0("  missing_rate = ", fmt_vec(spec$missing_rate), ","),
      paste0("  missing_mechanism = ", fmt_vec(spec$missing_mechanism), ","),
      paste0("  missing_targets = ", fmt_vec(spec$missing_targets), ","),
      paste0("  missing_driver = ", fmt_vec(spec$missing_driver), ","),
      paste0("  missing_slope = ", deparse1(spec$missing_slope), ","),
      paste0("  misspecification = ", deparse1(misspec_for_code), ","),
      paste0("  group_variable = ", fmt_vec(spec$group_variable), ","),
      paste0("  group_labels = ", fmt_vec(spec$group_labels), ","),
      paste0("  group_proportions = ", fmt_vec(spec$group_proportions), ","),
      paste0("  skewness = ", fmt_vec(spec$skewness), ","),
      paste0("  kurtosis = ", fmt_vec(spec$kurtosis), ","),
      paste0("  missing = ", deparse1(spec$missing), ","),
      paste0("  ordered = ", fmt_vec(spec$ordered), ","),
      paste0("  ordered_categories = ", fmt_vec(spec$ordered_categories), ","),
      paste0("  ordered_thresholds = ", fmt_vec(spec$ordered_thresholds), ","),
      paste0("  std_lv = ", if (isTRUE(spec$std_lv)) "TRUE" else "FALSE", ","),
      paste0("  alpha = ", deparse1(spec$alpha), ","),
      paste0("  seed = ", spec$seed, "L,"),
      paste0("  metrics = ", fmt_vec(spec$metrics), ","),
      paste0("  study_name = ", deparse1(spec$study_name), ","),
      paste0("  research_question = ", deparse1(spec$research_question), ","),
      paste0("  design_rationale = ", deparse1(spec$design_rationale), ","),
      paste0("  metric_rationale = ", deparse1(spec$metric_rationale), ","),
      paste0("  interpretation_plan = ", deparse1(spec$interpretation_plan), ","),
      paste0("  readiness_mode = ", deparse1(spec$readiness_mode)),
      ")"
    )
  } else if (is_custom_spec(spec)) {
    validate_custom_spec(spec)
    indent_fn <- function(fn) {
      lines <- deparse(fn)
      paste(c(lines[1L], paste0("  ", lines[-1L])), collapse = "\n")
    }
    is_multi_method <- is.list(spec$analyze) && !is.function(spec$analyze)
    keep_cond_cols <- if (is_multi_method) setdiff(spec$condition_cols, "method") else spec$condition_cols
    cond_df <- spec$conditions[, keep_cond_cols, drop = FALSE]
    if (is_multi_method) {
      cond_df <- unique(cond_df)
      rownames(cond_df) <- NULL
    }
    cond_code <- paste(deparse(cond_df), collapse = "\n  ")
    analyze_code <- if (is_multi_method) {
      entries <- vapply(names(spec$analyze), function(nm) {
        paste0("    ", deparse1(nm), " = ", gsub("\n", "\n    ", paste(deparse(spec$analyze[[nm]]), collapse = "\n")))
      }, character(1L))
      paste0("list(\n", paste(entries, collapse = ",\n"), "\n  )")
    } else {
      indent_fn(spec$analyze)
    }
    truth_code <- if (is.null(spec$truth)) {
      "NULL"
    } else if (is.function(spec$truth)) {
      indent_fn(spec$truth)
    } else {
      deparse1(spec$truth)
    }
    spec_lines <- c(
      "spec <- custom_sim_spec(",
      paste0("  conditions = ", cond_code, ","),
      paste0("  generate = ", indent_fn(spec$generate), ","),
      paste0("  analyze = ", analyze_code, ","),
      paste0("  truth = ", truth_code, ","),
      paste0("  reps = ", spec$reps, "L,"),
      paste0("  alpha = ", deparse1(spec$alpha), ","),
      paste0("  seed = ", spec$seed, "L,"),
      paste0("  packages = ", if (length(spec$packages)) deparse1(spec$packages) else "character()", ","),
      paste0("  metrics = ", fmt_vec(spec$metrics), ","),
      paste0("  model_label = ", deparse1(spec$model_label), ","),
      paste0("  study_name = ", deparse1(spec$study_name), ","),
      paste0("  research_question = ", deparse1(spec$research_question), ","),
      paste0("  design_rationale = ", deparse1(spec$design_rationale), ","),
      paste0("  metric_rationale = ", deparse1(spec$metric_rationale), ","),
      paste0("  interpretation_plan = ", deparse1(spec$interpretation_plan), ","),
      paste0("  readiness_mode = ", deparse1(spec$readiness_mode)),
      ")"
    )
  } else {
    validate_ols_spec(spec)
    spec_lines <- c(
      "spec <- ols_sim_spec(",
      paste0("  n = ", fmt_vec(as.numeric(spec$n)), ","),
      paste0("  reps = ", spec$reps, "L,"),
      paste0("  betas = ", fmt_vec(spec$betas), ","),
      paste0("  intercept = ", deparse1(spec$intercept), ","),
      paste0("  predictor_correlation = ", fmt_vec(spec$predictor_correlation), ","),
      paste0("  error_sd = ", fmt_vec(spec$error_sd), ","),
      paste0("  alpha = ", deparse1(spec$alpha), ","),
      paste0("  seed = ", spec$seed, "L,"),
      paste0("  fitted_formula = ", deparse1(spec$fitted_formula), ","),
      paste0("  metrics = ", fmt_vec(spec$metrics), ","),
      paste0("  study_name = ", deparse1(spec$study_name), ","),
      paste0("  research_question = ", deparse1(spec$research_question), ","),
      paste0("  design_rationale = ", deparse1(spec$design_rationale), ","),
      paste0("  metric_rationale = ", deparse1(spec$metric_rationale), ","),
      paste0("  interpretation_plan = ", deparse1(spec$interpretation_plan), ","),
      paste0("  readiness_mode = ", deparse1(spec$readiness_mode)),
      ")"
    )
  }

  run_args <- c(
    "  spec,",
    paste0("  workers = ", workers, "L,"),
    paste0("  checkpoint_dir = ", deparse1(checkpoint_dir), ","),
    paste0("  resume = ", if (isTRUE(resume)) "TRUE" else "FALSE")
  )
  if (!is.null(output_dir)) {
    run_args[length(run_args)] <- paste0(run_args[length(run_args)], ",")
    run_args <- c(run_args, paste0("  output_dir = ", deparse1(output_dir)))
  }

  export_lines <- if (isTRUE(include_exports)) {
    c(
      "",
      "# Export publication artifacts",
      "write_apa_tables(study$apa_tables, \"results/apa-table.md\")",
      "write_apa_word(study$apa_tables, \"results/apa-table.doc\")",
      "write_publication_summary(study$publication_summary, \"results/publication-summary.md\")",
      "write_reproducibility_manifest(study$reproducibility, \"results/reproducibility.yml\")",
      "save_publication_plots(study$summary, study$diagnostics, \"results/publication-figures\")"
    )
  } else {
    character()
  }

  paste(
    c(
      "library(mcsimr)",
      "",
      spec_lines,
      "",
      "validate_simulation_design(spec)",
      "",
      "study <- run_simulation_study(",
      run_args,
      ")",
      "",
      "summary(study)",
      "study$diagnostics",
      "cat(study$methods_text, \"\\n\")",
      export_lines
    ),
    collapse = "\n"
  )
}
