#' Print simulation specifications and study bundles
#'
#' Compact console summaries for the objects returned by [ols_sim_spec()],
#' [sem_sim_spec()], and [run_simulation_study()]. The underlying objects are
#' ordinary lists, so individual elements remain available with `$`.
#'
#' @param x A simulation specification or a simulation study bundle.
#' @param ... Unused; included for compatibility with the [print()] generic.
#'
#' @return `x`, invisibly. Called for the side effect of printing a summary to
#'   the console.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 5, betas = c(0.2, 0))
#' spec
#'
#' study <- run_simulation_study(spec)
#' study
#' @name print.mcsimr_spec
NULL

#' @rdname print.mcsimr_spec
#' @export
print.mcsimr_spec <- function(x, ...) {
  sem <- is_sem_spec(x)
  grid <- tryCatch(simulation_condition_grid(x), error = function(e) NULL)
  conditions <- if (is.null(grid)) NA_integer_ else nrow(grid)
  field <- function(label, value) {
    cat(sprintf("  %-22s %s\n", paste0(label, ":"), paste(value, collapse = ", ")))
  }

  cat("<mcsimr ", if (sem) "SEM" else "OLS", " simulation specification>\n", sep = "")
  field("Study", x$study_name)
  field("Sample sizes", x$n)
  if (sem) {
    field("Estimators", x$estimator)
    field("Missing rates", x$missing_rate)
    if (any(x$missing_rate > 0)) {
      field("Missing mechanisms", x$missing_mechanism)
    }
    if (!identical(x$misspecification, "none")) {
      field("Misspecification", x$misspecification)
    }
    if (!is.null(x$group_variable)) {
      field("Groups", x$group_labels)
    }
  } else {
    field("Fitted formula", x$fitted_formula)
    field("True coefficients", x$betas)
    field("Predictor correlations", x$predictor_correlation)
    field("Residual SDs", x$error_sd)
  }
  field("Conditions", conditions)
  field("Replications", paste(x$reps, "per condition"))
  field("Total model fits", conditions * x$reps)
  field("Seed", x$seed)
  field("Readiness mode", x$readiness_mode)
  invisible(x)
}

#' @rdname print.mcsimr_spec
#' @export
print.mcsimr_study <- function(x, ...) {
  raw <- x$raw_results
  field <- function(label, value) {
    cat(sprintf("  %-22s %s\n", paste0(label, ":"), paste(value, collapse = ", ")))
  }

  cat("<mcsimr simulation study>\n")
  field("Study", x$spec$study_name)
  field("Model", if (is_sem_spec(x$spec)) "SEM (lavaan)" else "OLS")
  field("Conditions run", length(unique(raw$condition_id)))
  field("Replications", paste(x$spec$reps, "per condition"))
  field("Raw result rows", nrow(raw))
  field("Summary rows", nrow(x$summary))
  if (!is.null(x$readiness_decision) && nrow(x$readiness_decision)) {
    field("Readiness decision", x$readiness_decision$decision_label[[1L]])
  }
  cat("  Components: ", paste(names(x), collapse = ", "), "\n", sep = "")
  invisible(x)
}
