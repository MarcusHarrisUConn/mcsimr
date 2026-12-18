#' Print, summarize, and plot simulation objects
#'
#' Compact console summaries for the objects returned by [ols_sim_spec()],
#' [sem_sim_spec()], [run_simulation_study()], and [plan_replications()], plus
#' `summary()` and `plot()` methods for study bundles. The underlying objects
#' are ordinary lists, so individual elements remain available with `$`.
#'
#' @param x,object A simulation specification, simulation study bundle, or
#'   replication plan.
#' @param metrics Optional character vector of performance metrics to compute
#'   in `summary()`. When `NULL`, returns the summary already stored in
#'   `object$summary`.
#' @param metric Metric column to draw in `plot()` when `type` is `"line"` or
#'   `"heatmap"`. Defaults to the first available metric in `x$summary`.
#' @param type Plot type for `plot()`: `"line"` (calls [plot_metric()]),
#'   `"heatmap"` (calls [plot_metric_heatmap()]), `"boxplot"` (calls
#'   [plot_estimates_boxplot()]), `"zip"` (calls [plot_zip()]), `"forest"`
#'   (calls [plot_metric_forest()]), or `"diagnostics"` (calls
#'   [plot_diagnostics()]).
#' @param ... Additional arguments passed to the underlying plot function
#'   (unused by `print()` and `summary()`).
#'
#' @return `print()` returns `x` invisibly. `summary()` returns a metric
#'   summary data frame. `plot()` returns the plotted file path (or `NULL`)
#'   invisibly.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 5, betas = c(0.2, 0))
#' spec
#'
#' study <- run_simulation_study(spec)
#' study
#' summary(study)
#' plot(study, metric = "rmse")
#'
#' plan_replications(target_mcse = 0.01, metric = "coverage")
#' @name print.mcsimr_spec
NULL

#' @rdname print.mcsimr_spec
#' @export
print.mcsimr_spec <- function(x, ...) {
  sem <- is_sem_spec(x)
  custom <- is_custom_spec(x)
  grid <- tryCatch(simulation_condition_grid(x), error = function(e) NULL)
  conditions <- if (is.null(grid)) NA_integer_ else nrow(grid)
  field <- function(label, value) {
    cat(sprintf("  %-22s %s\n", paste0(label, ":"), paste(value, collapse = ", ")))
  }

  kind <- if (sem) "SEM" else if (custom) "custom" else "OLS"
  cat("<mcsimr ", kind, " simulation specification>\n", sep = "")
  field("Study", x$study_name)
  if (custom) {
    field("Model", x$model_label)
    if (!is.null(x$method_names) && length(x$method_names) > 1L) {
      field("Competing methods", x$method_names)
    }
    field("Condition factors", x$condition_cols)
    if (length(x$packages)) {
      field("Packages", x$packages)
    }
  } else {
    field("Sample sizes", x$n)
  }
  if (sem) {
    if (!is.null(x$fitted_models) && length(x$fitted_models) > 1L) {
      field("Competing models", names(x$fitted_models))
    }
    field("Estimators", x$estimator)
    if (!is.null(x$ordered)) {
      ord_desc <- if (isTRUE(x$ordered)) "all indicators" else paste(x$ordered, collapse = ", ")
      if (!is.null(x$ordered_categories)) {
        ord_desc <- paste0(ord_desc, " (", x$ordered_categories, " categories)")
      }
      field("Ordered indicators", ord_desc)
    }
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
  } else if (!custom) {
    field("Fitted formula", x$fitted_formula)
    field("True coefficients", x$betas)
    field("Predictor correlations", x$predictor_correlation)
    field("Residual SDs", x$error_sd)
  }
  field("Conditions", conditions)
  field("Replications", paste(x$reps, "per condition"))
  total_fits <- if (is.na(conditions)) NA_real_ else as.numeric(conditions) * as.numeric(x$reps)
  field("Total model fits", if (is.na(total_fits)) NA_character_ else format(total_fits, scientific = FALSE, trim = TRUE))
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
  model_name <- if (is_sem_spec(x$spec)) {
    "SEM (lavaan)"
  } else if (is_custom_spec(x$spec)) {
    paste0("Custom (", x$spec$model_label, ")")
  } else {
    "OLS"
  }
  field("Model", model_name)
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

#' @rdname print.mcsimr_spec
#' @export
summary.mcsimr_study <- function(object, metrics = NULL, ...) {
  if (is.null(metrics)) {
    return(object$summary)
  }
  if (is_sem_spec(object$spec)) {
    return(summarize_sem_results(object$raw_results, metrics = metrics))
  }
  if (is_custom_spec(object$spec)) {
    return(summarize_custom_results(object$raw_results, metrics = metrics))
  }
  summarize_ols_results(object$raw_results, metrics = metrics)
}

#' @rdname print.mcsimr_spec
#' @export
plot.mcsimr_study <- function(x,
                              metric = NULL,
                              type = c("line", "heatmap", "boxplot", "zip", "forest", "diagnostics"),
                              ...) {
  type <- match.arg(type)
  if (identical(type, "diagnostics")) {
    return(plot_diagnostics(x$diagnostics, ...))
  }
  if (identical(type, "boxplot")) {
    return(plot_estimates_boxplot(x$raw_results, ...))
  }
  if (identical(type, "zip")) {
    return(plot_zip(x$raw_results, ...))
  }
  if (is.null(metric)) {
    avail <- intersect(default_plot_metrics(x$summary), names(x$summary))
    if (!length(avail)) {
      avail <- intersect(metric_catalog(x$spec$type)$metric, names(x$summary))
    }
    if (!length(avail)) {
      stop("No plottable metric columns were found in `x$summary`.", call. = FALSE)
    }
    metric <- avail[[1L]]
  }
  if (identical(type, "heatmap")) {
    return(plot_metric_heatmap(x$summary, metric = metric, ...))
  }
  if (identical(type, "forest")) {
    return(plot_metric_forest(x$summary, metric = metric, ...))
  }
  plot_metric(x$summary, metric = metric, ...)
}

#' @rdname print.mcsimr_spec
#' @export
print.mcsimr_replication_plan <- function(x, ...) {
  field <- function(label, value) {
    cat(sprintf("  %-22s %s\n", paste0(label, ":"), paste(value, collapse = ", ")))
  }
  cat("<mcsimr replication plan>\n")
  field("Target metric", x$metric)
  field("Target MCSE", x$target_mcse)
  if (is.finite(x$expected)) {
    field("Expected proportion", x$expected)
  }
  if (is.finite(x$empirical_se)) {
    field("Max empirical SE", round(x$empirical_se, 4))
  }
  field("Convergence rate", x$convergence_rate)
  field("Required converged", x$required_converged)
  field("Recommended reps", paste(x$recommended_reps, "per condition"))
  cat("\n", x$justification, "\n", sep = "")
  invisible(x)
}
