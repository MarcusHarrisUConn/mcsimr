#' Draft a methods paragraph from a simulation specification
#'
#' Produces a plain-language description of the design (the crossed factors,
#' the number of conditions and replications, missing-data handling, and the
#' seed) that can be edited into a manuscript.
#'
#' @inheritParams run_simulation_study
#'
#' @return A character string of length one. It may contain Markdown code
#'   formatting.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 500, betas = c(0.2, 0))
#' cat(simulation_methods_text(spec))
#' @export
simulation_methods_text <- function(spec) {
  if (is_sem_spec(spec)) {
    return(sem_methods_text(spec))
  }
  if (is_custom_spec(spec)) {
    return(custom_methods_text(spec))
  }
  ols_methods_text(spec)
}

sem_methods_text <- function(spec) {
  validate_sem_spec(spec)
  grid <- sem_condition_grid(spec)
  parameters <- normalize_sem_parameter_conditions(spec$parameter_conditions)
  varied <- if (nrow(parameters)) {
    paste(parameters$label, collapse = ", ")
  } else {
    "no lavaan population parameters"
  }
  group_text <- if (!is.null(spec$group_variable)) {
    paste0(
      " A multiple-group design was simulated using group variable `",
      spec$group_variable,
      "` with groups ",
      paste(spec$group_labels, collapse = ", "),
      "."
    )
  } else {
    ""
  }
  ordered_text <- if (!is.null(spec$ordered)) {
    cat_desc <- if (!is.null(spec$ordered_thresholds)) {
      paste0(length(spec$ordered_thresholds) + 1L, " ordered categories defined by explicit thresholds")
    } else if (!is.null(spec$ordered_categories)) {
      paste0(spec$ordered_categories, " ordered categories")
    } else {
      "ordered categorical indicators"
    }
    paste0(" Observed indicators were analyzed as ordinal (", cat_desc, ").")
  } else {
    ""
  }
  models_text <- if (!is.null(spec$fitted_models) && length(spec$fitted_models) > 1L) {
    paste0(
      " Competing fitted models compared on paired simulated data sets: ",
      paste(names(spec$fitted_models), collapse = ", "),
      "."
    )
  } else {
    ""
  }
  misspec_text <- if (!identical(spec$misspecification, "none")) {
    paste0(" The fitted model intentionally used the `", spec$misspecification, "` misspecification preset.")
  } else {
    ""
  }
  paste0(
    "A Monte Carlo simulation study was specified for a lavaan structural equation model. ",
    "The design crossed sample size values (", paste(spec$n, collapse = ", "), "), estimator values (",
    paste(spec$estimator, collapse = ", "), "), missing-data rates (", paste(spec$missing_rate, collapse = ", "),
    "), missing-data mechanisms (", paste(spec$missing_mechanism, collapse = ", "), "), skewness values (",
    paste(spec$skewness, collapse = ", "), "), excess kurtosis values (", paste(spec$kurtosis, collapse = ", "),
    "), and varied parameters: ", varied, ". ",
    "The design contained ", nrow(grid), " condition(s), with ", spec$reps,
    " replication(s) per condition. Missing data were handled in lavaan with `", spec$missing,
    "`, and latent variables were fit with `std.lv = ", spec$std_lv, "`.",
    models_text,
    ordered_text,
    group_text,
    misspec_text,
    " The base random seed was ", spec$seed, "."
  )
}

custom_methods_text <- function(spec) {
  validate_custom_spec(spec)
  grid <- custom_condition_grid(spec)
  factor_desc <- vapply(spec$condition_cols, function(col) {
    vals <- unique(grid[[col]])
    paste0(col, " (", paste(vals, collapse = ", "), ")")
  }, character(1L))
  methods_text <- if (!is.null(spec$method_names) && length(spec$method_names) > 1L) {
    paste0(" Competing analysis methods (", paste(spec$method_names, collapse = ", "), ") were fitted to paired simulated data sets.")
  } else {
    ""
  }
  pkg_text <- if (length(spec$packages)) {
    paste0(" Analysis depended on package(s): ", paste(spec$packages, collapse = ", "), ".")
  } else {
    ""
  }
  min_n_val <- if (!is.null(spec$n) && length(spec$n)) suppressWarnings(min(spec$n, na.rm = TRUE)) else NA_real_
  rep_phrase <- if (identical(as.integer(spec$reps), 1L) && is.finite(min_n_val) && min_n_val >= 10000) {
    "each evaluated on a single large pseudo-population draw (1 sample; no repeated-sample replications)"
  } else if (identical(as.integer(spec$reps), 1L) && is.finite(min_n_val) && min_n_val >= 500) {
    "each evaluated on a single population draw (1 sample; no repeated-sample replications)"
  } else {
    paste0("with ", spec$reps, " replication(s) per condition")
  }
  paste0(
    "A Monte Carlo simulation study was specified for a ", spec$model_label, ". ",
    "The design manipulated ", paste(factor_desc, collapse = "; "), ". ",
    "The design contained ", nrow(grid), " condition(s), ", rep_phrase,
    " and nominal significance level alpha = ", spec$alpha, ".",
    methods_text,
    pkg_text,
    " The base random seed was ", spec$seed, "."
  )
}

ols_methods_text <- function(spec) {
  validate_ols_spec(spec)
  grid <- condition_grid(spec)
  paste0(
    "A Monte Carlo simulation study was specified for ordinary least squares regression. ",
    "The design crossed sample size values (", paste(spec$n, collapse = ", "),
    "), predictor correlations (", paste(spec$predictor_correlation, collapse = ", "),
    "), and residual standard deviations (", paste(spec$error_sd, collapse = ", "),
    "). The design contained ", nrow(grid), " condition(s), with ", spec$reps,
    " replications per condition. The base random seed was ", spec$seed, "."
  )
}
