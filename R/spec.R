#' Count the CPU cores available for simulation workers
#'
#' A thin wrapper around [parallelly::availableCores()] that leaves some cores
#' free for other work. It respects container, scheduler, and `R CMD check`
#' core limits, so it is a safer default for `workers` than
#' [parallel::detectCores()].
#'
#' @param reserve Number of CPU cores to keep free for other work.
#'
#' @return A single integer of at least 1: the number of cores that can be
#'   passed as `workers` to the `run_*()` functions.
#'
#' @examples
#' available_cores()
#' available_cores(reserve = 2)
#' @export
available_cores <- function(reserve = 1L) {
  if (!is.numeric(reserve) || length(reserve) != 1L || !is.finite(reserve) ||
      reserve < 0 || abs(reserve - round(reserve)) > 1e-8) {
    stop("`reserve` must be a single non-negative whole number.", call. = FALSE)
  }
  cores <- parallelly::availableCores()
  max(1L, as.integer(cores[[1L]]) - as.integer(round(reserve)))
}

has_text <- function(x) {
  !is.null(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(as.character(x)))
}

validate_scalar_string <- function(x, name, allow_empty = FALSE) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    stop("`", name, "` must be a single character string.", call. = FALSE)
  }
  if (!allow_empty && !nzchar(trimws(x))) {
    stop("`", name, "` must be a non-empty character string.", call. = FALSE)
  }
  x
}

validate_whole_numbers <- function(x, name, min_value = 1L, scalar = FALSE) {
  if (!is.numeric(x) || length(x) == 0L || any(!is.finite(x))) {
    stop("`", name, "` must contain finite numbers.", call. = FALSE)
  }
  if (scalar && length(x) != 1L) {
    stop("`", name, "` must be a single whole number.", call. = FALSE)
  }
  if (any(x < min_value) || any(abs(x - round(x)) > 1e-8)) {
    stop("`", name, "` must contain whole numbers >= ", min_value, ".", call. = FALSE)
  }
  if (any(abs(x) > .Machine$integer.max)) {
    stop("`", name, "` exceeds R's maximum integer value.", call. = FALSE)
  }
  as.integer(round(x))
}

validate_finite_numeric <- function(x, name, scalar = FALSE,
                                    lower = -Inf, upper = Inf,
                                    lower_open = FALSE, upper_open = FALSE) {
  if (!is.numeric(x) || length(x) == 0L || any(!is.finite(x))) {
    stop("`", name, "` must contain finite numbers.", call. = FALSE)
  }
  if (scalar && length(x) != 1L) {
    stop("`", name, "` must be a single finite number.", call. = FALSE)
  }
  too_low <- if (lower_open) any(x <= lower) else any(x < lower)
  if (too_low) {
    op <- if (lower_open) ">" else ">="
    stop("`", name, "` must be ", op, " ", lower, ".", call. = FALSE)
  }
  too_high <- if (upper_open) any(x >= upper) else any(x > upper)
  if (too_high) {
    op <- if (upper_open) "<" else "<="
    stop("`", name, "` must be ", op, " ", upper, ".", call. = FALSE)
  }
  as.numeric(x)
}

validate_metrics <- function(metrics, model) {
  if (!is.character(metrics) || length(metrics) == 0L || any(is.na(metrics)) || any(!nzchar(trimws(metrics)))) {
    stop("`metrics` must be a non-empty character vector of metric names.", call. = FALSE)
  }
  allowed <- metric_catalog(model)$metric
  unknown <- setdiff(metrics, allowed)
  if (length(unknown)) {
    stop(
      "Unknown ", toupper(model), " metric(s): ", paste(unknown, collapse = ", "),
      ". See metric_catalog(\"", model, "\").",
      call. = FALSE
    )
  }
  unique(as.character(metrics))
}

#' Default rationale text for simulation specifications
#'
#' Starter wording for the three rationale fields stored in every simulation
#' specification. The text is deliberately generic; replace it with
#' study-specific reasoning before treating a study as final, because the
#' rationale is carried into the reporting checklist and the exported reports.
#'
#' @param model Simulation model family: `"ols"`, `"sem"`, or `"custom"`.
#'
#' @return A character string of length one.
#'
#' @seealso [ols_sim_spec()], [sem_sim_spec()], [custom_sim_spec()],
#'   [publication_checklist()]
#'
#' @examples
#' default_design_rationale("ols")
#' default_metric_rationale("sem")
#' default_interpretation_plan("custom")
#' @export
default_design_rationale <- function(model = c("ols", "sem", "custom")) {
  model <- match.arg(model)
  if (identical(model, "sem")) {
    return("Sample size, estimator, missingness, nonnormality, and parameter conditions were selected to evaluate SEM performance across theoretically relevant design scenarios.")
  }
  if (identical(model, "custom")) {
    return("Manipulated condition factors and levels were selected to span theoretically and practically relevant scenarios for the custom data-generating and analysis models.")
  }
  "Sample size, predictor correlation, and residual SD conditions were selected to evaluate estimator performance across realistic design scenarios."
}

#' @rdname default_design_rationale
#' @export
default_metric_rationale <- function(model = c("ols", "sem", "custom")) {
  model <- match.arg(model)
  if (identical(model, "sem")) {
    return("Bias, precision, coverage, convergence, improper solutions, and fit indices summarize parameter recovery and model performance.")
  }
  if (identical(model, "custom")) {
    return("Bias, precision (RMSE and empirical SE), interval coverage, rejection behavior, Monte Carlo standard errors, and convergence summarize estimator performance.")
  }
  "Bias, precision, coverage, rejection behavior, and convergence summarize parameter recovery and inferential performance."
}

#' @rdname default_design_rationale
#' @export
default_interpretation_plan <- function(model = c("ols", "sem", "custom")) {
  model <- match.arg(model)
  if (identical(model, "sem")) {
    return("Interpret results by condition, emphasizing whether conclusions are robust across sample size, missingness, nonnormality, and parameter values.")
  }
  if (identical(model, "custom")) {
    return("Interpret performance metrics across crossed design factors, distinguishing finite-sample bias, precision, and inferential calibration.")
  }
  "Interpret results by comparing performance metrics across conditions and tying patterns back to the research question."
}

#' Specify an ordinary least squares simulation study
#'
#' Creates the specification for a Monte Carlo study of linear regression.
#' Predictors `x1`, `x2`, ... are drawn from a multivariate normal distribution
#' with unit variances and a common correlation, and the outcome `y` is
#' generated from `intercept`, `betas`, and normal errors. Sample sizes,
#' predictor correlations, and residual standard deviations are fully crossed
#' to form the condition grid.
#'
#' @param n Sample size condition or conditions. Each value must exceed 1.
#' @param reps Number of replications per condition.
#' @param betas True regression coefficients, one per predictor. Predictors are
#'   named `x1`, `x2`, and so on, in the order given.
#' @param intercept Population intercept.
#' @param predictor_correlation Common correlation among the predictors. Supply
#'   several values to cross them as conditions.
#' @param error_sd Residual standard deviation. Supply several values to cross
#'   them as conditions.
#' @param alpha Nominal significance level used for rejection rates and for
#'   `1 - alpha` confidence intervals.
#' @param seed Base random seed. Every replication derives its own seed from
#'   this value, the condition identifier, and the replication identifier, so
#'   results do not depend on the number of workers or on which conditions are
#'   run together.
#' @param fitted_formula Formula, as a string, for the model fitted to each
#'   generated data set. Defaults to regressing `y` on every predictor. Supply
#'   a different formula to study a misspecified analysis model.
#' @param metrics Performance metrics to keep in summaries and tables. See
#'   [metric_catalog()] for the available names.
#' @param study_name Human-readable study name used in reports.
#' @param research_question The motivating question, used in reports and in
#'   the reporting checklist.
#' @param design_rationale Why these conditions and factor levels were chosen.
#' @param metric_rationale Why these performance metrics were chosen.
#' @param interpretation_plan How the results will be interpreted, written
#'   before the results are inspected.
#' @param readiness_mode Standard applied by [simulation_readiness()]:
#'   `"teaching"` for pilots and classroom use, or `"publication"` for the
#'   stricter manuscript-oriented review.
#'
#' @return A list of class `c("mcsimr_ols_spec", "mcsimr_spec")` holding the
#'   validated design. Its elements mirror the arguments, plus `type` (`"ols"`)
#'   and `created_at`. Pass it to [run_simulation_study()] or
#'   [run_ols_simulation()].
#'
#' @seealso [sem_sim_spec()] for structural equation models,
#'   [validate_simulation_design()] to review a design before running it.
#'
#' @examples
#' spec <- ols_sim_spec(
#'   n = c(50, 100),
#'   reps = 20,
#'   betas = c(0.2, 0.3, 0),
#'   predictor_correlation = c(0, 0.3)
#' )
#' spec
#' @export
ols_sim_spec <- function(n = c(100, 250, 500),
                         reps = 1000,
                         betas = c(0.20, 0.30, 0.00),
                         intercept = 0,
                         predictor_correlation = 0,
                         error_sd = 1,
                         alpha = 0.05,
                         seed = 20260608,
                         fitted_formula = NULL,
                         metrics = default_metrics("ols"),
                         study_name = "OLS Monte Carlo Simulation",
                         research_question = "How does OLS coefficient recovery vary across sample sizes?",
                         design_rationale = default_design_rationale("ols"),
                         metric_rationale = default_metric_rationale("ols"),
                         interpretation_plan = default_interpretation_plan("ols"),
                         readiness_mode = c("teaching", "publication")) {
  readiness_mode <- match.arg(readiness_mode)
  n <- validate_whole_numbers(n, "n", min_value = 2L)
  reps <- validate_whole_numbers(reps, "reps", min_value = 1L, scalar = TRUE)
  betas <- validate_finite_numeric(betas, "betas")
  intercept <- validate_finite_numeric(intercept, "intercept", scalar = TRUE)
  predictor_correlation <- validate_finite_numeric(
    predictor_correlation, "predictor_correlation",
    lower = -1, upper = 1, lower_open = TRUE, upper_open = TRUE
  )
  error_sd <- validate_finite_numeric(error_sd, "error_sd", lower = 0, lower_open = TRUE)
  alpha <- validate_finite_numeric(
    alpha, "alpha", scalar = TRUE,
    lower = 0, upper = 1, lower_open = TRUE, upper_open = TRUE
  )
  seed <- validate_whole_numbers(seed, "seed", min_value = -.Machine$integer.max, scalar = TRUE)
  metrics <- validate_metrics(metrics, "ols")
  if (length(betas) > 1L && any(predictor_correlation <= -1 / (length(betas) - 1L))) {
    stop(
      "`predictor_correlation` is too negative for an equicorrelation predictor matrix.",
      call. = FALSE
    )
  }
  if (is.null(fitted_formula)) {
    fitted_formula <- paste("y ~", paste(paste0("x", seq_along(betas)), collapse = " + "))
  } else {
    fitted_formula <- validate_scalar_string(fitted_formula, "fitted_formula")
    tryCatch(
      stats::as.formula(fitted_formula),
      error = function(e) {
        stop("`fitted_formula` is not a valid R model formula: ", conditionMessage(e), call. = FALSE)
      }
    )
  }

  spec <- list(
    type = "ols",
    study_name = as.character(study_name)[1L],
    research_question = as.character(research_question)[1L],
    design_rationale = as.character(design_rationale)[1L],
    metric_rationale = as.character(metric_rationale)[1L],
    interpretation_plan = as.character(interpretation_plan)[1L],
    readiness_mode = readiness_mode,
    n = n,
    reps = reps,
    betas = betas,
    intercept = intercept,
    predictor_correlation = predictor_correlation,
    error_sd = error_sd,
    alpha = alpha,
    seed = seed,
    fitted_formula = fitted_formula,
    metrics = metrics,
    created_at = as.character(Sys.time())
  )

  class(spec) <- c("mcsimr_ols_spec", "mcsimr_spec", "list")
  spec
}

condition_grid <- function(spec) {
  grid <- expand.grid(
    n = spec$n,
    predictor_correlation = spec$predictor_correlation,
    error_sd = spec$error_sd,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  grid$condition_id <- seq_len(nrow(grid))
  grid[c("condition_id", "n", "predictor_correlation", "error_sd")]
}

validate_ols_spec <- function(spec) {
  if (!inherits(spec, "mcsimr_ols_spec") && !identical(spec$type, "ols")) {
    stop("`spec` must be created by ols_sim_spec().", call. = FALSE)
  }
  invisible(spec)
}

#' Specify a structural equation model simulation study
#'
#' Creates the specification for a Monte Carlo study in which data are
#' generated from a population model with [lavaan::simulateData()] and analyzed
#' with [lavaan::sem()]. Sample sizes, estimators, missing-data rates,
#' missing-data mechanisms, skewness, kurtosis, and any varied population
#' parameters are fully crossed to form the condition grid.
#'
#' Population values are read from the numeric constants in `population_model`
#' (for example `0.7*y1`). Only parameters with an explicit population value
#' are scored for bias, coverage, and rejection rates; use [sem_truth_map()] to
#' see which fitted parameters have a known truth.
#'
#' Missing values are imposed after data generation. With `"mcar"` every
#' target cell is deleted with probability `missing_rate`. With `"mar"` the
#' deletion probability follows a logistic function of the standardized
#' `missing_driver`, and with `"mnar"` of the standardized target variable
#' itself. In both cases the logistic intercept is calibrated so the expected
#' proportion missing equals `missing_rate`.
#'
#' @inheritParams ols_sim_spec
#' @param population_model lavaan model syntax, as a single string, with
#'   numeric population values. Used to generate the data.
#' @param fitted_model Either a single lavaan model syntax string fitted to
#'   each simulated data set, or a named character vector of two or more
#'   competing lavaan models (for example `c(correct = "...", misspecified = "...")`).
#'   When multiple named models are provided, `fitted_model` becomes a
#'   manipulated condition factor and all competing models are fitted to the
#'   exact same simulated data sets.
#' @param estimator lavaan estimator condition or conditions, such as `"ML"`
#'   or `"MLR"`.
#' @param parameter_conditions Optional population parameters to vary across
#'   conditions, created by [sem_parameter_conditions()].
#' @param missing_rate Proportion of target cells set to missing. Supply
#'   several values to cross them as conditions.
#' @param missing_mechanism Missing-data mechanism condition or conditions:
#'   `"none"`, `"mcar"`, `"mar"`, or `"mnar"`.
#' @param missing_targets Observed variables that receive missing values. When
#'   `NULL`, all generated indicator variables are targets (excluding any
#'   `group_variable`, and excluding the driver variable for `"mar"`).
#' @param missing_driver Observed variable that drives `"mar"` missingness.
#'   When `NULL`, the first generated variable that is not a target is used.
#' @param missing_slope Logistic slope controlling how strongly the driver
#'   (`"mar"`) or the target itself (`"mnar"`) affects missingness.
#' @param misspecification Fitted-model misspecification preset applied to
#'   `fitted_model`. See [sem_misspecification_presets()].
#' @param group_variable Optional name of a grouping variable. When set, the
#'   population model is simulated separately in each group and a
#'   multiple-group model is fitted.
#' @param group_labels Group labels for a multiple-group design. Defaults to
#'   two groups when `group_variable` is set.
#' @param group_proportions Positive group proportions, normalized to sum to
#'   one. Defaults to equal group sizes.
#' @param skewness,kurtosis Observed-variable skewness and excess kurtosis
#'   condition or conditions, passed to [lavaan::simulateData()].
#' @param missing lavaan missing-data handling, such as `"listwise"` or
#'   `"fiml"`.
#' @param ordered Optional ordinal/categorical indicator setting passed to
#'   [lavaan::sem()]. Supply `NULL` (or `FALSE`) for continuous indicators,
#'   `TRUE` to treat all observed indicators as ordered categorical, or a
#'   character vector of indicator names. When the population model does not
#'   include explicit lavaan threshold syntax (`|`), simulated continuous
#'   indicators are discretized into ordered categories using
#'   `ordered_thresholds` or equal-probability normal quantiles for
#'   `ordered_categories`. Use a categorical estimator such as `"WLSMV"` or
#'   `"DWLS"`.
#' @param ordered_categories Optional integer (>= 2) number of ordered
#'   categories used when `ordered` is set and `ordered_thresholds` is `NULL`
#'   (defaults to `5L` when `ordered` is active).
#' @param ordered_thresholds Optional strictly increasing numeric vector of
#'   population thresholds used to categorize ordered indicators (for example
#'   `c(-1.5, -0.5, 0.5, 1.5)` for symmetric 5-category items).
#' @param std_lv Whether latent variables are identified by fixing their
#'   variances to one (`std.lv = TRUE` in lavaan).
#'
#' @return A list of class `c("mcsimr_sem_spec", "mcsimr_spec")` holding the
#'   validated design. Its elements mirror the arguments, plus `type`
#'   (`"sem"`), `equations_latex`, and `created_at`. The stored `fitted_model`
#'   already has the misspecification preset applied.
#'
#' @references
#' Rosseel, Y. (2012). lavaan: An R package for structural equation modeling.
#' *Journal of Statistical Software*, 48(2), 1-36.
#' \doi{10.18637/jss.v048.i02}
#'
#' @seealso [sem_model_preset()] for ready-made models,
#'   [validate_simulation_design()] to review a design before running it.
#'
#' @examples
#' preset <- sem_model_preset("one_factor_cfa")
#' spec <- sem_sim_spec(
#'   population_model = preset$population_model,
#'   fitted_model = preset$fitted_model,
#'   n = c(100, 200),
#'   reps = 10,
#'   missing_rate = c(0, 0.1),
#'   missing = "fiml"
#' )
#' spec
#' @export
sem_sim_spec <- function(population_model,
                         fitted_model = population_model,
                         n = c(100, 250, 500),
                         reps = 1000,
                         estimator = "ML",
                         parameter_conditions = NULL,
                         missing_rate = 0,
                         missing_mechanism = "mcar",
                         missing_targets = NULL,
                         missing_driver = NULL,
                         missing_slope = 1,
                         misspecification = "none",
                         group_variable = NULL,
                         group_labels = NULL,
                         group_proportions = NULL,
                         skewness = 0,
                         kurtosis = 0,
                         missing = "listwise",
                         ordered = NULL,
                         ordered_categories = NULL,
                         ordered_thresholds = NULL,
                         std_lv = TRUE,
                         alpha = 0.05,
                         seed = 20260608,
                         metrics = default_metrics("sem"),
                         study_name = "lavaan Monte Carlo Simulation",
                         research_question = "How does SEM parameter recovery vary across sample sizes?",
                         design_rationale = default_design_rationale("sem"),
                         metric_rationale = default_metric_rationale("sem"),
                         interpretation_plan = default_interpretation_plan("sem"),
                         readiness_mode = c("teaching", "publication")) {
  readiness_mode <- match.arg(readiness_mode)
  population_model <- validate_scalar_string(population_model, "population_model")
  fitted_models <- NULL
  if (is.character(fitted_model) && length(fitted_model) > 1L) {
    if (is.null(names(fitted_model)) || any(!nzchar(trimws(names(fitted_model)))) || anyDuplicated(names(fitted_model))) {
      stop("When `fitted_model` supplies multiple competing models, it must have unique non-empty names.", call. = FALSE)
    }
    if (any(is.na(fitted_model)) || any(!nzchar(trimws(fitted_model)))) {
      stop("Every model in `fitted_model` must be a non-empty character string.", call. = FALSE)
    }
    fitted_models <- stats::setNames(as.character(fitted_model), trimws(names(fitted_model)))
    fitted_model <- fitted_models[[1L]]
  } else {
    fitted_model <- validate_scalar_string(fitted_model, "fitted_model")
  }
  n <- validate_whole_numbers(n, "n", min_value = 2L)
  reps <- validate_whole_numbers(reps, "reps", min_value = 1L, scalar = TRUE)
  if (!is.character(estimator) || length(estimator) == 0L || any(is.na(estimator)) || any(!nzchar(trimws(estimator)))) {
    stop("`estimator` must be a non-empty character vector.", call. = FALSE)
  }
  missing <- validate_scalar_string(missing, "missing")
  alpha <- validate_finite_numeric(
    alpha, "alpha", scalar = TRUE,
    lower = 0, upper = 1, lower_open = TRUE, upper_open = TRUE
  )
  seed <- validate_whole_numbers(seed, "seed", min_value = -.Machine$integer.max, scalar = TRUE)
  missing_rate <- validate_finite_numeric(
    missing_rate, "missing_rate",
    lower = 0, upper = 1, upper_open = TRUE
  )
  if (!is.character(missing_mechanism) || length(missing_mechanism) == 0L || any(is.na(missing_mechanism))) {
    stop("`missing_mechanism` must be a non-empty character vector.", call. = FALSE)
  }
  missing_mechanism <- match.arg(
    tolower(missing_mechanism),
    choices = c("none", "mcar", "mar", "mnar"),
    several.ok = TRUE
  )
  missing_slope <- validate_finite_numeric(missing_slope, "missing_slope", scalar = TRUE)
  misspecification <- match.arg(
    misspecification,
    choices = sem_misspecification_presets()$name
  )
  skewness <- validate_finite_numeric(skewness, "skewness")
  kurtosis <- validate_finite_numeric(kurtosis, "kurtosis")
  if (isFALSE(ordered)) {
    ordered <- NULL
  }
  if (!is.null(ordered)) {
    if (is.logical(ordered)) {
      if (length(ordered) != 1L || is.na(ordered)) {
        stop("`ordered` must be NULL, TRUE/FALSE, or a character vector of variable names.", call. = FALSE)
      }
    } else if (is.character(ordered)) {
      ordered <- trimws(ordered)
      if (!length(ordered) || any(is.na(ordered)) || any(!nzchar(ordered))) {
        stop("`ordered` variable names must be non-empty strings.", call. = FALSE)
      }
      ftab <- tryCatch(lavaan::lavaanify(fitted_model, fixed.x = FALSE), error = function(e) NULL)
      if (!is.null(ftab)) {
        obs_vars <- lavaan::lavNames(ftab, "ov")
        unknown_ord <- setdiff(ordered, obs_vars)
        if (length(unknown_ord)) {
          stop(
            "`ordered` contains variable(s) not observed in `fitted_model`: ",
            paste(unknown_ord, collapse = ", "),
            call. = FALSE
          )
        }
      }
    } else {
      stop("`ordered` must be NULL, TRUE/FALSE, or a character vector of variable names.", call. = FALSE)
    }
  }
  if (!is.null(ordered_thresholds)) {
    ordered_thresholds <- validate_finite_numeric(ordered_thresholds, "ordered_thresholds")
    if (length(ordered_thresholds) >= 2L && any(diff(ordered_thresholds) <= 0)) {
      stop("`ordered_thresholds` must be strictly increasing.", call. = FALSE)
    }
  }
  if (!is.null(ordered_categories)) {
    ordered_categories <- validate_whole_numbers(ordered_categories, "ordered_categories", min_value = 2L, scalar = TRUE)
  } else if (!is.null(ordered) && is.null(ordered_thresholds)) {
    ordered_categories <- 5L
  }
  metrics <- validate_metrics(metrics, "sem")
  if (!is.null(group_labels)) {
    if (!is.character(group_labels) || length(group_labels) < 2L ||
        any(is.na(group_labels)) || any(!nzchar(trimws(group_labels)))) {
      stop("`group_labels` must contain at least two non-empty group names.", call. = FALSE)
    }
    if (anyDuplicated(group_labels)) {
      stop("`group_labels` must contain unique group names.", call. = FALSE)
    }
    group_labels <- as.character(group_labels)
  }
  if (!is.null(group_variable)) {
    group_variable <- validate_scalar_string(group_variable, "group_variable")
    if (is.null(group_labels)) {
      group_labels <- c("group_1", "group_2")
    }
    if (any(n < length(group_labels))) {
      stop("Each sample size in `n` must be at least the number of groups.", call. = FALSE)
    }
  }
  if (!is.null(group_proportions)) {
    if (is.null(group_labels)) {
      stop("`group_proportions` requires `group_variable` or `group_labels`.", call. = FALSE)
    }
    group_proportions <- validate_finite_numeric(
      group_proportions, "group_proportions",
      lower = 0, lower_open = TRUE
    )
    if (length(group_proportions) != length(group_labels)) {
      stop("`group_proportions` must have the same length as `group_labels`.", call. = FALSE)
    }
    group_proportions <- group_proportions / sum(group_proportions)
  }
  parameter_conditions <- normalize_sem_parameter_conditions(parameter_conditions)
  base_fitted_model <- if (!is.null(fitted_models)) fitted_models else fitted_model
  if (!is.null(fitted_models) && !identical(misspecification, "none")) {
    stop(
      "Cannot combine a `misspecification` preset with multiple named `fitted_model` entries; include each competing model explicitly.",
      call. = FALSE
    )
  }
  fitted_model <- apply_sem_misspecification(
    fitted_model = fitted_model,
    preset = misspecification,
    population_model = population_model
  )

  spec <- list(
    type = "sem",
    study_name = as.character(study_name)[1L],
    research_question = as.character(research_question)[1L],
    design_rationale = as.character(design_rationale)[1L],
    metric_rationale = as.character(metric_rationale)[1L],
    interpretation_plan = as.character(interpretation_plan)[1L],
    readiness_mode = readiness_mode,
    population_model = population_model,
    fitted_model = fitted_model,
    fitted_models = fitted_models,
    n = n,
    reps = reps,
    estimator = as.character(estimator),
    parameter_conditions = parameter_conditions,
    missing_rate = missing_rate,
    missing_mechanism = as.character(missing_mechanism),
    missing_targets = if (is.null(missing_targets)) NULL else as.character(missing_targets),
    missing_driver = if (is.null(missing_driver)) NULL else validate_scalar_string(missing_driver, "missing_driver"),
    missing_slope = missing_slope,
    misspecification = as.character(misspecification),
    group_variable = group_variable,
    group_labels = group_labels,
    group_proportions = group_proportions,
    skewness = skewness,
    kurtosis = kurtosis,
    missing = missing,
    ordered = ordered,
    ordered_categories = ordered_categories,
    ordered_thresholds = ordered_thresholds,
    std_lv = isTRUE(std_lv),
    alpha = alpha,
    seed = seed,
    metrics = metrics,
    equations_latex = sem_model_latex(fitted_model, std_lv = isTRUE(std_lv)),
    created_at = as.character(Sys.time())
  )

  class(spec) <- c("mcsimr_sem_spec", "mcsimr_spec", "list")
  if (!identical(misspecification, "none")) {
    attr(spec, "base_fitted_model") <- base_fitted_model
  }
  spec
}

validate_sem_spec <- function(spec) {
  if (!inherits(spec, "mcsimr_sem_spec") && !identical(spec$type, "sem")) {
    stop("`spec` must be created by sem_sim_spec().", call. = FALSE)
  }
  invisible(spec)
}

#' Build the crossed condition grid for an SEM simulation
#'
#' @param spec A simulation specification created by [sem_sim_spec()].
#'
#' @return A data frame with one row per simulation condition and the columns
#'   `condition_id`, `n`, `estimator`, `missing_rate`, `missing_mechanism`,
#'   `skewness`, `kurtosis`, and `parameter_conditions` (a readable label of
#'   the varied parameter values, or `"none"`). One further column,
#'   `param_1`, `param_2`, ..., is added for each varied population parameter.
#'
#' @seealso [sem_design_summary()], [condition_shards()]
#'
#' @examples
#' preset <- sem_model_preset("one_factor_cfa")
#' spec <- sem_sim_spec(
#'   preset$population_model,
#'   preset$fitted_model,
#'   n = c(100, 200),
#'   reps = 10,
#'   parameter_conditions = preset$parameter_conditions
#' )
#' sem_condition_grid(spec)
#' @export
sem_condition_grid <- function(spec) {
  grid <- expand.grid(
    n = spec$n,
    estimator = spec$estimator,
    missing_rate = spec$missing_rate,
    missing_mechanism = spec$missing_mechanism,
    skewness = spec$skewness,
    kurtosis = spec$kurtosis,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )

  parameter_conditions <- normalize_sem_parameter_conditions(spec$parameter_conditions)
  param_cols <- sem_condition_column_names(parameter_conditions)
  if (nrow(parameter_conditions) > 0L) {
    grps <- unique(parameter_conditions$group)
    grp_indices <- lapply(grps, function(g) {
      rows <- which(parameter_conditions$group == g)
      seq_len(length(parameter_conditions$values[[rows[[1L]]]]))
    })
    names(grp_indices) <- grps
    idx_grid <- expand.grid(grp_indices, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    value_list <- vector("list", nrow(parameter_conditions))
    names(value_list) <- param_cols
    for (g in grps) {
      rows <- which(parameter_conditions$group == g)
      pos <- idx_grid[[g]]
      for (r in rows) {
        value_list[[param_cols[[r]]]] <- parameter_conditions$values[[r]][pos]
      }
    }
    value_grid <- as.data.frame(value_list, stringsAsFactors = FALSE)

    grid <- cbind(
      grid[rep(seq_len(nrow(grid)), each = nrow(value_grid)), , drop = FALSE],
      value_grid[rep(seq_len(nrow(value_grid)), times = nrow(grid)), , drop = FALSE]
    )

    # Concise display label: collapse coupled groups to group_name = lead_value
    grid$parameter_conditions <- vapply(seq_len(nrow(grid)), function(row_i) {
      pieces <- vapply(grps, function(g) {
        rows <- which(parameter_conditions$group == g)
        if (length(rows) == 1L) {
          paste0(parameter_conditions$label[[rows[[1L]]]], " = ", grid[[param_cols[[rows[[1L]]]]]][[row_i]])
        } else {
          paste0(g, " = ", grid[[param_cols[[rows[[1L]]]]]][[row_i]])
        }
      }, character(1L))
      paste(pieces, collapse = "; ")
    }, character(1L))
  } else {
    grid$parameter_conditions <- "none"
  }

  has_models <- !is.null(spec$fitted_models) && length(spec$fitted_models) > 1L
  data_condition_ids <- seq_len(nrow(grid))
  if (has_models) {
    m_names <- names(spec$fitted_models)
    n_base <- nrow(grid)
    grid <- grid[rep(seq_len(n_base), times = length(m_names)), , drop = FALSE]
    grid$fitted_model <- rep(m_names, each = n_base)
    data_condition_ids <- rep(seq_len(n_base), times = length(m_names))
  }

  grid$condition_id <- seq_len(nrow(grid))
  rownames(grid) <- NULL
  ordered_cols <- c(
    "condition_id",
    if (has_models) "fitted_model" else character(),
    "n", "estimator", "missing_rate", "missing_mechanism",
    "skewness", "kurtosis", "parameter_conditions", param_cols
  )
  out <- grid[ordered_cols]
  if (has_models) {
    attr(out, "data_condition_ids") <- data_condition_ids
  }
  out
}

#' @rdname sem_model_latex
#' @export
spec_equations <- function(spec) {
  if (!is.null(spec$equations_latex)) {
    return(spec$equations_latex)
  }
  if (identical(spec$type, "ols")) {
    return(ols_formula_latex(spec$fitted_formula))
  }
  character()
}

#' Performance metrics available for simulation summaries
#'
#' `metric_catalog()` lists every performance metric that the summary
#' functions can compute, with a plain-language definition.
#' `default_metrics()` returns the subset used when a specification does not
#' request particular metrics.
#'
#' Empirical and model-based standard errors and the Monte Carlo standard
#' errors of bias, coverage, and rejection rates follow the definitions in
#' Morris, White, and Crowther (2019).
#'
#' @inheritParams default_design_rationale
#'
#' @return `metric_catalog()` returns a data frame with the character columns
#'   `metric` (the name to use in `metrics` arguments) and `description`.
#'   `default_metrics()` returns a character vector of metric names.
#'
#' @references
#' Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
#' studies to evaluate statistical methods. *Statistics in Medicine*, 38(11),
#' 2074-2102. \doi{10.1002/sim.8086}
#'
#' @examples
#' metric_catalog("ols")
#' default_metrics("sem")
#' @export
metric_catalog <- function(model = c("ols", "sem", "custom")) {
  model <- match.arg(model)
  catalog <- data.frame(
    metric = c(
      "mean_estimate", "bias", "relative_bias", "mse", "rmse",
      "empirical_se", "model_se",
      "coverage", "rejection_rate", "power", "type_i_error",
      "mcse_bias", "mcse_coverage", "mcse_rejection", "convergence_rate",
      "mean_runtime_sec", "total_runtime_sec"
    ),
    description = c(
      "Mean parameter estimate across replications.",
      "Average estimate minus the population value.",
      "Bias divided by the population value when the population value is nonzero.",
      "Mean squared error of the estimate.",
      "Square root of MSE.",
      "Empirical standard error: standard deviation of the estimates across replications.",
      "Model-based standard error: root mean squared estimated standard error.",
      "Proportion of confidence intervals containing the population value.",
      "Proportion of p-values below alpha.",
      "Rejection rate for nonzero population effects.",
      "Rejection rate for zero population effects.",
      "Monte Carlo standard error of the bias.",
      "Monte Carlo standard error of the coverage.",
      "Monte Carlo standard error of the rejection rate.",
      if (model == "ols") {
        "Proportion of replications that produced analyzable results."
      } else {
        "Proportion of replications that converged."
      },
      "Average elapsed model-fitting time per replication (seconds).",
      "Total elapsed model-fitting time across all replications in the condition (seconds)."
    ),
    stringsAsFactors = FALSE
  )
  if (model %in% c("ols", "custom")) {
    return(catalog)
  }

  rbind(
    catalog,
    data.frame(
      metric = c("improper_solution_rate", "mean_cfi", "mean_tli", "mean_rmsea", "mean_srmr"),
      description = c(
        "Proportion of SEM replications with inadmissible estimates.",
        "Average comparative fit index.",
        "Average Tucker-Lewis index.",
        "Average RMSEA.",
        "Average SRMR."
      ),
      stringsAsFactors = FALSE
    )
  )
}

#' @rdname metric_catalog
#' @export
default_metrics <- function(model = c("ols", "sem", "custom")) {
  model <- match.arg(model)
  if (model %in% c("ols", "custom")) {
    return(c(
      "mean_estimate", "bias", "relative_bias", "mse", "rmse",
      "coverage", "rejection_rate", "power", "type_i_error",
      "mcse_rejection", "convergence_rate", "mean_runtime_sec"
    ))
  }
  c(
    "mean_estimate", "bias", "relative_bias", "mse", "rmse",
    "coverage", "rejection_rate", "power", "type_i_error",
    "mcse_rejection", "convergence_rate", "improper_solution_rate",
    "mean_cfi", "mean_tli", "mean_rmsea", "mean_srmr", "mean_runtime_sec"
  )
}
