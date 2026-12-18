#' Ready-made OLS simulation templates
#'
#' `ols_model_presets()` lists built-in linear regression simulation designs
#' for teaching, method courses, and dissertation pilots. `ols_model_preset()`
#' returns one preset together with a ready-to-run [ols_sim_spec()]
#' specification and rationale text.
#'
#' @param name Preset name, one of the values in the `name` column of
#'   `ols_model_presets()`.
#'
#' @return `ols_model_presets()` returns a data frame with the character
#'   columns `name`, `title`, and `description`.
#'
#'   `ols_model_preset()` returns a list of class `"mcsimr_ols_preset"` with
#'   `name`, `title`, `description`, `spec` (an [ols_sim_spec()] object), and
#'   the individual design fields (`n`, `reps`, `betas`, `intercept`,
#'   `predictor_correlation`, `error_sd`, `fitted_formula`, `study_name`,
#'   `research_question`, `design_rationale`, `metric_rationale`,
#'   `interpretation_plan`).
#'
#' @seealso [ols_sim_spec()], [sem_model_presets()]
#'
#' @examples
#' ols_model_presets()
#'
#' preset <- ols_model_preset("omitted_variable_bias")
#' preset$spec
#' @export
ols_model_presets <- function() {
  data.frame(
    name = c(
      "power_and_type_i",
      "collinearity_precision",
      "omitted_variable_bias",
      "small_sample_noise"
    ),
    title = c(
      "Power and Type I error across N",
      "Collinearity and estimator precision",
      "Omitted-variable bias",
      "Residual noise in small samples"
    ),
    description = c(
      "Compare power for nonzero slopes and Type I error for a null predictor across sample sizes.",
      "Examine how increasing correlation among predictors inflates standard errors and lowers power.",
      "Fit a misspecified model that omits a correlated predictor to see bias and CI under-coverage.",
      "Evaluate parameter recovery and RMSE across small-to-moderate N under increasing error SD."
    ),
    stringsAsFactors = FALSE
  )
}

#' @rdname ols_model_presets
#' @export
ols_model_preset <- function(name = "power_and_type_i") {
  presets <- ols_model_presets()
  name <- match.arg(name, presets$name)
  desc <- presets$description[presets$name == name]

  cfg <- switch(
    name,
    power_and_type_i = list(
      title = "Power and Type I error across N",
      n = c(50L, 100L, 250L),
      reps = 200L,
      betas = c(0.20, 0.35, 0.00),
      intercept = 0,
      predictor_correlation = c(0.00, 0.30),
      error_sd = 1,
      fitted_formula = "y ~ x1 + x2 + x3",
      study_name = "OLS Power and Type I Error Study",
      research_question = "How do statistical power and Type I error change across sample size and predictor correlation?",
      design_rationale = "Sample sizes span small to moderate applied studies, pairing two nonzero slopes with one true null predictor.",
      metric_rationale = "Bias, coverage, power, Type I error, and rejection MCSE quantify both point recovery and hypothesis testing.",
      interpretation_plan = "Verify nominal Type I error near alpha for x3 and identify the minimum N achieving at least .80 power for x1 and x2."
    ),
    collinearity_precision = list(
      title = "Collinearity and estimator precision",
      n = c(75L, 150L, 300L),
      reps = 200L,
      betas = c(0.25, 0.25, 0.00),
      intercept = 0,
      predictor_correlation = c(0.00, 0.50, 0.80),
      error_sd = 1,
      fitted_formula = "y ~ x1 + x2 + x3",
      study_name = "OLS Collinearity and Precision Study",
      research_question = "How strongly does predictor collinearity degrade precision (RMSE, empirical SE) and power while leaving OLS unbiased?",
      design_rationale = "Predictor correlations range from orthogonal (0) to severe collinearity (0.80) across three sample sizes.",
      metric_rationale = "Bias, empirical SE, model SE, RMSE, coverage, and power separate unbiasedness from variance inflation.",
      interpretation_plan = "Confirm near-zero bias and nominal coverage across correlations while quantifying the power loss at r = 0.80."
    ),
    omitted_variable_bias = list(
      title = "Omitted-variable bias",
      n = c(50L, 150L, 400L),
      reps = 200L,
      betas = c(0.30, 0.40),
      intercept = 0,
      predictor_correlation = c(0.00, 0.30, 0.60),
      error_sd = 1,
      fitted_formula = "y ~ x1",
      study_name = "OLS Omitted-Variable Bias Study",
      research_question = "How do bias and confidence interval coverage behave when a correlated true predictor (x2) is omitted from the fitted model?",
      design_rationale = "Correlations between x1 and omitted x2 vary from 0 (no bias) to 0.60 (strong confounding) across increasing N.",
      metric_rationale = "Bias, relative bias, RMSE, and coverage show how larger sample sizes worsen under-coverage under misspecification.",
      interpretation_plan = "Contrast orthogonal predictors (unbiased) with correlated predictors where bias persists and coverage collapses as N grows."
    ),
    small_sample_noise = list(
      title = "Residual noise in small samples",
      n = c(30L, 60L, 120L),
      reps = 200L,
      betas = c(0.30, 0.00),
      intercept = 0,
      predictor_correlation = 0.20,
      error_sd = c(0.5, 1.0, 2.0),
      fitted_formula = "y ~ x1 + x2",
      study_name = "OLS Small-Sample Residual Noise Study",
      research_question = "How do residual noise levels affect RMSE, empirical SE, and power in small-to-moderate regression samples?",
      design_rationale = "Error SD spans half to double unit variance across small sample sizes common in pilot and behavioral studies.",
      metric_rationale = "RMSE, empirical SE, model SE, coverage, power, and Type I error summarize accuracy and uncertainty calibration.",
      interpretation_plan = "Compare empirical and model-based SEs across noise levels and note when power falls below practical thresholds."
    )
  )

  spec <- ols_sim_spec(
    n = cfg$n,
    reps = cfg$reps,
    betas = cfg$betas,
    intercept = cfg$intercept,
    predictor_correlation = cfg$predictor_correlation,
    error_sd = cfg$error_sd,
    fitted_formula = cfg$fitted_formula,
    study_name = cfg$study_name,
    research_question = cfg$research_question,
    design_rationale = cfg$design_rationale,
    metric_rationale = cfg$metric_rationale,
    interpretation_plan = cfg$interpretation_plan
  )

  out <- c(
    list(name = name, description = desc, spec = spec),
    cfg
  )
  class(out) <- c("mcsimr_ols_preset", "list")
  out
}
