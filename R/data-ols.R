make_predictor_cov <- function(p, rho) {
  mat <- matrix(rho, nrow = p, ncol = p)
  diag(mat) <- 1
  mat
}

generate_ols_data <- function(n, betas, intercept, predictor_correlation, error_sd, chol_sigma = NULL) {
  p <- length(betas)
  if (is.null(chol_sigma)) {
    sigma <- make_predictor_cov(p, predictor_correlation)
    chol_sigma <- chol(sigma)
  }
  x_raw <- matrix(stats::rnorm(n * p), nrow = n, ncol = p)
  x <- x_raw %*% chol_sigma
  colnames(x) <- paste0("x", seq_len(p))

  y <- as.numeric(intercept + x %*% betas + stats::rnorm(n, sd = error_sd))
  data.frame(y = y, x, check.names = FALSE)
}

fit_ols_model <- function(dat, fitted_formula = NULL) {
  if (is.null(fitted_formula)) {
    predictors <- setdiff(names(dat), "y")
    fitted_formula <- paste("y ~", paste(predictors, collapse = " + "))
  }
  form <- if (inherits(fitted_formula, "formula")) fitted_formula else stats::as.formula(fitted_formula)
  stats::lm(form, data = dat)
}

extract_ols_estimates <- function(fit, true_betas, alpha) {
  coef_table <- summary(fit)$coefficients
  terms <- rownames(coef_table)
  est <- unname(coef_table[, "Estimate"])
  se <- unname(coef_table[, "Std. Error"])
  crit <- stats::qt(1 - alpha / 2, df = fit$df.residual)
  true_values <- c("(Intercept)" = NA_real_, stats::setNames(true_betas, paste0("x", seq_along(true_betas))))

  data.frame(
    term = terms,
    estimate = est,
    std_error = se,
    statistic = unname(coef_table[, "t value"]),
    p_value = unname(coef_table[, "Pr(>|t|)"]),
    conf_low = est - crit * se,
    conf_high = est + crit * se,
    true_value = unname(true_values[terms]),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}
