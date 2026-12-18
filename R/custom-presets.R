#' Ready-made custom simulation templates for advanced models
#'
#' `custom_model_presets()` lists built-in custom simulation templates for
#' common methodological research and dissertation topics beyond OLS and
#' continuous SEM: reliability estimation (coefficient alpha vs. McDonald's
#' omega), multilevel variance decomposition (Rights & Sterba, 2019),
#' location-scale regression, and proportional-odds ordinal logistic
#' regression. `custom_model_preset()` returns one preset together with a
#' ready-to-run [custom_sim_spec()] and editable source code strings for the
#' Shiny workbench.
#'
#' @param name Preset name, one of the values in the `name` column of
#'   `custom_model_presets()`.
#'
#' @return `custom_model_presets()` returns a data frame with the character
#'   columns `name`, `title`, and `description`.
#'
#'   `custom_model_preset()` returns a list of class `"mcsimr_custom_preset"`
#'   with `name`, `title`, `description`, `spec` (a [custom_sim_spec()]
#'   object), and `builder` (character source strings `conditions_code`,
#'   `generate_code`, `analyze_code`, and `truth_code` used by the Shiny app).
#'
#' @references
#' Harris, M. A., & McCoach, D. B. (2025). Classify with caution: An
#' illustrative example using mixture models and machine learning.
#' *Journal of Research in Personality*, 116, 104602.
#' \doi{10.1016/j.jrp.2025.104602}
#'
#' Rights, J. D., & Sterba, S. K. (2019). Quantifying explained variance in
#' multilevel models: An integrative framework for defining R-squared
#' measures. *Psychological Methods*, 24(3), 309-338.
#' \doi{10.1037/met0000184}
#'
#' @seealso [custom_sim_spec()], [sem_model_presets()], [ols_model_presets()]
#'
#' @examples
#' custom_model_presets()
#'
#' preset <- custom_model_preset("location_scale")
#' spec <- preset$spec
#' spec$reps <- 5L
#' study <- run_simulation_study(spec)
#' summary(study)[c("n", "gamma_1", "term", "bias", "coverage")]
#' @export
custom_model_presets <- function() {
  data.frame(
    name = c(
      "reliability_alpha_omega",
      "multilevel_rights_sterba",
      "location_scale",
      "ordinal_logistic",
      "irt_models",
      "functional_forms_links",
      "irt_vs_sem",
      "mixture_vs_ml"
    ),
    title = c(
      "Reliability: Coefficient alpha vs. McDonald's omega",
      "Multilevel R-squared (Rights & Sterba, 2019)",
      "Location-scale regression (heteroscedastic MLE)",
      "Ordinal logistic regression (proportional odds)",
      "IRT Suite: 1PL-4PL, GRM, PCM, RSM, NRM, MIRT, and NIRT",
      "Functional Forms & Links: Linear vs. Logit / Probit / Exponential / Nonlinear-in-Parameters",
      "Cross-paradigm: SEM Data to IRT vs. WLSMV vs. ML",
      "Cross-model: Mixture Models & Bayesian LCA vs. Machine Learning (Harris & McCoach, 2025)"
    ),
    description = c(
      "Compare Cronbach's alpha and McDonald's omega under tau-equivalent versus congeneric factor loadings.",
      "Estimate a two-level random-intercept and random-slope model via REML and evaluate Rights & Sterba (2019) R-squared variance decomposition.",
      "Jointly model both the conditional mean (location) and log residual SD (scale) of a continuous outcome.",
      "Recover proportional-odds slopes under symmetric versus skewed 4-category ordinal thresholds.",
      "Simulate and recover 1PL, 2PL, 3PL, 4PL, GRM, PCM, RSM, NRM, 2D MIRT, and nonparametric NIRT parameters alongside marginal reliability, Standard Error of Measurement, EAP trait RMSE, and runtime.",
      "Compare how variables relate across linear OLS, linear-in-parameters polynomial, logistic (logit), probit, cloglog, log-link exponential GLM, log-transformed OLS, and nonlinear-in-parameters exponential models on paired datasets.",
      "Compare Marginal Maximum Likelihood 2PL/Graded IRT against categorical SEM (WLSMV) and continuous SEM (ML) on identical simulated item responses.",
      "Full 10-method, 8-condition Big Five benchmark of Harris & McCoach (2025): compares LCA, 90/10 LCA, Bayesian Gibbs LCA, 5-Factor Mixture, Complete-Linkage Hierarchical, K-means, K-medians, CART, Conditional Inference Tree, and Evolutionary Tree on Accuracy, PPV, Sensitivity, Specificity, and Runtime."
    ),
    stringsAsFactors = FALSE
  )
}

#' @rdname custom_model_presets
#' @export
custom_model_preset <- function(name = "reliability_alpha_omega") {
  presets <- custom_model_presets()
  name <- match.arg(name, presets$name)
  desc <- presets$description[presets$name == name]
  title <- presets$title[presets$name == name]

  cfg <- switch(
    name,
    reliability_alpha_omega = custom_preset_reliability(),
    multilevel_rights_sterba = custom_preset_rights_sterba(),
    location_scale = custom_preset_location_scale(),
    ordinal_logistic = custom_preset_ordinal_logistic(),
    irt_models = custom_preset_irt_models(),
    functional_forms_links = custom_preset_functional_forms(),
    irt_vs_sem = custom_preset_irt_vs_sem(),
    mixture_vs_ml = custom_preset_mixture_vs_ml()
  )

  spec <- custom_sim_spec(
    conditions = cfg$conditions,
    generate = cfg$generate,
    analyze = cfg$analyze,
    truth = cfg$truth,
    reps = cfg$reps,
    packages = cfg$packages,
    metrics = if (!is.null(cfg$metrics)) cfg$metrics else default_metrics("custom"),
    model_label = cfg$model_label,
    study_name = cfg$study_name,
    research_question = cfg$research_question,
    design_rationale = cfg$design_rationale,
    metric_rationale = cfg$metric_rationale,
    interpretation_plan = cfg$interpretation_plan
  )

  out <- list(
    name = name,
    title = title,
    description = desc,
    spec = spec,
    builder = cfg$builder
  )
  class(out) <- c("mcsimr_custom_preset", "list")
  out
}

custom_preset_reliability <- function() {
  conditions <- list(
    n = c(100L, 300L),
    loading_pattern = c("tau_equivalent", "congeneric")
  )
  generate <- function(condition) {
    loadings <- if (identical(condition$loading_pattern, "tau_equivalent")) {
      c(0.75, 0.75, 0.75, 0.75)
    } else {
      c(0.90, 0.80, 0.50, 0.30)
    }
    resid_sd <- sqrt(1 - loadings^2)
    f <- stats::rnorm(condition$n)
    y <- sapply(seq_along(loadings), function(j) {
      loadings[j] * f + stats::rnorm(condition$n, sd = resid_sd[j])
    })
    colnames(y) <- paste0("y", seq_along(loadings))
    as.data.frame(y)
  }
  analyze <- function(data, condition) {
    k <- ncol(data)
    cov_mat <- stats::cov(data)
    alpha_est <- (k / (k - 1)) * (1 - sum(diag(cov_mat)) / sum(cov_mat))

    fit <- suppressWarnings(lavaan::cfa("f =~ y1 + y2 + y3 + y4", data = data, std.lv = TRUE))
    conv <- isTRUE(lavaan::lavInspect(fit, "converged"))
    pe <- lavaan::parameterEstimates(fit)
    lam <- pe$est[pe$op == "=~"]
    theta <- pe$est[pe$op == "~~" & pe$lhs == pe$rhs & pe$lhs != "f"]
    omega_est <- if (conv && all(is.finite(lam)) && all(is.finite(theta)) && all(theta > 0)) {
      sum(lam)^2 / (sum(lam)^2 + sum(theta))
    } else {
      NA_real_
    }
    data.frame(
      term = c("alpha", "omega"),
      estimate = c(alpha_est, omega_est),
      converged = c(TRUE, conv && is.finite(omega_est)),
      stringsAsFactors = FALSE
    )
  }
  truth <- function(condition) {
    loadings <- if (identical(condition$loading_pattern, "tau_equivalent")) {
      c(0.75, 0.75, 0.75, 0.75)
    } else {
      c(0.90, 0.80, 0.50, 0.30)
    }
    theta <- 1 - loadings^2
    true_rel <- sum(loadings)^2 / (sum(loadings)^2 + sum(theta))
    c(alpha = true_rel, omega = true_rel)
  }

  list(
    conditions = conditions,
    generate = generate,
    analyze = analyze,
    truth = truth,
    reps = 100L,
    packages = "lavaan",
    model_label = "unidimensional reliability model (alpha vs. omega)",
    study_name = "Coefficient Alpha vs. McDonald's Omega Simulation",
    research_question = "How biased is Cronbach's alpha relative to McDonald's omega when factor loadings depart from tau-equivalence?",
    design_rationale = "Tau-equivalent and strongly congeneric four-item scales are crossed with moderate and larger sample sizes.",
    metric_rationale = "Bias, relative bias, RMSE, and empirical SE compare accuracy and sampling variability of alpha and omega.",
    interpretation_plan = "Contrast bias under tau-equivalence (both unbiased) against congeneric items where alpha underestimates true reliability.",
    builder = list(
      conditions_code = paste(deparse(conditions), collapse = "\n"),
      generate_code = paste(deparse(generate), collapse = "\n"),
      analyze_code = paste(deparse(analyze), collapse = "\n"),
      truth_code = paste(deparse(truth), collapse = "\n"),
      packages = "lavaan"
    )
  )
}

custom_preset_rights_sterba <- function() {
  conditions <- list(
    n_clusters = c(30L, 80L),
    cluster_size = c(15L, 30L),
    tau11 = c(0.05, 0.20)
  )
  generate <- function(condition) {
    j_n <- as.integer(condition$n_clusters)
    nj <- as.integer(condition$cluster_size)
    grp <- rep(seq_len(j_n), each = nj)
    w_j <- stats::rnorm(j_n)
    w <- w_j[grp]
    x_raw <- stats::rnorm(j_n * nj)
    x_c <- x_raw - stats::ave(x_raw, grp)
    x <- x_c * sqrt(nj / (nj - 1))
    u0 <- stats::rnorm(j_n, 0, sqrt(0.30))
    u1 <- stats::rnorm(j_n, 0, sqrt(condition$tau11))
    e <- stats::rnorm(j_n * nj, 0, sqrt(0.70))
    y <- 0.50 * x + 0.40 * w + u0[grp] + u1[grp] * x + e
    data.frame(grp = grp, y = y, x = x, w = w)
  }
  analyze <- function(data, condition) {
    # Precompute cluster sufficient statistics once before REML optimization
    # and invert every 2x2 cluster matrix in closed-form vectorized arithmetic.
    groups <- split(seq_len(nrow(data)), data$grp)
    x_mat <- cbind(1, data$x, data$w)
    y <- data$y
    n <- nrow(data)
    p <- ncol(x_mat)
    J <- length(groups)
    n_g <- numeric(J)
    s_x <- numeric(J)
    s_x2 <- numeric(J)
    Z1X <- matrix(0, nrow = J, ncol = p)
    Z2X <- matrix(0, nrow = J, ncol = p)
    z1y <- numeric(J)
    z2y <- numeric(J)
    for (g in seq_len(J)) {
      idx <- groups[[g]]
      xg <- x_mat[idx, , drop = FALSE]
      x1 <- xg[, 2L]
      yg <- y[idx]
      n_g[g] <- length(idx)
      s_x[g] <- sum(x1)
      s_x2[g] <- sum(x1 * x1)
      Z1X[g, ] <- colSums(xg)
      Z2X[g, ] <- as.numeric(crossprod(x1, xg))
      z1y[g] <- sum(yg)
      z2y[g] <- sum(x1 * yg)
    }
    XtX_tot <- crossprod(x_mat)
    Xty_tot <- as.numeric(crossprod(x_mat, y))
    yty_tot <- sum(y * y)

    eval_reml <- function(r0, r1) {
      m11 <- n_g + 1 / r0
      m12 <- s_x
      m22 <- s_x2 + 1 / r1
      det_g <- m11 * m22 - m12 * m12
      if (any(det_g <= 0)) return(NULL)
      logdet <- J * (log(r0) + log(r1)) + sum(log(det_g))
      a11 <- m22 / det_g
      a12 <- -m12 / det_g
      a22 <- m11 / det_g
      inv_Z1X <- Z1X * a11 + Z2X * a12
      inv_Z2X <- Z1X * a12 + Z2X * a22
      inv_z1y <- a11 * z1y + a12 * z2y
      inv_z2y <- a12 * z1y + a22 * z2y
      xtvix <- XtX_tot - crossprod(Z1X, inv_Z1X) - crossprod(Z2X, inv_Z2X)
      xtviy <- Xty_tot - as.numeric(crossprod(Z1X, inv_z1y) + crossprod(Z2X, inv_z2y))
      ytviy <- yty_tot - sum(z1y * inv_z1y + z2y * inv_z2y)
      lx <- tryCatch(chol(xtvix), error = function(e) NULL)
      if (is.null(lx)) return(NULL)
      beta <- as.numeric(backsolve(lx, forwardsolve(t(lx), xtviy)))
      rss <- max(1e-12, as.numeric(ytviy - crossprod(xtviy, beta)))
      sig2 <- rss / (n - p)
      obj <- 0.5 * ((n - p) * log(sig2) + logdet + 2 * sum(log(diag(lx))) + (n - p))
      list(obj = obj, beta = beta, sig2 = sig2, tau00 = r0 * sig2, tau11 = r1 * sig2)
    }

    opt <- stats::optim(
      par = c(log(0.3), log(0.1)),
      fn = function(par) {
        res <- eval_reml(exp(par[1L]), exp(par[2L]))
        if (is.null(res) || !is.finite(res$obj)) 1e12 else res$obj
      },
      method = "L-BFGS-B",
      lower = c(-12, -12),
      upper = c(8, 8)
    )
    fit <- eval_reml(exp(opt$par[1L]), exp(opt$par[2L]))
    if (is.null(fit)) {
      return(data.frame(term = "r2_fvm", estimate = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
    }
    vx <- stats::var(data$x)
    vw <- stats::var(data$w)
    f1 <- (fit$beta[2L]^2) * vx
    f2 <- (fit$beta[3L]^2) * vw
    v <- fit$tau11 * vx
    m <- fit$tau00
    tot <- f1 + f2 + v + m + fit$sig2
    data.frame(
      term = c("r2_f1", "r2_f2", "r2_f", "r2_v", "r2_m", "r2_fvm"),
      estimate = c(f1, f2, f1 + f2, v, m, f1 + f2 + v + m) / tot,
      converged = identical(opt$convergence, 0L),
      stringsAsFactors = FALSE
    )
  }
  truth <- function(condition) {
    f1 <- 0.50^2
    f2 <- 0.40^2
    v <- condition$tau11
    m <- 0.30
    sig2 <- 0.70
    tot <- f1 + f2 + v + m + sig2
    c(
      r2_f1 = f1 / tot,
      r2_f2 = f2 / tot,
      r2_f = (f1 + f2) / tot,
      r2_v = v / tot,
      r2_m = m / tot,
      r2_fvm = (f1 + f2 + v + m) / tot
    )
  }

  list(
    conditions = conditions,
    generate = generate,
    analyze = analyze,
    truth = truth,
    reps = 50L,
    packages = character(),
    model_label = "two-level multilevel model (Rights & Sterba R-squared)",
    study_name = "Multilevel Variance Decomposition (Rights & Sterba, 2019)",
    research_question = "How accurately are Rights and Sterba (2019) multilevel R-squared components recovered across cluster counts, cluster sizes, and random-slope variance?",
    design_rationale = "Number of clusters, cluster size, and random-slope variance span typical education and psychology multilevel designs.",
    metric_rationale = "Bias, RMSE, empirical SE, and convergence summarize recovery of fixed, random-slope, random-intercept, and total explained variance.",
    interpretation_plan = "Compare recovery of marginal (r2_f), slope-variance (r2_v), intercept-variance (r2_m), and conditional (r2_fvm) R-squared as cluster count grows.",
    builder = list(
      conditions_code = paste(deparse(conditions), collapse = "\n"),
      generate_code = paste(deparse(generate), collapse = "\n"),
      analyze_code = paste(deparse(analyze), collapse = "\n"),
      truth_code = paste(deparse(truth), collapse = "\n"),
      packages = ""
    )
  )
}

custom_preset_location_scale <- function() {
  conditions <- list(
    n = c(150L, 400L),
    gamma_1 = c(0.0, 0.4)
  )
  generate <- function(condition) {
    x <- stats::rnorm(condition$n)
    mu <- 1.0 + 0.50 * x
    sd_i <- exp(0.0 + condition$gamma_1 * x)
    y <- stats::rnorm(condition$n, mean = mu, sd = sd_i)
    data.frame(y = y, x = x)
  }
  analyze <- function(data, condition) {
    xv <- data$x
    yv <- data$y
    nll <- function(par) {
      mu <- par[1L] + par[2L] * xv
      log_sd <- par[3L] + par[4L] * xv
      if (any(abs(log_sd) > 20)) return(1e12)
      z <- (yv - mu) * exp(-log_sd)
      sum(log_sd + 0.5 * z * z)
    }
    gr <- function(par) {
      mu <- par[1L] + par[2L] * xv
      log_sd <- pmin(pmax(par[3L] + par[4L] * xv, -20), 20)
      inv_sd <- exp(-log_sd)
      z <- (yv - mu) * inv_sd
      d_mu <- -z * inv_sd
      d_ls <- 1 - z * z
      c(sum(d_mu), sum(d_mu * xv), sum(d_ls), sum(d_ls * xv))
    }
    ols <- stats::lm.fit(cbind(1, xv), yv)
    start <- c(ols$coefficients[1L], ols$coefficients[2L], log(max(stats::sd(ols$residuals), 1e-4)), 0)
    opt <- stats::optim(start, nll, gr = gr, method = "BFGS", hessian = TRUE)
    vcov_mat <- tryCatch(solve(opt$hessian), error = function(e) NULL)
    se <- if (!is.null(vcov_mat) && all(diag(vcov_mat) > 0)) sqrt(diag(vcov_mat)) else rep(NA_real_, 4L)
    data.frame(
      term = c("beta_0", "beta_1", "gamma_0", "gamma_1"),
      estimate = opt$par,
      std_error = se,
      converged = identical(opt$convergence, 0L),
      stringsAsFactors = FALSE
    )
  }
  truth <- function(condition) {
    c(beta_0 = 1.0, beta_1 = 0.50, gamma_0 = 0.0, gamma_1 = condition$gamma_1)
  }

  list(
    conditions = conditions,
    generate = generate,
    analyze = analyze,
    truth = truth,
    reps = 100L,
    packages = character(),
    model_label = "location-scale regression model",
    study_name = "Location-Scale Regression Simulation",
    research_question = "How well does joint maximum likelihood recover location and log-scale parameters, Type I error, and power across sample sizes?",
    design_rationale = "Includes both a homoscedastic null (gamma_1 = 0) for Type I error and heteroscedastic scale effect (gamma_1 = 0.4) for power.",
    metric_rationale = "Bias, RMSE, empirical vs. model SE, coverage, power, and Type I error evaluate both location and scale submodels.",
    interpretation_plan = "Check nominal Type I error when gamma_1 = 0 and compare precision of scale versus location slopes across sample sizes.",
    builder = list(
      conditions_code = paste(deparse(conditions), collapse = "\n"),
      generate_code = paste(deparse(generate), collapse = "\n"),
      analyze_code = paste(deparse(analyze), collapse = "\n"),
      truth_code = paste(deparse(truth), collapse = "\n"),
      packages = ""
    )
  )
}

custom_preset_ordinal_logistic <- function() {
  conditions <- list(
    n = c(200L, 500L),
    thresholds = c("symmetric", "skewed")
  )
  generate <- function(condition) {
    x1 <- stats::rnorm(condition$n)
    x2 <- stats::rnorm(condition$n)
    ystar <- 0.60 * x1 - 0.30 * x2 + stats::rlogis(condition$n)
    cuts <- if (identical(condition$thresholds, "symmetric")) {
      c(-1.0, 0.0, 1.0)
    } else {
      c(0.0, 0.8, 1.8)
    }
    y <- findInterval(ystar, cuts) + 1L
    data.frame(y = y, x1 = x1, x2 = x2)
  }
  analyze <- function(data, condition) {
    if (length(unique(data$y)) < 4L) {
      return(data.frame(
        term = c("beta_1", "beta_2"),
        estimate = c(NA_real_, NA_real_),
        std_error = c(NA_real_, NA_real_),
        converged = c(FALSE, FALSE),
        stringsAsFactors = FALSE
      ))
    }
    x1 <- data$x1
    x2 <- data$x2
    y <- data$y
    i1 <- y == 1L
    i2 <- y == 2L
    i3 <- y == 3L
    i4 <- y == 4L
    nll <- function(par) {
      t1 <- par[3L]
      t2 <- t1 + exp(par[4L])
      t3 <- t2 + exp(par[5L])
      eta <- par[1L] * x1 + par[2L] * x2
      c1 <- stats::plogis(t1 - eta)
      c2 <- stats::plogis(t2 - eta)
      c3 <- stats::plogis(t3 - eta)
      p <- numeric(length(y))
      p[i1] <- c1[i1]
      p[i2] <- c2[i2] - c1[i2]
      p[i3] <- c3[i3] - c2[i3]
      p[i4] <- 1 - c3[i4]
      -sum(log(pmax(p, 1e-15)))
    }
    gr <- function(par) {
      t1 <- par[3L]
      e4 <- exp(par[4L])
      e5 <- exp(par[5L])
      t2 <- t1 + e4
      t3 <- t2 + e5
      eta <- par[1L] * x1 + par[2L] * x2
      c1 <- stats::plogis(t1 - eta)
      c2 <- stats::plogis(t2 - eta)
      c3 <- stats::plogis(t3 - eta)
      d1 <- c1 * (1 - c1)
      d2 <- c2 * (1 - c2)
      d3 <- c3 * (1 - c3)
      p <- numeric(length(y))
      p[i1] <- c1[i1]
      p[i2] <- c2[i2] - c1[i2]
      p[i3] <- c3[i3] - c2[i3]
      p[i4] <- 1 - c3[i4]
      p <- pmax(p, 1e-15)
      d_eta <- numeric(length(y))
      d_eta[i1] <- d1[i1] / p[i1]
      d_eta[i2] <- (d2[i2] - d1[i2]) / p[i2]
      d_eta[i3] <- (d3[i3] - d2[i3]) / p[i3]
      d_eta[i4] <- -d3[i4] / p[i4]
      gt1 <- -sum(d1[i1] / p[i1]) + sum(d1[i2] / p[i2])
      gt2 <- -sum(d2[i2] / p[i2]) + sum(d2[i3] / p[i3])
      gt3 <- -sum(d3[i3] / p[i3]) + sum(d3[i4] / p[i4])
      c(sum(d_eta * x1), sum(d_eta * x2), gt1 + gt2 + gt3, e4 * (gt2 + gt3), e5 * gt3)
    }
    opt <- stats::optim(c(0, 0, -1, 0, 0), nll, gr = gr, method = "BFGS", hessian = TRUE)
    vcov_mat <- tryCatch(solve(opt$hessian), error = function(e) NULL)
    se <- if (!is.null(vcov_mat) && all(diag(vcov_mat)[1:2] > 0)) sqrt(diag(vcov_mat)[1:2]) else c(NA_real_, NA_real_)
    data.frame(
      term = c("beta_1", "beta_2"),
      estimate = opt$par[1:2],
      std_error = se,
      converged = identical(opt$convergence, 0L),
      stringsAsFactors = FALSE
    )
  }
  truth <- function(condition) {
    c(beta_1 = 0.60, beta_2 = -0.30)
  }

  list(
    conditions = conditions,
    generate = generate,
    analyze = analyze,
    truth = truth,
    reps = 100L,
    packages = character(),
    model_label = "proportional-odds ordinal logistic regression",
    study_name = "Ordinal Logistic Regression Simulation",
    research_question = "How do skewed category thresholds affect slope recovery, standard errors, and confidence interval coverage in ordinal logistic regression?",
    design_rationale = "Symmetric versus floor-skewed four-category thresholds are crossed with moderate and larger sample sizes.",
    metric_rationale = "Bias, RMSE, coverage, power, and convergence capture both finite-sample bias and sparse-category risk.",
    interpretation_plan = "Compare finite-sample bias and SE calibration under symmetric versus skewed thresholds.",
    builder = list(
      conditions_code = paste(deparse(conditions), collapse = "\n"),
      generate_code = paste(deparse(generate), collapse = "\n"),
      analyze_code = paste(deparse(analyze), collapse = "\n"),
      truth_code = paste(deparse(truth), collapse = "\n"),
      packages = ""
    )
  )
}
