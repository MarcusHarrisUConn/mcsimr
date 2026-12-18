#' Functional Form & Link Function Comparison Visuals and Simulation Preset
#'
#' Visualizes and compares how predictor(s) \eqn{X} and outcome \eqn{Y} relate
#' across linear-in-parameters models (identity-link OLS, quadratic polynomial
#' OLS), generalized linear link-function models (logistic / linear in the
#' logit, probit, complementary log-log, and log-link exponential GLM),
#' log-transformed OLS, and truly nonlinear-in-parameters exponential saturation
#' models.
#'
#' `plot_functional_forms()` draws a two-panel diagnostic figure comparing the
#' true data-generating conditional mean curve \eqn{E[Y \mid X]} and its exact
#' marginal effect curve \eqn{dE[Y \mid X] / dX} against population projections
#' of competing functional forms on the same predictor distribution.
#'
#' @param dgm True data-generating functional form / link relationship:
#'   `"logit"` (Bernoulli linear-in-the-logit), `"probit"` (Bernoulli probit
#'   link), `"exponential"` (positive log-link exponential GLM,
#'   \eqn{\log E[Y \mid X] = \beta_0 + \beta_1 X}), `"nonlinear_exp"` (truly
#'   nonlinear-in-parameters asymptotic saturation,
#'   \eqn{E[Y \mid X] = \beta_0 + \alpha(1 - \exp(-\gamma X))}),
#'   `"quadratic"` (linear-in-parameters curvilinear
#'   \eqn{\beta_0 + \beta_1 X + \beta_2 X^2}), or `"linear"` (Gaussian identity
#'   link).
#' @param beta0 Intercept / baseline parameter (default `0.0`).
#' @param beta1 Focal slope or rate parameter (default `1.2` for logit/probit,
#'   or user-supplied numeric value; for `"nonlinear_exp"`, controls rate
#'   \eqn{\gamma > 0}).
#' @param beta2 Curvature / asymptote parameter: quadratic coefficient
#'   \eqn{\beta_2} for `"quadratic"` (default `0.40`), or upper asymptote
#'   \eqn{\alpha} for `"nonlinear_exp"` (default `3.0`).
#' @param methods Character vector of competing fitted functional forms to
#'   overlay: any subset of `"Linear_OLS"`, `"Quadratic_OLS"`,
#'   `"Logistic_Logit"`, `"Probit_Link"`, `"Cloglog_Link"`,
#'   `"LogLink_Exp_GLM"`, `"LogTransformed_OLS"`, and `"Nonlinear_Exp_NLS"`.
#'   When `NULL`, selects the most informative competing models for `dgm`.
#' @param path Optional PNG file path to write instead of drawing on the
#'   current graphics device.
#' @param width,height PNG dimensions in pixels when `path` is provided.
#'
#' @return A list (invisibly) containing `dgm`, `true_ame`, `x`, `mu_true`,
#'   `dmu_true`, and `path`.
#'
#' @seealso [custom_model_presets()], [plot_irt_curves()], [plot_model_diagram()]
#'
#' @examples
#' plot_functional_forms(dgm = "logit", beta0 = -0.3, beta1 = 1.4)
#' plot_functional_forms(dgm = "exponential", beta0 = 0.5, beta1 = 0.6)
#' plot_functional_forms(dgm = "nonlinear_exp", beta0 = 0.2, beta1 = 0.9, beta2 = 3.0)
#' @export
plot_functional_forms <- function(dgm = c("logit", "probit", "exponential", "nonlinear_exp", "quadratic", "linear"),
                                  beta0 = 0.0,
                                  beta1 = 1.2,
                                  beta2 = 0.5,
                                  methods = NULL,
                                  path = NULL,
                                  width = 980,
                                  height = 520) {
  dgm <- match.arg(dgm)
  b0 <- as.numeric(beta0)[1L]
  b1 <- as.numeric(beta1)[1L]
  b2 <- as.numeric(beta2)[1L]
  if (!is.finite(b0)) b0 <- 0
  if (!is.finite(b1)) b1 <- 1.2
  if (!is.finite(b2)) b2 <- 0.5

  if (is.null(methods) || !length(methods)) {
    methods <- functional_form_default_methods(dgm)
  }

  spec_info <- functional_form_truth_curves(dgm = dgm, beta0 = b0, beta1 = b1, beta2 = b2)
  xg <- spec_info$x
  wg <- spec_info$w
  mu_t <- spec_info$mu
  dmu_t <- spec_info$dmu
  true_ame <- spec_info$true_ame

  # Compute population best-fit projections of each selected competing model on (xg, wg, mu_t)
  fit_curves <- list()
  fit_derivs <- list()

  w_lm <- function(Xmat, yvec) {
    XtW <- t(Xmat * wg)
    tryCatch(as.numeric(solve(XtW %*% Xmat, XtW %*% yvec)), error = function(e) rep(NA_real_, ncol(Xmat)))
  }

  if ("Linear_OLS" %in% methods) {
    cf <- w_lm(cbind(1, xg), mu_t)
    if (all(is.finite(cf))) {
      fit_curves[["Linear_OLS"]] <- cf[1L] + cf[2L] * xg
      fit_derivs[["Linear_OLS"]] <- rep(cf[2L], length(xg))
    }
  }
  if ("Quadratic_OLS" %in% methods) {
    cf <- w_lm(cbind(1, xg, xg^2), mu_t)
    if (all(is.finite(cf))) {
      fit_curves[["Quadratic_OLS"]] <- cf[1L] + cf[2L] * xg + cf[3L] * xg^2
      fit_derivs[["Quadratic_OLS"]] <- cf[2L] + 2 * cf[3L] * xg
    }
  }
  if (dgm %in% c("logit", "probit")) {
    # Weighted Bernoulli KL projections for binary links
    fit_bin_link <- function(link_nm) {
      inv_link <- switch(
        link_nm,
        logit = stats::plogis,
        probit = stats::pnorm,
        cloglog = function(eta) 1 - exp(-exp(pmin(eta, 10)))
      )
      deriv_link <- switch(
        link_nm,
        logit = function(eta) { p <- stats::plogis(eta); p * (1 - p) },
        probit = stats::dnorm,
        cloglog = function(eta) { ec <- exp(pmin(eta, 10)); ec * exp(-ec) }
      )
      obj <- function(par) {
        p <- pmin(pmax(inv_link(par[1L] + par[2L] * xg), 1e-10), 1 - 1e-10)
        -sum(wg * (mu_t * log(p) + (1 - mu_t) * log(1 - p)))
      }
      opt <- tryCatch(stats::optim(c(b0, b1), obj, method = "BFGS"), error = function(e) NULL)
      if (is.null(opt) || any(!is.finite(opt$par))) return(NULL)
      eta <- opt$par[1L] + opt$par[2L] * xg
      list(mu = inv_link(eta), dmu = opt$par[2L] * deriv_link(eta))
    }
    for (m_info in list(
      list(id = "Logistic_Logit", lnk = "logit"),
      list(id = "Probit_Link", lnk = "probit"),
      list(id = "Cloglog_Link", lnk = "cloglog")
    )) {
      if (m_info$id %in% methods) {
        res <- fit_bin_link(m_info$lnk)
        if (!is.null(res)) {
          fit_curves[[m_info$id]] <- res$mu
          fit_derivs[[m_info$id]] <- res$dmu
        }
      }
    }
  } else {
    # Positive / continuous models
    if ("LogLink_Exp_GLM" %in% methods && all(mu_t > 0.02)) {
      obj_exp <- function(par) {
        mu_p <- exp(pmin(pmax(par[1L] + par[2L] * xg, -8), 8))
        sum(wg * (mu_t - mu_p)^2)
      }
      cf0 <- w_lm(cbind(1, xg), log(pmax(mu_t, 1e-3)))
      if (any(!is.finite(cf0))) cf0 <- c(0, 0.3)
      opt <- tryCatch(stats::optim(cf0, obj_exp, method = "BFGS"), error = function(e) NULL)
      if (!is.null(opt) && all(is.finite(opt$par))) {
        mu_p <- exp(pmin(pmax(opt$par[1L] + opt$par[2L] * xg, -8), 8))
        fit_curves[["LogLink_Exp_GLM"]] <- mu_p
        fit_derivs[["LogLink_Exp_GLM"]] <- opt$par[2L] * mu_p
      }
    }
    if ("LogTransformed_OLS" %in% methods && all(mu_t > 0.02)) {
      # Illustrates naive exp(E[log(Y)|X]) attenuation under Gamma/lognormal variance
      cf <- w_lm(cbind(1, xg), log(pmax(mu_t, 1e-3)) - if (identical(dgm, "exponential")) 0.14 else 0)
      if (all(is.finite(cf))) {
        mu_p <- exp(pmin(pmax(cf[1L] + cf[2L] * xg, -8), 8))
        fit_curves[["LogTransformed_OLS"]] <- mu_p
        fit_derivs[["LogTransformed_OLS"]] <- cf[2L] * mu_p
      }
    }
    if ("Nonlinear_Exp_NLS" %in% methods) {
      if (identical(dgm, "nonlinear_exp")) {
        gamma_u <- max(0.10, abs(b1))
        alpha_u <- max(0.30, abs(b2))
        fit_curves[["Nonlinear_Exp_NLS"]] <- b0 + alpha_u * (1 - exp(-gamma_u * xg))
        fit_derivs[["Nonlinear_Exp_NLS"]] <- alpha_u * gamma_u * exp(-gamma_u * xg)
      } else {
        obj_nl <- function(par) {
          mu_p <- par[1L] + par[2L] * exp(pmin(pmax(par[3L] * xg, -6), 6))
          sum(wg * (mu_t - mu_p)^2)
        }
        opt <- tryCatch(stats::optim(c(0, 1, 0.4), obj_nl, method = "BFGS"), error = function(e) NULL)
        if (!is.null(opt) && all(is.finite(opt$par))) {
          ez <- exp(pmin(pmax(opt$par[3L] * xg, -6), 6))
          fit_curves[["Nonlinear_Exp_NLS"]] <- opt$par[1L] + opt$par[2L] * ez
          fit_derivs[["Nonlinear_Exp_NLS"]] <- opt$par[2L] * opt$par[3L] * ez
        }
      }
    }
  }

  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height, res = 110)
    on.exit(grDevices::dev.off(), add = TRUE)
  } else {
    old_par <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old_par), add = TRUE)
  }

  pal_map <- c(
    Linear_OLS = "#1D4E89",
    Quadratic_OLS = "#B7791F",
    Logistic_Logit = "#008080",
    Probit_Link = "#6B46C1",
    Cloglog_Link = "#C05621",
    LogLink_Exp_GLM = "#2F855A",
    LogTransformed_OLS = "#64748B",
    Nonlinear_Exp_NLS = "#0F766E"
  )
  lty_map <- c(
    Linear_OLS = 2L,
    Quadratic_OLS = 4L,
    Logistic_Logit = 2L,
    Probit_Link = 3L,
    Cloglog_Link = 5L,
    LogLink_Exp_GLM = 2L,
    LogTransformed_OLS = 3L,
    Nonlinear_Exp_NLS = 6L
  )
  pretty_map <- c(
    Linear_OLS = "Linear OLS (identity)",
    Quadratic_OLS = "Quadratic OLS (lin. in params)",
    Logistic_Logit = "Logistic (logit link)",
    Probit_Link = "Probit link",
    Cloglog_Link = "Cloglog link",
    LogLink_Exp_GLM = "Exponential GLM (log link)",
    LogTransformed_OLS = "Log-transformed OLS",
    Nonlinear_Exp_NLS = "Nonlinear Exp (NLS)"
  )

  dgm_title <- switch(
    dgm,
    logit = "True: Logistic (Logit Link)",
    probit = "True: Probit Link",
    exponential = "True: Exponential (Log Link)",
    nonlinear_exp = "True: Nonlinear Saturation",
    quadratic = "True: Quadratic (Lin. Params)",
    linear = "True: Linear (Identity Link)"
  )

  graphics::par(mfrow = c(1L, 2L), mar = c(4.1, 4.0, 3.4, 0.8))

  # Panel 1: Conditional Mean E[Y | X]
  all_y <- c(mu_t, unlist(fit_curves, use.names = FALSE))
  yr <- range(all_y[is.finite(all_y)])
  if (dgm %in% c("logit", "probit")) {
    yr <- c(min(-0.15, yr[1L]), max(1.15, yr[2L]))
  } else {
    pad <- max(0.25, 0.12 * diff(yr))
    yr <- c(yr[1L] - pad, yr[2L] + pad)
  }
  graphics::plot(
    range(xg), yr, type = "n",
    xlab = "Predictor X",
    ylab = if (dgm %in% c("logit", "probit")) "P(Y = 1 | X)" else "E[Y | X]",
    main = "Conditional Mean E[Y | X]",
    cex.main = 0.88
  )
  graphics::grid(col = "#D6DBE5", lty = 3)
  if (dgm %in% c("logit", "probit")) {
    graphics::abline(h = c(0, 1), col = "#94A3B8", lty = 3, lwd = 1.2)
  }
  graphics::lines(xg, mu_t, col = "#8A1120", lwd = 3.0)
  for (nm in names(fit_curves)) {
    graphics::lines(xg, fit_curves[[nm]], col = pal_map[[nm]], lty = lty_map[[nm]], lwd = 2.0)
  }
  graphics::mtext(dgm_title, side = 3, line = 0.2, cex = 0.70, col = "#4A5264")
  leg_nms <- c("True DGM", unname(pretty_map[names(fit_curves)]))
  leg_cols <- c("#8A1120", unname(pal_map[names(fit_curves)]))
  leg_ltys <- c(1L, unname(lty_map[names(fit_curves)]))
  leg_lwds <- c(3.0, rep(2.0, length(fit_curves)))
  graphics::legend(
    "topleft", legend = leg_nms, col = leg_cols, lty = leg_ltys, lwd = leg_lwds,
    bty = "n", cex = 0.64
  )

  # Panel 2: Marginal Effect dE[Y | X] / dX
  all_d <- c(dmu_t, unlist(fit_derivs, use.names = FALSE))
  dr <- range(all_d[is.finite(all_d)])
  dpad <- max(0.10, 0.15 * diff(dr))
  dr <- c(dr[1L] - dpad, dr[2L] + dpad)
  graphics::plot(
    range(xg), dr, type = "n",
    xlab = "Predictor X",
    ylab = "dE[Y | X] / dX",
    main = "Marginal Effect Curve",
    cex.main = 0.88
  )
  graphics::grid(col = "#D6DBE5", lty = 3)
  graphics::abline(h = true_ame, col = "#8A1120", lty = 3, lwd = 1.3)
  graphics::lines(xg, dmu_t, col = "#8A1120", lwd = 3.0)
  for (nm in names(fit_derivs)) {
    graphics::lines(xg, fit_derivs[[nm]], col = pal_map[[nm]], lty = lty_map[[nm]], lwd = 2.0)
  }
  graphics::mtext(
    sprintf("Pop. AME = %.3f", true_ame),
    side = 3, line = 0.2, cex = 0.70, col = "#4A5264"
  )

  invisible(list(dgm = dgm, true_ame = true_ame, x = xg, mu_true = mu_t, dmu_true = dmu_t, path = path))
}

functional_form_default_methods <- function(dgm) {
  if (dgm %in% c("logit", "probit")) {
    c("Linear_OLS", "Logistic_Logit", "Probit_Link", "Cloglog_Link")
  } else if (identical(dgm, "exponential")) {
    c("Linear_OLS", "Quadratic_OLS", "LogLink_Exp_GLM", "LogTransformed_OLS", "Nonlinear_Exp_NLS")
  } else {
    c("Linear_OLS", "Quadratic_OLS", "LogLink_Exp_GLM", "Nonlinear_Exp_NLS")
  }
}

functional_form_truth_curves <- function(dgm, beta0 = 0, beta1 = 1.2, beta2 = 0.5) {
  if (identical(dgm, "nonlinear_exp")) {
    xg <- seq(0.05, 4.0, length.out = 121L)
    wg <- rep(1 / length(xg), length(xg))
    gamma_u <- max(0.10, abs(beta1))
    alpha_u <- max(0.30, abs(beta2))
    mu <- beta0 + alpha_u * (1 - exp(-gamma_u * xg))
    dmu <- alpha_u * gamma_u * exp(-gamma_u * xg)
    true_ame <- (alpha_u / 4) * (1 - exp(-4 * gamma_u))
    return(list(x = xg, w = wg, mu = mu, dmu = dmu, true_ame = true_ame))
  }
  xg <- seq(-2.8, 2.8, length.out = 121L)
  wg <- stats::dnorm(xg)
  wg <- wg / sum(wg)
  if (identical(dgm, "logit")) {
    mu <- stats::plogis(beta0 + beta1 * xg)
    dmu <- beta1 * mu * (1 - mu)
    true_ame <- sum(wg * dmu)
  } else if (identical(dgm, "probit")) {
    eta <- beta0 + beta1 * xg
    mu <- stats::pnorm(eta)
    dmu <- beta1 * stats::dnorm(eta)
    true_ame <- beta1 * stats::dnorm(beta0 / sqrt(1 + beta1^2)) / sqrt(1 + beta1^2)
  } else if (identical(dgm, "exponential")) {
    b1_safe <- max(-1.5, min(1.5, beta1))
    mu <- exp(beta0 + b1_safe * xg)
    dmu <- b1_safe * mu
    true_ame <- b1_safe * exp(beta0 + 0.5 * b1_safe^2)
  } else if (identical(dgm, "quadratic")) {
    mu <- beta0 + beta1 * xg + beta2 * xg^2
    dmu <- beta1 + 2 * beta2 * xg
    true_ame <- beta1
  } else {
    mu <- beta0 + beta1 * xg
    dmu <- rep(beta1, length(xg))
    true_ame <- beta1
  }
  list(x = xg, w = wg, mu = mu, dmu = dmu, true_ame = true_ame)
}

# ---- Built-in Functional Forms & Link Functions paired comparison preset ----

custom_preset_functional_forms <- function() {
  conditions <- list(
    n = c(150L, 400L),
    dgm = c("logit", "exponential")
  )

  generate <- function(condition) {
    n <- as.integer(condition$n)
    dgm <- as.character(condition$dgm)
    b0 <- if ("beta0" %in% names(condition)) as.numeric(condition$beta0) else 0.0
    b1 <- if ("beta1" %in% names(condition)) as.numeric(condition$beta1) else if (dgm %in% c("logit", "probit")) 1.3 else 0.6
    b2 <- if ("beta2" %in% names(condition)) as.numeric(condition$beta2) else if (identical(dgm, "nonlinear_exp")) 3.0 else 0.45
    noise_sd <- if ("noise_sd" %in% names(condition)) as.numeric(condition$noise_sd) else 0.50

    if (identical(dgm, "nonlinear_exp")) {
      x <- stats::runif(n, 0, 4)
      g_u <- max(0.10, abs(b1))
      a_u <- max(0.30, abs(b2))
      mu_true <- b0 + a_u * (1 - exp(-g_u * x))
      y <- mu_true + stats::rnorm(n, 0, noise_sd)
      return(data.frame(y = y, x = x, mu_true = mu_true, is_binary = FALSE))
    }

    x <- stats::rnorm(n)
    if (identical(dgm, "logit")) {
      mu_true <- stats::plogis(b0 + b1 * x)
      y <- as.numeric(stats::runif(n) < mu_true)
      return(data.frame(y = y, x = x, mu_true = mu_true, is_binary = TRUE))
    }
    if (identical(dgm, "probit")) {
      mu_true <- stats::pnorm(b0 + b1 * x)
      y <- as.numeric(stats::runif(n) < mu_true)
      return(data.frame(y = y, x = x, mu_true = mu_true, is_binary = TRUE))
    }
    if (identical(dgm, "exponential")) {
      b1_s <- max(-1.5, min(1.5, b1))
      mu_true <- exp(b0 + b1_s * x)
      # Gamma with exact conditional mean mu_true and CV = max(0.15, noise_sd)
      cv <- max(0.15, noise_sd)
      shp <- 1 / (cv^2)
      y <- stats::rgamma(n, shape = shp, rate = shp / mu_true)
      return(data.frame(y = y, x = x, mu_true = mu_true, is_binary = FALSE))
    }
    if (identical(dgm, "quadratic")) {
      mu_true <- b0 + b1 * x + b2 * x^2
      y <- mu_true + stats::rnorm(n, 0, noise_sd)
      return(data.frame(y = y, x = x, mu_true = mu_true, is_binary = FALSE))
    }
    mu_true <- b0 + b1 * x
    y <- mu_true + stats::rnorm(n, 0, noise_sd)
    data.frame(y = y, x = x, mu_true = mu_true, is_binary = FALSE)
  }

  analyze <- list(
    Linear_OLS = function(data, condition) {
      fit <- stats::lm(y ~ x, data = data)
      cf <- stats::coef(fit)
      se <- sqrt(diag(stats::vcov(fit)))
      mu_hat <- as.numeric(stats::fitted(fit))
      oob <- if (isTRUE(data$is_binary[1L])) mean(mu_hat < 0 | mu_hat > 1) else 0
      data.frame(
        term = c("ame", "pred_rmse", "out_of_bounds"),
        estimate = c(unname(cf[["x"]]), sqrt(mean((mu_hat - data$mu_true)^2)), oob),
        std_error = c(unname(se[["x"]]), NA_real_, NA_real_),
        converged = rep(is.finite(cf[["x"]]), 3L),
        stringsAsFactors = FALSE
      )
    },
    Quadratic_OLS = function(data, condition) {
      fit <- stats::lm(y ~ x + I(x^2), data = data)
      cf <- stats::coef(fit)
      V <- stats::vcov(fit)
      xbar <- mean(data$x)
      ame <- unname(cf[[2L]] + 2 * cf[[3L]] * xbar)
      g <- c(0, 1, 2 * xbar)
      se_ame <- sqrt(max(0, as.numeric(t(g) %*% V %*% g)))
      mu_hat <- as.numeric(stats::fitted(fit))
      oob <- if (isTRUE(data$is_binary[1L])) mean(mu_hat < 0 | mu_hat > 1) else 0
      data.frame(
        term = c("ame", "pred_rmse", "out_of_bounds"),
        estimate = c(ame, sqrt(mean((mu_hat - data$mu_true)^2)), oob),
        std_error = c(se_ame, NA_real_, NA_real_),
        converged = rep(all(is.finite(cf)), 3L),
        stringsAsFactors = FALSE
      )
    },
    Logistic_Logit = function(data, condition) {
      if (!isTRUE(data$is_binary[1L])) {
        # Continuous data: fit scaled logistic curve via binomial/quasibinomial on [0,1] range
        rng <- range(data$y)
        span <- max(1e-6, diff(rng))
        ys <- pmin(pmax((data$y - rng[1L]) / span, 0.001), 0.999)
        fit <- suppressWarnings(tryCatch(stats::glm(ys ~ x, data = data, family = stats::quasibinomial("logit")), error = function(e) NULL))
        if (is.null(fit)) return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = NA_real_, std_error = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
        cf <- stats::coef(fit); V <- stats::vcov(fit)
        p <- stats::plogis(cf[1L] + cf[2L] * data$x)
        mu_hat <- rng[1L] + span * p
        ame <- span * mean(cf[2L] * p * (1 - p))
        g0 <- span * mean(cf[2L] * p * (1 - p) * (1 - 2 * p))
        g1 <- span * mean(p * (1 - p) * (1 + cf[2L] * data$x * (1 - 2 * p)))
        se_ame <- sqrt(max(0, as.numeric(t(c(g0, g1)) %*% V %*% c(g0, g1))))
        return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = c(ame, sqrt(mean((mu_hat - data$mu_true)^2)), 0), std_error = c(se_ame, NA_real_, NA_real_), converged = rep(isTRUE(fit$converged), 3L), stringsAsFactors = FALSE))
      }
      fit <- suppressWarnings(tryCatch(stats::glm(y ~ x, data = data, family = stats::binomial("logit")), error = function(e) NULL))
      if (is.null(fit)) return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = NA_real_, std_error = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
      cf <- stats::coef(fit); V <- stats::vcov(fit)
      p <- stats::plogis(cf[1L] + cf[2L] * data$x)
      ame <- mean(cf[2L] * p * (1 - p))
      g0 <- mean(cf[2L] * p * (1 - p) * (1 - 2 * p))
      g1 <- mean(p * (1 - p) * (1 + cf[2L] * data$x * (1 - 2 * p)))
      se_ame <- sqrt(max(0, as.numeric(t(c(g0, g1)) %*% V %*% c(g0, g1))))
      data.frame(
        term = c("ame", "pred_rmse", "out_of_bounds"),
        estimate = c(ame, sqrt(mean((p - data$mu_true)^2)), 0),
        std_error = c(se_ame, NA_real_, NA_real_),
        converged = rep(isTRUE(fit$converged) && all(is.finite(cf)), 3L),
        stringsAsFactors = FALSE
      )
    },
    Probit_Link = function(data, condition) {
      if (!isTRUE(data$is_binary[1L])) {
        rng <- range(data$y); span <- max(1e-6, diff(rng))
        ys <- pmin(pmax((data$y - rng[1L]) / span, 0.001), 0.999)
        fit <- suppressWarnings(tryCatch(stats::glm(ys ~ x, data = data, family = stats::quasibinomial("probit")), error = function(e) NULL))
        if (is.null(fit)) return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = NA_real_, std_error = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
        cf <- stats::coef(fit); V <- stats::vcov(fit)
        eta <- cf[1L] + cf[2L] * data$x
        phi <- stats::dnorm(eta)
        mu_hat <- rng[1L] + span * stats::pnorm(eta)
        ame <- span * mean(cf[2L] * phi)
        g0 <- span * mean(-cf[2L] * eta * phi)
        g1 <- span * mean(phi * (1 - cf[2L] * eta * data$x))
        se_ame <- sqrt(max(0, as.numeric(t(c(g0, g1)) %*% V %*% c(g0, g1))))
        return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = c(ame, sqrt(mean((mu_hat - data$mu_true)^2)), 0), std_error = c(se_ame, NA_real_, NA_real_), converged = rep(isTRUE(fit$converged), 3L), stringsAsFactors = FALSE))
      }
      fit <- suppressWarnings(tryCatch(stats::glm(y ~ x, data = data, family = stats::binomial("probit")), error = function(e) NULL))
      if (is.null(fit)) return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = NA_real_, std_error = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
      cf <- stats::coef(fit); V <- stats::vcov(fit)
      eta <- cf[1L] + cf[2L] * data$x
      phi <- stats::dnorm(eta); p <- stats::pnorm(eta)
      ame <- mean(cf[2L] * phi)
      g0 <- mean(-cf[2L] * eta * phi)
      g1 <- mean(phi * (1 - cf[2L] * eta * data$x))
      se_ame <- sqrt(max(0, as.numeric(t(c(g0, g1)) %*% V %*% c(g0, g1))))
      data.frame(
        term = c("ame", "pred_rmse", "out_of_bounds"),
        estimate = c(ame, sqrt(mean((p - data$mu_true)^2)), 0),
        std_error = c(se_ame, NA_real_, NA_real_),
        converged = rep(isTRUE(fit$converged) && all(is.finite(cf)), 3L),
        stringsAsFactors = FALSE
      )
    },
    Cloglog_Link = function(data, condition) {
      if (!isTRUE(data$is_binary[1L])) {
        rng <- range(data$y); span <- max(1e-6, diff(rng))
        ys <- pmin(pmax((data$y - rng[1L]) / span, 0.001), 0.999)
        fit <- suppressWarnings(tryCatch(stats::glm(ys ~ x, data = data, family = stats::quasibinomial("cloglog")), error = function(e) NULL))
        if (is.null(fit)) return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = NA_real_, std_error = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
        cf <- stats::coef(fit); V <- stats::vcov(fit)
        eta <- pmin(cf[1L] + cf[2L] * data$x, 8)
        ec <- exp(eta); p <- 1 - exp(-ec); d1 <- ec * exp(-ec)
        mu_hat <- rng[1L] + span * p
        ame <- span * mean(cf[2L] * d1)
        g0 <- span * mean(cf[2L] * d1 * (1 - ec))
        g1 <- span * mean(d1 * (1 + cf[2L] * data$x * (1 - ec)))
        se_ame <- sqrt(max(0, as.numeric(t(c(g0, g1)) %*% V %*% c(g0, g1))))
        return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = c(ame, sqrt(mean((mu_hat - data$mu_true)^2)), 0), std_error = c(se_ame, NA_real_, NA_real_), converged = rep(isTRUE(fit$converged), 3L), stringsAsFactors = FALSE))
      }
      fit <- suppressWarnings(tryCatch(stats::glm(y ~ x, data = data, family = stats::binomial("cloglog")), error = function(e) NULL))
      if (is.null(fit)) return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = NA_real_, std_error = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
      cf <- stats::coef(fit); V <- stats::vcov(fit)
      eta <- pmin(cf[1L] + cf[2L] * data$x, 8)
      ec <- exp(eta); p <- 1 - exp(-ec); d1 <- ec * exp(-ec)
      ame <- mean(cf[2L] * d1)
      g0 <- mean(cf[2L] * d1 * (1 - ec))
      g1 <- mean(d1 * (1 + cf[2L] * data$x * (1 - ec)))
      se_ame <- sqrt(max(0, as.numeric(t(c(g0, g1)) %*% V %*% c(g0, g1))))
      data.frame(
        term = c("ame", "pred_rmse", "out_of_bounds"),
        estimate = c(ame, sqrt(mean((p - data$mu_true)^2)), 0),
        std_error = c(se_ame, NA_real_, NA_real_),
        converged = rep(isTRUE(fit$converged) && all(is.finite(cf)), 3L),
        stringsAsFactors = FALSE
      )
    },
    LogLink_Exp_GLM = function(data, condition) {
      shift <- if (min(data$y) <= 0) abs(min(data$y)) + 0.1 else 0
      y_pos <- data$y + shift
      fit <- suppressWarnings(tryCatch(
        stats::glm(y_pos ~ x, data = data, family = if (shift == 0 && !isTRUE(data$is_binary[1L])) stats::Gamma(link = "log") else stats::quasi(link = "log", variance = "constant")),
        error = function(e) NULL
      ))
      if (is.null(fit) || any(!is.finite(stats::coef(fit)))) {
        return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = NA_real_, std_error = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
      }
      cf <- stats::coef(fit); V <- stats::vcov(fit)
      mu_pos <- exp(pmin(pmax(cf[1L] + cf[2L] * data$x, -8), 8))
      mu_hat <- mu_pos - shift
      ame <- mean(cf[2L] * mu_pos)
      g0 <- mean(cf[2L] * mu_pos)
      g1 <- mean(mu_pos * (1 + cf[2L] * data$x))
      se_ame <- sqrt(max(0, as.numeric(t(c(g0, g1)) %*% V %*% c(g0, g1))))
      oob <- if (isTRUE(data$is_binary[1L])) mean(mu_hat < 0 | mu_hat > 1) else 0
      data.frame(
        term = c("ame", "pred_rmse", "out_of_bounds"),
        estimate = c(ame, sqrt(mean((mu_hat - data$mu_true)^2)), oob),
        std_error = c(se_ame, NA_real_, NA_real_),
        converged = rep(isTRUE(fit$converged), 3L),
        stringsAsFactors = FALSE
      )
    },
    LogTransformed_OLS = function(data, condition) {
      shift <- if (min(data$y) <= 0) abs(min(data$y)) + 0.1 else 0
      ly <- log(data$y + shift)
      fit <- stats::lm(ly ~ x, data = data)
      cf <- stats::coef(fit); V <- stats::vcov(fit)
      mu_pos <- exp(pmin(pmax(cf[1L] + cf[2L] * data$x, -8), 8))
      mu_hat <- mu_pos - shift
      ame <- mean(cf[2L] * mu_pos)
      g0 <- mean(cf[2L] * mu_pos)
      g1 <- mean(mu_pos * (1 + cf[2L] * data$x))
      se_ame <- sqrt(max(0, as.numeric(t(c(g0, g1)) %*% V %*% c(g0, g1))))
      oob <- if (isTRUE(data$is_binary[1L])) mean(mu_hat < 0 | mu_hat > 1) else 0
      data.frame(
        term = c("ame", "pred_rmse", "out_of_bounds"),
        estimate = c(ame, sqrt(mean((mu_hat - data$mu_true)^2)), oob),
        std_error = c(se_ame, NA_real_, NA_real_),
        converged = rep(all(is.finite(cf)), 3L),
        stringsAsFactors = FALSE
      )
    },
    Nonlinear_Exp_NLS = function(data, condition) {
      dgm <- as.character(condition$dgm)
      x <- data$x; y <- data$y; n <- length(y)
      if (identical(dgm, "nonlinear_exp")) {
        # Truly nonlinear-in-parameters asymptotic saturation: b0 + alpha * (1 - exp(-exp(lg) * x))
        rss <- function(par) {
          mu <- par[1L] + par[2L] * (1 - exp(-exp(pmin(pmax(par[3L], -4), 3)) * x))
          sum((y - mu)^2)
        }
        init <- c(min(y), max(0.5, diff(range(y))), log(0.7))
        opt <- tryCatch(stats::optim(init, rss, method = "BFGS", hessian = TRUE), error = function(e) NULL)
        if (is.null(opt) || any(!is.finite(opt$par))) {
          return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = NA_real_, std_error = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
        }
        p <- opt$par
        g_hat <- exp(pmin(pmax(p[3L], -4), 3))
        mu_hat <- p[1L] + p[2L] * (1 - exp(-g_hat * x))
        s2 <- sum((y - mu_hat)^2) / max(1L, n - 3L)
        V <- tryCatch(2 * s2 * solve(opt$hessian), error = function(e) NULL)
        ame_fn <- function(pv) {
          gv <- exp(pmin(pmax(pv[3L], -4), 3))
          mean(pv[2L] * gv * exp(-gv * x))
        }
        ame <- ame_fn(p)
        se_ame <- NA_real_
        if (!is.null(V) && all(is.finite(V))) {
          eps <- 1e-5
          gr <- vapply(1:3, function(k) {
            pp <- p; pm <- p; pp[k] <- pp[k] + eps; pm[k] <- pm[k] - eps
            (ame_fn(pp) - ame_fn(pm)) / (2 * eps)
          }, numeric(1L))
          v_ame <- as.numeric(t(gr) %*% V %*% gr)
          if (is.finite(v_ame) && v_ame > 0) se_ame <- sqrt(v_ame)
        }
        return(data.frame(
          term = c("ame", "pred_rmse", "out_of_bounds"),
          estimate = c(ame, sqrt(mean((mu_hat - data$mu_true)^2)), 0),
          std_error = c(se_ame, NA_real_, NA_real_),
          converged = rep(identical(opt$convergence, 0L) && is.finite(ame), 3L),
          stringsAsFactors = FALSE
        ))
      }
      # General nonlinear exponential mean: b0 + alpha * exp(gamma * x)
      rss <- function(par) {
        mu <- par[1L] + par[2L] * exp(pmin(pmax(par[3L] * x, -6), 6))
        sum((y - mu)^2)
      }
      init <- c(0, max(0.2, stats::median(y)), 0.4)
      opt <- tryCatch(stats::optim(init, rss, method = "BFGS", hessian = TRUE), error = function(e) NULL)
      if (is.null(opt) || any(!is.finite(opt$par))) {
        return(data.frame(term = c("ame", "pred_rmse", "out_of_bounds"), estimate = NA_real_, std_error = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
      }
      p <- opt$par
      ez <- exp(pmin(pmax(p[3L] * x, -6), 6))
      mu_hat <- p[1L] + p[2L] * ez
      s2 <- sum((y - mu_hat)^2) / max(1L, n - 3L)
      V <- tryCatch(2 * s2 * solve(opt$hessian), error = function(e) NULL)
      ame_fn <- function(pv) mean(pv[2L] * pv[3L] * exp(pmin(pmax(pv[3L] * x, -6), 6)))
      ame <- ame_fn(p)
      se_ame <- NA_real_
      if (!is.null(V) && all(is.finite(V))) {
        eps <- 1e-5
        gr <- vapply(1:3, function(k) {
          pp <- p; pm <- p; pp[k] <- pp[k] + eps; pm[k] <- pm[k] - eps
          (ame_fn(pp) - ame_fn(pm)) / (2 * eps)
        }, numeric(1L))
        v_ame <- as.numeric(t(gr) %*% V %*% gr)
        if (is.finite(v_ame) && v_ame > 0) se_ame <- sqrt(v_ame)
      }
      oob <- if (isTRUE(data$is_binary[1L])) mean(mu_hat < 0 | mu_hat > 1) else 0
      data.frame(
        term = c("ame", "pred_rmse", "out_of_bounds"),
        estimate = c(ame, sqrt(mean((mu_hat - data$mu_true)^2)), oob),
        std_error = c(se_ame, NA_real_, NA_real_),
        converged = rep(identical(opt$convergence, 0L) && is.finite(ame), 3L),
        stringsAsFactors = FALSE
      )
    }
  )

  truth <- function(condition) {
    dgm <- as.character(condition$dgm)
    b0 <- if ("beta0" %in% names(condition)) as.numeric(condition$beta0) else 0.0
    b1 <- if ("beta1" %in% names(condition)) as.numeric(condition$beta1) else if (dgm %in% c("logit", "probit")) 1.3 else 0.6
    b2 <- if ("beta2" %in% names(condition)) as.numeric(condition$beta2) else if (identical(dgm, "nonlinear_exp")) 3.0 else 0.45
    if (identical(dgm, "nonlinear_exp")) {
      g_u <- max(0.10, abs(b1)); a_u <- max(0.30, abs(b2))
      true_ame <- (a_u / 4) * (1 - exp(-4 * g_u))
    } else if (identical(dgm, "logit")) {
      xg <- seq(-4.5, 4.5, length.out = 101L)
      wg <- stats::dnorm(xg); wg <- wg / sum(wg)
      p <- stats::plogis(b0 + b1 * xg)
      true_ame <- sum(wg * b1 * p * (1 - p))
    } else if (identical(dgm, "probit")) {
      true_ame <- b1 * stats::dnorm(b0 / sqrt(1 + b1^2)) / sqrt(1 + b1^2)
    } else if (identical(dgm, "exponential")) {
      b1_s <- max(-1.5, min(1.5, b1))
      true_ame <- b1_s * exp(b0 + 0.5 * b1_s^2)
    } else {
      true_ame <- b1
    }
    c(ame = true_ame, pred_rmse = 0, out_of_bounds = 0)
  }

  list(
    conditions = conditions,
    generate = generate,
    analyze = analyze,
    truth = truth,
    reps = 40L,
    packages = character(),
    metrics = c("mean_estimate", "bias", "rmse", "empirical_se", "coverage", "convergence_rate", "mean_runtime_sec"),
    model_label = "functional form & link function comparison (linear, logit, probit, log-link exponential, nonlinear-in-parameters)",
    study_name = "Functional Form & Link Function Comparison",
    research_question = "How accurately do linear OLS, linear-in-parameters polynomial, logistic/probit/cloglog link, log-link exponential GLM, log-transformed OLS, and nonlinear-in-parameters exponential models recover the Average Marginal Effect and conditional mean curve?",
    design_rationale = "Pair competing functional forms and link functions on identical simulated datasets across sample sizes and true data-generating relationships to quantify functional-form misspecification bias, curve RMSE, out-of-bounds predictions, and runtime.",
    metric_rationale = "Bias, RMSE, empirical SE, 95% CI coverage, convergence rate, and mean runtime per replication evaluate both Average Marginal Effect recovery and predictive accuracy across link functions.",
    interpretation_plan = "Compare Average Marginal Effect bias, CI coverage, and conditional mean RMSE across linear, link-function, and nonlinear-in-parameters specifications.",
    builder = list(
      conditions_code = paste(deparse(conditions), collapse = "\n"),
      generate_code = paste(deparse(generate), collapse = "\n"),
      analyze_code = paste(deparse(analyze), collapse = "\n"),
      truth_code = paste(deparse(truth), collapse = "\n"),
      packages = ""
    ),
    all_analyze = analyze
  )
}
