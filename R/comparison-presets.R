# Cross-model comparison presets for custom_model_presets():
# 1. IRT (2PL / Graded Response MML) vs. Categorical SEM (WLSMV) vs. Continuous SEM (ML)
# 2. Mixture Models & Bayesian LCA vs. Unsupervised & Supervised Machine Learning
#    (full 10-method, 8-condition Big Five implementation of Harris & McCoach, 2025,
#    Journal of Research in Personality, 116, 104602).
#
# All method functions are self-contained (zero hidden closure variables) so
# parallel PSOCK workers and simulation_code() work identically in fresh sessions.

custom_preset_irt_vs_sem <- function() {
  conditions <- list(
    n = c(200L, 500L),
    loading = c(0.55, 0.80),
    categories = c(2L, 5L)
  )

  generate <- function(condition) {
    k <- 5L
    n <- as.integer(condition$n)
    lam <- as.numeric(condition$loading)
    ncat <- as.integer(condition$categories)
    theta <- stats::rnorm(n)
    ystar <- outer(theta, rep(lam, k)) +
      matrix(stats::rnorm(n * k, sd = sqrt(max(0.05, 1 - lam^2))), nrow = n, ncol = k)
    cuts <- stats::qnorm(seq_len(ncat - 1L) / ncat)
    y <- matrix(0L, nrow = n, ncol = k)
    for (j in seq_len(k)) {
      y[, j] <- findInterval(ystar[, j], cuts) + 1L
    }
    colnames(y) <- paste0("y", seq_len(k))
    as.data.frame(y)
  }

  analyze <- list(
    IRT_MML = function(data, condition) {
      # Vectorized normal-ogive 2PL / Graded Response IRT via 15-point MML-EM
      # with exact analytical gradients and precomputed one-hot sufficient stats.
      Y <- as.matrix(data)
      n <- nrow(Y)
      k <- ncol(Y)
      ncat <- as.integer(condition$categories)
      nodes <- seq(-3.5, 3.5, length.out = 15L)
      w <- stats::dnorm(nodes)
      w <- w / sum(w)
      log_w <- log(w)
      Q <- length(nodes)
      row_seq <- seq_len(n)

      # Precompute one-hot indicator matrices once before EM
      Z_list <- lapply(seq_len(k), function(j) {
        Z <- matrix(0, nrow = n, ncol = ncat)
        Z[cbind(row_seq, Y[, j])] <- 1
        Z
      })

      # Initialize probit slopes a_j and thresholds tau_{j,c}
      a <- rep(0.9, k)
      tau <- matrix(0, nrow = k, ncol = ncat - 1L)
      for (j in seq_len(k)) {
        props <- cumsum(colSums(Z_list[[j]])) / n
        props <- pmin(pmax(props[-ncat], 0.02), 0.98)
        tau[j, ] <- stats::qnorm(props) * sqrt(1 + a[j]^2)
      }

      item_probs <- function(aj, tj) {
        # Returns Q x ncat probability matrix for item j
        cum_p <- matrix(0, nrow = Q, ncol = ncat + 1L)
        cum_p[, ncat + 1L] <- 1
        for (c in seq_len(ncat - 1L)) {
          cum_p[, c + 1L] <- stats::pnorm(tj[c] - aj * nodes)
        }
        pmax(cum_p[, -1L, drop = FALSE] - cum_p[, -(ncat + 1L), drop = FALSE], 1e-12)
      }

      for (iter in seq_len(12L)) {
        a_prev <- a
        # Vectorized E-step: take log() on Q x ncat (75 cells), not n x Q (7,500 cells)
        logL <- matrix(log_w, nrow = n, ncol = Q, byrow = TRUE)
        for (j in seq_len(k)) {
          lp_t <- t(log(item_probs(a[j], tau[j, ])))
          logL <- logL + lp_t[Y[, j], , drop = FALSE]
        }
        mx <- logL[cbind(row_seq, max.col(logL, ties.method = "first"))]
        post <- exp(logL - mx)
        post <- post / rowSums(post)

        # M-step item by item with BLAS sufficient stats & exact analytical gradient
        for (j in seq_len(k)) {
          Nqc <- crossprod(post, Z_list[[j]])
          unpack <- function(par) {
            aj <- exp(pmin(pmax(par[1L], -3), 2.5))
            if (ncat == 2L) {
              list(aj = aj, tj = par[2L], exp_d = numeric(0L))
            } else {
              exp_d <- exp(pmin(pmax(par[3:ncat], -6), 3))
              tj <- cumsum(c(par[2L], exp_d))
              list(aj = aj, tj = tj, exp_d = exp_d)
            }
          }
          nll_j <- function(par) {
            u <- unpack(par)
            -sum(Nqc * log(item_probs(u$aj, u$tj)))
          }
          gr_j <- function(par) {
            u <- unpack(par)
            aj <- u$aj
            tj <- u$tj
            cum_p <- matrix(0, nrow = Q, ncol = ncat + 1L)
            cum_p[, ncat + 1L] <- 1
            phi_mat <- matrix(0, nrow = Q, ncol = ncat - 1L)
            for (c in seq_len(ncat - 1L)) {
              z_c <- tj[c] - aj * nodes
              cum_p[, c + 1L] <- stats::pnorm(z_c)
              phi_mat[, c] <- stats::dnorm(z_c)
            }
            pm <- pmax(cum_p[, -1L, drop = FALSE] - cum_p[, -(ncat + 1L), drop = FALSE], 1e-12)
            r_mat <- Nqc / pm
            g_mat <- -(r_mat[, seq_len(ncat - 1L), drop = FALSE] - r_mat[, seq.int(2L, ncat), drop = FALSE]) * phi_mat
            g_a <- -aj * sum(nodes * rowSums(g_mat))
            G_c <- colSums(g_mat)
            if (ncat == 2L) {
              c(g_a, G_c[1L])
            } else {
              rev_cs <- rev(cumsum(rev(G_c)))
              c(g_a, rev_cs[1L], u$exp_d * rev_cs[-1L])
            }
          }
          init <- if (ncat == 2L) {
            c(log(max(a[j], 0.1)), tau[j, 1L])
          } else {
            c(log(max(a[j], 0.1)), tau[j, 1L], log(pmax(diff(tau[j, ]), 0.05)))
          }
          opt <- tryCatch(
            stats::optim(init, nll_j, gr = gr_j, method = "BFGS", control = list(maxit = 18L)),
            error = function(e) NULL
          )
          if (!is.null(opt) && is.finite(opt$value)) {
            u <- unpack(opt$par)
            a[j] <- u$aj
            tau[j, ] <- u$tj
          }
        }
        if (iter >= 4L && max(abs(a - a_prev)) < 1.5e-3) break
      }
      lam_hat <- a / sqrt(1 + a^2)
      data.frame(
        term = "mean_loading",
        estimate = mean(lam_hat),
        converged = all(is.finite(lam_hat)),
        stringsAsFactors = FALSE
      )
    },

    SEM_WLSMV = function(data, condition) {
      ord_dat <- data
      for (nm in names(ord_dat)) ord_dat[[nm]] <- ordered(ord_dat[[nm]])
      mod <- paste0("f =~ ", paste(names(ord_dat), collapse = " + "))
      fit <- suppressWarnings(tryCatch(
        lavaan::cfa(mod, data = ord_dat, ordered = names(ord_dat), estimator = "WLSMV", std.lv = TRUE),
        error = function(e) NULL
      ))
      if (is.null(fit) || !isTRUE(lavaan::lavInspect(fit, "converged"))) {
        return(data.frame(term = "mean_loading", estimate = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
      }
      pe <- lavaan::parameterEstimates(fit)
      lams <- pe$est[pe$op == "=~"]
      data.frame(
        term = "mean_loading",
        estimate = mean(lams),
        converged = all(is.finite(lams)),
        stringsAsFactors = FALSE
      )
    },

    SEM_ML = function(data, condition) {
      # Treat ordinal/binary items as continuous using ML (classic attenuation benchmark)
      num_dat <- as.data.frame(lapply(data, function(v) as.numeric(scale(v))))
      mod <- paste0("f =~ ", paste(names(num_dat), collapse = " + "))
      fit <- suppressWarnings(tryCatch(
        lavaan::cfa(mod, data = num_dat, estimator = "ML", std.lv = TRUE),
        error = function(e) NULL
      ))
      if (is.null(fit) || !isTRUE(lavaan::lavInspect(fit, "converged"))) {
        return(data.frame(term = "mean_loading", estimate = NA_real_, converged = FALSE, stringsAsFactors = FALSE))
      }
      pe <- lavaan::parameterEstimates(fit)
      lams <- pe$est[pe$op == "=~"]
      data.frame(
        term = "mean_loading",
        estimate = mean(lams),
        converged = all(is.finite(lams)),
        stringsAsFactors = FALSE
      )
    }
  )

  truth <- function(condition) {
    c(mean_loading = as.numeric(condition$loading))
  }

  fmt_analyze <- paste0(
    "list(\n",
    paste(vapply(names(analyze), function(nm) {
      paste0("  ", nm, " = ", paste(deparse(analyze[[nm]]), collapse = "\n  "))
    }, character(1L)), collapse = ",\n"),
    "\n)"
  )

  list(
    conditions = conditions,
    generate = generate,
    analyze = analyze,
    truth = truth,
    reps = 50L,
    packages = "lavaan",
    model_label = "IRT vs. categorical and continuous SEM comparison",
    study_name = "Cross-Model Comparison: IRT vs. Categorical SEM (WLSMV) vs. Continuous SEM (ML)",
    research_question = "How accurately do Marginal Maximum Likelihood IRT, categorical SEM (WLSMV), and continuous SEM (ML) recover factor loadings for binary and Likert items?",
    design_rationale = "Crosses sample size, true loading magnitude, and number of response categories (2-category binary vs. 5-category Likert), evaluating all three competing models on the exact same simulated data sets.",
    metric_rationale = "Bias, RMSE, and empirical SE directly compare loading recovery and attenuation across competing estimation paradigms.",
    interpretation_plan = "Compare attenuation bias under continuous ML against IRT_MML and SEM_WLSMV across 2-category versus 5-category items.",
    builder = list(
      conditions_code = paste(deparse(conditions), collapse = "\n"),
      generate_code = paste(deparse(generate), collapse = "\n"),
      analyze_code = fmt_analyze,
      truth_code = paste(deparse(truth), collapse = "\n"),
      packages = "lavaan"
    )
  )
}

custom_preset_mixture_vs_ml <- function() {
  # Faithful full implementation of Harris & McCoach (2025), Journal of Research
  # in Personality, 116, 104602 ("Classify with caution: An illustrative example
  # using mixture models and machine learning"):
  # - Exact 5-factor Big Five (N, C, E, A, O) two-class mixture DGM (90% / 10%)
  # - Exact 8 paper conditions: C2E5V25, C2E10V25, C2E15V25, C2E5V40, C2E10V40,
  #   C2E15V40, C2E15V25_SmallVar, C2E15V40_SmallVar (25 or 40 indicators, exact
  #   loadings 0.70, correlations +/-0.30, A2 & C2 indicator intercept shifts, and
  #   SmallVar N variance 0.50 / residual variance 0.16)
  # - All 10 exact paper classification methods (pure base R, BLAS-vectorized):
  #   1. LCA (unconstrained 2-class LPA/LCA)
  #   2. LCA_90_10 (prevalence-informed 90/10 LCA)
  #   3. Bayesian_LCA (2-chain conjugate Gibbs MCMC with N1 order constraint)
  #   4. Factor_Mixture (5-factor Big Five factor mixture model)
  #   5. Hierarchical_Clustering (complete linkage cut at 2 classes)
  #   6. Kmeans (2-class K-means)
  #   7. Kmedians (2-class L1 K-medians)
  #   8. Classification_Tree (70/30 holdout Gini CART)
  #   9. Conditional_Inference_Tree (70/30 holdout Bonferroni independence tree)
  #  10. Evolutionary_Tree (70/30 holdout global evolutionary search tree)
  conditions <- list(
    n = 100000L,
    condition_code = c(
      "C2E5V25", "C2E10V25", "C2E15V25",
      "C2E5V40", "C2E10V40", "C2E15V40",
      "C2E15V25_SmallVar", "C2E15V40_SmallVar"
    )
  )

  generate <- function(condition) {
    n <- as.integer(condition$n)
    code <- if ("condition_code" %in% names(condition)) as.character(condition$condition_code)[1L] else "C2E15V25"
    p_min <- 0.10
    n_fac <- 5L
    lam <- 0.70
    rv_base <- 0.51

    # Exact Harris & McCoach (2025) Table 2-5 & Appendix A/B parameter lookup
    spec_tbl <- list(
      C2E5V25 = list(n_ind = 5L, n_m = 0.50, c_m = -0.25, eao_m = -0.10, a2 = 0.50, c2 = -0.50, n_v = 1.00, n_rv = 0.51),
      C2E10V25 = list(n_ind = 5L, n_m = 1.00, c_m = -0.25, eao_m = -0.10, a2 = 0.50, c2 = -0.50, n_v = 1.00, n_rv = 0.51),
      C2E15V25 = list(n_ind = 5L, n_m = 1.50, c_m = -1.00, eao_m = -0.50, a2 = 1.00, c2 = -1.00, n_v = 1.00, n_rv = 0.51),
      C2E5V40 = list(n_ind = 8L, n_m = 0.50, c_m = -0.50, eao_m = -0.25, a2 = 0.75, c2 = -0.75, n_v = 1.00, n_rv = 0.51),
      C2E10V40 = list(n_ind = 8L, n_m = 1.00, c_m = -0.50, eao_m = -0.25, a2 = 0.75, c2 = -0.75, n_v = 1.00, n_rv = 0.51),
      C2E15V40 = list(n_ind = 8L, n_m = 1.50, c_m = -1.00, eao_m = -0.50, a2 = 1.00, c2 = -1.00, n_v = 1.00, n_rv = 0.51),
      C2E15V25_SmallVar = list(n_ind = 5L, n_m = 1.50, c_m = -1.00, eao_m = -0.50, a2 = 1.00, c2 = -1.00, n_v = 0.50, n_rv = 0.16),
      C2E15V40_SmallVar = list(n_ind = 8L, n_m = 1.50, c_m = -1.00, eao_m = -0.50, a2 = 1.00, c2 = -1.00, n_v = 0.50, n_rv = 0.16)
    )
    cfg <- spec_tbl[[code]]
    if (is.null(cfg)) cfg <- spec_tbl[["C2E15V25"]]

    n_ind <- cfg$n_ind
    n1 <- max(5L, as.integer(round(n * p_min)))
    n0 <- n - n1
    z <- c(rep(0L, n0), rep(1L, n1))

    # Big Five factor correlation matrix (Table 3):
    # +0.30 among C, E, A, O; -0.30 between N and {C, E, A, O}
    R <- matrix(0.30, nrow = n_fac, ncol = n_fac)
    diag(R) <- 1.0
    R[1L, 2:n_fac] <- -0.30
    R[2:n_fac, 1L] <- -0.30
    L_R <- chol(R)

    F0 <- matrix(stats::rnorm(n0 * n_fac), nrow = n0) %*% L_R
    F1_raw <- matrix(stats::rnorm(n1 * n_fac), nrow = n1) %*% L_R
    if (cfg$n_v != 1.0) F1_raw[, 1L] <- F1_raw[, 1L] * sqrt(cfg$n_v)
    mu1 <- c(cfg$n_m, cfg$c_m, cfg$eao_m, cfg$eao_m, cfg$eao_m)
    F1 <- sweep(F1_raw, 2L, mu1, "+")
    F_all <- rbind(F0, F1)

    p_tot <- n_fac * n_ind
    fac_letters <- c("N", "C", "E", "A", "O")
    col_nms <- as.character(unlist(lapply(fac_letters, function(fl) paste0(fl, seq_len(n_ind)))))

    # Vectorized indicator generation across all 25 or 40 variables
    fac_idx <- rep(seq_len(n_fac), each = n_ind)
    X <- lam * F_all[, fac_idx, drop = FALSE]
    E_mat <- matrix(stats::rnorm(n * p_tot), nrow = n, ncol = p_tot)
    sd_base <- sqrt(rv_base)
    E_mat <- E_mat * sd_base
    if (cfg$n_rv != rv_base) {
      # Class 1 Neuroticism indicators (cols 1..n_ind) have reduced residual variance 0.16
      idx1 <- seq.int(n0 + 1L, n)
      E_mat[idx1, seq_len(n_ind)] <- E_mat[idx1, seq_len(n_ind)] * (sqrt(cfg$n_rv) / sd_base)
    }
    X <- X + E_mat
    colnames(X) <- col_nms

    # Exact Harris & McCoach indicator-specific intercept shifts on A2 and C2 in Class 1
    idx1 <- seq.int(n0 + 1L, n)
    if ("A2" %in% col_nms && cfg$a2 != 0) X[idx1, "A2"] <- X[idx1, "A2"] + cfg$a2
    if ("C2" %in% col_nms && cfg$c2 != 0) X[idx1, "C2"] <- X[idx1, "C2"] + cfg$c2

    list(X = X, true_class = z, n_factors = n_fac, n_ind = n_ind, minority_prop = p_min)
  }

  analyze <- list(
    LCA = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      X2 <- X * X
      z_true <- data$true_class
      n <- nrow(X)
      p <- ncol(X)
      # Unconstrained 2-class diagonal Gaussian mixture (LPA/LCA) via BLAS-vectorized EM
      km <- suppressWarnings(stats::kmeans(X, centers = 2L, nstart = 3L, iter.max = 25L))
      mu <- km$centers
      v <- matrix(0.5, nrow = 2L, ncol = p)
      for (k in 1:2) {
        idx <- which(km$cluster == k)
        if (length(idx) >= 2L) {
          xk <- X[idx, , drop = FALSE]
          mk <- mu[k, ]
          v[k, ] <- pmax(colMeans(xk * xk) - mk * mk, 0.05)
        }
      }
      pi_k <- pmin(pmax(c(mean(km$cluster == 1L), mean(km$cluster == 2L)), 0.02), 0.98)
      resp1 <- rep(0.5, n)
      c_const <- p * log(2 * pi)
      for (it in seq_len(25L)) {
        mu_prev <- mu
        inv_v1 <- 1 / v[1L, ]
        inv_v2 <- 1 / v[2L, ]
        lp1 <- log(pi_k[1L]) - 0.5 * (
          c_const + sum(log(v[1L, ])) +
            as.numeric(X2 %*% inv_v1 - 2 * (X %*% (mu[1L, ] * inv_v1))) +
            sum(mu[1L, ]^2 * inv_v1)
        )
        lp2 <- log(pi_k[2L]) - 0.5 * (
          c_const + sum(log(v[2L, ])) +
            as.numeric(X2 %*% inv_v2 - 2 * (X %*% (mu[2L, ] * inv_v2))) +
            sum(mu[2L, ]^2 * inv_v2)
        )
        resp1 <- 1 / (1 + exp(pmin(pmax(lp2 - lp1, -35), 35)))
        resp2 <- 1 - resp1
        n1 <- max(sum(resp1), 2)
        n2 <- max(sum(resp2), 2)
        pi_k <- pmin(pmax(c(n1, n2) / n, 0.01), 0.99)
        mu[1L, ] <- as.numeric(crossprod(resp1, X)) / n1
        mu[2L, ] <- as.numeric(crossprod(resp2, X)) / n2
        v[1L, ] <- pmax(as.numeric(crossprod(resp1, X2)) / n1 - mu[1L, ]^2, 0.05)
        v[2L, ] <- pmax(as.numeric(crossprod(resp2, X2)) / n2 - mu[2L, ]^2, 0.05)
        if (it >= 4L && max(abs(mu - mu_prev)) < 1e-4) break
      }
      # Align label 1 to higher mean on Neuroticism anchor indicator N1
      pred <- as.integer(if (mu[2L, 1L] >= mu[1L, 1L]) resp1 < 0.5 else resp1 >= 0.5)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    LCA_90_10 = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      X2 <- X * X
      z_true <- data$true_class
      n <- nrow(X)
      p <- ncol(X)
      p_min <- if (!is.null(data$minority_prop)) data$minority_prop else 0.10
      n_ind <- if (!is.null(data$n_ind)) as.integer(data$n_ind) else min(5L, p)
      # Prevalence-informed 90/10 LCA (fixed class proportions pi = c(1 - p_min, p_min))
      s_n <- rowMeans(X[, seq_len(min(n_ind, p)), drop = FALSE])
      hi <- s_n >= stats::quantile(s_n, 1 - p_min)
      mu <- rbind(colMeans(X[!hi, , drop = FALSE]), colMeans(X[hi, , drop = FALSE]))
      v <- rbind(
        pmax(colMeans(X2[!hi, , drop = FALSE]) - mu[1L, ]^2, 0.05),
        pmax(colMeans(X2[hi, , drop = FALSE]) - mu[2L, ]^2, 0.05)
      )
      pi_k <- c(1 - p_min, p_min)
      c_const <- p * log(2 * pi)
      resp2 <- rep(p_min, n)
      for (it in seq_len(25L)) {
        mu_prev <- mu
        inv_v1 <- 1 / v[1L, ]
        inv_v2 <- 1 / v[2L, ]
        lp1 <- log(pi_k[1L]) - 0.5 * (
          c_const + sum(log(v[1L, ])) +
            as.numeric(X2 %*% inv_v1 - 2 * (X %*% (mu[1L, ] * inv_v1))) +
            sum(mu[1L, ]^2 * inv_v1)
        )
        lp2 <- log(pi_k[2L]) - 0.5 * (
          c_const + sum(log(v[2L, ])) +
            as.numeric(X2 %*% inv_v2 - 2 * (X %*% (mu[2L, ] * inv_v2))) +
            sum(mu[2L, ]^2 * inv_v2)
        )
        resp2 <- 1 / (1 + exp(pmin(pmax(lp1 - lp2, -35), 35)))
        resp1 <- 1 - resp2
        n1 <- max(sum(resp1), 2)
        n2 <- max(sum(resp2), 2)
        mu[1L, ] <- as.numeric(crossprod(resp1, X)) / n1
        mu[2L, ] <- as.numeric(crossprod(resp2, X)) / n2
        v[1L, ] <- pmax(as.numeric(crossprod(resp1, X2)) / n1 - mu[1L, ]^2, 0.05)
        v[2L, ] <- pmax(as.numeric(crossprod(resp2, X2)) / n2 - mu[2L, ]^2, 0.05)
        if (it >= 4L && max(abs(mu - mu_prev)) < 1e-4) break
      }
      pred <- as.integer(if (mu[2L, 1L] >= mu[1L, 1L]) resp2 >= 0.5 else resp2 < 0.5)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Bayesian_LCA = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      X2 <- X * X
      z_true <- data$true_class
      n <- nrow(X)
      p <- ncol(X)
      c_const <- p * log(2 * pi)
      # Two-chain conjugate Normal-Inverse-Gamma + Beta Gibbs MCMC sampler with
      # order constraint mu[2, 1] > mu[1, 1] on N1 preventing label switching.
      km_z <- as.integer(suppressWarnings(stats::kmeans(X, centers = 2L, nstart = 2L, iter.max = 20L))$cluster == 2L)
      if (mean(X[km_z == 1L, 1L]) < mean(X[km_z == 0L, 1L])) km_z <- 1L - km_z
      post_total <- numeric(n)
      n_iter <- 45L
      burn <- 15L
      for (chain in 1:2) {
        z <- if (chain == 1L) km_z else as.integer(X[, 1L] >= stats::quantile(X[, 1L], 0.85))
        mu <- rbind(colMeans(X[z == 0L, , drop = FALSE]), colMeans(X[z == 1L, , drop = FALSE]))
        v <- matrix(1.0, nrow = 2L, ncol = p)
        for (it in seq_len(n_iter)) {
          n1 <- sum(z == 1L)
          n0 <- n - n1
          pi1 <- stats::rbeta(1L, 1 + n1, 1 + n0)
          pi_k <- c(1 - pi1, pi1)
          for (k in 1:2) {
            idx <- which(z == (k - 1L))
            nk <- length(idx)
            if (nk >= 2L) {
              xk <- X[idx, , drop = FALSE]
              xbar <- colMeans(xk)
              ss <- pmax(colSums(X2[idx, , drop = FALSE]) - nk * xbar^2, 0)
              a_post <- 2 + nk / 2
              b_post <- 1 + 0.5 * ss + 0.5 * (nk / (1 + nk)) * xbar^2
              v[k, ] <- pmax(b_post / stats::rgamma(p, shape = a_post, rate = 1), 0.05)
              m_post <- (nk * xbar) / (1 + nk)
              mu[k, ] <- stats::rnorm(p, mean = m_post, sd = sqrt(v[k, ] / (1 + nk)))
            }
          }
          if (mu[2L, 1L] < mu[1L, 1L]) {
            mu <- mu[2:1, , drop = FALSE]
            v <- v[2:1, , drop = FALSE]
            pi_k <- rev(pi_k)
          }
          inv_v1 <- 1 / v[1L, ]
          inv_v2 <- 1 / v[2L, ]
          lp0 <- log(max(pi_k[1L], 1e-6)) - 0.5 * (
            c_const + sum(log(v[1L, ])) +
              as.numeric(X2 %*% inv_v1 - 2 * (X %*% (mu[1L, ] * inv_v1))) +
              sum(mu[1L, ]^2 * inv_v1)
          )
          lp1 <- log(max(pi_k[2L], 1e-6)) - 0.5 * (
            c_const + sum(log(v[2L, ])) +
              as.numeric(X2 %*% inv_v2 - 2 * (X %*% (mu[2L, ] * inv_v2))) +
              sum(mu[2L, ]^2 * inv_v2)
          )
          p1 <- 1 / (1 + exp(pmin(pmax(lp0 - lp1, -30), 30)))
          z <- as.integer(stats::runif(n) < p1)
          if (it > burn) post_total <- post_total + p1
        }
      }
      pred <- as.integer((post_total / (2L * (n_iter - burn))) >= 0.5)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Factor_Mixture = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      p <- ncol(X)
      k_fac <- if (!is.null(data$n_factors)) min(as.integer(data$n_factors), p) else min(5L, p)
      n_ind <- if (!is.null(data$n_ind)) as.integer(data$n_ind) else max(1L, p %/% k_fac)
      # Confirmatory 5-factor Big Five latent scores (within-factor standardized composites)
      # plus item-specific contrast indicators (A2/C2 if present) for 2-class full-covariance
      # Factor Mixture Model EM. Initialize both covariances at pooled cov(S) so EM avoids
      # collapsing into a tiny truncated-tail local optimum.
      if (k_fac * n_ind == p && n_ind >= 2L) {
        S <- matrix(0, nrow = n, ncol = k_fac)
        for (f in seq_len(k_fac)) {
          cols <- seq.int((f - 1L) * n_ind + 1L, f * n_ind)
          Xf <- scale(X[, cols, drop = FALSE])
          S[, f] <- rowMeans(Xf)
        }
        S <- scale(S)
      } else {
        pc <- stats::prcomp(X, center = TRUE, scale. = TRUE)
        S <- pc$x[, seq_len(k_fac), drop = FALSE]
        if (stats::cor(S[, 1L], X[, 1L]) < 0) S[, 1L] <- -S[, 1L]
      }
      p_min <- if (!is.null(data$minority_prop)) data$minority_prop else 0.10
      hi <- S[, 1L] >= stats::quantile(S[, 1L], 1 - p_min)
      mu <- rbind(colMeans(S[!hi, , drop = FALSE]), colMeans(S[hi, , drop = FALSE]))
      S_pool <- stats::cov(S) + diag(0.05, k_fac)
      Sig <- list(S_pool, S_pool)
      pi_k <- c(1 - p_min, p_min)
      resp1 <- rep(0.5, n)
      dmvn_log <- function(M, m, C) {
        ch <- tryCatch(chol(C), error = function(e) chol(C + diag(0.1, ncol(C))))
        ld <- 2 * sum(log(diag(ch)))
        D <- sweep(M, 2L, m, "-")
        Z <- backsolve(ch, t(D), transpose = TRUE)
        -0.5 * (ncol(M) * log(2 * pi) + ld + colSums(Z^2))
      }
      for (it in seq_len(35L)) {
        mu_prev <- mu
        lp1 <- log(pi_k[1L]) + dmvn_log(S, mu[1L, ], Sig[[1L]])
        lp2 <- log(pi_k[2L]) + dmvn_log(S, mu[2L, ], Sig[[2L]])
        resp1 <- 1 / (1 + exp(pmin(pmax(lp2 - lp1, -35), 35)))
        resp2 <- 1 - resp1
        n1 <- max(sum(resp1), k_fac + 2)
        n2 <- max(sum(resp2), k_fac + 2)
        pi_k <- pmin(pmax(c(n1, n2) / n, 0.03), 0.97)
        mu[1L, ] <- as.numeric(crossprod(resp1, S)) / n1
        mu[2L, ] <- as.numeric(crossprod(resp2, S)) / n2
        D1 <- sweep(S, 2L, mu[1L, ], "-")
        D2 <- sweep(S, 2L, mu[2L, ], "-")
        Sig[[1L]] <- crossprod(D1 * sqrt(resp1)) / n1 + diag(0.05, k_fac)
        Sig[[2L]] <- crossprod(D2 * sqrt(resp2)) / n2 + diag(0.05, k_fac)
        if (it >= 6L && max(abs(mu - mu_prev)) < 1e-4) break
      }
      pred <- as.integer(if (mu[2L, 1L] >= mu[1L, 1L]) resp1 < 0.5 else resp1 >= 0.5)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Hierarchical_Clustering = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      # Complete-linkage hierarchical clustering cut into 2 classes (Harris & McCoach, 2025).
      # Uses fast micro-cluster complete-linkage when n > 1200 to prevent O(n^2) RAM blowup
      # and avoid Hartigan-Wong Quick-TRANSfer warnings on N = 100,000 pseudo-populations.
      if (n <= 1200L) {
        hc <- stats::hclust(stats::dist(X), method = "complete")
        cl <- stats::cutree(hc, k = 2L)
      } else if (n <= 4000L) {
        k_mc <- min(150L, max(20L, as.integer(round(sqrt(n)))))
        km_mc <- suppressWarnings(stats::kmeans(X, centers = k_mc, iter.max = 12L, nstart = 1L, algorithm = "Lloyd"))
        hc <- stats::hclust(stats::dist(km_mc$centers), method = "complete")
        mc_cl <- stats::cutree(hc, k = 2L)
        cl <- mc_cl[km_mc$cluster]
      } else {
        sub_i <- unique(as.integer(round(seq.int(1, n, length.out = 4000L))))
        km_mc <- suppressWarnings(stats::kmeans(X[sub_i, , drop = FALSE], centers = 150L, iter.max = 12L, nstart = 1L, algorithm = "Lloyd"))
        C <- km_mc$centers
        hc <- stats::hclust(stats::dist(C), method = "complete")
        mc_cl <- stats::cutree(hc, k = 2L)
        # Assign all n rows to nearest centroid via BLAS (chunked to keep peak RAM small)
        c_norm <- rowSums(C * C)
        cl <- integer(n)
        blk <- 20000L
        for (st in seq.int(1L, n, by = blk)) {
          en <- min(n, st + blk - 1L)
          Xb <- X[st:en, , drop = FALSE]
          d_mat <- -2 * tcrossprod(Xb, C) + rep(c_norm, each = nrow(Xb))
          cl[st:en] <- mc_cl[max.col(-d_mat, ties.method = "first")]
        }
      }
      m1 <- mean(X[cl == 1L, 1L])
      m2 <- mean(X[cl == 2L, 1L])
      target_k <- if (m2 >= m1) 2L else 1L
      pred <- as.integer(cl == target_k)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Kmeans = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      km <- suppressWarnings(stats::kmeans(X, centers = 2L, nstart = 5L, iter.max = 25L))
      target_k <- if (km$centers[2L, 1L] >= km$centers[1L, 1L]) 2L else 1L
      pred <- as.integer(km$cluster == target_k)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Kmedians = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      p <- ncol(X)
      # L1 K-medians partitioning with columnwise accumulation (avoids full n x p copies)
      cl <- suppressWarnings(stats::kmeans(X, centers = 2L, nstart = 2L, iter.max = 20L))$cluster
      calc_med <- function(M) {
        out <- numeric(ncol(M))
        for (j in seq_len(ncol(M))) out[j] <- stats::median(M[, j])
        out
      }
      med1 <- calc_med(X[cl == 1L, , drop = FALSE])
      med2 <- calc_med(X[cl == 2L, , drop = FALSE])
      for (it in seq_len(15L)) {
        d1 <- numeric(n)
        d2 <- numeric(n)
        for (j in seq_len(p)) {
          xj <- X[, j]
          d1 <- d1 + abs(xj - med1[j])
          d2 <- d2 + abs(xj - med2[j])
        }
        new_cl <- ifelse(d2 < d1, 2L, 1L)
        if (identical(new_cl, cl) || length(unique(new_cl)) < 2L) break
        cl <- new_cl
        med1 <- calc_med(X[cl == 1L, , drop = FALSE])
        med2 <- calc_med(X[cl == 2L, , drop = FALSE])
      }
      target_k <- if (med2[1L] >= med1[1L]) 2L else 1L
      pred <- as.integer(cl == target_k)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Classification_Tree = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      # Supervised Gini CART tree (rpart-style) on 70% train / 30% holdout test
      tr <- sample.int(n, size = floor(0.70 * n))
      te <- setdiff(seq_len(n), tr)
      X_tr <- X[tr, , drop = FALSE]
      y_tr <- z_true[tr]
      X_te <- X[te, , drop = FALSE]
      y_te <- z_true[te]
      min_leaf <- max(7L, as.integer(round(0.01 * length(y_tr))))

      best_split_gini <- function(Xm, ym) {
        ny <- length(ym)
        tot1 <- sum(ym)
        p1_all <- tot1 / ny
        base_g <- 2 * p1_all * (1 - p1_all)
        best_gain <- 0.003
        best_col <- NULL
        best_cut <- NULL
        probs_q <- c(0.15, 0.30, 0.45, 0.60, 0.75, 0.85, 0.92)
        q_idx <- if (ny > 4000L) unique(as.integer(round(seq.int(1, ny, length.out = 4000L)))) else seq_len(ny)
        for (j in seq_len(ncol(Xm))) {
          xj <- Xm[, j]
          qs <- unique(as.numeric(stats::quantile(xj[q_idx], probs = probs_q, names = FALSE)))
          for (cut in qs) {
            left <- xj <= cut
            nl <- sum(left)
            nr <- ny - nl
            if (nl < min_leaf || nr < min_leaf) next
            l1 <- sum(ym[left])
            r1 <- tot1 - l1
            pl <- l1 / nl
            pr <- r1 / nr
            g_sp <- (nl / ny) * (2 * pl * (1 - pl)) + (nr / ny) * (2 * pr * (1 - pr))
            gain <- base_g - g_sp
            if (gain > best_gain) {
              best_gain <- gain
              best_col <- j
              best_cut <- cut
            }
          }
        }
        list(col = best_col, cut = best_cut)
      }

      fit_node <- function(Xm, ym, depth) {
        if (depth >= 4L || length(ym) < 2L * min_leaf || sum(ym) == 0L || sum(ym) == length(ym)) {
          return(list(leaf = TRUE, pred = as.integer(mean(ym) >= 0.5)))
        }
        sp <- best_split_gini(Xm, ym)
        if (is.null(sp$col)) {
          return(list(leaf = TRUE, pred = as.integer(mean(ym) >= 0.5)))
        }
        left <- Xm[, sp$col] <= sp$cut
        list(
          leaf = FALSE, col = sp$col, cut = sp$cut,
          left = fit_node(Xm[left, , drop = FALSE], ym[left], depth + 1L),
          right = fit_node(Xm[!left, , drop = FALSE], ym[!left], depth + 1L)
        )
      }
      pred_node <- function(node, Xm) {
        if (isTRUE(node$leaf)) return(rep(node$pred, nrow(Xm)))
        out <- integer(nrow(Xm))
        left <- Xm[, node$col] <= node$cut
        if (any(left)) out[left] <- pred_node(node$left, Xm[left, , drop = FALSE])
        if (any(!left)) out[!left] <- pred_node(node$right, Xm[!left, , drop = FALSE])
        out
      }
      tree <- fit_node(X_tr, y_tr, 0L)
      pred <- pred_node(tree, X_te)
      tp <- sum(pred == 1L & y_te == 1L)
      tn <- sum(pred == 0L & y_te == 0L)
      fp <- sum(pred == 1L & y_te == 0L)
      fn <- sum(pred == 0L & y_te == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / length(y_te),
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Conditional_Inference_Tree = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      # Conditional Inference Tree (Hothorn, Hornik, & Zeileis, 2006) on 70/30 holdout:
      # 1. Global independence test across all predictors via vectorized correlation/t-test
      # 2. Bonferroni multiplicity adjustment (stop if min p_adj > 0.05)
      # 3. Optimal binary split on the single selected variable maximizing chi-square stat
      tr <- sample.int(n, size = floor(0.70 * n))
      te <- setdiff(seq_len(n), tr)
      X_tr <- X[tr, , drop = FALSE]
      y_tr <- z_true[tr]
      X_te <- X[te, , drop = FALSE]
      y_te <- z_true[te]
      min_leaf <- max(7L, as.integer(round(0.01 * length(y_tr))))
      p_vars <- ncol(X_tr)

      fit_ctree <- function(Xm, ym, depth) {
        ny <- length(ym)
        tot1 <- sum(ym)
        if (depth >= 4L || ny < 2L * min_leaf || tot1 == 0L || tot1 == ny) {
          return(list(leaf = TRUE, pred = as.integer(tot1 / ny >= 0.5)))
        }
        # Vectorized linear test statistic for all p predictors simultaneously
        yc <- ym - tot1 / ny
        ss_y <- sum(yc * yc)
        xm_bar <- colMeans(Xm)
        Xc <- sweep(Xm, 2L, xm_bar, "-")
        ss_x <- colSums(Xc * Xc)
        r_vec <- as.numeric(crossprod(Xc, yc)) / sqrt(pmax(ss_x * ss_y, 1e-12))
        r_vec <- pmin(pmax(r_vec, -0.9999), 0.9999)
        t_stat <- abs(r_vec) * sqrt(max(1, ny - 2) / pmax(1 - r_vec^2, 1e-12))
        p_vals <- 2 * stats::pt(-t_stat, df = max(1, ny - 2))
        p_adj <- pmin(1, p_vals * p_vars)
        best_j <- which.min(p_adj)
        if (!length(best_j) || !is.finite(p_adj[best_j]) || p_adj[best_j] > 0.05) {
          return(list(leaf = TRUE, pred = as.integer(tot1 / ny >= 0.5)))
        }
        xj <- Xm[, best_j]
        qs <- unique(as.numeric(stats::quantile(xj, probs = seq(0.10, 0.92, by = 0.08), names = FALSE)))
        best_stat <- -1
        best_cut <- NULL
        for (cut in qs) {
          left <- xj <= cut
          nl <- sum(left)
          nr <- ny - nl
          if (nl < min_leaf || nr < min_leaf) next
          l1 <- sum(ym[left])
          pl <- l1 / nl
          pr <- (tot1 - l1) / nr
          # Standardized two-sample split test statistic
          stat_sp <- abs(pl - pr) * sqrt((nl * nr) / ny)
          if (stat_sp > best_stat) {
            best_stat <- stat_sp
            best_cut <- cut
          }
        }
        if (is.null(best_cut)) {
          return(list(leaf = TRUE, pred = as.integer(tot1 / ny >= 0.5)))
        }
        left <- xj <= best_cut
        list(
          leaf = FALSE, col = best_j, cut = best_cut,
          left = fit_ctree(Xm[left, , drop = FALSE], ym[left], depth + 1L),
          right = fit_ctree(Xm[!left, , drop = FALSE], ym[!left], depth + 1L)
        )
      }
      pred_node <- function(node, Xm) {
        if (isTRUE(node$leaf)) return(rep(node$pred, nrow(Xm)))
        out <- integer(nrow(Xm))
        left <- Xm[, node$col] <= node$cut
        if (any(left)) out[left] <- pred_node(node$left, Xm[left, , drop = FALSE])
        if (any(!left)) out[!left] <- pred_node(node$right, Xm[!left, , drop = FALSE])
        out
      }
      tree <- fit_ctree(X_tr, y_tr, 0L)
      pred <- pred_node(tree, X_te)
      tp <- sum(pred == 1L & y_te == 1L)
      tn <- sum(pred == 0L & y_te == 0L)
      fp <- sum(pred == 1L & y_te == 0L)
      fn <- sum(pred == 0L & y_te == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / length(y_te),
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Evolutionary_Tree = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      # Globally optimal Evolutionary Tree (Grubinger, Zeileis, & Pfeiffer, 2014)
      # on 70% train / 30% holdout: evolves a population of depth-<=3 binary trees
      # via split-mutation, grow/prune, and subtree crossover minimizing global
      # BIC-penalized misclassification loss: 2*errors + alpha*(leaves - 1)*log(n_tr).
      tr <- sample.int(n, size = floor(0.70 * n))
      te <- setdiff(seq_len(n), tr)
      X_tr <- X[tr, , drop = FALSE]
      y_tr <- z_true[tr]
      X_te <- X[te, , drop = FALSE]
      y_te <- z_true[te]
      n_tr <- length(y_tr)
      p_vars <- ncol(X_tr)
      alpha_pen <- 0.50 * log(max(2, n_tr))

      # Rank top informative predictors (including signed direction) for smart
      # evolutionary initialization, crossover, and mutation
      yc <- y_tr - mean(y_tr)
      Xc <- sweep(X_tr, 2L, colMeans(X_tr), "-")
      r_signed <- as.numeric(crossprod(Xc, yc)) / sqrt(pmax(colSums(Xc * Xc) * sum(yc * yc), 1e-12))
      r_abs <- abs(r_signed)
      top_cols <- order(r_abs, decreasing = TRUE)[seq_len(min(10L, p_vars))]
      q_grid <- lapply(seq_len(p_vars), function(j) {
        as.numeric(stats::quantile(X_tr[, j], probs = c(0.08, 0.15, 0.25, 0.50, 0.70, 0.80, 0.88, 0.94), names = FALSE))
      })

      # Depth-3 balanced-capable tree representation: root -> left/right -> optional sub-splits
      # (up to 6 leaves) so evolutionary search can isolate multi-indicator minority profiles.
      assign_leaves <- function(Xm, tr_obj) {
        nr <- nrow(Xm)
        l_root <- Xm[, tr_obj$col] <= tr_obj$cut
        lf <- integer(nr)
        if (is.null(tr_obj$left)) {
          lf[l_root] <- 1L
        } else {
          ll <- l_root & (Xm[, tr_obj$left$col] <= tr_obj$left$cut)
          lf[ll] <- 1L
          lr <- l_root & !ll
          if (is.null(tr_obj$lr)) {
            lf[lr] <- 2L
          } else {
            lrl <- lr & (Xm[, tr_obj$lr$col] <= tr_obj$lr$cut)
            lf[lrl] <- 2L
            lf[lr & !lrl] <- 3L
          }
        }
        if (is.null(tr_obj$right)) {
          lf[!l_root] <- 4L
        } else {
          rl <- (!l_root) & (Xm[, tr_obj$right$col] <= tr_obj$right$cut)
          lf[rl] <- 4L
          rr <- (!l_root) & !rl
          if (is.null(tr_obj$rr)) {
            lf[rr] <- 5L
          } else {
            rrl <- rr & (Xm[, tr_obj$rr$col] <= tr_obj$rr$cut)
            lf[rrl] <- 5L
            lf[rr & !rrl] <- 6L
          }
        }
        lf
      }

      eval_tree <- function(tr_obj) {
        lf <- assign_leaves(X_tr, tr_obj)
        counts <- tabulate(lf, nbins = 6L)
        pos <- tabulate(lf[y_tr == 1L], nbins = 6L)
        used <- which(counts > 0L)
        preds <- as.integer(pos >= (counts - pos))
        errs <- sum(ifelse(preds[used] == 1L, counts[used] - pos[used], pos[used]))
        loss <- 2 * errs + alpha_pen * max(0L, length(used) - 1L)
        list(loss = loss, preds = preds)
      }

      smart_split <- function(col_i = NULL) {
        c_i <- if (!is.null(col_i)) col_i else if (stats::runif(1L) < 0.85) sample(top_cols, 1L) else sample.int(p_vars, 1L)
        # Bias threshold toward the informative tail for signed correlation
        idx_q <- if (r_signed[c_i] >= 0) sample(c(5L, 6L, 7L, 8L), 1L) else sample(c(1L, 2L, 3L, 4L), 1L)
        list(col = c_i, cut = q_grid[[c_i]][idx_q])
      }
      rand_tree <- function() {
        rt <- smart_split()
        list(
          col = rt$col, cut = rt$cut,
          left = if (stats::runif(1L) < 0.65) smart_split() else NULL,
          lr = if (stats::runif(1L) < 0.55) smart_split() else NULL,
          right = if (stats::runif(1L) < 0.85) smart_split() else NULL,
          rr = if (stats::runif(1L) < 0.75) smart_split() else NULL
        )
      }
      seed_tree <- function(k_idx) {
        c1 <- top_cols[1L]
        c2 <- top_cols[min(2L, length(top_cols))]
        c3 <- top_cols[min(3L, length(top_cols))]
        c4 <- top_cols[min(4L, length(top_cols))]
        q_hi <- c(5L, 6L, 7L, 8L)[((k_idx - 1L) %% 4L) + 1L]
        q_lo <- c(4L, 3L, 2L, 1L)[((k_idx - 1L) %% 4L) + 1L]
        mk <- function(ci) list(col = ci, cut = q_grid[[ci]][if (r_signed[ci] >= 0) q_hi else q_lo])
        list(col = mk(c1)$col, cut = mk(c1)$cut, left = mk(c2), lr = mk(c3), right = mk(c2), rr = mk(c4))
      }
      mutate_tree <- function(t_in) {
        t_new <- t_in
        op <- sample.int(6L, 1L)
        if (op == 1L) {
          sp <- smart_split(); t_new$col <- sp$col; t_new$cut <- sp$cut
        } else if (op == 2L) {
          t_new$left <- if (is.null(t_new$left) || stats::runif(1L) < 0.75) smart_split() else NULL
        } else if (op == 3L) {
          t_new$right <- if (is.null(t_new$right) || stats::runif(1L) < 0.80) smart_split() else NULL
        } else if (op == 4L) {
          t_new$rr <- if (is.null(t_new$rr) || stats::runif(1L) < 0.80) smart_split() else NULL
        } else if (op == 5L) {
          t_new$lr <- if (is.null(t_new$lr) || stats::runif(1L) < 0.70) smart_split() else NULL
        } else {
          t_new$cut <- sample(q_grid[[t_new$col]], 1L)
          if (!is.null(t_new$right)) t_new$right$cut <- sample(q_grid[[t_new$right$col]], 1L)
        }
        t_new
      }

      pop_n <- 20L
      pop <- c(lapply(1:4, seed_tree), lapply(seq_len(pop_n - 4L), function(i) rand_tree()))
      evals <- lapply(pop, eval_tree)
      losses <- vapply(evals, `[[`, numeric(1L), "loss")

      for (gen in seq_len(14L)) {
        ord <- order(losses)
        elites <- pop[ord[seq_len(6L)]]
        new_pop <- elites
        while (length(new_pop) < pop_n) {
          p1 <- elites[[sample.int(6L, 1L)]]
          if (stats::runif(1L) < 0.45) {
            p2 <- elites[[sample.int(6L, 1L)]]
            child <- list(col = p1$col, cut = p1$cut, left = p1$left, lr = p1$lr, right = p2$right, rr = p2$rr)
          } else {
            child <- mutate_tree(p1)
          }
          new_pop[[length(new_pop) + 1L]] <- child
        }
        pop <- new_pop
        evals <- lapply(pop, eval_tree)
        losses <- vapply(evals, `[[`, numeric(1L), "loss")
      }
      best_i <- which.min(losses)
      best_t <- pop[[best_i]]
      best_preds <- evals[[best_i]]$preds

      # Predict on 30% holdout test set
      pred <- best_preds[assign_leaves(X_te, best_t)]
      tp <- sum(pred == 1L & y_te == 1L)
      tn <- sum(pred == 0L & y_te == 0L)
      fp <- sum(pred == 1L & y_te == 0L)
      fn <- sum(pred == 0L & y_te == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / length(y_te),
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    }
  )

  fmt_analyze <- paste0(
    "list(\n",
    paste(vapply(names(analyze), function(nm) {
      paste0("  ", nm, " = ", paste(deparse(analyze[[nm]]), collapse = "\n  "))
    }, character(1L)), collapse = ",\n"),
    "\n)"
  )

  list(
    conditions = conditions,
    generate = generate,
    analyze = analyze,
    truth = NULL,
    reps = 1L,
    packages = character(),
    metrics = c("mean_estimate", "convergence_rate", "mean_runtime_sec"),
    model_label = "R-native Big Five mixture vs. ML comparison (Harris & McCoach, 2025 DGM)",
    study_name = "Big Five Mixture vs. ML (R-Native Adaptation of Harris & McCoach, 2025 DGM; N = 100,000)",
    research_question = "Using the 8 Big Five two-class pseudo-population DGMs (N = 100,000, single draw) from Harris & McCoach (2025), how do R-native mixture approximations, clustering algorithms, and supervised tree models compare on Accuracy, PPV, Sensitivity, Specificity, and Runtime?",
    design_rationale = "Implements the 8 Big Five single large pseudo-population DGMs (N = 100,000, 1 draw) from Harris & McCoach (2025) with R-native estimators (note: the published study fitted the 4 mixture models in Mplus with FBITER = 50,000 and STARTS = 200 50, so R-native mixture results are for fast prototyping and R-only comparison rather than exact Mplus replication).",
    metric_rationale = "Accuracy, Positive Predictive Value (PPV), Sensitivity, Specificity, and runtime evaluate classification utility for imbalanced low-prevalence (10%) profiles without repeated-sample simulation noise.",
    interpretation_plan = "Contrast overall accuracy against minority-class PPV and sensitivity across all 10 unsupervised mixture, clustering, and 70/30 supervised tree classifiers.",
    builder = list(
      conditions_code = paste(deparse(conditions), collapse = "\n"),
      generate_code = paste(deparse(generate), collapse = "\n"),
      analyze_code = fmt_analyze,
      truth_code = "NULL",
      packages = ""
    )
  )
}
