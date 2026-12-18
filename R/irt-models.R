#' Item Response Theory (1PL-4PL, GRM, PCM, RSM, NRM, MIRT, and NIRT) curves and information
#'
#' Computes and visualizes textbook Item Response Theory (IRT) psychometric
#' functions across the latent trait continuum \eqn{\theta} for dichotomous
#' (**1PL / Rasch**, **2PL**, **3PL**, **4PL**), polytomous (**Graded Response
#' Model / GRM**, **Partial Credit Model / PCM**, **Rating Scale Model / RSM**,
#' **Nominal Response Model / NRM**), **2D Multidimensional IRT (MIRT)**, and
#' **Nonparametric Kernel-Smoothed IRT (NIRT)** without requiring external IRT
#' packages:
#' \itemize{
#'   \item `irt_information_summary()` returns item probabilities (or category
#'     response probabilities for polytomous models, 2D surfaces for MIRT, and
#'     kernel-smoothed curves with 95% pointwise confidence bands for NIRT),
#'     Fisher Item Information Functions (IIF), Test Information Function (TIF),
#'     Standard Error of Measurement
#'     (\eqn{\text{SEM}(\theta) = 1 / \sqrt{\text{TIF}(\theta)}}), Test
#'     Characteristic Curve (TCC), and population marginal reliability under
#'     \eqn{\theta \sim N(0, 1)}.
#'   \item `plot_irt_curves()` plots Item / Category Response Curves (or 2D
#'     item probability contours for MIRT and kernel confidence bands for NIRT;
#'     `"icc"`), Item Information Functions (or MDISC vector biplot for MIRT;
#'     `"iif"`), Test Information and Standard Error of Measurement (`"tif_sem"`),
#'     the Test Characteristic Curve (`"tcc"`), or all four together in a 2x2
#'     psychometric dashboard (`"all"`).
#' }
#'
#' @param model IRT model family: `"2PL"`, `"1PL"`, `"3PL"`, `"4PL"`, `"GRM"`
#'   (Graded Response Model), `"PCM"` (Partial Credit Model), `"RSM"` (Rating
#'   Scale Model), `"NRM"` (Nominal Response Model), `"MIRT"` (2D compensatory
#'   multidimensional 2PL), or `"NIRT"` (nonparametric kernel-smoothed IRT).
#' @param a Numeric vector of item discrimination parameters (positive). For
#'   `"1PL"`, `"PCM"`, and `"RSM"`, all items share `a[1]`. For `"MIRT"`, `a`
#'   supplies item multidimensional discrimination (or dimension-1 slopes when
#'   `a2` is provided).
#' @param b Numeric vector of item difficulty / location parameters.
#' @param c Numeric vector of lower-asymptote (pseudo-guessing) parameters in
#'   `[0, 0.49]` used for `"3PL"` and `"4PL"` (recycled to the number of items;
#'   ignored for other models).
#' @param d Numeric vector of upper-asymptote (slipping / inattention ceiling)
#'   parameters in `(c, 1]` used for `"4PL"` (default `0.92`; ignored for other
#'   models).
#' @param thresholds Optional category thresholds / step difficulties for
#'   `"GRM"`, `"PCM"`, or `"RSM"`, either a numeric vector of length
#'   `categories - 1` or a matrix with one row per item and `categories - 1`
#'   columns.
#' @param categories Integer number of response categories for polytomous
#'   models (`"GRM"`, `"PCM"`, `"RSM"`, `"NRM"`; at least 3; default `5L`).
#' @param a2 Optional numeric vector of dimension-2 discrimination slopes for
#'   `"MIRT"`. When `NULL`, items are distributed across angles in the
#'   \eqn{(\theta_1, \theta_2)} plane with \eqn{\text{MDISC}_j = a_j}.
#' @param bandwidth Positive Gaussian kernel bandwidth for `"NIRT"` (default
#'   `0.45`).
#' @param type Which psychometric curve(s) to draw in `plot_irt_curves()`:
#'   `"all"` (2x2 dashboard), `"icc"` (Item / Category Response Curves),
#'   `"iif"` (Item Information Functions / MIRT MDISC biplot), `"tif_sem"`
#'   (Test Information & Standard Error of Measurement), or `"tcc"` (Test
#'   Characteristic Curve).
#' @param item Integer focal item index displayed for polytomous Category
#'   Response Curves, MIRT 2D item contour, and NIRT 95% confidence band
#'   (default `1L`).
#' @param theta Numeric grid of latent trait values (default 201 points from
#'   `-4` to `4`).
#' @param path Optional PNG file path to write instead of drawing on the
#'   current graphics device.
#' @param width,height PNG dimensions in pixels when `path` is provided.
#'
#' @return
#'   `irt_information_summary()` returns a list with `model`, `n_items`,
#'   `categories`, `a`, `b`, `c`, `d`, `thresholds`, `theta`, `item_prob`,
#'   `iif`, `tif`, `sem`, `tcc`, `marginal_reliability`, `peak_theta`,
#'   `peak_tif`, `min_sem`, plus model-specific details (`nrm`, `mirt`, `nirt`)
#'   when applicable.
#'
#'   `plot_irt_curves()` returns `path`, invisibly (`NULL` when drawn on the
#'   current graphics device).
#'
#' @references
#' Andrich, D. (1978). A rating formulation for ordered response categories.
#' *Psychometrika*, 43(4), 561-573.
#'
#' Baker, F. B., & Kim, S.-H. (2004). *Item Response Theory: Parameter
#' Estimation Techniques* (second ed.). Marcel Dekker.
#'
#' Barton, M. A., & Lord, F. M. (1981). An upper asymptote for the
#' three-parameter logistic item-response model. *ETS Research Report Series*,
#' 1981(1), i-8.
#'
#' Bock, R. D. (1972). Estimating item parameters and latent ability when
#' responses are scored in two or more nominal categories. *Psychometrika*,
#' 37(1), 29-51.
#'
#' Masters, G. N. (1982). A Rasch model for partial credit scoring.
#' *Psychometrika*, 47(2), 149-174.
#'
#' Ramsay, J. O. (1991). Kernel smoothing approaches to nonparametric item
#' characteristic curve estimation. *Psychometrika*, 56(4), 611-630.
#'
#' Reckase, M. D. (2009). *Multidimensional Item Response Theory*. Springer.
#'
#' Samejima, F. (1969). Estimation of latent ability using a response pattern
#' of graded scores. *Psychometrika Monograph Supplement*, 34(4, Pt. 2), 1-100.
#'
#' @seealso [plot_sem_diagram()], [plot_model_diagram()], [custom_model_presets()]
#'
#' @examples
#' info <- irt_information_summary(
#'   model = "4PL",
#'   a = c(0.9, 1.2, 1.5, 1.8, 1.1),
#'   b = c(-1.5, -0.7, 0.0, 0.8, 1.5),
#'   c = 0.20,
#'   d = 0.92
#' )
#' info$marginal_reliability
#'
#' plot_irt_curves(model = "2PL", type = "tif_sem")
#' plot_irt_curves(model = "PCM", categories = 5L, type = "icc")
#' plot_irt_curves(model = "MIRT", type = "iif")
#' @export
irt_information_summary <- function(model = c("2PL", "1PL", "3PL", "4PL", "GRM", "PCM", "RSM", "NRM", "MIRT", "NIRT"),
                                    a = c(0.8, 1.1, 1.4, 1.7, 2.0),
                                    b = c(-1.5, -0.75, 0.0, 0.75, 1.5),
                                    c = 0.20,
                                    d = 0.92,
                                    thresholds = NULL,
                                    categories = 5L,
                                    a2 = NULL,
                                    bandwidth = 0.45,
                                    theta = seq(-4, 4, length.out = 201L)) {
  model <- match.arg(model)
  a <- as.numeric(a)
  b <- as.numeric(b)
  a <- a[is.finite(a) & a > 0]
  b <- b[is.finite(b)]
  if (!length(a)) a <- 1.2
  if (!length(b)) b <- seq(-1.5, 1.5, length.out = max(1L, length(a)))
  J <- max(length(a), length(b))
  a <- rep_len(a, J)
  b <- rep_len(b, J)

  if (model %in% c("1PL", "PCM", "RSM")) {
    a <- rep(a[[1L]], J)
  }

  if (model %in% c("3PL", "4PL")) {
    c_vec <- as.numeric(c)
    c_vec <- c_vec[is.finite(c_vec)]
    if (!length(c_vec)) c_vec <- 0.20
    c_vec <- pmin(pmax(rep_len(c_vec, J), 0), 0.49)
  } else {
    c_vec <- rep(0, J)
  }

  if (identical(model, "4PL")) {
    d_vec <- as.numeric(d)
    d_vec <- d_vec[is.finite(d_vec)]
    if (!length(d_vec)) d_vec <- 0.92
    d_vec <- rep_len(d_vec, J)
    d_vec <- pmin(pmax(d_vec, c_vec + 0.05), 1.0)
  } else {
    d_vec <- rep(1, J)
  }

  theta <- as.numeric(theta)
  theta <- theta[is.finite(theta)]
  if (length(theta) < 2L) theta <- seq(-4, 4, length.out = 201L)
  M <- length(theta)

  iif <- matrix(0, nrow = M, ncol = J)
  colnames(iif) <- paste0("Item_", seq_len(J))
  tcc <- numeric(M)
  thr_mat <- NULL
  K <- 2L
  nrm_info <- NULL
  mirt_info <- NULL
  nirt_info <- NULL

  build_poly_thresholds <- function(kind) {
    K_loc <- max(3L, as.integer(categories)[1L])
    if (is.na(K_loc)) K_loc <- 5L
    if (is.null(thresholds)) {
      base_offsets <- seq(-1.35, 1.35, length.out = K_loc - 1L)
      if (identical(kind, "PCM")) {
        spread_j <- seq(0.70, 1.30, length.out = J)
        tm <- matrix(0, nrow = J, ncol = K_loc - 1L)
        for (j in seq_len(J)) tm[j, ] <- b[[j]] + spread_j[[j]] * base_offsets
      } else {
        tm <- outer(b, base_offsets, "+")
      }
    } else if (is.matrix(thresholds)) {
      if (ncol(thresholds) < 2L) stop(kind, " `thresholds` matrix must have at least 2 columns.", call. = FALSE)
      K_loc <- ncol(thresholds) + 1L
      tm <- thresholds[rep_len(seq_len(nrow(thresholds)), J), , drop = FALSE]
    } else {
      tv <- as.numeric(thresholds)
      tv <- tv[is.finite(tv)]
      if (identical(kind, "GRM")) tv <- sort(tv)
      if (length(tv) < 2L) stop(kind, " `thresholds` must contain at least 2 finite values.", call. = FALSE)
      K_loc <- length(tv) + 1L
      centered <- tv - mean(tv)
      tm <- outer(b, centered, "+")
    }
    rownames(tm) <- paste0("Item_", seq_len(J))
    colnames(tm) <- paste0(if (identical(kind, "GRM")) "b" else "step", seq_len(K_loc - 1L))
    list(K = K_loc, mat = tm)
  }

  if (identical(model, "GRM")) {
    pt <- build_poly_thresholds("GRM")
    K <- pt$K
    thr_mat <- pt$mat
    item_prob <- vector("list", J)
    names(item_prob) <- paste0("Item_", seq_len(J))
    for (j in seq_len(J)) {
      pstar <- matrix(0, nrow = M, ncol = K + 1L)
      pstar[, 1L] <- 1
      pstar[, K + 1L] <- 0
      for (k in seq_len(K - 1L)) {
        pstar[, k + 1L] <- stats::plogis(a[[j]] * (theta - thr_mat[j, k]))
      }
      pcat <- pstar[, seq_len(K), drop = FALSE] - pstar[, seq.int(2L, K + 1L), drop = FALSE]
      pcat <- pmax(pcat, 1e-12)
      pcat <- pcat / rowSums(pcat)
      colnames(pcat) <- paste0("Cat_", seq_len(K))
      item_prob[[j]] <- pcat

      dp <- pstar * (1 - pstar)
      diff_dp <- dp[, seq_len(K), drop = FALSE] - dp[, seq.int(2L, K + 1L), drop = FALSE]
      iif[, j] <- (a[[j]]^2) * rowSums((diff_dp^2) / pcat)
      tcc <- tcc + as.numeric(pcat %*% seq.int(0L, K - 1L))
    }
  } else if (model %in% c("PCM", "RSM")) {
    pt <- build_poly_thresholds(model)
    K <- pt$K
    thr_mat <- pt$mat
    item_prob <- vector("list", J)
    names(item_prob) <- paste0("Item_", seq_len(J))
    scores <- seq.int(0L, K - 1L)
    for (j in seq_len(J)) {
      eta <- matrix(0, nrow = M, ncol = K)
      for (m in seq_len(K - 1L)) {
        eta[, m + 1L] <- eta[, m] + a[[j]] * (theta - thr_mat[j, m])
      }
      eta <- eta - apply(eta, 1L, max)
      ep <- exp(eta)
      pcat <- pmax(ep / rowSums(ep), 1e-12)
      pcat <- pcat / rowSums(pcat)
      colnames(pcat) <- paste0("Cat_", seq_len(K))
      item_prob[[j]] <- pcat

      e_m <- as.numeric(pcat %*% scores)
      e_m2 <- as.numeric(pcat %*% (scores^2))
      iif[, j] <- (a[[j]]^2) * pmax(e_m2 - e_m^2, 0)
      tcc <- tcc + e_m
    }
  } else if (identical(model, "NRM")) {
    K <- max(3L, as.integer(categories)[1L])
    if (is.na(K)) K <- 5L
    s_k <- seq(-1, 1, length.out = K)
    a_cat <- outer(a, s_k, "*")
    mid_bump <- 0.35 * (1 - s_k^2)
    mid_bump <- mid_bump - mean(mid_bump)
    c_cat <- matrix(0, nrow = J, ncol = K)
    for (j in seq_len(J)) c_cat[j, ] <- -a_cat[j, ] * b[[j]] + mid_bump
    rownames(a_cat) <- rownames(c_cat) <- paste0("Item_", seq_len(J))
    colnames(a_cat) <- colnames(c_cat) <- paste0("Opt_", seq_len(K))
    nrm_info <- list(a_cat = a_cat, c_cat = c_cat)

    item_prob <- vector("list", J)
    names(item_prob) <- paste0("Item_", seq_len(J))
    for (j in seq_len(J)) {
      eta <- outer(theta, a_cat[j, ], "*") + matrix(c_cat[j, ], nrow = M, ncol = K, byrow = TRUE)
      eta <- eta - apply(eta, 1L, max)
      ep <- exp(eta)
      pcat <- pmax(ep / rowSums(ep), 1e-12)
      pcat <- pcat / rowSums(pcat)
      colnames(pcat) <- paste0("Opt_", seq_len(K))
      item_prob[[j]] <- pcat

      a_bar <- as.numeric(pcat %*% a_cat[j, ])
      diff_a <- matrix(a_cat[j, ], nrow = M, ncol = K, byrow = TRUE) - a_bar
      iif[, j] <- rowSums(pcat * (diff_a^2))
      # Keyed option (highest-slope option K) expected correct count
      tcc <- tcc + pcat[, K]
    }
  } else if (identical(model, "MIRT")) {
    if (is.null(a2)) {
      angles <- seq(pi / 15, pi / 2 - pi / 15, length.out = J)
      a1_vec <- a * cos(angles)
      a2_vec <- a * sin(angles)
    } else {
      a1_vec <- a
      a2_in <- as.numeric(a2)
      a2_in <- a2_in[is.finite(a2_in)]
      if (!length(a2_in)) a2_in <- rep(0.5, J)
      a2_vec <- rep_len(a2_in, J)
    }
    mdisc <- sqrt(a1_vec^2 + a2_vec^2)
    d_int <- -mdisc * b
    mdiff <- -d_int / pmax(mdisc, 1e-8)

    # 1D composite diagonal slice (theta1 = theta2 = theta / sqrt(2))
    item_prob <- matrix(0, nrow = M, ncol = J)
    colnames(item_prob) <- paste0("Item_", seq_len(J))
    diag_slope <- (a1_vec + a2_vec) / sqrt(2)
    for (j in seq_len(J)) {
      pj <- pmin(pmax(stats::plogis(diag_slope[[j]] * theta + d_int[[j]]), 1e-12), 1 - 1e-12)
      item_prob[, j] <- pj
      iif[, j] <- (diag_slope[[j]]^2) * pj * (1 - pj)
      tcc <- tcc + pj
    }

    # Full 2D surfaces on 31 x 31 grid
    g1 <- seq(-3, 3, length.out = 31L)
    g2 <- g1
    G <- expand.grid(t1 = g1, t2 = g2)
    prob_2d <- vector("list", J)
    names(prob_2d) <- paste0("Item_", seq_len(J))
    tif_flat <- numeric(nrow(G))
    tcc_flat <- numeric(nrow(G))
    for (j in seq_len(J)) {
      pj2 <- stats::plogis(a1_vec[[j]] * G$t1 + a2_vec[[j]] * G$t2 + d_int[[j]])
      prob_2d[[j]] <- matrix(pj2, nrow = length(g1), ncol = length(g2))
      tif_flat <- tif_flat + (mdisc[[j]]^2) * pj2 * (1 - pj2)
      tcc_flat <- tcc_flat + pj2
    }
    tif_2d <- matrix(tif_flat, nrow = length(g1), ncol = length(g2))
    sem_2d <- 1 / sqrt(pmax(tif_2d / 2, 1e-10))
    tcc_2d <- matrix(tcc_flat, nrow = length(g1), ncol = length(g2))

    # Exact 2D bivariate standard normal marginal reliability (11 x 11 quadrature)
    q1 <- seq(-3.2, 3.2, length.out = 11L)
    w1 <- stats::dnorm(q1)
    w1 <- w1 / sum(w1)
    GQ <- expand.grid(t1 = q1, t2 = q1)
    WQ <- as.numeric(outer(w1, w1, "*"))
    i11 <- numeric(nrow(GQ))
    i12 <- numeric(nrow(GQ))
    i22 <- numeric(nrow(GQ))
    for (j in seq_len(J)) {
      pq <- stats::plogis(a1_vec[[j]] * GQ$t1 + a2_vec[[j]] * GQ$t2 + d_int[[j]])
      vj <- pq * (1 - pq)
      i11 <- i11 + (a1_vec[[j]]^2) * vj
      i12 <- i12 + (a1_vec[[j]] * a2_vec[[j]]) * vj
      i22 <- i22 + (a2_vec[[j]]^2) * vj
    }
    det_post <- (i11 + 1) * (i22 + 1) - i12^2
    tr_inv <- (i11 + i22 + 2) / pmax(det_post, 1e-10)
    mirt_marg_rel <- max(0, min(1, 1 - 0.5 * sum(WQ * tr_inv)))

    mirt_info <- list(
      theta1 = g1,
      theta2 = g2,
      a1 = a1_vec,
      a2 = a2_vec,
      mdisc = mdisc,
      mdiff = mdiff,
      d_int = d_int,
      prob_2d = prob_2d,
      tif_2d = tif_2d,
      sem_2d = sem_2d,
      tcc_2d = tcc_2d,
      marginal_reliability_2d = mirt_marg_rel
    )
  } else if (identical(model, "NIRT")) {
    withr::local_seed(
      20260608L,
      .rng_kind = "Mersenne-Twister",
      .rng_normal_kind = "Inversion",
      .rng_sample_kind = "Rejection"
    )
    h <- suppressWarnings(as.numeric(bandwidth)[1L])
    if (!is.finite(h) || h <= 0.05) h <- 0.45
    N_cal <- 600L
    th_cal <- stats::rnorm(N_cal)
    Y_cal <- matrix(0, nrow = N_cal, ncol = J)
    for (j in seq_len(J)) {
      pj_cal <- stats::plogis(a[[j]] * (th_cal - b[[j]]))
      # Give Item 1 a realistic non-monotone upper-tail dip so NIRT visually contrasts with 2PL
      if (j == 1L) {
        pj_cal <- pmin(pmax(pj_cal - 0.20 * exp(-((th_cal - 1.9)^2) / 0.65), 0.02), 0.98)
      }
      Y_cal[, j] <- as.numeric(stats::runif(N_cal) < pj_cal)
    }
    W <- stats::dnorm(outer(theta, th_cal, "-") / h)
    rs <- pmax(rowSums(W), 1e-12)
    W_norm <- W / rs
    n_eff <- 1 / pmax(rowSums(W_norm^2), 1e-12)

    item_prob <- W_norm %*% Y_cal
    item_prob[] <- pmin(pmax(item_prob, 1e-4), 1 - 1e-4)
    colnames(item_prob) <- paste0("Item_", seq_len(J))
    se_prob <- sqrt(item_prob * (1 - item_prob) / pmax(n_eff, 1))
    ci_lo <- item_prob - 1.96 * se_prob
    ci_lo[] <- pmax(0, ci_lo)
    ci_hi <- item_prob + 1.96 * se_prob
    ci_hi[] <- pmin(1, ci_hi)

    for (j in seq_len(J)) {
      pj <- item_prob[, j]
      dp <- numeric(M)
      dp[1L] <- (pj[2L] - pj[1L]) / (theta[2L] - theta[1L])
      dp[M] <- (pj[M] - pj[M - 1L]) / (theta[M] - theta[M - 1L])
      if (M > 2L) {
        idx_mid <- 2:(M - 1L)
        dp[idx_mid] <- (pj[idx_mid + 1L] - pj[idx_mid - 1L]) / (theta[idx_mid + 1L] - theta[idx_mid - 1L])
      }
      iif[, j] <- (dp^2) / pmax(pj * (1 - pj), 1e-4)
      tcc <- tcc + pj
    }
    nirt_info <- list(
      bandwidth = h,
      n_cal = N_cal,
      ci_lo = ci_lo,
      ci_hi = ci_hi
    )
  } else {
    # 1PL, 2PL, 3PL, 4PL
    item_prob <- matrix(0, nrow = M, ncol = J)
    colnames(item_prob) <- paste0("Item_", seq_len(J))
    for (j in seq_len(J)) {
      p0 <- stats::plogis(a[[j]] * (theta - b[[j]]))
      pj <- c_vec[[j]] + (d_vec[[j]] - c_vec[[j]]) * p0
      pj <- pmin(pmax(pj, 1e-12), 1 - 1e-12)
      dpj <- a[[j]] * (d_vec[[j]] - c_vec[[j]]) * p0 * (1 - p0)
      item_prob[, j] <- pj
      iif[, j] <- (dpj^2) / (pj * (1 - pj))
      tcc <- tcc + pj
    }
  }

  tif <- rowSums(iif)
  sem <- 1 / sqrt(pmax(tif, 1e-10))

  if (identical(model, "MIRT")) {
    marg_rel <- mirt_info$marginal_reliability_2d
    peak_tif <- max(mirt_info$tif_2d)
    min_sem_val <- min(mirt_info$sem_2d)
    peak_idx <- which.max(tif)
  } else {
    q_nodes <- seq(-4, 4, length.out = 61L)
    q_w <- stats::dnorm(q_nodes)
    q_w <- q_w / sum(q_w)
    tif_q <- stats::approx(theta, tif, xout = q_nodes, rule = 2)$y
    marg_rel <- sum(q_w * (tif_q / (tif_q + 1)))
    peak_idx <- which.max(tif)
    peak_tif <- tif[[peak_idx]]
    min_sem_val <- min(sem)
  }

  list(
    model = model,
    n_items = J,
    categories = K,
    a = a,
    b = b,
    c = c_vec,
    d = d_vec,
    thresholds = thr_mat,
    theta = theta,
    item_prob = item_prob,
    iif = iif,
    tif = tif,
    sem = sem,
    tcc = tcc,
    marginal_reliability = marg_rel,
    peak_theta = theta[[peak_idx]],
    peak_tif = peak_tif,
    min_sem = min_sem_val,
    nrm = nrm_info,
    mirt = mirt_info,
    nirt = nirt_info
  )
}

#' @rdname irt_information_summary
#' @export
plot_irt_curves <- function(model = c("2PL", "1PL", "3PL", "4PL", "GRM", "PCM", "RSM", "NRM", "MIRT", "NIRT"),
                            a = c(0.8, 1.1, 1.4, 1.7, 2.0),
                            b = c(-1.5, -0.75, 0.0, 0.75, 1.5),
                            c = 0.20,
                            d = 0.92,
                            thresholds = NULL,
                            categories = 5L,
                            a2 = NULL,
                            bandwidth = 0.45,
                            type = c("all", "icc", "iif", "tif_sem", "tcc"),
                            item = 1L,
                            theta = seq(-4, 4, length.out = 201L),
                            path = NULL,
                            width = 980,
                            height = 720) {
  model <- match.arg(model)
  type <- match.arg(type)
  info <- irt_information_summary(
    model = model, a = a, b = b, c = c, d = d,
    thresholds = thresholds, categories = categories,
    a2 = a2, bandwidth = bandwidth, theta = theta
  )

  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height, res = 110)
    on.exit(grDevices::dev.off(), add = TRUE)
  } else {
    old_par <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old_par), add = TRUE)
  }

  pal <- c("#8A1120", "#1D4E89", "#2F855A", "#B7791F", "#6B46C1", "#008080", "#C05621", "#2D3748")
  J <- info$n_items
  th <- info$theta
  item_idx <- max(1L, min(J, as.integer(item)[1L]))
  if (is.na(item_idx)) item_idx <- 1L
  is_poly <- model %in% c("GRM", "PCM", "RSM", "NRM")

  heat_cols <- grDevices::colorRampPalette(c("#F8FAFC", "#DBEAFE", "#93C5FD", "#3B82F6", "#1D4E89"))(24L)
  info_cols <- grDevices::colorRampPalette(c("#F8FAFC", "#FCE7F3", "#F9A8D4", "#E11D48", "#8A1120"))(24L)

  draw_icc <- function(compact = FALSE) {
    graphics::par(mar = if (compact) c(3.8, 4.0, 2.9, 1.0) else c(4.5, 4.6, 3.8, 1.5))

    if (identical(model, "MIRT")) {
      mi <- info$mirt
      z <- mi$prob_2d[[item_idx]]
      ttl <- if (compact) {
        sprintf("MIRT 2D Surface (Item %d)", item_idx)
      } else {
        sprintf("MIRT 2D Item Probability Contour: Item %d (MDISC = %.2f)", item_idx, mi$mdisc[[item_idx]])
      }
      graphics::image(
        mi$theta1, mi$theta2, z, col = heat_cols, zlim = c(0, 1),
        xlab = expression(theta[1]), ylab = expression(theta[2]),
        main = ttl, cex.main = if (compact) 0.90 else 1.05
      )
      graphics::contour(mi$theta1, mi$theta2, z, levels = seq(0.1, 0.9, by = 0.2), add = TRUE, col = "#1E293B", lwd = 1.2, labcex = if (compact) 0.65 else 0.80)
      graphics::arrows(
        0, 0, mi$a1[[item_idx]], mi$a2[[item_idx]],
        length = 0.08, col = "#8A1120", lwd = 2.2
      )
      return(invisible(NULL))
    }

    if (identical(model, "NIRT")) {
      ni <- info$nirt
      show_j <- seq_len(min(J, 6L))
      cols <- rep(pal, length.out = length(show_j))
      ttl <- if (compact) {
        sprintf("NIRT Kernel ICCs (h = %.2f)", ni$bandwidth)
      } else {
        sprintf("Nonparametric Kernel-Smoothed ICCs (h = %.2f; 95%% CI on Item %d)", ni$bandwidth, item_idx)
      }
      graphics::plot(
        range(th), c(0, 1), type = "n",
        xlab = expression(theta ~ "(Latent Trait)"),
        ylab = expression(hat(P)(Y == 1 ~ "|" ~ theta)),
        main = ttl, cex.main = if (compact) 0.90 else 1.05
      )
      graphics::grid(col = "#D6DBE5", lty = 3)
      graphics::polygon(
        c(th, rev(th)),
        c(ni$ci_lo[, item_idx], rev(ni$ci_hi[, item_idx])),
        col = grDevices::adjustcolor("#8A1120", 0.18), border = NA
      )
      for (idx in seq_along(show_j)) {
        j <- show_j[[idx]]
        graphics::lines(th, info$item_prob[, j], col = cols[[idx]], lwd = if (j == item_idx) 2.5 else 1.7)
      }
      graphics::legend(
        "topleft",
        legend = c(sprintf("Item %d (95%% CI)", item_idx), if (J > 1L) "Other items (kernel)" else NULL),
        col = c("#8A1120", if (J > 1L) "#1D4E89" else NULL),
        lwd = c(2.5, if (J > 1L) 1.7 else NULL),
        bty = "n", cex = if (compact) 0.66 else 0.80
      )
      return(invisible(NULL))
    }

    if (is_poly) {
      pmat <- info$item_prob[[item_idx]]
      K <- ncol(pmat)
      cols <- rep(pal, length.out = K)
      ttl <- if (compact) {
        paste0(model, " CRCs (Item ", item_idx, ")")
      } else {
        paste0(model, " Category Response Curves: Item ", item_idx, " (a = ", format(round(info$a[[item_idx]], 2), trim = TRUE), ")")
      }
      graphics::plot(
        range(th), c(0, 1), type = "n",
        xlab = expression(theta ~ "(Latent Trait)"),
        ylab = "Category Probability P(Y = k | theta)",
        main = ttl, cex.main = if (compact) 0.90 else 1.05
      )
      graphics::grid(col = "#D6DBE5", lty = 3)
      for (k in seq_len(K)) {
        graphics::lines(th, pmat[, k], col = cols[[k]], lwd = 2.1)
      }
      leg_labels <- if (identical(model, "NRM")) {
        c(paste("Opt", seq_len(K - 1L)), paste0("Opt ", K, " (Key)"))
      } else {
        paste("Cat", seq_len(K))
      }
      graphics::legend(
        "topright",
        legend = leg_labels,
        col = cols, lwd = 2.1, bty = "n", cex = if (compact) 0.68 else 0.80
      )
      return(invisible(NULL))
    }

    show_j <- seq_len(min(J, 8L))
    cols <- rep(pal, length.out = length(show_j))
    ttl <- if (compact) {
      paste0(model, " ICCs (", J, " items)")
    } else {
      paste0(model, " Item Characteristic Curves (", J, " items)")
    }
    graphics::plot(
      range(th), c(0, 1), type = "n",
      xlab = expression(theta ~ "(Latent Trait)"),
      ylab = expression(P(Y == 1 ~ "|" ~ theta)),
      main = ttl, cex.main = if (compact) 0.90 else 1.05
    )
    graphics::grid(col = "#D6DBE5", lty = 3)
    if (model %in% c("3PL", "4PL") && any(info$c > 0)) {
      graphics::abline(h = mean(info$c), col = "#64748B", lty = 3, lwd = 1.4)
    }
    if (identical(model, "4PL") && any(info$d < 1)) {
      graphics::abline(h = mean(info$d), col = "#6B46C1", lty = 3, lwd = 1.5)
    }
    graphics::abline(h = 0.5, col = "#CBD5E1", lty = 2)
    for (idx in seq_along(show_j)) {
      j <- show_j[[idx]]
      graphics::lines(th, info$item_prob[, j], col = cols[[idx]], lwd = 2.0)
    }
    leg_txt <- vapply(show_j, function(j) {
      if (compact) {
        sprintf("I%d (a=%.1f, b=%.1f)", j, info$a[[j]], info$b[[j]])
      } else if (identical(model, "4PL")) {
        sprintf("Item %d (a=%.1f, b=%.1f, c=%.2f, d=%.2f)", j, info$a[[j]], info$b[[j]], info$c[[j]], info$d[[j]])
      } else if (identical(model, "3PL")) {
        sprintf("Item %d (a=%.1f, b=%.1f, c=%.2f)", j, info$a[[j]], info$b[[j]], info$c[[j]])
      } else {
        sprintf("Item %d (a=%.1f, b=%.1f)", j, info$a[[j]], info$b[[j]])
      }
    }, character(1L))
    graphics::legend(
      "topleft",
      legend = leg_txt,
      col = cols, lwd = 2.0, bty = "n", cex = if (compact) 0.60 else 0.76
    )
  }

  draw_iif <- function(compact = FALSE) {
    graphics::par(mar = if (compact) c(3.8, 4.0, 2.9, 1.0) else c(4.5, 4.6, 3.8, 1.5))

    if (identical(model, "MIRT")) {
      mi <- info$mirt
      lim <- max(2.6, max(abs(c(mi$a1, mi$a2, mi$mdiff))) * 1.15)
      ttl <- if (compact) "MIRT MDISC Vector Biplot" else "MIRT Item Discrimination Vectors (MDISC & Direction)"
      graphics::plot(
        c(-lim, lim), c(-lim, lim), type = "n", asp = 1,
        xlab = expression(theta[1] ~ "Loading (" * a[j1] * ")"),
        ylab = expression(theta[2] ~ "Loading (" * a[j2] * ")"),
        main = ttl, cex.main = if (compact) 0.90 else 1.05
      )
      graphics::grid(col = "#D6DBE5", lty = 3)
      graphics::abline(h = 0, v = 0, col = "#94A3B8", lty = 2)
      cols <- rep(pal, length.out = J)
      for (j in seq_len(J)) {
        ux <- mi$a1[[j]] / max(mi$mdisc[[j]], 1e-8)
        uy <- mi$a2[[j]] / max(mi$mdisc[[j]], 1e-8)
        x0 <- mi$mdiff[[j]] * ux * 0.45
        y0 <- mi$mdiff[[j]] * uy * 0.45
        x1 <- x0 + mi$a1[[j]] * 0.85
        y1 <- y0 + mi$a2[[j]] * 0.85
        graphics::arrows(x0, y0, x1, y1, length = 0.075, col = cols[[j]], lwd = 2.1)
        graphics::text(x1, y1, labels = paste0("I", j), pos = 3, cex = if (compact) 0.70 else 0.82, col = cols[[j]], font = 2)
      }
      return(invisible(NULL))
    }

    show_j <- seq_len(min(J, 8L))
    cols <- rep(pal, length.out = length(show_j))
    ymax <- max(info$iif[, show_j, drop = FALSE], 0.25, na.rm = TRUE) * 1.12
    ttl <- if (compact) paste0(model, " Item Information (IIF)") else paste0(model, " Item Information Functions (IIF)")
    graphics::plot(
      range(th), c(0, ymax), type = "n",
      xlab = expression(theta ~ "(Latent Trait)"),
      ylab = expression("Item Information " ~ I[j](theta)),
      main = ttl, cex.main = if (compact) 0.90 else 1.05
    )
    graphics::grid(col = "#D6DBE5", lty = 3)
    for (idx in seq_along(show_j)) {
      j <- show_j[[idx]]
      graphics::lines(th, info$iif[, j], col = cols[[idx]], lwd = 2.0)
    }
    graphics::legend(
      "topright",
      legend = paste0("Item ", show_j),
      col = cols, lwd = 2.0, bty = "n", cex = if (compact) 0.66 else 0.80
    )
  }

  draw_tif_sem <- function(compact = FALSE) {
    if (identical(model, "MIRT")) {
      graphics::par(mar = if (compact) c(3.8, 4.0, 3.1, 1.0) else c(4.5, 4.6, 4.1, 1.5))
      mi <- info$mirt
      ttl <- if (compact) "MIRT 2D Test Info (TIF)" else "MIRT 2D Test Information Surface & Per-Dim SEM"
      graphics::image(
        mi$theta1, mi$theta2, mi$tif_2d, col = info_cols,
        xlab = expression(theta[1]), ylab = expression(theta[2]),
        main = ttl, cex.main = if (compact) 0.90 else 1.05
      )
      graphics::contour(mi$theta1, mi$theta2, mi$tif_2d, nlevels = 7L, add = TRUE, col = "#1E293B", lwd = 1.2, labcex = if (compact) 0.65 else 0.80)
      sub_lbl <- sprintf("2D Rel = %.3f  \u00b7  Min SEM = %.2f  \u00b7  Peak TIF = %.2f", info$marginal_reliability, info$min_sem, info$peak_tif)
      graphics::mtext(sub_lbl, side = 3, line = 0.2, cex = if (compact) 0.66 else 0.80, col = "#4A5264")
      return(invisible(NULL))
    }

    graphics::par(mar = if (compact) c(3.8, 3.9, 3.1, 3.8) else c(4.5, 4.6, 4.1, 4.6))
    ymax_tif <- max(info$tif, 0.5, na.rm = TRUE) * 1.18
    ttl <- if (compact) paste0(model, " Test Info (TIF) & SEM") else paste0(model, " Test Information & Standard Error of Measurement")
    graphics::plot(
      th, info$tif, type = "l", col = "#1D4E89", lwd = 2.4,
      ylim = c(0, ymax_tif),
      xlab = expression(theta ~ "(Latent Trait)"),
      ylab = "Test Information I(theta)",
      main = ttl, cex.main = if (compact) 0.90 else 1.05
    )
    graphics::grid(col = "#D6DBE5", lty = 3)
    sub_lbl <- if (compact) {
      sprintf("Rel = %.2f  \u00b7  Min SEM = %.2f", info$marginal_reliability, info$min_sem)
    } else {
      sprintf("Marginal reliability = %.3f  \u00b7  Min SEM = %.2f at theta = %.2f", info$marginal_reliability, info$min_sem, info$peak_theta)
    }
    graphics::mtext(sub_lbl, side = 3, line = 0.2, cex = if (compact) 0.66 else 0.80, col = "#4A5264")
    sem_cap <- pmin(info$sem, max(1.5, min(3.5, stats::quantile(info$sem, 0.92, na.rm = TRUE) * 1.15)))
    ymax_sem <- max(sem_cap, 0.6, na.rm = TRUE) * 1.15
    graphics::par(new = TRUE)
    graphics::plot(
      th, sem_cap, type = "l", col = "#C92438", lwd = 2.2, lty = 2,
      ylim = c(0, ymax_sem), axes = FALSE, xlab = "", ylab = ""
    )
    graphics::axis(4, col.axis = "#C92438", col = "#C92438")
    graphics::mtext(
      if (compact) "SEM(theta)" else "Standard Error of Measurement SEM(theta)",
      side = 4, line = if (compact) 2.3 else 2.7, col = "#C92438", cex = if (compact) 0.75 else 0.88
    )
    graphics::legend(
      "top",
      legend = if (compact) c("TIF", "SEM") else c("Test Information (TIF)", "Standard Error (SEM)"),
      col = c("#1D4E89", "#C92438"), lty = c(1, 2), lwd = c(2.4, 2.2),
      bty = "n", horiz = TRUE, cex = if (compact) 0.68 else 0.82
    )
  }

  draw_tcc <- function(compact = FALSE) {
    graphics::par(mar = if (compact) c(3.8, 4.0, 2.9, 1.0) else c(4.5, 4.6, 3.8, 1.5))

    if (identical(model, "MIRT")) {
      mi <- info$mirt
      ttl <- if (compact) "MIRT 2D Expected Score" else "MIRT 2D Test Characteristic Surface E[X | theta_1, theta_2]"
      graphics::image(
        mi$theta1, mi$theta2, mi$tcc_2d, col = heat_cols, zlim = c(0, J),
        xlab = expression(theta[1]), ylab = expression(theta[2]),
        main = ttl, cex.main = if (compact) 0.90 else 1.05
      )
      graphics::contour(mi$theta1, mi$theta2, mi$tcc_2d, nlevels = 6L, add = TRUE, col = "#1E293B", lwd = 1.2, labcex = if (compact) 0.65 else 0.80)
      return(invisible(NULL))
    }

    max_score <- if (model %in% c("GRM", "PCM", "RSM")) J * (info$categories - 1L) else J
    ylab_txt <- if (identical(model, "NRM")) "Expected Keyed Correct E[X_key | theta]" else "Expected Total Score E[X | theta]"
    ttl <- if (compact) paste0(model, " Test Curve (TCC)") else paste0(model, " Test Characteristic Curve (TCC)")
    graphics::plot(
      th, info$tcc, type = "l", col = "#2F855A", lwd = 2.5,
      ylim = c(0, max_score),
      xlab = expression(theta ~ "(Latent Trait)"),
      ylab = ylab_txt,
      main = ttl, cex.main = if (compact) 0.90 else 1.05
    )
    graphics::grid(col = "#D6DBE5", lty = 3)
    if (model %in% c("3PL", "4PL") && sum(info$c) > 0) {
      graphics::abline(h = sum(info$c), col = "#64748B", lty = 3, lwd = 1.4)
    }
    if (identical(model, "4PL") && any(info$d < 1)) {
      graphics::abline(h = sum(info$d), col = "#6B46C1", lty = 3, lwd = 1.5)
      graphics::mtext(
        sprintf("Floor = %.2f  \u00b7  Slipping ceiling = %.2f / %d", sum(info$c), sum(info$d), J),
        side = 3, line = 0.2, cex = if (compact) 0.64 else 0.78, col = "#4A5264"
      )
    } else if (identical(model, "3PL") && sum(info$c) > 0) {
      graphics::mtext(
        sprintf("Guessing floor = %.2f pts", sum(info$c)),
        side = 3, line = 0.2, cex = if (compact) 0.66 else 0.80, col = "#4A5264"
      )
    }
  }

  if (identical(type, "all")) {
    graphics::par(mfrow = c(2L, 2L))
    draw_icc(compact = TRUE)
    draw_iif(compact = TRUE)
    draw_tif_sem(compact = TRUE)
    draw_tcc(compact = TRUE)
  } else if (identical(type, "icc")) {
    draw_icc(compact = FALSE)
  } else if (identical(type, "iif")) {
    draw_iif(compact = FALSE)
  } else if (identical(type, "tif_sem")) {
    draw_tif_sem(compact = FALSE)
  } else {
    draw_tcc(compact = FALSE)
  }

  invisible(path)
}

# ---- Built-in 10-model IRT MML-EM / kernel simulation preset ----

custom_preset_irt_models <- function() {
  conditions <- list(
    n = c(250L, 600L),
    irt_model = c("1PL", "2PL", "3PL", "GRM")
  )

  generate <- function(condition) {
    n <- as.integer(condition$n)
    mod <- as.character(condition$irt_model)
    J <- 6L
    K <- 5L
    a_base <- c(0.85, 1.05, 1.25, 1.45, 1.65, 1.85)
    b_base <- seq(-1.4, 1.4, length.out = J)

    if (identical(mod, "MIRT")) {
      angles <- seq(pi / 15, pi / 2 - pi / 15, length.out = J)
      a1 <- a_base * cos(angles)
      a2 <- a_base * sin(angles)
      d_int <- -a_base * b_base
      th1 <- stats::rnorm(n)
      th2 <- stats::rnorm(n)
      Y <- matrix(0L, nrow = n, ncol = J)
      for (j in seq_len(J)) {
        pj <- stats::plogis(a1[[j]] * th1 + a2[[j]] * th2 + d_int[[j]])
        Y[, j] <- as.integer(stats::runif(n) < pj)
      }
      colnames(Y) <- paste0("y", seq_len(J))
      return(list(Y = Y, theta = cbind(th1, th2), model = mod, categories = 2L, a_true = a_base, a1_true = a1, a2_true = a2, b_true = b_base, c_true = rep(0, J), d_true = rep(1, J)))
    }

    theta <- stats::rnorm(n)
    if (mod %in% c("GRM", "PCM", "RSM", "NRM")) {
      offs <- seq(-1.2, 1.2, length.out = K - 1L)
      Y <- matrix(0L, nrow = n, ncol = J)
      if (identical(mod, "GRM")) {
        for (j in seq_len(J)) {
          u <- stats::runif(n)
          score <- rep(1L, n)
          for (k in seq_len(K - 1L)) {
            pk <- stats::plogis(a_base[[j]] * (theta - (b_base[[j]] + offs[[k]])))
            score <- score + as.integer(u < pk)
          }
          Y[, j] <- score
        }
        a_ret <- a_base
      } else if (mod %in% c("PCM", "RSM")) {
        a_use <- rep(a_base[[1L]], J)
        spread_j <- if (identical(mod, "PCM")) seq(0.75, 1.25, length.out = J) else rep(1, J)
        for (j in seq_len(J)) {
          steps_j <- b_base[[j]] + spread_j[[j]] * offs
          eta <- matrix(0, nrow = n, ncol = K)
          for (m in seq_len(K - 1L)) eta[, m + 1L] <- eta[, m] + a_use[[j]] * (theta - steps_j[[m]])
          eta <- eta - apply(eta, 1L, max)
          ep <- exp(eta)
          pr <- ep / rowSums(ep)
          u <- stats::runif(n)
          cp <- t(apply(pr, 1L, cumsum))
          Y[, j] <- rowSums(cp < u) + 1L
        }
        a_ret <- a_use
      } else {
        # NRM
        s_k <- seq(-1, 1, length.out = K)
        mid_b <- 0.35 * (1 - s_k^2); mid_b <- mid_b - mean(mid_b)
        for (j in seq_len(J)) {
          ajk <- a_base[[j]] * s_k
          cjk <- -ajk * b_base[[j]] + mid_b
          eta <- outer(theta, ajk, "*") + matrix(cjk, nrow = n, ncol = K, byrow = TRUE)
          eta <- eta - apply(eta, 1L, max)
          ep <- exp(eta)
          pr <- ep / rowSums(ep)
          u <- stats::runif(n)
          cp <- t(apply(pr, 1L, cumsum))
          Y[, j] <- rowSums(cp < u) + 1L
        }
        a_ret <- a_base
      }
      colnames(Y) <- paste0("y", seq_len(J))
      return(list(Y = Y, theta = theta, model = mod, categories = K, a_true = a_ret, b_true = b_base, c_true = rep(0, J), d_true = rep(1, J)))
    }

    a_use <- if (identical(mod, "1PL")) rep(1.2, J) else a_base
    c_use <- if (mod %in% c("3PL", "4PL")) rep(0.20, J) else rep(0, J)
    d_use <- if (identical(mod, "4PL")) rep(0.92, J) else rep(1, J)
    Y <- matrix(0L, nrow = n, ncol = J)
    for (j in seq_len(J)) {
      pj <- c_use[[j]] + (d_use[[j]] - c_use[[j]]) * stats::plogis(a_use[[j]] * (theta - b_base[[j]]))
      if (identical(mod, "NIRT") && j == 1L) {
        pj <- pmin(pmax(pj - 0.18 * exp(-((theta - 1.9)^2) / 0.65), 0.02), 0.98)
      }
      Y[, j] <- as.integer(stats::runif(n) < pj)
    }
    colnames(Y) <- paste0("y", seq_len(J))
    list(Y = Y, theta = theta, model = mod, categories = 2L, a_true = a_use, b_true = b_base, c_true = c_use, d_true = d_use)
  }

  analyze <- function(data, condition) {
    Y <- as.matrix(data$Y)
    mod <- as.character(data$model)
    n <- nrow(Y)
    J <- ncol(Y)
    K <- as.integer(data$categories)
    row_seq <- seq_len(n)

    # 1. MIRT: fast vectorized 2D 7x7 MML-EM recovery with exact analytical gradients
    if (identical(mod, "MIRT")) {
      th_true <- as.matrix(data$theta)
      q1 <- seq(-2.6, 2.6, length.out = 7L)
      w1 <- stats::dnorm(q1); w1 <- w1 / sum(w1)
      G <- expand.grid(t1 = q1, t2 = q1)
      W <- as.numeric(outer(w1, w1, "*"))
      log_W <- log(W)
      t1_g <- G$t1
      t2_g <- G$t2
      Q <- nrow(G)
      angles <- seq(pi / 15, pi / 2 - pi / 15, length.out = J)
      a1_hat <- 1.1 * cos(angles)
      a2_hat <- 1.1 * sin(angles)
      p_obs <- pmin(pmax(colMeans(Y), 0.03), 0.97)
      d_hat <- stats::qlogis(p_obs)
      for (iter in seq_len(8L)) {
        a1_prev <- a1_hat
        P_mat <- matrix(0, nrow = J, ncol = Q)
        for (j in seq_len(J)) {
          P_mat[j, ] <- pmin(pmax(stats::plogis(a1_hat[[j]] * t1_g + a2_hat[[j]] * t2_g + d_hat[[j]]), 1e-12), 1 - 1e-12)
        }
        lp1 <- log(P_mat)
        lp0 <- log(1 - P_mat)
        base_q <- log_W + colSums(lp0)
        logL <- Y %*% (lp1 - lp0) + matrix(base_q, nrow = n, ncol = Q, byrow = TRUE)
        mx <- logL[cbind(row_seq, max.col(logL, ties.method = "first"))]
        post <- exp(logL - mx)
        post <- post / rowSums(post)
        Nk <- colSums(post)
        r_mat <- crossprod(post, Y)
        for (j in seq_len(J)) {
          rk <- r_mat[, j]
          nll_j <- function(par) {
            pj <- pmin(pmax(stats::plogis(par[1L] * t1_g + par[2L] * t2_g + par[3L]), 1e-12), 1 - 1e-12)
            -sum(rk * log(pj) + (Nk - rk) * log(1 - pj)) + 0.02 * (par[1L]^2 + par[2L]^2)
          }
          gr_j <- function(par) {
            pj <- pmin(pmax(stats::plogis(par[1L] * t1_g + par[2L] * t2_g + par[3L]), 1e-12), 1 - 1e-12)
            diff_r <- Nk * pj - rk
            c(sum(diff_r * t1_g) + 0.04 * par[1L], sum(diff_r * t2_g) + 0.04 * par[2L], sum(diff_r))
          }
          opt <- tryCatch(stats::optim(c(a1_hat[[j]], a2_hat[[j]], d_hat[[j]]), nll_j, gr = gr_j, method = "BFGS", control = list(maxit = 18L)), error = function(e) NULL)
          if (!is.null(opt) && is.finite(opt$value)) {
            a1_hat[[j]] <- max(0.05, opt$par[1L])
            a2_hat[[j]] <- max(0.05, opt$par[2L])
            d_hat[[j]] <- opt$par[3L]
          }
        }
        if (iter >= 3L && max(abs(a1_hat - a1_prev)) < 2e-3) break
      }
      mdisc_hat <- sqrt(a1_hat^2 + a2_hat^2)
      b_hat <- -d_hat / pmax(mdisc_hat, 1e-6)
      th1_eap <- as.numeric(post %*% t1_g)
      th2_eap <- as.numeric(post %*% t2_g)
      th_rmse <- sqrt(0.5 * (mean((th1_eap - th_true[, 1L])^2) + mean((th2_eap - th_true[, 2L])^2)))
      info_hat <- mcsimr::irt_information_summary(model = "MIRT", a = a1_hat, a2 = a2_hat, b = b_hat)
      ests <- c(mean(mdisc_hat), mean(b_hat), info_hat$marginal_reliability, mean(info_hat$mirt$sem_2d), th_rmse)
      return(data.frame(
        term = c("mean_a", "mean_b", "marginal_reliability", "mean_sem", "theta_rmse"),
        estimate = ests,
        converged = rep(all(is.finite(ests)), 5L),
        stringsAsFactors = FALSE
      ))
    }

    theta_true <- as.numeric(data$theta)

    # 2. NIRT: fast rank-based Gaussian kernel-smoothed nonparametric IRT
    if (identical(mod, "NIRT")) {
      h <- 0.45
      tot_sc <- rowSums(Y)
      ranks <- rank(tot_sc, ties.method = "average")
      th_hat <- stats::qnorm(ranks / (n + 1))
      grid <- seq(-3.2, 3.2, length.out = 65L)
      W <- stats::dnorm(outer(grid, th_hat, "-") / h)
      W <- W / pmax(rowSums(W), 1e-12)
      P_hat <- pmin(pmax(W %*% Y, 1e-4), 1 - 1e-4)
      iif_mat <- matrix(0, nrow = length(grid), ncol = J)
      a_approx <- numeric(J)
      b_approx <- numeric(J)
      for (j in seq_len(J)) {
        pj <- P_hat[, j]
        dp <- c((pj[2L] - pj[1L]) / (grid[2L] - grid[1L]),
                (pj[3:length(grid)] - pj[1:(length(grid) - 2L)]) / (grid[3:length(grid)] - grid[1:(length(grid) - 2L)]),
                (pj[length(grid)] - pj[length(grid) - 1L]) / (grid[length(grid)] - grid[length(grid) - 1L]))
        iif_mat[, j] <- (dp^2) / pmax(pj * (1 - pj), 1e-4)
        a_approx[[j]] <- max(0.1, 4 * max(dp))
        b_approx[[j]] <- grid[which.min(abs(pj - 0.5))]
      }
      tif <- rowSums(iif_mat)
      sem <- 1 / sqrt(pmax(tif, 1e-10))
      qw <- stats::dnorm(grid); qw <- qw / sum(qw)
      mrel <- sum(qw * (tif / (tif + 1)))
      ests <- c(mean(a_approx), mean(b_approx), mrel, mean(sem[abs(grid) <= 2]), sqrt(mean((th_hat - theta_true)^2)))
      return(data.frame(
        term = c("mean_a", "mean_b", "marginal_reliability", "mean_sem", "theta_rmse"),
        estimate = ests,
        converged = rep(all(is.finite(ests)), 5L),
        stringsAsFactors = FALSE
      ))
    }

    nodes <- seq(-3.5, 3.5, length.out = 15L)
    w <- stats::dnorm(nodes)
    w <- w / sum(w)
    log_w <- log(w)
    Q <- length(nodes)

    # 3. Polytomous models: GRM, PCM, RSM, NRM (precomputed one-hot Z_list + vectorized E-step)
    if (mod %in% c("GRM", "PCM", "RSM", "NRM")) {
      Z_list <- lapply(seq_len(J), function(j) {
        Z <- matrix(0, nrow = n, ncol = K)
        Z[cbind(row_seq, Y[, j])] <- 1
        Z
      })
    }

    if (identical(mod, "GRM")) {
      a_hat <- rep(1.2, J)
      thr_hat <- matrix(0, nrow = J, ncol = K - 1L)
      for (j in seq_len(J)) {
        cp <- cumsum(colSums(Z_list[[j]])) / n
        cp <- pmin(pmax(cp[-K], 0.02), 0.98)
        thr_hat[j, ] <- stats::qlogis(cp) / 1.2
      }
      grm_probs <- function(aj, tj) {
        ps <- matrix(0, nrow = Q, ncol = K + 1L)
        ps[, 1L] <- 1; ps[, K + 1L] <- 0
        for (k in seq_len(K - 1L)) ps[, k + 1L] <- stats::plogis(aj * (nodes - tj[[k]]))
        pmax(ps[, seq_len(K), drop = FALSE] - ps[, seq.int(2L, K + 1L), drop = FALSE], 1e-12)
      }
      for (iter in seq_len(10L)) {
        a_prev <- a_hat
        logL <- matrix(log_w, nrow = n, ncol = Q, byrow = TRUE)
        for (j in seq_len(J)) {
          lp_t <- t(log(grm_probs(a_hat[[j]], thr_hat[j, ])))
          logL <- logL + lp_t[Y[, j], , drop = FALSE]
        }
        mx <- logL[cbind(row_seq, max.col(logL, ties.method = "first"))]
        post <- exp(logL - mx); post <- post / rowSums(post)
        for (j in seq_len(J)) {
          Nqc <- crossprod(post, Z_list[[j]])
          unpack <- function(par) {
            aj <- exp(pmin(pmax(par[1L], -2.5), 2.0))
            exp_d <- exp(pmin(pmax(par[3:K], -5), 2.5))
            tj <- cumsum(c(par[2L], exp_d))
            list(aj = aj, tj = tj, exp_d = exp_d)
          }
          nll_j <- function(par) {
            u <- unpack(par)
            -sum(Nqc * log(grm_probs(u$aj, u$tj)))
          }
          gr_j <- function(par) {
            u <- unpack(par)
            aj <- u$aj; tj <- u$tj
            ps <- matrix(0, nrow = Q, ncol = K + 1L)
            ps[, 1L] <- 1; ps[, K + 1L] <- 0
            for (k in seq_len(K - 1L)) ps[, k + 1L] <- stats::plogis(aj * (nodes - tj[[k]]))
            pm <- pmax(ps[, seq_len(K), drop = FALSE] - ps[, seq.int(2L, K + 1L), drop = FALSE], 1e-12)
            r_mat <- Nqc / pm
            ps_mid <- ps[, 2:K, drop = FALSE]
            g_mat <- (r_mat[, seq_len(K - 1L), drop = FALSE] - r_mat[, seq.int(2L, K), drop = FALSE]) * ps_mid * (1 - ps_mid)
            diff_th <- outer(nodes, tj, "-")
            g_a <- aj * sum(g_mat * diff_th)
            G_k <- -aj * colSums(g_mat)
            rev_cs <- rev(cumsum(rev(G_k)))
            c(g_a, rev_cs[1L], u$exp_d * rev_cs[-1L])
          }
          init <- c(log(max(a_hat[[j]], 0.1)), thr_hat[j, 1L], log(pmax(diff(thr_hat[j, ]), 0.05)))
          opt <- tryCatch(stats::optim(init, nll_j, gr = gr_j, method = "BFGS", control = list(maxit = 18L)), error = function(e) NULL)
          if (!is.null(opt) && is.finite(opt$value)) {
            u <- unpack(opt$par)
            a_hat[[j]] <- u$aj
            thr_hat[j, ] <- u$tj
          }
        }
        if (iter >= 4L && max(abs(a_hat - a_prev)) < 2e-3) break
      }
      theta_eap <- as.numeric(post %*% nodes)
      info_hat <- mcsimr::irt_information_summary(model = "GRM", a = a_hat, thresholds = thr_hat, categories = K)
      return(data.frame(
        term = c("mean_a", "mean_b", "marginal_reliability", "mean_sem", "theta_rmse"),
        estimate = c(mean(a_hat), mean(rowMeans(thr_hat)), info_hat$marginal_reliability, mean(info_hat$sem[abs(info_hat$theta) <= 2]), sqrt(mean((theta_eap - theta_true)^2))),
        converged = rep(all(is.finite(a_hat)), 5L),
        stringsAsFactors = FALSE
      ))
    }

    if (mod %in% c("PCM", "RSM")) {
      a_c <- 1.0
      b_hat <- numeric(J)
      tau_hat <- seq(-1.1, 1.1, length.out = K - 1L)
      step_mat <- outer(b_hat, tau_hat, "+")
      q_seq <- seq_len(Q)
      pcm_probs <- function(aj, sj) {
        eta <- matrix(0, nrow = Q, ncol = K)
        for (m in seq_len(K - 1L)) eta[, m + 1L] <- eta[, m] + aj * (nodes - sj[[m]])
        eta <- eta - eta[cbind(q_seq, max.col(eta, ties.method = "first"))]
        ep <- exp(eta)
        pmax(ep / rowSums(ep), 1e-12)
      }
      for (iter in seq_len(9L)) {
        a_prev <- a_c
        logL <- matrix(log_w, nrow = n, ncol = Q, byrow = TRUE)
        for (j in seq_len(J)) {
          lp_t <- t(log(pcm_probs(a_c, step_mat[j, ])))
          logL <- logL + lp_t[Y[, j], , drop = FALSE]
        }
        mx <- logL[cbind(row_seq, max.col(logL, ties.method = "first"))]
        post <- exp(logL - mx); post <- post / rowSums(post)
        N_list <- lapply(seq_len(J), function(j) crossprod(post, Z_list[[j]]))
        if (identical(mod, "RSM")) {
          nll_rsm <- function(par) {
            ac <- exp(pmin(pmax(par[1L], -2.5), 2.0))
            bv <- par[2:(J + 1L)]
            t_free <- par[(J + 2L):(J + K - 1L)]
            tv <- c(t_free, -sum(t_free))
            tot <- 0
            for (j in seq_len(J)) tot <- tot - sum(N_list[[j]] * log(pcm_probs(ac, bv[[j]] + tv)))
            tot
          }
          init <- c(log(max(a_c, 0.1)), b_hat, tau_hat[seq_len(K - 2L)])
          opt <- tryCatch(stats::optim(init, nll_rsm, method = "BFGS", control = list(maxit = 20L)), error = function(e) NULL)
          if (!is.null(opt) && is.finite(opt$value)) {
            a_c <- exp(pmin(pmax(opt$par[1L], -2.5), 2.0))
            b_hat <- opt$par[2:(J + 1L)]
            tf <- opt$par[(J + 2L):(J + K - 1L)]
            tau_hat <- c(tf, -sum(tf))
            step_mat <- outer(b_hat, tau_hat, "+")
          }
        } else {
          for (j in seq_len(J)) {
            nll_j <- function(par) -sum(N_list[[j]] * log(pcm_probs(a_c, par)))
            opt <- tryCatch(stats::optim(step_mat[j, ], nll_j, method = "BFGS", control = list(maxit = 16L)), error = function(e) NULL)
            if (!is.null(opt) && is.finite(opt$value)) step_mat[j, ] <- opt$par
          }
          nll_a <- function(la) {
            ac <- exp(pmin(pmax(la, -2.5), 2.0))
            tot <- 0
            for (j in seq_len(J)) tot <- tot - sum(N_list[[j]] * log(pcm_probs(ac, step_mat[j, ])))
            tot
          }
          opt_a <- tryCatch(stats::optimize(nll_a, interval = c(-2.0, 1.5)), error = function(e) NULL)
          if (!is.null(opt_a) && is.finite(opt_a$objective)) a_c <- exp(opt_a$minimum)
          b_hat <- rowMeans(step_mat)
        }
        if (iter >= 4L && abs(a_c - a_prev) < 2e-3) break
      }
      theta_eap <- as.numeric(post %*% nodes)
      info_hat <- mcsimr::irt_information_summary(model = mod, a = rep(a_c, J), b = b_hat, thresholds = step_mat, categories = K)
      return(data.frame(
        term = c("mean_a", "mean_b", "marginal_reliability", "mean_sem", "theta_rmse"),
        estimate = c(a_c, mean(b_hat), info_hat$marginal_reliability, mean(info_hat$sem[abs(info_hat$theta) <= 2]), sqrt(mean((theta_eap - theta_true)^2))),
        converged = rep(all(is.finite(c(a_c, b_hat))), 5L),
        stringsAsFactors = FALSE
      ))
    }

    if (identical(mod, "NRM")) {
      s_k <- seq(-1, 1, length.out = K)
      mid_b <- 0.35 * (1 - s_k^2); mid_b <- mid_b - mean(mid_b)
      a_hat <- rep(1.2, J)
      b_hat <- rep(0, J)
      q_seq <- seq_len(Q)
      nrm_probs <- function(aj, bj) {
        ajk <- aj * s_k
        cjk <- -ajk * bj + mid_b
        eta <- outer(nodes, ajk, "*") + matrix(cjk, nrow = Q, ncol = K, byrow = TRUE)
        eta <- eta - eta[cbind(q_seq, max.col(eta, ties.method = "first"))]
        ep <- exp(eta)
        pmax(ep / rowSums(ep), 1e-12)
      }
      for (iter in seq_len(10L)) {
        a_prev <- a_hat
        logL <- matrix(log_w, nrow = n, ncol = Q, byrow = TRUE)
        for (j in seq_len(J)) {
          lp_t <- t(log(nrm_probs(a_hat[[j]], b_hat[[j]])))
          logL <- logL + lp_t[Y[, j], , drop = FALSE]
        }
        mx <- logL[cbind(row_seq, max.col(logL, ties.method = "first"))]
        post <- exp(logL - mx); post <- post / rowSums(post)
        for (j in seq_len(J)) {
          Nqc <- crossprod(post, Z_list[[j]])
          Nq <- rowSums(Nqc)
          nll_j <- function(par) {
            aj <- exp(pmin(pmax(par[1L], -2.5), 2.0))
            -sum(Nqc * log(nrm_probs(aj, par[2L])))
          }
          gr_j <- function(par) {
            aj <- exp(pmin(pmax(par[1L], -2.5), 2.0))
            bj <- par[2L]
            pm <- nrm_probs(aj, bj)
            diff_c <- pm * Nq - Nqc
            s_diff <- as.numeric(diff_c %*% s_k)
            c(aj * sum(s_diff * (nodes - bj)), -aj * sum(s_diff))
          }
          opt <- tryCatch(stats::optim(c(log(max(a_hat[[j]], 0.1)), b_hat[[j]]), nll_j, gr = gr_j, method = "BFGS", control = list(maxit = 18L)), error = function(e) NULL)
          if (!is.null(opt) && is.finite(opt$value)) {
            a_hat[[j]] <- exp(pmin(pmax(opt$par[1L], -2.5), 2.0))
            b_hat[[j]] <- opt$par[2L]
          }
        }
        if (iter >= 4L && max(abs(a_hat - a_prev)) < 2e-3) break
      }
      theta_eap <- as.numeric(post %*% nodes)
      info_hat <- mcsimr::irt_information_summary(model = "NRM", a = a_hat, b = b_hat, categories = K)
      return(data.frame(
        term = c("mean_a", "mean_b", "marginal_reliability", "mean_sem", "theta_rmse"),
        estimate = c(mean(a_hat), mean(b_hat), info_hat$marginal_reliability, mean(info_hat$sem[abs(info_hat$theta) <= 2]), sqrt(mean((theta_eap - theta_true)^2))),
        converged = rep(all(is.finite(a_hat)), 5L),
        stringsAsFactors = FALSE
      ))
    }

    # 4. Dichotomous 1PL / 2PL / 3PL / 4PL MML-EM (single BLAS E-step + exact gradients)
    a_hat <- rep(1.2, J)
    p_obs <- pmin(pmax(colMeans(Y), 0.03), 0.97)
    b_hat <- -stats::qlogis(p_obs) / 1.2
    c_hat <- if (mod %in% c("3PL", "4PL")) rep(0.18, J) else rep(0, J)
    d_hat <- if (identical(mod, "4PL")) rep(0.92, J) else rep(1, J)

    for (iter in seq_len(12L)) {
      a_prev <- a_hat
      b_prev <- b_hat
      P_mat <- matrix(0, nrow = J, ncol = Q)
      for (j in seq_len(J)) {
        P_mat[j, ] <- pmin(pmax(c_hat[[j]] + (d_hat[[j]] - c_hat[[j]]) * stats::plogis(a_hat[[j]] * (nodes - b_hat[[j]])), 1e-12), 1 - 1e-12)
      }
      lp1 <- log(P_mat)
      lp0 <- log(1 - P_mat)
      base_q <- log_w + colSums(lp0)
      logL <- Y %*% (lp1 - lp0) + matrix(base_q, nrow = n, ncol = Q, byrow = TRUE)
      mx <- logL[cbind(row_seq, max.col(logL, ties.method = "first"))]
      post <- exp(logL - mx)
      post <- post / rowSums(post)
      Nk <- colSums(post)
      r_mat <- crossprod(post, Y)

      if (identical(mod, "1PL")) {
        nll_1pl <- function(par) {
          ac <- exp(pmin(pmax(par[1L], -2.5), 2.0))
          bv <- par[-1L]
          tot <- 0
          for (j in seq_len(J)) {
            pj <- pmin(pmax(stats::plogis(ac * (nodes - bv[[j]])), 1e-12), 1 - 1e-12)
            tot <- tot - sum(r_mat[, j] * log(pj) + (Nk - r_mat[, j]) * log(1 - pj))
          }
          tot
        }
        gr_1pl <- function(par) {
          ac <- exp(pmin(pmax(par[1L], -2.5), 2.0))
          bv <- par[-1L]
          g_a <- 0
          g_b <- numeric(J)
          for (j in seq_len(J)) {
            pj <- pmin(pmax(stats::plogis(ac * (nodes - bv[[j]])), 1e-12), 1 - 1e-12)
            er <- Nk * pj - r_mat[, j]
            g_a <- g_a + ac * sum(er * (nodes - bv[[j]]))
            g_b[j] <- -ac * sum(er)
          }
          c(g_a, g_b)
        }
        opt <- tryCatch(stats::optim(c(log(max(a_hat[[1L]], 0.1)), b_hat), nll_1pl, gr = gr_1pl, method = "BFGS", control = list(maxit = 20L)), error = function(e) NULL)
        if (!is.null(opt) && is.finite(opt$value)) {
          a_hat <- rep(exp(pmin(pmax(opt$par[1L], -2.5), 2.0)), J)
          b_hat <- opt$par[-1L]
        }
      } else {
        for (j in seq_len(J)) {
          rk <- r_mat[, j]
          if (identical(mod, "2PL")) {
            nll_j <- function(par) {
              aj <- exp(pmin(pmax(par[1L], -2.5), 2.0))
              pj <- pmin(pmax(stats::plogis(aj * (nodes - par[2L])), 1e-12), 1 - 1e-12)
              -sum(rk * log(pj) + (Nk - rk) * log(1 - pj))
            }
            gr_j <- function(par) {
              aj <- exp(pmin(pmax(par[1L], -2.5), 2.0))
              pj <- pmin(pmax(stats::plogis(aj * (nodes - par[2L])), 1e-12), 1 - 1e-12)
              er <- Nk * pj - rk
              c(aj * sum(er * (nodes - par[2L])), -aj * sum(er))
            }
            opt <- tryCatch(stats::optim(c(log(max(a_hat[[j]], 0.1)), b_hat[[j]]), nll_j, gr = gr_j, method = "BFGS", control = list(maxit = 18L)), error = function(e) NULL)
            if (!is.null(opt) && is.finite(opt$value)) {
              a_hat[[j]] <- exp(pmin(pmax(opt$par[1L], -2.5), 2.0))
              b_hat[[j]] <- opt$par[2L]
            }
          } else if (identical(mod, "3PL")) {
            nll_j <- function(par) {
              aj <- exp(pmin(pmax(par[1L], -2.5), 2.0))
              cj <- 0.45 * stats::plogis(par[3L])
              pj <- pmin(pmax(cj + (1 - cj) * stats::plogis(aj * (nodes - par[2L])), 1e-12), 1 - 1e-12)
              pen <- -(1 * log(max(cj, 1e-6)) + 7 * log(max(1 - cj, 1e-6)))
              -sum(rk * log(pj) + (Nk - rk) * log(1 - pj)) + pen
            }
            gr_j <- function(par) {
              aj <- exp(pmin(pmax(par[1L], -2.5), 2.0))
              sc <- stats::plogis(par[3L])
              cj <- 0.45 * sc
              p0 <- stats::plogis(aj * (nodes - par[2L]))
              pj <- pmin(pmax(cj + (1 - cj) * p0, 1e-12), 1 - 1e-12)
              wq <- (Nk * pj - rk) / (pj * (1 - pj))
              dp_dz <- (1 - cj) * p0 * (1 - p0)
              g_a <- aj * sum(wq * dp_dz * (nodes - par[2L]))
              g_b <- -aj * sum(wq * dp_dz)
              g_c <- (sum(wq * (1 - p0)) - 1 / max(cj, 1e-6) + 7 / max(1 - cj, 1e-6)) * (0.45 * sc * (1 - sc))
              c(g_a, g_b, g_c)
            }
            init_c <- stats::qlogis(min(max(c_hat[[j]] / 0.45, 0.05), 0.95))
            opt <- tryCatch(stats::optim(c(log(max(a_hat[[j]], 0.1)), b_hat[[j]], init_c), nll_j, gr = gr_j, method = "BFGS", control = list(maxit = 18L)), error = function(e) NULL)
            if (!is.null(opt) && is.finite(opt$value)) {
              a_hat[[j]] <- exp(pmin(pmax(opt$par[1L], -2.5), 2.0))
              b_hat[[j]] <- opt$par[2L]
              c_hat[[j]] <- 0.45 * stats::plogis(opt$par[3L])
            }
          } else {
            # 4PL: regularized lower c in (0, 0.45) and upper d in (0.55, 1.0)
            nll_j <- function(par) {
              aj <- exp(pmin(pmax(par[1L], -2.5), 2.0))
              cj <- 0.45 * stats::plogis(par[3L])
              dj <- 0.55 + 0.45 * stats::plogis(par[4L])
              pj <- pmin(pmax(cj + (dj - cj) * stats::plogis(aj * (nodes - par[2L])), 1e-12), 1 - 1e-12)
              pen_c <- -(1 * log(max(cj, 1e-6)) + 7 * log(max(1 - cj, 1e-6)))
              pen_d <- -(8 * log(max(dj, 1e-6)) + 1 * log(max(1 - dj, 1e-6)))
              -sum(rk * log(pj) + (Nk - rk) * log(1 - pj)) + pen_c + pen_d
            }
            gr_j <- function(par) {
              aj <- exp(pmin(pmax(par[1L], -2.5), 2.0))
              sc <- stats::plogis(par[3L])
              sd_p <- stats::plogis(par[4L])
              cj <- 0.45 * sc
              dj <- 0.55 + 0.45 * sd_p
              p0 <- stats::plogis(aj * (nodes - par[2L]))
              pj <- pmin(pmax(cj + (dj - cj) * p0, 1e-12), 1 - 1e-12)
              wq <- (Nk * pj - rk) / (pj * (1 - pj))
              dp_dz <- (dj - cj) * p0 * (1 - p0)
              g_a <- aj * sum(wq * dp_dz * (nodes - par[2L]))
              g_b <- -aj * sum(wq * dp_dz)
              g_c <- (sum(wq * (1 - p0)) - 1 / max(cj, 1e-6) + 7 / max(1 - cj, 1e-6)) * (0.45 * sc * (1 - sc))
              g_d <- (sum(wq * p0) - 8 / max(dj, 1e-6) + 1 / max(1 - dj, 1e-6)) * (0.45 * sd_p * (1 - sd_p))
              c(g_a, g_b, g_c, g_d)
            }
            init_c <- stats::qlogis(min(max(c_hat[[j]] / 0.45, 0.05), 0.95))
            init_d <- stats::qlogis(min(max((d_hat[[j]] - 0.55) / 0.45, 0.05), 0.95))
            opt <- tryCatch(stats::optim(c(log(max(a_hat[[j]], 0.1)), b_hat[[j]], init_c, init_d), nll_j, gr = gr_j, method = "BFGS", control = list(maxit = 18L)), error = function(e) NULL)
            if (!is.null(opt) && is.finite(opt$value)) {
              a_hat[[j]] <- exp(pmin(pmax(opt$par[1L], -2.5), 2.0))
              b_hat[[j]] <- opt$par[2L]
              c_hat[[j]] <- 0.45 * stats::plogis(opt$par[3L])
              d_hat[[j]] <- 0.55 + 0.45 * stats::plogis(opt$par[4L])
            }
          }
        }
      }
      if (iter >= 4L && max(abs(a_hat - a_prev), abs(b_hat - b_prev)) < 2e-3) break
    }

    theta_eap <- as.numeric(post %*% nodes)
    info_hat <- mcsimr::irt_information_summary(model = mod, a = a_hat, b = b_hat, c = c_hat, d = d_hat)
    terms <- c(
      "mean_a", "mean_b",
      if (mod %in% c("3PL", "4PL")) "mean_c",
      if (identical(mod, "4PL")) "mean_d",
      "marginal_reliability", "mean_sem", "theta_rmse"
    )
    ests <- c(
      mean(a_hat),
      mean(b_hat),
      if (mod %in% c("3PL", "4PL")) mean(c_hat),
      if (identical(mod, "4PL")) mean(d_hat),
      info_hat$marginal_reliability,
      mean(info_hat$sem[abs(info_hat$theta) <= 2]),
      sqrt(mean((theta_eap - theta_true)^2))
    )
    data.frame(
      term = terms,
      estimate = ests,
      converged = rep(all(is.finite(ests)), length(terms)),
      stringsAsFactors = FALSE
    )
  }

  truth <- function(condition) {
    mod <- as.character(condition$irt_model)
    J <- 6L
    a_base <- c(0.85, 1.05, 1.25, 1.45, 1.65, 1.85)
    b_base <- seq(-1.4, 1.4, length.out = J)
    a_use <- if (mod %in% c("1PL", "PCM", "RSM")) rep(if (identical(mod, "1PL")) 1.2 else a_base[[1L]], J) else a_base
    c_use <- if (mod %in% c("3PL", "4PL")) rep(0.20, J) else rep(0, J)
    d_use <- if (identical(mod, "4PL")) rep(0.92, J) else rep(1, J)
    info_t <- mcsimr::irt_information_summary(model = mod, a = a_use, b = b_base, c = c_use, d = d_use, categories = 5L)
    mean_sem_t <- if (identical(mod, "MIRT")) mean(info_t$mirt$sem_2d) else mean(info_t$sem[abs(info_t$theta) <= 2])
    out <- c(
      mean_a = mean(a_use),
      mean_b = mean(b_base),
      marginal_reliability = info_t$marginal_reliability,
      mean_sem = mean_sem_t,
      theta_rmse = 0
    )
    if (identical(mod, "3PL")) {
      out <- c(out[1:2], mean_c = mean(c_use), out[3:5])
    } else if (identical(mod, "4PL")) {
      out <- c(out[1:2], mean_c = mean(c_use), mean_d = mean(d_use), out[3:5])
    }
    out
  }

  list(
    conditions = conditions,
    generate = generate,
    analyze = analyze,
    truth = truth,
    reps = 40L,
    packages = character(),
    metrics = c("mean_estimate", "bias", "empirical_se", "rmse", "convergence_rate", "mean_runtime_sec"),
    model_label = "IRT Suite (1PL-4PL, GRM, PCM, RSM, NRM, MIRT, NIRT) MML recovery",
    study_name = "IRT Parameter & Information Recovery Suite",
    research_question = "How accurately do Marginal Maximum Likelihood and kernel smoothing recover item parameters, marginal reliability, and Standard Error of Measurement across dichotomous, polytomous, multidimensional, and nonparametric IRT models?",
    design_rationale = "Cross sample size with IRT model families (1PL, 2PL, 3PL, 4PL, GRM, PCM, RSM, NRM, MIRT, NIRT) to benchmark item parameter recovery, marginal reliability, Standard Error of Measurement, and runtime.",
    metric_rationale = "Mean estimate, bias, empirical SE, RMSE, convergence rate, and mean runtime per replication quantify accuracy, precision, and computational cost across IRT models.",
    interpretation_plan = "Compare parameter bias, Standard Error of Measurement, and computational runtime across IRT families alongside ICC/CRC, Item Information, and Test Information visuals.",
    builder = list(
      conditions_code = paste(deparse(conditions), collapse = "\n"),
      generate_code = paste(deparse(generate), collapse = "\n"),
      analyze_code = paste(deparse(analyze), collapse = "\n"),
      truth_code = paste(deparse(truth), collapse = "\n"),
      packages = ""
    )
  )
}
