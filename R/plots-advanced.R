#' Publication-grade simulation plots: boxplots, zip plots, and MCSE forest plots
#'
#' Extends [plot_metric()] with three diagnostic and comparative plots widely
#' recommended for reporting Monte Carlo simulation studies (Morris, White, &
#' Crowther, 2019):
#' \itemize{
#'   \item `plot_estimates_boxplot()` draws box-and-whisker plots of the
#'     replication-level estimates across conditions or competing models,
#'     overlaid with a dashed reference line at the true population value
#'     (when constant across shown conditions).
#'   \item `plot_zip()` draws a Morris, White, and Crowther (2019) zip plot of
#'     confidence intervals ranked by distance from the population truth,
#'     highlighting covering versus non-covering intervals alongside nominal
#'     coverage.
#'   \item `plot_metric_forest()` draws a horizontal dot-and-whisker (forest)
#'     plot of a summary performance metric with \eqn{\pm 1.96 \times \text{MCSE}}
#'     error bars and a dashed benchmark reference line (0 for bias, 0.95 for
#'     coverage, 0.05 for Type I error, 0.80 for power).
#' }
#'
#' @param results Raw replication-level results data frame (`study$raw_results`,
#'   or output from [run_ols_simulation()], [run_sem_simulation()], or
#'   [run_custom_simulation()]).
#' @param summary Metric summary data frame (`study$summary`).
#' @param term Character string naming one parameter/estimand to display.
#'   Defaults to the first available `term`.
#' @param condition_id Optional single condition identifier for `plot_zip()`.
#'   Defaults to the first condition with finite confidence intervals.
#' @param metric Name of the metric column to display in `plot_metric_forest()`.
#' @param path Optional PNG file path to write instead of drawing on the
#'   current graphics device.
#' @param width,height PNG dimensions in pixels when `path` is provided.
#'
#' @return `path`, invisibly (`NULL` when drawn on the current graphics device).
#'
#' @references
#' Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
#' studies to evaluate statistical methods. *Statistics in Medicine*, 38(11),
#' 2074-2102. \doi{10.1002/sim.8086}
#'
#' @seealso [plot_metric()], [plot_metric_heatmap()], [plot_diagnostics()]
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 150), reps = 30, betas = c(0.3, 0))
#' study <- run_simulation_study(spec)
#' plot_estimates_boxplot(study$raw_results, term = "x1")
#' plot_zip(study$raw_results, term = "x1", condition_id = 1)
#' plot_metric_forest(study$summary, metric = "bias", term = "x1")
#' @export
plot_estimates_boxplot <- function(results,
                                   term = NULL,
                                   path = NULL,
                                   width = 950,
                                   height = 650) {
  if (!is.data.frame(results) || !all(c("condition_id", "term", "estimate") %in% names(results))) {
    stop("`results` must be a raw simulation results data frame with `condition_id`, `term`, and `estimate`.", call. = FALSE)
  }
  dat <- results
  if ("converged" %in% names(dat)) {
    dat <- dat[!is.na(dat$converged) & dat$converged, , drop = FALSE]
  }
  dat <- dat[!is.na(dat$term) & is.finite(dat$estimate), , drop = FALSE]
  if (is.null(term)) {
    term <- if (nrow(dat)) dat$term[[1L]] else NULL
  } else {
    term <- as.character(term)[1L]
  }
  if (!is.null(term)) {
    dat <- dat[dat$term == term, , drop = FALSE]
  }

  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height)
    on.exit(grDevices::dev.off(), add = TRUE)
  } else {
    old_par <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old_par), add = TRUE)
  }

  if (!nrow(dat)) {
    graphics::plot.new()
    graphics::title(main = paste("Estimate distribution:", if (is.null(term)) "no data" else term))
    graphics::text(0.5, 0.5, "No finite converged replication estimates available.")
    return(invisible(path))
  }

  dat$.label <- plot_condition_labels(dat)
  ord_ids <- unique(dat$condition_id[order(dat$condition_id)])
  lbl_map <- vapply(ord_ids, function(cid) dat$.label[dat$condition_id == cid][[1L]], character(1L))
  dat$.grp <- factor(dat$.label, levels = rev(unique(lbl_map)))

  left_mar <- min(15, max(5.5, max(nchar(levels(dat$.grp))) * 0.45 + 1.5))
  graphics::par(mar = c(4.5, left_mar, 3.8, 2.0))

  base_pal <- c("#8A1120", "#1D4E89", "#2F855A", "#B7791F", "#6B46C1", "#008080", "#C05621", "#2D3748")
  box_cols <- grDevices::adjustcolor(rep(base_pal, length.out = nlevels(dat$.grp)), alpha.f = 0.35)
  border_cols <- rep(base_pal, length.out = nlevels(dat$.grp))

  graphics::boxplot(
    estimate ~ .grp,
    data = dat,
    horizontal = TRUE,
    las = 1,
    col = box_cols,
    border = border_cols,
    pch = 19,
    cex = 0.65,
    cex.axis = 0.82,
    xlab = paste("Replication estimate:", term),
    ylab = "",
    main = paste0("Distribution of estimates across conditions: ", term)
  )
  graphics::grid(nx = NULL, ny = NA, col = "#D6DBE5", lty = 3)

  if ("true_value" %in% names(dat)) {
    tv <- unique(dat$true_value[is.finite(dat$true_value)])
    if (length(tv) == 1L) {
      graphics::abline(v = tv[[1L]], col = "#8A1120", lty = 2, lwd = 2)
      graphics::mtext(
        paste0("Dashed line = population truth (", format(round(tv[[1L]], 3), trim = TRUE), ")"),
        side = 3, line = 0.25, cex = 0.82, col = "#4A5264"
      )
    } else if (length(tv) > 1L) {
      # Mark condition-specific truth points with diamonds
      lvl <- levels(dat$.grp)
      tv_by_lvl <- vapply(lvl, function(lv) {
        vals <- dat$true_value[dat$.grp == lv & is.finite(dat$true_value)]
        if (length(vals)) vals[[1L]] else NA_real_
      }, numeric(1L))
      ok <- is.finite(tv_by_lvl)
      if (any(ok)) {
        graphics::points(tv_by_lvl[ok], which(ok), pch = 18, col = "#8A1120", cex = 1.4)
        graphics::mtext("Diamonds = condition-specific population truth", side = 3, line = 0.25, cex = 0.82, col = "#4A5264")
      }
    }
  }
  invisible(path)
}

#' @rdname plot_estimates_boxplot
#' @export
plot_zip <- function(results,
                     term = NULL,
                     condition_id = NULL,
                     path = NULL,
                     width = 900,
                     height = 650) {
  needed <- c("condition_id", "term", "estimate", "conf_low", "conf_high", "true_value")
  if (!is.data.frame(results) || !all(needed %in% names(results))) {
    stop("`results` must include `condition_id`, `term`, `estimate`, `conf_low`, `conf_high`, and `true_value`.", call. = FALSE)
  }
  dat <- results
  if ("converged" %in% names(dat)) {
    dat <- dat[!is.na(dat$converged) & dat$converged, , drop = FALSE]
  }
  dat <- dat[
    !is.na(dat$term) &
      is.finite(dat$estimate) &
      is.finite(dat$conf_low) &
      is.finite(dat$conf_high) &
      is.finite(dat$true_value),
    ,
    drop = FALSE
  ]
  if (is.null(term)) {
    term <- if (nrow(dat)) dat$term[[1L]] else NULL
  } else {
    term <- as.character(term)[1L]
  }
  if (!is.null(term)) {
    dat <- dat[dat$term == term, , drop = FALSE]
  }
  cond_lbl_map <- if (nrow(dat)) stats::setNames(plot_condition_labels(dat), as.character(dat$condition_id)) else character()
  if (is.null(condition_id)) {
    condition_id <- if (nrow(dat)) sort(unique(dat$condition_id))[[1L]] else NULL
  } else {
    condition_id <- as.integer(condition_id)[1L]
  }
  if (!is.null(condition_id)) {
    dat <- dat[dat$condition_id == condition_id, , drop = FALSE]
  }

  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height)
    on.exit(grDevices::dev.off(), add = TRUE)
  } else {
    old_par <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old_par), add = TRUE)
  }

  if (!nrow(dat)) {
    graphics::plot.new()
    graphics::title(main = "Zip plot (CI coverage diagnostic)")
    graphics::text(0.5, 0.5, "No finite confidence intervals with population truth available for this selection.")
    return(invisible(path))
  }

  truth <- dat$true_value[[1L]]
  alpha <- if ("alpha" %in% names(dat) && is.finite(dat$alpha[[1L]])) dat$alpha[[1L]] else 0.05
  nominal <- 1 - alpha
  half_w <- pmax((dat$conf_high - dat$conf_low) / 2, 1e-8)
  se_use <- if ("std_error" %in% names(dat) && all(is.finite(dat$std_error) & dat$std_error > 0)) {
    dat$std_error
  } else {
    half_w / stats::qnorm(1 - alpha / 2)
  }
  z_abs <- abs(dat$estimate - truth) / se_use
  ord <- order(z_abs, decreasing = FALSE)
  dat <- dat[ord, , drop = FALSE]
  covered <- dat$conf_low <= truth & dat$conf_high >= truth
  n_rep <- nrow(dat)
  pct_rank <- 100 * (seq_len(n_rep) - 0.5) / n_rep
  emp_cov <- mean(covered)
  mcse_cov <- sqrt(emp_cov * (1 - emp_cov) / n_rep)
  cid_key <- as.character(dat$condition_id[[1L]])
  cond_lbl <- if (cid_key %in% names(cond_lbl_map)) unname(cond_lbl_map[[cid_key]]) else plot_condition_labels(dat)[[1L]]

  x_rng <- range(c(dat$conf_low, dat$conf_high, truth), na.rm = TRUE)
  graphics::par(mar = c(4.5, 4.8, 4.5, 1.8))
  graphics::plot(
    x_rng, c(0, 100),
    type = "n",
    xlab = paste("Confidence interval for", term),
    ylab = "Fractional centile of |z| (ranked replications)",
    main = paste0("Zip plot: ", term),
    cex.main = 1.05
  )
  graphics::mtext(cond_lbl, side = 3, line = 1.25, cex = 0.78, col = "#4A5264")
  graphics::mtext(
    sprintf(
      "Empirical coverage = %.1f%% (MCSE = %.1f%%, nominal = %.0f%%, R = %d)",
      100 * emp_cov, 100 * mcse_cov, 100 * nominal, n_rep
    ),
    side = 3, line = 0.25, cex = 0.78, col = "#4A5264"
  )
  cols <- ifelse(covered, "#1D4E89", "#C92438")
  graphics::segments(dat$conf_low, pct_rank, dat$conf_high, pct_rank, col = cols, lwd = 1.4)
  graphics::abline(v = truth, col = "#161922", lty = 2, lwd = 1.8)
  graphics::abline(h = 100 * nominal, col = "#2F855A", lty = 3, lwd = 1.8)
  graphics::legend(
    "bottomright",
    legend = c("Covers truth", "Misses truth", "Population truth", sprintf("Nominal %.0f%%", 100 * nominal)),
    col = c("#1D4E89", "#C92438", "#161922", "#2F855A"),
    lty = c(1, 1, 2, 3),
    lwd = c(2, 2, 1.8, 1.8),
    bty = "n",
    cex = 0.82
  )
  invisible(path)
}

#' @rdname plot_estimates_boxplot
#' @export
plot_metric_forest <- function(summary,
                               metric = "bias",
                               term = NULL,
                               path = NULL,
                               width = 950,
                               height = 650) {
  if (!is.data.frame(summary) || !metric %in% names(summary)) {
    stop("Metric not found in summary: ", metric, call. = FALSE)
  }
  dat <- summary
  if (!is.null(term)) {
    dat <- dat[dat$term %in% as.character(term), , drop = FALSE]
  }
  dat <- dat[is.finite(dat[[metric]]), , drop = FALSE]

  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height)
    on.exit(grDevices::dev.off(), add = TRUE)
  } else {
    old_par <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old_par), add = TRUE)
  }

  if (!nrow(dat)) {
    graphics::plot.new()
    graphics::title(main = paste("Forest plot:", metric))
    graphics::text(0.5, 0.5, paste("No finite", metric, "values available."))
    return(invisible(path))
  }

  model_level_metrics <- c(
    "mean_cfi", "mean_tli", "mean_rmsea", "mean_srmr",
    "convergence_rate", "improper_solution_rate",
    "mean_runtime_sec", "total_runtime_sec"
  )
  is_model_level <- metric %in% model_level_metrics
  if (is_model_level && "condition_id" %in% names(dat)) {
    dat <- dat[!duplicated(dat$condition_id), , drop = FALSE]
  }

  # Match MCSE column if available (or compute directly for proportion metrics)
  mcse <- rep(NA_real_, nrow(dat))
  if (identical(metric, "bias") && "mcse_bias" %in% names(dat)) {
    mcse <- dat$mcse_bias
  } else if (identical(metric, "coverage")) {
    if ("mcse_coverage" %in% names(dat)) {
      mcse <- dat$mcse_coverage
    } else if ("reps" %in% names(dat)) {
      p <- dat$coverage
      mcse <- sqrt(pmax(0, p * (1 - p)) / pmax(1, dat$reps))
    }
  } else if (metric %in% c("power", "type_i_error", "rejection_rate")) {
    if ("mcse_rejection" %in% names(dat)) {
      mcse <- dat$mcse_rejection
    } else if ("reps" %in% names(dat)) {
      p <- dat[[metric]]
      mcse <- sqrt(pmax(0, p * (1 - p)) / pmax(1, dat$reps))
    }
  } else if (identical(metric, "mean_estimate") && all(c("empirical_se", "reps") %in% names(dat))) {
    mcse <- dat$empirical_se / sqrt(pmax(1, dat$reps))
  }

  cond_lbl <- plot_condition_labels(dat)
  row_lbl <- if (!is_model_level && length(unique(dat$term)) > 1L) {
    paste0(dat$term, " | ", cond_lbl)
  } else {
    cond_lbl
  }
  # Keep readable order (top-to-bottom)
  ord <- seq_len(nrow(dat))
  y_pos <- rev(ord)
  vals <- dat[[metric]]
  lo <- ifelse(is.finite(mcse), vals - 1.96 * mcse, vals)
  hi <- ifelse(is.finite(mcse), vals + 1.96 * mcse, vals)

  ref_val <- switch(
    metric,
    bias = 0,
    relative_bias = 0,
    coverage = 0.95,
    type_i_error = 0.05,
    power = 0.80,
    NA_real_
  )
  x_rng <- range(c(lo, hi, if (is.finite(ref_val)) ref_val), na.rm = TRUE)
  pad <- max(diff(x_rng) * 0.08, 0.01)
  x_rng <- c(x_rng[1L] - pad, x_rng[2L] + pad)

  left_mar <- min(16, max(6.0, max(nchar(row_lbl)) * 0.45 + 1.5))
  graphics::par(mar = c(4.5, left_mar, 3.8, 2.0))
  graphics::plot(
    x_rng, c(0.5, nrow(dat) + 0.5),
    type = "n",
    yaxt = "n",
    xlab = metric,
    ylab = "",
    main = paste0(
      "Monte Carlo ", metric,
      if (!is_model_level && length(unique(dat$term)) == 1L) paste0(": ", dat$term[[1L]]) else "",
      if (any(is.finite(mcse))) " (\u00b11.96 MCSE)" else ""
    )
  )
  graphics::grid(nx = NULL, ny = NA, col = "#D6DBE5", lty = 3)
  if (is.finite(ref_val)) {
    graphics::abline(v = ref_val, col = "#8A1120", lty = 2, lwd = 1.8)
  }
  base_pal <- c("#8A1120", "#1D4E89", "#2F855A", "#B7791F", "#6B46C1", "#008080", "#C05621", "#2D3748")
  pt_cols <- rep(base_pal, length.out = nrow(dat))
  has_err <- is.finite(mcse) & mcse > 0
  if (any(has_err)) {
    graphics::segments(lo[has_err], y_pos[has_err], hi[has_err], y_pos[has_err], col = pt_cols[has_err], lwd = 2)
  }
  graphics::points(vals, y_pos, pch = 19, col = pt_cols, cex = 1.2)
  graphics::axis(2, at = y_pos, labels = row_lbl, las = 1, cex.axis = 0.82)
  invisible(path)
}

plot_condition_labels <- function(dat) {
  all_metrics <- unique(c(
    metric_catalog("ols")$metric,
    metric_catalog("sem")$metric,
    metric_catalog("custom")$metric
  ))
  skip <- c(
    "condition_id", "rep_id", "term", "lhs", "op", "rhs", "group",
    "estimate", "std_error", "statistic", "p_value", "conf_low", "conf_high",
    "true_value", "alpha", "converged", "improper_solution", "error", "reps",
    "observed_missing_rate", "missing_cells", "total_cells",
    "missing_target_cells", "total_target_cells", "observed_target_missing_rate",
    "cfi", "tli", "rmsea", "srmr", "runtime_sec",
    all_metrics
  )
  cand <- setdiff(names(dat), skip)
  varying <- cand[vapply(cand, function(cl) length(unique(dat[[cl]])) > 1L, logical(1L))]
  if (!length(varying)) {
    return(paste("Cond", dat$condition_id))
  }
  short <- c(
    fitted_model = "model",
    method = "method",
    n = "N",
    predictor_correlation = "r",
    error_sd = "sd",
    estimator = "est",
    missing_rate = "miss",
    missing_mechanism = "mech",
    skewness = "skew",
    kurtosis = "kurt",
    parameter_conditions = "params",
    effect_size = "d",
    resid_var = "rv",
    loading = "lam",
    categories = "cat"
  )
  lbls <- ifelse(varying %in% names(short), unname(short[varying]), varying)
  apply(dat[, varying, drop = FALSE], 1L, function(row) {
    parts <- paste0(lbls, "=", trimws(as.character(row)))
    paste(parts, collapse = ", ")
  })
}
