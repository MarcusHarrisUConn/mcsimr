#' Summarize raw simulation results into performance metrics
#'
#' Aggregates replication-level estimates into performance measures for each
#' condition and parameter. Parameter-level measures and SEM fit-index means
#' use converged replications only, and only parameters with a known population
#' value are summarized. Convergence and improper-solution rates count each
#' replication once.
#'
#' Every metric listed by [metric_catalog()] can be requested, including the
#' empirical and model-based standard errors and the Monte Carlo standard
#' errors of bias and coverage, which are not part of the defaults.
#'
#' @param results Raw results from [run_ols_simulation()] (for
#'   `summarize_ols_results()`) or [run_sem_simulation()] (for
#'   `summarize_sem_results()`).
#' @param metrics Names of the performance metrics to return.
#'
#' @return A data frame with one row per condition and parameter. It holds
#'   the design columns of the condition, `term`, `true_value`, `reps` (the
#'   number of converged replications analyzed), and one numeric column per
#'   requested metric. `power` and `relative_bias` are `NA` for parameters
#'   whose population value is zero, and `type_i_error` is `NA` for all other
#'   parameters.
#'
#' @inherit metric_catalog references
#'
#' @seealso [apa_metric_table()], [plot_metric()], [simulation_diagnostics()]
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
#' raw <- run_ols_simulation(spec)
#' summarize_ols_results(raw)
#'
#' # Request Monte Carlo standard errors for bias and coverage
#' summarize_ols_results(
#'   raw,
#'   metrics = c("bias", "mcse_bias", "coverage", "mcse_coverage")
#' )
#' @export
summarize_ols_results <- function(results, metrics = default_metrics("ols")) {
  metrics <- validate_metrics(metrics, "ols")
  parameter_rows <- !is.na(results$true_value)
  converged_rows <- !is.na(results$converged) & results$converged
  x <- results[parameter_rows & converged_rows, , drop = FALSE]
  if (nrow(x) == 0L) {
    stop("No converged parameter-level results were available to summarize.", call. = FALSE)
  }

  status <- condition_status_list(results)
  split_key <- interaction(
    x$condition_id, x$n, x$predictor_correlation, x$error_sd, x$term,
    drop = TRUE,
    sep = "|"
  )
  groups <- split(x, split_key)

  summaries <- lapply(groups, function(dat) {
    st_c <- status[[as.character(dat$condition_id[1L])]]
    data.frame(
      condition_id = dat$condition_id[1L],
      n = dat$n[1L],
      predictor_correlation = dat$predictor_correlation[1L],
      error_sd = dat$error_sd[1L],
      term = dat$term[1L],
      true_value = dat$true_value[1L],
      reps = nrow(dat),
      convergence_rate = safe_mean(st_c$converged),
      mean_runtime_sec = safe_mean(st_c$runtime_sec),
      total_runtime_sec = safe_sum(st_c$runtime_sec),
      parameter_metrics(dat),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, summaries)
  rownames(out) <- NULL
  out <- out[order(out$condition_id, out$term), ]
  keep <- unique(c(
    "condition_id", "n", "predictor_correlation", "error_sd", "term",
    "true_value", "reps", metrics
  ))
  out[, intersect(keep, names(out)), drop = FALSE]
}

format_apa_number <- function(x, digits = 3L) {
  ifelse(
    is.na(x),
    "",
    formatC(x, format = "f", digits = digits)
  )
}

default_apa_caption <- function() {
  "Table 1\nMonte Carlo simulation performance metrics by condition and parameter."
}

#' Format a metric summary as an APA-style table
#'
#' Relabels the columns of a metric summary, rounds the numeric values, and
#' renders the result as a Markdown table.
#'
#' @param summary Metric summary from [summarize_ols_results()] or
#'   [summarize_sem_results()].
#' @param metrics Metrics to include as columns. When omitted, defaults to
#'   `default_metrics("sem")` for SEM summaries and `default_metrics("ols")`
#'   for OLS summaries.
#' @param digits Number of decimal places.
#' @param caption Table caption.
#'
#' @return A list with the elements `caption` (character), `table` (a data
#'   frame with display labels as column names and formatted character
#'   values), and `markdown` (a character vector of Markdown table lines).
#'
#' @seealso [write_apa_tables()]
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
#' summary <- summarize_ols_results(run_ols_simulation(spec))
#' apa <- apa_metric_table(summary, metrics = c("bias", "rmse", "coverage"))
#' apa$table
#' writeLines(apa$markdown)
#' @export
apa_metric_table <- function(summary,
                             metrics = default_metrics("ols"),
                             digits = 3L,
                             caption = default_apa_caption()) {
  if (missing(metrics) && any(c("estimator", "improper_solution_rate", "mean_cfi") %in% names(summary))) {
    metrics <- default_metrics("sem")
  }
  all_metrics <- unique(c(metric_catalog("ols")$metric, metric_catalog("sem")$metric))
  base_cols <- c("condition_id", "fitted_model", "method", "n", "predictor_correlation", "error_sd", "term", "true_value", "reps")
  base_cols <- c(base_cols, "estimator", "missing_rate", "missing_mechanism", "skewness", "kurtosis", "parameter_conditions")
  # Include any custom condition columns (columns not in standard base/metric sets).
  custom_cond_cols <- setdiff(names(summary), c(base_cols, all_metrics))
  ordered_base <- c(
    intersect(c("condition_id", "fitted_model", "method", "n"), names(summary)),
    custom_cond_cols,
    setdiff(base_cols, c("condition_id", "fitted_model", "method", "n"))
  )
  cols <- intersect(c(ordered_base, metrics), names(summary))
  tab <- summary[, cols, drop = FALSE]
  labels <- c(
    condition_id = "Condition",
    fitted_model = "Model",
    method = "Method",
    n = "N",
    predictor_correlation = "Predictor r",
    error_sd = "Residual SD",
    estimator = "Estimator",
    missing_rate = "Missing rate",
    missing_mechanism = "Missing mechanism",
    skewness = "Skewness",
    kurtosis = "Kurtosis",
    parameter_conditions = "Varied parameter(s)",
    term = "Parameter",
    true_value = "Population",
    reps = "Replications",
    mean_estimate = "Mean estimate",
    bias = "Bias",
    relative_bias = "Relative bias",
    mse = "MSE",
    rmse = "RMSE",
    empirical_se = "Empirical SE",
    model_se = "Model SE",
    coverage = "Coverage",
    rejection_rate = "Rejection rate",
    power = "Power",
    type_i_error = "Type I error",
    mcse_bias = "MCSE (bias)",
    mcse_coverage = "MCSE (coverage)",
    mcse_rejection = "MCSE (rejection)",
    convergence_rate = "Convergence",
    mean_runtime_sec = "Mean time (s)",
    total_runtime_sec = "Total time (s)",
    improper_solution_rate = "Improper solution",
    mean_cfi = "Mean CFI",
    mean_tli = "Mean TLI",
    mean_rmsea = "Mean RMSEA",
    mean_srmr = "Mean SRMR"
  )
  mapped <- unname(labels[cols])
  names(tab) <- ifelse(is.na(mapped), cols, mapped)

  for (nm in names(tab)) {
    orig <- cols[match(nm, names(tab))]
    is_int_id <- nm %in% c("Condition", "N", "Replications") ||
      (is.integer(summary[[orig]]) && !orig %in% all_metrics)
    if (is.numeric(tab[[nm]]) && !is_int_id) {
      tab[[nm]] <- format_apa_number(tab[[nm]], digits = digits)
    }
  }

  list(caption = caption, table = tab, markdown = markdown_table(tab, caption))
}

#' @rdname summarize_ols_results
#' @export
summarize_sem_results <- function(results, metrics = default_metrics("sem")) {
  metrics <- validate_metrics(metrics, "sem")
  parameter_rows <- !is.na(results$true_value)
  converged_rows <- !is.na(results$converged) & results$converged
  x <- results[parameter_rows & converged_rows, , drop = FALSE]
  if (nrow(x) == 0L) {
    # Support direct covariance/mean matrix DGMs or competing models without
    # 1-to-1 population parameter names by summarizing free fitted estimates.
    free_like <- converged_rows & is.finite(results$estimate) &
      (is.na(results$std_error) | results$std_error > 0) &
      results$op %in% c("=~", "~", "~~")
    x <- results[free_like, , drop = FALSE]
  }
  if (nrow(x) == 0L) {
    stop("No converged SEM parameter-level results were available to summarize.", call. = FALSE)
  }

  status <- condition_status_list(results)
  fit <- condition_fit_means(results)
  has_model_col <- "fitted_model" %in% names(x)
  split_args <- list(
    x$condition_id, x$n, x$estimator, x$missing_rate, x$missing_mechanism,
    x$skewness, x$kurtosis, x$parameter_conditions, x$term
  )
  if (has_model_col) split_args <- c(split_args, list(x$fitted_model))
  split_key <- do.call(interaction, c(split_args, list(drop = TRUE, sep = "|")))
  groups <- split(x, split_key)

  summaries <- lapply(groups, function(dat) {
    condition_key <- as.character(dat$condition_id[1L])
    condition_status <- status[[condition_key]]
    condition_fit <- fit[[condition_key]]

    row <- data.frame(
      condition_id = dat$condition_id[1L],
      n = dat$n[1L],
      estimator = dat$estimator[1L],
      missing_rate = dat$missing_rate[1L],
      missing_mechanism = dat$missing_mechanism[1L],
      skewness = dat$skewness[1L],
      kurtosis = dat$kurtosis[1L],
      parameter_conditions = dat$parameter_conditions[1L],
      term = dat$term[1L],
      true_value = dat$true_value[1L],
      reps = nrow(dat),
      convergence_rate = safe_mean(condition_status$converged),
      mean_runtime_sec = safe_mean(condition_status$runtime_sec),
      total_runtime_sec = safe_sum(condition_status$runtime_sec),
      improper_solution_rate = safe_mean(condition_status$improper_solution),
      parameter_metrics(dat),
      mean_cfi = condition_fit[["cfi"]],
      mean_tli = condition_fit[["tli"]],
      mean_rmsea = condition_fit[["rmsea"]],
      mean_srmr = condition_fit[["srmr"]],
      stringsAsFactors = FALSE
    )
    if (has_model_col) {
      row$fitted_model <- dat$fitted_model[1L]
    }
    row
  })

  out <- do.call(rbind, summaries)
  rownames(out) <- NULL
  out <- out[order(out$condition_id, out$term), ]
  keep <- unique(c(
    "condition_id",
    if (has_model_col) "fitted_model" else character(),
    "n", "estimator", "missing_rate", "missing_mechanism",
    "skewness", "kurtosis",
    "parameter_conditions", "term", "true_value", "reps", metrics
  ))
  out[, intersect(keep, names(out)), drop = FALSE]
}

safe_mean <- function(x) {
  vals <- x[!is.na(x)]
  if (!length(vals)) return(NA_real_)
  mean(vals)
}

safe_sum <- function(x) {
  vals <- x[!is.na(x)]
  if (!length(vals)) return(NA_real_)
  sum(vals)
}

# Parameter-level performance measures for one condition-by-term group of
# converged replications. Monte Carlo standard errors follow Morris, White, and
# Crowther (2019).
parameter_metrics <- function(dat) {
  true <- dat$true_value[1L]
  estimate <- dat$estimate
  valid_est <- is.finite(estimate)
  n_est <- sum(valid_est)
  null_effect <- isTRUE(all.equal(true, 0))

  rej_vec <- dat$p_value < dat$alpha[1L]
  n_rej <- sum(!is.na(rej_vec))
  rejection <- if (n_rej > 0L) mean(rej_vec, na.rm = TRUE) else NA_real_

  cov_vec <- dat$conf_low <= true & dat$conf_high >= true
  n_cov <- sum(!is.na(cov_vec))
  coverage <- if (n_cov > 0L) mean(cov_vec, na.rm = TRUE) else NA_real_

  empirical_se <- if (n_est > 1L) stats::sd(estimate[valid_est]) else NA_real_
  mse <- if (n_est > 0L) mean((estimate[valid_est] - true)^2) else NA_real_
  valid_se <- is.finite(dat$std_error)
  model_se <- if (any(valid_se)) sqrt(mean(dat$std_error[valid_se]^2)) else NA_real_

  data.frame(
    mean_estimate = if (n_est > 0L) mean(estimate[valid_est]) else NA_real_,
    bias = if (n_est > 0L) mean(estimate[valid_est] - true) else NA_real_,
    relative_bias = if (null_effect || n_est == 0L) NA_real_ else mean((estimate[valid_est] - true) / true),
    mse = mse,
    rmse = sqrt(mse),
    empirical_se = empirical_se,
    model_se = model_se,
    coverage = coverage,
    rejection_rate = rejection,
    power = if (null_effect) NA_real_ else rejection,
    type_i_error = if (null_effect) rejection else NA_real_,
    mcse_bias = if (is.finite(empirical_se) && n_est > 0L) empirical_se / sqrt(n_est) else NA_real_,
    mcse_coverage = if (is.finite(coverage) && n_cov > 0L) sqrt(coverage * (1 - coverage) / n_cov) else NA_real_,
    mcse_rejection = if (is.finite(rejection) && n_rej > 0L) sqrt(rejection * (1 - rejection) / n_rej) else NA_real_,
    stringsAsFactors = FALSE
  )
}

# Replication-level status for every condition, computed in a single O(N) pass.
condition_status_list <- function(results) {
  by_cond <- split(results, results$condition_id)
  lapply(by_cond, replication_status_rows)
}

# Mean fit indices per condition across converged replications, counting each
# replication once in a single O(N) pass.
condition_fit_means <- function(results) {
  indices <- c("cfi", "tli", "rmsea", "srmr")
  by_cond <- split(results, results$condition_id)
  lapply(by_cond, function(rows) {
    if ("converged" %in% names(rows)) {
      rows <- rows[!is.na(rows$converged) & rows$converged, , drop = FALSE]
    }
    rows <- rows[!duplicated(rows$rep_id), , drop = FALSE]
    vapply(indices, function(index) {
      if (index %in% names(rows)) safe_mean(rows[[index]]) else NA_real_
    }, numeric(1L))
  })
}

replication_status <- function(results, condition_id) {
  rows <- results[results$condition_id == condition_id, , drop = FALSE]
  replication_status_rows(rows)
}

replication_status_rows <- function(rows) {
  if (!nrow(rows)) {
    return(data.frame(
      rep_id = integer(),
      converged = logical(),
      improper_solution = logical(),
      runtime_sec = numeric(),
      stringsAsFactors = FALSE
    ))
  }
  rep_ids <- sort(unique(rows$rep_id))
  by_rep <- factor(rows$rep_id, levels = rep_ids)
  any_true <- function(x) if (all(is.na(x))) NA else any(x, na.rm = TRUE)
  first_num <- function(x) {
    v <- x[is.finite(x)]
    if (!length(v)) NA_real_ else v[[1L]]
  }
  improper <- if ("improper_solution" %in% names(rows)) {
    as.logical(tapply(rows$improper_solution, by_rep, any_true))
  } else {
    rep(NA, length(rep_ids))
  }
  rt <- if ("runtime_sec" %in% names(rows)) {
    as.numeric(tapply(rows$runtime_sec, by_rep, first_num))
  } else {
    rep(NA_real_, length(rep_ids))
  }
  data.frame(
    rep_id = rep_ids,
    converged = as.logical(tapply(rows$converged, by_rep, any, na.rm = TRUE)),
    improper_solution = improper,
    runtime_sec = rt,
    stringsAsFactors = FALSE
  )
}

markdown_table <- function(tab, caption = NULL) {
  header <- paste0("| ", paste(names(tab), collapse = " | "), " |")
  divider <- paste0("| ", paste(rep("---", ncol(tab)), collapse = " | "), " |")
  rows <- apply(tab, 1L, function(row) paste0("| ", paste(row, collapse = " | "), " |"))
  c(if (!is.null(caption)) c(caption, "") else character(), header, divider, rows)
}

#' Write an APA-style table to a file
#'
#' `write_apa_tables()` writes Markdown and `write_apa_html()` writes a
#' styled HTML document. `write_apa_word()` writes the same HTML to a `.doc`
#' file that Microsoft Word and similar word processors open as an editable
#' table.
#'
#' @param apa_table Table object created by [apa_metric_table()].
#' @param path File to write. Missing parent directories are created.
#'   `write_apa_word()` appends `.doc` when `path` has no `.doc` or `.html`
#'   extension.
#'
#' @return The path written, invisibly. Called for the side effect of writing
#'   the file.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
#' summary <- summarize_ols_results(run_ols_simulation(spec))
#' apa <- apa_metric_table(summary, metrics = c("bias", "rmse", "coverage"))
#'
#' dir <- file.path(tempdir(), "mcsimr-tables")
#' write_apa_tables(apa, file.path(dir, "table.md"))
#' write_apa_html(apa, file.path(dir, "table.html"))
#' write_apa_word(apa, file.path(dir, "table.doc"))
#' list.files(dir)
#' unlink(dir, recursive = TRUE)
#' @export
write_apa_tables <- function(apa_table, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(apa_table$markdown, path)
  invisible(path)
}

#' @rdname write_apa_tables
#' @export
write_apa_html <- function(apa_table, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tab <- apa_table$table
  html <- c(
    "<!doctype html>",
    "<html>",
    "<head>",
    "<meta charset=\"utf-8\">",
    "<style>",
    "body{font-family: Georgia, 'Times New Roman', serif; color:#111;}",
    "table{border-collapse:collapse; width:100%; font-size:12pt;}",
    "caption{text-align:left; font-weight:bold; margin-bottom:0.5rem;}",
    "thead th{border-top:2px solid #111; border-bottom:1px solid #111;}",
    "tbody tr:last-child td{border-bottom:2px solid #111;}",
    "td,th{padding:0.35rem 0.45rem; vertical-align:top;}",
    ".note{margin-top:0.5rem; font-style:italic;}",
    "</style>",
    "</head>",
    "<body>",
    apa_table_html(apa_table),
    "</body>",
    "</html>"
  )
  writeLines(html, path)
  invisible(path)
}

#' @rdname write_apa_tables
#' @export
write_apa_word <- function(apa_table, path) {
  if (!grepl("[.](doc|html?)$", path, ignore.case = TRUE)) {
    path <- paste0(path, ".doc")
  }
  write_apa_html(apa_table, path)
}

apa_table_html <- function(apa_table) {
  tab <- apa_table$table
  header <- paste0("<th>", html_escape(names(tab)), "</th>", collapse = "")
  rows <- apply(tab, 1L, function(row) {
    paste0("<tr>", paste0("<td>", html_escape(trimws(row)), "</td>", collapse = ""), "</tr>")
  })
  caption_lines <- strsplit(as.character(apa_table$caption)[1L], "\n", fixed = TRUE)[[1L]]
  caption_lines <- caption_lines[nzchar(trimws(caption_lines))]
  caption_html <- if (length(caption_lines) >= 2L) {
    paste0(
      html_escape(caption_lines[[1L]]),
      "<br><span style=\"font-weight:normal; font-style:italic;\">",
      html_escape(paste(caption_lines[-1L], collapse = " ")),
      "</span>"
    )
  } else if (length(caption_lines) == 1L) {
    html_escape(caption_lines[[1L]])
  } else {
    ""
  }
  paste(
    "<table>",
    paste0("<caption>", caption_html, "</caption>"),
    paste0("<thead><tr>", header, "</tr></thead>"),
    paste0("<tbody>", paste(rows, collapse = ""), "</tbody>"),
    "</table>",
    "<p class=\"note\">Note. Values are rounded for display; generated CSV outputs retain full precision.</p>",
    collapse = "\n"
  )
}

html_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

resolve_plot_x_col <- function(dat) {
  if ("n" %in% names(dat) && is.numeric(dat$n)) {
    return("n")
  }
  all_metrics <- unique(c(
    metric_catalog("ols")$metric,
    metric_catalog("sem")$metric,
    metric_catalog("custom")$metric
  ))
  reserved <- c("condition_id", "term", "true_value", "reps", all_metrics)
  candidates <- setdiff(names(dat), reserved)
  num_cands <- candidates[vapply(candidates, function(col) is.numeric(dat[[col]]) && length(unique(dat[[col]])) > 1L, logical(1L))]
  if (length(num_cands)) {
    return(num_cands[[1L]])
  }
  any_num <- candidates[vapply(candidates, function(col) is.numeric(dat[[col]]), logical(1L))]
  if (length(any_num)) {
    return(any_num[[1L]])
  }
  if ("condition_id" %in% names(dat)) {
    return("condition_id")
  }
  stop("Summary data frame does not contain a numeric x-axis column to plot.", call. = FALSE)
}

#' Plot simulation performance metrics and diagnostics
#'
#' `plot_metric()` draws a metric against sample size (or the primary varying
#' numeric design factor for custom specifications) with one line per
#' parameter (splitting by other varying design factors when up to 12 series
#' result, or averaging over them otherwise). `plot_metric_heatmap()` shows
#' the same metric as a sample size by parameter heatmap, averaging over any
#' other design factors. `plot_diagnostics()` draws a bar chart of diagnostic
#' severities.
#'
#' The plots use base graphics. With `path = NULL` they are drawn on the
#' current graphics device; otherwise they are written to a PNG file.
#'
#' @param summary Metric summary from [summarize_ols_results()],
#'   [summarize_sem_results()], or [summarize_custom_results()].
#' @param metric Name of the metric column to plot.
#' @param term Optional parameter names to keep.
#' @param path Optional PNG file to write instead of drawing on the current
#'   device. Missing parent directories are created.
#' @param width,height PNG size in pixels.
#' @param diagnostics Diagnostics data frame from [simulation_diagnostics()].
#'
#' @return `path`, invisibly (`NULL` when the plot was drawn on the current
#'   device). Called for the side effect of drawing a plot.
#'
#' @seealso [save_metric_plots()]
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100, 200), reps = 20, betas = c(0.2, 0))
#' raw <- run_ols_simulation(spec)
#' summary <- summarize_ols_results(raw)
#'
#' plot_metric(summary, metric = "rmse")
#' plot_metric_heatmap(summary, metric = "bias")
#' plot_diagnostics(simulation_diagnostics(raw, summary, spec))
#' @export
plot_metric <- function(summary,
                        metric = "bias",
                        term = NULL,
                        path = NULL,
                        width = 900,
                        height = 650) {
  if (!metric %in% names(summary)) {
    stop("Metric not found in summary: ", metric, call. = FALSE)
  }
  dat <- summary
  if (!is.null(term)) {
    dat <- dat[dat$term %in% term, , drop = FALSE]
  }
  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height)
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  y <- dat[[metric]]
  if (!nrow(dat) || !any(is.finite(y))) {
    graphics::plot.new()
    graphics::title(main = paste("Monte Carlo", metric))
    graphics::text(0.5, 0.5, paste("No finite", metric, "values available."))
    return(invisible(path))
  }

  x_col <- resolve_plot_x_col(dat)
  x_label <- if (identical(x_col, "n")) "Sample size" else x_col
  all_metrics <- unique(c(metric_catalog("ols")$metric, metric_catalog("sem")$metric))
  non_design <- c("condition_id", x_col, "term", "true_value", "reps", all_metrics)
  design_cols <- setdiff(names(dat), non_design)
  varying <- design_cols[vapply(design_cols, function(col) length(unique(dat[[col]])) > 1L, logical(1L))]
  short_names <- c(
    fitted_model = "model",
    method = "method",
    predictor_correlation = "r",
    error_sd = "sd",
    estimator = "est",
    missing_rate = "miss",
    missing_mechanism = "mech",
    skewness = "skew",
    kurtosis = "kurt",
    parameter_conditions = "params"
  )
  subtitle <- NULL
  if (length(varying)) {
    lbls <- ifelse(varying %in% names(short_names), unname(short_names[varying]), varying)
    cond_label <- apply(dat[, varying, drop = FALSE], 1L, function(row) {
      paste(paste0(lbls, "=", trimws(as.character(row))), collapse = ", ")
    })
    if (length(unique(dat$term)) == 1L && length(varying) == 1L && varying %in% c("method", "fitted_model")) {
      series_label <- as.character(dat[[varying]])
      subtitle <- paste0("Parameter: ", unique(dat$term)[[1L]])
    } else {
      series_label <- paste0(dat$term, " (", cond_label, ")")
    }
    max_series <- if (length(unique(dat[[x_col]])) == 1L) 24L else 12L
    if (length(unique(series_label)) <= max_series) {
      dat$.series <- series_label
    } else if (any(c("method", "fitted_model") %in% varying)) {
      # Preserve competing model / method comparison instead of collapsing models together
      cmp_col <- intersect(c("method", "fitted_model"), varying)[[1L]]
      agg <- stats::aggregate(
        dat[[metric]],
        by = list(x_val = dat[[x_col]], term = dat$term, cmp = dat[[cmp_col]]),
        FUN = safe_mean
      )
      names(agg) <- c(x_col, "term", cmp_col, metric)
      dat <- agg
      n_terms <- length(unique(dat$term))
      dat$.series <- if (n_terms == 1L) {
        as.character(dat[[cmp_col]])
      } else {
        paste0(dat[[cmp_col]], " (", dat$term, ")")
      }
      if (length(unique(dat$.series)) > max_series) {
        # Focus on first term so competing methods stay readable
        first_t <- unique(dat$term)[[1L]]
        dat <- dat[dat$term == first_t, , drop = FALSE]
        dat$.series <- as.character(dat[[cmp_col]])
        subtitle <- paste0("Term: ", first_t, " (averaged across other design factors)")
      } else {
        subtitle <- "Averaged across other design factors"
      }
      y <- dat[[metric]]
    } else {
      agg <- stats::aggregate(dat[[metric]], by = list(x_val = dat[[x_col]], term = dat$term), FUN = safe_mean)
      names(agg) <- c(x_col, "term", metric)
      dat <- agg
      dat$.series <- dat$term
      y <- dat[[metric]]
      subtitle <- "Averaged across other design factors"
    }
  } else {
    dat$.series <- dat$term
  }

  # When there is only a single x value (e.g., comparing competing models/methods
  # at one sample size), draw a horizontal comparison bar chart instead of stacked points.
  if (length(unique(dat[[x_col]])) == 1L && nrow(dat) > 1L) {
    bar_agg <- stats::aggregate(dat[[metric]], by = list(label = dat$.series), FUN = safe_mean)
    bar_agg <- bar_agg[is.finite(bar_agg$x), , drop = FALSE]
    if (nrow(bar_agg)) {
      if (is.null(path)) {
        old_par <- graphics::par(no.readonly = TRUE)
        on.exit(graphics::par(old_par), add = TRUE)
      }
      left_mar <- min(14, max(5.5, max(nchar(as.character(bar_agg$label))) * 0.48 + 1.5))
      graphics::par(mar = c(4.5, left_mar, 3.8, 2.0))
      base_pal <- c("#7A0610", "#1D4E89", "#2F855A", "#B7791F", "#6B46C1", "#008080", "#C05621", "#2D3748")
      graphics::barplot(
        bar_agg$x,
        names.arg = bar_agg$label,
        horiz = TRUE,
        las = 1,
        col = rep(base_pal, length.out = nrow(bar_agg)),
        border = NA,
        xlab = metric,
        main = paste("Monte Carlo", metric, "comparison"),
        sub = subtitle,
        cex.names = if (nrow(bar_agg) > 10L) 0.78 else 0.85
      )
      return(invisible(path))
    }
  }

  series <- unique(dat$.series)
  base_pal <- c("#7A0610", "#1D4E89", "#2F855A", "#B7791F", "#6B46C1", "#008080", "#C05621", "#2D3748")
  cols <- stats::setNames(rep(base_pal, length.out = length(series)), series)
  pchs <- stats::setNames(rep(c(19L, 17L, 15L, 18L, 1L, 2L, 0L, 5L), length.out = length(series)), series)
  ltys <- stats::setNames(rep(c(1L, 2L, 3L, 4L, 5L, 6L), length.out = length(series)), series)

  graphics::plot(
    dat[[x_col]], y,
    type = "n",
    xlab = x_label,
    ylab = metric,
    main = paste("Monte Carlo", metric, "by", tolower(x_label)),
    sub = subtitle
  )
  for (s in series) {
    piece <- dat[dat$.series == s, , drop = FALSE]
    piece <- piece[order(piece[[x_col]]), , drop = FALSE]
    graphics::lines(piece[[x_col]], piece[[metric]], type = "b", col = cols[[s]], pch = pchs[[s]], lty = ltys[[s]], lwd = 1.6)
  }
  graphics::legend("topright", legend = series, col = cols, pch = pchs, lty = ltys, lwd = 1.6, bty = "n", cex = 0.85)
  invisible(path)
}

#' @rdname plot_metric
#' @export
plot_metric_heatmap <- function(summary,
                                metric = "bias",
                                term = NULL,
                                path = NULL,
                                width = 900,
                                height = 650) {
  if (!metric %in% names(summary)) {
    stop("Metric not found in summary: ", metric, call. = FALSE)
  }
  dat <- summary
  if (!is.null(term)) {
    dat <- dat[dat$term %in% term, , drop = FALSE]
  }
  if (!nrow(dat)) {
    stop("No rows are available for the selected term(s).", call. = FALSE)
  }
  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height)
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  x_col <- resolve_plot_x_col(dat)
  x_label <- if (identical(x_col, "n")) "Sample size" else x_col
  dat$display_term <- if ("term" %in% names(dat)) dat$term else paste("Condition", dat$condition_id)
  agg <- stats::aggregate(dat[[metric]], by = list(x_val = dat[[x_col]], term = dat$display_term), FUN = safe_mean)
  names(agg) <- c("x_val", "term", metric)
  x_vals <- sort(unique(agg$x_val))
  y_vals <- unique(agg$term)
  z <- matrix(NA_real_, nrow = length(x_vals), ncol = length(y_vals), dimnames = list(x_vals, y_vals))
  for (i in seq_len(nrow(agg))) {
    z[as.character(agg$x_val[[i]]), agg$term[[i]]] <- agg[[metric]][[i]]
  }

  if (!any(is.finite(z))) {
    graphics::plot.new()
    graphics::title(main = paste("Monte Carlo", metric, "heatmap"))
    graphics::text(0.5, 0.5, paste("No finite", metric, "values available."))
    return(invisible(path))
  }

  max_label <- max(nchar(as.character(y_vals)), 0L)
  left_mar <- min(12, max(5.1, 2.5 + max_label * 0.45))
  old_par <- graphics::par(mar = c(5.1, left_mar, 4.1, 2.1))
  if (is.null(path)) {
    on.exit(graphics::par(old_par), add = TRUE)
  }

  pal <- grDevices::colorRampPalette(c("#F7FBFF", "#FEE391", "#F25C54", "#7A0610"))(64)
  graphics::image(
    x = seq_along(x_vals),
    y = seq_along(y_vals),
    z = z,
    col = pal,
    axes = FALSE,
    xlab = x_label,
    ylab = "",
    main = paste("Monte Carlo", metric, "heatmap")
  )
  graphics::axis(1, at = seq_along(x_vals), labels = x_vals)
  graphics::axis(2, at = seq_along(y_vals), labels = y_vals, las = 2, cex.axis = 0.85)
  graphics::box()
  invisible(path)
}

#' @rdname plot_metric
#' @export
plot_diagnostics <- function(diagnostics,
                             path = NULL,
                             width = 900,
                             height = 650) {
  if (is.null(diagnostics) || !nrow(diagnostics)) {
    stop("`diagnostics` must contain at least one row.", call. = FALSE)
  }
  if (!"severity" %in% names(diagnostics)) {
    stop("`diagnostics` must include a `severity` column.", call. = FALSE)
  }
  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height)
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  levels <- c("ok", "review", "warning", "error")
  counts <- table(factor(diagnostics$severity, levels = levels))
  cols <- c(ok = "#2F855A", review = "#B7791F", warning = "#F25C54", error = "#7A0610")
  graphics::barplot(
    counts,
    col = cols[names(counts)],
    border = NA,
    ylab = "Checks",
    main = "Publication diagnostic severity"
  )
  invisible(path)
}

#' Save a set of simulation figures as PNG files
#'
#' `save_metric_plots()` writes one line plot per metric.
#' `save_publication_plots()` writes a line plot and a heatmap per metric
#' plus the diagnostic severity plot.
#'
#' @inheritParams plot_metric
#' @param path Directory in which to write the PNG files. It is created when
#'   it does not exist.
#' @param metrics Metrics to plot. Defaults to whichever of bias, RMSE,
#'   coverage, power, and Type I error are present in `summary`.
#'
#' @return A named character vector of the PNG file paths written, invisibly.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
#' raw <- run_ols_simulation(spec)
#' summary <- summarize_ols_results(raw)
#'
#' figures <- file.path(tempdir(), "mcsimr-figures")
#' files <- save_metric_plots(summary, figures)
#' basename(files)
#' unlink(figures, recursive = TRUE)
#' @export
save_metric_plots <- function(summary,
                              path,
                              metrics = default_plot_metrics(summary)) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  files <- stats::setNames(file.path(path, paste0(metrics, ".png")), metrics)
  for (metric in metrics) {
    plot_metric(summary, metric = metric, path = files[[metric]])
  }
  invisible(files)
}

#' @rdname save_metric_plots
#' @export
save_publication_plots <- function(summary,
                                   diagnostics,
                                   path,
                                   metrics = default_plot_metrics(summary)) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  files <- c(
    stats::setNames(file.path(path, paste0(metrics, "-line.png")), paste0(metrics, "_line")),
    stats::setNames(file.path(path, paste0(metrics, "-heatmap.png")), paste0(metrics, "_heatmap")),
    diagnostics = file.path(path, "diagnostics.png")
  )
  for (metric in metrics) {
    plot_metric(summary, metric = metric, path = file.path(path, paste0(metric, "-line.png")))
    plot_metric_heatmap(summary, metric = metric, path = file.path(path, paste0(metric, "-heatmap.png")))
  }
  plot_diagnostics(diagnostics, path = files[["diagnostics"]])
  invisible(files)
}

default_plot_metrics <- function(summary) {
  intersect(c("bias", "rmse", "coverage", "power", "type_i_error"), names(summary))
}
