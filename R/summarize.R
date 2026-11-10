#' Summarize raw simulation results into performance metrics
#'
#' Aggregates replication-level estimates into performance measures for each
#' condition and parameter. Parameter-level measures use converged
#' replications only, and only parameters with a known population value are
#' summarized. Convergence and improper-solution rates count each replication
#' once.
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
  parameter_rows <- !is.na(results$true_value)
  x <- results[parameter_rows & results$converged, , drop = FALSE]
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
    data.frame(
      condition_id = dat$condition_id[1L],
      n = dat$n[1L],
      predictor_correlation = dat$predictor_correlation[1L],
      error_sd = dat$error_sd[1L],
      term = dat$term[1L],
      true_value = dat$true_value[1L],
      reps = nrow(dat),
      convergence_rate = mean(status[[as.character(dat$condition_id[1L])]]$converged, na.rm = TRUE),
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
#' @param metrics Metrics to include as columns.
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
  base_cols <- c("condition_id", "n", "predictor_correlation", "error_sd", "term", "true_value", "reps")
  base_cols <- c(base_cols, "estimator", "missing_rate", "missing_mechanism", "skewness", "kurtosis", "parameter_conditions")
  cols <- intersect(c(base_cols, metrics), names(summary))
  tab <- summary[, cols, drop = FALSE]
  labels <- c(
    condition_id = "Condition",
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
    improper_solution_rate = "Improper solution",
    mean_cfi = "Mean CFI",
    mean_tli = "Mean TLI",
    mean_rmsea = "Mean RMSEA",
    mean_srmr = "Mean SRMR"
  )
  names(tab) <- unname(labels[cols])

  for (nm in names(tab)) {
    if (is.numeric(tab[[nm]]) && !nm %in% c("Condition", "N", "Replications")) {
      tab[[nm]] <- format_apa_number(tab[[nm]], digits = digits)
    }
  }

  list(caption = caption, table = tab, markdown = markdown_table(tab, caption))
}

#' @rdname summarize_ols_results
#' @export
summarize_sem_results <- function(results, metrics = default_metrics("sem")) {
  parameter_rows <- !is.na(results$true_value)
  x <- results[parameter_rows & results$converged, , drop = FALSE]
  if (nrow(x) == 0L) {
    stop("No converged SEM parameter-level results were available to summarize.", call. = FALSE)
  }

  status <- condition_status_list(results)
  fit <- condition_fit_means(results)
  split_key <- interaction(
    x$condition_id, x$n, x$estimator, x$missing_rate, x$missing_mechanism,
    x$skewness, x$kurtosis,
    x$parameter_conditions, x$term,
    drop = TRUE,
    sep = "|"
  )
  groups <- split(x, split_key)

  summaries <- lapply(groups, function(dat) {
    condition_key <- as.character(dat$condition_id[1L])
    condition_status <- status[[condition_key]]
    condition_fit <- fit[[condition_key]]

    data.frame(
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
      convergence_rate = mean(condition_status$converged, na.rm = TRUE),
      improper_solution_rate = mean(condition_status$improper_solution, na.rm = TRUE),
      parameter_metrics(dat),
      mean_cfi = condition_fit[["cfi"]],
      mean_tli = condition_fit[["tli"]],
      mean_rmsea = condition_fit[["rmsea"]],
      mean_srmr = condition_fit[["srmr"]],
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, summaries)
  rownames(out) <- NULL
  out <- out[order(out$condition_id, out$term), ]
  keep <- unique(c(
    "condition_id", "n", "estimator", "missing_rate", "missing_mechanism",
    "skewness", "kurtosis",
    "parameter_conditions", "term", "true_value", "reps", metrics
  ))
  out[, intersect(keep, names(out)), drop = FALSE]
}

# Parameter-level performance measures for one condition-by-term group of
# converged replications. Monte Carlo standard errors follow Morris, White, and
# Crowther (2019).
parameter_metrics <- function(dat) {
  true <- dat$true_value[1L]
  estimate <- dat$estimate
  reps <- length(estimate)
  null_effect <- isTRUE(all.equal(true, 0))
  rejection <- mean(dat$p_value < dat$alpha[1L], na.rm = TRUE)
  coverage <- mean(dat$conf_low <= true & dat$conf_high >= true, na.rm = TRUE)
  empirical_se <- if (sum(!is.na(estimate)) > 1L) stats::sd(estimate, na.rm = TRUE) else NA_real_
  mse <- mean((estimate - true)^2, na.rm = TRUE)

  data.frame(
    mean_estimate = mean(estimate, na.rm = TRUE),
    bias = mean(estimate - true, na.rm = TRUE),
    relative_bias = if (null_effect) NA_real_ else mean((estimate - true) / true, na.rm = TRUE),
    mse = mse,
    rmse = sqrt(mse),
    empirical_se = empirical_se,
    model_se = sqrt(mean(dat$std_error^2, na.rm = TRUE)),
    coverage = coverage,
    rejection_rate = rejection,
    power = if (null_effect) NA_real_ else rejection,
    type_i_error = if (null_effect) rejection else NA_real_,
    mcse_bias = empirical_se / sqrt(reps),
    mcse_coverage = sqrt(coverage * (1 - coverage) / reps),
    mcse_rejection = sqrt(rejection * (1 - rejection) / reps),
    stringsAsFactors = FALSE
  )
}

# Replication-level status for every condition, computed once per summary.
condition_status_list <- function(results) {
  ids <- unique(results$condition_id)
  stats::setNames(lapply(ids, function(id) replication_status(results, id)), as.character(ids))
}

# Mean fit indices per condition, counting each replication once.
condition_fit_means <- function(results) {
  indices <- c("cfi", "tli", "rmsea", "srmr")
  ids <- unique(results$condition_id)
  stats::setNames(lapply(ids, function(id) {
    rows <- results[results$condition_id == id, , drop = FALSE]
    rows <- rows[!duplicated(rows$rep_id), , drop = FALSE]
    vapply(indices, function(index) {
      if (index %in% names(rows)) mean(rows[[index]], na.rm = TRUE) else NA_real_
    }, numeric(1L))
  }), as.character(ids))
}

replication_status <- function(results, condition_id) {
  rows <- results[results$condition_id == condition_id, , drop = FALSE]
  if (!nrow(rows)) {
    return(data.frame(
      rep_id = integer(),
      converged = logical(),
      improper_solution = logical(),
      stringsAsFactors = FALSE
    ))
  }
  rep_ids <- sort(unique(rows$rep_id))
  by_rep <- factor(rows$rep_id, levels = rep_ids)
  any_true <- function(x) if (all(is.na(x))) NA else any(x, na.rm = TRUE)
  improper <- if ("improper_solution" %in% names(rows)) {
    as.logical(tapply(rows$improper_solution, by_rep, any_true))
  } else {
    rep(NA, length(rep_ids))
  }
  data.frame(
    rep_id = rep_ids,
    converged = as.logical(tapply(rows$converged, by_rep, any, na.rm = TRUE)),
    improper_solution = improper,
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
    paste0("<tr>", paste0("<td>", html_escape(row), "</td>", collapse = ""), "</tr>")
  })
  paste(
    "<table>",
    paste0("<caption>", html_escape(strsplit(apa_table$caption, "\n", fixed = TRUE)[[1L]][[1L]]), "</caption>"),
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

#' Plot simulation performance metrics and diagnostics
#'
#' `plot_metric()` draws a metric against sample size with one line per
#' parameter. `plot_metric_heatmap()` shows the same metric as a sample size
#' by parameter heatmap, averaging over any other design factors.
#' `plot_diagnostics()` draws a bar chart of diagnostic severities.
#'
#' The plots use base graphics. With `path = NULL` they are drawn on the
#' current graphics device; otherwise they are written to a PNG file.
#'
#' @param summary Metric summary from [summarize_ols_results()] or
#'   [summarize_sem_results()].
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
  if (!any(is.finite(y))) {
    graphics::plot.new()
    graphics::title(main = paste("Monte Carlo", metric))
    graphics::text(0.5, 0.5, paste("No finite", metric, "values available."))
    return(invisible(path))
  }
  graphics::plot(
    dat$n, y,
    type = "n",
    xlab = "Sample size",
    ylab = metric,
    main = paste("Monte Carlo", metric, "by sample size")
  )
  terms <- unique(dat$term)
  cols <- stats::setNames(seq_along(terms), terms)
  for (tm in terms) {
    piece <- dat[dat$term == tm, , drop = FALSE]
    piece <- piece[order(piece$n), , drop = FALSE]
    graphics::lines(piece$n, piece[[metric]], type = "b", col = cols[[tm]], pch = cols[[tm]])
  }
  graphics::legend("topright", legend = terms, col = cols, pch = cols, lty = 1, bty = "n")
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

  dat$display_term <- if ("term" %in% names(dat)) dat$term else paste("Condition", dat$condition_id)
  agg <- stats::aggregate(dat[[metric]], by = list(n = dat$n, term = dat$display_term), FUN = mean, na.rm = TRUE)
  names(agg)[[3L]] <- metric
  x_vals <- sort(unique(agg$n))
  y_vals <- unique(agg$term)
  z <- matrix(NA_real_, nrow = length(x_vals), ncol = length(y_vals), dimnames = list(x_vals, y_vals))
  for (i in seq_len(nrow(agg))) {
    z[as.character(agg$n[[i]]), agg$term[[i]]] <- agg[[metric]][[i]]
  }

  if (!any(is.finite(z))) {
    graphics::plot.new()
    graphics::title(main = paste("Monte Carlo", metric, "heatmap"))
    graphics::text(0.5, 0.5, paste("No finite", metric, "values available."))
    return(invisible(path))
  }

  pal <- grDevices::colorRampPalette(c("#F7FBFF", "#FEE391", "#F25C54", "#7A0610"))(64)
  graphics::image(
    x = seq_along(x_vals),
    y = seq_along(y_vals),
    z = z,
    col = pal,
    axes = FALSE,
    xlab = "Sample size",
    ylab = "Parameter",
    main = paste("Monte Carlo", metric, "heatmap")
  )
  graphics::axis(1, at = seq_along(x_vals), labels = x_vals)
  graphics::axis(2, at = seq_along(y_vals), labels = y_vals, las = 2)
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
