#' Specify a custom Monte Carlo simulation study
#'
#' Creates a general specification for simulating and evaluating any
#' statistical model in R, including multilevel models, reliability estimators
#' (alpha and omega), location-scale models, ordinal/categorical regression,
#' or estimators from external packages. You supply the condition grid, a
#' data-generating function, and an analysis function; `mcsimr` handles
#' deterministic worker-invariant seeding, parallel clusters, atomic
#' checkpointing, run manifests, sharding, Morris, White, and Crowther (2019)
#' performance summaries, APA tables, plots, diagnostics, and Quarto export.
#'
#' @inheritParams ols_sim_spec
#' @param conditions Either a named list of factor vectors (which are fully
#'   crossed via [expand.grid()]) or a data frame with one row per condition.
#'   Reserved column names (`condition_id`, `rep_id`, `term`, `estimate`,
#'   `std_error`, `statistic`, `p_value`, `conf_low`, `conf_high`,
#'   `true_value`, `alpha`, `converged`, `error`) must not be used as
#'   condition factors.
#' @param generate A function `function(condition)` that generates one
#'   simulated data set given a one-row data frame `condition` from the
#'   condition grid.
#' @param analyze Either a single `function(data, condition)` fitting one
#'   analysis model, or a named list of `function(data, condition)` functions
#'   comparing multiple competing models/methods on the exact same simulated
#'   data sets (adding a `method` condition column with paired data-generation
#'   seeds). Each function must return either:
#'   \itemize{
#'     \item A named numeric vector of parameter estimates (for example
#'       `c(alpha = 0.81, omega = 0.84)`).
#'     \item A data frame with one row per estimand containing at least
#'       `term` and `estimate`, and optionally `std_error`, `statistic`,
#'       `p_value`, `conf_low`, `conf_high`, `true_value`, and `converged`.
#'       When `std_error` is provided without `conf_low`/`conf_high` or
#'       `p_value`, normal-theory Wald intervals at level `1 - alpha` and
#'       two-sided Wald p-values are computed automatically.
#'   }
#' @param truth Optional population truth values: `NULL` (if `analyze()`
#'   returns a `true_value` column or no truth-based metrics are needed), a
#'   named numeric vector matching `term`, or a function `function(condition)`
#'   returning a named numeric vector.
#' @param packages Optional character vector of package names required by
#'   `generate()` or `analyze()`. Parallel workers attach these packages
#'   before running replications.
#' @param model_label Short human-readable label for the model family used in
#'   summaries and draft methods text (for example `"multilevel model"` or
#'   `"location-scale regression"`).
#'
#' @return A list of class `c("mcsimr_custom_spec", "mcsimr_spec", "list")`
#'   holding the validated specification. Pass it to [run_simulation_study()],
#'   [run_custom_simulation()], [validate_simulation_design()], or
#'   [export_quarto_project()].
#'
#' @references
#' Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
#' studies to evaluate statistical methods. *Statistics in Medicine*, 38(11),
#' 2074-2102. \doi{10.1002/sim.8086}
#'
#' @seealso [custom_model_presets()], [run_custom_simulation()],
#'   [summarize_custom_results()], [ols_sim_spec()], [sem_sim_spec()]
#'
#' @examples
#' spec <- custom_sim_spec(
#'   conditions = list(n = c(30, 80), mu = c(0, 0.5)),
#'   generate = function(condition) stats::rnorm(condition$n, mean = condition$mu),
#'   analyze = function(data, condition) {
#'     fit <- stats::t.test(data, conf.level = 1 - 0.05)
#'     data.frame(
#'       term = "mean",
#'       estimate = unname(fit$estimate),
#'       std_error = stats::sd(data) / sqrt(length(data)),
#'       p_value = fit$p.value,
#'       conf_low = fit$conf.int[1],
#'       conf_high = fit$conf.int[2]
#'     )
#'   },
#'   truth = function(condition) c(mean = condition$mu),
#'   reps = 20,
#'   model_label = "one-sample t-test"
#' )
#' study <- run_simulation_study(spec)
#' summary(study)
#' @export
custom_sim_spec <- function(conditions,
                            generate,
                            analyze,
                            truth = NULL,
                            reps = 1000L,
                            alpha = 0.05,
                            seed = 20260608L,
                            packages = character(),
                            metrics = default_metrics("custom"),
                            model_label = "custom statistical model",
                            study_name = "Custom Monte Carlo Simulation",
                            research_question = "How does estimator performance vary across simulation conditions?",
                            design_rationale = default_design_rationale("custom"),
                            metric_rationale = default_metric_rationale("custom"),
                            interpretation_plan = default_interpretation_plan("custom"),
                            readiness_mode = c("teaching", "publication")) {
  readiness_mode <- match.arg(readiness_mode)
  grid <- normalize_custom_conditions(conditions)
  if (!is.function(generate)) {
    stop("`generate` must be a function taking `(condition)`.", call. = FALSE)
  }
  multi_method <- is.list(analyze) && !is.function(analyze)
  methods_list <- NULL
  data_condition_ids <- NULL
  if (multi_method) {
    if (!length(analyze) || is.null(names(analyze)) ||
        any(!nzchar(trimws(names(analyze)))) || anyDuplicated(names(analyze))) {
      stop("When `analyze` is a list of competing models, it must be a non-empty list with unique non-empty names.", call. = FALSE)
    }
    if (!all(vapply(analyze, is.function, logical(1L)))) {
      stop("Every element of the `analyze` list must be a function taking `(data, condition)`.", call. = FALSE)
    }
    if ("method" %in% names(grid)) {
      stop("`conditions` cannot contain a `method` column when `analyze` is a named list of methods.", call. = FALSE)
    }
    methods_list <- analyze
    m_names <- names(methods_list)
    n_data <- nrow(grid)
    data_ids <- seq_len(n_data)
    base_cols <- setdiff(names(grid), "condition_id")
    expanded <- grid[rep(seq_len(n_data), times = length(m_names)), base_cols, drop = FALSE]
    expanded$method <- rep(m_names, each = n_data)
    data_condition_ids <- rep(data_ids, times = length(m_names))
    expanded$condition_id <- seq_len(nrow(expanded))
    grid <- expanded[, c("condition_id", base_cols, "method"), drop = FALSE]
    rownames(grid) <- NULL
  } else if (!is.function(analyze)) {
    stop("`analyze` must be a function taking `(data, condition)` or a named list of such functions.", call. = FALSE)
  }
  if (!is.null(truth) && !is.function(truth)) {
    if (!is.numeric(truth) || is.null(names(truth)) || any(!nzchar(names(truth)))) {
      stop("`truth` must be NULL, a named numeric vector, or a function taking `(condition)`.", call. = FALSE)
    }
    truth_names <- names(truth)
    truth <- stats::setNames(as.numeric(truth), truth_names)
  }

  reps <- validate_whole_numbers(reps, "reps", min_value = 1L, scalar = TRUE)
  alpha <- validate_finite_numeric(
    alpha, "alpha", scalar = TRUE,
    lower = 0, upper = 1, lower_open = TRUE, upper_open = TRUE
  )
  seed <- validate_whole_numbers(seed, "seed", min_value = -.Machine$integer.max, scalar = TRUE)
  if (!is.character(packages) || any(is.na(packages))) {
    stop("`packages` must be a character vector of package names.", call. = FALSE)
  }
  packages <- unique(trimws(packages[nzchar(trimws(packages))]))
  bad_pkgs <- packages[!grepl("^[A-Za-z][A-Za-z0-9.]*$", packages)]
  if (length(bad_pkgs)) {
    stop("Invalid R package name(s) in `packages`: ", paste(bad_pkgs, collapse = ", "), call. = FALSE)
  }
  metrics <- validate_metrics(metrics, "custom")
  model_label <- validate_scalar_string(model_label, "model_label")

  spec <- list(
    type = "custom",
    model_label = model_label,
    study_name = as.character(study_name)[1L],
    research_question = as.character(research_question)[1L],
    design_rationale = as.character(design_rationale)[1L],
    metric_rationale = as.character(metric_rationale)[1L],
    interpretation_plan = as.character(interpretation_plan)[1L],
    readiness_mode = readiness_mode,
    conditions = grid,
    condition_cols = setdiff(names(grid), "condition_id"),
    data_condition_ids = data_condition_ids,
    method_names = if (multi_method) names(methods_list) else NULL,
    generate = generate,
    analyze = analyze,
    truth = truth,
    packages = packages,
    n = if ("n" %in% names(grid) && is.numeric(grid$n)) sort(unique(as.integer(grid$n))) else NULL,
    reps = reps,
    alpha = alpha,
    seed = seed,
    metrics = metrics,
    created_at = as.character(Sys.time())
  )

  class(spec) <- c("mcsimr_custom_spec", "mcsimr_spec", "list")
  spec
}

is_custom_spec <- function(spec) {
  identical(spec$type, "custom") || inherits(spec, "mcsimr_custom_spec")
}

validate_custom_spec <- function(spec) {
  if (!is_custom_spec(spec)) {
    stop("`spec` must be created by custom_sim_spec().", call. = FALSE)
  }
  if (!is.data.frame(spec$conditions) || !nrow(spec$conditions)) {
    stop("Custom specification must have a non-empty `conditions` data frame.", call. = FALSE)
  }
  valid_analyze <- is.function(spec$analyze) ||
    (is.list(spec$analyze) && length(spec$analyze) > 0L && all(vapply(spec$analyze, is.function, logical(1L))))
  if (!is.function(spec$generate) || !valid_analyze) {
    stop("Custom specification must supply `generate` and `analyze` function(s).", call. = FALSE)
  }
  invisible(spec)
}

normalize_custom_conditions <- function(conditions) {
  reserved <- c(
    "condition_id", "rep_id", "term", "estimate", "std_error",
    "statistic", "p_value", "conf_low", "conf_high",
    "true_value", "alpha", "converged", "error"
  )
  if (is.data.frame(conditions)) {
    grid <- conditions
    if (!nrow(grid) || !ncol(grid)) {
      stop("`conditions` data frame must have at least one row and one column.", call. = FALSE)
    }
    if ("condition_id" %in% names(grid)) {
      grid$condition_id <- NULL
    }
  } else if (is.list(conditions)) {
    if (!length(conditions) || is.null(names(conditions)) || any(!nzchar(trimws(names(conditions))))) {
      stop("`conditions` list must be a non-empty named list of condition factor vectors.", call. = FALSE)
    }
    bad_len <- vapply(conditions, length, integer(1L)) == 0L
    if (any(bad_len)) {
      stop(
        "Condition factor(s) cannot be empty: ",
        paste(names(conditions)[bad_len], collapse = ", "),
        call. = FALSE
      )
    }
    grid <- expand.grid(conditions, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  } else {
    stop("`conditions` must be a named list of factor vectors or a data frame.", call. = FALSE)
  }

  clash <- intersect(names(grid), reserved)
  if (length(clash)) {
    stop(
      "`conditions` uses reserved column name(s): ",
      paste(clash, collapse = ", "),
      call. = FALSE
    )
  }
  if (anyDuplicated(names(grid))) {
    stop("`conditions` column names must be unique.", call. = FALSE)
  }

  grid$condition_id <- seq_len(nrow(grid))
  cols <- c("condition_id", setdiff(names(grid), "condition_id"))
  grid <- grid[, cols, drop = FALSE]
  rownames(grid) <- NULL
  grid
}

custom_condition_grid <- function(spec) {
  validate_custom_spec(spec)
  spec$conditions
}

run_custom_replication <- function(spec, condition, rep_id, pregenerated_data = NULL, validated = FALSE) {
  if (!isTRUE(validated)) {
    validate_custom_spec(spec)
  }
  # When comparing multiple methods, share the data-generation seed across
  # methods on the same data condition (paired simulation), then use the
  # condition-specific seed for any stochastic analysis step.
  data_cid <- if (!is.null(spec$data_condition_ids) &&
      length(spec$data_condition_ids) >= condition$condition_id) {
    spec$data_condition_ids[[condition$condition_id]]
  } else {
    condition$condition_id
  }
  local_replication_seed(spec$seed, data_cid, rep_id)

  if (!is.null(pregenerated_data)) {
    dat <- pregenerated_data
  } else {
    dat <- tryCatch(spec$generate(condition), error = identity)
  }
  if (inherits(dat, "error")) {
    return(custom_error_row(spec, condition, rep_id, paste("Data generation failed:", conditionMessage(dat))))
  }

  ana_fn <- if (is.list(spec$analyze) && !is.function(spec$analyze)) {
    m_name <- as.character(condition$method)[1L]
    if (!m_name %in% names(spec$analyze)) {
      return(custom_error_row(spec, condition, rep_id, paste("Unknown analysis method:", m_name)))
    }
    local_replication_seed(spec$seed, condition$condition_id, rep_id)
    spec$analyze[[m_name]]
  } else {
    spec$analyze
  }

  t0 <- proc.time()[["elapsed"]]
  raw_est <- tryCatch(ana_fn(dat, condition), error = identity)
  elapsed_sec <- max(0, as.numeric(proc.time()[["elapsed"]] - t0))
  if (inherits(raw_est, "error")) {
    return(custom_error_row(spec, condition, rep_id, paste("Analysis failed:", conditionMessage(raw_est)), runtime_sec = elapsed_sec))
  }

  est <- tryCatch(
    normalize_custom_estimates(raw_est, spec = spec, condition = condition),
    error = identity
  )
  if (inherits(est, "error")) {
    return(custom_error_row(spec, condition, rep_id, conditionMessage(est), runtime_sec = elapsed_sec))
  }

  cond_cols <- spec$condition_cols
  cond_df <- condition[rep(1L, nrow(est)), c("condition_id", cond_cols), drop = FALSE]
  rownames(cond_df) <- NULL

  out <- cbind(
    cond_df,
    data.frame(
      rep_id = as.integer(rep_id),
      term = est$term,
      estimate = est$estimate,
      std_error = est$std_error,
      statistic = est$statistic,
      p_value = est$p_value,
      conf_low = est$conf_low,
      conf_high = est$conf_high,
      true_value = est$true_value,
      alpha = spec$alpha,
      converged = est$converged,
      runtime_sec = elapsed_sec,
      error = NA_character_,
      stringsAsFactors = FALSE
    )
  )
  rownames(out) <- NULL
  out
}

normalize_custom_estimates <- function(raw_est, spec, condition) {
  if (is.numeric(raw_est) && !is.matrix(raw_est)) {
    nms <- names(raw_est)
    if (is.null(nms) || any(!nzchar(nms))) {
      nms <- paste0("param_", seq_along(raw_est))
    }
    est <- data.frame(
      term = as.character(nms),
      estimate = as.numeric(unname(raw_est)),
      stringsAsFactors = FALSE
    )
  } else if (is.data.frame(raw_est)) {
    est <- raw_est
    if (!nrow(est)) {
      stop("`analyze()` returned a zero-row data frame.", call. = FALSE)
    }
    if (!all(c("term", "estimate") %in% names(est))) {
      stop("Data frame returned by `analyze()` must contain `term` and `estimate` columns.", call. = FALSE)
    }
    est$term <- as.character(est$term)
    est$estimate <- as.numeric(est$estimate)
  } else {
    stop("`analyze()` must return a named numeric vector or a data frame with `term` and `estimate`.", call. = FALSE)
  }

  n_rows <- nrow(est)
  est$std_error <- if ("std_error" %in% names(est)) as.numeric(est$std_error) else rep(NA_real_, n_rows)
  est$statistic <- if ("statistic" %in% names(est)) {
    as.numeric(est$statistic)
  } else {
    ifelse(is.finite(est$std_error) & est$std_error > 0, est$estimate / est$std_error, NA_real_)
  }
  est$p_value <- if ("p_value" %in% names(est)) {
    as.numeric(est$p_value)
  } else {
    ifelse(is.finite(est$statistic), 2 * stats::pnorm(-abs(est$statistic)), NA_real_)
  }
  z_crit <- stats::qnorm(1 - spec$alpha / 2)
  est$conf_low <- if ("conf_low" %in% names(est)) {
    as.numeric(est$conf_low)
  } else {
    ifelse(is.finite(est$std_error) & est$std_error > 0, est$estimate - z_crit * est$std_error, NA_real_)
  }
  est$conf_high <- if ("conf_high" %in% names(est)) {
    as.numeric(est$conf_high)
  } else {
    ifelse(is.finite(est$std_error) & est$std_error > 0, est$estimate + z_crit * est$std_error, NA_real_)
  }

  if (!"true_value" %in% names(est)) {
    truth_vals <- resolve_custom_truth(spec$truth, condition)
    est$true_value <- if (length(truth_vals)) {
      as.numeric(unname(truth_vals[est$term]))
    } else {
      rep(NA_real_, n_rows)
    }
  } else {
    est$true_value <- as.numeric(est$true_value)
  }

  if ("converged" %in% names(est)) {
    est$converged <- as.logical(est$converged)
  } else {
    est$converged <- rep(TRUE, n_rows)
  }
  est
}

resolve_custom_truth <- function(truth, condition) {
  if (is.null(truth)) {
    return(numeric())
  }
  vals <- if (is.function(truth)) truth(condition) else truth
  if (is.null(vals) || !length(vals)) {
    return(numeric())
  }
  if (!is.numeric(vals) || is.null(names(vals))) {
    stop("`truth` must return a named numeric vector.", call. = FALSE)
  }
  vals
}

custom_error_row <- function(spec, condition, rep_id, error, converged = FALSE, runtime_sec = NA_real_) {
  cond_df <- condition[1L, c("condition_id", spec$condition_cols), drop = FALSE]
  rownames(cond_df) <- NULL
  cbind(
    cond_df,
    data.frame(
      rep_id = as.integer(rep_id),
      term = NA_character_,
      estimate = NA_real_,
      std_error = NA_real_,
      statistic = NA_real_,
      p_value = NA_real_,
      conf_low = NA_real_,
      conf_high = NA_real_,
      true_value = NA_real_,
      alpha = spec$alpha,
      converged = converged,
      runtime_sec = runtime_sec,
      error = as.character(error)[1L],
      stringsAsFactors = FALSE
    )
  )
}

#' @rdname run_ols_simulation
#' @export
run_custom_simulation <- function(spec,
                                  workers = 1L,
                                  checkpoint_dir = NULL,
                                  resume = TRUE,
                                  condition_ids = NULL) {
  validate_custom_spec(spec)
  grid <- subset_condition_grid(custom_condition_grid(spec), condition_ids = condition_ids)
  run_condition_grid(spec, grid, workers = workers, checkpoint_dir = checkpoint_dir, resume = resume)
}

#' @rdname summarize_ols_results
#' @export
summarize_custom_results <- function(results, metrics = default_metrics("custom")) {
  metrics <- validate_metrics(metrics, "custom")
  converged_rows <- !is.na(results$converged) & results$converged & !is.na(results$term)
  x <- results[converged_rows, , drop = FALSE]
  if (nrow(x) == 0L) {
    stop("No converged custom parameter-level results were available to summarize.", call. = FALSE)
  }

  result_cols <- c(
    "rep_id", "term", "estimate", "std_error", "statistic", "p_value",
    "conf_low", "conf_high", "true_value", "alpha", "converged", "runtime_sec", "error"
  )
  cond_cols <- setdiff(names(results), result_cols)
  if (!"condition_id" %in% cond_cols) {
    cond_cols <- c("condition_id", cond_cols)
  }

  status <- condition_status_list(results)
  split_key <- interaction(x$condition_id, x$term, drop = TRUE, sep = "\r")
  groups <- split(x, split_key)

  summaries <- lapply(groups, function(dat) {
    cond_part <- dat[1L, cond_cols, drop = FALSE]
    rownames(cond_part) <- NULL
    has_truth <- !all(is.na(dat$true_value))
    pm <- if (has_truth) {
      parameter_metrics(dat)
    } else {
      parameter_metrics_no_truth(dat)
    }
    st_c <- status[[as.character(dat$condition_id[1L])]]
    cbind(
      cond_part,
      data.frame(
        term = dat$term[1L],
        true_value = if (has_truth) dat$true_value[1L] else NA_real_,
        reps = nrow(dat),
        convergence_rate = safe_mean(st_c$converged),
        mean_runtime_sec = safe_mean(st_c$runtime_sec),
        total_runtime_sec = safe_sum(st_c$runtime_sec),
        pm,
        stringsAsFactors = FALSE
      )
    )
  })

  out <- do.call(rbind, summaries)
  rownames(out) <- NULL
  out <- out[order(out$condition_id, out$term), , drop = FALSE]
  rownames(out) <- NULL
  keep <- unique(c(cond_cols, "term", "true_value", "reps", metrics))
  out[, intersect(keep, names(out)), drop = FALSE]
}

parameter_metrics_no_truth <- function(dat) {
  estimate <- dat$estimate
  valid_est <- is.finite(estimate)
  n_est <- sum(valid_est)
  rej_vec <- dat$p_value < dat$alpha[1L]
  n_rej <- sum(!is.na(rej_vec))
  rejection <- if (n_rej > 0L) mean(rej_vec, na.rm = TRUE) else NA_real_
  empirical_se <- if (n_est > 1L) stats::sd(estimate[valid_est]) else NA_real_
  valid_se <- is.finite(dat$std_error)
  model_se <- if (any(valid_se)) sqrt(mean(dat$std_error[valid_se]^2)) else NA_real_

  data.frame(
    mean_estimate = if (n_est > 0L) mean(estimate[valid_est]) else NA_real_,
    bias = NA_real_,
    relative_bias = NA_real_,
    mse = NA_real_,
    rmse = NA_real_,
    empirical_se = empirical_se,
    model_se = model_se,
    coverage = NA_real_,
    rejection_rate = rejection,
    power = NA_real_,
    type_i_error = NA_real_,
    mcse_bias = NA_real_,
    mcse_coverage = NA_real_,
    mcse_rejection = if (is.finite(rejection) && n_rej > 0L) sqrt(rejection * (1 - rejection) / n_rej) else NA_real_,
    stringsAsFactors = FALSE
  )
}

spec_for_yaml <- function(spec) {
  out <- unclass(spec)
  for (nm in names(out)) {
    if (is.function(out[[nm]])) {
      out[[nm]] <- paste(deparse(out[[nm]]), collapse = "\n")
    } else if (is.list(out[[nm]]) && length(out[[nm]]) && all(vapply(out[[nm]], is.function, logical(1L)))) {
      out[[nm]] <- lapply(out[[nm]], function(fn) paste(deparse(fn), collapse = "\n"))
    }
  }
  out
}
