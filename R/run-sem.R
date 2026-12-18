lavaan_runtime_available <- function() {
  cores <- tryCatch(parallel::detectCores(), error = function(e) NA_integer_)
  is.finite(cores) && cores >= 1L
}

lavaan_runtime_error <- function() {
  paste(
    "lavaan could not initialize because parallel::detectCores() did not return",
    "a finite core count in this R session. Try running in an R session where",
    "core detection is available, or update lavaan if a fix is available."
  )
}

prepare_sem_condition <- function(spec, condition, full_grid = NULL) {
  data_cid <- condition$condition_id
  if (!is.null(spec$fitted_models) && length(spec$fitted_models) > 1L) {
    if (is.null(full_grid)) full_grid <- sem_condition_grid(spec)
    dcids <- attr(full_grid, "data_condition_ids")
    if (!is.null(dcids) && length(dcids) >= condition$condition_id) {
      data_cid <- dcids[[condition$condition_id]]
    }
  }
  conditioned_population <- tryCatch(
    apply_sem_parameter_conditions(
      population_model = spec$population_model,
      parameter_conditions = spec$parameter_conditions,
      condition = condition
    ),
    error = identity
  )
  if (inherits(conditioned_population, "error")) {
    return(list(data_cid = data_cid, pop_error = conditioned_population))
  }
  pop_pt <- if (is.data.frame(conditioned_population)) {
    conditioned_population
  } else {
    lavaan::lavaanify(conditioned_population, fixed.x = FALSE)
  }
  true_values <- sem_true_values(pop_pt)
  pop_has_latents <- any(pop_pt$op == "=~")
  active_fitted_model <- if (!is.null(spec$fitted_models) && "fitted_model" %in% names(condition)) {
    spec$fitted_models[[as.character(condition$fitted_model)[1L]]]
  } else {
    spec$fitted_model
  }
  list(
    data_cid = data_cid,
    pop_error = NULL,
    conditioned_population = conditioned_population,
    pop_pt = pop_pt,
    true_values = true_values,
    pop_has_latents = pop_has_latents,
    active_fitted_model = active_fitted_model
  )
}

run_sem_replication <- function(spec, condition, rep_id, prep = NULL, pregenerated_data = NULL) {
  if (is.null(prep)) {
    validate_sem_spec(spec)
    prep <- prepare_sem_condition(spec, condition)
  }
  local_replication_seed(spec$seed, prep$data_cid, rep_id)
  if (!lavaan_runtime_available()) {
    return(sem_error_row(spec, condition, rep_id, lavaan_runtime_error()))
  }
  if (!is.null(prep$pop_error)) {
    return(sem_error_row(spec, condition, rep_id, conditionMessage(prep$pop_error)))
  }
  conditioned_population <- prep$conditioned_population

  if (!is.null(pregenerated_data)) {
    dat <- pregenerated_data$dat
    missingness <- pregenerated_data$missingness
  } else {
    dat <- tryCatch(
      simulate_sem_data(
        spec = spec,
        model = conditioned_population,
        n = condition$n,
        skewness = condition$skewness,
        kurtosis = condition$kurtosis
      ),
      error = identity
    )
    if (inherits(dat, "error")) {
      return(sem_error_row(spec, condition, rep_id, conditionMessage(dat)))
    }
    dat <- apply_sem_missing(
      dat = dat,
      rate = condition$missing_rate,
      mechanism = condition$missing_mechanism,
      targets = spec$missing_targets,
      driver = spec$missing_driver,
      slope = spec$missing_slope,
      exclude = spec$group_variable
    )
    missingness <- sem_missingness_summary(
      dat,
      targets = spec$missing_targets,
      driver = spec$missing_driver,
      mechanism = condition$missing_mechanism,
      exclude = spec$group_variable
    )
  }

  fit_args <- list(
    model = prep$active_fitted_model,
    data = dat,
    estimator = condition$estimator,
    missing = spec$missing,
    std.lv = spec$std_lv,
    warn = FALSE
  )
  if (!is.null(spec$ordered)) {
    fit_args$ordered <- spec$ordered
  }
  if (!is.null(spec$group_variable)) {
    fit_args$group <- spec$group_variable
  }
  t0 <- proc.time()[["elapsed"]]
  fit <- tryCatch(
    do.call(lavaan::sem, fit_args),
    error = identity
  )
  if (inherits(fit, "error")) {
    elapsed_sec <- max(0, as.numeric(proc.time()[["elapsed"]] - t0))
    return(sem_error_row(spec, condition, rep_id, conditionMessage(fit), runtime_sec = elapsed_sec))
  }

  converged <- isTRUE(lavaan::lavInspect(fit, "converged"))
  pe <- tryCatch(
    lavaan::parameterEstimates(fit, ci = TRUE, level = 1 - spec$alpha),
    error = identity
  )
  elapsed_sec <- max(0, as.numeric(proc.time()[["elapsed"]] - t0))
  if (inherits(pe, "error")) {
    return(sem_error_row(spec, condition, rep_id, conditionMessage(pe), converged = converged, runtime_sec = elapsed_sec))
  }

  true_values <- prep$true_values
  if ("group" %in% names(pe) && !is.null(spec$group_labels)) {
    lav_labels <- tryCatch(lavaan::lavInspect(fit, "group.label"), error = function(e) character())
    labels <- if (length(lav_labels) >= max(pe$group, na.rm = TRUE)) lav_labels else spec$group_labels
    pe$group_label <- labels[pe$group]
  } else {
    pe$group_label <- NA_character_
  }
  pe$term <- paste(pe$lhs, pe$op, pe$rhs)
  pe$term <- ifelse(
    is.na(pe$group_label),
    pe$term,
    paste0(pe$term, " [", pe$group_label, "]")
  )
  if (!prep$pop_has_latents && any(pe$op == "=~")) {
    # Direct covariance/mean matrix DGM: population syntax defines total observed
    # variances and covariances rather than latent loadings or residual variances.
    pe$true_value <- NA_real_
  } else {
    pe$true_value <- sem_lookup_true_values(true_values, pe$lhs, pe$op, pe$rhs)
    # Parameters fixed by the fitted model (marker loadings, standardized latent
    # variances, user constraints) are not estimates, so they are never scored.
    pe$true_value[!sem_free_parameter(fit, pe)] <- NA_real_
  }

  fit_indices <- sem_fit_indices(fit)
  improper <- sem_improper_solution(pe, fit = fit)

  out <- data.frame(
    condition_id = condition$condition_id,
    n = condition$n,
    estimator = condition$estimator,
    missing_rate = condition$missing_rate,
    missing_mechanism = condition$missing_mechanism,
    skewness = condition$skewness,
    kurtosis = condition$kurtosis,
    parameter_conditions = condition$parameter_conditions,
    rep_id = rep_id,
    group = pe$group_label,
    term = pe$term,
    lhs = pe$lhs,
    op = pe$op,
    rhs = pe$rhs,
    estimate = pe$est,
    std_error = pe$se,
    statistic = pe$z,
    p_value = pe$pvalue,
    conf_low = pe$ci.lower,
    conf_high = pe$ci.upper,
    true_value = unname(pe$true_value),
    alpha = spec$alpha,
    converged = converged,
    improper_solution = improper,
    observed_missing_rate = missingness$observed_missing_rate,
    missing_cells = missingness$missing_cells,
    total_cells = missingness$total_cells,
    missing_target_cells = missingness$missing_target_cells,
    total_target_cells = missingness$total_target_cells,
    observed_target_missing_rate = missingness$observed_target_missing_rate,
    cfi = fit_indices[["cfi"]],
    tli = fit_indices[["tli"]],
    rmsea = fit_indices[["rmsea"]],
    srmr = fit_indices[["srmr"]],
    runtime_sec = elapsed_sec,
    error = NA_character_,
    stringsAsFactors = FALSE
  )
  if ("fitted_model" %in% names(condition)) {
    out$fitted_model <- as.character(condition$fitted_model)[1L]
    out <- out[, c("condition_id", "fitted_model", setdiff(names(out), c("condition_id", "fitted_model"))), drop = FALSE]
  }
  out
}

run_sem_condition <- function(spec, condition, workers = 1L) {
  validate_sem_spec(spec)
  run_condition_replications(spec, condition, workers = workers)
}

simulate_sem_data <- function(spec, model, n, skewness = 0, kurtosis = 0) {
  if (is.null(spec$group_variable)) {
    dat <- lavaan::simulateData(
      model = model,
      sample.nobs = n,
      skewness = sem_moment_arg(skewness),
      kurtosis = sem_moment_arg(kurtosis)
    )
    if (!is.null(spec$ordered) && !sem_model_has_thresholds(model)) {
      dat <- discretize_ordered_indicators(
        dat,
        ordered = spec$ordered,
        categories = spec$ordered_categories,
        thresholds = spec$ordered_thresholds
      )
    }
    return(dat)
  }

  group_labels <- spec$group_labels
  group_n <- sem_group_sample_sizes(n, group_labels, spec$group_proportions)
  pieces <- lapply(seq_along(group_labels), function(i) {
    dat <- lavaan::simulateData(
      model = model,
      sample.nobs = group_n[[i]],
      skewness = sem_moment_arg(skewness),
      kurtosis = sem_moment_arg(kurtosis)
    )
    if (!is.null(spec$ordered) && !sem_model_has_thresholds(model)) {
      dat <- discretize_ordered_indicators(
        dat,
        ordered = spec$ordered,
        categories = spec$ordered_categories,
        thresholds = spec$ordered_thresholds
      )
    }
    dat[[spec$group_variable]] <- group_labels[[i]]
    dat
  })
  out <- do.call(rbind, pieces)
  rownames(out) <- NULL
  out
}

sem_model_has_thresholds <- function(model) {
  if (is.data.frame(model)) {
    return(any(model$op == "|"))
  }
  grepl("\\|", paste(as.character(model), collapse = "\n"))
}

discretize_ordered_indicators <- function(dat,
                                          ordered = TRUE,
                                          categories = 5L,
                                          thresholds = NULL,
                                          exclude = NULL) {
  vars <- setdiff(names(dat), as.character(exclude))
  targets <- if (isTRUE(ordered)) {
    vars
  } else {
    intersect(as.character(ordered), vars)
  }
  if (!length(targets)) {
    return(dat)
  }
  thr <- if (!is.null(thresholds)) {
    as.numeric(thresholds)
  } else {
    k <- if (is.null(categories)) 5L else as.integer(categories)[1L]
    stats::qnorm(seq(1 / k, (k - 1) / k, length.out = k - 1L))
  }
  levels <- seq_len(length(thr) + 1L)
  out <- dat
  for (col in targets) {
    x <- as.numeric(out[[col]])
    codes <- findInterval(x, thr) + 1L
    out[[col]] <- ordered(codes, levels = levels)
  }
  out
}

sem_group_sample_sizes <- function(n, group_labels, group_proportions = NULL) {
  n <- as.integer(n)[1L]
  k <- length(group_labels)
  if (is.null(group_proportions)) {
    group_proportions <- rep(1 / k, k)
  }
  if (n < k) {
    stop("Sample size `n` must be at least the number of groups.", call. = FALSE)
  }
  # Reserve one observation per group, then allocate the remainder by largest
  # fractional part so counts are positive and sum exactly to n.
  target <- pmax(1, n * group_proportions)
  extra <- n - k
  raw <- extra * (group_proportions / sum(group_proportions))
  counts <- 1L + as.integer(floor(raw))
  remainder <- n - sum(counts)
  if (remainder > 0L) {
    ord <- order(raw - floor(raw), target, decreasing = TRUE)
    counts[ord[seq_len(remainder)]] <- counts[ord[seq_len(remainder)]] + 1L
  }
  counts
}

#' @rdname run_ols_simulation
#' @export
run_sem_simulation <- function(spec,
                               workers = 1L,
                               checkpoint_dir = NULL,
                               resume = TRUE,
                               condition_ids = NULL) {
  validate_sem_spec(spec)
  grid <- subset_condition_grid(sem_condition_grid(spec), condition_ids = condition_ids)
  run_condition_grid(spec, grid, workers = workers, checkpoint_dir = checkpoint_dir, resume = resume)
}

sem_true_values <- function(population_model) {
  if (is.data.frame(population_model)) {
    tab <- population_model
  } else {
    tab <- lavaan::lavaanify(population_model, fixed.x = FALSE)
  }
  keep <- !is.na(tab$ustart) & tab$op %in% c("=~", "~", "~~", "~1")
  vals <- tab$ustart[keep]
  names(vals) <- sem_param_key(tab$lhs[keep], tab$op[keep], tab$rhs[keep])
  vals
}

#' Map fitted SEM parameters to their population values
#'
#' Shows which parameters of the fitted model have an explicit population
#' value in the population model. Only those parameters are scored for bias,
#' coverage, and rejection rates, so the table is a quick audit of what a
#' simulation can and cannot say about parameter recovery.
#'
#' @param population_model lavaan model syntax with numeric population values.
#' @param fitted_model lavaan model syntax for the fitted model. Defaults to
#'   the population model.
#' @param std_lv Whether the fitted model identifies latent variables by
#'   fixing their variances to one, as in [sem_sim_spec()].
#'
#' @details
#' Parameters that the fitted model fixes, such as marker loadings or the
#' latent variances under `std_lv = TRUE`, are not estimates and are never
#' scored. If a fixed value differs from the population value, the remaining
#' parameters of that latent variable are estimated on a different scale than
#' their population values. [simulation_readiness()] warns about this.
#'
#' @return A data frame with one row per fitted parameter, including the
#'   variances and covariances that lavaan adds automatically, and the columns
#'   `lhs`, `op`, `rhs`, `key` (the three joined by `|`), `free` (whether the
#'   fitted model estimates the parameter; `NA` when no fitted model is
#'   given), `truth_available` (logical), `true_value` (`NA` when no
#'   population value was found), and `truth_note`.
#'
#' @examples
#' preset <- sem_model_preset("one_factor_cfa")
#' sem_truth_map(preset$population_model, preset$fitted_model)
#' @export
sem_truth_map <- function(population_model, fitted_model = NULL, std_lv = TRUE) {
  true_values <- sem_true_values(population_model)
  if (is.null(fitted_model)) {
    tab <- lavaan::lavaanify(population_model, fixed.x = FALSE)
    tab$free <- NA_integer_
  } else {
    tab <- lavaan::lavaanify(fitted_model, fixed.x = FALSE, auto = TRUE, std.lv = isTRUE(std_lv))
  }
  keep <- tab$op %in% c("=~", "~", "~~", "~1")
  tab <- tab[keep, , drop = FALSE]
  keys <- sem_param_key(tab$lhs, tab$op, tab$rhs)
  mapped_truth <- sem_lookup_true_values(true_values, tab$lhs, tab$op, tab$rhs)
  out <- data.frame(
    lhs = tab$lhs,
    op = tab$op,
    rhs = tab$rhs,
    key = keys,
    free = if (all(is.na(tab$free))) NA else tab$free > 0L,
    truth_available = !is.na(mapped_truth),
    true_value = mapped_truth,
    stringsAsFactors = FALSE
  )
  out$truth_note <- ifelse(
    out$truth_available,
    "explicit population value found",
    "no explicit population value found; parameter is omitted from bias/coverage summaries"
  )
  fixed <- !is.na(out$free) & !out$free
  out$truth_note[fixed] <- "fixed in the fitted model; not estimated, so omitted from bias/coverage summaries"
  out <- unique(out)
  rownames(out) <- NULL
  out
}

sem_free_parameter <- function(fit, pe) {
  pt <- lavaan::parTable(fit)
  group <- function(tab) if ("group" %in% names(tab)) tab$group else rep(1L, nrow(tab))
  free_keys <- paste(sem_canonical_key(pt$lhs, pt$op, pt$rhs), group(pt), sep = "|")[pt$free > 0L]
  paste(sem_canonical_key(pe$lhs, pe$op, pe$rhs), group(pe), sep = "|") %in% free_keys
}

sem_param_key <- function(lhs, op, rhs) {
  paste(lhs, op, rhs, sep = "|")
}

sem_canonical_key <- function(lhs, op, rhs) {
  sym <- op == "~~" & lhs != rhs
  a <- ifelse(sym & lhs > rhs, rhs, lhs)
  b <- ifelse(sym & lhs > rhs, lhs, rhs)
  paste(a, op, b, sep = "|")
}

sem_lookup_true_values <- function(true_values, lhs, op, rhs) {
  direct <- unname(true_values[sem_param_key(lhs, op, rhs)])
  miss <- is.na(direct) & op == "~~" & lhs != rhs
  if (any(miss)) {
    direct[miss] <- unname(true_values[sem_param_key(rhs[miss], op[miss], lhs[miss])])
  }
  as.numeric(direct)
}

sem_fit_indices <- function(fit) {
  wanted <- c("cfi", "tli", "rmsea", "srmr")
  out <- stats::setNames(rep(NA_real_, length(wanted)), wanted)
  vals <- tryCatch(lavaan::fitMeasures(fit, wanted), error = function(e) out)
  out[names(vals)] <- vals
  out
}

sem_improper_solution <- function(pe, fit = NULL) {
  variances <- pe[pe$op == "~~" & pe$lhs == pe$rhs, , drop = FALSE]
  if (any(is.finite(variances$est) & variances$est < 0)) {
    return(TRUE)
  }
  if (!is.null(fit)) {
    post_ok <- tryCatch(
      suppressWarnings(lavaan::lavInspect(fit, "post.check")),
      error = function(e) NA
    )
    if (identical(post_ok, FALSE)) {
      return(TRUE)
    }
  }
  FALSE
}

sem_moment_arg <- function(x) {
  if (length(x) == 0L || all(is.na(x)) || isTRUE(all.equal(as.numeric(x), 0))) {
    return(NULL)
  }
  as.numeric(x)
}

apply_mcar_missing <- function(dat, rate) {
  apply_sem_missing(dat = dat, rate = rate, mechanism = "mcar")
}

apply_sem_missing <- function(dat,
                              rate,
                              mechanism = "mcar",
                              targets = NULL,
                              driver = NULL,
                              slope = 1,
                              exclude = NULL) {
  rate <- as.numeric(rate)[1L]
  if (is.na(rate) || rate <= 0) {
    return(dat)
  }
  mechanism <- match.arg(tolower(mechanism), c("none", "mcar", "mar", "mnar"))
  if (identical(mechanism, "none")) {
    return(dat)
  }

  resolved <- resolve_missing_targets(
    dat,
    targets = targets,
    driver = driver,
    mechanism = mechanism,
    exclude = exclude
  )
  target_names <- resolved$targets
  if (!length(target_names)) {
    return(dat)
  }

  out <- dat
  if (identical(mechanism, "mcar")) {
    mask <- matrix(
      stats::runif(nrow(out) * length(target_names)) < rate,
      nrow = nrow(out),
      ncol = length(target_names)
    )
    for (j in seq_along(target_names)) {
      out[[target_names[[j]]]][mask[, j]] <- NA
    }
    return(out)
  }

  if (identical(mechanism, "mar")) {
    z <- standardize_for_missing(out[[resolved$driver]])
    probs <- missing_probabilities(z, rate = rate, slope = slope)
    for (target in target_names) {
      out[[target]][stats::runif(nrow(out)) < probs] <- NA
    }
    return(out)
  }

  for (target in target_names) {
    z <- standardize_for_missing(out[[target]])
    probs <- missing_probabilities(z, rate = rate, slope = slope)
    out[[target]][stats::runif(nrow(out)) < probs] <- NA
  }
  out
}

resolve_missing_targets <- function(dat, targets = NULL, driver = NULL, mechanism = "mcar", exclude = NULL) {
  vars <- names(dat)
  if (is.null(vars)) {
    stop("Generated data must have column names for missing-data mechanisms.", call. = FALSE)
  }
  if (!is.null(exclude) && length(exclude)) {
    vars <- setdiff(vars, as.character(exclude))
  }
  if (!length(vars)) {
    return(list(targets = character(), driver = NA_character_))
  }

  has_driver <- !is.null(driver) && length(driver) >= 1L && !is.na(driver[1L]) && nzchar(driver[1L])
  if (has_driver) {
    driver <- as.character(driver)[1L]
    if (!driver %in% vars) {
      stop("Missing-data driver not found in generated data: ", driver, call. = FALSE)
    }
  }

  if (is.null(targets) || !length(targets) || identical(targets, "")) {
    if (identical(mechanism, "mar") && length(vars) > 1L) {
      targets <- if (has_driver) setdiff(vars, driver) else vars[-1L]
    } else {
      targets <- vars
    }
  }
  targets <- intersect(as.character(targets), vars)

  if (!has_driver) {
    driver <- setdiff(vars, targets)[1L]
    if (is.na(driver)) {
      driver <- vars[1L]
    }
  }

  list(targets = targets, driver = driver)
}

standardize_for_missing <- function(x) {
  x <- as.numeric(x)
  s <- stats::sd(x, na.rm = TRUE)
  if (!is.finite(s) || s == 0) {
    return(rep(0, length(x)))
  }
  as.numeric((x - mean(x, na.rm = TRUE)) / s)
}

missing_probabilities <- function(z, rate, slope = 1) {
  rate <- min(max(as.numeric(rate)[1L], 1e-6), 1 - 1e-6)
  slope <- as.numeric(slope)[1L]
  if (!is.finite(slope)) {
    slope <- 1
  }
  objective <- function(intercept) mean(stats::plogis(intercept + slope * z), na.rm = TRUE) - rate
  intercept <- tryCatch(
    stats::uniroot(objective, lower = -30, upper = 30, extendInt = "upX")$root,
    error = function(e) stats::qlogis(rate)
  )
  stats::plogis(intercept + slope * z)
}

sem_missingness_summary <- function(dat, targets = NULL, driver = NULL, mechanism = "mcar", exclude = NULL) {
  obs_vars <- if (!is.null(exclude) && length(exclude)) setdiff(names(dat), as.character(exclude)) else names(dat)
  obs_dat <- dat[obs_vars]
  total_cells <- length(obs_dat) * nrow(obs_dat)
  missing_cells <- sum(is.na(obs_dat))
  resolved <- tryCatch(
    resolve_missing_targets(dat, targets = targets, driver = driver, mechanism = mechanism, exclude = exclude),
    error = function(e) list(targets = obs_vars)
  )
  target_names <- intersect(resolved$targets, obs_vars)
  if (length(target_names)) {
    total_target_cells <- length(target_names) * nrow(dat)
    missing_target_cells <- sum(is.na(dat[target_names]))
  } else {
    total_target_cells <- NA_integer_
    missing_target_cells <- NA_integer_
  }
  data.frame(
    missing_cells = missing_cells,
    total_cells = total_cells,
    observed_missing_rate = if (total_cells > 0L) missing_cells / total_cells else NA_real_,
    missing_target_cells = missing_target_cells,
    total_target_cells = total_target_cells,
    observed_target_missing_rate = if (is.finite(total_target_cells) && total_target_cells > 0L) {
      missing_target_cells / total_target_cells
    } else {
      NA_real_
    },
    stringsAsFactors = FALSE
  )
}

#' Compare requested and observed missing-data rates
#'
#' Summarizes, for each condition of an SEM simulation, how closely the
#' proportion of values actually deleted matched the requested missing-data
#' rate.
#'
#' @param results Raw SEM results from [run_sem_simulation()].
#'
#' @return A data frame with one row per condition and the columns
#'   `condition_id`, `requested_missing_rate`, `missing_mechanism`,
#'   `replications`, `mean_observed_missing_rate` (over all cells),
#'   `mean_observed_target_missing_rate` (over targeted cells only),
#'   `min_observed_missing_rate`, and `max_observed_missing_rate`. An empty
#'   data frame is returned when `results` has no missingness columns, as for
#'   OLS results.
#'
#' @examples
#' preset <- sem_model_preset("one_factor_cfa")
#' spec <- sem_sim_spec(
#'   preset$population_model,
#'   preset$fitted_model,
#'   n = 200,
#'   reps = 3,
#'   missing_rate = 0.1,
#'   missing = "fiml"
#' )
#' raw <- run_sem_simulation(spec)
#' missingness_diagnostics(raw)
#' @export
missingness_diagnostics <- function(results) {
  needed <- c("condition_id", "rep_id", "missing_rate", "missing_mechanism", "observed_missing_rate")
  if (!all(needed %in% names(results))) {
    return(data.frame())
  }
  optional <- intersect("observed_target_missing_rate", names(results))
  rows <- unique(results[, c(needed, optional), drop = FALSE])
  rows <- rows[!is.na(rows$observed_missing_rate), , drop = FALSE]
  if (!nrow(rows)) {
    return(data.frame())
  }
  if (!"observed_target_missing_rate" %in% names(rows)) {
    rows$observed_target_missing_rate <- NA_real_
  }
  rows$calibration_missing_rate <- ifelse(
    is.na(rows$observed_target_missing_rate),
    rows$observed_missing_rate,
    rows$observed_target_missing_rate
  )
  split_key <- interaction(rows$condition_id, rows$missing_rate, rows$missing_mechanism, drop = TRUE, sep = "|")
  groups <- split(rows, split_key)
  out <- lapply(groups, function(dat) {
    data.frame(
      condition_id = dat$condition_id[[1L]],
      requested_missing_rate = dat$missing_rate[[1L]],
      missing_mechanism = dat$missing_mechanism[[1L]],
      replications = length(unique(dat$rep_id)),
      mean_observed_missing_rate = mean(dat$observed_missing_rate, na.rm = TRUE),
      mean_observed_target_missing_rate = mean(dat$calibration_missing_rate, na.rm = TRUE),
      min_observed_missing_rate = min(dat$observed_missing_rate, na.rm = TRUE),
      max_observed_missing_rate = max(dat$observed_missing_rate, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out[order(out$condition_id), , drop = FALSE]
}

sem_error_row <- function(spec, condition, rep_id, error, converged = FALSE, runtime_sec = NA_real_) {
  out <- data.frame(
    condition_id = condition$condition_id,
    n = condition$n,
    estimator = condition$estimator,
    missing_rate = condition$missing_rate,
    missing_mechanism = condition$missing_mechanism,
    skewness = condition$skewness,
    kurtosis = condition$kurtosis,
    parameter_conditions = condition$parameter_conditions,
    rep_id = rep_id,
    group = NA_character_,
    term = NA_character_,
    lhs = NA_character_,
    op = NA_character_,
    rhs = NA_character_,
    estimate = NA_real_,
    std_error = NA_real_,
    statistic = NA_real_,
    p_value = NA_real_,
    conf_low = NA_real_,
    conf_high = NA_real_,
    true_value = NA_real_,
    alpha = spec$alpha,
    converged = converged,
    improper_solution = NA,
    observed_missing_rate = NA_real_,
    missing_cells = NA_integer_,
    total_cells = NA_integer_,
    missing_target_cells = NA_integer_,
    total_target_cells = NA_integer_,
    observed_target_missing_rate = NA_real_,
    cfi = NA_real_,
    tli = NA_real_,
    rmsea = NA_real_,
    srmr = NA_real_,
    runtime_sec = runtime_sec,
    error = error,
    stringsAsFactors = FALSE
  )
  if ("fitted_model" %in% names(condition)) {
    out$fitted_model <- as.character(condition$fitted_model)[1L]
    out <- out[, c("condition_id", "fitted_model", setdiff(names(out), c("condition_id", "fitted_model"))), drop = FALSE]
  }
  out
}
