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

run_sem_replication <- function(spec, condition, rep_id) {
  validate_sem_spec(spec)
  withr::local_preserve_seed()
  set_replication_seed(spec$seed, condition$condition_id, rep_id)
  if (!lavaan_runtime_available()) {
    return(sem_error_row(spec, condition, rep_id, lavaan_runtime_error()))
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
    return(sem_error_row(spec, condition, rep_id, conditionMessage(conditioned_population)))
  }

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
    slope = spec$missing_slope
  )
  missingness <- sem_missingness_summary(
    dat,
    targets = spec$missing_targets,
    driver = spec$missing_driver,
    mechanism = condition$missing_mechanism
  )

  fit_args <- list(
    model = spec$fitted_model,
    data = dat,
    estimator = condition$estimator,
    missing = spec$missing,
    std.lv = spec$std_lv
  )
  if (!is.null(spec$group_variable)) {
    fit_args$group <- spec$group_variable
  }
  fit <- tryCatch(
    do.call(lavaan::sem, fit_args),
    error = identity
  )
  if (inherits(fit, "error")) {
    return(sem_error_row(spec, condition, rep_id, conditionMessage(fit)))
  }

  converged <- isTRUE(lavaan::lavInspect(fit, "converged"))
  pe <- tryCatch(lavaan::parameterEstimates(fit, ci = TRUE), error = identity)
  if (inherits(pe, "error")) {
    return(sem_error_row(spec, condition, rep_id, conditionMessage(pe), converged = converged))
  }

  true_values <- sem_true_values(conditioned_population)
  if ("group" %in% names(pe) && !is.null(spec$group_labels)) {
    pe$group_label <- spec$group_labels[pe$group]
  } else {
    pe$group_label <- NA_character_
  }
  pe$term <- paste(pe$lhs, pe$op, pe$rhs)
  pe$term <- ifelse(
    is.na(pe$group_label),
    pe$term,
    paste0(pe$term, " [", pe$group_label, "]")
  )
  pe$key <- sem_param_key(pe$lhs, pe$op, pe$rhs)
  pe$true_value <- true_values[pe$key]
  # Parameters fixed by the fitted model (marker loadings, standardized latent
  # variances, user constraints) are not estimates, so they are never scored.
  pe$true_value[!sem_free_parameter(fit, pe)] <- NA_real_

  fit_indices <- sem_fit_indices(fit)
  improper <- sem_improper_solution(pe)

  data.frame(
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
    error = NA_character_,
    stringsAsFactors = FALSE
  )
}

run_sem_condition <- function(spec, condition, workers = 1L) {
  validate_sem_spec(spec)
  run_condition_replications(spec, condition, workers = workers)
}

simulate_sem_data <- function(spec, model, n, skewness = 0, kurtosis = 0) {
  if (is.null(spec$group_variable)) {
    return(lavaan::simulateData(
      model = model,
      sample.nobs = n,
      skewness = sem_moment_arg(skewness),
      kurtosis = sem_moment_arg(kurtosis)
    ))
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
    dat[[spec$group_variable]] <- group_labels[[i]]
    dat
  })
  out <- do.call(rbind, pieces)
  rownames(out) <- NULL
  out
}

sem_group_sample_sizes <- function(n, group_labels, group_proportions = NULL) {
  n <- as.integer(n)[1L]
  if (is.null(group_proportions)) {
    group_proportions <- rep(1 / length(group_labels), length(group_labels))
  }
  counts <- floor(n * group_proportions)
  remainder <- n - sum(counts)
  if (remainder > 0L) {
    counts[seq_len(remainder)] <- counts[seq_len(remainder)] + 1L
  }
  pmax(1L, counts)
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
  out <- data.frame(
    lhs = tab$lhs,
    op = tab$op,
    rhs = tab$rhs,
    key = keys,
    free = if (all(is.na(tab$free))) NA else tab$free > 0L,
    truth_available = keys %in% names(true_values),
    true_value = unname(true_values[keys]),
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
  free_keys <- paste(pt$lhs, pt$op, pt$rhs, group(pt), sep = "|")[pt$free > 0L]
  paste(pe$lhs, pe$op, pe$rhs, group(pe), sep = "|") %in% free_keys
}

sem_param_key <- function(lhs, op, rhs) {
  paste(lhs, op, rhs, sep = "|")
}

sem_fit_indices <- function(fit) {
  wanted <- c("cfi", "tli", "rmsea", "srmr")
  out <- stats::setNames(rep(NA_real_, length(wanted)), wanted)
  vals <- tryCatch(lavaan::fitMeasures(fit, wanted), error = function(e) out)
  out[names(vals)] <- vals
  out
}

sem_improper_solution <- function(pe) {
  variances <- pe[pe$op == "~~" & pe$lhs == pe$rhs, , drop = FALSE]
  any(is.finite(variances$est) & variances$est < 0)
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
                              slope = 1) {
  rate <- as.numeric(rate)[1L]
  if (is.na(rate) || rate <= 0) {
    return(dat)
  }
  mechanism <- match.arg(tolower(mechanism), c("none", "mcar", "mar", "mnar"))
  if (identical(mechanism, "none")) {
    return(dat)
  }

  resolved <- resolve_missing_targets(dat, targets = targets, driver = driver, mechanism = mechanism)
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

resolve_missing_targets <- function(dat, targets = NULL, driver = NULL, mechanism = "mcar") {
  vars <- names(dat)
  if (is.null(vars)) {
    stop("Generated data must have column names for missing-data mechanisms.", call. = FALSE)
  }

  if (is.null(targets) || !length(targets) || identical(targets, "")) {
    targets <- if (identical(mechanism, "mar") && length(vars) > 1L) vars[-1L] else vars
  }
  targets <- intersect(as.character(targets), vars)

  if (is.null(driver) || !nzchar(driver)) {
    driver <- setdiff(vars, targets)[1L]
    if (is.na(driver)) {
      driver <- vars[1L]
    }
  }
  if (!driver %in% vars) {
    stop("Missing-data driver not found in generated data: ", driver, call. = FALSE)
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
    stats::uniroot(objective, lower = -30, upper = 30)$root,
    error = function(e) stats::qlogis(rate)
  )
  stats::plogis(intercept + slope * z)
}

sem_missingness_summary <- function(dat, targets = NULL, driver = NULL, mechanism = "mcar") {
  total_cells <- length(dat) * nrow(dat)
  missing_cells <- sum(is.na(dat))
  resolved <- tryCatch(
    resolve_missing_targets(dat, targets = targets, driver = driver, mechanism = mechanism),
    error = function(e) list(targets = names(dat))
  )
  target_names <- intersect(resolved$targets, names(dat))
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

sem_error_row <- function(spec, condition, rep_id, error, converged = FALSE) {
  data.frame(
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
    error = error,
    stringsAsFactors = FALSE
  )
}
