#' Run a single replication or condition
#'
#' Low-level building blocks behind [run_ols_simulation()]. They are exported
#' so individual replications can be reproduced and inspected, for example
#' when debugging a surprising result.
#'
#' Each replication sets its own seed, derived from the base seed, the
#' condition identifier, and the replication identifier. The caller's random
#' number generator state is restored afterwards.
#'
#' @param spec A simulation specification. `run_replication()` needs one
#'   created by [ols_sim_spec()]. `run_condition()` also accepts one created
#'   by [sem_sim_spec()].
#' @param n Sample size for the replication.
#' @param rep_id Replication identifier.
#' @param condition_id Condition identifier.
#' @param condition A one-row data frame taken from
#'   [simulation_condition_grid()].
#' @param workers Number of local parallel workers.
#'
#' @return A data frame with one row per fitted coefficient (and per
#'   replication, for `run_condition()`), in the format described in
#'   [run_ols_simulation()].
#'
#' @examples
#' spec <- ols_sim_spec(n = 50, reps = 3, betas = c(0.2, 0))
#' run_replication(spec, n = 50, rep_id = 1)
#'
#' grid <- simulation_condition_grid(spec)
#' run_condition(spec, grid[1, ])
#' @export
run_replication <- function(spec, n, rep_id, condition_id = 1L) {
  validate_ols_spec(spec)
  run_ols_replication_fast(spec, n, rep_id, condition_id = condition_id)
}

run_ols_replication_fast <- function(spec, n, rep_id, condition_id = 1L, chol_sigma = NULL, fitted_formula = NULL) {
  local_replication_seed(spec$seed, condition_id, rep_id)
  if (is.null(spec$current_predictor_correlation)) {
    spec$current_predictor_correlation <- spec$predictor_correlation[1L]
  }
  if (is.null(spec$current_error_sd)) {
    spec$current_error_sd <- spec$error_sd[1L]
  }
  dat <- generate_ols_data(
    n = n,
    betas = spec$betas,
    intercept = spec$intercept,
    predictor_correlation = spec$current_predictor_correlation,
    error_sd = spec$current_error_sd,
    chol_sigma = chol_sigma
  )

  form_use <- if (!is.null(fitted_formula)) fitted_formula else spec$fitted_formula
  t0 <- proc.time()[["elapsed"]]
  fit <- tryCatch(fit_ols_model(dat, form_use), error = identity)
  elapsed_sec <- max(0, as.numeric(proc.time()[["elapsed"]] - t0))
  if (inherits(fit, "error")) {
    return(data.frame(
      condition_id = condition_id,
      n = n,
      predictor_correlation = spec$current_predictor_correlation,
      error_sd = spec$current_error_sd,
      rep_id = rep_id,
      term = NA_character_,
      estimate = NA_real_,
      std_error = NA_real_,
      statistic = NA_real_,
      p_value = NA_real_,
      conf_low = NA_real_,
      conf_high = NA_real_,
      true_value = NA_real_,
      alpha = spec$alpha,
      converged = FALSE,
      runtime_sec = elapsed_sec,
      error = conditionMessage(fit),
      stringsAsFactors = FALSE
    ))
  }

  estimates <- extract_ols_estimates(fit, spec$betas, spec$alpha)
  elapsed_sec <- max(0, as.numeric(proc.time()[["elapsed"]] - t0))
  estimates$condition_id <- condition_id
  estimates$n <- n
  estimates$predictor_correlation <- spec$current_predictor_correlation
  estimates$error_sd <- spec$current_error_sd
  estimates$rep_id <- rep_id
  estimates$alpha <- spec$alpha
  estimates$converged <- TRUE
  estimates$runtime_sec <- elapsed_sec
  estimates$error <- NA_character_
  estimates[c("condition_id", "n", "rep_id", "term", "estimate", "std_error",
              "predictor_correlation", "error_sd", "statistic", "p_value",
              "conf_low", "conf_high", "true_value", "alpha", "converged",
              "runtime_sec", "error")]
}

#' @rdname run_replication
#' @export
run_condition <- function(spec, condition, workers = 1L) {
  if (is_sem_spec(spec)) {
    validate_sem_spec(spec)
  } else if (is_custom_spec(spec)) {
    validate_custom_spec(spec)
  } else {
    validate_ols_spec(spec)
  }
  run_condition_replications(spec, condition, workers = workers)
}

is_sem_spec <- function(spec) {
  identical(spec$type, "sem") || inherits(spec, "mcsimr_sem_spec")
}

normalize_workers <- function(workers) {
  if (!is.numeric(workers) || length(workers) != 1L || !is.finite(workers) ||
      workers < 1 || abs(workers - round(workers)) > 1e-8) {
    stop("`workers` must be a positive whole number.", call. = FALSE)
  }
  as.integer(round(workers))
}

# One replication of either engine. This is the function shipped to parallel
# workers, so it must only depend on its arguments and the mcsimr namespace.
replication_task <- function(rep_id, spec, condition, prep = NULL, pregenerated = NULL) {
  if (is_sem_spec(spec)) {
    return(run_sem_replication(spec, condition, rep_id, prep = prep, pregenerated_data = pregenerated))
  }
  if (is_custom_spec(spec)) {
    return(run_custom_replication(spec, condition, rep_id, pregenerated_data = pregenerated, validated = TRUE))
  }
  spec$current_predictor_correlation <- condition$predictor_correlation
  spec$current_error_sd <- condition$error_sd
  run_ols_replication_fast(
    spec, condition$n, rep_id, condition$condition_id,
    chol_sigma = if (!is.null(prep)) prep$chol_sigma else NULL,
    fitted_formula = if (!is.null(prep)) prep$fitted_formula else NULL
  )
}

start_worker_cluster <- function(workers, packages = character()) {
  cluster <- parallel::makeCluster(workers)
  pid_file <- getOption("mcsimr.worker_pids_file", NULL)
  if (is.character(pid_file) && length(pid_file) == 1L && nzchar(pid_file)) {
    wpids <- tryCatch(unlist(parallel::clusterCall(cluster, Sys.getpid)), error = function(e) integer())
    if (length(wpids)) {
      tryCatch(writeLines(as.character(wpids), pid_file, useBytes = TRUE), error = function(e) NULL)
    }
  }
  if (length(packages)) {
    parallel::clusterCall(cluster, function(pkgs) {
      for (pkg in pkgs) {
        suppressPackageStartupMessages(require(pkg, character.only = TRUE, quietly = TRUE))
      }
      invisible(TRUE)
    }, pkgs = packages)
  }
  cluster
}

# Run every replication of one condition. When `cluster` is supplied it is
# reused (and left running); otherwise a temporary cluster is created when
# `workers > 1`.
run_condition_replications <- function(spec, condition, workers = 1L, cluster = NULL, full_grid = NULL, pregenerated_list = NULL) {
  reps <- seq_len(spec$reps)
  if (is.null(cluster)) {
    workers <- normalize_workers(workers)
    if (workers > 1L) {
      pkgs <- if (is_custom_spec(spec)) spec$packages else character()
      cluster <- start_worker_cluster(workers, packages = pkgs)
      on.exit(parallel::stopCluster(cluster), add = TRUE)
    }
  }

  # Precompute condition-invariant objects once instead of every replication
  prep <- if (is_sem_spec(spec)) {
    prepare_sem_condition(spec, condition, full_grid = full_grid)
  } else if (is_custom_spec(spec)) {
    NULL
  } else {
    p_len <- length(spec$betas)
    form_str <- if (is.null(spec$fitted_formula)) {
      paste("y ~", paste(paste0("x", seq_len(p_len)), collapse = " + "))
    } else {
      spec$fitted_formula
    }
    list(
      chol_sigma = chol(make_predictor_cov(p_len, condition$predictor_correlation)),
      fitted_formula = stats::as.formula(form_str)
    )
  }

  pieces <- if (is.null(cluster)) {
    if (!is.null(pregenerated_list)) {
      lapply(reps, function(r) replication_task(r, spec = spec, condition = condition, prep = prep, pregenerated = pregenerated_list[[r]]))
    } else {
      lapply(reps, replication_task, spec = spec, condition = condition, prep = prep)
    }
  } else {
    parallel::parLapply(cluster, reps, replication_task, spec = spec, condition = condition, prep = prep)
  }

  do.call(rbind, pieces)
}

# Seeds are derived in double precision so large condition or replication
# identifiers cannot overflow R's 32-bit integers (which would yield NA and a
# silently random seed).
replication_seed <- function(seed, condition_id, rep_id) {
  value <- as.numeric(seed)[1L] +
    as.numeric(condition_id)[1L] * 1000003 +
    as.numeric(rep_id)[1L] * 9176
  if (!is.finite(value)) {
    stop("`seed`, `condition_id`, and `rep_id` must be finite numbers.", call. = FALSE)
  }
  as.integer(value %% .Machine$integer.max)
}

local_replication_seed <- function(seed, condition_id, rep_id, .local_envir = parent.frame()) {
  value <- replication_seed(seed, condition_id, rep_id)
  withr::local_seed(
    seed = value,
    .local_envir = .local_envir,
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
  invisible(value)
}

with_replication_seed <- function(seed, condition_id, rep_id, code) {
  value <- replication_seed(seed, condition_id, rep_id)
  withr::with_seed(
    seed = value,
    code = code,
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
}

#' Run the raw replications of a simulation
#'
#' Runs every replication of every condition and returns the raw,
#' replication-level estimates. Most users should call
#' [run_simulation_study()], which also summarizes and documents the run.
#'
#' With `checkpoint_dir` set, each completed condition is saved as
#' `condition_NNN.rds` alongside a `run-manifest.csv` and a copy of the
#' specification. An interrupted run can then be continued by calling the
#' function again with `resume = TRUE`. Nothing is written to disk when
#' `checkpoint_dir` is `NULL`.
#'
#' Replication seeds depend only on the base seed, the condition identifier,
#' and the replication identifier, so results are identical for any number of
#' workers and for any subset of conditions. The caller's random number
#' generator state is left unchanged.
#'
#' @param spec A simulation specification created by [ols_sim_spec()] (for
#'   `run_ols_simulation()`) or [sem_sim_spec()] (for `run_sem_simulation()`).
#' @param workers Number of local parallel workers. Values above 1 start a
#'   socket cluster with [parallel::makeCluster()] that is reused across
#'   conditions and stopped when the run ends. See [available_cores()].
#' @param checkpoint_dir Directory for checkpointed condition results and the
#'   run manifest, or `NULL` (the default) to keep everything in memory.
#' @param resume Whether valid checkpoint files already in `checkpoint_dir`
#'   are reused instead of rerun.
#' @param condition_ids Optional condition identifiers to run. Defaults to
#'   the whole condition grid.
#'
#' @return A data frame with one row per estimated parameter per replication.
#'   Both engines return `condition_id`, `n`, `rep_id`, `term`, `estimate`,
#'   `std_error`, `statistic`, `p_value`, `conf_low`, `conf_high`,
#'   `true_value` (`NA` when the population value is unknown), `alpha`,
#'   `converged`, and `error` (the error message for a failed replication,
#'   otherwise `NA`).
#'
#'   OLS results add `predictor_correlation` and `error_sd`. SEM results add
#'   the design columns `estimator`, `missing_rate`, `missing_mechanism`,
#'   `skewness`, `kurtosis`, and `parameter_conditions`; the lavaan parameter
#'   columns `group`, `lhs`, `op`, and `rhs`; `improper_solution`; the
#'   observed missingness counts and rates; and the fit indices `cfi`, `tli`,
#'   `rmsea`, and `srmr`.
#'
#' @seealso [summarize_ols_results()], [collect_checkpoint_results()],
#'   [retry_failed_conditions()]
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 10, betas = c(0.2, 0))
#' raw <- run_ols_simulation(spec)
#' head(raw)
#'
#' preset <- sem_model_preset("one_factor_cfa")
#' sem_spec <- sem_sim_spec(
#'   preset$population_model,
#'   preset$fitted_model,
#'   n = 200,
#'   reps = 3
#' )
#' sem_raw <- run_sem_simulation(sem_spec)
#' head(sem_raw[c("rep_id", "term", "estimate", "true_value", "converged")])
#' @export
run_ols_simulation <- function(spec,
                               workers = 1L,
                               checkpoint_dir = NULL,
                               resume = TRUE,
                               condition_ids = NULL) {
  validate_ols_spec(spec)
  grid <- subset_condition_grid(condition_grid(spec), condition_ids = condition_ids)
  run_condition_grid(spec, grid, workers = workers, checkpoint_dir = checkpoint_dir, resume = resume)
}

# Canonical spec signature so resume = TRUE never loads stale checkpoints
# written by a different model, sample size, replication count, or method set.
checkpoint_spec_signature <- function(spec) {
  y <- spec_for_yaml(spec)
  drop_meta <- c(
    "study_name", "research_question", "design_rationale",
    "metric_rationale", "interpretation_plan", "readiness_mode"
  )
  y[intersect(names(y), drop_meta)] <- NULL
  paste(yaml::as.yaml(y), collapse = "\n")
}

write_progress_marker <- function(progress_dir, condition, duration_sec = NA_real_) {
  if (is.null(progress_dir) || !is.character(progress_dir) || !nzchar(progress_dir)) {
    return(invisible(NULL))
  }
  parts <- character()
  if ("condition_code" %in% names(condition)) parts <- c(parts, as.character(condition$condition_code[1L]))
  if ("method" %in% names(condition)) parts <- c(parts, as.character(condition$method[1L]))
  if ("fitted_model" %in% names(condition)) parts <- c(parts, as.character(condition$fitted_model[1L]))
  if ("n" %in% names(condition) && !length(parts)) parts <- c(parts, paste0("N=", condition$n[1L]))
  lbl <- if (length(parts)) paste(parts, collapse = " / ") else paste0("Condition ", condition$condition_id[1L])
  dur_txt <- if (is.finite(duration_sec)) formatC(duration_sec, format = "f", digits = 3) else "NA"
  out_file <- file.path(progress_dir, sprintf("done_%05d.txt", as.integer(condition$condition_id[1L])))
  tmp_file <- paste0(out_file, ".tmp.", Sys.getpid())
  tryCatch({
    writeLines(paste(condition$condition_id[1L], lbl, dur_txt, sep = "\t"), tmp_file, useBytes = TRUE)
    if (!file.rename(tmp_file, out_file)) {
      writeLines(paste(condition$condition_id[1L], lbl, dur_txt, sep = "\t"), out_file, useBytes = TRUE)
    }
  }, error = function(e) NULL)
  if (file.exists(tmp_file)) unlink(tmp_file)
  invisible(NULL)
}

# Top-level worker task for parallel single-draw (reps == 1) condition queues.
# Kept at package level so PSOCK workers never serialize local frames or callbacks.
condition_batch_task <- function(cond, spec, full_grid = NULL, progress_dir = NULL, checkpoint_dir = NULL) {
  t0 <- proc.time()[["elapsed"]]
  res <- tryCatch(
    run_condition_replications(spec, cond, workers = 1L, cluster = NULL, full_grid = full_grid),
    error = identity
  )
  dur <- max(0, as.numeric(proc.time()[["elapsed"]] - t0))
  if (!inherits(res, "error")) {
    if (!is.null(checkpoint_dir) && nzchar(checkpoint_dir)) {
      tryCatch(save_rds_atomic(res, condition_checkpoint_path(checkpoint_dir, cond$condition_id)), error = function(e) NULL)
    }
    write_progress_marker(progress_dir, cond, duration_sec = dur)
  }
  list(result = res, duration = dur)
}

# Shared engine loop: runs each condition in `grid`, reusing one parallel
# cluster for the whole run and writing checkpoints plus the run manifest.
run_condition_grid <- function(spec, grid, workers = 1L, checkpoint_dir = NULL, resume = TRUE) {
  workers <- normalize_workers(workers)
  resume_effective <- isTRUE(resume)

  if (!is.null(checkpoint_dir)) {
    dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)
    cur_sig <- checkpoint_spec_signature(spec)
    sig_file <- file.path(checkpoint_dir, "spec-signature.txt")
    spec_file <- file.path(checkpoint_dir, "spec.yml")
    stale_dir <- FALSE
    if (resume_effective) {
      if (file.exists(sig_file)) {
        prev_sig <- paste(readLines(sig_file, warn = FALSE), collapse = "\n")
        if (!identical(trimws(prev_sig), trimws(cur_sig))) {
          stale_dir <- TRUE
        }
      } else if (file.exists(spec_file)) {
        prev_yaml <- tryCatch(yaml::read_yaml(spec_file), error = function(e) NULL)
        if (is.list(prev_yaml)) {
          drop_meta <- c(
            "study_name", "research_question", "design_rationale",
            "metric_rationale", "interpretation_plan", "readiness_mode"
          )
          prev_yaml[intersect(names(prev_yaml), drop_meta)] <- NULL
          prev_sig <- paste(yaml::as.yaml(prev_yaml), collapse = "\n")
          if (!identical(trimws(prev_sig), trimws(cur_sig))) {
            stale_dir <- TRUE
          }
        }
      }
    }
    if (stale_dir) {
      old_rds <- list.files(checkpoint_dir, pattern = "^condition_[0-9]+\\.rds$", full.names = TRUE)
      if (length(old_rds)) unlink(old_rds)
      old_man <- run_manifest_path(checkpoint_dir)
      if (!is.null(old_man) && file.exists(old_man)) unlink(old_man)
      resume_effective <- FALSE
    }
    yaml::write_yaml(spec_for_yaml(spec), spec_file)
    writeLines(cur_sig, sig_file, useBytes = TRUE)
    initialize_run_manifest(grid, checkpoint_dir, resume = resume_effective)
  }

  cluster <- NULL
  on.exit(if (!is.null(cluster)) parallel::stopCluster(cluster), add = TRUE)

  # Identify paired data_condition_ids so multi-model SEM and multi-method custom
  # studies generate each synthetic dataset ONCE per data scenario (rather than M times)
  # while keeping exact per-condition seeds, checkpoints, manifest, and row ordering.
  full_grid <- if (is_sem_spec(spec) && !is.null(spec$fitted_models) && length(spec$fitted_models) > 1L) {
    sem_condition_grid(spec)
  } else {
    NULL
  }
  row_dcids <- grid$condition_id
  if (is_custom_spec(spec) && !is.null(spec$data_condition_ids) &&
      length(spec$data_condition_ids) >= max(grid$condition_id)) {
    row_dcids <- spec$data_condition_ids[grid$condition_id]
  } else if (!is.null(full_grid)) {
    dc_attr <- attr(full_grid, "data_condition_ids")
    if (!is.null(dc_attr) && length(dc_attr) >= max(grid$condition_id)) {
      row_dcids <- dc_attr[grid$condition_id]
    }
  }
  dcid_counts <- table(row_dcids)
  use_paired_cache <- (workers == 1L) && any(dcid_counts > 1L)
  exec_order <- if (use_paired_cache) order(row_dcids, grid$condition_id) else seq_len(nrow(grid))

  cached_dcid <- NULL
  cached_data_list <- NULL

  generate_paired_cache <- function(spec, condition, dcid, full_grid) {
    est_n <- if ("n" %in% names(condition) && is.finite(condition$n)) as.numeric(condition$n) else 500
    if (est_n * as.numeric(spec$reps) > 200000) return(NULL)
    reps <- seq_len(spec$reps)
    if (is_custom_spec(spec)) {
      return(lapply(reps, function(r) {
        with_replication_seed(spec$seed, dcid, r, tryCatch(spec$generate(condition), error = identity))
      }))
    }
    if (is_sem_spec(spec)) {
      if (!lavaan_runtime_available()) return(NULL)
      prep <- prepare_sem_condition(spec, condition, full_grid = full_grid)
      if (!is.null(prep$pop_error)) return(NULL)
      return(lapply(reps, function(r) {
        local_replication_seed(spec$seed, dcid, r)
        dat <- tryCatch(
          simulate_sem_data(
            spec = spec,
            model = prep$conditioned_population,
            n = condition$n,
            skewness = condition$skewness,
            kurtosis = condition$kurtosis
          ),
          error = identity
        )
        if (inherits(dat, "error")) return(NULL)
        dat <- apply_sem_missing(
          dat = dat,
          rate = condition$missing_rate,
          mechanism = condition$missing_mechanism,
          targets = spec$missing_targets,
          driver = spec$missing_driver,
          slope = spec$missing_slope,
          exclude = spec$group_variable
        )
        miss <- sem_missingness_summary(
          dat,
          targets = spec$missing_targets,
          driver = spec$missing_driver,
          mechanism = condition$missing_mechanism,
          exclude = spec$group_variable
        )
        list(dat = dat, missingness = miss)
      }))
    }
    NULL
  }

  results <- vector("list", nrow(grid))
  progress_cb <- getOption("mcsimr.progress_callback", NULL)
  has_progress_cb <- is.function(progress_cb)
  progress_dir <- getOption("mcsimr.progress_dir", NULL)
  if (is.character(progress_dir) && length(progress_dir) == 1L && nzchar(progress_dir)) {
    dir.create(progress_dir, recursive = TRUE, showWarnings = FALSE)
  } else {
    progress_dir <- NULL
  }
  total_cond <- length(exec_order)
  step_idx <- 0L

  # When running single-draw designs (reps == 1) across multiple conditions with
  # workers > 1, dispatch load-balanced across all active CPU cores via parLapplyLB
  # so fast conditions never stall behind slow ones (e.g., evtree) and every worker
  # writes its own checkpoint & live progress marker immediately upon completion.
  if (workers > 1L && identical(as.integer(spec$reps), 1L) && total_cond > 1L) {
    pending_idx <- integer()
    for (i in exec_order) {
      condition <- grid[i, , drop = FALSE]
      checkpoint_file <- if (!is.null(checkpoint_dir)) {
        condition_checkpoint_path(checkpoint_dir, condition$condition_id)
      } else {
        NULL
      }
      if (resume_effective && !is.null(checkpoint_file) && file.exists(checkpoint_file)) {
        checkpoint_result <- tryCatch(
          read_condition_checkpoint(checkpoint_file, condition_id = condition$condition_id),
          error = identity
        )
        if (!inherits(checkpoint_result, "error")) {
          step_idx <- step_idx + 1L
          update_run_manifest(
            checkpoint_dir = checkpoint_dir,
            condition_id = condition$condition_id,
            status = "resumed",
            finished_at = current_manifest_time(),
            n_rows = nrow(checkpoint_result),
            error = NA_character_,
            resumed_from_checkpoint = TRUE
          )
          results[[i]] <- checkpoint_result
          write_progress_marker(progress_dir, condition, duration_sec = 0)
          if (has_progress_cb) {
            tryCatch(progress_cb(done = step_idx, total = total_cond, stage = "resumed", condition = condition), error = function(e) NULL)
          }
          next
        }
      }
      pending_idx <- c(pending_idx, i)
    }

    if (length(pending_idx)) {
      pkgs <- if (is_custom_spec(spec)) spec$packages else character()
      cluster <- start_worker_cluster(min(workers, length(pending_idx)), packages = pkgs)
      pending_conds <- lapply(pending_idx, function(idx) grid[idx, , drop = FALSE])
      started <- Sys.time()
      for (cond in pending_conds) {
        update_run_manifest(
          checkpoint_dir = checkpoint_dir,
          condition_id = cond$condition_id,
          status = "running",
          started_at = format(started, "%Y-%m-%d %H:%M:%S"),
          error = NA_character_,
          resumed_from_checkpoint = FALSE,
          increment_attempt = TRUE
        )
      }
      if (has_progress_cb) {
        tryCatch(progress_cb(done = step_idx, total = total_cond, stage = "start", condition = pending_conds[[1L]]), error = function(e) NULL)
      }
      p_res <- parallel::parLapplyLB(
        cluster,
        pending_conds,
        condition_batch_task,
        spec = spec,
        full_grid = full_grid,
        progress_dir = progress_dir,
        checkpoint_dir = checkpoint_dir
      )
      for (k in seq_along(pending_idx)) {
        idx <- pending_idx[[k]]
        cond <- pending_conds[[k]]
        item <- p_res[[k]]
        cres <- item$result
        dur <- item$duration
        if (inherits(cres, "error")) {
          update_run_manifest(
            checkpoint_dir = checkpoint_dir,
            condition_id = cond$condition_id,
            status = "failed",
            finished_at = current_manifest_time(),
            duration_seconds = dur,
            error = conditionMessage(cres),
            resumed_from_checkpoint = FALSE
          )
          stop(conditionMessage(cres), call. = FALSE)
        }
        update_run_manifest(
          checkpoint_dir = checkpoint_dir,
          condition_id = cond$condition_id,
          status = "completed",
          finished_at = current_manifest_time(),
          duration_seconds = dur,
          n_rows = nrow(cres),
          error = NA_character_,
          resumed_from_checkpoint = FALSE
        )
        results[[idx]] <- cres
        step_idx <- step_idx + 1L
      }
      if (has_progress_cb) {
        tryCatch(progress_cb(done = step_idx, total = total_cond, stage = "done", condition = pending_conds[[length(pending_conds)]]), error = function(e) NULL)
      }
    }

    out <- do.call(rbind, results)
    rownames(out) <- NULL
    return(out)
  }

  for (i in exec_order) {
    if (!is.null(progress_dir) && file.exists(file.path(progress_dir, "CANCEL"))) {
      stop("Simulation stopped by user.", call. = FALSE)
    }
    step_idx <- step_idx + 1L
    condition <- grid[i, , drop = FALSE]
    if (has_progress_cb) {
      tryCatch(
        progress_cb(done = step_idx - 1L, total = total_cond, stage = "start", condition = condition),
        error = function(e) NULL
      )
    }
    checkpoint_file <- if (!is.null(checkpoint_dir)) {
      condition_checkpoint_path(checkpoint_dir, condition$condition_id)
    } else {
      NULL
    }

    if (resume_effective && !is.null(checkpoint_file) && file.exists(checkpoint_file)) {
      checkpoint_result <- tryCatch(
        read_condition_checkpoint(checkpoint_file, condition_id = condition$condition_id),
        error = identity
      )
      if (!inherits(checkpoint_result, "error")) {
        update_run_manifest(
          checkpoint_dir = checkpoint_dir,
          condition_id = condition$condition_id,
          status = "resumed",
          finished_at = current_manifest_time(),
          n_rows = nrow(checkpoint_result),
          error = NA_character_,
          resumed_from_checkpoint = TRUE
        )
        results[[i]] <- checkpoint_result
        write_progress_marker(progress_dir, condition, duration_sec = 0)
        if (has_progress_cb) {
          tryCatch(
            progress_cb(done = step_idx, total = total_cond, stage = "resumed", condition = condition),
            error = function(e) NULL
          )
        }
        next
      }
      update_run_manifest(
        checkpoint_dir = checkpoint_dir,
        condition_id = condition$condition_id,
        status = "queued",
        error = paste("Invalid checkpoint, rerunning:", conditionMessage(checkpoint_result)),
        resumed_from_checkpoint = FALSE
      )
    }

    cur_dcid <- row_dcids[[i]]
    if (use_paired_cache && !identical(cached_dcid, cur_dcid)) {
      cached_dcid <- cur_dcid
      cached_data_list <- if (dcid_counts[[as.character(cur_dcid)]] > 1L) {
        generate_paired_cache(spec, condition, cur_dcid, full_grid)
      } else {
        NULL
      }
      if (!is.null(cached_data_list) && any(vapply(cached_data_list, is.null, logical(1L)))) {
        cached_data_list <- NULL
      }
    }

    started <- Sys.time()
    update_run_manifest(
      checkpoint_dir = checkpoint_dir,
      condition_id = condition$condition_id,
      status = "running",
      started_at = format(started, "%Y-%m-%d %H:%M:%S"),
      error = NA_character_,
      resumed_from_checkpoint = FALSE,
      increment_attempt = TRUE
    )
    condition_result <- tryCatch(
      {
        if (workers > 1L && is.null(cluster)) {
          pkgs <- if (is_custom_spec(spec)) spec$packages else character()
          cluster <- start_worker_cluster(workers, packages = pkgs)
        }
        run_condition_replications(
          spec, condition, cluster = cluster,
          full_grid = full_grid,
          pregenerated_list = if (use_paired_cache) cached_data_list else NULL
        )
      },
      error = identity
    )
    if (inherits(condition_result, "error")) {
      update_run_manifest(
        checkpoint_dir = checkpoint_dir,
        condition_id = condition$condition_id,
        status = "failed",
        finished_at = current_manifest_time(),
        duration_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
        error = conditionMessage(condition_result),
        resumed_from_checkpoint = FALSE
      )
      stop(conditionMessage(condition_result), call. = FALSE)
    }
    if (!is.null(checkpoint_file)) {
      save_rds_atomic(condition_result, checkpoint_file)
    }
    dur_seq <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    update_run_manifest(
      checkpoint_dir = checkpoint_dir,
      condition_id = condition$condition_id,
      status = "completed",
      finished_at = current_manifest_time(),
      duration_seconds = dur_seq,
      n_rows = nrow(condition_result),
      error = NA_character_,
      resumed_from_checkpoint = FALSE
    )
    results[[i]] <- condition_result
    write_progress_marker(progress_dir, condition, duration_sec = dur_seq)
    if (has_progress_cb) {
      tryCatch(
        progress_cb(done = step_idx, total = total_cond, stage = "done", condition = condition),
        error = function(e) NULL
      )
    }
  }

  out <- do.call(rbind, results)
  rownames(out) <- NULL
  out
}

#' Run, summarize, and document a simulation study
#'
#' The main entry point of the package. It runs the raw replications for an
#' OLS or SEM specification, summarizes them, and assembles everything needed
#' to report the study: tables, diagnostics, a reporting checklist, methods
#' text, and reproducibility metadata.
#'
#' Nothing is written to disk unless `checkpoint_dir` or `output_dir` is
#' supplied. With `output_dir` set, the bundle is saved as
#' `simulation-study.rds` together with CSV files of the raw results and
#' summaries, the tables in Markdown, HTML, and Word-readable form, the
#' methods text, the reproducibility manifest, and PNG figures.
#'
#' @inheritParams run_ols_simulation
#' @param spec A simulation specification created by [ols_sim_spec()] or
#'   [sem_sim_spec()].
#' @param output_dir Optional directory in which to write the study bundle,
#'   CSV files, tables, text, and figures.
#'
#' @return A list of class `"mcsimr_study"` with the elements:
#'   \describe{
#'     \item{`spec`}{The simulation specification.}
#'     \item{`equations_latex`}{Model equations as LaTeX strings.}
#'     \item{`raw_results`}{Replication-level estimates; see
#'       [run_ols_simulation()].}
#'     \item{`summary`}{Performance metrics by condition and parameter; see
#'       [summarize_ols_results()].}
#'     \item{`apa_tables`}{Formatted table from [apa_metric_table()].}
#'     \item{`run_manifest`, `failure_summary`, `runtime_estimate`}{Run
#'       status data frames; empty unless `checkpoint_dir` was used.}
#'     \item{`diagnostics`}{Checks from [simulation_diagnostics()].}
#'     \item{`missingness_diagnostics`, `truth_map`}{SEM audit tables from
#'       [missingness_diagnostics()] and [sem_truth_map()]; empty data frames
#'       for OLS studies.}
#'     \item{`reporting_checklist`}{From [publication_checklist()].}
#'     \item{`readiness`, `readiness_decision`}{From [simulation_readiness()]
#'       and [readiness_decision()].}
#'     \item{`reproducibility`}{From [reproducibility_manifest()].}
#'     \item{`publication_recommendations`, `publication_summary`}{From
#'       [publication_recommendations()] and [publication_summary_text()].}
#'     \item{`methods_text`}{From [simulation_methods_text()].}
#'     \item{`metric_catalog`}{From [metric_catalog()].}
#'     \item{`created_at`}{Time the bundle was created.}
#'   }
#'
#' @seealso [run_simulation_shard()] to split a large design across jobs,
#'   [export_quarto_project()] to create a rerunnable report.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
#' study <- run_simulation_study(spec)
#' study
#' study$summary
#' study$diagnostics
#'
#' # Checkpoint the run and write every report file to a directory
#' out <- file.path(tempdir(), "mcsimr-example")
#' study <- run_simulation_study(
#'   spec,
#'   checkpoint_dir = file.path(out, "checkpoints"),
#'   output_dir = file.path(out, "results")
#' )
#' list.files(file.path(out, "results"))
#' unlink(out, recursive = TRUE)
#' @export
run_simulation_study <- function(spec,
                                 workers = 1L,
                                 checkpoint_dir = NULL,
                                 resume = TRUE,
                                 output_dir = NULL,
                                 condition_ids = NULL) {
  if (is_sem_spec(spec)) {
    validate_sem_spec(spec)
    raw <- run_sem_simulation(
      spec = spec,
      workers = workers,
      checkpoint_dir = checkpoint_dir,
      resume = resume,
      condition_ids = condition_ids
    )
    summary <- summarize_sem_results(raw, metrics = spec$metrics)
    truth_map <- sem_truth_map(spec$population_model, spec$fitted_model, std_lv = spec$std_lv)
    missingness <- missingness_diagnostics(raw)
  } else if (is_custom_spec(spec)) {
    validate_custom_spec(spec)
    raw <- run_custom_simulation(
      spec = spec,
      workers = workers,
      checkpoint_dir = checkpoint_dir,
      resume = resume,
      condition_ids = condition_ids
    )
    summary <- summarize_custom_results(raw, metrics = spec$metrics)
    truth_map <- data.frame()
    missingness <- data.frame()
  } else {
    validate_ols_spec(spec)
    raw <- run_ols_simulation(
      spec = spec,
      workers = workers,
      checkpoint_dir = checkpoint_dir,
      resume = resume,
      condition_ids = condition_ids
    )
    summary <- summarize_ols_results(raw, metrics = spec$metrics)
    truth_map <- data.frame()
    missingness <- data.frame()
  }
  apa <- apa_metric_table(summary, metrics = spec$metrics)

  manifest <- if (!is.null(checkpoint_dir)) read_run_manifest(checkpoint_dir) else data.frame()
  failure_summary <- run_failure_summary(manifest)
  runtime_estimate <- runtime_estimate_from_manifest(
    manifest,
    total_conditions = if (is.null(condition_ids)) nrow(simulation_condition_grid(spec)) else length(condition_ids)
  )
  diagnostics <- simulation_diagnostics(raw, summary, spec = spec)
  reporting_checklist <- publication_checklist(spec)
  readiness <- simulation_readiness(spec)
  readiness_summary <- readiness_decision(readiness, diagnostics, reporting_checklist)
  reproducibility <- reproducibility_manifest(spec, raw_results = raw, summary = summary)
  publication_recommendations_tbl <- publication_recommendations(diagnostics, reporting_checklist)
  publication_summary <- publication_summary_text(
    spec,
    diagnostics,
    reporting_checklist,
    publication_recommendations_tbl
  )

  bundle <- list(
    spec = spec,
    equations_latex = spec_equations(spec),
    raw_results = raw,
    summary = summary,
    apa_tables = apa,
    run_manifest = manifest,
    failure_summary = failure_summary,
    runtime_estimate = runtime_estimate,
    diagnostics = diagnostics,
    missingness_diagnostics = missingness,
    truth_map = truth_map,
    reporting_checklist = reporting_checklist,
    readiness = readiness,
    readiness_decision = readiness_summary,
    reproducibility = reproducibility,
    publication_recommendations = publication_recommendations_tbl,
    publication_summary = publication_summary,
    methods_text = simulation_methods_text(spec),
    metric_catalog = metric_catalog(spec$type),
    created_at = as.character(Sys.time())
  )
  class(bundle) <- c("mcsimr_study", "list")

  if (!is.null(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    saveRDS(bundle, file.path(output_dir, "simulation-study.rds"))
    utils::write.csv(raw, file.path(output_dir, "raw-results.csv"), row.names = FALSE)
    utils::write.csv(summary, file.path(output_dir, "metric-summary.csv"), row.names = FALSE)
    if (nrow(bundle$run_manifest)) {
      utils::write.csv(bundle$run_manifest, file.path(output_dir, "run-manifest.csv"), row.names = FALSE)
    }
    if (nrow(bundle$failure_summary)) {
      utils::write.csv(bundle$failure_summary, file.path(output_dir, "failure-summary.csv"), row.names = FALSE)
    }
    if (nrow(bundle$runtime_estimate)) {
      utils::write.csv(bundle$runtime_estimate, file.path(output_dir, "runtime-estimate.csv"), row.names = FALSE)
    }
    utils::write.csv(diagnostics, file.path(output_dir, "diagnostics.csv"), row.names = FALSE)
    if (nrow(missingness)) {
      utils::write.csv(missingness, file.path(output_dir, "missingness-diagnostics.csv"), row.names = FALSE)
    }
    if (nrow(truth_map)) {
      utils::write.csv(truth_map, file.path(output_dir, "truth-map.csv"), row.names = FALSE)
    }
    utils::write.csv(reporting_checklist, file.path(output_dir, "reporting-checklist.csv"), row.names = FALSE)
    utils::write.csv(readiness, file.path(output_dir, "readiness.csv"), row.names = FALSE)
    utils::write.csv(readiness_summary, file.path(output_dir, "readiness-decision.csv"), row.names = FALSE)
    utils::write.csv(publication_recommendations_tbl, file.path(output_dir, "publication-recommendations.csv"), row.names = FALSE)
    write_reproducibility_manifest(reproducibility, file.path(output_dir, "reproducibility.yml"))
    write_publication_summary(publication_summary, file.path(output_dir, "publication-summary.md"))
    write_apa_tables(apa, file.path(output_dir, "apa-tables.md"))
    write_apa_html(apa, file.path(output_dir, "apa-tables.html"))
    write_apa_word(apa, file.path(output_dir, "apa-tables.doc"))
    writeLines(bundle$methods_text, file.path(output_dir, "methods-text.md"))
    save_metric_plots(summary, file.path(output_dir, "figures"))
    save_publication_plots(summary, diagnostics, file.path(output_dir, "publication-figures"))
  }

  bundle
}
