#' Assign simulation conditions to shards
#'
#' Splits the condition grid into a fixed number of shards so a large design
#' can be spread across cluster array jobs or several R sessions. The
#' assignment is deterministic, and every condition keeps its original
#' `condition_id` (and therefore its random seeds).
#'
#' @inheritParams run_simulation_study
#' @param shards Number of shards to split the condition grid into.
#' @param strategy How conditions are assigned: `"round_robin"` deals
#'   conditions out in turn, which balances slow and fast conditions;
#'   `"contiguous"` keeps neighboring conditions together.
#'
#' @return The condition grid as a data frame, with the columns `shard_id`,
#'   `shard_label` (such as `"shard-001-of-004"`), and `total_shards` placed
#'   first.
#'
#' @seealso [run_simulation_shard()]
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100, 200), reps = 5, betas = 0.2,
#'                      error_sd = c(1, 2))
#' condition_shards(spec, shards = 2)
#' @export
condition_shards <- function(spec,
                             shards,
                             strategy = c("round_robin", "contiguous")) {
  shards <- as.integer(shards)[1L]
  if (is.na(shards) || shards < 1L) {
    stop("`shards` must be a positive integer.", call. = FALSE)
  }
  strategy <- match.arg(strategy)
  grid <- simulation_condition_grid(spec)
  n_conditions <- nrow(grid)
  if (!n_conditions) {
    stop("The simulation design has no conditions.", call. = FALSE)
  }

  if (identical(strategy, "round_robin")) {
    shard_id <- ((seq_len(n_conditions) - 1L) %% shards) + 1L
  } else {
    base_size <- n_conditions %/% shards
    extra <- n_conditions %% shards
    sizes <- rep(base_size, shards) + as.integer(seq_len(shards) <= extra)
    shard_id <- rep(seq_len(shards), times = sizes)
  }

  out <- data.frame(
    shard_id = shard_id,
    shard_label = sprintf("shard-%03d-of-%03d", shard_id, shards),
    total_shards = shards,
    stringsAsFactors = FALSE
  )
  cbind(out, grid)
}

#' Run one shard of a simulation study
#'
#' Runs only the conditions assigned to one shard by [condition_shards()].
#' Checkpoints and outputs are written to a shard-specific subdirectory, such
#' as `shard-001-of-004`, so shards can run at the same time without
#' overwriting each other. Combine the shards afterwards with
#' [collect_checkpoint_results()].
#'
#' @inheritParams run_simulation_study
#' @inheritParams condition_shards
#' @param shard_id One-based identifier of the shard to run.
#'
#' @return A list of class `"mcsimr_study"` for the conditions in the shard;
#'   see [run_simulation_study()].
#'
#' @examples
#' root <- file.path(tempdir(), "mcsimr-shards")
#' spec <- ols_sim_spec(n = c(50, 100), reps = 5, betas = 0.2)
#'
#' for (shard in 1:2) {
#'   run_simulation_shard(spec, shard_id = shard, shards = 2,
#'                        checkpoint_dir = root)
#' }
#' raw <- collect_checkpoint_results(root)
#' summarize_ols_results(raw)
#' unlink(root, recursive = TRUE)
#' @export
run_simulation_shard <- function(spec,
                                 shard_id,
                                 shards,
                                 workers = 1L,
                                 checkpoint_dir = NULL,
                                 resume = TRUE,
                                 output_dir = NULL,
                                 strategy = c("round_robin", "contiguous")) {
  shard_id <- as.integer(shard_id)[1L]
  shards <- as.integer(shards)[1L]
  if (is.na(shard_id) || is.na(shards) || shard_id < 1L || shard_id > shards) {
    stop("`shard_id` must be between 1 and `shards`.", call. = FALSE)
  }
  strategy <- match.arg(strategy)
  shard_map <- condition_shards(spec, shards = shards, strategy = strategy)
  ids <- shard_map$condition_id[shard_map$shard_id == shard_id]
  if (!length(ids)) {
    stop(
      "Shard ", shard_id, " of ", shards, " has no assigned conditions (design has ",
      nrow(shard_map), " condition(s)).",
      call. = FALSE
    )
  }
  label <- sprintf("shard-%03d-of-%03d", shard_id, shards)

  run_simulation_study(
    spec = spec,
    workers = workers,
    checkpoint_dir = if (is.null(checkpoint_dir)) NULL else file.path(checkpoint_dir, label),
    resume = resume,
    output_dir = if (is.null(output_dir)) NULL else file.path(output_dir, label),
    condition_ids = ids
  )
}

#' Collect raw results from checkpoint files
#'
#' Reads every valid `condition_NNN.rds` checkpoint under a directory and row
#' binds them. Use it to combine sharded runs or to recover results from an
#' interrupted run. Unreadable or invalid checkpoint files are skipped.
#'
#' @param checkpoint_dir Directory containing checkpoint files.
#' @param recursive Whether to search subdirectories, which is needed for
#'   sharded runs.
#'
#' @return A data frame of raw results in the format described in
#'   [run_ols_simulation()], or an empty data frame when no valid checkpoint
#'   is found.
#'
#' @examples
#' checkpoints <- file.path(tempdir(), "mcsimr-collect")
#' spec <- ols_sim_spec(n = c(50, 100), reps = 5, betas = 0.2)
#' raw <- run_ols_simulation(spec, checkpoint_dir = checkpoints)
#'
#' collected <- collect_checkpoint_results(checkpoints)
#' nrow(collected) == nrow(raw)
#' unlink(checkpoints, recursive = TRUE)
#' @export
collect_checkpoint_results <- function(checkpoint_dir,
                                       recursive = TRUE) {
  if (is.null(checkpoint_dir) || !dir.exists(checkpoint_dir)) {
    stop("Checkpoint directory does not exist.", call. = FALSE)
  }
  files <- list.files(
    checkpoint_dir,
    pattern = "^condition_[0-9]+[.]rds$",
    recursive = recursive,
    full.names = TRUE
  )
  if (!length(files)) {
    return(data.frame())
  }
  pieces <- lapply(files, function(path) {
    tryCatch(read_condition_checkpoint(path), error = function(e) NULL)
  })
  pieces <- pieces[!vapply(pieces, is.null, logical(1L))]
  if (!length(pieces)) {
    return(data.frame())
  }
  out <- do.call(rbind, pieces)
  if ("condition_id" %in% names(out)) {
    if ("rep_id" %in% names(out)) {
      out <- out[order(out$condition_id, out$rep_id), , drop = FALSE]
    } else {
      out <- out[order(out$condition_id), , drop = FALSE]
    }
  }
  rownames(out) <- NULL
  out
}

#' List the conditions in a simulation design
#'
#' Returns one row per condition for either an OLS or a SEM specification.
#' The `condition_id` column is the identifier used by [run_condition()],
#' [condition_shards()], checkpoints and the run manifest.
#'
#' @param spec A specification from [ols_sim_spec()] or [sem_sim_spec()].
#'
#' @return A data frame with one row per condition. It always has a
#'   `condition_id` column, followed by the design factors of the study type.
#'
#' @seealso [sem_condition_grid()] for the SEM-specific grid.
#'
#' @examples
#' spec <- ols_sim_spec(n = c(50, 100), reps = 10, betas = c(0.3, 0),
#'                      error_sd = c(1, 2))
#' simulation_condition_grid(spec)
#' @export
simulation_condition_grid <- function(spec) {
  if (is_sem_spec(spec)) {
    validate_sem_spec(spec)
    return(sem_condition_grid(spec))
  }
  if (is_custom_spec(spec)) {
    validate_custom_spec(spec)
    return(custom_condition_grid(spec))
  }
  validate_ols_spec(spec)
  condition_grid(spec)
}

subset_condition_grid <- function(grid, condition_ids = NULL) {
  if (is.null(condition_ids)) {
    return(grid)
  }
  condition_ids <- as.integer(condition_ids)
  keep <- grid$condition_id %in% condition_ids
  if (!any(keep)) {
    stop("No condition rows matched `condition_ids`.", call. = FALSE)
  }
  grid[keep, , drop = FALSE]
}

#' Summarize run status and estimate remaining runtime
#'
#' `run_failure_summary()` counts conditions by status.
#' `runtime_estimate_from_manifest()` uses the durations of completed
#' conditions, for example from a pilot run, to project the time still needed.
#'
#' @param manifest A run manifest data frame from [read_run_manifest()], or
#'   the path to a checkpoint directory.
#' @param total_conditions Total number of conditions in the full design.
#'   Defaults to the number of rows in the manifest.
#'
#' @return `run_failure_summary()` returns a data frame with one row per
#'   status and the columns `status`, `conditions`, `attempts`,
#'   `median_duration_seconds`, and `total_duration_seconds`.
#'
#'   `runtime_estimate_from_manifest()` returns a one-row data frame with the
#'   columns `total_conditions`, `completed_conditions`, `failed_conditions`,
#'   `remaining_conditions`, `mean_seconds_per_condition`,
#'   `estimated_seconds_remaining`, and `estimated_finish_at`.
#'
#'   Both return an empty data frame when the manifest is empty.
#'
#' @examples
#' checkpoints <- file.path(tempdir(), "mcsimr-status")
#' spec <- ols_sim_spec(n = c(50, 100, 200), reps = 5, betas = 0.2)
#'
#' # Pilot two of the three conditions, then project the full design
#' raw <- run_ols_simulation(spec, checkpoint_dir = checkpoints,
#'                           condition_ids = 1:2)
#' manifest <- read_run_manifest(checkpoints)
#' run_failure_summary(manifest)
#' runtime_estimate_from_manifest(manifest, total_conditions = 3)
#' unlink(checkpoints, recursive = TRUE)
#' @export
run_failure_summary <- function(manifest) {
  if (is.character(manifest) && length(manifest) == 1L) {
    manifest <- read_run_manifest(manifest)
  }
  if (is.null(manifest) || !nrow(manifest)) {
    return(data.frame())
  }
  tab <- as.data.frame(table(manifest$status), stringsAsFactors = FALSE)
  names(tab) <- c("status", "conditions")
  tab$conditions <- as.integer(tab$conditions)
  tab$attempts <- vapply(tab$status, function(status) {
    rows <- manifest$status == status
    sum(manifest$attempts[rows], na.rm = TRUE)
  }, numeric(1L))
  tab$median_duration_seconds <- vapply(tab$status, function(status) {
    rows <- manifest$status == status
    vals <- manifest$duration_seconds[rows]
    vals <- vals[is.finite(vals)]
    if (!length(vals)) NA_real_ else stats::median(vals)
  }, numeric(1L))
  tab$total_duration_seconds <- vapply(tab$status, function(status) {
    rows <- manifest$status == status
    sum(manifest$duration_seconds[rows], na.rm = TRUE)
  }, numeric(1L))
  tab
}

#' @rdname run_failure_summary
#' @export
runtime_estimate_from_manifest <- function(manifest,
                                           total_conditions = NULL) {
  if (is.character(manifest) && length(manifest) == 1L) {
    manifest <- read_run_manifest(manifest)
  }
  if (is.null(manifest) || !nrow(manifest)) {
    return(data.frame())
  }
  completed <- manifest$status %in% c("completed", "resumed")
  durations <- manifest$duration_seconds[completed]
  durations <- durations[is.finite(durations) & durations > 0]
  if (is.null(total_conditions)) {
    total_conditions <- nrow(manifest)
  }
  total_conditions <- as.integer(total_conditions)[1L]
  completed_conditions <- sum(completed, na.rm = TRUE)
  failed_conditions <- sum(manifest$status == "failed", na.rm = TRUE)
  remaining_conditions <- max(0L, total_conditions - completed_conditions - failed_conditions)
  mean_seconds <- if (!length(durations)) NA_real_ else mean(durations)
  remaining_seconds <- if (is.na(mean_seconds)) NA_real_ else remaining_conditions * mean_seconds
  data.frame(
    total_conditions = total_conditions,
    completed_conditions = completed_conditions,
    failed_conditions = failed_conditions,
    remaining_conditions = remaining_conditions,
    mean_seconds_per_condition = mean_seconds,
    estimated_seconds_remaining = remaining_seconds,
    estimated_finish_at = if (is.na(remaining_seconds)) NA_character_ else as.character(Sys.time() + remaining_seconds),
    stringsAsFactors = FALSE
  )
}
