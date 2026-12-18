#' Vary population parameters across SEM simulation conditions
#'
#' Describes which parameters of the population model take several values.
#' Each parameter is identified in lavaan's `lhs op rhs` form and paired with
#' a vector of population values. [sem_sim_spec()] fully crosses those values
#' with each other and with the other design factors.
#'
#' @param lhs,op,rhs Character vectors of equal length identifying each
#'   parameter. For example `lhs = "f"`, `op = "=~"`, `rhs = "y2"` is the
#'   loading of `y2` on `f`.
#' @param values A list with one numeric vector of population values per
#'   parameter.
#' @param label Optional display labels. Defaults to `"lhs op rhs"`.
#' @param group Optional character vector of group names of the same length as
#'   `lhs`. Parameters that share the same `group` name vary together in
#'   lockstep as a single experimental factor (and must have the same number of
#'   values), rather than being crossed into all combinations. For example,
#'   giving all factor loadings `group = "loading_level"` varies them jointly
#'   across low, medium, and high levels (3 conditions instead of \eqn{3^p}).
#'   When `NULL` (the default), each parameter varies independently.
#'
#' @return A data frame with one row per varied parameter and the columns
#'   `lhs`, `op`, `rhs`, `label`, `group`, and `values` (a list column of
#'   numeric vectors). Calling the function with no arguments returns a
#'   zero-row data frame, meaning no parameter is varied.
#'
#' @details
#' Avoid varying a parameter that the fitted model fixes for identification,
#' such as a latent variance when `std_lv = TRUE` or a first loading when
#' `std_lv = FALSE`. The other parameters of that latent variable would then
#' be estimated on a different scale than their population values.
#' [simulation_readiness()] warns when this happens.
#'
#' @seealso [sem_model_parameters()] to list the parameters that can be
#'   varied.
#'
#' @examples
#' # Cross two loadings of y2 with two residual variances of y4: four
#' # combinations
#' sem_parameter_conditions(
#'   lhs = c("f", "y4"),
#'   op = c("=~", "~~"),
#'   rhs = c("y2", "y4"),
#'   values = list(c(0.6, 0.8), c(0.6, 0.75))
#' )
#' @export
sem_parameter_conditions <- function(lhs = character(),
                                     op = character(),
                                     rhs = character(),
                                     values = list(),
                                     label = NULL,
                                     group = NULL) {
  if (length(lhs) == 0L) {
    return(data.frame(
      lhs = character(),
      op = character(),
      rhs = character(),
      label = character(),
      group = character(),
      values = I(list()),
      stringsAsFactors = FALSE
    ))
  }
  if (length(lhs) != length(op) || length(op) != length(rhs)) {
    stop("`lhs`, `op`, and `rhs` must have the same length.", call. = FALSE)
  }
  if (!is.list(values)) {
    values <- as.list(values)
  }
  if (length(values) != length(lhs)) {
    stop("`values` must contain one vector of condition values per parameter.", call. = FALSE)
  }
  values <- lapply(seq_along(values), function(i) {
    v <- suppressWarnings(as.numeric(values[[i]]))
    if (!length(v) || any(!is.finite(v))) {
      stop("Condition values for parameter ", i, " must contain finite numbers.", call. = FALSE)
    }
    v
  })
  if (is.null(label)) {
    label <- paste(lhs, op, rhs)
  } else if (length(label) != length(lhs)) {
    stop("`label` must have the same length as `lhs`.", call. = FALSE)
  }
  if (is.null(group)) {
    group <- paste0("param_", seq_along(lhs))
  } else {
    if (length(group) == 1L) {
      group <- rep(as.character(group), length(lhs))
    }
    if (!is.character(group) || length(group) != length(lhs) || any(is.na(group)) || any(!nzchar(trimws(group)))) {
      stop("`group` must be NULL or a character vector of non-empty group names matching `lhs`.", call. = FALSE)
    }
    group <- trimws(as.character(group))
  }
  for (g in unique(group)) {
    idx <- which(group == g)
    lens <- vapply(values[idx], length, integer(1L))
    if (length(unique(lens)) > 1L) {
      stop(
        "Parameters sharing group `", g, "` must have the same number of condition values.",
        call. = FALSE
      )
    }
  }
  data.frame(
    lhs = as.character(lhs),
    op = as.character(op),
    rhs = as.character(rhs),
    label = as.character(label),
    group = as.character(group),
    values = I(values),
    stringsAsFactors = FALSE
  )
}

normalize_sem_parameter_conditions <- function(parameter_conditions = NULL) {
  if (is.null(parameter_conditions)) {
    return(sem_parameter_conditions())
  }
  if (!is.data.frame(parameter_conditions)) {
    stop("`parameter_conditions` must be a data frame.", call. = FALSE)
  }
  required <- c("lhs", "op", "rhs", "values")
  missing <- setdiff(required, names(parameter_conditions))
  if (length(missing)) {
    stop("`parameter_conditions` is missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  label <- parameter_conditions$label
  if (is.null(label)) {
    label <- paste(parameter_conditions$lhs, parameter_conditions$op, parameter_conditions$rhs)
  }
  group <- parameter_conditions$group
  values <- parameter_conditions$values
  if (!is.list(values)) {
    values <- lapply(values, function(x) {
      if (is.character(x)) {
        as.numeric(trimws(strsplit(x, ",", fixed = TRUE)[[1L]]))
      } else {
        as.numeric(x)
      }
    })
  }
  sem_parameter_conditions(
    lhs = parameter_conditions$lhs,
    op = parameter_conditions$op,
    rhs = parameter_conditions$rhs,
    values = values,
    label = label,
    group = group
  )
}

sem_condition_column_names <- function(parameter_conditions) {
  if (nrow(parameter_conditions) == 0L) {
    return(character())
  }
  paste0("param_", seq_len(nrow(parameter_conditions)))
}

apply_sem_parameter_conditions <- function(population_model, parameter_conditions, condition) {
  parameter_conditions <- normalize_sem_parameter_conditions(parameter_conditions)
  if (nrow(parameter_conditions) == 0L) {
    return(population_model)
  }

  tab <- lavaan::lavaanify(population_model, fixed.x = FALSE)
  cols <- sem_condition_column_names(parameter_conditions)

  for (i in seq_len(nrow(parameter_conditions))) {
    value <- condition[[cols[[i]]]]
    target_key <- sem_canonical_key(
      parameter_conditions$lhs[[i]],
      parameter_conditions$op[[i]],
      parameter_conditions$rhs[[i]]
    )
    hit <- sem_canonical_key(tab$lhs, tab$op, tab$rhs) == target_key
    if (!any(hit)) {
      stop(
        "Parameter condition not found in population model: ",
        parameter_conditions$lhs[[i]], " ",
        parameter_conditions$op[[i]], " ",
        parameter_conditions$rhs[[i]],
        call. = FALSE
      )
    }
    tab$ustart[hit] <- as.numeric(value)
    tab$free[hit] <- 0L
  }

  tab
}

#' List the parameters of a lavaan model
#'
#' Parses lavaan syntax and returns its parameters, which is useful for
#' finding the `lhs`, `op`, and `rhs` values needed by
#' [sem_parameter_conditions()].
#'
#' @param model lavaan model syntax as a single string.
#' @param operators lavaan operators to keep.
#' @param include_fixed Whether parameters fixed to a value in the syntax are
#'   returned. Population models usually fix every parameter.
#'
#' @return A data frame with one row per parameter and the columns `lhs`,
#'   `op`, `rhs`, `label`, `value` (the value given in the syntax, otherwise
#'   `NA`), and `free` (logical).
#'
#' @examples
#' preset <- sem_model_preset("one_factor_cfa")
#' sem_model_parameters(preset$population_model)
#' sem_model_parameters(preset$fitted_model, operators = "=~")
#' @export
sem_model_parameters <- function(model,
                                 operators = c("=~", "~", "~~", "~1"),
                                 include_fixed = TRUE) {
  stopifnot(length(model) == 1L, nzchar(model))
  tab <- tryCatch(
    lavaan::lavaanify(model, fixed.x = FALSE),
    error = function(e) {
      stop("Could not parse lavaan model syntax: ", conditionMessage(e), call. = FALSE)
    }
  )
  keep <- tab$op %in% operators
  if (!include_fixed && "free" %in% names(tab)) {
    keep <- keep & tab$free > 0L
  }
  tab <- tab[keep, , drop = FALSE]
  if (!nrow(tab)) {
    return(data.frame(
      lhs = character(),
      op = character(),
      rhs = character(),
      label = character(),
      value = numeric(),
      free = logical(),
      stringsAsFactors = FALSE
    ))
  }

  value <- tab$ustart
  value[is.na(value)] <- NA_real_
  out <- data.frame(
    lhs = tab$lhs,
    op = tab$op,
    rhs = tab$rhs,
    label = paste(tab$lhs, tab$op, tab$rhs),
    value = as.numeric(value),
    free = tab$free > 0L,
    stringsAsFactors = FALSE
  )
  unique(out)
}

#' Summarize and sanity-check an SEM design
#'
#' `sem_design_summary()` reports the size of each design factor and of the
#' whole condition grid. `sem_design_warnings()` flags designs that are very
#' large, use few replications, or combine missing data with listwise
#' deletion.
#'
#' @inheritParams sem_condition_grid
#'
#' @return `sem_design_summary()` returns a data frame with one row per
#'   design factor and the columns `factor`, `levels` (a count), and `values`
#'   (a readable listing).
#'
#'   `sem_design_warnings()` returns a data frame with the character columns
#'   `level` (`"ok"`, `"info"`, or `"warning"`) and `message`.
#'
#' @seealso [validate_simulation_design()], [simulation_readiness()]
#'
#' @examples
#' preset <- sem_model_preset("one_factor_cfa")
#' spec <- sem_sim_spec(
#'   preset$population_model,
#'   preset$fitted_model,
#'   n = c(100, 200),
#'   reps = 50,
#'   missing_rate = c(0, 0.2),
#'   parameter_conditions = preset$parameter_conditions
#' )
#' sem_design_summary(spec)
#' sem_design_warnings(spec)
#' @export
sem_design_summary <- function(spec) {
  validate_sem_spec(spec)
  grid <- sem_condition_grid(spec)
  parameter_conditions <- normalize_sem_parameter_conditions(spec$parameter_conditions)
  parameter_grid_size <- if (nrow(parameter_conditions)) {
    grps <- unique(parameter_conditions$group)
    prod(vapply(grps, function(g) {
      length(parameter_conditions$values[[which(parameter_conditions$group == g)[[1L]]]])
    }, integer(1L)))
  } else {
    1L
  }

  total_fits <- as.numeric(nrow(grid)) * as.numeric(spec$reps)
  data.frame(
    factor = c(
      "Sample sizes",
      "Estimators",
      "Missing rates",
      "Missing mechanisms",
      "Skewness values",
      "Kurtosis values",
      "Varied lavaan parameters",
      "Parameter combinations",
      "Total conditions",
      "Total model fits"
    ),
    levels = c(
      length(spec$n),
      length(spec$estimator),
      length(spec$missing_rate),
      length(spec$missing_mechanism),
      length(spec$skewness),
      length(spec$kurtosis),
      nrow(parameter_conditions),
      parameter_grid_size,
      nrow(grid),
      total_fits
    ),
    values = c(
      sem_design_values(spec$n),
      sem_design_values(spec$estimator),
      sem_design_values(spec$missing_rate),
      sem_design_values(spec$missing_mechanism),
      sem_design_values(spec$skewness),
      sem_design_values(spec$kurtosis),
      if (nrow(parameter_conditions)) paste(parameter_conditions$label, collapse = "; ") else "none",
      if (nrow(parameter_conditions)) {
        paste(vapply(parameter_conditions$values, sem_design_values, character(1L)), collapse = " x ")
      } else {
        "none"
      },
      as.character(nrow(grid)),
      format(total_fits, scientific = FALSE, trim = TRUE)
    ),
    stringsAsFactors = FALSE
  )
}

#' @rdname sem_design_summary
#' @export
sem_design_warnings <- function(spec) {
  validate_sem_spec(spec)
  grid <- sem_condition_grid(spec)
  parameter_conditions <- normalize_sem_parameter_conditions(spec$parameter_conditions)
  messages <- list()

  add_message <- function(level, message) {
    messages[[length(messages) + 1L]] <<- data.frame(
      level = level,
      message = message,
      stringsAsFactors = FALSE
    )
  }

  total_fits <- as.numeric(nrow(grid)) * as.numeric(spec$reps)
  if (total_fits >= 10000) {
    add_message(
      "warning",
      paste0(
        "This design schedules ", format(total_fits, scientific = FALSE, trim = TRUE),
        " fitted models. Use checkpoints, parallel workers, and preferably targets or HPC sharding."
      )
    )
  }
  if (spec$reps < 100L) {
    add_message(
      "info",
      "Fewer than 100 replications is useful for a smoke test, but final Monte Carlo evidence usually needs many more replications."
    )
  }
  if (!nrow(parameter_conditions)) {
    add_message(
      "info",
      "No lavaan population parameters are varied yet; the design only crosses global factors such as N, estimator, missingness, and nonnormality."
    )
  }
  if (any(spec$missing_rate > 0) && identical(tolower(spec$missing), "listwise")) {
    add_message(
      "warning",
      "Missingness is enabled while lavaan uses listwise deletion. Consider FIML when the estimand and mechanism make that appropriate."
    )
  }
  if ("mar" %in% spec$missing_mechanism && is.null(spec$missing_driver)) {
    add_message(
      "info",
      "MAR missingness has no driver variable set; mcsimr will use the first generated variable that is not a missingness target."
    )
  }
  if ("mar" %in% spec$missing_mechanism && !is.null(spec$missing_driver) &&
      !is.null(spec$missing_targets) && spec$missing_driver %in% spec$missing_targets) {
    add_message(
      "warning",
      paste0(
        "MAR missing_driver (`", spec$missing_driver,
        "`) is also listed in `missing_targets`, which makes missingness on that variable MNAR."
      )
    )
  }
  if (any(spec$missing_rate >= 0.40)) {
    add_message(
      "warning",
      "At least one missing-data condition removes 40% or more of targeted cells. Monitor convergence and admissibility closely."
    )
  }
  if (!is.null(spec$ordered) && any(toupper(spec$estimator) %in% c("ML", "MLR", "MLM", "MLMV", "MLMVS", "GLS"))) {
    add_message(
      "warning",
      "Ordered categorical indicators are enabled alongside a continuous ML/GLS estimator. Consider WLSMV or DWLS for ordinal SEM."
    )
  }
  scale_mismatches <- sem_scale_mismatches(spec)
  if (nrow(scale_mismatches)) {
    add_message("warning", sem_scale_mismatch_message(scale_mismatches))
  }
  if (nrow(grid) >= 250L) {
    add_message(
      "warning",
      "The condition grid is large. Run a small pilot first, then use checkpoints or a targets pipeline for the full study."
    )
  }
  if (!length(messages)) {
    add_message("ok", "The design is ready for a pilot run.")
  }

  do.call(rbind, messages)
}

sem_design_values <- function(x, max_values = 6L) {
  x <- as.character(x)
  x <- x[nzchar(x)]
  if (!length(x)) {
    return("none")
  }
  if (length(x) > max_values) {
    return(paste0(paste(x[seq_len(max_values)], collapse = ", "), ", ..."))
  }
  paste(x, collapse = ", ")
}

# Parameters that the fitted model fixes to a value other than the population
# value. Such constraints put the remaining parameters of that latent variable
# on a different scale than the population values, which shows up as spurious
# bias. Returns a data frame with one row per mismatch (possibly zero rows).
sem_scale_mismatches <- function(spec) {
  empty <- data.frame(
    label = character(), fixed_value = numeric(), population_value = character(),
    stringsAsFactors = FALSE
  )
  population <- tryCatch(
    lavaan::lavaanify(spec$population_model, fixed.x = FALSE),
    error = function(e) NULL
  )
  fitted <- tryCatch(
    lavaan::lavaanify(spec$fitted_model, fixed.x = FALSE, auto = TRUE, std.lv = isTRUE(spec$std_lv)),
    error = function(e) NULL
  )
  if (is.null(population) || is.null(fitted)) {
    return(empty)
  }

  latents <- unique(fitted$lhs[fitted$op == "=~"])
  varied <- normalize_sem_parameter_conditions(spec$parameter_conditions)
  constraint <- fitted$free == 0L & !is.na(fitted$ustart) & (
    fitted$op == "=~" |
      (fitted$op == "~~" & fitted$lhs == fitted$rhs & fitted$lhs %in% latents)
  )

  rows <- lapply(which(constraint), function(i) {
    target_key <- sem_canonical_key(fitted$lhs[[i]], fitted$op[[i]], fitted$rhs[[i]])
    same <- function(tab) sem_canonical_key(tab$lhs, tab$op, tab$rhs) == target_key
    values <- c(population$ustart[same(population)], unlist(varied$values[same(varied)]))
    values <- unique(values[!is.na(values)])
    values <- values[abs(values - fitted$ustart[[i]]) > 1e-8]
    if (!length(values)) {
      return(NULL)
    }
    data.frame(
      label = paste(fitted$lhs[[i]], fitted$op[[i]], fitted$rhs[[i]]),
      fixed_value = fitted$ustart[[i]],
      population_value = paste(values, collapse = ", "),
      stringsAsFactors = FALSE
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1L))]
  if (!length(rows)) {
    return(empty)
  }
  do.call(rbind, rows)
}

sem_scale_mismatch_message <- function(mismatches, max_listed = 4L) {
  shown <- utils::head(mismatches, max_listed)
  listed <- paste0(
    shown$label, " (fixed to ", shown$fixed_value, ", population ", shown$population_value, ")",
    collapse = "; "
  )
  if (nrow(mismatches) > max_listed) {
    listed <- paste0(listed, "; and ", nrow(mismatches) - max_listed, " more")
  }
  paste0(
    "The fitted model fixes parameter(s) to values that differ from the population model: ",
    listed,
    ". Other parameters of these latent variables are then estimated on a different scale",
    " than their population values, so their bias, RMSE, and coverage will reflect the",
    " scaling difference rather than estimator performance."
  )
}
