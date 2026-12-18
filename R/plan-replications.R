#' Plan the number of Monte Carlo replications for a target precision
#'
#' Computes the number of replications per condition needed to achieve a
#' desired Monte Carlo standard error (MCSE), following Morris, White, and
#' Crowther (2019). Pass a completed pilot study or metric summary to `pilot`
#' to base the calculation on observed empirical standard errors and
#' convergence rates, or supply analytic inputs directly before running a
#' simulation.
#'
#' @param target_mcse Positive target Monte Carlo standard error (for example
#'   `0.005` for coverage or `0.01` for power).
#' @param metric Target performance measure: `"coverage"`, `"power"`,
#'   `"type_i_error"`, `"rejection_rate"`, or `"bias"`.
#' @param expected Expected proportion for proportion-based metrics
#'   (`"coverage"`, `"power"`, `"type_i_error"`, or `"rejection_rate"`).
#'   Defaults to `0.95` for `"coverage"`, `0.05` for `"type_i_error"`, and
#'   `0.50` (the conservative worst case) for `"power"` and
#'   `"rejection_rate"`. Ignored when `metric = "bias"`.
#' @param empirical_se Expected empirical standard error of the parameter
#'   estimate, required when `metric = "bias"` and `pilot` is `NULL`.
#' @param convergence_rate Expected proportion of replications that will
#'   converge, in `(0, 1]`. Planned replications are inflated by
#'   `1 / convergence_rate` so enough converged replications remain.
#' @param pilot Optional pilot study from [run_simulation_study()] or summary
#'   data frame from [summarize_ols_results()] / [summarize_sem_results()].
#'   When supplied, `empirical_se` (for `"bias"`) and `convergence_rate` are
#'   estimated from the pilot, and a per-row breakdown is returned alongside
#'   the overall recommendation.
#'
#' @details
#' Following Morris, White, and Crowther (2019, Section 5.3):
#' \itemize{
#'   \item For proportion metrics (coverage, power, Type I error, rejection
#'     rate), the required number of converged replications is
#'     \eqn{\lceil p(1 - p) / \mathrm{MCSE}^2 \rceil}.
#'   \item For bias, the required number of converged replications is
#'     \eqn{\lceil (\mathrm{EmpSE} / \mathrm{MCSE})^2 \rceil}.
#'   \item When `convergence_rate < 1`, the total scheduled replications are
#'     inflated to \eqn{\lceil n_{\mathrm{converged}} / c \rceil}.
#' }
#'
#' @return A list of class `c("mcsimr_replication_plan", "list")` with:
#'   \describe{
#'     \item{`metric`}{Target metric name.}
#'     \item{`target_mcse`}{Requested target MCSE.}
#'     \item{`required_converged`}{Minimum converged replications needed.}
#'     \item{`recommended_reps`}{Total replications to schedule after
#'       adjusting for `convergence_rate`.}
#'     \item{`convergence_rate`}{Convergence rate used for adjustment.}
#'     \item{`expected`}{Expected proportion used (`NA` for `"bias"`).}
#'     \item{`empirical_se`}{Empirical SE used (`NA` for proportion metrics).}
#'     \item{`details`}{Data frame with the per-condition/parameter calculation
#'       when `pilot` is supplied, or a one-row summary data frame otherwise.}
#'     \item{`justification`}{Plain-language sentence suitable for a
#'       dissertation or manuscript methods section.}
#'   }
#'
#' @references
#' Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
#' studies to evaluate statistical methods. *Statistics in Medicine*, 38(11),
#' 2074-2102. \doi{10.1002/sim.8086}
#'
#' @seealso [metric_catalog()], [simulation_readiness()],
#'   [simulation_methods_text()]
#'
#' @examples
#' # Analytic planning for 95% CI coverage with MCSE <= 0.005
#' plan_replications(target_mcse = 0.005, metric = "coverage")
#'
#' # Conservative worst-case power precision with 90% expected convergence
#' plan_replications(
#'   target_mcse = 0.01,
#'   metric = "power",
#'   convergence_rate = 0.90
#' )
#'
#' # Pilot-based planning for bias precision
#' spec <- ols_sim_spec(n = c(50, 100), reps = 30, betas = c(0.3, 0))
#' pilot <- run_simulation_study(spec)
#' plan_replications(target_mcse = 0.01, metric = "bias", pilot = pilot)
#' @export
plan_replications <- function(target_mcse = 0.005,
                              metric = c("coverage", "power", "type_i_error", "rejection_rate", "bias"),
                              expected = NULL,
                              empirical_se = NULL,
                              convergence_rate = NULL,
                              pilot = NULL) {
  metric <- match.arg(metric)
  target_mcse <- validate_finite_numeric(target_mcse, "target_mcse", scalar = TRUE, lower = 0, lower_open = TRUE)

  pilot_summary <- NULL
  if (!is.null(pilot)) {
    pilot_summary <- extract_pilot_summary(pilot, metric = metric)
  }

  if (is.null(convergence_rate)) {
    if (!is.null(pilot_summary) && "convergence_rate" %in% names(pilot_summary)) {
      vals <- pilot_summary$convergence_rate[is.finite(pilot_summary$convergence_rate) & pilot_summary$convergence_rate > 0]
      convergence_rate <- if (length(vals)) min(vals) else 1
    } else {
      convergence_rate <- 1
    }
  }
  convergence_rate <- validate_finite_numeric(
    convergence_rate, "convergence_rate", scalar = TRUE,
    lower = 0, upper = 1, lower_open = TRUE, upper_open = FALSE
  )

  if (identical(metric, "bias")) {
    if (!is.null(pilot_summary)) {
      se_vals <- pilot_summary$empirical_se
      valid <- is.finite(se_vals) & se_vals > 0
      if (!any(valid)) {
        stop(
          "Pilot summary does not contain finite positive `empirical_se` values. ",
          "Run at least 2 converged replications per condition or supply `empirical_se`.",
          call. = FALSE
        )
      }
      req_conv <- safe_ceiling((se_vals / target_mcse)^2)
      conv_vec <- if ("convergence_rate" %in% names(pilot_summary)) {
        ifelse(
          is.finite(pilot_summary$convergence_rate) & pilot_summary$convergence_rate > 0,
          pilot_summary$convergence_rate,
          convergence_rate
        )
      } else {
        rep(convergence_rate, nrow(pilot_summary))
      }
      rec_vec <- safe_ceiling(req_conv / conv_vec)
      details <- data.frame(
        condition_id = if ("condition_id" %in% names(pilot_summary)) pilot_summary$condition_id else seq_len(nrow(pilot_summary)),
        n = if ("n" %in% names(pilot_summary)) pilot_summary$n else NA_integer_,
        term = if ("term" %in% names(pilot_summary)) pilot_summary$term else NA_character_,
        empirical_se = se_vals,
        convergence_rate = conv_vec,
        required_converged = as.integer(req_conv),
        recommended_reps = as.integer(rec_vec),
        stringsAsFactors = FALSE
      )
      empirical_se <- max(se_vals[valid])
      required_converged <- as.integer(max(req_conv[valid]))
      recommended_reps <- as.integer(max(rec_vec[valid]))
    } else {
      if (is.null(empirical_se)) {
        stop("Supply `empirical_se` or a `pilot` study when `metric = \"bias\"`.", call. = FALSE)
      }
      empirical_se <- validate_finite_numeric(empirical_se, "empirical_se", scalar = TRUE, lower = 0, lower_open = TRUE)
      required_converged <- safe_ceiling((empirical_se / target_mcse)^2)
      recommended_reps <- safe_ceiling(required_converged / convergence_rate)
      details <- data.frame(
        metric = metric,
        empirical_se = empirical_se,
        target_mcse = target_mcse,
        convergence_rate = convergence_rate,
        required_converged = required_converged,
        recommended_reps = recommended_reps,
        stringsAsFactors = FALSE
      )
    }
    expected_out <- NA_real_
    justification <- paste0(
      "To keep the Monte Carlo standard error of bias at or below ",
      format(target_mcse, trim = TRUE),
      " given a maximum empirical standard error of ",
      round(empirical_se, 4),
      " (Morris, White, & Crowther, 2019), at least ",
      required_converged,
      " converged replications per condition are needed",
      if (convergence_rate < 1) {
        paste0(
          " (", recommended_reps, " scheduled replications assuming ",
          round(100 * convergence_rate, 1), "% convergence)."
        )
      } else {
        "."
      }
    )
  } else {
    if (is.null(expected)) {
      pilot_alpha <- if (inherits(pilot, "mcsimr_study") && !is.null(pilot$spec$alpha)) {
        pilot$spec$alpha
      } else {
        0.05
      }
      expected <- switch(
        metric,
        coverage = 1 - pilot_alpha,
        type_i_error = pilot_alpha,
        0.50
      )
    }
    expected <- validate_finite_numeric(
      expected, "expected", scalar = TRUE,
      lower = 0, upper = 1, lower_open = TRUE, upper_open = TRUE
    )
    required_converged <- safe_ceiling(expected * (1 - expected) / (target_mcse^2))
    recommended_reps <- safe_ceiling(required_converged / convergence_rate)
    details <- data.frame(
      metric = metric,
      expected = expected,
      target_mcse = target_mcse,
      convergence_rate = convergence_rate,
      required_converged = required_converged,
      recommended_reps = recommended_reps,
      stringsAsFactors = FALSE
    )
    expected_out <- expected
    empirical_se <- NA_real_
    metric_label <- switch(
      metric,
      coverage = "confidence interval coverage",
      power = "statistical power",
      type_i_error = "Type I error rate",
      rejection_rate = "rejection rate"
    )
    justification <- paste0(
      "To estimate ", metric_label, " (expected = ", format(expected, trim = TRUE),
      ") with a Monte Carlo standard error of at most ", format(target_mcse, trim = TRUE),
      " (Morris, White, & Crowther, 2019), at least ", required_converged,
      " converged replications per condition are needed",
      if (convergence_rate < 1) {
        paste0(
          " (", recommended_reps, " scheduled replications assuming ",
          round(100 * convergence_rate, 1), "% convergence)."
        )
      } else {
        "."
      }
    )
  }

  out <- list(
    metric = metric,
    target_mcse = target_mcse,
    required_converged = required_converged,
    recommended_reps = recommended_reps,
    convergence_rate = convergence_rate,
    expected = expected_out,
    empirical_se = empirical_se,
    details = details,
    justification = justification
  )
  class(out) <- c("mcsimr_replication_plan", "list")
  out
}

extract_pilot_summary <- function(pilot, metric) {
  if (inherits(pilot, "mcsimr_study")) {
    if (identical(metric, "bias") && !"empirical_se" %in% names(pilot$summary)) {
      if (is_sem_spec(pilot$spec)) {
        return(summarize_sem_results(pilot$raw_results, metrics = c("empirical_se", "convergence_rate")))
      }
      if (is_custom_spec(pilot$spec)) {
        return(summarize_custom_results(pilot$raw_results, metrics = c("empirical_se", "convergence_rate")))
      }
      return(summarize_ols_results(pilot$raw_results, metrics = c("empirical_se", "convergence_rate")))
    }
    return(pilot$summary)
  }
  if (is.data.frame(pilot)) {
    return(pilot)
  }
  stop("`pilot` must be an `mcsimr_study` bundle or a summary data frame.", call. = FALSE)
}

safe_ceiling <- function(x) {
  as.integer(ceiling(x - 1e-12 * pmax(1, abs(x))))
}
