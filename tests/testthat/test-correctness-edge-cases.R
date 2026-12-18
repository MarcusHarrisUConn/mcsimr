test_that("SEM confidence intervals respect the study alpha level", {
  skip_if_lavaan_runtime_unavailable()
  preset <- sem_model_preset("one_factor_cfa")
  spec90 <- sem_sim_spec(
    preset$population_model, preset$fitted_model,
    n = 300, reps = 1, alpha = 0.10, seed = 2468
  )
  spec99 <- sem_sim_spec(
    preset$population_model, preset$fitted_model,
    n = 300, reps = 1, alpha = 0.01, seed = 2468
  )
  r90 <- run_sem_simulation(spec90)
  r99 <- run_sem_simulation(spec99)

  expect_true(all(r90$converged))
  free <- is.finite(r90$std_error) & r90$std_error > 0
  expect_true(any(free))
  expect_equal(r90$estimate, r99$estimate)
  expect_equal(
    r90$conf_high[free] - r90$estimate[free],
    stats::qnorm(0.95) * r90$std_error[free],
    tolerance = 1e-6
  )
  expect_equal(
    r99$conf_high[free] - r99$estimate[free],
    stats::qnorm(0.995) * r99$std_error[free],
    tolerance = 1e-6
  )
  expect_true(all(r99$conf_low[free] < r90$conf_low[free]))
})

test_that("sem_improper_solution catches both negative variances and non-PD covariance matrices", {
  skip_if_lavaan_runtime_unavailable()
  # Direct negative variance check without fit object
  pe_neg <- data.frame(lhs = "y1", op = "~~", rhs = "y1", est = -0.1, stringsAsFactors = FALSE)
  expect_true(mcsimr:::sem_improper_solution(pe_neg))

  # Factor correlation > 1 with all positive variances (non-PD cov.lv)
  pop <- paste(
    "f1 =~ 0.5*y1 + 0.5*y2 + 0.5*y3",
    "f2 =~ 0.5*y4 + 0.5*y5 + 0.5*y6",
    "f1 ~~ 1*f1", "f2 ~~ 1*f2", "f1 ~~ 0.95*f2",
    "y1 ~~ 0.75*y1", "y2 ~~ 0.75*y2", "y3 ~~ 0.75*y3",
    "y4 ~~ 0.75*y4", "y5 ~~ 0.75*y5", "y6 ~~ 0.75*y6",
    sep = "\n"
  )
  fit_mod <- "f1 =~ y1 + y2 + y3\nf2 =~ y4 + y5 + y6\nf1 ~~ f2"
  set.seed(1)
  dat <- lavaan::simulateData(pop, sample.nobs = 35)
  fit <- suppressWarnings(lavaan::sem(fit_mod, data = dat, std.lv = TRUE))
  pe <- lavaan::parameterEstimates(fit)
  vars <- pe[pe$op == "~~" & pe$lhs == pe$rhs, ]
  if (all(vars$est >= 0) && identical(suppressWarnings(lavaan::lavInspect(fit, "post.check")), FALSE)) {
    expect_true(mcsimr:::sem_improper_solution(pe, fit = fit))
  }
})

test_that("multi-group SEM missingness never deletes the group column", {
  skip_if_lavaan_runtime_unavailable()
  preset <- sem_model_preset("one_factor_cfa")
  for (mech in c("mcar", "mar", "mnar")) {
    spec <- sem_sim_spec(
      preset$population_model, preset$fitted_model,
      n = 120, reps = 1,
      group_variable = "arm", group_labels = c("control", "treatment"),
      missing_rate = 0.20, missing_mechanism = mech, missing = "fiml", seed = 11
    )
    dat <- mcsimr:::simulate_sem_data(spec, spec$population_model, 120)
    expect_no_warning(
      dat_m <- mcsimr:::apply_sem_missing(
        dat, rate = 0.20, mechanism = mech, exclude = "arm"
      )
    )
    expect_false(anyNA(dat_m$arm))
    expect_true(anyNA(dat_m[setdiff(names(dat_m), "arm")]))

    ms <- mcsimr:::sem_missingness_summary(dat_m, mechanism = mech, exclude = "arm")
    expect_identical(ms$total_cells, 4L * 120L)
  }

  # End-to-end multi-group SEM run with missingness
  spec_mg <- sem_sim_spec(
    preset$population_model, preset$fitted_model,
    n = 160, reps = 2,
    group_variable = "arm", group_labels = c("control", "treatment"),
    missing_rate = 0.15, missing_mechanism = "mar", missing = "fiml", seed = 5
  )
  raw <- run_sem_simulation(spec_mg)
  expect_true(all(is.na(raw$error)))
  expect_true(all(raw$group %in% c("control", "treatment")))
})

test_that("sem_group_sample_sizes always sums to n with positive group counts", {
  counts <- mcsimr:::sem_group_sample_sizes(10L, c("a", "b"), c(0.99, 0.01))
  expect_identical(sum(counts), 10L)
  expect_true(all(counts >= 1L))

  counts3 <- mcsimr:::sem_group_sample_sizes(100L, c("a", "b", "c"), c(1 / 3, 1 / 3, 1 / 3))
  expect_identical(sum(counts3), 100L)
  expect_true(all(counts3 %in% c(33L, 34L)))
})

test_that("MAR missingness with explicit driver and NULL targets excludes the driver", {
  set.seed(12)
  dat <- data.frame(y1 = rnorm(200), y2 = rnorm(200), y3 = rnorm(200))
  res <- mcsimr:::apply_sem_missing(dat, rate = 0.30, mechanism = "mar", targets = NULL, driver = "y2")
  expect_false(anyNA(res$y2))
  expect_true(anyNA(res$y1))
  expect_true(anyNA(res$y3))

  # Steep slope still calibrates expected rate closely via extendInt
  probs <- mcsimr:::missing_probabilities(c(rnorm(500), 12), rate = 0.25, slope = 5)
  expect_equal(mean(probs), 0.25, tolerance = 1e-3)
})

test_that("symmetric covariances match across declaration orders", {
  pop <- paste(
    "f1 =~ 0.70*y1 + 0.80*y2 + 0.75*y3",
    "f2 =~ 0.65*y4 + 0.85*y5 + 0.70*y6",
    "f1 ~~ 1*f1", "f2 ~~ 1*f2", "f1 ~~ 0.30*f2",
    "y1 ~~ 0.51*y1", "y2 ~~ 0.36*y2", "y3 ~~ 0.4375*y3",
    "y4 ~~ 0.5775*y4", "y5 ~~ 0.2775*y5", "y6 ~~ 0.51*y6",
    sep = "\n"
  )
  fit_rev <- "f2 =~ y4 + y5 + y6\nf1 =~ y1 + y2 + y3\nf2 ~~ f1"

  tm <- sem_truth_map(pop, fit_rev)
  cov_row <- tm[tm$op == "~~" & tm$lhs != tm$rhs, ]
  expect_true(cov_row$truth_available)
  expect_equal(cov_row$true_value, 0.30)

  pc <- sem_parameter_conditions("f2", "~~", "f1", list(c(0.20, 0.40)))
  spec <- sem_sim_spec(pop, fit_rev, n = 100, reps = 1, parameter_conditions = pc)
  val <- validate_simulation_design(spec)
  expect_false(any(val$level == "error"))

  grid <- sem_condition_grid(spec)
  cond_tab <- mcsimr:::apply_sem_parameter_conditions(pop, pc, grid[1, , drop = FALSE])
  expect_equal(unname(mcsimr:::sem_true_values(cond_tab)[["f1|~~|f2"]]), 0.20)
})

test_that("OLS handles rank-deficient fitted formulas without crashing", {
  spec <- ols_sim_spec(
    n = 30, reps = 2, betas = c(0.2, 0.3),
    fitted_formula = "y ~ x1 + I(2 * x1)", seed = 10
  )
  raw <- run_ols_simulation(spec)
  expect_true(all(raw$converged))
  expect_true("x1" %in% raw$term)
  sm <- summarize_ols_results(raw)
  expect_identical(sm$term, "x1")
})

test_that("summaries handle NA converged, partial NAs, all NAs, and reject invalid metrics", {
  spec <- ols_sim_spec(n = 30, reps = 4, betas = 0.2, seed = 12)
  raw <- run_ols_simulation(spec)

  expect_error(summarize_ols_results(raw, metrics = "not_a_metric"), "Unknown OLS metric")

  # NA converged should not produce ghost rows
  raw_na_conv <- raw
  raw_na_conv$converged[raw_na_conv$rep_id == 1] <- NA
  sm_conv <- summarize_ols_results(raw_na_conv)
  expect_identical(sm_conv$reps, 3L)

  # Partial NA SE/p/CI should use valid denominator for MCSEs
  raw_part <- raw
  x1_idx <- which(raw_part$term == "x1")
  raw_part$std_error[x1_idx[1:2]] <- NA_real_
  raw_part$p_value[x1_idx[1:2]] <- NA_real_
  raw_part$conf_low[x1_idx[1:2]] <- NA_real_
  raw_part$conf_high[x1_idx[1:2]] <- NA_real_
  raw_part$p_value[x1_idx[3]] <- 0.01
  raw_part$p_value[x1_idx[4]] <- 0.50
  sm_part <- summarize_ols_results(raw_part, metrics = c("rejection_rate", "mcse_rejection"))
  expect_equal(sm_part$rejection_rate, 0.5)
  expect_equal(sm_part$mcse_rejection, sqrt(0.5 * 0.5 / 2))

  # All NA p/CI/SE returns NA_real_ instead of NaN
  raw_all_na <- raw
  raw_all_na$std_error <- NA_real_
  raw_all_na$p_value <- NA_real_
  raw_all_na$conf_low <- NA_real_
  raw_all_na$conf_high <- NA_real_
  sm_all <- summarize_ols_results(
    raw_all_na,
    metrics = c("coverage", "mcse_coverage", "rejection_rate", "mcse_rejection", "model_se")
  )
  expect_false(any(vapply(sm_all, function(col) any(is.nan(col)), logical(1L))))
  expect_true(is.na(sm_all$coverage))
  expect_true(is.na(sm_all$model_se))

  # Diagnostics on all-NA metrics never emit Inf/-Inf
  diag <- simulation_diagnostics(raw_all_na, sm_all, spec = spec)
  expect_false(any(diag$value %in% c("Inf", "-Inf", "NaN")))

  # SEM fit index means use converged replications only
  sem_raw <- data.frame(
    condition_id = c(1L, 1L), n = c(100L, 100L), estimator = c("ML", "ML"),
    missing_rate = c(0, 0), missing_mechanism = c("mcar", "mcar"),
    skewness = c(0, 0), kurtosis = c(0, 0), parameter_conditions = c("none", "none"),
    rep_id = c(1L, 2L), term = c("f =~ y1", "f =~ y1"),
    estimate = c(0.71, 0.20), std_error = c(0.05, 0.05),
    statistic = c(14, 4), p_value = c(0.001, 0.01),
    conf_low = c(0.61, 0.10), conf_high = c(0.81, 0.30),
    true_value = c(0.70, 0.70), alpha = c(0.05, 0.05),
    converged = c(TRUE, FALSE), improper_solution = c(FALSE, TRUE),
    cfi = c(0.99, 0.40), tli = c(0.98, 0.30), rmsea = c(0.02, 0.25), srmr = c(0.02, 0.20),
    stringsAsFactors = FALSE
  )
  sem_sm <- summarize_sem_results(sem_raw)
  expect_equal(sem_sm$mean_cfi, 0.99)
  expect_equal(sem_sm$convergence_rate, 0.5)

  # apa_metric_table auto-detects SEM summaries when metrics is omitted
  apa_sem <- apa_metric_table(sem_sm)
  expect_true("Mean CFI" %in% names(apa_sem$table))
})

test_that("spec and core helpers reject malformed inputs clearly", {
  expect_error(available_cores(reserve = -1), "reserve")
  expect_error(available_cores(reserve = NA), "reserve")
  expect_error(ols_sim_spec(n = NA), "`n`")
  expect_error(ols_sim_spec(n = 30.5), "`n`")
  expect_error(ols_sim_spec(reps = c(10, 20)), "`reps`")
  expect_error(ols_sim_spec(betas = NA), "`betas`")
  expect_error(ols_sim_spec(alpha = c(0.05, 0.1)), "`alpha`")
  expect_error(ols_sim_spec(seed = NA), "`seed`")
  expect_error(ols_sim_spec(metrics = "bogus"), "Unknown OLS metric")
  expect_error(ols_sim_spec(fitted_formula = "not a formula ~ ~ ~"), "formula")

  p <- sem_model_preset("one_factor_cfa")
  expect_error(sem_sim_spec(p$population_model, p$fitted_model, estimator = character()), "`estimator`")
  expect_error(sem_sim_spec(p$population_model, p$fitted_model, alpha = c(0.05, 0.1)), "`alpha`")
  expect_error(sem_sim_spec(p$population_model, p$fitted_model, group_proportions = c(0.5, 0.5)), "group_proportions")
  expect_error(sem_sim_spec(p$population_model, p$fitted_model, group_variable = "g", n = 1), "`n`")
  expect_error(sem_sim_spec(p$population_model, p$fitted_model, metrics = "bogus"), "Unknown SEM metric")
  expect_error(sem_parameter_conditions("f", "=~", "y1", values = list(numeric(0))), "finite numbers")
})

test_that("contiguous sharding balances all shards and rejects empty shards cleanly", {
  spec <- ols_sim_spec(n = c(20, 30, 40, 50, 60), reps = 1, betas = 0.2)
  sh <- condition_shards(spec, shards = 4, strategy = "contiguous")
  expect_identical(as.integer(table(sh$shard_id)), c(2L, 1L, 1L, 1L))
  expect_identical(sh$shard_id, c(1L, 1L, 2L, 3L, 4L))

  expect_error(
    run_simulation_shard(spec, shard_id = 6, shards = 6),
    "no assigned conditions"
  )
})

test_that("all SEM misspecification presets work including y1 vs y10 and comments", {
  model <- paste(
    "# measurement block",
    "f1 =~ y1 + y2 + y3 # comment",
    "f2 =~ y10 + y11 + y12 + y1",
    "f2 ~ f1",
    "f1 ~~ f2",
    "y1 ~~ y10",
    sep = "\n"
  )

  expect_identical(apply_sem_misspecification(model, "none"), model)

  # Must remove y1 from f2 without mangling y10
  no_cross <- apply_sem_misspecification(model, "omit_cross_loading")
  expect_true(grepl("f2 =~ y10 + y11 + y12", no_cross, fixed = TRUE))
  expect_false(grepl("y12 + y1", no_cross, fixed = TRUE))

  no_res <- apply_sem_misspecification(model, "omit_residual_covariance")
  expect_false(grepl("y1 ~~ y10", no_res, fixed = TRUE))
  expect_true(grepl("f1 ~~ f2", no_res, fixed = TRUE))

  no_fcov <- apply_sem_misspecification(model, "omit_factor_covariance")
  expect_false(grepl("f1 ~~ f2", no_fcov, fixed = TRUE))
  expect_true(grepl("y1 ~~ y10", no_fcov, fixed = TRUE))

  no_load <- apply_sem_misspecification(model, "omit_loading")
  expect_identical(strsplit(no_load, "\n")[[1L]][[1L]], "f1 =~ y1 + y2")

  wrong <- apply_sem_misspecification(model, "wrong_factor_structure")
  expect_true(grepl("f2 =~ y10 + y11 + y12 + y1 + y3", wrong, fixed = TRUE))

  expect_warning(
    apply_sem_misspecification("f =~ y1 + y2", "omit_structural_path"),
    "did not change"
  )
})

test_that("equations handle no-intercept OLS and special characters in verbatim fallback", {
  expect_identical(
    mcsimr:::ols_formula_latex("y ~ 0 + x1 + x2"),
    "y = \\beta_{1}x1 + \\beta_{2}x2 + \\varepsilon"
  )
  expect_identical(
    mcsimr:::ols_formula_latex("y ~ 1"),
    "y = \\beta_0 + \\varepsilon"
  )
  verb <- mcsimr:::sem_latex_verbatim("a\\b{c} ~ d%e")
  expect_identical(verb, "\\texttt{a\\textbackslash{}b\\{c\\} \\textasciitilde{} d\\%e}")
})

test_that("plots handle crossed designs, all-NA metrics, and preserve par()", {
  spec <- ols_sim_spec(
    n = c(30, 60), reps = 5, betas = c(0.3, 0),
    predictor_correlation = c(0, 0.5), seed = 3
  )
  sm <- summarize_ols_results(run_ols_simulation(spec))

  p1 <- tempfile(fileext = ".png")
  p2 <- tempfile(fileext = ".png")
  p3 <- tempfile(fileext = ".png")
  on.exit(unlink(c(p1, p2, p3)), add = TRUE)

  expect_no_error(plot_metric(sm, metric = "power", path = p1))
  expect_true(file.exists(p1))

  # > 12 series triggers averaging fallback cleanly
  many <- do.call(rbind, lapply(1:15, function(i) {
    d <- sm[sm$term == "x1", ]
    d$term <- paste0("x", i)
    d
  }))
  expect_no_error(plot_metric(many, metric = "bias", path = p2))
  expect_true(file.exists(p2))

  # Heatmap on an active graphics device restores par("mar")
  grDevices::png(p3)
  on.exit(if (grDevices::dev.cur() > 1L) grDevices::dev.off(), add = TRUE)
  mar_before <- graphics::par("mar")
  plot_metric_heatmap(sm, metric = "bias")
  expect_equal(graphics::par("mar"), mar_before)
  grDevices::dev.off()
})

test_that("validation, readiness, diagnostics, and deterministic checksums cover all branches", {
  spec1 <- ols_sim_spec(n = 30, reps = 2, betas = 0.2, seed = 5)
  spec2 <- spec1
  spec2$created_at <- "2099-01-01 00:00:00"
  expect_identical(
    reproducibility_manifest(spec1)$spec_checksum,
    reproducibility_manifest(spec2)$spec_checksum
  )

  # Whitespace rationale is flagged for review
  blank_spec <- ols_sim_spec(n = 30, reps = 2, betas = 0.2, design_rationale = "   ")
  chk <- publication_checklist(blank_spec)
  expect_identical(chk$status[chk$item == "Justify all manipulated conditions and factor levels."], "review")

  # All readiness_decision branches
  expect_identical(readiness_decision(NULL)$decision, "run_review")
  ok_r <- data.frame(level = "ok", stringsAsFactors = FALSE)
  expect_identical(readiness_decision(ok_r)$decision, "ready_for_publication_review")
  rev_r <- data.frame(level = "info", stringsAsFactors = FALSE)
  expect_identical(readiness_decision(rev_r)$decision, "pilot_or_document")

  # MAR driver also in missing_targets triggers warning
  p <- sem_model_preset("one_factor_cfa")
  bad_mar <- sem_sim_spec(
    p$population_model, p$fitted_model,
    n = 100, reps = 5,
    missing_rate = 0.1, missing_mechanism = "mar",
    missing_targets = c("y1", "y2"), missing_driver = "y1",
    missing = "fiml"
  )
  val <- validate_simulation_design(bad_mar)
  expect_true(any(val$level == "warning" & val$check == "MAR driver"))
  expect_true(any(grepl("MNAR", sem_design_warnings(bad_mar)$message, fixed = TRUE)))

  # No duplicate missing-data warning in validate_simulation_design
  lw <- sem_sim_spec(p$population_model, p$fitted_model, n = 100, reps = 5, missing_rate = 0.1, missing = "listwise")
  val_lw <- validate_simulation_design(lw)
  expect_equal(sum(val_lw$check == "missing data"), 1L)

  # Missingness calibration recommendation is specific
  expect_match(
    mcsimr:::recommendation_for_check("missingness calibration"),
    "missingness_diagnostics"
  )
})
