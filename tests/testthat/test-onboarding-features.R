test_that("plan_replications matches Morris, White, and Crowther (2019) formulas", {
  # Coverage p = 0.95, MCSE = 0.005 -> ceiling(0.95 * 0.05 / 0.005^2) = 1900
  cov_plan <- plan_replications(target_mcse = 0.005, metric = "coverage")
  expect_s3_class(cov_plan, "mcsimr_replication_plan")
  expect_identical(cov_plan$required_converged, 1900L)
  expect_identical(cov_plan$recommended_reps, 1900L)
  expect_match(cov_plan$justification, "Morris, White, & Crowther")
  expect_output(print(cov_plan), "mcsimr replication plan")

  # Worst-case power p = 0.50, MCSE = 0.01, convergence = 0.80 -> 2500 / 0.8 = 3125
  pow_plan <- plan_replications(target_mcse = 0.01, metric = "power", convergence_rate = 0.80)
  expect_identical(pow_plan$required_converged, 2500L)
  expect_identical(pow_plan$recommended_reps, 3125L)
  expect_match(pow_plan$justification, "80% convergence")

  # Analytic bias plan: EmpSE = 0.12, MCSE = 0.005 -> ceiling((0.12 / 0.005)^2) = 576
  bias_plan <- plan_replications(target_mcse = 0.005, metric = "bias", empirical_se = 0.12)
  expect_identical(bias_plan$required_converged, 576L)
  expect_identical(bias_plan$recommended_reps, 576L)
  expect_output(print(bias_plan), "Max empirical SE")

  # Pilot-based bias planning uses observed empirical SE and convergence
  spec <- ols_sim_spec(n = c(40, 80), reps = 10, betas = c(0.3, 0), alpha = 0.10, seed = 42)
  pilot <- run_simulation_study(spec)
  pilot_bias <- plan_replications(target_mcse = 0.02, metric = "bias", pilot = pilot)
  expect_equal(nrow(pilot_bias$details), nrow(pilot$summary))
  expect_true(pilot_bias$recommended_reps >= 1L)

  # Pilot-based coverage planning inherits pilot alpha when expected is NULL
  pilot_cov <- plan_replications(target_mcse = 0.01, metric = "coverage", pilot = pilot)
  expect_equal(pilot_cov$expected, 0.90)
  expect_identical(pilot_cov$required_converged, 900L)

  # Input validation
  expect_error(plan_replications(target_mcse = 0), "target_mcse")
  expect_error(plan_replications(metric = "bias"), "empirical_se")
  expect_error(plan_replications(convergence_rate = 0), "convergence_rate")
  expect_error(plan_replications(pilot = list()), "pilot")
})

test_that("ols_model_presets returns valid runnable specifications", {
  presets <- ols_model_presets()
  expect_true(all(c("name", "title", "description") %in% names(presets)))
  expect_true(nrow(presets) >= 4L)
})

test_that("mcsimr_optional_packages and install_mcsimr_extras validate groups and allowlists", {
  all_pkgs <- mcsimr_optional_packages("all")
  expect_s3_class(all_pkgs, "data.frame")
  expect_true(all(c("package", "group", "installed", "version", "purpose") %in% names(all_pkgs)))
  expect_true(all(c("rpart", "partykit", "evtree", "fastcluster", "shiny", "bslib") %in% all_pkgs$package))

  clf_pkgs <- mcsimr_optional_packages("classification")
  expect_true(all(clf_pkgs$group == "classification"))
  expect_true(all(c("rpart", "partykit", "evtree", "fastcluster", "mclust") %in% clf_pkgs$package))

  # Reject any package outside the vetted CRAN allowlist
  expect_error(install_mcsimr_extras(packages = "nonexistent_unsafe_pkg"), "vetted optional")

  # No-op when requested package is already installed (no network call)
  if (requireNamespace("knitr", quietly = TRUE)) {
    out <- expect_no_error(install_mcsimr_extras(packages = "knitr", quiet = TRUE))
    expect_s3_class(out, "data.frame")
  }
})

test_that("ols_model_presets run cleanly", {
  presets <- ols_model_presets()

  for (nm in presets$name) {
    preset <- ols_model_preset(nm)
    expect_s3_class(preset, "mcsimr_ols_preset")
    expect_s3_class(preset$spec, "mcsimr_ols_spec")
    spec <- preset$spec
    spec$reps <- 2L
    raw <- run_ols_simulation(spec)
    expect_true(all(raw$converged), info = nm)
    sm <- summarize_ols_results(raw)
    expect_true(nrow(sm) >= 1L, info = nm)
  }
})

test_that("simulation_code produces runnable R scripts for OLS and SEM including misspecification", {
  ols_spec <- ols_sim_spec(
    n = c(30, 50), reps = 2, betas = c(0.25, 0), intercept = 1.5,
    metrics = c("bias", "rmse", "empirical_se", "mcse_bias"),
    seed = 77
  )
  ols_code <- simulation_code(ols_spec, workers = 1L, include_exports = FALSE)
  expect_no_error(exprs <- parse(text = ols_code))
  env <- new.env(parent = globalenv())
  utils::capture.output(eval(exprs, envir = env))
  expect_s3_class(env$study, "mcsimr_study")
  expect_equal(env$spec$intercept, 1.5)
  expect_true("empirical_se" %in% names(env$study$summary))

  # SEM with misspecification must not double-apply misspecification when rerun
  preset <- sem_model_preset("latent_mediation")
  sem_spec <- sem_sim_spec(
    population_model = preset$population_model,
    fitted_model = preset$fitted_model,
    n = 120, reps = 2,
    parameter_conditions = preset$parameter_conditions[1, , drop = FALSE],
    misspecification = "omit_structural_path",
    std_lv = preset$std_lv,
    seed = 77
  )
  sem_code <- simulation_code(sem_spec, workers = 1L, output_dir = NULL, include_exports = TRUE)
  expect_no_error(sem_exprs <- parse(text = sem_code))
  expect_match(sem_code, "omit_structural_path")
  # Evaluating only the spec construction part recreates the exact fitted_model
  spec_only <- sem_exprs[1:2]
  env_sem <- new.env(parent = globalenv())
  expect_no_warning(eval(spec_only, envir = env_sem))
  expect_identical(env_sem$spec$fitted_model, sem_spec$fitted_model)
})

test_that("summary() and plot() S3 methods work on mcsimr_study objects", {
  spec <- ols_sim_spec(n = c(40, 80), reps = 5, betas = c(0.3, 0), seed = 15)
  study <- run_simulation_study(spec)

  expect_identical(summary(study), study$summary)
  custom <- summary(study, metrics = c("bias", "empirical_se", "mcse_bias"))
  expect_true(all(c("bias", "empirical_se", "mcse_bias") %in% names(custom)))

  p1 <- tempfile(fileext = ".png")
  p2 <- tempfile(fileext = ".png")
  p3 <- tempfile(fileext = ".png")
  on.exit(unlink(c(p1, p2, p3)), add = TRUE)

  expect_no_error(plot(study, path = p1))
  expect_no_error(plot(study, metric = "rmse", type = "heatmap", path = p2))
  expect_no_error(plot(study, type = "diagnostics", path = p3))
  expect_true(all(file.exists(c(p1, p2, p3))))
})
