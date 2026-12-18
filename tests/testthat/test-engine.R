test_that("replication seeds are stable and never overflow", {
  expect_equal(
    replication_seed(20260608L, 3L, 7L),
    (20260608L + 3L * 1000003L + 7L * 9176L) %% .Machine$integer.max
  )

  big <- replication_seed(20260608, 250000, 1e6)
  expect_type(big, "integer")
  expect_false(is.na(big))
  expect_false(identical(big, replication_seed(20260608, 250001, 1e6)))
  expect_error(replication_seed(NA, 1, 1), "finite")
})

test_that("simulations leave the caller's RNG state untouched", {
  spec <- ols_sim_spec(n = 30, reps = 2, betas = 0.2)

  set.seed(101)
  expected <- runif(3)

  set.seed(101)
  kind_before <- RNGkind()
  run_ols_simulation(spec)
  expect_identical(RNGkind(), kind_before)
  expect_identical(runif(3), expected)
})

test_that("results do not depend on which conditions are run together", {
  spec <- ols_sim_spec(n = c(30, 40, 50), reps = 3, betas = 0.2)
  all_conditions <- run_ols_simulation(spec)
  only_second <- run_ols_simulation(spec, condition_ids = 2)

  expected <- all_conditions[all_conditions$condition_id == 2, ]
  rownames(expected) <- NULL
  cmp_cols <- setdiff(names(expected), "runtime_sec")
  expect_equal(only_second[, cmp_cols, drop = FALSE], expected[, cmp_cols, drop = FALSE])
})

test_that("invalid worker counts are rejected", {
  spec <- ols_sim_spec(n = 30, reps = 2, betas = 0.2)
  expect_error(run_ols_simulation(spec, workers = 0), "workers")
  expect_error(run_ols_simulation(spec, workers = NA), "workers")
})

test_that("standard errors and Monte Carlo errors can be requested", {
  spec <- ols_sim_spec(n = 200, reps = 200, betas = c(0.3, 0))
  raw <- run_ols_simulation(spec)
  extra <- c("empirical_se", "model_se", "mcse_bias", "mcse_coverage")
  expect_true(all(extra %in% metric_catalog("ols")$metric))
  expect_true(all(extra %in% metric_catalog("sem")$metric))

  summary <- summarize_ols_results(raw, metrics = c("bias", "coverage", extra))
  expect_true(all(extra %in% names(summary)))

  x1 <- raw[raw$term == "x1", ]
  row <- summary[summary$term == "x1", ]
  expect_equal(row$empirical_se, stats::sd(x1$estimate))
  expect_equal(row$model_se, sqrt(mean(x1$std_error^2)))
  expect_equal(row$mcse_bias, stats::sd(x1$estimate) / sqrt(200))
  expect_equal(row$mcse_coverage, sqrt(row$coverage * (1 - row$coverage) / 200))
  # A correctly specified OLS model has model SEs close to empirical SEs.
  expect_equal(row$model_se, row$empirical_se, tolerance = 0.15)
  expect_false(any(extra %in% names(summarize_ols_results(raw))))
})

test_that("specifications and studies print compact summaries", {
  spec <- ols_sim_spec(n = c(30, 40), reps = 2, betas = c(0.2, 0))
  expect_output(print(spec), "OLS simulation specification")
  expect_output(print(spec), "Conditions: +2")
  utils::capture.output(expect_invisible(print(spec)))

  study <- run_simulation_study(spec)
  expect_output(print(study), "mcsimr simulation study")

  preset <- sem_model_preset("one_factor_cfa")
  sem_spec <- sem_sim_spec(preset$population_model, preset$fitted_model, n = 100, reps = 2)
  expect_output(print(sem_spec), "SEM simulation specification")
})

test_that("every SEM preset is simulatable and matches its identification scale", {
  for (name in sem_model_presets()$name) {
    preset <- sem_model_preset(name)
    expect_type(preset$std_lv, "logical")
    spec <- sem_sim_spec(
      preset$population_model,
      preset$fitted_model,
      n = 200,
      reps = 2,
      std_lv = preset$std_lv,
      parameter_conditions = preset$parameter_conditions
    )
    expect_identical(nrow(sem_scale_mismatches(spec)), 0L, info = name)

    readiness <- simulation_readiness(spec)
    expect_identical(readiness$level[readiness$check == "identification scale"], "ok", info = name)
  }
})

test_that("identification-scale mismatches are flagged before a run", {
  population <- paste(
    "f =~ 0.70*y1 + 0.80*y2 + 0.90*y3 + 0.50*y4",
    "f ~~ 0.50*f",
    "y1 ~~ 0.51*y1", "y2 ~~ 0.36*y2", "y3 ~~ 0.19*y3", "y4 ~~ 0.75*y4",
    sep = "\n"
  )
  spec <- sem_sim_spec(population, "f =~ y1 + y2 + y3 + y4", n = 200, reps = 2, std_lv = TRUE)

  mismatches <- sem_scale_mismatches(spec)
  expect_identical(mismatches$label, "f ~~ f")

  readiness <- simulation_readiness(spec)
  expect_identical(readiness$level[readiness$check == "identification scale"], "warning")
  expect_true(any(grepl("f ~~ f", sem_design_warnings(spec)$message, fixed = TRUE)))
  expect_true("identification scale" %in% validate_simulation_design(spec)$check)

  # Varying a parameter that the fitted model fixes is flagged as well.
  preset <- sem_model_preset("one_factor_cfa")
  varied <- sem_sim_spec(
    preset$population_model,
    preset$fitted_model,
    n = 200,
    reps = 2,
    parameter_conditions = sem_parameter_conditions("f", "~~", "f", list(c(0.8, 1)))
  )
  expect_identical(sem_scale_mismatches(varied)$population_value, "0.8")
})

test_that("parameters fixed by the fitted model are never scored", {
  skip_if_lavaan_runtime_unavailable()
  preset <- sem_model_preset("one_factor_cfa")

  standardized <- sem_sim_spec(preset$population_model, preset$fitted_model, n = 300, reps = 3)
  summary <- summarize_sem_results(run_sem_simulation(standardized))
  expect_false("f ~~ f" %in% summary$term)
  expect_true(all(c("f =~ y1", "y1 ~~ y1") %in% summary$term))

  marker <- sem_sim_spec(
    preset$population_model, preset$fitted_model, n = 300, reps = 3, std_lv = FALSE
  )
  summary <- summarize_sem_results(run_sem_simulation(marker))
  expect_false("f =~ y1" %in% summary$term)

  truth <- sem_truth_map(preset$population_model, preset$fitted_model, std_lv = TRUE)
  expect_false(truth$free[truth$key == "f|~~|f"])
  expect_match(truth$truth_note[truth$key == "f|~~|f"], "fixed in the fitted model")
  expect_true(all(truth$free[truth$op == "=~"]))
})

test_that("SEM presets recover their population values in large samples", {
  skip_on_cran()
  skip_if_lavaan_runtime_unavailable()

  for (name in c("latent_mediation", "latent_growth", "bollen_political_democracy")) {
    preset <- sem_model_preset(name)
    spec <- sem_sim_spec(
      preset$population_model, preset$fitted_model, n = 4000, reps = 4, std_lv = preset$std_lv
    )
    raw <- run_sem_simulation(spec)
    expect_true(all(is.na(raw$error)), info = name)

    summary <- summarize_sem_results(raw)
    relative <- abs(summary$bias) / pmax(abs(summary$true_value), 0.25)
    expect_lt(max(relative), 0.15)
    expect_gt(summary$mean_cfi[[1L]], 0.99)
  }
})

test_that("measurement equations put the indicator on the left", {
  eq <- sem_model_latex("f =~ 0.7*y1 + y2\nf ~~ 1*f\ny1 ~~ 0.51*y1\ny1 ~~ y2")
  expect_identical(eq[[1L]], "y1 = 0.7 f + \\varepsilon_{y1}")
  expect_identical(eq[[2L]], "y2 = \\lambda_{y2,f} f + \\varepsilon_{y2}")
  expect_true("\\mathrm{Var}(f) = 1" %in% eq)
  expect_true("\\mathrm{Var}(\\varepsilon_{y1}) = 0.51" %in% eq)
  expect_true("\\mathrm{Cov}(\\varepsilon_{y1}, \\varepsilon_{y2}) = \\theta_{y1,y2}" %in% eq)
})

test_that("equations collect loadings, regressions and intercepts by outcome", {
  eq <- sem_model_latex("f =~ y1 + y2\ng =~ y2 + y3\ng ~ b*f + -0.3*x + 0*z\ng ~ 0.5*1")
  expect_true("y2 = \\lambda_{y2,f} f + \\lambda_{y2,g} g + \\varepsilon_{y2}" %in% eq)
  expect_true("g = 0.5 + b f - 0.3 x + \\zeta_{g}" %in% eq)
})

test_that("equations follow the identification scale of the specification", {
  model <- "f =~ y1 + y2 + y3"
  expect_identical(
    sem_model_latex(model, std_lv = FALSE)[[1L]],
    "y1 = f + \\varepsilon_{y1}"
  )
  expect_true("\\mathrm{Var}(f) = 1" %in% sem_model_latex(model, std_lv = TRUE))
  expect_false(any(grepl("Var", sem_model_latex(model))))

  growth <- sem_model_preset("latent_growth")
  spec <- sem_sim_spec(growth$population_model, growth$fitted_model,
                       n = 100, reps = 2, std_lv = growth$std_lv)
  expect_true("y3 = i + 2 s + \\varepsilon_{y3}" %in% spec_equations(spec))
})

test_that("equations escape names and survive unparseable syntax", {
  expect_identical(
    sem_model_latex("out_1 ~ pred_1")[[1L]],
    "out\\_1 = \\beta_{out\\_1,pred\\_1} pred\\_1 + \\varepsilon_{out\\_1}"
  )
  expect_identical(sem_model_latex(""), character())
  bad <- sem_model_latex("f =~ =~ y1")
  expect_length(bad, 1L)
  expect_match(bad, "^\\\\texttt\\{")
})

test_that("run_condition accepts both study types", {
  ols <- ols_sim_spec(n = 40, reps = 3, betas = c(0.2, 0), seed = 2)
  out <- run_condition(ols, simulation_condition_grid(ols)[1, ])
  expect_identical(sort(unique(out$rep_id)), 1:3)

  skip_if_not_installed("lavaan")
  preset <- sem_model_preset("one_factor_cfa")
  sem <- sem_sim_spec(preset$population_model, preset$fitted_model,
                      n = 150, reps = 2, std_lv = preset$std_lv, seed = 2)
  out <- run_condition(sem, simulation_condition_grid(sem)[1, ])
  expect_identical(sort(unique(out$rep_id)), 1:2)
})
