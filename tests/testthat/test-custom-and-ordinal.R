test_that("custom_sim_spec validates inputs and crosses condition lists", {
  spec <- custom_sim_spec(
    conditions = list(n = c(30, 60), shift = c(0, 0.5)),
    generate = function(condition) stats::rnorm(condition$n, mean = condition$shift),
    analyze = function(data, condition) c(mean = mean(data)),
    truth = function(condition) c(mean = condition$shift),
    reps = 5,
    seed = 101
  )
  expect_s3_class(spec, "mcsimr_custom_spec")
  expect_s3_class(spec, "mcsimr_spec")
  grid <- simulation_condition_grid(spec)
  expect_identical(nrow(grid), 4L)
  expect_true(all(c("condition_id", "n", "shift") %in% names(grid)))
  expect_output(print(spec), "mcsimr custom simulation specification")

  # Explicit data.frame conditions
  df_cond <- data.frame(n_clusters = c(20, 40), cluster_size = c(10, 15))
  spec_df <- custom_sim_spec(
    conditions = df_cond,
    generate = function(condition) stats::rnorm(condition$n_clusters),
    analyze = function(data, condition) c(m = mean(data)),
    reps = 4
  )
  expect_identical(nrow(simulation_condition_grid(spec_df)), 2L)

  # Validation errors
  expect_error(
    custom_sim_spec(
      conditions = list(condition_id = 1:2),
      generate = function(condition) 1,
      analyze = function(data, condition) c(a = 1)
    ),
    "reserved"
  )
  expect_error(
    custom_sim_spec(
      conditions = data.frame(),
      generate = function(condition) 1,
      analyze = function(data, condition) c(a = 1)
    ),
    "at least one row"
  )
  expect_error(
    custom_sim_spec(
      conditions = list(n = 10),
      generate = "not a function",
      analyze = function(data, condition) c(a = 1)
    ),
    "function"
  )
  expect_error(
    custom_sim_spec(
      conditions = list(n = 10),
      generate = function(condition) 1,
      analyze = "not a function"
    ),
    "function"
  )
  expect_error(
    custom_sim_spec(
      conditions = list(n = 10),
      generate = function(condition) 1,
      analyze = function(data, condition) c(a = 1),
      truth = c(1, 2)
    ),
    "named"
  )
})

test_that("custom engine handles vector and data.frame returns, alpha-scaled Wald CIs, truth modes, and errors", {
  # Automatic Wald CI width scales with alpha
  mk_spec <- function(alpha) {
    custom_sim_spec(
      conditions = list(n = 50),
      generate = function(condition) stats::rnorm(condition$n, mean = 0.5, sd = 1),
      analyze = function(data, condition) {
        data.frame(
          term = "mu",
          estimate = mean(data),
          std_error = stats::sd(data) / sqrt(length(data)),
          stringsAsFactors = FALSE
        )
      },
      truth = c(mu = 0.5),
      reps = 10,
      alpha = alpha,
      seed = 42
    )
  }
  r95 <- run_custom_simulation(mk_spec(0.05))
  r99 <- run_custom_simulation(mk_spec(0.01))
  w95 <- r95$conf_high - r95$conf_low
  w99 <- r99$conf_high - r99$conf_low
  expect_equal(w99 / w95, rep(stats::qnorm(0.995) / stats::qnorm(0.975), nrow(r95)), tolerance = 1e-10)
  expect_true(all(is.finite(r95$p_value)))

  # truth = NULL still computes mean_estimate, empirical_se, convergence_rate
  no_truth_spec <- custom_sim_spec(
    conditions = list(n = c(20, 40)),
    generate = function(condition) stats::rnorm(condition$n),
    analyze = function(data, condition) c(mu = mean(data)),
    truth = NULL,
    reps = 8,
    seed = 77
  )
  st_nt <- run_simulation_study(no_truth_spec)
  sm_nt <- summary(st_nt, metrics = c("mean_estimate", "empirical_se", "bias", "coverage", "convergence_rate"))
  expect_true(all(is.finite(sm_nt$mean_estimate)))
  expect_true(all(is.finite(sm_nt$empirical_se)))
  expect_true(all(is.na(sm_nt$bias)))
  expect_true(all(is.na(sm_nt$coverage)))
  expect_true(all(sm_nt$convergence_rate == 1))

  # Per-replication true_value column returned by analyze()
  inline_truth_spec <- custom_sim_spec(
    conditions = list(shift = c(0, 2)),
    generate = function(condition) stats::rnorm(30, mean = condition$shift),
    analyze = function(data, condition) {
      data.frame(
        term = "mu",
        estimate = mean(data),
        true_value = condition$shift,
        stringsAsFactors = FALSE
      )
    },
    truth = NULL,
    reps = 6,
    seed = 88
  )
  st_it <- run_simulation_study(inline_truth_spec)
  expect_true(all(is.finite(st_it$summary$bias)))
  expect_equal(sort(unique(st_it$summary$true_value)), c(0, 2))

  # Errors in generate/analyze are captured gracefully without aborting the study
  err_spec <- custom_sim_spec(
    conditions = list(fail_flag = c(0, 1)),
    generate = function(condition) stats::rnorm(20),
    analyze = function(data, condition) {
      if (condition$fail_flag == 1 && mean(data) > 0) {
        stop("simulated failure")
      }
      c(mu = mean(data))
    },
    truth = c(mu = 0),
    reps = 10,
    seed = 123
  )
  raw_err <- run_custom_simulation(err_spec)
  expect_true(any(!raw_err$converged))
  expect_true(any(nzchar(raw_err$error)))
  sm_err <- summarize_custom_results(raw_err)
  expect_true(all(sm_err$convergence_rate[sm_err$fail_flag == 0] == 1))
  expect_true(all(sm_err$convergence_rate[sm_err$fail_flag == 1] < 1))
})

test_that("custom engine supports deterministic seeding, checkpoints, sharding, export, codegen, and plotting without n", {
  out_dir <- tempfile("mcsimr-custom-infra-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  spec <- custom_sim_spec(
    conditions = list(n_clusters = c(20, 40), tau = c(0.2, 0.5)),
    generate = function(condition) {
      stats::rnorm(condition$n_clusters, mean = condition$tau, sd = 0.5)
    },
    analyze = function(data, condition) {
      data.frame(
        term = "theta",
        estimate = mean(data),
        std_error = stats::sd(data) / sqrt(length(data)),
        stringsAsFactors = FALSE
      )
    },
    truth = function(condition) c(theta = condition$tau),
    reps = 8,
    seed = 20260608,
    model_label = "cluster-level mean model"
  )

  # Deterministic subset match & RNG invariance
  set.seed(999)
  before_seed <- .Random.seed
  study_seq <- run_simulation_study(spec)
  expect_identical(.Random.seed, before_seed)

  sub_raw <- run_custom_simulation(spec, condition_ids = 3L)
  orig_sub <- study_seq$raw_results[study_seq$raw_results$condition_id == 3L, ]
  expect_equal(sub_raw$estimate, orig_sub$estimate)

  # Checkpointing + resume matches direct run
  ckpt_dir <- file.path(out_dir, "ckpt")
  raw_ckpt <- run_custom_simulation(spec, checkpoint_dir = ckpt_dir, resume = TRUE)
  raw_resumed <- run_custom_simulation(spec, checkpoint_dir = ckpt_dir, resume = TRUE)
  expect_equal(raw_ckpt$estimate, study_seq$raw_results$estimate)
  expect_equal(raw_resumed$estimate, study_seq$raw_results$estimate)
  manifest <- read_run_manifest(ckpt_dir)
  expect_true(all(manifest$resumed_from_checkpoint))

  # Sharding matches direct run
  shard_dir <- file.path(out_dir, "shards")
  run_simulation_shard(spec, shard_id = 1L, shards = 2L, checkpoint_dir = shard_dir)
  run_simulation_shard(spec, shard_id = 2L, shards = 2L, checkpoint_dir = shard_dir)
  collected <- collect_checkpoint_results(shard_dir)
  expect_equal(collected$estimate, study_seq$raw_results$estimate)

  # Validation, readiness, methods text, APA table, plan_replications, plots (no `n` column!)
  expect_s3_class(validate_simulation_design(spec), "data.frame")
  expect_s3_class(simulation_readiness(spec), "data.frame")
  expect_match(simulation_methods_text(spec), "cluster-level mean model")
  apa <- apa_metric_table(study_seq$summary, metrics = c("bias", "rmse", "coverage"))
  expect_true("n_clusters" %in% names(apa$table))
  expect_s3_class(plan_replications(target_mcse = 0.02, metric = "bias", pilot = study_seq), "mcsimr_replication_plan")

  png_line <- file.path(out_dir, "line.png")
  png_heat <- file.path(out_dir, "heat.png")
  plot_metric(study_seq$summary, metric = "bias", path = png_line)
  plot_metric_heatmap(study_seq$summary, metric = "rmse", path = png_heat)
  expect_true(file.exists(png_line) && file.size(png_line) > 0)
  expect_true(file.exists(png_heat) && file.size(png_heat) > 0)

  # Standalone R code parses and reproduces exact estimates
  code <- simulation_code(spec, workers = 1)
  expect_no_error(parsed <- parse(text = code))
  env <- new.env(parent = asNamespace("mcsimr"))
  eval(parsed, envir = env)
  expect_equal(env$study$raw_results$estimate, study_seq$raw_results$estimate)

  # Quarto project export writes spec.rds, spec.yml, run.R, index.qmd
  q_dir <- file.path(out_dir, "quarto")
  export_quarto_project(spec, path = q_dir, overwrite = TRUE)
  expect_true(all(file.exists(file.path(q_dir, c("spec.rds", "spec.yml", "run.R", "index.qmd")))))
  restored <- readRDS(file.path(q_dir, "spec.rds"))
  expect_s3_class(restored, "mcsimr_custom_spec")
  expect_no_error(parse(file.path(q_dir, "run.R")))
})

test_that("all seven built-in custom presets run cleanly and satisfy statistical properties", {
  cat_tbl <- custom_model_presets()
  expect_setequal(
    cat_tbl$name,
    c(
      "reliability_alpha_omega", "multilevel_rights_sterba",
      "location_scale", "ordinal_logistic",
      "irt_models", "functional_forms_links", "irt_vs_sem", "mixture_vs_ml"
    )
  )
  expect_error(custom_model_preset("does_not_exist"), "should be one of")

  # 1. Reliability: alpha underestimates under congeneric loadings; omega tracks truth
  rel_spec <- custom_model_preset("reliability_alpha_omega")$spec
  rel_spec$conditions <- rel_spec$conditions[rel_spec$conditions$n == 300, , drop = FALSE]
  rel_spec$conditions$condition_id <- seq_len(nrow(rel_spec$conditions))
  rel_spec$reps <- 20L
  rel_study <- run_simulation_study(rel_spec)
  cong <- rel_study$summary[rel_study$summary$loading_pattern == "congeneric", ]
  alpha_bias <- cong$bias[cong$term == "alpha"]
  omega_bias <- cong$bias[cong$term == "omega"]
  expect_lt(alpha_bias, -0.02)
  expect_lt(abs(omega_bias), abs(alpha_bias))

  # 2. Multilevel Rights & Sterba (2019) R-squared: exact additive decomposition identities
  mlm_spec <- custom_model_preset("multilevel_rights_sterba")$spec
  mlm_spec$conditions <- mlm_spec$conditions[1L, , drop = FALSE]
  mlm_spec$reps <- 8L
  mlm_study <- run_simulation_study(mlm_spec)
  sm_m <- mlm_study$summary
  tv <- stats::setNames(sm_m$true_value, sm_m$term)
  est <- stats::setNames(sm_m$mean_estimate, sm_m$term)
  expect_equal(unname(tv["r2_f1"] + tv["r2_f2"]), unname(tv["r2_f"]), tolerance = 1e-10)
  expect_equal(unname(tv["r2_f"] + tv["r2_v"] + tv["r2_m"]), unname(tv["r2_fvm"]), tolerance = 1e-10)
  expect_equal(unname(est["r2_f1"] + est["r2_f2"]), unname(est["r2_f"]), tolerance = 1e-8)
  expect_equal(unname(est["r2_f"] + est["r2_v"] + est["r2_m"]), unname(est["r2_fvm"]), tolerance = 1e-8)
  expect_true(all(est >= 0 & est <= 1))

  # 3. Location-scale regression
  ls_spec <- custom_model_preset("location_scale")$spec
  ls_spec$conditions <- ls_spec$conditions[ls_spec$conditions$n == 400 & ls_spec$conditions$gamma_1 == 0.4, , drop = FALSE]
  ls_spec$conditions$condition_id <- 1L
  ls_spec$reps <- 10L
  ls_study <- run_simulation_study(ls_spec)
  expect_setequal(ls_study$summary$term, c("beta_0", "beta_1", "gamma_0", "gamma_1"))
  expect_true(all(ls_study$summary$convergence_rate == 1))
  expect_true(all(is.finite(ls_study$summary$coverage)))

  # 4. Ordinal logistic regression
  ol_spec <- custom_model_preset("ordinal_logistic")$spec
  ol_spec$conditions <- ol_spec$conditions[1L, , drop = FALSE]
  ol_spec$reps <- 10L
  ol_study <- run_simulation_study(ol_spec)
  expect_setequal(ol_study$summary$term, c("beta_1", "beta_2"))
  expect_true(all(ol_study$summary$convergence_rate == 1))
  expect_true(all(is.finite(ol_study$summary$power)))
  expect_true(all(is.finite(ol_study$summary$coverage)))
})

test_that("ordinal SEM discretization, WLSMV estimation, warnings, and code generation work cleanly", {
  expect_true("ordinal_cfa" %in% sem_model_presets()$name)
  preset <- sem_model_preset("ordinal_cfa")
  spec <- sem_sim_spec(
    population_model = preset$population_model,
    fitted_model = preset$fitted_model,
    n = 200,
    reps = 6,
    estimator = "WLSMV",
    ordered = TRUE,
    ordered_categories = 5,
    std_lv = TRUE,
    seed = 20260608
  )
  expect_output(print(spec), "Ordered indicators")
  expect_match(simulation_methods_text(spec), "analyzed as ordinal")
  expect_no_error(parse(text = simulation_code(spec)))

  study <- run_simulation_study(spec)
  expect_true(all(study$summary$convergence_rate == 1))
  loadings <- study$summary[grepl("^f =~ y", study$summary$term), ]
  expect_equal(nrow(loadings), 4L)
  expect_true(all(is.finite(loadings$bias)))
  expect_true(all(abs(loadings$bias) < 0.25))

  # Partial ordered subset with explicit thresholds + MCAR missingness
  sub_spec <- sem_sim_spec(
    population_model = preset$population_model,
    fitted_model = preset$fitted_model,
    n = 200,
    reps = 4,
    estimator = "WLSMV",
    ordered = c("y1", "y2"),
    ordered_thresholds = c(-1.0, 0.0, 1.0),
    missing = "pairwise",
    missing_rate = 0.05,
    missing_mechanism = "mcar",
    std_lv = TRUE,
    seed = 314
  )
  sub_raw <- run_sem_simulation(sub_spec)
  expect_true(mean(sub_raw$converged) > 0.5)

  # Pairing ordered indicators with continuous ML produces an informative warning
  ml_ord <- sem_sim_spec(
    population_model = preset$population_model,
    fitted_model = preset$fitted_model,
    n = 200,
    reps = 4,
    estimator = "ML",
    ordered = TRUE,
    ordered_categories = 5,
    std_lv = TRUE
  )
  warns <- sem_design_warnings(ml_ord)
  expect_true(any(grepl("continuous ML/GLS", warns$message, ignore.case = TRUE)))
  val <- validate_simulation_design(ml_ord)
  expect_true(any(val$check == "ordered estimator" & val$level == "warning"))

  # Validation catches invalid ordinal settings
  expect_error(
    sem_sim_spec(preset$population_model, preset$fitted_model, ordered = TRUE, ordered_categories = 1),
    "whole numbers >= 2"
  )
  expect_error(
    sem_sim_spec(preset$population_model, preset$fitted_model, ordered = TRUE, ordered_thresholds = c(1, 0)),
    "strictly increasing"
  )
  expect_error(
    sem_sim_spec(preset$population_model, preset$fitted_model, ordered = "not_a_var"),
    "not observed"
  )
})

test_that("custom simulations are reproducible across worker counts and support retry_failed_conditions", {
  skip_on_cran()
  spec <- custom_sim_spec(
    conditions = list(n = c(30, 50)),
    generate = function(condition) stats::rnorm(condition$n, mean = 0.25),
    analyze = function(data, condition) {
      data.frame(
        term = "mu",
        estimate = mean(data),
        std_error = stats::sd(data) / sqrt(length(data)),
        stringsAsFactors = FALSE
      )
    },
    truth = c(mu = 0.25),
    reps = 6,
    seed = 2026
  )

  seq_res <- run_custom_simulation(spec, workers = 1L)
  par_res <- run_custom_simulation(spec, workers = 2L)
  expect_equal(par_res$estimate, seq_res$estimate)
  expect_equal(par_res$std_error, seq_res$std_error)

  # retry_failed_conditions reruns a condition marked failed in the manifest
  ckpt_dir <- tempfile("mcsimr-custom-retry-")
  on.exit(unlink(ckpt_dir, recursive = TRUE), add = TRUE)
  run_custom_simulation(spec, checkpoint_dir = ckpt_dir)
  mf_path <- run_manifest_path(ckpt_dir)
  mf <- utils::read.csv(mf_path, stringsAsFactors = FALSE)
  mf$status[mf$condition_id == 2L] <- "failed"
  utils::write.csv(mf, mf_path, row.names = FALSE)
  unlink(file.path(ckpt_dir, "condition-0002.rds"))

  retried <- retry_failed_conditions(spec, checkpoint_dir = ckpt_dir, workers = 1L)
  expect_equal(retried$estimate, seq_res$estimate[seq_res$condition_id == 2L])
  collected <- collect_checkpoint_results(ckpt_dir)
  expect_equal(collected$estimate, seq_res$estimate)
  mf_after <- read_run_manifest(ckpt_dir)
  expect_true(all(mf_after$status == "completed"))
})

test_that("coupled SEM parameter groups and competing fitted SEM models work with paired data", {
  pop <- "f =~ 0.7*y1 + 0.7*y2 + 0.7*y3 + 0.7*y4\nf ~~ 1*f\ny1 ~~ 0.51*y1\ny2 ~~ 0.51*y2\ny3 ~~ 0.51*y3\ny4 ~~ 0.51*y4\ny1 ~~ 0.25*y2"
  # Mismatched group lengths error cleanly
  expect_error(
    sem_parameter_conditions(
      lhs = c("f", "f"), op = c("=~", "=~"), rhs = c("y1", "y2"),
      values = list(c(0.5, 0.8), c(0.5, 0.7, 0.9)),
      group = c("all_loadings", "all_loadings")
    ),
    "same number of condition values"
  )

  pc <- sem_parameter_conditions(
    lhs = c("f", "f", "f", "f", "y1", "y2", "y3", "y4"),
    op = c("=~", "=~", "=~", "=~", "~~", "~~", "~~", "~~"),
    rhs = c("y1", "y2", "y3", "y4", "y1", "y2", "y3", "y4"),
    values = list(
      c(0.5, 0.8), c(0.5, 0.8), c(0.5, 0.8), c(0.5, 0.8),
      c(0.75, 0.36), c(0.75, 0.36), c(0.75, 0.36), c(0.75, 0.36)
    ),
    group = rep("loading_level", 8)
  )

  expect_error(
    sem_sim_spec(pop, c("f =~ y1 + y2 + y3 + y4", "f =~ y1 + y2 + y3 + y4")),
    "unique non-empty names"
  )

  spec <- sem_sim_spec(
    population_model = pop,
    fitted_model = c(
      correct = "f =~ y1 + y2 + y3 + y4\ny1 ~~ y2",
      omit_cr = "f =~ y1 + y2 + y3 + y4"
    ),
    n = 220,
    reps = 5,
    parameter_conditions = pc,
    seed = 777
  )
  grid <- sem_condition_grid(spec)
  # 2 coupled loading levels x 2 competing fitted models = 4 conditions (not 2^8 x 2)
  expect_identical(nrow(grid), 4L)
  expect_true("fitted_model" %in% names(grid))
  expect_setequal(unique(grid$fitted_model), c("correct", "omit_cr"))
  expect_output(print(spec), "Competing models")
  expect_match(simulation_methods_text(spec), "Competing fitted models")
  expect_s3_class(validate_simulation_design(spec), "data.frame")

  st <- run_simulation_study(spec)
  expect_true("fitted_model" %in% names(st$summary))
  apa <- apa_metric_table(st$summary, metrics = c("bias", "rmse", "mean_cfi"))
  expect_true("Model" %in% names(apa$table))

  # Standalone R code reproduces exact estimates
  code <- simulation_code(spec)
  expect_no_error(parsed <- parse(text = code))
  env <- new.env(parent = asNamespace("mcsimr"))
  eval(parsed, envir = env)
  expect_equal(env$study$raw_results$estimate, st$raw_results$estimate)
})

test_that("custom_sim_spec multi-method list pairs simulated datasets and runs cross-model presets", {
  # Verify exact paired datasets across competing methods
  pair_spec <- custom_sim_spec(
    conditions = list(n = 40),
    generate = function(condition) stats::rnorm(condition$n, mean = 0.5),
    analyze = list(
      mean_est = function(data, condition) c(theta = mean(data), check_x1 = data[[1L]]),
      median_est = function(data, condition) c(theta = stats::median(data), check_x1 = data[[1L]])
    ),
    truth = c(theta = 0.5, check_x1 = 0.5),
    reps = 5,
    seed = 555
  )
  expect_identical(nrow(simulation_condition_grid(pair_spec)), 2L)
  expect_output(print(pair_spec), "Competing methods")
  pair_study <- run_simulation_study(pair_spec)
  raw <- pair_study$raw_results
  x1_m1 <- raw$estimate[raw$method == "mean_est" & raw$term == "check_x1"]
  x1_m2 <- raw$estimate[raw$method == "median_est" & raw$term == "check_x1"]
  expect_identical(x1_m1, x1_m2)

  # Standalone code, Quarto export, and single-x horizontal comparison barplot all work
  code <- simulation_code(pair_spec)
  expect_no_error(parsed <- parse(text = code))
  env <- new.env(parent = asNamespace("mcsimr"))
  eval(parsed, envir = env)
  expect_equal(env$study$raw_results$estimate, raw$estimate)

  out_dir <- tempfile("mcsimr-multimethod-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
  export_quarto_project(pair_spec, path = file.path(out_dir, "q"), overwrite = TRUE)
  expect_true(file.exists(file.path(out_dir, "q", "spec.yml")))
  bar_png <- file.path(out_dir, "bar.png")
  plot_metric(pair_study$summary, metric = "mean_estimate", term = "theta", path = bar_png)
  expect_true(file.exists(bar_png) && file.size(bar_png) > 0)

  # IRT vs SEM preset: binary 2-cat items show attenuation under ML vs accurate IRT_MML & SEM_WLSMV
  irt_spec <- custom_model_preset("irt_vs_sem")$spec
  irt_spec$conditions <- irt_spec$conditions[irt_spec$conditions$n == 200 & irt_spec$conditions$loading == 0.80 & irt_spec$conditions$categories == 2L, , drop = FALSE]
  irt_spec$conditions$condition_id <- seq_len(nrow(irt_spec$conditions))
  irt_spec$data_condition_ids <- rep(1L, nrow(irt_spec$conditions))
  irt_spec$reps <- 4L
  irt_study <- run_simulation_study(irt_spec)
  sm_irt <- irt_study$summary
  expect_setequal(sm_irt$method, c("IRT_MML", "SEM_WLSMV", "SEM_ML"))
  expect_lt(sm_irt$bias[sm_irt$method == "SEM_ML"], -0.05)
  expect_lt(abs(sm_irt$bias[sm_irt$method == "IRT_MML"]), abs(sm_irt$bias[sm_irt$method == "SEM_ML"]))

  # Mixture Models vs ML preset (full faithful Harris & McCoach, 2025: N = 100,000, reps = 1, 10 methods & 8 Big Five conditions)
  mix_spec <- custom_model_preset("mixture_vs_ml")$spec
  expect_identical(mix_spec$reps, 1L)
  expect_identical(mix_spec$n, 100000L)
  rd_hm <- simulation_readiness(mix_spec)
  expect_true(any(rd_hm$check == "replications" & rd_hm$level == "ok"))
  expect_match(simulation_methods_text(mix_spec), "single large pseudo-population")
  expect_setequal(
    unique(mix_spec$conditions$condition_code),
    c("C2E5V25", "C2E10V25", "C2E15V25", "C2E5V40", "C2E10V40", "C2E15V40", "C2E15V25_SmallVar", "C2E15V40_SmallVar")
  )
  # Verify exact Big Five 25-var & 40-var DGM dimensions and indicator names (including A2/C2)
  dat25 <- mix_spec$generate(data.frame(n = 300L, condition_code = "C2E15V25_SmallVar", stringsAsFactors = FALSE))
  expect_identical(ncol(dat25$X), 25L)
  expect_true(all(c("N1", "C2", "E1", "A2", "O5") %in% colnames(dat25$X)))
  dat40 <- mix_spec$generate(data.frame(n = 300L, condition_code = "C2E15V40_SmallVar", stringsAsFactors = FALSE))
  expect_identical(ncol(dat40$X), 40L)
  expect_true(all(c("N8", "C2", "A2", "O8") %in% colnames(dat40$X)))

  # Run all 10 exact paper methods on C2E15V25_SmallVar
  mix_spec$conditions <- mix_spec$conditions[mix_spec$conditions$condition_code == "C2E15V25_SmallVar", , drop = FALSE]
  mix_spec$conditions$n <- 300L
  mix_spec$conditions$condition_id <- seq_len(nrow(mix_spec$conditions))
  mix_spec$data_condition_ids <- rep(1L, nrow(mix_spec$conditions))
  mix_spec$reps <- 2L
  mix_study <- run_simulation_study(mix_spec)
  all_10_methods <- c(
    "LCA", "LCA_90_10", "Bayesian_LCA", "Factor_Mixture",
    "Hierarchical_Clustering", "Kmeans", "Kmedians",
    "Classification_Tree", "Conditional_Inference_Tree", "Evolutionary_Tree"
  )
  expect_setequal(unique(mix_study$summary$method), all_10_methods)
  expect_true(all(c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec") %in% mix_study$summary$term))
  expect_true(all(is.finite(mix_study$summary$mean_estimate)))

  # Verify plot_metric() preserves all 10 methods cleanly without collapsing
  mix_bar <- file.path(out_dir, "mix-10-methods.png")
  plot_metric(mix_study$summary, metric = "mean_estimate", term = "accuracy", path = mix_bar)
  expect_true(file.exists(mix_bar) && file.size(mix_bar) > 0)

  # Verify strict package name validation in custom_sim_spec() and path validation in export_quarto_project()
  expect_error(
    custom_sim_spec(
      conditions = list(n = 20),
      generate = function(condition) stats::rnorm(condition$n),
      analyze = function(data, condition) c(m = mean(data)),
      packages = "bad;pkg()"
    ),
    "Invalid R package name"
  )
  expect_error(export_quarto_project(pair_spec, path = ""), "non-empty directory path")
  expect_error(export_quarto_project(pair_spec, path = "bad\npath"), "control character")
})

test_that("longitudinal growth comparison preset, large-grid warnings, and advanced plots work cleanly", {
  out_dir <- tempfile("mcsimr-adv-plots-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  # 1. Longitudinal growth comparison preset (4 competing functional forms on paired 5-wave data)
  expect_true("longitudinal_growth_comparison" %in% sem_model_presets()$name)
  lg <- sem_model_preset("longitudinal_growth_comparison")
  expect_setequal(names(lg$fitted_model), c("Quadratic", "Linear", "Piecewise_Spline", "Latent_Basis"))
  lg_spec <- sem_sim_spec(
    population_model = lg$population_model,
    fitted_model = lg$fitted_model,
    n = 250,
    reps = 4,
    std_lv = lg$std_lv,
    seed = 2026
  )
  expect_identical(nrow(simulation_condition_grid(lg_spec)), 4L)
  lg_study <- run_simulation_study(lg_spec)
  expect_setequal(unique(lg_study$summary$fitted_model), c("Quadratic", "Linear", "Piecewise_Spline", "Latent_Basis"))

  # 2. Large factorial grid warning in simulation_readiness()
  big_spec <- ols_sim_spec(
    n = c(50, 100, 150, 200),
    predictor_correlation = c(0, 0.3, 0.6),
    error_sd = c(0.5, 1.0, 2.0),
    reps = 10
  )
  expect_identical(nrow(simulation_condition_grid(big_spec)), 36L)
  rd <- simulation_readiness(big_spec)
  expect_true(any(rd$check == "factorial size" & rd$level == "warning"))

  # 3. Box-and-whisker, Morris et al. (2019) zip plot, and MCSE forest plot
  ols_sp <- ols_sim_spec(n = c(60, 180), predictor_correlation = c(0, 0.5), reps = 15, betas = c(0.3, 0.0), seed = 101)
  ols_st <- run_simulation_study(ols_sp)

  box_png <- file.path(out_dir, "boxplot.png")
  zip_png <- file.path(out_dir, "zip.png")
  for_png <- file.path(out_dir, "forest.png")
  plot_estimates_boxplot(ols_st$raw_results, term = "x1", path = box_png)
  plot_zip(ols_st$raw_results, term = "x1", condition_id = 1L, path = zip_png)
  plot_metric_forest(ols_st$summary, metric = "bias", term = "x1", path = for_png)
  expect_true(file.exists(box_png) && file.size(box_png) > 0)
  expect_true(file.exists(zip_png) && file.size(zip_png) > 0)
  expect_true(file.exists(for_png) && file.size(for_png) > 0)

  # plot.mcsimr_study() S3 dispatch for all new plot types
  box_s3 <- file.path(out_dir, "boxplot_s3.png")
  zip_s3 <- file.path(out_dir, "zip_s3.png")
  for_s3 <- file.path(out_dir, "forest_s3.png")
  plot(ols_st, type = "boxplot", term = "x1", path = box_s3)
  plot(ols_st, type = "zip", term = "x1", condition_id = 1L, path = zip_s3)
  plot(ols_st, type = "forest", metric = "coverage", term = "x1", path = for_s3)
  expect_true(file.exists(box_s3) && file.size(box_s3) > 0)
  expect_true(file.exists(zip_s3) && file.size(zip_s3) > 0)
  expect_true(file.exists(for_s3) && file.size(for_s3) > 0)
})

test_that("SEM/OLS/custom model diagrams and 1PL/2PL/3PL/GRM IRT curves, SEM(theta), and preset work cleanly", {
  out_dir <- tempfile("mcsimr-diagrams-irt-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  # 1. Model diagrams: SEM (population with omitted CR + competing model), OLS (omitted var + collinearity), custom
  pop_cr <- paste(
    "f1 =~ 0.75*y1 + 0.80*y2 + 0.70*y3",
    "f2 =~ 0.70*y4 + 0.85*y5 + 0.65*y6",
    "f1 ~~ 1*f1", "f2 ~~ 1*f2", "f2 ~ 0.45*f1",
    "y1 ~~ 0.44*y1", "y2 ~~ 0.36*y2", "y3 ~~ 0.51*y3",
    "y4 ~~ 0.51*y4", "y5 ~~ 0.28*y5", "y6 ~~ 0.58*y6",
    "y1 ~~ 0.25*y2",
    sep = "\n"
  )
  sem_sp <- sem_sim_spec(
    population_model = pop_cr,
    fitted_model = c(
      Omit_CR = "f1 =~ y1 + y2 + y3\nf2 =~ y4 + y5 + y6\nf2 ~ f1",
      Full_CR = "f1 =~ y1 + y2 + y3\nf2 =~ y4 + y5 + y6\nf2 ~ f1\ny1 ~~ y2"
    ),
    n = 200, reps = 2
  )
  sem_pop_png <- file.path(out_dir, "sem-pop.png")
  sem_fit_png <- file.path(out_dir, "sem-fit.png")
  ols_png <- file.path(out_dir, "ols-diag.png")
  cust_png <- file.path(out_dir, "cust-diag.png")

  plot_model_diagram(sem_sp, model_name = "population", path = sem_pop_png)
  plot_model_diagram(sem_sp, model_name = "Full_CR", path = sem_fit_png)
  ols_sp <- ols_sim_spec(n = 100, reps = 2, betas = c(0.3, 0.2, 0), predictor_correlation = 0.4, fitted_formula = "y ~ x1 + x3")
  plot_model_diagram(ols_sp, path = ols_png)
  cust_sp <- custom_model_preset("location_scale")$spec
  plot_model_diagram(cust_sp, path = cust_png)

  expect_true(all(file.exists(c(sem_pop_png, sem_fit_png, ols_png, cust_png))))
  expect_true(all(file.size(c(sem_pop_png, sem_fit_png, ols_png, cust_png)) > 0))

  # 2. Exact mathematical identities for 1PL, 2PL, 3PL, and Graded Response Model (GRM)
  th <- seq(-4, 4, by = 0.1)
  info_1pl <- irt_information_summary("1PL", a = c(1.2, 2.0, 0.5), b = c(-1, 0, 1), theta = th)
  expect_true(all(info_1pl$a == 1.2))
  expect_equal(info_1pl$sem, 1 / sqrt(info_1pl$tif), tolerance = 1e-10)
  expect_equal(max(info_1pl$iif[, 2L]), 1.2^2 / 4, tolerance = 1e-6)

  info_2pl <- irt_information_summary("2PL", a = c(1.0, 1.8), b = c(0, 0), theta = th)
  expect_equal(max(info_2pl$iif[, 2L]), 1.8^2 / 4, tolerance = 1e-6)
  expect_true(info_2pl$marginal_reliability > 0 && info_2pl$marginal_reliability < 1)

  info_3pl <- irt_information_summary("3PL", a = c(1.0, 1.8), b = c(0, 0), c = 0.25, theta = seq(-10, 10, by = 0.2))
  expect_equal(unname(info_3pl$item_prob[1L, 1L]), 0.25, tolerance = 1e-3)
  expect_lt(max(info_3pl$iif[, 2L]), max(info_2pl$iif[, 2L]))

  info_grm <- irt_information_summary("GRM", a = c(1.1, 1.5, 1.8), b = c(-0.8, 0, 0.8), categories = 5L, theta = th)
  expect_identical(info_grm$categories, 5L)
  expect_equal(rowSums(info_grm$item_prob[[1L]]), rep(1, length(th)), tolerance = 1e-10)
  expect_true(all(info_grm$tif > 0))
  expect_equal(info_grm$sem, 1 / sqrt(info_grm$tif), tolerance = 1e-10)

  # 3. All IRT curve types write valid PNGs
  for (cfg in list(
    list(m = "1PL", t = "icc"),
    list(m = "2PL", t = "tif_sem"),
    list(m = "3PL", t = "all"),
    list(m = "GRM", t = "all"),
    list(m = "GRM", t = "tcc")
  )) {
    f <- file.path(out_dir, paste0("irt-", cfg$m, "-", cfg$t, ".png"))
    plot_irt_curves(model = cfg$m, type = cfg$t, path = f)
    expect_true(file.exists(f) && file.size(f) > 0, info = paste(cfg$m, cfg$t))
  }

  # 4. Built-in irt_models preset runs default models cleanly + timing metrics present
  irt_sp <- custom_model_preset("irt_models")$spec
  irt_sp$conditions <- irt_sp$conditions[irt_sp$conditions$n == 250L, , drop = FALSE]
  irt_sp$conditions$condition_id <- seq_len(nrow(irt_sp$conditions))
  irt_sp$reps <- 2L
  irt_st <- run_simulation_study(irt_sp)
  expect_setequal(unique(irt_st$summary$irt_model), c("1PL", "2PL", "3PL", "GRM"))
  expect_true(all(c("mean_a", "mean_b", "marginal_reliability", "mean_sem", "theta_rmse") %in% irt_st$summary$term))
  expect_true("mean_c" %in% irt_st$summary$term[irt_st$summary$irt_model == "3PL"])
  expect_true(all(irt_st$summary$convergence_rate == 1))
  expect_true(all(is.finite(irt_st$summary$mean_runtime_sec) & irt_st$summary$mean_runtime_sec >= 0))
})

test_that("extended 10-model IRT suite (4PL, PCM, RSM, NRM, MIRT, NIRT), direct covariance DGM, and timing metrics work cleanly", {
  out_dir <- tempfile("mcsimr-irt10-timing-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  th <- seq(-4, 4, by = 0.1)

  # 1. 4PL exact upper slipping asymptote d, lower guessing c, and Fisher information
  info_4pl <- irt_information_summary("4PL", a = c(1.0, 1.8), b = c(0, 0), c = 0.20, d = 0.90, theta = seq(-10, 10, by = 0.2))
  expect_equal(unname(info_4pl$item_prob[1L, 1L]), 0.20, tolerance = 1e-3)
  expect_equal(unname(info_4pl$item_prob[nrow(info_4pl$item_prob), 1L]), 0.90, tolerance = 1e-3)
  expect_true(all(info_4pl$iif >= 0 & is.finite(info_4pl$iif)))
  expect_equal(info_4pl$sem, 1 / sqrt(info_4pl$tif), tolerance = 1e-10)

  # 2. Polytomous PCM, RSM, and NRM probability sums & positive Fisher info
  for (pm in c("PCM", "RSM", "NRM")) {
    inf_p <- irt_information_summary(pm, a = c(1.0, 1.4, 1.8), b = c(-0.8, 0, 0.8), categories = 4L, theta = th)
    expect_identical(inf_p$categories, 4L)
    expect_equal(rowSums(inf_p$item_prob[[1L]]), rep(1, length(th)), tolerance = 1e-10, info = pm)
    expect_true(all(inf_p$tif > 0 & is.finite(inf_p$tif)), info = pm)
    expect_true(inf_p$marginal_reliability > 0 && inf_p$marginal_reliability < 1, info = pm)
  }

  # 3. 2D MIRT surfaces, MDISC, and 2D marginal reliability
  info_mirt <- irt_information_summary("MIRT", a = c(1.0, 1.3, 1.6, 1.9), b = c(-1, -0.3, 0.3, 1))
  expect_equal(info_mirt$mirt$mdisc, c(1.0, 1.3, 1.6, 1.9), tolerance = 1e-8)
  expect_identical(dim(info_mirt$mirt$tif_2d), c(31L, 31L))
  expect_true(info_mirt$marginal_reliability > 0 && info_mirt$marginal_reliability < 1)

  # 4. Nonparametric NIRT kernel smoothing preserves caller RNG state
  set.seed(12345L)
  seed_before <- .Random.seed
  info_nirt <- irt_information_summary("NIRT", a = c(1.0, 1.4, 1.8), b = c(-0.8, 0, 0.8), bandwidth = 0.45, theta = th)
  expect_identical(.Random.seed, seed_before)
  expect_true(all(info_nirt$nirt$ci_lo <= info_nirt$item_prob & info_nirt$item_prob <= info_nirt$nirt$ci_hi))
  expect_true(all(is.finite(info_nirt$tif) & info_nirt$tif >= 0))

  # 5. All 6 new IRT model visualizations write valid PNGs
  for (m_new in c("4PL", "PCM", "RSM", "NRM", "MIRT", "NIRT")) {
    f <- file.path(out_dir, paste0("irt-", m_new, ".png"))
    plot_irt_curves(model = m_new, type = "all", path = f)
    expect_true(file.exists(f) && file.size(f) > 0, info = m_new)
  }

  # 6. Run simulation across all 6 newly added IRT models
  irt_ext <- custom_model_preset("irt_models")$spec
  irt_ext$conditions <- data.frame(
    condition_id = seq_len(6L),
    n = rep(160L, 6L),
    irt_model = c("4PL", "PCM", "RSM", "NRM", "MIRT", "NIRT"),
    stringsAsFactors = FALSE
  )
  irt_ext$reps <- 2L
  irt_ext_st <- run_simulation_study(irt_ext)
  expect_setequal(unique(irt_ext_st$summary$irt_model), c("4PL", "PCM", "RSM", "NRM", "MIRT", "NIRT"))
  expect_true("mean_d" %in% irt_ext_st$summary$term[irt_ext_st$summary$irt_model == "4PL"])
  expect_true(all(irt_ext_st$summary$convergence_rate == 1))
  expect_true(all(is.finite(irt_ext_st$summary$mean_runtime_sec)))

  # 7. Timing metrics recorded consistently across OLS, SEM (including Direct Covariance DGM), and Custom engines
  ols_sp <- ols_sim_spec(n = 80, reps = 4, betas = c(0.3, 0.0), seed = 7)
  ols_st <- run_simulation_study(ols_sp)
  expect_true("runtime_sec" %in% names(ols_st$raw_results))
  expect_true(all(c("mean_runtime_sec", "total_runtime_sec") %in% names(summary(ols_st, metrics = c("bias", "mean_runtime_sec", "total_runtime_sec")))))
  expect_true(all(is.finite(ols_st$summary$mean_runtime_sec) & ols_st$summary$mean_runtime_sec >= 0))

  cov_pop <- paste(
    "y1 ~~ 1*y1", "y2 ~~ 1*y2", "y3 ~~ 1*y3", "y4 ~~ 1*y4",
    "y1 ~~ 0.5*y2", "y1 ~~ 0.5*y3", "y1 ~~ 0.5*y4",
    "y2 ~~ 0.5*y3", "y2 ~~ 0.5*y4", "y3 ~~ 0.5*y4",
    "y1 ~ 0.2*1", "y2 ~ 0*1", "y3 ~ 0*1", "y4 ~ 0*1",
    sep = "\n"
  )
  cov_sp <- sem_sim_spec(population_model = cov_pop, fitted_model = "f =~ y1 + y2 + y3 + y4", n = 150, reps = 3, seed = 9)
  cov_st <- run_simulation_study(cov_sp)
  expect_true(any(grepl("^f =~ y", cov_st$summary$term)))
  expect_true(all(is.na(cov_st$summary$true_value)))
  expect_true(all(is.finite(cov_st$summary$mean_estimate)))
  expect_true(all(is.finite(cov_st$summary$mean_runtime_sec)))
  cov_png <- file.path(out_dir, "cov-dgm.png")
  plot_sem_diagram(cov_pop, path = cov_png)
  expect_true(file.exists(cov_png) && file.size(cov_png) > 0)

  # 8. Functional Forms & Link Functions preset + dual-panel visual across all 6 DGMs
  for (dgm_k in c("logit", "probit", "exponential", "nonlinear_exp", "quadratic", "linear")) {
    ff_png <- file.path(out_dir, paste0("ff-", dgm_k, ".png"))
    ff_info <- plot_functional_forms(dgm = dgm_k, path = ff_png)
    expect_true(file.exists(ff_png) && file.size(ff_png) > 0, info = dgm_k)
    expect_true(is.finite(ff_info$true_ame), info = dgm_k)
  }

  ff_sp <- custom_model_preset("functional_forms_links")$spec
  ff_sp$conditions <- ff_sp$conditions[ff_sp$conditions$n == 150L & ff_sp$conditions$dgm == "logit" &
    ff_sp$conditions$method %in% c("Linear_OLS", "Logistic_Logit", "Probit_Link", "Cloglog_Link"), , drop = FALSE]
  ff_sp$conditions$condition_id <- seq_len(nrow(ff_sp$conditions))
  ff_sp$data_condition_ids <- rep(1L, nrow(ff_sp$conditions))
  ff_sp$reps <- 3L
  ff_st <- run_simulation_study(ff_sp)
  expect_setequal(unique(ff_st$summary$method), c("Linear_OLS", "Logistic_Logit", "Probit_Link", "Cloglog_Link"))
  expect_true(all(c("ame", "pred_rmse", "out_of_bounds") %in% ff_st$summary$term))
  expect_true(all(ff_st$summary$mean_estimate[ff_st$summary$term == "out_of_bounds" & ff_st$summary$method == "Logistic_Logit"] == 0))
})
