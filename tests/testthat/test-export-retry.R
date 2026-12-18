test_that("export_quarto_project creates rerunnable OLS and SEM projects", {
  ols_dir <- tempfile("mcsimr-quarto-ols-")
  sem_dir <- tempfile("mcsimr-quarto-sem-")
  null_cp_dir <- tempfile("mcsimr-quarto-nullcp-")
  on.exit(unlink(c(ols_dir, sem_dir, null_cp_dir), recursive = TRUE), add = TRUE)

  ols_spec <- ols_sim_spec(n = 30, reps = 2, betas = c(0.2, 0), seed = 101)
  out <- export_quarto_project(ols_spec, ols_dir, workers = 1L)
  expect_true(dir.exists(out))
  expect_true(all(file.exists(file.path(
    ols_dir, c("_quarto.yml", "index.qmd", "spec.yml", "spec.rds", "run.R")
  ))))
  expect_error(export_quarto_project(ols_spec, ols_dir, overwrite = FALSE), "already exists")
  expect_no_error(export_quarto_project(ols_spec, ols_dir, overwrite = TRUE))
  expect_error(export_quarto_project(ols_spec, ols_dir, overwrite = TRUE, workers = 0), "workers")

  # Generated run.R parses and runs end-to-end inside the exported project.
  expect_no_error(parse(file.path(ols_dir, "run.R")))
  env <- new.env(parent = globalenv())
  withr::with_dir(ols_dir, sys.source("run.R", envir = env))
  expect_s3_class(env$study, "mcsimr_study")
  expect_true(file.exists(file.path(ols_dir, "results", "model-equations.tex")))
  expect_true(file.exists(file.path(ols_dir, "results", "apa-table.html")))
  expect_true(file.exists(file.path(ols_dir, "results", "apa-table.doc")))
  expect_true(file.exists(file.path(ols_dir, "results", "methods-text.md")))

  # checkpoint_dir = NULL still writes a valid run_simulation_study() call.
  export_quarto_project(ols_spec, null_cp_dir, checkpoint_dir = NULL)
  run_lines <- readLines(file.path(null_cp_dir, "run.R"))
  expect_true(any(grepl("run_simulation_study\\(spec, workers = 1L, checkpoint_dir = NULL", run_lines)))
  expect_no_error(parse(file.path(null_cp_dir, "run.R")))

  # SEM export writes spec and valid run.R.
  preset <- sem_model_preset("one_factor_cfa")
  sem_spec <- sem_sim_spec(preset$population_model, preset$fitted_model, n = 100, reps = 2)
  export_quarto_project(sem_spec, sem_dir, workers = 1L)
  expect_no_error(parse(file.path(sem_dir, "run.R")))
  expect_identical(readRDS(file.path(sem_dir, "spec.rds"))$type, "sem")

  # Template index.qmd uses results='asis' for the APA markdown table.
  qmd_lines <- readLines(file.path(ols_dir, "index.qmd"))
  idx <- grep("apa_table\\$markdown", qmd_lines)
  expect_true(any(grepl("results='asis'", qmd_lines[max(1L, idx - 2L):idx])))
})

test_that("retry_failed_conditions retries failed manifest rows and validates inputs", {
  cp_dir <- tempfile("mcsimr-retry-")
  empty_dir <- tempfile("mcsimr-empty-")
  dir.create(empty_dir)
  on.exit(unlink(c(cp_dir, empty_dir), recursive = TRUE), add = TRUE)

  spec <- ols_sim_spec(n = c(30, 40, 50), reps = 2, betas = c(0.2, 0), seed = 77)
  expect_error(retry_failed_conditions(spec, tempfile("missing-dir-")), "does not exist")
  expect_error(retry_failed_conditions(spec, empty_dir), "No run manifest")
  expect_error(retry_failed_conditions(spec, cp_dir, workers = 0), "workers")

  raw <- run_ols_simulation(spec, checkpoint_dir = cp_dir)
  # Nothing failed -> returns empty data frame invisibly.
  none <- retry_failed_conditions(spec, checkpoint_dir = cp_dir)
  expect_equal(nrow(none), 0L)

  # Simulate two failed conditions in the manifest and remove their checkpoints.
  manifest <- read_run_manifest(cp_dir)
  manifest$status[manifest$condition_id %in% c(2L, 3L)] <- "failed"
  manifest$error[manifest$condition_id %in% c(2L, 3L)] <- "simulated timeout"
  mcsimr:::write_run_manifest(manifest, cp_dir)
  unlink(manifest$checkpoint_file[manifest$condition_id %in% c(2L, 3L)])

  # Retry only condition 2 first.
  retried_one <- retry_failed_conditions(spec, checkpoint_dir = cp_dir, condition_ids = 2L)
  expect_identical(unique(retried_one$condition_id), 2L)
  m_after_one <- read_run_manifest(cp_dir)
  expect_identical(m_after_one$status[m_after_one$condition_id == 2L], "completed")
  expect_identical(m_after_one$attempts[m_after_one$condition_id == 2L], 2L)
  expect_identical(m_after_one$status[m_after_one$condition_id == 3L], "failed")

  # Retry the remaining failed condition 3.
  retried_rest <- retry_failed_conditions(spec, checkpoint_dir = cp_dir)
  expect_identical(unique(retried_rest$condition_id), 3L)
  m_after_all <- read_run_manifest(cp_dir)
  expect_true(all(m_after_all$status == "completed"))
  expect_true(all(file.exists(m_after_all$checkpoint_file)))

  # Collected checkpoints match original raw results identically (excluding wall-clock runtime_sec).
  collected <- collect_checkpoint_results(cp_dir)
  cmp_cols <- setdiff(names(raw), "runtime_sec")
  expect_equal(collected[, cmp_cols, drop = FALSE], raw[, cmp_cols, drop = FALSE])
  expect_true(all(is.finite(collected$runtime_sec) & collected$runtime_sec >= 0))
})

test_that("corrupted checkpoint files are detected and transparently rerun on resume", {
  cp_dir <- tempfile("mcsimr-corrupt-")
  on.exit(unlink(cp_dir, recursive = TRUE), add = TRUE)

  spec <- ols_sim_spec(n = c(30, 40), reps = 2, betas = 0.2, seed = 99)
  first <- run_ols_simulation(spec, checkpoint_dir = cp_dir)

  # Corrupt condition 1 checkpoint file.
  writeLines("not a valid rds", file.path(cp_dir, "condition_001.rds"))
  recovered <- run_ols_simulation(spec, checkpoint_dir = cp_dir, resume = TRUE)
  cmp_cols <- setdiff(names(first), "runtime_sec")
  expect_equal(recovered[, cmp_cols, drop = FALSE], first[, cmp_cols, drop = FALSE])

  m <- read_run_manifest(cp_dir)
  expect_identical(m$status[m$condition_id == 1L], "completed")
  expect_identical(m$status[m$condition_id == 2L], "resumed")
  expect_equal(m$attempts[m$condition_id == 1L], 2L)
  expect_equal(m$attempts[m$condition_id == 2L], 1L)
})

test_that("simulation_methods_text documents SEM features including groups and misspecification", {
  preset <- sem_model_preset("latent_mediation")
  spec <- sem_sim_spec(
    population_model = preset$population_model,
    fitted_model = preset$fitted_model,
    n = c(100, 200),
    reps = 10,
    parameter_conditions = preset$parameter_conditions,
    misspecification = "omit_structural_path",
    group_variable = "arm",
    group_labels = c("control", "treatment"),
    missing = "fiml",
    missing_rate = c(0, 0.1),
    missing_mechanism = c("mcar", "mar"),
    std_lv = preset$std_lv,
    seed = 42
  )
  text <- simulation_methods_text(spec)
  expect_match(text, "lavaan structural equation model")
  expect_match(text, "omit_structural_path")
  expect_match(text, "multiple-group design")
  expect_match(text, "control, treatment")
  expect_match(text, "fiml")
  expect_match(text, "42")

  plain_sem <- sem_sim_spec(preset$population_model, preset$fitted_model, n = 100, reps = 2)
  expect_match(simulation_methods_text(plain_sem), "no lavaan population parameters")
})
