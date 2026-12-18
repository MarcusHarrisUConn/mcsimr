test_that("condition checkpoints write and resume a run manifest", {
  checkpoint_dir <- tempfile("mcsimr-checkpoints")
  on.exit(unlink(checkpoint_dir, recursive = TRUE), add = TRUE)
  spec <- ols_sim_spec(
    n = c(30, 40),
    reps = 2,
    betas = c(0.20, 0.00),
    predictor_correlation = 0,
    error_sd = 1
  )

  first <- run_ols_simulation(spec, workers = 1, checkpoint_dir = checkpoint_dir, resume = TRUE)
  manifest <- read_run_manifest(checkpoint_dir)

  expect_equal(nrow(manifest), 2L)
  expect_true(all(manifest$status == "completed"))
  expect_true(all(manifest$attempts == 1L))
  expect_true(all(manifest$n_rows > 0L))
  expect_true(all(file.exists(manifest$checkpoint_file)))

  second <- run_ols_simulation(spec, workers = 1, checkpoint_dir = checkpoint_dir, resume = TRUE)
  resumed <- read_run_manifest(checkpoint_dir)

  expect_equal(nrow(second), nrow(first))
  expect_true(all(resumed$status == "resumed"))
  expect_true(all(resumed$resumed_from_checkpoint))
  expect_true(all(resumed$attempts == 1L))
  expect_true(all(is.finite(resumed$duration_seconds)))
  expect_true(all(resumed$n_rows > 0L))
})

test_that("simulation study bundles and writes the run manifest", {
  checkpoint_dir <- tempfile("mcsimr-checkpoints")
  output_dir <- tempfile("mcsimr-output")
  on.exit(unlink(c(checkpoint_dir, output_dir), recursive = TRUE), add = TRUE)
  spec <- ols_sim_spec(
    n = 30,
    reps = 2,
    betas = c(0.20, 0.00),
    predictor_correlation = 0,
    error_sd = 1
  )

  study <- run_simulation_study(
    spec,
    workers = 1,
    checkpoint_dir = checkpoint_dir,
    output_dir = output_dir
  )

  expect_s3_class(study, "mcsimr_study")
  expect_true(nrow(study$run_manifest) == 1L)
  expect_true(file.exists(file.path(output_dir, "run-manifest.csv")))
  expect_true(file.exists(run_manifest_path(checkpoint_dir)))
})

test_that("stale checkpoints from a different spec are invalidated automatically", {
  checkpoint_dir <- tempfile("mcsimr-stale-ckpt")
  on.exit(unlink(checkpoint_dir, recursive = TRUE), add = TRUE)

  spec1 <- ols_sim_spec(n = 30, reps = 2, betas = c(0.20, 0.00), seed = 101)
  r1 <- run_ols_simulation(spec1, workers = 1, checkpoint_dir = checkpoint_dir, resume = TRUE)
  expect_true(all(r1$n == 30))

  # Changing sample size on the same checkpoint_dir must NOT reuse n = 30 checkpoints
  spec2 <- ols_sim_spec(n = 85, reps = 2, betas = c(0.20, 0.00), seed = 101)
  r2 <- run_ols_simulation(spec2, workers = 1, checkpoint_dir = checkpoint_dir, resume = TRUE)
  expect_true(all(r2$n == 85))
  man2 <- read_run_manifest(checkpoint_dir)
  expect_true(all(man2$status == "completed"))
  expect_true(all(!man2$resumed_from_checkpoint))
})

test_that("single-draw (reps = 1) multi-condition designs parallelize cleanly with identical results", {
  skip_on_cran()
  spec <- custom_sim_spec(
    conditions = list(n = c(40, 60, 80, 100)),
    generate = function(condition) stats::rnorm(condition$n, mean = 0.5),
    analyze = function(data, condition) c(mu = mean(data)),
    truth = c(mu = 0.5),
    reps = 1L,
    seed = 42
  )
  st1 <- run_simulation_study(spec, workers = 1L)
  st2 <- run_simulation_study(spec, workers = 2L)
  expect_equal(st2$raw_results$estimate, st1$raw_results$estimate, tolerance = 1e-12)
  expect_identical(st2$raw_results$condition_id, st1$raw_results$condition_id)
})
