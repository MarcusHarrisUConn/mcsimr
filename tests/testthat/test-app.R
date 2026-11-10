app_dir <- function() system.file("shiny", package = "mcsimr")

test_that("the packaged app only calls functions it can reach", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  exprs <- parse(file.path(app_dir(), "app.R"))
  call_heads <- function(x) {
    if (is.call(x)) {
      head <- if (is.name(x[[1L]])) as.character(x[[1L]]) else character()
      c(head, unlist(lapply(as.list(x), call_heads)))
    } else if (is.expression(x) || is.pairlist(x)) {
      unlist(lapply(as.list(x), call_heads))
    } else {
      character()
    }
  }
  called <- unique(call_heads(exprs))
  defined <- unique(unlist(lapply(exprs, function(x) {
    if (is.call(x) && identical(x[[1L]], as.name("<-"))) as.character(x[[2L]])
  })))
  ns <- asNamespace("mcsimr")
  internal <- setdiff(ls(ns), getNamespaceExports("mcsimr"))
  expect_identical(intersect(called, setdiff(internal, defined)), character())
})

test_that("the packaged app builds a specification and runs both study types", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  out_dir <- file.path(tempfile("mcsimr-app-"))
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
  preset <- sem_model_preset("one_factor_cfa")

  suppressPackageStartupMessages(shiny::testServer(app_dir(), {
    session$setInputs(
      simulation_type = "sem", readiness_mode = "teaching",
      study_name = "Test study", research_question = "Does it run?",
      design_rationale = "Test.", metric_rationale = "Test.",
      interpretation_plan = "Test.",
      n = "150", reps = 5, alpha = 0.05, seed = 11,
      use_parallel = FALSE, workers = 1,
      checkpoint_dir = file.path(out_dir, "sem"),
      population_model = preset$population_model,
      fitted_model = preset$fitted_model,
      estimator = "ML", misspecification = "none", missing = "listwise",
      missing_rate = "0", missing_mechanism = "mcar", missing_targets = "",
      missing_driver = "", missing_slope = 1, group_variable = "",
      group_labels = "", group_proportions = "", skewness = "0",
      kurtosis = "0", std_lv = TRUE, parameter_conditions = "",
      betas = "0.2, 0", fitted_formula = "y ~ x1 + x2",
      condition_rho = "0.3", condition_error_sd = "1"
    )
    expect_s3_class(spec(), "mcsimr_sem_spec")
    session$setInputs(run = 1)
    expect_s3_class(study()$summary, "data.frame")
    expect_true(all(study()$summary$reps == 5))

    session$setInputs(
      simulation_type = "ols",
      checkpoint_dir = file.path(out_dir, "ols")
    )
    expect_s3_class(spec(), "mcsimr_ols_spec")
    session$setInputs(run = 2)
    expect_setequal(unique(study()$summary$term), c("x1", "x2"))
  }))
})
