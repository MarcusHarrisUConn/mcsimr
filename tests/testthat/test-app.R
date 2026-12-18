app_dir <- function() system.file("shiny", package = "mcsimr")

test_that("the packaged app only calls functions it can reach", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app_files <- list.files(app_dir(), pattern = "[.]R$", full.names = TRUE)
  expect_true(length(app_files) >= 1L)
  exprs <- do.call(c, lapply(app_files, parse))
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

test_that("Shiny security guards block unsafe custom code AST calls and path traversal", {
  skip_if_not_installed("shiny")
  env <- new.env(parent = asNamespace("mcsimr"))
  sys.source(file.path(app_dir(), "helpers.R"), envir = env)

  # AST guard blocks OS, filesystem read/write, env secret exfiltration, DoS, namespace, and reflection attacks
  expect_error(env$eval_custom_expr('system("echo pwn")', "Test"), "blocked unsafe call")
  expect_error(env$eval_custom_expr('base::unlink("/tmp/x")', "Test"), "blocked unsafe call")
  expect_error(env$eval_custom_expr('do.call("system", list("id"))', "Test"), "blocked dynamic")
  expect_error(env$eval_custom_expr('utils:::download.file("http://x", "y")', "Test"), "blocked internal namespace access")
  expect_error(env$eval_custom_expr('Sys.getenv("HOME")', "Test"), "blocked unsafe call")
  expect_error(env$eval_custom_expr('readLines("/etc/passwd")', "Test"), "blocked unsafe call")
  expect_error(env$eval_custom_expr('Sys.sleep(10)', "Test"), "blocked unsafe call")
  expect_error(env$eval_custom_expr('str2lang("system(1)")', "Test"), "blocked unsafe call")
  expect_error(env$eval_custom_expr('list.files("/")', "Test"), "blocked unsafe call")
  expect_error(env$eval_custom_expr('asNamespace("base")', "Test"), "blocked unsafe call")
  expect_error(env$eval_custom_expr('cat("x", file = "out.txt")', "Test"), "blocked file output")
  expect_error(env$eval_custom_expr('envs[["system"]]("id")', "Test"), "blocked computed/indexed")
  expect_error(env$eval_custom_expr('options(mcsimr.allow_unsafe_code = TRUE)', "Test"), "blocked unsafe call")

  # Legitimate statistical R code and safe do.call(rbind, ...) pass cleanly
  fn_ok <- env$eval_custom_expr("function(x) mean(x) + stats::sd(x)", "Test")
  expect_true(is.function(fn_ok))
  df_ok <- env$eval_custom_expr("do.call(rbind, list(data.frame(a = 1), data.frame(a = 2)))", "Test")
  expect_identical(nrow(df_ok), 2L)

  # Path traversal and root/home overwrites are blocked
  base_d <- file.path(tempdir(), "mcsimr-safe-test")
  expect_error(env$validate_safe_output_path("../escape", base_d, "Export"), "parent directory traversal")
  expect_error(env$validate_safe_output_path("/", base_d, "Export"), "root or home")
  expect_error(env$validate_safe_output_path("~", base_d, "Export"), "root or home")
  expect_no_error(env$validate_safe_output_path(file.path(base_d, "proj"), base_d, "Export"))
})

test_that("the 5-step no-code Shiny workbench runs all model families and generates valid R code", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  out_dir <- file.path(tempfile("mcsimr-app-"))
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  suppressPackageStartupMessages(shiny::testServer(app_dir(), {
    # 1. Visual SEM: scalable 3-factor model with UNEQUAL per-factor indicator counts (3, 4, 3)
    #    AND distinct per-factor base loadings, MULTIPLE correlated residuals,
    #    MULTIPLE factor-specific parameter rules, Bifactor + Custom Parameter Override competing models
    session$setInputs(
      readiness_mode = "teaching",
      study_name = "Scalable Multi-Model SEM Study",
      research_question = "How do per-factor loadings, correlated residuals, and competing SEM specifications affect recovery?",
      design_rationale = "Test.", metric_rationale = "Test.", interpretation_plan = "Test.",
      reps = 3, alpha = 0.05, seed = 11,
      use_parallel = FALSE, workers = 1,
      checkpoint_dir = file.path(out_dir, "sem_vis"),
      sem_manual_syntax = FALSE,
      sem_dgm_source = "latent",
      sem_n_factors = 3, sem_ident = "std_lv",
      sem_fac_ni_1 = 3, sem_fac_loads_1 = "0.70, 0.75, 0.80",
      sem_fac_ni_2 = 4, sem_fac_loads_2 = "0.55, 0.60, 0.65, 0.70",
      sem_fac_ni_3 = 3, sem_fac_loads_3 = "0.85, 0.80, 0.75",
      sem_resid_mode = "auto", sem_factor_corr = 0.35, sem_struct_paths = "",
      sem_scale_type = "continuous", sem_misspec_preset = "none",
      sem_n = "200",
      sem_vary_est = FALSE, sem_vary_missing = FALSE, sem_vary_nonnorm = FALSE, sem_vary_groups = FALSE
    )
    # Verify distinct per-factor indicator counts AND distinct per-factor base loadings in syntax
    expect_identical(length(visual_sem()$indicators), 10L)
    expect_match(visual_sem()$population_model, "0\\.55\\*y4")
    expect_match(visual_sem()$population_model, "0\\.85\\*y8")

    # Add TWO population correlated residuals via point-and-click buttons
    session$setInputs(sem_cr_a = "y1", sem_cr_b = "y2", sem_cr_val = 0.25, sem_cr_omit = TRUE, add_sem_cr = 1)
    session$setInputs(sem_cr_a = "y4", sem_cr_b = "y5", sem_cr_val = 0.20, sem_cr_omit = TRUE, add_sem_cr = 2)
    expect_identical(nrow(sem_step1_cr()), 2L)

    # Clear starter factor and test per-parameter custom values (different values AND different lengths when crossed!)
    session$setInputs(clear_sem_rules = 1)
    session$setInputs(
      sem_param_kind = "loadings", sem_param_scope = "selected",
      sem_rule_loadings = c("f1 =~ y1", "f2 =~ y5"),
      sem_vals_mode = "per_param",
      sem_pp_val_1 = "0.40, 0.80",
      sem_pp_val_2 = "0.55, 0.75, 0.90",
      sem_multi_mode = "crossed", sem_rule_group = "",
      add_sem_rule = 1
    )
    expect_identical(length(sem_param_rules()), 1L)
    expect_equal(sem_param_rules()[[1L]]$values_list[["f1 =~ y1"]], c(0.40, 0.80))
    expect_equal(sem_param_rules()[[1L]]$values_list[["f2 =~ y5"]], c(0.55, 0.75, 0.90))
    # 2 levels on f1 =~ y1 x 3 levels on f2 =~ y5 = 6 crossed conditions!
    expect_identical(nrow(simulation_condition_grid(spec())), 6L)

    # Now test paired per-parameter custom values (equal lengths -> 3 conditions) + f3 factor errors (2 conditions) = 6 data scenarios
    session$setInputs(clear_sem_rules = 10)
    session$setInputs(
      sem_param_kind = "loadings", sem_param_scope = "selected",
      sem_rule_loadings = c("f1 =~ y1", "f2 =~ y5"),
      sem_vals_mode = "per_param",
      sem_pp_val_1 = "0.45, 0.75",
      sem_pp_val_2 = "0.55, 0.85",
      sem_multi_mode = "coupled", sem_rule_group = "",
      add_sem_rule = 11
    )
    session$setInputs(
      sem_param_kind = "errors", sem_param_scope = "factor", sem_rule_factor = "f3",
      sem_vals_mode = "shared", sem_rule_vals = "0.30, 0.60", sem_rule_group = "",
      add_sem_rule = 2
    )
    expect_identical(length(sem_param_rules()), 2L)

    # Build 3 custom competing fitted SEM models visually in Step 1:
    # Baseline, Bifactor with custom parameter override, and Orthogonal 3-factor
    session$setInputs(sem_compare_models = TRUE)
    session$setInputs(
      sem_model_tpl = "visual", sem_model_name = "Bifactor_Custom",
      cmp_structure = "bifactor", cmp_use_refined = FALSE,
      cmp_n_factors = 2, cmp_constraints = "congeneric",
      cmp_fac_inds_1 = c("y1", "y2", "y3", "y4", "y5"),
      cmp_fac_inds_2 = c("y6", "y7", "y8", "y9", "y10"),
      cmp_factor_rel = "correlated", cmp_cr_selected = "y1 ~~ y2",
      cmp_ovr_param = "f1 =~ y2", cmp_ovr_action = "fix_val", cmp_ovr_val = "0.50",
      add_cmp_ovr = 1
    )
    session$setInputs(add_sem_model = 1)
    session$setInputs(clear_cmp_ovr = 1, cmp_structure = "standard")
    session$setInputs(sem_model_tpl = "orthogonal", sem_model_name = "Orthogonal_Factors", add_sem_model = 2)
    expect_identical(length(sem_competing_models()), 3L)
    expect_true(grepl("^G =~", sem_competing_models()[["Bifactor_Custom"]]))
    expect_true(grepl("0\\.5\\*y2", sem_competing_models()[["Bifactor_Custom"]]))
    expect_true(grepl("y1 ~~ y2", sem_competing_models()[["Bifactor_Custom"]], fixed = TRUE))

    sp_sem <- spec()
    expect_s3_class(sp_sem, "mcsimr_sem_spec")
    # 2 f1 loading levels x 2 f3 error levels x 3 competing fitted models = 12 conditions
    expect_identical(nrow(simulation_condition_grid(sp_sem)), 12L)
    expect_true("fitted_model" %in% names(simulation_condition_grid(sp_sem)))
    expect_match(output$factor_audit_step2, "TOTAL DESIGN")
    expect_match(output$factor_audit_step3, "12 conditions")
    expect_no_error(parse(text = output$r_code_out))

    # 1a-cov. Direct Covariance / Correlation Matrix + Means numerical DGM mode
    session$setInputs(
      sem_dgm_source = "cov_matrix", sem_cov_p = 4, sem_cov_pattern = "equicorr",
      sem_cov_r = 0.50, sem_cov_sds = "1", sem_cov_means = "0, 0.2, 0, -0.1",
      sem_compare_models = FALSE, clear_sem_rules = 2,
      sem_n = "150", reps = 2,
      checkpoint_dir = file.path(out_dir, "sem_cov")
    )
    expect_match(visual_sem()$population_model, "y1 ~~ 0\\.5\\*y2")
    expect_match(visual_sem()$population_model, "y2 ~ 0\\.2\\*1")
    expect_s3_class(spec(), "mcsimr_sem_spec")
    session$setInputs(run = 12)
    expect_true(any(grepl("^f =~ y", study()$summary$term)))
    expect_match(as.character(output$results_kpi_strip$html), "Avg time / rep")
    expect_match(output$timing_summary_table, "Mean / rep")

    # 1a. Longitudinal growth comparison starter (4 competing growth models)
    session$setInputs(sem_starter = "longitudinal_growth_comparison", apply_sem_starter = 1, sem_compare_models = TRUE, sem_n = "220", reps = 2)
    session$setInputs(clear_sem_rules = 3, checkpoint_dir = file.path(out_dir, "sem_growth"))
    sp_lg <- spec()
    expect_identical(nrow(simulation_condition_grid(sp_lg)), 4L)
    expect_setequal(names(sp_lg$fitted_models), c("Quadratic", "Linear", "Piecewise_Spline", "Latent_Basis"))
    session$setInputs(run = 1)
    expect_s3_class(study()$summary, "data.frame")
    expect_true("fitted_model" %in% names(study()$summary))

    # 1b-pre. Dedicated 10-Model IRT Suite builder (testing 4PL, PCM, MIRT, NIRT) + Step 4 IRT curves
    session$setInputs(
      select_family_irt_models = 1,
      irtm_model = "4PL", irtm_n_items = 5,
      irtm_a = "0.9, 1.2, 1.5, 1.8, 1.1", irtm_b = "-1.2, -0.6, 0, 0.6, 1.2",
      irtm_c = "0.20", irtm_d = "0.92", irtm_cats = 5, irtm_bandwidth = 0.45,
      irtm_models_cond = c("1PL", "4PL", "PCM", "NIRT"),
      irtm_n = "150", irtm_vary_c = FALSE,
      reps = 2,
      checkpoint_dir = file.path(out_dir, "irt_models")
    )
    expect_s3_class(spec(), "mcsimr_custom_spec")
    expect_identical(nrow(simulation_condition_grid(spec())), 4L)
    expect_no_error(parse(text = output$r_code_out))
    session$setInputs(run = 9)
    expect_setequal(unique(study()$summary$irt_model), c("1PL", "4PL", "PCM", "NIRT"))
    session$setInputs(plot_type = "irt_curves", plot_irt_model = "MIRT", plot_irt_view = "all", plot_irt_item = 1)
    expect_match(as.character(output$plot_metric_help$html), "IRT Psychometric Suite")

    # 1b-ff. Functional Forms & Link Functions card (Linear vs Logit vs Probit vs Exponential vs Nonlinear-in-Parameters)
    session$setInputs(
      select_family_functional_forms = 1,
      ff_dgm = "exponential", ff_beta0 = 0.2, ff_beta1 = 0.6, ff_beta2 = 3.0, ff_noise_sd = 0.4,
      ff_methods = c("Linear_OLS", "Quadratic_OLS", "LogLink_Exp_GLM", "LogTransformed_OLS", "Nonlinear_Exp_NLS"),
      ff_n = "120", ff_vary_dgm = FALSE, ff_vary_beta1 = FALSE,
      reps = 2,
      checkpoint_dir = file.path(out_dir, "ff_links")
    )
    expect_s3_class(spec(), "mcsimr_custom_spec")
    expect_identical(nrow(simulation_condition_grid(spec())), 5L)
    expect_no_error(parse(text = output$r_code_out))
    session$setInputs(run = 13)
    expect_setequal(unique(study()$summary$method), c("Linear_OLS", "Quadratic_OLS", "LogLink_Exp_GLM", "LogTransformed_OLS", "Nonlinear_Exp_NLS"))
    expect_true("ame" %in% study()$summary$term)

    # 1b. Cross-model IRT vs SEM builder
    session$setInputs(
      select_family_irt_vs_sem = 1,
      irt_n_items = 4, irt_n = "180", irt_loadings = "0.75", irt_categories = "2",
      irt_methods = c("IRT_MML", "SEM_WLSMV", "SEM_ML"),
      reps = 2,
      checkpoint_dir = file.path(out_dir, "irt_sem")
    )
    expect_s3_class(spec(), "mcsimr_custom_spec")
    expect_identical(nrow(simulation_condition_grid(spec())), 3L)
    expect_no_error(parse(text = output$r_code_out))
    session$setInputs(run = 10)
    expect_setequal(unique(study()$summary$method), c("IRT_MML", "SEM_WLSMV", "SEM_ML"))

    # 1c. Published Benchmark: Full Harris & McCoach (2025) 10-method & 8-condition Big Five setup (Single Large Pseudo-Population reps = 1)
    session$setInputs(select_domain_multilevel_class = 1)
    expect_identical(active_domain(), "multilevel_class")
    expect_identical(active_family(), "mlm_r2")
    session$setInputs(
      select_family_mixture_vs_ml = 1,
      mix_paradigm = "single_pop",
      mix_pop_n = "custom",
      mix_design_mode = "paper",
      mix_preview_cond = "C2E15V25_SmallVar",
      mix_paper_conds = c("C2E5V25", "C2E15V25_SmallVar"),
      mix_n = "200",
      mix_methods = c("LCA", "LCA_90_10", "Bayesian_LCA", "Factor_Mixture", "Hierarchical_Clustering", "Kmeans", "Kmedians", "Classification_Tree", "Conditional_Inference_Tree", "Evolutionary_Tree"),
      reps = 1,
      checkpoint_dir = file.path(out_dir, "mix_ml")
    )
    expect_identical(active_domain(), "multilevel_class")
    expect_match(as.character(output$domain_cards_ui$html), "Latent Variable")
    expect_match(as.character(output$submodel_pills_ui$html), "Harris")
    expect_s3_class(spec(), "mcsimr_custom_spec")
    expect_identical(spec()$reps, 1L)
    expect_identical(nrow(simulation_condition_grid(spec())), 20L)
    expect_no_error(parse(text = output$r_code_out))
    # Run quick 4-method check including Conditional_Inference_Tree & Evolutionary_Tree
    session$setInputs(
      mix_paper_conds = "C2E15V25_SmallVar",
      mix_fidelity = "fast",
      mix_methods = c("LCA", "Hierarchical_Clustering", "Conditional_Inference_Tree", "Evolutionary_Tree"),
      run = 11
    )
    expect_setequal(unique(study()$summary$method), c("LCA", "Hierarchical_Clustering", "Conditional_Inference_Tree", "Evolutionary_Tree"))
    # Verify paper-faithful CRAN package engine (block-cov LCA, nstart=20 Kmeans, rpart, partykit::ctree)
    session$setInputs(
      mix_fidelity = "packages",
      mix_methods = c("LCA", "Kmeans", "Classification_Tree", "Conditional_Inference_Tree"),
      run = 13
    )
    expect_setequal(unique(study()$summary$method), c("LCA", "Kmeans", "Classification_Tree", "Conditional_Inference_Tree"))
    expect_no_error(parse(text = output$r_code_out))
    expect_match(as.character(output$mix_pkg_status_ui$html), "CRAN packages detected")
    expect_match(as.character(output$results_kpi_strip$html), "Best minority PPV")
    expect_match(output$clf_table, "TP")
    expect_match(output$clf_table, "PPV")
    expect_match(output$clf_table, "Sensitivity")
    session$setInputs(mix_fidelity = "fast")
    # Also verify Custom Big Five mode builds valid spec & code
    session$setInputs(
      mix_design_mode = "custom",
      mix_n_factors = 5, mix_n_indicators = 5, mix_minority_prop = 0.10, mix_base_loading = 0.70, mix_ind_shifts = TRUE,
      mix_n = "200", mix_effect_sizes = "1.5", mix_resid_vars = "0.16"
    )
    expect_s3_class(spec(), "mcsimr_custom_spec")
    expect_no_error(parse(text = output$r_code_out))

    # Switch back to SEM Visual builder for Ordinal WLSMV test
    session$setInputs(
      select_family_sem = 1,
      sem_starter = "visual", apply_sem_starter = 2,
      clear_sem_rules = 3,
      sem_n = "180",
      sem_scale_type = "ordinal", sem_ord_cats = 4, sem_ord_thresholds = "",
      reps = 3,
      checkpoint_dir = file.path(out_dir, "sem_ord")
    )
    expect_true(isTRUE(spec()$ordered))
    expect_identical(spec()$estimator, "WLSMV")
    session$setInputs(run = 2)
    expect_s3_class(study()$summary, "data.frame")

    # 3. OLS no-code builder with omitted-variable misspecification
    session$setInputs(
      select_family_ols = 1,
      ols_n = "60", ols_betas = "0.3, 0.4, 0.0", ols_intercept = 0,
      ols_fit_mode = "omit", ols_omit_var = "x2",
      ols_vary_rho = TRUE, ols_rho = "0.5", ols_vary_sd = FALSE,
      checkpoint_dir = file.path(out_dir, "ols")
    )
    expect_s3_class(spec(), "mcsimr_ols_spec")
    expect_identical(spec()$fitted_formula, "y ~ x1 + x3")
    expect_no_error(parse(text = output$r_code_out))
    session$setInputs(run = 3)
    expect_setequal(unique(study()$summary$term), c("x1", "x3"))

    # 4. Reliability (Alpha vs Omega) no-code builder + literal standalone R code
    session$setInputs(
      select_family_reliability = 1,
      rel_n = "80", rel_n_items = 4, rel_tau_loading = 0.70,
      rel_cong_loadings = "0.50, 0.65, 0.80, 0.85", rel_scale = "continuous",
      rel_patterns = "congeneric", rel_vary_ce = TRUE, rel_ce_vals = "0, 0.20",
      reps = 3,
      checkpoint_dir = file.path(out_dir, "rel")
    )
    expect_s3_class(spec(), "mcsimr_custom_spec")
    expect_identical(nrow(simulation_condition_grid(spec())), 2L)
    expect_no_error(parse(text = output$r_code_out))
    session$setInputs(run = 4)
    expect_setequal(unique(study()$summary$term), c("alpha", "omega"))

    # 5. Multilevel Rights & Sterba R2 no-code builder
    session$setInputs(
      select_family_mlm_r2 = 1,
      mlm_n_clusters = "20", mlm_cluster_size = "10", mlm_tau11 = "0.10",
      mlm_gamma10 = 0.50, mlm_gamma01 = 0.40, mlm_tau00 = 0.40, mlm_sigma2 = 1.0,
      reps = 3,
      checkpoint_dir = file.path(out_dir, "mlm")
    )
    expect_s3_class(spec(), "mcsimr_custom_spec")
    expect_no_error(parse(text = output$r_code_out))
    session$setInputs(run = 5)
    expect_setequal(unique(study()$summary$term), c("r2_f1", "r2_f2", "r2_f", "r2_v", "r2_m", "r2_fvm"))

    # 6. Location-Scale no-code builder
    session$setInputs(
      select_family_location_scale = 1,
      ls_n = "100", ls_beta0 = 0, ls_beta1 = 0.5, ls_gamma0 = 0, ls_gamma1 = "0.3",
      reps = 3,
      checkpoint_dir = file.path(out_dir, "ls")
    )
    expect_s3_class(spec(), "mcsimr_custom_spec")
    session$setInputs(run = 6)
    expect_setequal(unique(study()$summary$term), c("beta_0", "beta_1", "gamma_0", "gamma_1"))

    # 7. Ordinal Logistic no-code builder
    session$setInputs(
      select_family_ordinal_logistic = 1,
      ol_n = "150", ol_beta1 = 0.6, ol_beta2 = 0.0, ol_thresholds = "symmetric",
      reps = 3,
      checkpoint_dir = file.path(out_dir, "ol")
    )
    expect_s3_class(spec(), "mcsimr_custom_spec")
    session$setInputs(run = 7)
    expect_setequal(unique(study()$summary$term), c("beta_1", "beta_2"))

    # 8. Advanced Custom R Code mode
    session$setInputs(
      select_family_custom_code = 1,
      custom_model_label = "custom test",
      custom_packages = "",
      custom_conditions_code = "list(n = 30)",
      custom_generate_code = "function(condition) stats::rnorm(condition$n)",
      custom_analyze_code = "function(data, condition) c(mu = mean(data))",
      custom_truth_code = "c(mu = 0)",
      reps = 4,
      checkpoint_dir = file.path(out_dir, "custom")
    )
    expect_s3_class(spec(), "mcsimr_custom_spec")
    expect_no_error(parse(text = output$r_code_out))
    session$setInputs(run = 8)
    expect_identical(unique(study()$summary$term), "mu")

    # 9. Quick pilot (20 reps cap), workers = NA safety, and Morris et al. planner
    session$setInputs(use_parallel = TRUE, workers = NA)
    expect_match(output$parallel_status, "1 worker")
    session$setInputs(use_parallel = FALSE, workers = 1, reps = 50)
    session$setInputs(run_pilot = 1)
    expect_true(all(study()$summary$reps == 20L))

    session$setInputs(plan_metric = "coverage", plan_mcse = 0.01, plan_expected = 0.95, plan_conv = 1)
    plan <- current_replication_plan()
    expect_s3_class(plan, "mcsimr_replication_plan")
    expect_identical(plan$recommended_reps, 475L)

    # 10. Extended Step 4 visualization controls (boxplot, zip, forest)
    session$setInputs(plot_type = "boxplot", plot_terms = "mu")
    expect_match(as.character(output$plot_metric_help$html), "Box-and-whisker")
    session$setInputs(plot_type = "zip", plot_terms = "mu", plot_zip_cond = "1")
    expect_match(as.character(output$plot_metric_help$html), "Zip plot")
    session$setInputs(plot_type = "forest", plot_metric = "bias", plot_terms = "mu")
    expect_match(as.character(output$plot_metric_help$html), "MCSE forest")

    # 11. Graceful alpha validation & NULL-safe default + progress callback
    session$setInputs(alpha = NULL)
    expect_equal(spec()$alpha, 0.05)
    session$setInputs(alpha = 0)
    expect_error(spec(), "Step 3 -> Plan & Check")
    expect_no_error(session$setInputs(run = 12))
    session$setInputs(alpha = 0.05)
    expect_equal(spec()$alpha, 0.05)
  }))

  # Progress callback fires for every condition in run_simulation_study()
  ticks <- 0L
  withr::local_options(list(mcsimr.progress_callback = function(done, total, stage, condition) {
    if (identical(stage, "done")) ticks <<- ticks + 1L
  }))
  st_cb <- run_simulation_study(ols_sim_spec(n = c(30, 50), reps = 2, betas = c(0.3, 0)))
  expect_identical(ticks, 2L)
  expect_s3_class(st_cb, "mcsimr_study")
})
