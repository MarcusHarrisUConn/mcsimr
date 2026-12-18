library(shiny)
library(bslib)
library(mcsimr)

source("helpers.R", local = TRUE)
source("styles.R", local = TRUE)
source("ui_panels.R", local = TRUE)

app_output_dir <- getOption(
  "mcsimr.app_output_dir",
  file.path(normalizePath(tempdir(), winslash = "/"), "mcsimr")
)

default_custom_preset <- custom_model_preset("reliability_alpha_omega")
family_catalog <- model_family_catalog()
domain_catalog <- model_domain_catalog()

ui <- page_sidebar(
  title = "mcsimr: Monte Carlo Simulation Workbench",
  theme = bs_theme(version = 5, preset = "flatly", primary = "#7A0610") |>
    bs_add_rules(app_css),
  tags$head(tags$script(HTML(app_script))),
  sidebar = sidebar(
    width = 290,
    tags$div(
      class = "theme-toggle-bar",
      input_switch("theme_dark", "Dark mode", value = FALSE)
    ),
    uiOutput("sidebar_snapshot"),
    actionButton("run", "Run Full Simulation", class = "btn-mc-primary w-100 mb-2"),
    actionButton("run_pilot", "Quick Pilot (20 reps)", class = "btn-mc-secondary w-100 mb-2"),
    uiOutput("sidebar_stop_ui"),
    tags$div(
      class = "parallel-toggle-card",
      input_switch("use_parallel", "Parallel workers", value = available_cores() > 1L),
      tags$div(class = "parallel-card-note", textOutput("parallel_status", inline = TRUE))
    ),
    accordion(
      id = "sidebar_acc",
      open = FALSE,
      accordion_panel(
        "Run settings",
        numericInput("seed", "Base random seed", value = 20260608, min = 1, step = 1),
        conditionalPanel(
          "input.use_parallel",
          numericInput("workers", "Worker count (defaults to N - 1 cores)", value = max(1L, available_cores()), min = 1, max = max(1L, available_cores(reserve = 0)), step = 1)
        ),
        checkboxInput("resume_checkpoints", "Resume interrupted run from saved checkpoints", value = FALSE),
        textInput("checkpoint_dir", "Checkpoint directory", file.path(app_output_dir, "checkpoints", "run")),
        selectInput("readiness_mode", "Readiness standard", choices = c("Teaching / Pilot" = "teaching", "Publication / Dissertation" = "publication"), selected = "teaching")
      ),
      accordion_panel(
        "Optional CRAN packages",
        uiOutput("sidebar_pkg_ui")
      ),
      accordion_panel(
        "Study notes & rationale",
        textInput("study_name", "Study title", family_catalog$sem$study_name),
        textAreaInput("research_question", "Research question", family_catalog$sem$research_question, rows = 2),
        textAreaInput("design_rationale", "Design rationale", default_design_rationale("sem"), rows = 2),
        textAreaInput("metric_rationale", "Metric rationale", default_metric_rationale("sem"), rows = 2),
        textAreaInput("interpretation_plan", "Interpretation plan", default_interpretation_plan("sem"), rows = 2)
      )
    )
  ),
  uiOutput("live_run_banner"),
  navset_tab(
    id = "main_tabs",
    nav_panel("Overview", value = "overview", ui_step_0_overview()),
    nav_panel("1. Data & Models", value = "step1", ui_step_1_model(default_custom_preset)),
    nav_panel("2. Study Conditions", value = "step2", ui_step_2_conditions()),
    nav_panel("3. Plan & Check", value = "step3", ui_step_3_plan()),
    nav_panel("4. Results & Plots", value = "step4", ui_step_4_results()),
    nav_panel("5. Export", value = "step5", ui_step_5_export(app_output_dir))
  )
)

server <- function(input, output, session) {
  active_family <- reactiveVal("sem")
  active_domain <- reactiveVal("latent")
  domain_last_family <- reactiveVal(list(
    latent = "sem",
    regression = "ols",
    multilevel_class = "mlm_r2",
    custom = "custom_code"
  ))
  study <- reactiveVal(NULL)
  manifest <- reactiveVal(data.frame())
  export_status <- reactiveVal("No Quarto project exported yet.")
  exported_path <- reactiveVal(NULL)

  # Unlimited Step 1 correlated residuals, Step 2 parameter rules, and competing SEM models
  sem_step1_cr <- reactiveVal(data.frame(
    var_a = character(),
    var_b = character(),
    value = numeric(),
    omit_in_fitted = logical(),
    stringsAsFactors = FALSE
  ))
  sem_param_rules <- reactiveVal(list(
    list(
      type = "all_loadings",
      values = c(0.50, 0.70, 0.85),
      auto_resid = TRUE,
      group = ""
    )
  ))
  sem_competing_models <- reactiveVal(character())
  cmp_struct_paths <- reactiveVal(character())
  cmp_extra_cr <- reactiveVal(character())
  cmp_overrides <- reactiveVal(data.frame(
    param_expr = character(),
    action = character(),
    value = character(),
    stringsAsFactors = FALSE
  ))
  sem_preset_pending <- reactiveVal(FALSE)
  sem_preset_syntax <- reactiveVal(NULL)

  output$active_family <- reactive(active_family())
  outputOptions(output, "active_family", suspendWhenHidden = FALSE)

  output$has_study <- reactive(!is.null(study()))
  outputOptions(output, "has_study", suspendWhenHidden = FALSE)

  output$has_classification <- reactive(is_classification_study(study()))
  outputOptions(output, "has_classification", suspendWhenHidden = FALSE)

  pkg_refresh <- reactiveVal(0L)

  install_missing_packages_ui <- function(target_pkgs, label = "optional CRAN packages") {
    tbl <- mcsimr_optional_packages("all")
    target_pkgs <- intersect(as.character(target_pkgs), tbl$package)
    miss <- target_pkgs[!vapply(target_pkgs, requireNamespace, logical(1L), quietly = TRUE)]
    if (!length(miss)) {
      showNotification("All requested optional CRAN packages are already installed.", type = "message", duration = 4)
      pkg_refresh(pkg_refresh() + 1L)
      return(invisible(NULL))
    }
    tryCatch({
      withProgress(
        message = paste0("Downloading & installing ", label, "..."),
        detail = paste0("Installing from CRAN: ", paste(miss, collapse = ", ")),
        value = 0.25,
        {
          install_mcsimr_extras(packages = miss, quiet = TRUE)
          setProgress(value = 1, detail = "Verifying installed packages...")
        }
      )
      pkg_refresh(pkg_refresh() + 1L)
      still_miss <- miss[!vapply(miss, requireNamespace, logical(1L), quietly = TRUE)]
      if (!length(still_miss)) {
        showNotification(
          paste0("Installed cleanly from CRAN: ", paste(miss, collapse = ", "), "."),
          type = "message",
          duration = 6
        )
      } else {
        showNotification(
          paste0("Could not complete installation for: ", paste(still_miss, collapse = ", "), ". Check your internet connection or R console."),
          type = "error",
          duration = 10
        )
      }
    }, error = function(e) {
      showNotification(paste0("Package installation error: ", conditionMessage(e)), type = "error", duration = 10)
    })
  }

  output$mix_pkg_status_ui <- renderUI({
    pkg_refresh()
    pkgs <- c("rpart", "partykit", "evtree", "fastcluster")
    avail <- vapply(pkgs, requireNamespace, logical(1L), quietly = TRUE)
    have <- pkgs[avail]
    miss <- pkgs[!avail]
    tags$div(
      class = "param-preview-box",
      style = "margin-top: 0.35rem;",
      tags$div(
        tags$strong("CRAN packages detected on this computer: "),
        if (length(have)) paste0(paste(have, collapse = " \u2714, "), " \u2714") else "none"
      ),
      if (length(miss)) {
        tagList(
          tags$div(
            style = "margin-top: 0.25rem;",
            tags$strong("Not installed (using built-in fallback until installed): "),
            paste0(paste(miss, collapse = " \u2716, "), " \u2716")
          ),
          tags$div(
            style = "margin-top: 0.45rem;",
            actionButton(
              "install_mix_pkgs_btn",
              paste0("Download & Install Missing (", paste(miss, collapse = ", "), ")"),
              class = "btn-mc-primary btn-sm"
            )
          )
        )
      } else {
        tags$div(
          class = "status-pill-ok",
          style = "margin-top: 0.4rem; margin-bottom: 0; padding: 0.35rem 0.6rem; font-size: 0.80rem;",
          "All 4 paper-faithful CRAN classification packages are installed and active."
        )
      }
    )
  })
  outputOptions(output, "mix_pkg_status_ui", suspendWhenHidden = FALSE)

  output$sidebar_pkg_ui <- renderUI({
    pkg_refresh()
    tbl <- mcsimr_optional_packages("all")
    n_tot <- nrow(tbl)
    n_have <- sum(tbl$installed)
    miss <- tbl$package[!tbl$installed]
    tagList(
      tags$div(
        style = "font-size: 0.82rem; margin-bottom: 0.45rem;",
        tags$strong(paste0(n_have, " of ", n_tot, " suite CRAN packages installed."))
      ),
      if (length(miss)) {
        tagList(
          tags$p(
            class = "text-muted",
            style = "font-size: 0.78rem; margin-bottom: 0.5rem;",
            paste0("Missing: ", paste(miss, collapse = ", "))
          ),
          actionButton(
            "install_sidebar_pkgs_btn",
            paste0("Install ", length(miss), " missing package(s)"),
            class = "btn-mc-primary btn-sm w-100"
          )
        )
      } else {
        tags$div(
          class = "status-pill-ok",
          style = "margin-bottom: 0; padding: 0.4rem 0.65rem; font-size: 0.80rem;",
          "All optional suite CRAN packages installed."
        )
      }
    )
  })
  outputOptions(output, "sidebar_pkg_ui", suspendWhenHidden = FALSE)

  output$overview_pkg_ui <- renderUI({
    pkg_refresh()
    tbl <- mcsimr_optional_packages("all")
    miss <- tbl$package[!tbl$installed]
    rows_ui <- lapply(seq_len(nrow(tbl)), function(i) {
      r <- tbl[i, , drop = FALSE]
      tags$tr(
        tags$td(tags$code(r$package)),
        tags$td(r$group),
        tags$td(if (isTRUE(r$installed)) paste0("\u2714 ", r$version) else "\u2716 Not installed"),
        tags$td(r$purpose)
      )
    })
    tagList(
      tags$p(
        class = "text-muted",
        style = "font-size: 0.84rem; margin-bottom: 0.65rem;",
        "Core mcsimr simulations run out of the box with zero extra installs. Install any missing optional CRAN packages below with one click (or run ",
        tags$code("mcsimr::install_mcsimr_extras()"),
        " in R) to enable every full CRAN engine across the entire suite."
      ),
      if (length(miss)) {
        tags$div(
          class = "mb-2",
          actionButton(
            "install_all_pkgs_btn",
            paste0("Download & Install All Missing Suite Packages (", paste(miss, collapse = ", "), ")"),
            class = "btn-mc-primary btn-sm"
          )
        )
      } else {
        tags$div(class = "status-pill-ok", "All 14 optional CRAN packages across the full mcsimr suite are installed.")
      },
      tags$div(
        class = "scroll-table",
        tags$table(
          class = "table table-striped table-bordered",
          tags$thead(tags$tr(tags$th("Package"), tags$th("Group"), tags$th("Status"), tags$th("What it unlocks"))),
          tags$tbody(rows_ui)
        )
      )
    )
  })

  observeEvent(input$install_mix_pkgs_btn, {
    install_missing_packages_ui(c("rpart", "partykit", "evtree", "fastcluster"), label = "classification CRAN packages")
  })
  observeEvent(input$install_sidebar_pkgs_btn, {
    install_missing_packages_ui(mcsimr_optional_packages("all")$package, label = "missing suite CRAN packages")
  })
  observeEvent(input$install_all_pkgs_btn, {
    install_missing_packages_ui(mcsimr_optional_packages("all")$package, label = "missing suite CRAN packages")
  })

  active_engine <- reactive({
    family_catalog[[active_family()]]$engine
  })

  # ---- 2-Level Model Picker: 4 Clean Domain Cards + Inline Sub-Model Pills ----
  output$domain_cards_ui <- renderUI({
    cur_dom <- active_domain()
    cards <- lapply(names(domain_catalog), function(did) {
      d <- domain_catalog[[did]]
      cls <- paste("domain-card", if (identical(cur_dom, did)) "active" else "")
      actionLink(
        inputId = paste0("select_domain_", did),
        class = cls,
        label = tagList(
          tags$div(
            class = "domain-card-top",
            tags$span(class = "domain-card-title", d$title),
            tags$span(class = "domain-card-badge", d$badge)
          ),
          tags$div(class = "domain-card-desc", d$desc)
        )
      )
    })
    tags$div(class = "domain-grid", cards)
  })
  outputOptions(output, "domain_cards_ui", suspendWhenHidden = FALSE)

  output$submodel_pills_ui <- renderUI({
    dom <- domain_catalog[[active_domain()]]
    cur_fam <- active_family()
    info <- family_catalog[[cur_fam]]
    if (length(dom$members) <= 1L) {
      return(tags$div(
        class = "submodel-strip",
        tags$div(class = "submodel-hint", style = "margin-top:0;", info$tagline)
      ))
    }
    pills <- lapply(dom$members, function(fid) {
      finfo <- family_catalog[[fid]]
      cls <- paste("submodel-pill", if (identical(cur_fam, fid)) "active" else "")
      actionLink(
        inputId = paste0("select_family_", fid),
        class = cls,
        label = finfo$short_title
      )
    })
    tags$div(
      class = "submodel-strip",
      tags$div(class = "submodel-label", paste0("Model inside ", dom$title)),
      tags$div(class = "submodel-pills", pills),
      tags$div(class = "submodel-hint", info$tagline)
    )
  })
  outputOptions(output, "submodel_pills_ui", suspendWhenHidden = FALSE)

  switch_family <- function(fid) {
    if (!fid %in% names(family_catalog)) return(invisible(NULL))
    prev <- active_family()
    active_family(fid)
    did <- domain_for_family(fid)
    active_domain(did)
    last_map <- domain_last_family()
    last_map[[did]] <- fid
    domain_last_family(last_map)

    info <- family_catalog[[fid]]
    prev_info <- family_catalog[[prev]]
    eng <- info$engine
    prev_eng <- prev_info$engine

    # Harris & McCoach (2025) uses a single large pseudo-population (reps = 1, N = 100,000)
    if (identical(fid, "mixture_vs_ml") && !identical(prev, "mixture_vs_ml")) {
      if (!identical(input$mix_paradigm, "repeated")) {
        updateNumericInput(session, "reps", value = 1L)
      }
    } else if (identical(prev, "mixture_vs_ml") && !identical(fid, "mixture_vs_ml")) {
      cur_r <- suppressWarnings(as.integer(input$reps)[1L])
      if (is.finite(cur_r) && cur_r == 1L) {
        updateNumericInput(session, "reps", value = 100L)
      }
    }

    if (identical(trimws(input$study_name), prev_info$study_name)) {
      updateTextInput(session, "study_name", value = info$study_name)
    }
    if (identical(trimws(input$research_question), prev_info$research_question)) {
      updateTextAreaInput(session, "research_question", value = info$research_question)
    }
    if (!identical(eng, prev_eng)) {
      if (identical(trimws(input$design_rationale), default_design_rationale(prev_eng))) {
        updateTextAreaInput(session, "design_rationale", value = default_design_rationale(eng))
      }
      if (identical(trimws(input$metric_rationale), default_metric_rationale(prev_eng))) {
        updateTextAreaInput(session, "metric_rationale", value = default_metric_rationale(eng))
      }
      if (identical(trimws(input$interpretation_plan), default_interpretation_plan(prev_eng))) {
        updateTextAreaInput(session, "interpretation_plan", value = default_interpretation_plan(eng))
      }
      cat_metrics <- metric_catalog(eng)$metric
      sel_m <- if (identical(fid, "mixture_vs_ml")) {
        c("mean_estimate", "convergence_rate", "mean_runtime_sec")
      } else {
        default_metrics(eng)
      }
      updateSelectizeInput(session, "selected_metrics", choices = cat_metrics, selected = sel_m)
    } else if (identical(fid, "mixture_vs_ml")) {
      updateSelectizeInput(
        session, "selected_metrics",
        selected = c("mean_estimate", "convergence_rate", "mean_runtime_sec")
      )
    }
  }

  for (did in names(domain_catalog)) {
    local({
      d_id <- did
      observeEvent(input[[paste0("select_domain_", d_id)]], {
        target_fam <- domain_last_family()[[d_id]]
        if (is.null(target_fam) || !(target_fam %in% names(family_catalog))) {
          target_fam <- domain_catalog[[d_id]]$default_member
        }
        switch_family(target_fam)
      }, ignoreInit = TRUE)
    })
  }

  for (fid in names(family_catalog)) {
    local({
      id <- fid
      observeEvent(input[[paste0("select_family_", id)]], {
        switch_family(id)
      }, ignoreInit = TRUE)
    })
  }

  observeEvent(input$mix_paradigm, {
    if (!identical(active_family(), "mixture_vs_ml")) return()
    if (identical(input$mix_paradigm, "single_pop")) {
      updateNumericInput(session, "reps", value = 1L)
      pn <- if (is.null(input$mix_pop_n)) "100000" else input$mix_pop_n
      if (!identical(pn, "custom")) updateTextInput(session, "mix_n", value = pn)
    } else {
      cur_r <- suppressWarnings(as.integer(input$reps)[1L])
      if (!is.finite(cur_r) || cur_r <= 1L) updateNumericInput(session, "reps", value = 20L)
      cur_n <- parse_numeric(input$mix_n)
      if (length(cur_n) == 1L && is.finite(cur_n) && cur_n >= 50000) {
        updateTextInput(session, "mix_n", value = "1000")
      }
    }
  }, ignoreInit = TRUE)

  observeEvent(input$mix_pop_n, {
    if (!identical(active_family(), "mixture_vs_ml")) return()
    if (identical(input$mix_paradigm, "single_pop") && !identical(input$mix_pop_n, "custom")) {
      updateTextInput(session, "mix_n", value = input$mix_pop_n)
    }
  }, ignoreInit = TRUE)

  output$step1_card_title <- renderText({
    paste0(family_catalog[[active_family()]]$title, ": model structure")
  })

  # ---- Step-to-step navigation buttons ----
  observeEvent(input$goto_step1_from_overview, nav_select("main_tabs", "step1", session = session))
  observeEvent(input$goto_step1_footer, nav_select("main_tabs", "step1", session = session))
  observeEvent(input$goto_step2, nav_select("main_tabs", "step2", session = session))
  observeEvent(input$back_to_step1, nav_select("main_tabs", "step1", session = session))
  observeEvent(input$goto_step3, nav_select("main_tabs", "step3", session = session))
  observeEvent(input$back_to_step2, nav_select("main_tabs", "step2", session = session))
  observeEvent(input$goto_step4, nav_select("main_tabs", "step4", session = session))
  observeEvent(input$back_to_step3, nav_select("main_tabs", "step3", session = session))
  observeEvent(input$goto_step5, nav_select("main_tabs", "step5", session = session))
  observeEvent(input$back_to_step4, nav_select("main_tabs", "step4", session = session))
  observeEvent(input$goto_step1_compare, {
    updateCheckboxInput(session, "sem_compare_models", value = TRUE)
    nav_select("main_tabs", "step1", session = session)
  })
  observeEvent(input$goto_step1_edit_models, {
    nav_select("main_tabs", "step1", session = session)
  })

  # ---- Per-factor SEM indicators & base loadings UI + Visual/Covariance DGM reactive ----
  output$sem_per_factor_ui <- renderUI({
    nf <- suppressWarnings(as.integer(if (is.null(input$sem_n_factors)) 1L else input$sem_n_factors)[1L])
    if (!is.finite(nf) || nf < 1L) nf <- 1L
    nf <- min(6L, nf)
    facs <- if (nf == 1L) "f" else paste0("f", seq_len(nf))
    def_loads_bank <- c(
      "0.70, 0.75, 0.80, 0.65",
      "0.65, 0.70, 0.75, 0.80",
      "0.80, 0.75, 0.70, 0.60",
      "0.70, 0.70, 0.75, 0.75",
      "0.60, 0.70, 0.80, 0.70",
      "0.75, 0.75, 0.70, 0.65"
    )
    rows <- lapply(seq_len(nf), function(k) {
      cur_ni <- isolate(input[[paste0("sem_fac_ni_", k)]])
      if (is.null(cur_ni) || !is.finite(cur_ni)) cur_ni <- 4L
      cur_ld <- isolate(input[[paste0("sem_fac_loads_", k)]])
      if (is.null(cur_ld) || !nzchar(trimws(cur_ld))) cur_ld <- def_loads_bank[[k]]
      tags$div(
        class = "factor-row-card",
        tags$span(class = "factor-row-badge", paste0("Factor ", facs[[k]])),
        layout_columns(
          col_widths = c(4, 8),
          numericInput(
            paste0("sem_fac_ni_", k),
            "# Indicators",
            value = as.integer(cur_ni), min = 3L, max = 10L, step = 1L
          ),
          textInput(
            paste0("sem_fac_loads_", k),
            paste0("Base loadings for ", facs[[k]], " (1 value or per item)"),
            value = cur_ld
          )
        )
      )
    })
    tagList(rows)
  })
  outputOptions(output, "sem_per_factor_ui", suspendWhenHidden = FALSE)

  visual_sem <- reactive({
    src <- if (is.null(input$sem_dgm_source)) "latent" else input$sem_dgm_source
    if (identical(src, "cov_matrix")) {
      pat <- if (is.null(input$sem_cov_pattern)) "equicorr" else input$sem_cov_pattern
      means_in <- if (identical(pat, "custom")) {
        if (is.null(input$sem_cov_custom_means)) "0" else input$sem_cov_custom_means
      } else {
        if (is.null(input$sem_cov_means)) "0" else input$sem_cov_means
      }
      return(build_cov_matrix_dgm_syntax(
        n_vars = if (is.null(input$sem_cov_p)) 4L else input$sem_cov_p,
        pattern = pat,
        r_val = if (is.null(input$sem_cov_r)) 0.45 else input$sem_cov_r,
        r_between = if (is.null(input$sem_cov_r_between)) 0.15 else input$sem_cov_r_between,
        sds = if (is.null(input$sem_cov_sds)) "1" else input$sem_cov_sds,
        means = means_in,
        custom_mat = if (identical(pat, "custom")) input$sem_cov_custom_mat else NULL
      ))
    }

    nf <- suppressWarnings(as.integer(if (is.null(input$sem_n_factors)) 1L else input$sem_n_factors)[1L])
    if (!is.finite(nf) || nf < 1L) nf <- 1L
    nf <- min(6L, nf)
    ni_vec <- vapply(seq_len(nf), function(k) {
      v <- suppressWarnings(as.integer(input[[paste0("sem_fac_ni_", k)]])[1L])
      if (is.null(v) || !is.finite(v) || v < 3L) 4L else min(10L, v)
    }, integer(1L))
    def_loads_bank <- c(
      "0.70, 0.75, 0.80, 0.65",
      "0.65, 0.70, 0.75, 0.80",
      "0.80, 0.75, 0.70, 0.60",
      "0.70, 0.70, 0.75, 0.75",
      "0.60, 0.70, 0.80, 0.70",
      "0.75, 0.75, 0.70, 0.65"
    )
    loads_list <- lapply(seq_len(nf), function(k) {
      raw_s <- input[[paste0("sem_fac_loads_", k)]]
      if (is.null(raw_s) || !nzchar(trimws(raw_s))) raw_s <- def_loads_bank[[k]]
      v <- parse_numeric(raw_s)
      v <- v[is.finite(v)]
      if (!length(v)) 0.70 else v
    })
    build_visual_sem_syntax(
      n_factors = nf,
      indicators_per_factor = ni_vec,
      loading_values = loads_list[[1L]],
      loadings_by_factor = loads_list,
      residual_mode = if (is.null(input$sem_resid_mode)) "auto" else input$sem_resid_mode,
      custom_residual_var = if (is.null(input$sem_custom_resid_var)) 0.50 else input$sem_custom_resid_var,
      factor_corr = if (is.null(input$sem_factor_corr)) 0.40 else input$sem_factor_corr,
      structural_paths = if (is.null(input$sem_struct_paths)) "" else input$sem_struct_paths,
      std_lv = !identical(input$sem_ident, "marker"),
      corr_resid_df = sem_step1_cr()
    )
  })

  effective_sem_syntax <- reactive({
    if (isTRUE(sem_preset_pending()) && !is.null(sem_preset_syntax())) {
      return(sem_preset_syntax())
    }
    if (isTRUE(input$sem_manual_syntax)) {
      list(
        population_model = as.character(input$population_model)[1L],
        fitted_model = as.character(input$fitted_model)[1L]
      )
    } else {
      v <- visual_sem()
      list(population_model = v$population_model, fitted_model = v$fitted_model)
    }
  })

  observe({
    if (!isTRUE(input$sem_manual_syntax) && !isTRUE(sem_preset_pending())) {
      v <- tryCatch(visual_sem(), error = function(e) NULL)
      if (is.null(v)) return()
      updateTextAreaInput(session, "population_model", value = v$population_model)
      updateTextAreaInput(session, "fitted_model", value = v$fitted_model)
      inds <- v$indicators
      if (length(inds) >= 2L) {
        sel_a <- if (!is.null(input$sem_cr_a) && input$sem_cr_a %in% inds) input$sem_cr_a else inds[[1L]]
        sel_b <- if (!is.null(input$sem_cr_b) && input$sem_cr_b %in% inds && !identical(input$sem_cr_b, sel_a)) input$sem_cr_b else inds[[min(2L, length(inds))]]
        updateSelectInput(session, "sem_cr_a", choices = inds, selected = sel_a)
        updateSelectInput(session, "sem_cr_b", choices = inds, selected = sel_b)
      }
    }
  })

  observeEvent(list(input$sem_manual_syntax, input$population_model), {
    if (isTRUE(sem_preset_pending()) && !is.null(sem_preset_syntax())) {
      if (isTRUE(input$sem_manual_syntax) &&
          identical(trimws(as.character(input$population_model)[1L]), trimws(sem_preset_syntax()$population_model))) {
        sem_preset_pending(FALSE)
      }
    }
  }, ignoreInit = TRUE)

  observeEvent(input$sem_manual_syntax, {
    if (!isTRUE(input$sem_manual_syntax)) {
      sem_preset_pending(FALSE)
      sem_preset_syntax(NULL)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$add_sem_cr, {
    va <- as.character(input$sem_cr_a)[1L]
    vb <- as.character(input$sem_cr_b)[1L]
    cval <- suppressWarnings(as.numeric(input$sem_cr_val)[1L])
    if (is.null(va) || is.null(vb) || identical(va, vb)) {
      showNotification("Pick two different indicators for a correlated residual pair.", type = "error")
      return()
    }
    if (!is.finite(cval) || abs(cval) >= 0.99) {
      showNotification("Enter a valid residual covariance between -0.95 and 0.95.", type = "error")
      return()
    }
    cur <- sem_step1_cr()
    key_new <- paste(sort(c(va, vb)), collapse = "~~")
    if (nrow(cur)) {
      keys_old <- vapply(seq_len(nrow(cur)), function(i) paste(sort(c(cur$var_a[[i]], cur$var_b[[i]])), collapse = "~~"), character(1L))
      cur <- cur[keys_old != key_new, , drop = FALSE]
    }
    row_new <- data.frame(
      var_a = va,
      var_b = vb,
      value = cval,
      omit_in_fitted = isTRUE(input$sem_cr_omit),
      stringsAsFactors = FALSE
    )
    sem_step1_cr(rbind(cur, row_new))
  })

  observeEvent(input$remove_sem_cr, {
    cur <- sem_step1_cr()
    if (nrow(cur)) sem_step1_cr(cur[-nrow(cur), , drop = FALSE])
  })

  observeEvent(input$clear_sem_cr, {
    sem_step1_cr(data.frame(
      var_a = character(), var_b = character(),
      value = numeric(), omit_in_fitted = logical(),
      stringsAsFactors = FALSE
    ))
  })

  output$sem_step1_cr_table <- renderTable({
    cur <- sem_step1_cr()
    if (!nrow(cur)) {
      return(data.frame(
        Pair = "None",
        Covariance = "-",
        `Baseline fitted model` = "No correlated residuals added yet",
        check.names = FALSE,
        stringsAsFactors = FALSE
      ))
    }
    data.frame(
      Pair = paste(cur$var_a, "~~", cur$var_b),
      Covariance = format(cur$value, trim = TRUE),
      `Baseline fitted model` = ifelse(cur$omit_in_fitted, "Omitted (misspecified)", "Estimated"),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE)

  sem_parsed_params <- reactive({
    syn <- tryCatch(effective_sem_syntax(), error = function(e) NULL)
    if (is.null(syn) || !nzchar(trimws(syn$population_model))) return(NULL)
    tryCatch(sem_model_parameters(syn$population_model), error = function(e) NULL)
  })

  observe({
    pars <- sem_parsed_params()
    if (is.null(pars) || !nrow(pars)) return()
    latents <- unique(pars$lhs[pars$op == "=~"])
    if (length(latents)) {
      sel_fac <- if (!is.null(input$sem_rule_factor) && input$sem_rule_factor %in% latents) input$sem_rule_factor else latents[[1L]]
      updateSelectInput(session, "sem_rule_factor", choices = latents, selected = sel_fac)
    }

    load_rows <- pars[pars$op == "=~", , drop = FALSE]
    if (identical(input$sem_ident, "marker") && nrow(load_rows) > 1L) {
      free_l <- load_rows[is.na(load_rows$value) | abs(load_rows$value - 1) > 1e-8, , drop = FALSE]
      if (nrow(free_l)) load_rows <- free_l
    }
    if (nrow(load_rows)) {
      l_vals <- load_rows$label
      l_disp <- paste0(load_rows$label, ifelse(is.na(load_rows$value), "", paste0(" (base: ", format(round(load_rows$value, 2), trim = TRUE), ")")))
      l_choices <- stats::setNames(l_vals, l_disp)
      cur_l <- intersect(as.character(input$sem_rule_loadings), l_vals)
      sel_l <- if (length(cur_l)) cur_l else l_vals[[min(2L, length(l_vals))]]
      updateSelectizeInput(session, "sem_rule_loadings", choices = l_choices, selected = sel_l)
    }

    obs_res <- pars[pars$op == "~~" & pars$lhs == pars$rhs & !(pars$lhs %in% latents), , drop = FALSE]
    if (nrow(obs_res)) {
      e_vals <- obs_res$label
      e_disp <- paste0(obs_res$label, ifelse(is.na(obs_res$value), "", paste0(" (base: ", format(round(obs_res$value, 2), trim = TRUE), ")")))
      e_choices <- stats::setNames(e_vals, e_disp)
      cur_e <- intersect(as.character(input$sem_rule_errors), e_vals)
      sel_e <- if (length(cur_e)) cur_e else e_vals[[length(e_vals)]]
      updateSelectizeInput(session, "sem_rule_errors", choices = e_choices, selected = sel_e)
      inds <- obs_res$lhs
      sel_ca <- if (!is.null(input$sem_rule_cr_a) && input$sem_rule_cr_a %in% inds) input$sem_rule_cr_a else inds[[1L]]
      sel_cb <- if (!is.null(input$sem_rule_cr_b) && input$sem_rule_cr_b %in% inds && !identical(input$sem_rule_cr_b, sel_ca)) input$sem_rule_cr_b else inds[[min(2L, length(inds))]]
      updateSelectInput(session, "sem_rule_cr_a", choices = inds, selected = sel_ca)
      updateSelectInput(session, "sem_rule_cr_b", choices = inds, selected = sel_cb)
      sel_xa <- if (!is.null(input$cmp_extra_cr_a) && input$cmp_extra_cr_a %in% inds) input$cmp_extra_cr_a else inds[[1L]]
      sel_xb <- if (!is.null(input$cmp_extra_cr_b) && input$cmp_extra_cr_b %in% inds && !identical(input$cmp_extra_cr_b, sel_xa)) input$cmp_extra_cr_b else inds[[min(2L, length(inds))]]
      updateSelectInput(session, "cmp_extra_cr_a", choices = inds, selected = sel_xa)
      updateSelectInput(session, "cmp_extra_cr_b", choices = inds, selected = sel_xb)
    }
  })

  # ---- Step 2 plain-English manipulated parameter builder ----
  sem_active_rule_type <- reactive({
    kind <- if (is.null(input$sem_param_kind)) "loadings" else input$sem_param_kind
    scope <- if (is.null(input$sem_param_scope)) "all" else input$sem_param_scope
    if (identical(kind, "loadings")) {
      switch(scope, all = "all_loadings", factor = "factor_loadings", "sel_loadings")
    } else if (identical(kind, "errors")) {
      switch(scope, all = "all_errors", factor = "factor_errors", "sel_errors")
    } else if (identical(kind, "corr_resid")) {
      "corr_resid"
    } else {
      "other_param"
    }
  })

  observeEvent(input$sem_param_kind, {
    def_vals <- switch(
      input$sem_param_kind,
      loadings = "0.50, 0.70, 0.85",
      errors = "0.25, 0.51, 0.75",
      corr_resid = "0, 0.25",
      other_param = "0.20, 0.50",
      "0.50, 0.70"
    )
    updateTextInput(session, "sem_rule_vals", value = def_vals)
  }, ignoreInit = TRUE)

  output$sem_param_preview_ui <- renderUI({
    pars <- sem_parsed_params()
    if (is.null(pars) || !nrow(pars)) return(NULL)
    rtype <- sem_active_rule_type()
    latents <- unique(pars$lhs[pars$op == "=~"])
    obs_res <- pars[pars$op == "~~" & pars$lhs == pars$rhs & !(pars$lhs %in% latents), , drop = FALSE]
    load_rows <- pars[pars$op == "=~", , drop = FALSE]
    if (identical(input$sem_ident, "marker") && nrow(load_rows) > 1L) {
      free_l <- load_rows[is.na(load_rows$value) | abs(load_rows$value - 1) > 1e-8, , drop = FALSE]
      if (nrow(free_l)) load_rows <- free_l
    }

    target_lbls <- character()
    note <- ""
    if (identical(rtype, "all_loadings")) {
      target_lbls <- load_rows$label
      note <- "All loadings move together as 1 factor."
    } else if (identical(rtype, "factor_loadings")) {
      fac <- input$sem_rule_factor
      target_lbls <- load_rows$label[load_rows$lhs == fac]
      note <- paste0("All loadings on ", fac, " move together as 1 factor.")
    } else if (identical(rtype, "sel_loadings")) {
      target_lbls <- as.character(input$sem_rule_loadings)
    } else if (identical(rtype, "all_errors")) {
      target_lbls <- obs_res$label
      note <- "All indicator residual variances move together as 1 factor."
    } else if (identical(rtype, "factor_errors")) {
      fac <- input$sem_rule_factor
      fac_inds <- unique(pars$rhs[pars$op == "=~" & pars$lhs == fac])
      target_lbls <- obs_res$label[obs_res$lhs %in% fac_inds]
      note <- paste0("All measurement errors on ", fac, " move together as 1 factor.")
    } else if (identical(rtype, "sel_errors")) {
      target_lbls <- as.character(input$sem_rule_errors)
    } else if (identical(rtype, "corr_resid")) {
      if (!is.null(input$sem_rule_cr_a) && !is.null(input$sem_rule_cr_b)) {
        target_lbls <- paste(input$sem_rule_cr_a, "~~", input$sem_rule_cr_b)
      }
      note <- if (isTRUE(input$sem_rule_cr_omit)) "Varied in population; omitted from baseline fitted model." else "Varied in population and estimated in baseline fitted model."
    } else if (identical(rtype, "other_param") && !is.null(input$sem_extra_param_sel)) {
      target_lbls <- gsub("|", " ", input$sem_extra_param_sel, fixed = TRUE)
    }

    if (!length(target_lbls)) {
      return(tags$div(class = "param-preview-box", tags$strong("Select at least one parameter above.")))
    }
    shown <- if (length(target_lbls) > 8L) {
      c(utils::head(target_lbls, 7L), paste0("... (+", length(target_lbls) - 7L, " more)"))
    } else {
      target_lbls
    }
    tags$div(
      class = "param-preview-box",
      tags$strong(paste0("Will vary ", length(target_lbls), " parameter", if (length(target_lbls) == 1L) ": " else "s: ")),
      tagList(lapply(seq_along(shown), function(i) {
        if (i > 1L) tagList(", ", tags$code(shown[[i]])) else tags$code(shown[[i]])
      })),
      if (nzchar(note)) tagList(tags$br(), tags$span(class = "text-muted", note)) else NULL
    )
  })
  outputOptions(output, "sem_param_preview_ui", suspendWhenHidden = FALSE)

  sem_selected_params <- reactive({
    rtype <- sem_active_rule_type()
    if (identical(rtype, "sel_loadings")) {
      as.character(input$sem_rule_loadings)
    } else if (identical(rtype, "sel_errors")) {
      as.character(input$sem_rule_errors)
    } else {
      character()
    }
  })

  output$sem_vals_mode_ui <- renderUI({
    picked <- sem_selected_params()
    if (length(picked) < 2L) return(NULL)
    cur_mode <- if (!is.null(input$sem_vals_mode) && input$sem_vals_mode %in% c("shared", "per_param")) input$sem_vals_mode else "shared"
    radioButtons(
      "sem_vals_mode",
      "3. How do you want to enter values for these selected parameters?",
      choices = c(
        "Use the same values for every selected parameter" = "shared",
        "Set custom values for each selected parameter" = "per_param"
      ),
      selected = cur_mode,
      inline = TRUE
    )
  })
  outputOptions(output, "sem_vals_mode_ui", suspendWhenHidden = FALSE)

  output$sem_per_param_vals_ui <- renderUI({
    picked <- sem_selected_params()
    if (length(picked) < 2L || !identical(input$sem_vals_mode, "per_param")) return(NULL)
    rtype <- sem_active_rule_type()
    def_bank <- if (identical(rtype, "sel_errors")) {
      c("0.25, 0.50, 0.75", "0.20, 0.45, 0.70", "0.30, 0.55, 0.80", "0.15, 0.40, 0.65")
    } else {
      c("0.40, 0.60, 0.80", "0.55, 0.70, 0.85", "0.50, 0.65, 0.80", "0.45, 0.75, 0.90")
    }
    rows <- lapply(seq_along(picked), function(k) {
      cur_v <- isolate(input[[paste0("sem_pp_val_", k)]])
      if (is.null(cur_v) || !nzchar(trimws(cur_v))) {
        cur_v <- def_bank[[((k - 1L) %% length(def_bank)) + 1L]]
      }
      tags$div(
        class = "factor-row-card",
        textInput(
          paste0("sem_pp_val_", k),
          paste0("Values for ", picked[[k]], " (comma-separated)"),
          value = cur_v
        )
      )
    })
    tagList(rows)
  })
  outputOptions(output, "sem_per_param_vals_ui", suspendWhenHidden = FALSE)

  output$sem_multi_mode_ui <- renderUI({
    picked <- sem_selected_params()
    if (length(picked) < 2L) return(NULL)
    n_p <- length(picked)
    is_pp <- identical(input$sem_vals_mode, "per_param")

    if (is_pp) {
      vlist <- lapply(seq_along(picked), function(k) {
        v <- parse_numeric(input[[paste0("sem_pp_val_", k)]])
        v[is.finite(v)]
      })
      lens <- vapply(vlist, function(v) max(1L, length(v)), integer(1L))
      eq_lens <- length(unique(lens)) == 1L
      crossed_n <- prod(lens)
      coupled_lbl <- if (eq_lens) {
        paste0(
          "Pair values in order as 1 factor (\u00d7 ", lens[[1L]], " conditions): step 1 uses each parameter's 1st value, step 2 uses each parameter's 2nd value, etc."
        )
      } else {
        paste0(
          "Pair values in order as 1 factor (requires equal value counts; currently ", paste(lens, collapse = ", "), ")"
        )
      }
      crossed_lbl <- paste0(
        "Vary separately (\u00d7 ", paste(lens, collapse = " \u00d7 "), " = ", crossed_n,
        " conditions): test every combination independently across the ", n_p, " parameters"
      )
      choices <- stats::setNames(c("coupled", "crossed"), c(coupled_lbl, crossed_lbl))
      def_sel <- if (eq_lens) "coupled" else "crossed"
      sel <- if (!is.null(input$sem_multi_mode) && input$sem_multi_mode %in% c("coupled", "crossed")) {
        if (!eq_lens && identical(input$sem_multi_mode, "coupled")) "crossed" else input$sem_multi_mode
      } else def_sel
      return(radioButtons("sem_multi_mode", "How should these selected parameters vary?", choices = choices, selected = sel))
    }

    vals <- parse_numeric(input$sem_rule_vals)
    vals <- vals[is.finite(vals)]
    n_v <- max(1L, length(vals))
    ex_v1 <- if (length(vals) >= 1L) format(vals[[1L]], trim = TRUE) else "0.50"
    ex_v2 <- if (length(vals) >= 2L) format(vals[[2L]], trim = TRUE) else "0.80"
    crossed_n <- n_v^n_p
    choices <- stats::setNames(
      c("coupled", "crossed"),
      c(
        paste0("Change together as 1 factor (\u00d7 ", n_v, " conditions): all ", n_p, " selected parameters take the same value together (e.g., all = ", ex_v1, ", then all = ", ex_v2, ")"),
        paste0("Vary separately (\u00d7 ", crossed_n, " conditions): test every high/low combination independently across the ", n_p, " parameters")
      )
    )
    sel <- if (!is.null(input$sem_multi_mode) && input$sem_multi_mode %in% c("coupled", "crossed")) input$sem_multi_mode else "coupled"
    radioButtons("sem_multi_mode", "How should these selected parameters vary?", choices = choices, selected = sel)
  })
  outputOptions(output, "sem_multi_mode_ui", suspendWhenHidden = FALSE)

  observeEvent(input$add_sem_rule, {
    rtype <- sem_active_rule_type()
    picked <- sem_selected_params()
    mode_val <- if (!is.null(input$sem_multi_mode)) input$sem_multi_mode else "coupled"
    grp_txt <- trimws(if (is.null(input$sem_rule_group)) "" else input$sem_rule_group)
    is_pp <- rtype %in% c("sel_loadings", "sel_errors") && length(picked) >= 2L && identical(input$sem_vals_mode, "per_param")

    if (identical(rtype, "sel_loadings") && !length(input$sem_rule_loadings)) {
      showNotification("Select at least one factor loading.", type = "error")
      return()
    }
    if (identical(rtype, "sel_errors") && !length(input$sem_rule_errors)) {
      showNotification("Select at least one indicator residual.", type = "error")
      return()
    }
    if (identical(rtype, "corr_resid") && identical(input$sem_rule_cr_a, input$sem_rule_cr_b)) {
      showNotification("Pick two different indicators for the correlated residual pair.", type = "error")
      return()
    }
    if (identical(rtype, "other_param") && (is.null(input$sem_extra_param_sel) || !nzchar(input$sem_extra_param_sel))) {
      showNotification("Select a model parameter to vary.", type = "error")
      return()
    }

    vals_list <- NULL
    if (is_pp) {
      vals_list <- lapply(seq_along(picked), function(k) parse_numeric(input[[paste0("sem_pp_val_", k)]]))
      names(vals_list) <- picked
      for (nm in names(vals_list)) {
        vv <- vals_list[[nm]]
        if (!length(vv) || any(is.na(vv))) {
          showNotification(paste0("Enter comma-separated numeric values for ", nm, "."), type = "error")
          return()
        }
        if (identical(rtype, "sel_errors") && any(vv <= 0)) {
          showNotification(paste0("Measurement error variances for ", nm, " must be positive numbers."), type = "error")
          return()
        }
      }
      lens <- vapply(vals_list, length, integer(1L))
      if ((identical(mode_val, "coupled") || nzchar(grp_txt)) && length(unique(lens)) > 1L) {
        showNotification(
          paste0(
            "Paired/coupled parameters must have the same number of values (currently: ",
            paste(lens, collapse = ", "),
            "). Match their counts or choose 'Vary separately'."
          ),
          type = "error"
        )
        return()
      }
      vals <- vals_list[[1L]]
    } else {
      vals <- parse_numeric(input$sem_rule_vals)
      if (!length(vals) || any(is.na(vals))) {
        showNotification("Enter comma-separated numeric values to test.", type = "error")
        return()
      }
      if (rtype %in% c("all_errors", "factor_errors", "sel_errors") && any(vals <= 0)) {
        showNotification("Measurement error variances must be positive numbers.", type = "error")
        return()
      }
    }

    rule <- list(
      type = rtype,
      values = vals,
      values_list = vals_list,
      factor = input$sem_rule_factor,
      params = if (identical(rtype, "sel_loadings")) as.character(input$sem_rule_loadings) else as.character(input$sem_rule_errors),
      coupling = mode_val,
      cr_a = input$sem_rule_cr_a,
      cr_b = input$sem_rule_cr_b,
      cr_omit = isTRUE(input$sem_rule_cr_omit),
      other_key = input$sem_extra_param_sel,
      auto_resid = isTRUE(input$sem_rule_auto_resid),
      group = grp_txt
    )
    cur <- sem_param_rules()
    sem_param_rules(c(cur, list(rule)))
  })

  observeEvent(input$remove_sem_rule, {
    cur <- sem_param_rules()
    if (length(cur)) sem_param_rules(cur[-length(cur)])
  })

  observeEvent(input$clear_sem_rules, {
    sem_param_rules(list())
  })

  output$sem_param_rules_table <- renderTable({
    format_sem_param_rules_table(sem_param_rules())
  }, striped = TRUE, bordered = TRUE)
  outputOptions(output, "sem_param_rules_table", suspendWhenHidden = FALSE)

  # ---- Step 1 Part B: Visual No-Code Builder for Unlimited Competing Fitted SEM Models ----
  observeEvent(input$sem_n_factors, {
    nf <- suppressWarnings(as.integer(input$sem_n_factors)[1L])
    if (is.finite(nf) && nf >= 1L && nf <= 6L) {
      updateSelectInput(session, "cmp_n_factors", selected = nf)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$cmp_n_factors, {
    nf <- suppressWarnings(as.integer(input$cmp_n_factors)[1L])
    if (!is.finite(nf) || nf < 1L) nf <- 1L
    facs <- if (nf == 1L) "f" else paste0("f", seq_len(nf))
    if (length(facs) >= 2L) {
      updateSelectInput(session, "cmp_path_out", choices = facs, selected = facs[[2L]])
      updateSelectizeInput(session, "cmp_path_pred", choices = facs, selected = facs[[1L]])
    }
    cmp_struct_paths(character())
  })

  output$cmp_factor_ind_ui <- renderUI({
    syn <- tryCatch(effective_sem_syntax(), error = function(e) list(population_model = "", fitted_model = ""))
    pars <- sem_parsed_params()
    obs <- if (!is.null(pars) && nrow(pars)) {
      ob_l <- unique(pars$rhs[pars$op == "=~"])
      if (length(ob_l)) ob_l else unique(pars$lhs[pars$op == "~~" & pars$lhs == pars$rhs])
    } else paste0("y", 1:4)
    if (!length(obs)) obs <- paste0("y", 1:4)
    nf <- suppressWarnings(as.integer(if (is.null(input$cmp_n_factors)) 1L else input$cmp_n_factors)[1L])
    if (!is.finite(nf) || nf < 1L) nf <- 1L
    def_map <- default_factor_assignment(if (grepl("=~", syn$population_model, fixed = TRUE)) syn$population_model else syn$fitted_model, target_n_factors = nf)
    fac_names <- names(def_map)
    pickers <- lapply(seq_along(fac_names), function(k) {
      selectizeInput(
        inputId = paste0("cmp_fac_inds_", k),
        label = paste0("Factor ", fac_names[[k]], " indicators"),
        choices = obs,
        selected = def_map[[k]],
        multiple = TRUE
      )
    })
    if (length(pickers) == 1L) {
      pickers[[1L]]
    } else {
      do.call(layout_columns, c(list(col_widths = rep(6, length(pickers))), pickers))
    }
  })

  observeEvent(input$add_cmp_path, {
    out_f <- as.character(input$cmp_path_out)[1L]
    preds <- setdiff(as.character(input$cmp_path_pred), out_f)
    if (is.null(out_f) || !nzchar(out_f) || !length(preds)) {
      showNotification("Pick an outcome factor and at least one different predictor factor.", type = "error")
      return()
    }
    ln <- paste0(out_f, " ~ ", paste(preds, collapse = " + "))
    cur <- cmp_struct_paths()
    if (!ln %in% cur) cmp_struct_paths(c(cur, ln))
  })

  observeEvent(input$clear_cmp_paths, {
    cmp_struct_paths(character())
  })

  output$cmp_struct_paths_ui <- renderUI({
    cur <- cmp_struct_paths()
    if (!length(cur)) {
      return(tags$p(class = "text-muted", style = "font-size:0.79rem; margin-bottom:0.3rem;", "No directed paths added yet. Click + Add path above."))
    }
    tags$div(
      class = "param-preview-box",
      tags$strong("Directed paths in this model: "),
      paste(cur, collapse = " ; "),
      tags$div(class = "mt-1", actionButton("clear_cmp_paths", "Clear paths", class = "btn-mc-ghost btn-sm"))
    )
  })

  output$cmp_cr_picker_ui <- renderUI({
    pars <- sem_parsed_params()
    obs <- if (!is.null(pars)) unique(pars$rhs[pars$op == "=~"]) else character()
    pop_cr <- character()
    if (!is.null(pars) && nrow(pars) && length(obs)) {
      cr_rows <- pars[pars$op == "~~" & pars$lhs != pars$rhs & pars$lhs %in% obs & pars$rhs %in% obs, , drop = FALSE]
      if (nrow(cr_rows)) pop_cr <- paste(cr_rows$lhs, "~~", cr_rows$rhs)
    }
    all_pairs <- unique(c(pop_cr, cmp_extra_cr()))
    if (!length(all_pairs)) {
      return(tags$p(class = "text-muted", style = "font-size:0.8rem; margin-bottom:0.35rem;", "Correlated residuals in this fitted model: none yet (add any pair below if desired)."))
    }
    checkboxGroupInput(
      "cmp_cr_selected",
      "Correlated residuals estimated in this fitted model (check any to include)",
      choices = all_pairs,
      selected = all_pairs,
      inline = TRUE
    )
  })

  observeEvent(input$add_cmp_cr, {
    va <- as.character(input$cmp_extra_cr_a)[1L]
    vb <- as.character(input$cmp_extra_cr_b)[1L]
    if (is.null(va) || is.null(vb) || identical(va, vb)) {
      showNotification("Pick two different indicators for a residual pair.", type = "error")
      return()
    }
    pair_txt <- paste(va, "~~", vb)
    cur <- cmp_extra_cr()
    if (!pair_txt %in% cur) cmp_extra_cr(c(cur, pair_txt))
  })

  draft_visual_inputs <- reactive({
    syn <- tryCatch(effective_sem_syntax(), error = function(e) list(population_model = "", fitted_model = ""))
    nf <- suppressWarnings(as.integer(if (is.null(input$cmp_n_factors)) 1L else input$cmp_n_factors)[1L])
    if (!is.finite(nf) || nf < 1L) nf <- 1L
    src_mod <- if (grepl("=~", syn$population_model, fixed = TRUE)) syn$population_model else syn$fitted_model
    def_map <- default_factor_assignment(src_mod, target_n_factors = nf)
    fac_names <- names(def_map)
    ind_list <- lapply(seq_along(fac_names), function(k) {
      val <- input[[paste0("cmp_fac_inds_", k)]]
      if (is.null(val)) def_map[[k]] else as.character(val)
    })
    names(ind_list) <- fac_names
    list(
      factor_ind_list = ind_list,
      factor_rel = if (is.null(input$cmp_factor_rel)) "correlated" else input$cmp_factor_rel,
      struct_paths = cmp_struct_paths(),
      corr_resid_pairs = if (is.null(input$cmp_cr_selected)) character() else as.character(input$cmp_cr_selected),
      constraint_mode = if (is.null(input$cmp_constraints)) "congeneric" else input$cmp_constraints,
      structure_type = if (is.null(input$cmp_structure)) "standard" else input$cmp_structure
    )
  })

  draft_visual_base_syntax <- reactive({
    di <- draft_visual_inputs()
    build_custom_fitted_sem_model(
      factor_ind_list = di$factor_ind_list,
      factor_rel = di$factor_rel,
      struct_paths = di$struct_paths,
      corr_resid_pairs = di$corr_resid_pairs,
      constraint_mode = di$constraint_mode,
      structure_type = di$structure_type,
      param_overrides = NULL
    )
  })

  output$cmp_ovr_param_ui <- renderUI({
    choices <- list_draft_sem_params(draft_visual_base_syntax())
    if (!length(choices)) return(tags$p(class = "text-muted", "Configure factors above first."))
    sel <- if (!is.null(input$cmp_ovr_param) && input$cmp_ovr_param %in% choices) input$cmp_ovr_param else choices[[1L]]
    selectInput("cmp_ovr_param", "Parameter to constrain", choices = choices, selected = sel)
  })

  observeEvent(input$add_cmp_ovr, {
    pe <- trimws(if (is.null(input$cmp_ovr_param)) "" else input$cmp_ovr_param)
    act <- if (is.null(input$cmp_ovr_action)) "fix0" else input$cmp_ovr_action
    val <- trimws(if (is.null(input$cmp_ovr_val)) "" else input$cmp_ovr_val)
    if (!nzchar(pe)) {
      showNotification("Select a parameter to override.", type = "error")
      return()
    }
    if (identical(act, "fix_val") && !is.finite(suppressWarnings(as.numeric(val)))) {
      showNotification("Enter a numeric value for Fix to number.", type = "error")
      return()
    }
    cur <- cmp_overrides()
    cur <- cur[cur$param_expr != pe, , drop = FALSE]
    cmp_overrides(rbind(cur, data.frame(param_expr = pe, action = act, value = val, stringsAsFactors = FALSE)))
  })

  observeEvent(input$remove_cmp_ovr, {
    cur <- cmp_overrides()
    if (nrow(cur)) cmp_overrides(cur[-nrow(cur), , drop = FALSE])
  })

  observeEvent(input$clear_cmp_ovr, {
    cmp_overrides(data.frame(param_expr = character(), action = character(), value = character(), stringsAsFactors = FALSE))
  })

  output$cmp_overrides_table <- renderTable({
    cur <- cmp_overrides()
    if (!nrow(cur)) {
      return(data.frame(Parameter = "None", Constraint = "All parameters follow base structure", stringsAsFactors = FALSE))
    }
    desc <- ifelse(
      cur$action == "fix0", "Fixed to 0",
      ifelse(cur$action == "fix1", "Fixed to 1",
        ifelse(cur$action == "fix_val", paste0("Fixed to ", cur$value), paste0("Equal label: ", cur$value)))
    )
    data.frame(Parameter = cur$param_expr, Constraint = desc, stringsAsFactors = FALSE)
  }, striped = TRUE, bordered = TRUE)

  draft_visual_with_overrides <- reactive({
    di <- draft_visual_inputs()
    build_custom_fitted_sem_model(
      factor_ind_list = di$factor_ind_list,
      factor_rel = di$factor_rel,
      struct_paths = di$struct_paths,
      corr_resid_pairs = di$corr_resid_pairs,
      constraint_mode = di$constraint_mode,
      structure_type = di$structure_type,
      param_overrides = cmp_overrides()
    )
  })

  observe({
    if (!isTRUE(input$cmp_use_refined)) {
      updateTextAreaInput(session, "cmp_refined_syntax", value = draft_visual_with_overrides())
    }
  })

  draft_competing_model_syntax <- reactive({
    tpl <- if (is.null(input$sem_model_tpl)) "visual" else input$sem_model_tpl
    syn <- tryCatch(effective_sem_syntax(), error = function(e) list(population_model = "", fitted_model = ""))
    if (identical(tpl, "custom")) {
      return(trimws(if (is.null(input$sem_model_custom_syntax)) "" else input$sem_model_custom_syntax))
    }
    if (identical(tpl, "visual")) {
      if (isTRUE(input$cmp_use_refined) && !is.null(input$cmp_refined_syntax) && nzchar(trimws(input$cmp_refined_syntax))) {
        return(trimws(input$cmp_refined_syntax))
      }
      return(draft_visual_with_overrides())
    }
    build_sem_model_template(tpl, base_fit = syn$fitted_model, pop_mod = syn$population_model)
  })

  output$cmp_model_preview_ui <- renderUI({
    txt <- draft_competing_model_syntax()
    if (!nzchar(txt)) {
      return(tags$div(class = "param-preview-box", tags$strong("Assign indicators to at least one factor above to preview this model.")))
    }
    flat <- gsub("\\s+", " ", gsub("\n", " ; ", trimws(txt), fixed = TRUE))
    if (nchar(flat) > 130L) flat <- paste0(substr(flat, 1L, 127L), "...")
    tags$div(
      class = "param-preview-box",
      tags$strong("Preview of model to add: "),
      describe_fitted_sem_model(txt),
      tags$br(),
      tags$code(flat)
    )
  })

  observeEvent(input$sem_model_tpl, {
    cur_n <- length(sem_competing_models()) + 1L
    def_nm <- switch(
      input$sem_model_tpl,
      visual = paste0("Model_", cur_n, "_Custom"),
      baseline = "Baseline",
      omit_corr_resid = "Omit_Corr_Residual",
      with_corr_resid = "With_Corr_Residual",
      one_factor = "One_Factor",
      orthogonal = "Orthogonal_Factors",
      omit_structural = "Omit_Structural",
      growth_linear = "Linear_Growth",
      growth_quadratic = "Quadratic_Growth",
      growth_spline = "Piecewise_Spline",
      growth_basis = "Latent_Basis",
      custom = paste0("Custom_Model_", cur_n),
      paste0("Model_", cur_n)
    )
    updateTextInput(session, "sem_model_name", value = def_nm)
  }, ignoreInit = TRUE)

  observeEvent(input$sem_compare_models, {
    if (isTRUE(input$sem_compare_models) && !length(sem_competing_models())) {
      syn <- effective_sem_syntax()
      if (nzchar(trimws(syn$fitted_model))) {
        sem_competing_models(c(Baseline = syn$fitted_model))
      }
    }
  }, ignoreInit = TRUE)

  observeEvent(input$add_sem_model, {
    nm <- trimws(if (is.null(input$sem_model_name)) "" else input$sem_model_name)
    cur <- sem_competing_models()
    if (!nzchar(nm)) nm <- paste0("Model_", length(cur) + 1L)
    mod_txt <- draft_competing_model_syntax()
    if (!nzchar(mod_txt)) {
      showNotification("Configure at least one factor with indicators (or enter valid lavaan syntax).", type = "error")
      return()
    }
    cur[[nm]] <- mod_txt
    sem_competing_models(cur)
    updateTextInput(session, "sem_model_name", value = paste0("Model_", length(cur) + 1L, "_Alt"))
  })

  observeEvent(input$remove_sem_model, {
    cur <- sem_competing_models()
    if (length(cur)) sem_competing_models(cur[-length(cur)])
  })

  observeEvent(input$clear_sem_models, {
    sem_competing_models(character())
  })

  output$sem_competing_models_table <- renderTable({
    cur <- sem_competing_models()
    if (!length(cur)) {
      return(data.frame(
        Model = "None",
        `Plain-English summary` = "Click + Add model to comparison to build 2+ competing SEM models",
        check.names = FALSE,
        stringsAsFactors = FALSE
      ))
    }
    desc <- vapply(unname(cur), describe_fitted_sem_model, character(1L))
    data.frame(
      Model = names(cur),
      `Plain-English summary` = desc,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE)
  outputOptions(output, "sem_competing_models_table", suspendWhenHidden = FALSE)

  output$step2_paired_summary_ui <- renderUI({
    all_cm <- sem_competing_models()
    if (!isTRUE(input$sem_compare_models) || !length(all_cm)) return(NULL)
    cur_spec <- tryCatch(spec(), error = function(e) NULL)
    n_total_cond <- if (!is.null(cur_spec)) nrow(simulation_condition_grid(cur_spec)) else NA_integer_
    n_active_m <- if (!is.null(cur_spec) && !is.null(cur_spec$fitted_models)) length(cur_spec$fitted_models) else length(all_cm)
    n_data_scen <- if (is.finite(n_total_cond) && n_active_m >= 1L) as.integer(n_total_cond / n_active_m) else NA_integer_
    reps_n <- suppressWarnings(as.integer(if (is.null(input$reps)) 100L else input$reps)[1L])
    pair_txt <- if (is.finite(n_data_scen) && is.finite(reps_n)) {
      paste0(
        "Paired-dataset design: your Step 2 factors create ", n_data_scen, " data scenario",
        if (n_data_scen == 1L) "" else "s", " (", format(n_data_scen * reps_n, big.mark = ","),
        " synthetic datasets at ", reps_n, " reps each). All ", n_active_m,
        " checked models are fit to those exact same datasets (", n_total_cond, " total cells)."
      )
    } else {
      "All checked competing models from Step 1 will be evaluated on identical paired datasets across every condition below."
    }
    tags$p(style = "margin:0 0 0.45rem 0; font-size:0.82rem;", class = "text-muted", pair_txt)
  })
  outputOptions(output, "step2_paired_summary_ui", suspendWhenHidden = FALSE)

  output$step2_competing_models_ui <- renderUI({
    all_cm <- sem_competing_models()
    if (isTRUE(input$sem_compare_models) && length(all_cm) >= 1L) {
      tags$div(
        class = "paired-info-bar",
        tags$div(
          style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:0.4rem; margin-bottom:0.35rem;",
          tags$strong(paste0("Competing Fitted Models from Step 1 (", length(all_cm), " built)")),
          actionButton("goto_step1_edit_models", "Edit / build models in Step 1 \u2192", class = "btn-mc-ghost btn-sm")
        ),
        uiOutput("step2_paired_summary_ui"),
        checkboxGroupInput(
          "step2_active_models",
          "Models included in this simulation run:",
          choices = names(all_cm),
          selected = names(all_cm),
          inline = TRUE
        )
      )
    } else {
      tags$div(
        class = "advanced-link-bar mb-3",
        tags$span(
          tags$strong("Fitting 1 SEM model. "),
          "Want to compare 2+ custom competing SEM models on identical paired datasets?"
        ),
        actionButton("goto_step1_compare", "Build competing models in Step 1 \u2192", class = "btn-mc-ghost btn-sm")
      )
    }
  })
  outputOptions(output, "step2_competing_models_ui", suspendWhenHidden = FALSE)

  observeEvent(input$sem_scale_type, {
    if (identical(input$sem_scale_type, "ordinal")) {
      updateSelectizeInput(session, "sem_estimators", selected = "WLSMV")
    } else if (identical(input$sem_estimators, "WLSMV")) {
      updateSelectizeInput(session, "sem_estimators", selected = "ML")
    }
  }, ignoreInit = TRUE)

  observeEvent(input$apply_sem_starter, {
    st <- input$sem_starter
    if (identical(st, "visual")) {
      sem_preset_pending(FALSE)
      sem_preset_syntax(NULL)
      sem_step1_cr(data.frame(
        var_a = character(), var_b = character(),
        value = numeric(), omit_in_fitted = logical(),
        stringsAsFactors = FALSE
      ))
      updateCheckboxInput(session, "sem_manual_syntax", value = FALSE)
      updateRadioButtons(session, "sem_dgm_source", selected = "latent")
      updateSelectInput(session, "sem_n_factors", selected = 1)
      updateNumericInput(session, "sem_fac_ni_1", value = 4)
      updateTextInput(session, "sem_fac_loads_1", value = "0.70, 0.75, 0.80, 0.65")
      updateSelectInput(session, "sem_scale_type", selected = "continuous")
      updateCheckboxInput(session, "sem_compare_models", value = FALSE)
      sem_competing_models(character())
      cmp_overrides(data.frame(param_expr = character(), action = character(), value = character(), stringsAsFactors = FALSE))
      sem_param_rules(list(list(type = "all_loadings", values = c(0.50, 0.70, 0.85), auto_resid = TRUE, group = "")))
      return()
    }
    preset <- sem_model_preset(st)
    if (st %in% c("one_factor_cfa", "ordinal_cfa")) {
      sem_preset_pending(FALSE)
      sem_preset_syntax(NULL)
      sem_step1_cr(data.frame(
        var_a = character(), var_b = character(),
        value = numeric(), omit_in_fitted = logical(),
        stringsAsFactors = FALSE
      ))
      updateCheckboxInput(session, "sem_manual_syntax", value = FALSE)
      updateRadioButtons(session, "sem_dgm_source", selected = "latent")
      updateSelectInput(session, "sem_n_factors", selected = 1)
      updateNumericInput(session, "sem_fac_ni_1", value = 4)
      updateSelectInput(session, "sem_ident", selected = if (isTRUE(preset$std_lv)) "std_lv" else "marker")
      updateTextInput(session, "sem_fac_loads_1", value = if (st == "ordinal_cfa") "0.75, 0.80, 0.70, 0.65" else "0.70, 0.80, 0.90, 0.50")
      updateSelectInput(session, "sem_scale_type", selected = if (isTRUE(preset$ordered)) "ordinal" else "continuous")
      if (!is.null(preset$ordered_categories)) {
        updateNumericInput(session, "sem_ord_cats", value = preset$ordered_categories)
      }
      if (!is.null(preset$estimator)) {
        updateSelectizeInput(session, "sem_estimators", selected = preset$estimator)
      }
      updateCheckboxInput(session, "sem_compare_models", value = FALSE)
      sem_competing_models(character())
      sem_param_rules(list(list(type = "all_loadings", values = c(0.50, 0.70, 0.85), auto_resid = TRUE, group = "")))
    } else {
      base_fit <- if (length(preset$fitted_model) > 1L) unname(preset$fitted_model[[1L]]) else preset$fitted_model
      # Lock preset syntax first so visual_sem() cannot overwrite textAreas before sem_manual_syntax syncs
      sem_preset_syntax(list(population_model = preset$population_model, fitted_model = base_fit))
      sem_preset_pending(TRUE)
      sem_step1_cr(data.frame(
        var_a = character(), var_b = character(),
        value = numeric(), omit_in_fitted = logical(),
        stringsAsFactors = FALSE
      ))
      updateCheckboxInput(session, "sem_manual_syntax", value = TRUE)
      updateTextAreaInput(session, "population_model", value = preset$population_model)
      updateTextAreaInput(session, "fitted_model", value = base_fit)
      if (length(preset$fitted_model) > 1L) {
        sem_competing_models(preset$fitted_model)
        updateCheckboxInput(session, "sem_compare_models", value = TRUE)
      } else {
        sem_competing_models(character())
        updateCheckboxInput(session, "sem_compare_models", value = FALSE)
      }
      updateSelectInput(session, "sem_ident", selected = if (isTRUE(preset$std_lv)) "std_lv" else "marker")
      updateSelectInput(session, "sem_scale_type", selected = if (isTRUE(preset$ordered)) "ordinal" else "continuous")
      if (!is.null(preset$parameter_conditions) && nrow(preset$parameter_conditions)) {
        pc <- preset$parameter_conditions
        preset_rules <- lapply(seq_len(nrow(pc)), function(i) {
          list(
            type = "other_param",
            values = pc$values[[i]],
            other_key = paste(pc$lhs[[i]], pc$op[[i]], pc$rhs[[i]], sep = "|"),
            group = ""
          )
        })
        sem_param_rules(preset_rules)
      } else {
        sem_param_rules(list())
      }
    }
  })

  output$sem_extra_param_picker <- renderUI({
    pars <- sem_parsed_params()
    if (is.null(pars) || !nrow(pars)) return(tags$p(class = "text-muted", "No parameters parsed."))
    latents <- unique(pars$lhs[pars$op == "=~"])
    # Put structural paths and factor correlations first so they are immediately obvious
    is_struct <- pars$op == "~"
    is_fcov <- pars$op == "~~" & pars$lhs != pars$rhs & pars$lhs %in% latents & pars$rhs %in% latents
    is_fvar <- pars$op == "~~" & pars$lhs == pars$rhs & pars$lhs %in% latents
    ord_idx <- order(!(is_struct | is_fcov), !is_fvar)
    pars <- pars[ord_idx, , drop = FALSE]
    role_prefix <- ifelse(
      pars$op == "~", "Structural path: ",
      ifelse(
        pars$op == "~~" & pars$lhs != pars$rhs & pars$lhs %in% latents & pars$rhs %in% latents, "Factor correlation/cov: ",
        ifelse(pars$op == "~~" & pars$lhs == pars$rhs & pars$lhs %in% latents, "Factor variance: ", "")
      )
    )
    keys <- paste(pars$lhs, pars$op, pars$rhs, sep = "|")
    lbls <- paste0(role_prefix, pars$label, ifelse(is.na(pars$value), "", paste0(" (base: ", format(round(pars$value, 2), trim = TRUE), ")")))
    selectInput("sem_extra_param_sel", "2. Pick the exact parameter to vary", choices = stats::setNames(keys, lbls))
  })

  # ---- Functional Forms & Links smart defaults ----
  observeEvent(input$ff_dgm, {
    d <- input$ff_dgm
    if (d %in% c("logit", "probit")) {
      updateNumericInput(session, "ff_beta1", value = 1.3)
      updateCheckboxGroupInput(session, "ff_methods", selected = c("Linear_OLS", "Logistic_Logit", "Probit_Link", "Cloglog_Link"))
    } else if (identical(d, "exponential")) {
      updateNumericInput(session, "ff_beta1", value = 0.6)
      updateCheckboxGroupInput(session, "ff_methods", selected = c("Linear_OLS", "Quadratic_OLS", "LogLink_Exp_GLM", "LogTransformed_OLS", "Nonlinear_Exp_NLS"))
    } else if (identical(d, "nonlinear_exp")) {
      updateNumericInput(session, "ff_beta1", value = 0.9)
      updateNumericInput(session, "ff_beta2", value = 3.0)
      updateCheckboxGroupInput(session, "ff_methods", selected = c("Linear_OLS", "Quadratic_OLS", "LogLink_Exp_GLM", "Nonlinear_Exp_NLS"))
    } else if (identical(d, "quadratic")) {
      updateNumericInput(session, "ff_beta1", value = 0.6)
      updateNumericInput(session, "ff_beta2", value = 0.45)
      updateCheckboxGroupInput(session, "ff_methods", selected = c("Linear_OLS", "Quadratic_OLS", "LogLink_Exp_GLM", "Nonlinear_Exp_NLS"))
    } else {
      updateNumericInput(session, "ff_beta1", value = 0.7)
      updateCheckboxGroupInput(session, "ff_methods", selected = c("Linear_OLS", "Quadratic_OLS", "LogLink_Exp_GLM", "Nonlinear_Exp_NLS"))
    }
  }, ignoreInit = TRUE)

  # ---- OLS & Custom starter loaders ----
  observe({
    b <- parse_numeric(input$ols_betas)
    if (length(b) >= 2L && all(is.finite(b))) {
      vars <- paste0("x", seq_along(b))
      sel <- if (!is.null(input$ols_omit_var) && input$ols_omit_var %in% vars) input$ols_omit_var else vars[[length(vars)]]
      updateSelectInput(session, "ols_omit_var", choices = vars, selected = sel)
    }
  })

  observeEvent(input$load_ols_preset, {
    p <- ols_model_preset(input$ols_preset)
    updateTextInput(session, "ols_n", value = paste(p$n, collapse = ", "))
    updateNumericInput(session, "reps", value = p$reps)
    updateTextInput(session, "ols_betas", value = paste(p$betas, collapse = ", "))
    updateNumericInput(session, "ols_intercept", value = p$intercept)
    updateCheckboxInput(session, "ols_vary_rho", value = length(p$predictor_correlation) > 1L || any(p$predictor_correlation != 0))
    updateTextInput(session, "ols_rho", value = paste(p$predictor_correlation, collapse = ", "))
    updateCheckboxInput(session, "ols_vary_sd", value = length(p$error_sd) > 1L || any(p$error_sd != 1))
    updateTextInput(session, "ols_error_sd", value = paste(p$error_sd, collapse = ", "))
    full_f <- paste("y ~", paste(paste0("x", seq_along(p$betas)), collapse = " + "))
    if (identical(trimws(p$fitted_formula), full_f)) {
      updateSelectInput(session, "ols_fit_mode", selected = "full")
    } else {
      updateSelectInput(session, "ols_fit_mode", selected = "custom")
      updateTextInput(session, "ols_custom_formula", value = p$fitted_formula)
    }
    updateTextInput(session, "study_name", value = p$study_name)
    updateTextAreaInput(session, "research_question", value = p$research_question)
  })

  observeEvent(input$load_custom_preset, {
    p <- custom_model_preset(input$custom_preset)
    updateNumericInput(session, "reps", value = p$spec$reps)
    updateTextInput(session, "custom_model_label", value = p$spec$model_label)
    updateTextInput(session, "custom_packages", value = p$builder$packages)
    updateTextAreaInput(session, "custom_conditions_code", value = p$builder$conditions_code)
    updateTextAreaInput(session, "custom_generate_code", value = p$builder$generate_code)
    updateTextAreaInput(session, "custom_analyze_code", value = p$builder$analyze_code)
    updateTextAreaInput(session, "custom_truth_code", value = p$builder$truth_code)
  })

  # ---- Shared run settings helpers ----
  active_workers <- reactive({
    if (isTRUE(input$use_parallel)) {
      w <- suppressWarnings(as.integer(input$workers)[1L])
      if (is.na(w) || w < 1L) 1L else w
    } else {
      1L
    }
  })

  active_metrics <- reactive({
    eng <- active_engine()
    allowed <- metric_catalog(eng)$metric
    chosen <- intersect(as.character(input$selected_metrics), allowed)
    if (!length(chosen)) default_metrics(eng) else chosen
  })

  output$parallel_status <- renderText({
    paste0("Detected ", available_cores(reserve = 0), " cores; running with ", active_workers(), if (active_workers() == 1L) " worker." else " workers.")
  })

  study_meta <- reactive({
    list(
      study_name = if (is.null(input$study_name)) "Monte Carlo Simulation" else input$study_name,
      research_question = if (is.null(input$research_question)) "" else input$research_question,
      design_rationale = if (is.null(input$design_rationale)) default_design_rationale(active_engine()) else input$design_rationale,
      metric_rationale = if (is.null(input$metric_rationale)) default_metric_rationale(active_engine()) else input$metric_rationale,
      interpretation_plan = if (is.null(input$interpretation_plan)) default_interpretation_plan(active_engine()) else input$interpretation_plan,
      readiness_mode = if (is.null(input$readiness_mode)) "teaching" else input$readiness_mode
    )
  })

  # ---- Core spec() builder across all model families ----
  spec <- reactive({
    fam <- active_family()
    reps <- if (is.null(input$reps)) 100L else suppressWarnings(as.integer(input$reps)[1L])
    alpha <- if (is.null(input$alpha)) 0.05 else suppressWarnings(as.numeric(input$alpha)[1L])
    seed <- if (is.null(input$seed)) 20260608L else suppressWarnings(as.integer(input$seed)[1L])
    validate(
      need(!is.na(reps) && reps >= 1L && reps <= 50000L, "Replications per condition (Step 3 -> Plan & Check) must be an integer between 1 and 50,000."),
      need(!is.na(alpha) && alpha > 0 && alpha < 1, "Significance level (alpha) in Step 3 -> Plan & Check must be strictly between 0 and 1 (for example, 0.05)."),
      need(!is.na(seed) && seed >= 1L, "Base random seed (Sidebar -> Run settings) must be a positive integer.")
    )
    meta <- study_meta()
    mets <- active_metrics()

    if (identical(fam, "sem")) {
      n_vals <- parse_numeric(input$sem_n)
      validate(need(length(n_vals) > 0 && all(is.finite(n_vals) & n_vals >= 10), "Enter valid SEM sample size(s) >= 10."))
      syn <- tryCatch(effective_sem_syntax(), error = identity)
      validate(need(!inherits(syn, "error"), if (inherits(syn, "error")) conditionMessage(syn) else ""))
      pop_mod <- syn$population_model
      fit_mod <- syn$fitted_model

      compiled <- tryCatch(
        compile_sem_param_rules(
          rules = sem_param_rules(),
          pop_mod = pop_mod,
          fit_mod = fit_mod,
          std_lv = !identical(input$sem_ident, "marker")
        ),
        error = identity
      )
      validate(need(!inherits(compiled, "error"), if (inherits(compiled, "error")) conditionMessage(compiled) else ""))
      pop_mod <- compiled$population_model
      fit_mod <- compiled$fitted_model
      all_pc <- compiled$parameter_conditions

      # Competing fitted SEM models (unlimited, paired datasets, optional Step 2 subsetting)
      fitted_arg <- fit_mod
      misspec_arg <- if (is.null(input$sem_misspec_preset)) "none" else input$sem_misspec_preset
      if (isTRUE(input$sem_compare_models)) {
        cm <- sem_competing_models()
        if (length(cm) && !is.null(input$step2_active_models)) {
          keep_nm <- intersect(as.character(input$step2_active_models), names(cm))
          if (length(keep_nm)) cm <- cm[keep_nm]
        }
        if (length(cm) == 1L) {
          if (!identical(trimws(cm[[1L]]), trimws(fit_mod))) {
            cm <- c(Baseline = fit_mod, cm)
          }
        }
        if (length(cm) >= 2L) {
          fitted_arg <- cm
          misspec_arg <- "none"
        } else if (length(cm) == 1L) {
          fitted_arg <- unname(cm[[1L]])
        }
      }

      is_ord <- identical(input$sem_scale_type, "ordinal")
      ord_thr <- if (is_ord && !is.null(parse_optional_character(input$sem_ord_thresholds))) parse_numeric(input$sem_ord_thresholds) else NULL
      ord_cat <- if (is_ord && is.null(ord_thr)) as.integer(if (is.null(input$sem_ord_cats)) 5L else input$sem_ord_cats) else NULL
      est <- if (isTRUE(input$sem_vary_est) && length(input$sem_estimators)) {
        as.character(input$sem_estimators)
      } else if (is_ord) {
        "WLSMV"
      } else {
        "ML"
      }
      m_rate <- if (isTRUE(input$sem_vary_missing)) parse_numeric(input$sem_missing_rate) else 0
      m_mech <- if (isTRUE(input$sem_vary_missing) && length(input$sem_missing_mech)) as.character(input$sem_missing_mech) else "mcar"
      m_handle <- if (isTRUE(input$sem_vary_missing) && !is.null(input$sem_missing_handle)) input$sem_missing_handle else "listwise"
      sk <- if (isTRUE(input$sem_vary_nonnorm)) parse_numeric(input$sem_skewness) else 0
      ku <- if (isTRUE(input$sem_vary_nonnorm)) parse_numeric(input$sem_kurtosis) else 0
      grp_v <- if (isTRUE(input$sem_vary_groups)) parse_optional_character(input$sem_group_var) else NULL
      grp_l <- if (isTRUE(input$sem_vary_groups)) parse_optional_character(input$sem_group_labels) else NULL
      grp_p <- if (isTRUE(input$sem_vary_groups) && !is.null(parse_optional_character(input$sem_group_props))) parse_numeric(input$sem_group_props) else NULL

      sem_sim_spec(
        population_model = pop_mod,
        fitted_model = fitted_arg,
        n = n_vals,
        reps = reps,
        estimator = est,
        parameter_conditions = all_pc,
        missing_rate = m_rate,
        missing_mechanism = m_mech,
        missing_targets = if (isTRUE(input$sem_vary_missing)) parse_optional_character(input$sem_missing_targets) else NULL,
        missing_driver = if (isTRUE(input$sem_vary_missing)) parse_optional_character(input$sem_missing_driver) else NULL,
        missing_slope = if (isTRUE(input$sem_vary_missing) && !is.null(input$sem_missing_slope)) input$sem_missing_slope else 1,
        misspecification = misspec_arg,
        group_variable = grp_v,
        group_labels = grp_l,
        group_proportions = grp_p,
        skewness = sk,
        kurtosis = ku,
        missing = m_handle,
        ordered = if (is_ord) TRUE else NULL,
        ordered_categories = ord_cat,
        ordered_thresholds = ord_thr,
        std_lv = !identical(input$sem_ident, "marker"),
        alpha = alpha,
        seed = seed,
        metrics = mets,
        study_name = meta$study_name,
        research_question = meta$research_question,
        design_rationale = meta$design_rationale,
        metric_rationale = meta$metric_rationale,
        interpretation_plan = meta$interpretation_plan,
        readiness_mode = meta$readiness_mode
      )
    } else if (identical(fam, "irt_models")) {
      n_vals <- parse_numeric(input$irtm_n)
      a_vals <- parse_numeric(if (is.null(input$irtm_a)) "0.85, 1.05, 1.25, 1.45, 1.65, 1.85" else input$irtm_a)
      b_vals <- parse_numeric(if (is.null(input$irtm_b)) "-1.4, -0.85, -0.3, 0.3, 0.85, 1.4" else input$irtm_b)
      c_base <- parse_numeric(if (is.null(input$irtm_c)) "0.20" else input$irtm_c)
      d_base <- parse_numeric(if (is.null(input$irtm_d)) "0.92" else input$irtm_d)
      c_cond <- if (isTRUE(input$irtm_vary_c)) parse_numeric(input$irtm_c_vals) else NULL
      validate(
        need(length(n_vals) > 0 && all(is.finite(n_vals) & n_vals >= 50), "Enter valid sample size(s) >= 50."),
        need(length(a_vals) > 0 && all(is.finite(a_vals) & a_vals > 0), "Item discriminations (a) must be positive numbers."),
        need(length(b_vals) > 0 && all(is.finite(b_vals)), "Item difficulties (b) must be numeric.")
      )
      build_irt_models_spec(
        n_vals = n_vals,
        irt_models = if (length(input$irtm_models_cond)) input$irtm_models_cond else c("1PL", "2PL", "3PL", "GRM"),
        n_items = if (is.null(input$irtm_n_items)) 6L else input$irtm_n_items,
        a_vals = a_vals,
        b_vals = b_vals,
        c_val = if (length(c_base) && is.finite(c_base[[1L]])) c_base[[1L]] else 0.20,
        d_val = if (length(d_base) && is.finite(d_base[[1L]])) d_base[[1L]] else 0.92,
        c_vals_cond = c_cond,
        categories = if (is.null(input$irtm_cats)) 5L else input$irtm_cats,
        reps = reps, alpha = alpha, seed = seed, metrics = mets, meta = meta
      )
    } else if (identical(fam, "functional_forms")) {
      n_vals <- parse_numeric(input$ff_n)
      dgm_v <- if (isTRUE(input$ff_vary_dgm) && length(input$ff_dgms_cond)) {
        as.character(input$ff_dgms_cond)
      } else {
        if (is.null(input$ff_dgm)) "logit" else as.character(input$ff_dgm)
      }
      b1_v <- if (isTRUE(input$ff_vary_beta1)) {
        parse_numeric(input$ff_beta1_vals)
      } else {
        if (is.null(input$ff_beta1) || !is.finite(input$ff_beta1)) 1.3 else as.numeric(input$ff_beta1)[1L]
      }
      validate(
        need(length(n_vals) > 0 && all(is.finite(n_vals) & n_vals >= 40), "Enter valid sample size(s) >= 40."),
        need(length(b1_v) > 0 && all(is.finite(b1_v)), "Focal slope / rate (beta_1) must be numeric.")
      )
      build_functional_forms_spec(
        n_vals = n_vals,
        dgm_vals = dgm_v,
        beta0 = if (is.null(input$ff_beta0) || !is.finite(input$ff_beta0)) 0.0 else input$ff_beta0,
        beta1_vals = b1_v,
        beta2 = if (is.null(input$ff_beta2) || !is.finite(input$ff_beta2)) 3.0 else input$ff_beta2,
        noise_sd = if (is.null(input$ff_noise_sd) || !is.finite(input$ff_noise_sd)) 0.50 else input$ff_noise_sd,
        selected_methods = if (length(input$ff_methods)) input$ff_methods else c("Linear_OLS", "Logistic_Logit", "Probit_Link"),
        reps = reps, alpha = alpha, seed = seed, metrics = mets, meta = meta
      )
    } else if (identical(fam, "irt_vs_sem")) {
      n_vals <- parse_numeric(input$irt_n)
      l_vals <- parse_numeric(input$irt_loadings)
      c_vals <- parse_numeric(input$irt_categories)
      validate(
        need(length(n_vals) > 0 && all(is.finite(n_vals) & n_vals >= 50), "Enter valid sample size(s) >= 50."),
        need(length(l_vals) > 0 && all(is.finite(l_vals) & l_vals > 0.1 & l_vals < 0.98), "Loadings must be between 0.1 and 0.98."),
        need(length(c_vals) > 0 && all(is.finite(c_vals) & c_vals >= 2), "Categories must be whole numbers >= 2.")
      )
      build_irt_vs_sem_spec(
        n_vals = n_vals,
        n_items = if (is.null(input$irt_n_items)) 5L else input$irt_n_items,
        loading_vals = l_vals,
        category_vals = c_vals,
        selected_methods = if (length(input$irt_methods)) input$irt_methods else c("IRT_MML", "SEM_WLSMV", "SEM_ML"),
        reps = reps, alpha = alpha, seed = seed, metrics = mets, meta = meta
      )
    } else if (identical(fam, "mixture_vs_ml")) {
      n_vals <- parse_numeric(input$mix_n)
      is_paper <- !identical(input$mix_design_mode, "custom")
      validate(
        need(length(n_vals) > 0 && all(is.finite(n_vals) & n_vals >= 60 & n_vals <= 250000), "Enter valid sample size(s) between 60 and 250,000.")
      )
      if (is_paper) {
        p_conds <- if (length(input$mix_paper_conds)) as.character(input$mix_paper_conds) else names(harris_mccoach_condition_table())
        validate(need(length(p_conds) >= 1L, "Select at least one Harris & McCoach (2025) paper condition."))
        build_mixture_vs_ml_spec(
          n_vals = n_vals,
          paper_mode = TRUE,
          condition_codes = p_conds,
          selected_methods = if (length(input$mix_methods)) input$mix_methods else c("LCA", "LCA_90_10", "Kmeans", "Classification_Tree"),
          fidelity = if (is.null(input$mix_fidelity)) "fast" else input$mix_fidelity,
          reps = reps, alpha = alpha, seed = seed, metrics = mets, meta = meta
        )
      } else {
        es_vals <- parse_numeric(input$mix_effect_sizes)
        rv_vals <- parse_numeric(input$mix_resid_vars)
        validate(
          need(length(es_vals) > 0 && all(is.finite(es_vals) & es_vals > 0), "Effect size(s) must be positive numbers."),
          need(length(rv_vals) > 0 && all(is.finite(rv_vals) & rv_vals > 0.02), "Residual variance(s) must be > 0.02.")
        )
        build_mixture_vs_ml_spec(
          n_vals = n_vals,
          paper_mode = FALSE,
          n_factors = if (is.null(input$mix_n_factors)) 5L else input$mix_n_factors,
          indicators_per_factor = if (is.null(input$mix_n_indicators)) 5L else input$mix_n_indicators,
          minority_prop = if (is.null(input$mix_minority_prop)) 0.10 else input$mix_minority_prop,
          base_loading = if (is.null(input$mix_base_loading)) 0.70 else input$mix_base_loading,
          include_indicator_shifts = if (is.null(input$mix_ind_shifts)) TRUE else isTRUE(input$mix_ind_shifts),
          effect_sizes = es_vals,
          resid_vars = rv_vals,
          selected_methods = if (length(input$mix_methods)) input$mix_methods else c("LCA", "LCA_90_10", "Kmeans", "Classification_Tree"),
          fidelity = if (is.null(input$mix_fidelity)) "fast" else input$mix_fidelity,
          reps = reps, alpha = alpha, seed = seed, metrics = mets, meta = meta
        )
      }
    } else if (identical(fam, "ols")) {
      n_vals <- parse_numeric(input$ols_n)
      b_vals <- parse_numeric(input$ols_betas)
      validate(
        need(length(n_vals) > 0 && all(is.finite(n_vals) & n_vals >= 5), "Enter valid OLS sample size(s)."),
        need(length(b_vals) > 0 && all(is.finite(b_vals)), "Enter at least one numeric regression slope.")
      )
      vars <- paste0("x", seq_along(b_vals))
      fit_mode <- if (is.null(input$ols_fit_mode)) "full" else input$ols_fit_mode
      fit_f <- if (identical(fit_mode, "omit") && length(vars) >= 2L) {
        kept <- setdiff(vars, input$ols_omit_var)
        if (!length(kept)) kept <- vars[[1L]]
        paste("y ~", paste(kept, collapse = " + "))
      } else if (identical(fit_mode, "custom") && !is.null(input$ols_custom_formula) && nzchar(trimws(input$ols_custom_formula))) {
        input$ols_custom_formula
      } else {
        paste("y ~", paste(vars, collapse = " + "))
      }
      rho_vals <- if (isTRUE(input$ols_vary_rho)) parse_numeric(input$ols_rho) else 0
      sd_vals <- if (isTRUE(input$ols_vary_sd)) parse_numeric(input$ols_error_sd) else 1
      ols_sim_spec(
        n = n_vals,
        reps = reps,
        betas = b_vals,
        intercept = if (is.null(input$ols_intercept) || is.na(input$ols_intercept)) 0 else input$ols_intercept,
        predictor_correlation = rho_vals,
        error_sd = sd_vals,
        alpha = alpha,
        seed = seed,
        fitted_formula = fit_f,
        metrics = mets,
        study_name = meta$study_name,
        research_question = meta$research_question,
        design_rationale = meta$design_rationale,
        metric_rationale = meta$metric_rationale,
        interpretation_plan = meta$interpretation_plan,
        readiness_mode = meta$readiness_mode
      )
    } else if (identical(fam, "reliability")) {
      n_vals <- parse_numeric(input$rel_n)
      cong <- parse_numeric(input$rel_cong_loadings)
      validate(
        need(length(n_vals) > 0 && all(is.finite(n_vals) & n_vals >= 20), "Enter valid sample size(s) >= 20."),
        need(length(cong) > 0 && all(is.finite(cong) & abs(cong) < 0.99), "Enter valid congeneric loadings between -0.99 and 0.99.")
      )
      ce_vals <- if (isTRUE(input$rel_vary_ce)) parse_numeric(input$rel_ce_vals) else 0
      build_reliability_spec(
        n_vals = n_vals,
        n_items = if (is.null(input$rel_n_items)) 6L else input$rel_n_items,
        tau_loading = if (is.null(input$rel_tau_loading)) 0.70 else input$rel_tau_loading,
        cong_loadings = cong,
        patterns = if (length(input$rel_patterns)) input$rel_patterns else c("tau_equivalent", "congeneric"),
        corr_err_vals = ce_vals,
        ordinal_scale = identical(input$rel_scale, "ordinal"),
        reps = reps, alpha = alpha, seed = seed, metrics = mets, meta = meta
      )
    } else if (identical(fam, "mlm_r2")) {
      jc <- parse_numeric(input$mlm_n_clusters)
      cs <- parse_numeric(input$mlm_cluster_size)
      t11 <- parse_numeric(input$mlm_tau11)
      validate(
        need(length(jc) > 0 && all(is.finite(jc) & jc >= 5), "Number of clusters must be >= 5."),
        need(length(cs) > 0 && all(is.finite(cs) & cs >= 3), "Cluster size must be >= 3."),
        need(length(t11) > 0 && all(is.finite(t11) & t11 > 0), "Random slope variance tau_11 must be > 0.")
      )
      build_mlm_r2_spec(
        n_clusters = jc, cluster_size = cs,
        gamma_10 = if (is.null(input$mlm_gamma10)) 0.50 else input$mlm_gamma10,
        gamma_01 = if (is.null(input$mlm_gamma01)) 0.40 else input$mlm_gamma01,
        tau00 = if (is.null(input$mlm_tau00)) 0.40 else input$mlm_tau00,
        tau11 = t11,
        sigma2 = if (is.null(input$mlm_sigma2)) 1.00 else input$mlm_sigma2,
        reps = reps, alpha = alpha, seed = seed, metrics = mets, meta = meta
      )
    } else if (identical(fam, "location_scale")) {
      n_vals <- parse_numeric(input$ls_n)
      g1_vals <- parse_numeric(input$ls_gamma1)
      validate(
        need(length(n_vals) > 0 && all(is.finite(n_vals) & n_vals >= 20), "Enter valid sample size(s) >= 20."),
        need(length(g1_vals) > 0 && all(is.finite(g1_vals)), "Enter numeric gamma_1 value(s).")
      )
      build_location_scale_spec(
        n_vals = n_vals,
        beta_0 = if (is.null(input$ls_beta0)) 0.0 else input$ls_beta0,
        beta_1 = if (is.null(input$ls_beta1)) 0.50 else input$ls_beta1,
        gamma_0 = if (is.null(input$ls_gamma0)) 0.0 else input$ls_gamma0,
        gamma_1_vals = g1_vals,
        reps = reps, alpha = alpha, seed = seed, metrics = mets, meta = meta
      )
    } else if (identical(fam, "ordinal_logistic")) {
      n_vals <- parse_numeric(input$ol_n)
      validate(need(length(n_vals) > 0 && all(is.finite(n_vals) & n_vals >= 40), "Enter valid sample size(s) >= 40."))
      build_ordinal_logistic_spec(
        n_vals = n_vals,
        beta_1 = if (is.null(input$ol_beta1)) 0.60 else input$ol_beta1,
        beta_2 = if (is.null(input$ol_beta2)) -0.30 else input$ol_beta2,
        threshold_patterns = if (length(input$ol_thresholds)) input$ol_thresholds else c("symmetric", "skewed"),
        reps = reps, alpha = alpha, seed = seed, metrics = mets, meta = meta
      )
    } else {
      cond_obj <- tryCatch(eval_custom_expr(input$custom_conditions_code, "Conditions"), error = identity)
      gen_fn <- tryCatch(eval_custom_expr(input$custom_generate_code, "Generator"), error = identity)
      ana_fn <- tryCatch(eval_custom_expr(input$custom_analyze_code, "Analyzer"), error = identity)
      tru_obj <- tryCatch(eval_custom_expr(input$custom_truth_code, "Truth"), error = identity)
      for (obj in list(cond_obj, gen_fn, ana_fn, tru_obj)) {
        if (inherits(obj, "error")) validate(conditionMessage(obj))
      }
      pkgs <- parse_optional_character(input$custom_packages)
      custom_sim_spec(
        conditions = cond_obj, generate = gen_fn, analyze = ana_fn, truth = tru_obj,
        reps = reps, alpha = alpha, seed = seed,
        packages = if (is.null(pkgs)) character() else pkgs,
        metrics = mets,
        model_label = if (is.null(input$custom_model_label) || !nzchar(trimws(input$custom_model_label))) "custom R model" else input$custom_model_label,
        study_name = meta$study_name, research_question = meta$research_question,
        design_rationale = meta$design_rationale, metric_rationale = meta$metric_rationale,
        interpretation_plan = meta$interpretation_plan, readiness_mode = meta$readiness_mode
      )
    }
  })

  # ---- Cached reactives so grid, audit, and pre-flight validation run ONCE per spec change ----
  cached_grid <- reactive({
    simulation_condition_grid(spec())
  })
  cached_audit <- reactive({
    design_factor_audit_table(spec())
  })
  cached_preflight <- reactive({
    validate_simulation_design(spec())
  })

  # ---- Sidebar snapshot & Step 1/2/3 live summaries ----
  is_single_pop_design <- reactive({
    cur <- tryCatch(spec(), error = function(e) NULL)
    !is.null(cur) && identical(as.integer(cur$reps), 1L) && !is.null(cur$n) && length(cur$n) && max(cur$n) >= 10000
  })

  observeEvent(is_single_pop_design(), {
    is_sp <- isTRUE(is_single_pop_design())
    updateActionButton(
      session, "run_pilot",
      label = if (is_sp) "Quick Pilot (N = 1,000)" else "Quick Pilot (20 reps)"
    )
    updateActionButton(
      session, "step3_pilot",
      label = if (is_sp) "Run Quick Pilot (N = 1,000)" else "Run Quick Pilot (20 reps)"
    )
  })

  output$sidebar_snapshot <- renderUI({
    info <- family_catalog[[active_family()]]
    cur <- tryCatch(spec(), error = identity)
    if (inherits(cur, "error")) {
      return(tags$div(
        class = "sidebar-snapshot is-error",
        tags$div(class = "snap-family", info$title),
        tags$div(class = "snap-counts", "Fix design input"),
        tags$div(class = "snap-note", conditionMessage(cur))
      ))
    }
    grid <- cached_grid()
    total_fits <- as.numeric(nrow(grid)) * as.numeric(cur$reps)
    is_single_pop <- is_single_pop_design()
    cls <- paste("sidebar-snapshot", if (total_fits >= 10000) "is-warn" else "")
    counts_txt <- if (is_single_pop) {
      paste0(nrow(grid), " cond \u00b7 1 draw (N = ", format(max(cur$n), big.mark = ",", trim = TRUE), ")")
    } else {
      paste0(nrow(grid), " cond \u00d7 ", cur$reps, " reps = ", format(total_fits, big.mark = ",", trim = TRUE), " fits")
    }
    note_txt <- if (is_single_pop) {
      "Single large pseudo-population (no reps). Quick Pilot previews at N = 1,000."
    } else if (total_fits >= 10000) {
      "Large design: try Quick Pilot (20) first."
    } else {
      "Ready to pilot or run."
    }
    tags$div(
      class = cls,
      tags$div(class = "snap-family", info$short_title),
      tags$div(class = "snap-counts", counts_txt),
      tags$div(class = "snap-note", note_txt)
    )
  })

  # ---- Step 1 Live Visual Model Diagram & Psychometric Curves ----
  output$step1_sem_diag_picker <- renderUI({
    choices <- c("Population model (true world)" = "population", "Baseline fitted model" = "fitted")
    if (isTRUE(input$sem_compare_models) && length(sem_competing_models())) {
      cm_nms <- names(sem_competing_models())
      choices <- c(choices, stats::setNames(cm_nms, paste0("Competing model: ", cm_nms)))
    }
    sel <- if (!is.null(input$step1_sem_diag_target) && input$step1_sem_diag_target %in% unname(choices)) {
      input$step1_sem_diag_target
    } else {
      "population"
    }
    selectInput("step1_sem_diag_target", "Diagram view", choices = choices, selected = sel)
  })
  outputOptions(output, "step1_sem_diag_picker", suspendWhenHidden = FALSE)

  draw_active_model_visual <- function(path = NULL) {
    fam <- active_family()
    if (identical(fam, "sem")) {
      cur <- tryCatch(spec(), error = function(e) NULL)
      if (is.null(cur)) {
        syn <- effective_sem_syntax()
        return(plot_sem_diagram(syn$population_model, fitted_model = syn$fitted_model, path = path))
      }
      tgt <- if (is.null(input$step1_sem_diag_target)) "population" else input$step1_sem_diag_target
      return(plot_model_diagram(cur, model_name = tgt, path = path))
    }
    if (identical(fam, "irt_models")) {
      mod <- if (is.null(input$irtm_model)) "2PL" else input$irtm_model
      J <- max(3L, min(20L, as.integer(if (is.null(input$irtm_n_items)) 6L else input$irtm_n_items)[1L]))
      a_v <- parse_numeric(if (is.null(input$irtm_a)) "0.85, 1.05, 1.25, 1.45, 1.65, 1.85" else input$irtm_a)
      b_v <- parse_numeric(if (is.null(input$irtm_b)) "-1.4, -0.85, -0.3, 0.3, 0.85, 1.4" else input$irtm_b)
      c_v <- parse_numeric(if (is.null(input$irtm_c)) "0.20" else input$irtm_c)
      d_v <- parse_numeric(if (is.null(input$irtm_d)) "0.92" else input$irtm_d)
      a_v <- if (length(a_v) && all(is.finite(a_v) & a_v > 0)) rep_len(a_v, J) else seq(0.85, 1.85, length.out = J)
      b_v <- if (length(b_v) && all(is.finite(b_v))) rep_len(b_v, J) else seq(-1.4, 1.4, length.out = J)
      c_v <- if (length(c_v) && all(is.finite(c_v))) c_v else 0.20
      d_v <- if (length(d_v) && all(is.finite(d_v))) d_v else 0.92
      K <- max(3L, min(7L, as.integer(if (is.null(input$irtm_cats)) 5L else input$irtm_cats)[1L]))
      bw <- if (is.null(input$irtm_bandwidth) || !is.finite(input$irtm_bandwidth)) 0.45 else as.numeric(input$irtm_bandwidth)[1L]
      ctype <- if (is.null(input$step1_irt_curve_type)) "all" else input$step1_irt_curve_type
      item_i <- if (is.null(input$step1_irt_item) || !is.finite(input$step1_irt_item)) 1L else as.integer(input$step1_irt_item)[1L]
      return(plot_irt_curves(model = mod, a = a_v, b = b_v, c = c_v, d = d_v, categories = K, bandwidth = bw, type = ctype, item = item_i, path = path))
    }
    if (identical(fam, "functional_forms")) {
      dgm_show <- if (is.null(input$ff_dgm)) "logit" else input$ff_dgm
      b0_show <- if (is.null(input$ff_beta0) || !is.finite(input$ff_beta0)) 0.0 else input$ff_beta0
      b1_show <- if (is.null(input$ff_beta1) || !is.finite(input$ff_beta1)) 1.3 else input$ff_beta1
      b2_show <- if (is.null(input$ff_beta2) || !is.finite(input$ff_beta2)) 3.0 else input$ff_beta2
      meth_show <- if (length(input$ff_methods)) as.character(input$ff_methods) else NULL
      return(plot_functional_forms(
        dgm = dgm_show, beta0 = b0_show, beta1 = b1_show, beta2 = b2_show,
        methods = meth_show, path = path
      ))
    }
    if (identical(fam, "irt_vs_sem")) {
      J <- max(3L, min(12L, as.integer(if (is.null(input$irt_n_items)) 5L else input$irt_n_items)[1L]))
      l_v <- parse_numeric(if (is.null(input$irt_loadings)) "0.70" else input$irt_loadings)
      lam <- if (length(l_v) && is.finite(l_v[[1L]])) min(max(l_v[[1L]], 0.20), 0.95) else 0.70
      a_eq <- rep(1.702 * lam / sqrt(1 - lam^2), J)
      b_eq <- seq(-1.0, 1.0, length.out = J)
      cat_v <- parse_numeric(if (is.null(input$irt_categories)) "2, 5" else input$irt_categories)
      K <- if (length(cat_v) && is.finite(max(cat_v))) as.integer(max(cat_v)) else 2L
      mod <- if (K >= 3L) "GRM" else "2PL"
      ctype <- if (is.null(input$step1_irt_curve_type)) "all" else input$step1_irt_curve_type
      item_i <- if (is.null(input$step1_irt_item) || !is.finite(input$step1_irt_item)) 1L else as.integer(input$step1_irt_item)[1L]
      return(plot_irt_curves(model = mod, a = a_eq, b = b_eq, categories = max(3L, K), type = ctype, item = item_i, path = path))
    }
    if (identical(fam, "ols")) {
      return(plot_model_diagram(spec(), path = path))
    }
    if (identical(fam, "reliability")) {
      J <- max(3L, min(10L, as.integer(if (is.null(input$rel_n_items)) 6L else input$rel_n_items)[1L]))
      cong <- parse_numeric(if (is.null(input$rel_cong_loadings)) "0.40, 0.55, 0.70, 0.85, 0.90, 0.45" else input$rel_cong_loadings)
      if (!length(cong) || any(!is.finite(cong))) cong <- rep(0.70, J)
      cong <- rep_len(cong, J)
      ce_df <- if (isTRUE(input$rel_vary_ce)) {
        ce_v <- parse_numeric(input$rel_ce_vals)
        nz <- ce_v[is.finite(ce_v) & abs(ce_v) > 0]
        if (length(nz)) data.frame(var_a = "y1", var_b = "y2", value = nz[[1L]], omit_in_fitted = TRUE, stringsAsFactors = FALSE) else NULL
      } else NULL
      syn_rel <- build_visual_sem_syntax(n_factors = 1L, indicators_per_factor = J, loading_values = cong, corr_resid_df = ce_df)
      return(plot_sem_diagram(syn_rel$population_model, title = "Reliability Measurement Model (Congeneric CFA)", fitted_model = syn_rel$fitted_model, path = path))
    }
    if (identical(fam, "mlm_r2")) {
      if (!is.null(path)) {
        grDevices::png(path, width = 950, height = 560, res = 110)
        on.exit(grDevices::dev.off(), add = TRUE)
      }
      t11_v <- parse_numeric(if (is.null(input$mlm_tau11)) "0.15" else input$mlm_tau11)
      return(plot_mlm_r2_visual(
        gamma10 = if (is.null(input$mlm_gamma10)) 0.50 else input$mlm_gamma10,
        gamma01 = if (is.null(input$mlm_gamma01)) 0.40 else input$mlm_gamma01,
        tau00 = if (is.null(input$mlm_tau00)) 0.40 else input$mlm_tau00,
        tau11 = if (length(t11_v) && is.finite(t11_v[[1L]])) max(t11_v) else 0.15,
        sigma2 = if (is.null(input$mlm_sigma2)) 1.0 else input$mlm_sigma2
      ))
    }
    if (identical(fam, "location_scale")) {
      if (!is.null(path)) {
        grDevices::png(path, width = 950, height = 560, res = 110)
        on.exit(grDevices::dev.off(), add = TRUE)
      }
      g1_v <- parse_numeric(if (is.null(input$ls_gamma1)) "0.40" else input$ls_gamma1)
      g1_show <- if (length(g1_v) && any(abs(g1_v) > 0)) g1_v[which.max(abs(g1_v))] else 0.40
      return(plot_location_scale_visual(
        beta0 = if (is.null(input$ls_beta0)) 0 else input$ls_beta0,
        beta1 = if (is.null(input$ls_beta1)) 0.50 else input$ls_beta1,
        gamma0 = if (is.null(input$ls_gamma0)) 0 else input$ls_gamma0,
        gamma1 = g1_show
      ))
    }
    if (identical(fam, "ordinal_logistic")) {
      if (!is.null(path)) {
        grDevices::png(path, width = 950, height = 560, res = 110)
        on.exit(grDevices::dev.off(), add = TRUE)
      }
      prof <- if (length(input$ol_thresholds)) input$ol_thresholds[[1L]] else "symmetric"
      return(plot_ordinal_logistic_visual(
        beta1 = if (is.null(input$ol_beta1)) 0.60 else input$ol_beta1,
        threshold_profile = prof
      ))
    }
    if (identical(fam, "mixture_vs_ml")) {
      if (!is.null(path)) {
        grDevices::png(path, width = 980, height = 560, res = 110)
        on.exit(grDevices::dev.off(), add = TRUE)
      }
      is_paper <- !identical(input$mix_design_mode, "custom")
      es_v <- parse_numeric(if (is.null(input$mix_effect_sizes)) "1.5" else input$mix_effect_sizes)
      rv_v <- parse_numeric(if (is.null(input$mix_resid_vars)) "0.51" else input$mix_resid_vars)
      return(plot_mixture_visual(
        minority_prop = if (is.null(input$mix_minority_prop)) 0.10 else input$mix_minority_prop,
        effect_size = if (length(es_v) && is.finite(max(es_v))) max(es_v) else 1.5,
        resid_var = if (length(rv_v) && is.finite(rv_v[[1L]])) rv_v[[1L]] else 0.51,
        condition_code = if (is.null(input$mix_preview_cond)) "C2E15V25_SmallVar" else input$mix_preview_cond,
        paper_mode = is_paper
      ))
    }
    plot_model_diagram(spec(), path = path)
  }

  output$step1_model_diagram <- renderPlot({
    draw_active_model_visual(path = NULL)
  })

  output$download_model_diagram <- downloadHandler(
    filename = function() paste0("mcsimr-", active_family(), "-diagram.png"),
    content = function(file) {
      draw_active_model_visual(path = file)
    }
  )

  output$model_plain_summary <- renderUI({
    cur <- tryCatch(spec(), error = identity)
    if (inherits(cur, "error")) {
      return(tags$div(class = "status-pill-err", conditionMessage(cur)))
    }
    grid <- cached_grid()
    bullets <- if (identical(cur$type, "sem")) {
      pars <- sem_parsed_params()
      n_fac <- if (!is.null(pars)) length(unique(pars$lhs[pars$op == "=~"])) else 0L
      n_ind <- if (!is.null(pars)) {
        if (n_fac > 0L) length(unique(pars$rhs[pars$op == "=~"])) else length(unique(pars$lhs[pars$op == "~~" & pars$lhs == pars$rhs]))
      } else NA_integer_
      obs_names <- if (!is.null(pars) && n_fac > 0L) unique(pars$rhs[pars$op == "=~"]) else character()
      cr_rows <- if (!is.null(pars) && n_fac > 0L) pars[pars$op == "~~" & pars$lhs != pars$rhs & pars$lhs %in% obs_names & pars$rhs %in% obs_names, , drop = FALSE] else NULL
      c(
        if (n_fac == 0L && !is.na(n_ind) && n_ind > 0L) {
          paste0("Data-Generating Process: Direct numerical covariance & mean matrix (", n_ind, " observed variables; no latent DGM assumed).")
        } else {
          paste0("Structure: ", n_fac, " latent factor(s), ", n_ind, " observed indicator(s).")
        },
        if (!is.null(cr_rows) && nrow(cr_rows)) {
          paste0("Population correlated residuals (", nrow(cr_rows), "): ", paste(paste(cr_rows$lhs, "~~", cr_rows$rhs), collapse = ", "), ".")
        },
        if (!is.null(cur$fitted_models) && length(cur$fitted_models) > 1L) {
          paste0("Competing fitted models (paired data): ", paste(names(cur$fitted_models), collapse = ", "), ".")
        },
        paste0("Identification: ", if (isTRUE(cur$std_lv)) "Standardized latent variance (std.lv = TRUE)" else "Marker variable (first loading fixed to 1)."),
        paste0("Indicator scale: ", if (is.null(cur$ordered)) "Continuous" else paste0("Ordinal (", cur$ordered_categories, " categories).")),
        paste0("Estimator(s): ", paste(cur$estimator, collapse = ", "), "."),
        paste0("Current factorial design: ", nrow(grid), " crossed condition(s).")
      )
    } else if (identical(cur$type, "ols")) {
      c(
        paste0("True slopes: ", paste(paste0("x", seq_along(cur$betas), " = ", cur$betas), collapse = ", "), " (intercept = ", cur$intercept, ")."),
        paste0("Fitted formula: ", cur$fitted_formula),
        paste0("Current factorial design: ", nrow(grid), " crossed condition(s).")
      )
    } else {
      c(
        paste0("Model family: ", cur$model_label, "."),
        if (!is.null(cur$method_names) && length(cur$method_names) > 1L) {
          paste0("Competing methods (paired data): ", paste(cur$method_names, collapse = ", "), ".")
        },
        paste0("Design factors: ", paste(cur$condition_cols, collapse = ", "), "."),
        paste0("Current factorial design: ", nrow(grid), " crossed condition(s).")
      )
    }
    tagList(
      tags$div(class = "status-pill-ok", "Baseline model specification is valid."),
      tags$ul(class = "summary-list", lapply(bullets, tags$li))
    )
  })
  outputOptions(output, "model_plain_summary", suspendWhenHidden = FALSE)

  output$equations <- renderUI({
    eqs <- spec_equations(spec())
    if (!length(eqs)) return(tags$p(class = "text-muted", "LaTeX equations are generated automatically for OLS and SEM models."))
    tagList(lapply(eqs, function(eq) withMathJax(sprintf("$$%s$$", eq))))
  })

  output$condition_grid_title <- renderText({
    grid <- tryCatch(cached_grid(), error = function(e) NULL)
    if (is.null(grid)) return("Design Audit & Condition Grid")
    paste0("Design Audit & Condition Grid (", nrow(grid), " crossed condition", if (nrow(grid) == 1L) "" else "s", ")")
  })

  render_design_guardrail <- function(cur, grid = NULL) {
    if (is.null(cur) || inherits(cur, "error")) return(NULL)
    if (is.null(grid)) grid <- simulation_condition_grid(cur)
    n_c <- nrow(grid)
    total_fits <- as.numeric(n_c) * as.numeric(cur$reps)
    if (n_c >= 36L) {
      tags$div(
        class = "status-pill-warn",
        paste0(
          "Large factorial design check: ", n_c, " crossed conditions (",
          format(total_fits, big.mark = ",", trim = TRUE),
          " total model fits). Review the Factor Audit Table below before running; trim levels or reuse a group label to couple rules if this exceeds your intended study design."
        )
      )
    } else if (n_c >= 24L) {
      tags$div(
        class = "status-pill-warn",
        paste0(
          "Design size check: ", n_c, " crossed conditions (",
          format(total_fits, big.mark = ",", trim = TRUE),
          " total model fits). Confirm every manipulated factor below is intentional before running."
        )
      )
    } else {
      NULL
    }
  }

  output$condition_guardrail_ui <- renderUI({
    cur <- tryCatch(spec(), error = function(e) NULL)
    grid <- tryCatch(cached_grid(), error = function(e) NULL)
    render_design_guardrail(cur, grid)
  })

  output$step3_guardrail_ui <- renderUI({
    cur <- tryCatch(spec(), error = function(e) NULL)
    grid <- tryCatch(cached_grid(), error = function(e) NULL)
    render_design_guardrail(cur, grid)
  })

  output$factor_audit_step2 <- renderTable({
    cached_audit()
  }, striped = TRUE, bordered = TRUE)

  output$factor_audit_step3 <- renderTable({
    cached_audit()
  }, striped = TRUE, bordered = TRUE)

  output$condition_breakdown_ui <- renderUI({
    cur <- tryCatch(spec(), error = function(e) NULL)
    if (is.null(cur)) return(NULL)
    grid <- cached_grid()
    cols <- setdiff(names(grid), c("condition_id", "parameter_conditions"))
    pretty_names <- c(
      fitted_model = "Competing models",
      method = "Competing methods",
      irt_model = "IRT model",
      guessing_c = "3PL/4PL guessing (c)",
      dgm = "True functional form",
      beta1 = "Focal slope (beta_1)",
      n = "Sample size (N)",
      loading = "Factor loading",
      categories = "Response categories",
      condition_code = "Harris & McCoach condition",
      effect_size = "Effect size (SD)",
      resid_var = "Minority resid. var",
      predictor_correlation = "Predictor r",
      error_sd = "Error SD",
      estimator = "Estimator",
      missing_rate = "Missing rate",
      missing_mechanism = "Missing mechanism",
      skewness = "Skewness",
      kurtosis = "Kurtosis",
      loading_pattern = "Loading pattern",
      correlated_error = "Correlated error",
      n_clusters = "Clusters (J)",
      cluster_size = "Cluster size (n_j)",
      tau11 = "Random slope var (tau_11)",
      gamma_1 = "Scale slope (gamma_1)",
      thresholds = "Thresholds"
    )
    # Collapse coupled SEM parameter_conditions groups to one representative column each
    drop_coupled <- character()
    if (identical(cur$type, "sem") && !is.null(cur$parameter_conditions) && nrow(cur$parameter_conditions)) {
      pc <- cur$parameter_conditions
      grps <- unique(pc$group)
      for (g in grps) {
        rows <- which(pc$group == g)
        lead_col <- paste0("param_", rows[[1L]])
        pretty_names[[lead_col]] <- if (length(rows) > 1L) g else pc$label[[rows[[1L]]]]
        if (length(rows) > 1L) {
          drop_coupled <- c(drop_coupled, paste0("param_", rows[-1L]))
        }
      }
    }
    cols <- setdiff(cols, drop_coupled)
    col_label <- function(cl) if (cl %in% names(pretty_names)) pretty_names[[cl]] else cl

    varying <- list()
    fixed <- character()
    for (cl in cols) {
      u <- unique(grid[[cl]])
      if (length(u) > 1L) {
        varying[[length(varying) + 1L]] <- list(label = col_label(cl), count = length(u))
      } else if (length(u) == 1L) {
        fixed <- c(fixed, paste0(col_label(cl), " = ", as.character(u[[1L]])))
      }
    }

    formula_nodes <- list()
    if (length(varying)) {
      for (i in seq_along(varying)) {
        if (i > 1L) formula_nodes[[length(formula_nodes) + 1L]] <- tags$span(class = "cond-op", "\u00d7")
        formula_nodes[[length(formula_nodes) + 1L]] <- tags$span(
          class = "cond-pill",
          paste0(varying[[i]]$label, " (", varying[[i]]$count, ")")
        )
      }
      formula_nodes[[length(formula_nodes) + 1L]] <- tags$span(class = "cond-op", "=")
    }
    formula_nodes[[length(formula_nodes) + 1L]] <- tags$span(
      class = "cond-pill cond-pill-total",
      paste0(nrow(grid), " condition", if (nrow(grid) == 1L) "" else "s")
    )

    total_fits <- as.numeric(nrow(grid)) * as.numeric(cur$reps)
    fixed_note <- if (length(fixed)) paste0("Held fixed across all conditions: ", paste(fixed, collapse = ", "), ".") else NULL
    tags$div(
      class = "cond-formula-bar",
      tags$div(class = "cond-formula-row", formula_nodes),
      tags$p(
        class = "cond-formula-note",
        paste0(
          "Each row below is one experimental condition (simulated ", cur$reps, " times = ",
          format(total_fits, big.mark = ",", trim = TRUE), " total fitted models). ",
          "Add comma-separated values or check competing models on the left to watch the formula update."
        ),
        if (!is.null(fixed_note)) tagList(tags$br(), fixed_note) else NULL
      )
    )
  })

  output$condition_grid_preview <- renderTable({
    cur <- spec()
    grid <- cached_grid()
    cols <- setdiff(names(grid), c("condition_id", "parameter_conditions"))
    pretty <- c(
      condition_id = "Condition",
      fitted_model = "Model",
      method = "Method",
      irt_model = "IRT Model",
      guessing_c = "Guessing (c)",
      dgm = "True DGM",
      beta1 = "Slope (beta_1)",
      n = "N",
      loading = "Loading",
      categories = "Categories",
      condition_code = "Paper condition",
      effect_size = "Effect (SD)",
      resid_var = "Resid. var",
      predictor_correlation = "Predictor r",
      error_sd = "Error SD",
      estimator = "Estimator",
      missing_rate = "Missing rate",
      missing_mechanism = "Mechanism",
      skewness = "Skewness",
      kurtosis = "Kurtosis",
      loading_pattern = "Loading pattern",
      correlated_error = "Corr. error",
      n_clusters = "Clusters (J)",
      cluster_size = "Cluster size",
      tau11 = "tau_11",
      gamma_1 = "gamma_1",
      thresholds = "Thresholds"
    )
    drop_coupled <- character()
    if (identical(cur$type, "sem") && !is.null(cur$parameter_conditions) && nrow(cur$parameter_conditions)) {
      pc <- cur$parameter_conditions
      for (g in unique(pc$group)) {
        rows <- which(pc$group == g)
        lead_col <- paste0("param_", rows[[1L]])
        pretty[[lead_col]] <- if (length(rows) > 1L) g else pc$label[[rows[[1L]]]]
        if (length(rows) > 1L) drop_coupled <- c(drop_coupled, paste0("param_", rows[-1L]))
      }
    }
    cols <- setdiff(cols, drop_coupled)
    varying_cols <- cols[vapply(cols, function(cl) length(unique(grid[[cl]])) > 1L, logical(1L))]
    show_cols <- c("condition_id", if (length(varying_cols)) varying_cols else cols)
    out <- grid[, show_cols, drop = FALSE]
    names(out) <- ifelse(names(out) %in% names(pretty), unname(pretty[names(out)]), names(out))
    out
  }, striped = TRUE, bordered = TRUE)

  # ---- Step 3: Replication planner & Pre-flight check ----
  observeEvent(input$plan_metric, {
    a <- if (!is.null(input$alpha) && is.finite(input$alpha)) input$alpha else 0.05
    if (!identical(input$plan_metric, "bias")) {
      exp_v <- switch(input$plan_metric, coverage = round(1 - a, 3), type_i_error = round(a, 3), 0.50)
      updateNumericInput(session, "plan_expected", value = exp_v)
    }
  }, ignoreInit = TRUE)

  current_replication_plan <- reactive({
    metric <- if (is.null(input$plan_metric)) "coverage" else input$plan_metric
    mcse <- if (is.null(input$plan_mcse) || !is.finite(input$plan_mcse)) 0.005 else input$plan_mcse
    conv <- if (is.null(input$plan_conv) || !is.finite(input$plan_conv)) 1 else input$plan_conv
    tryCatch(
      if (identical(metric, "bias")) {
        emp_se <- if (is.null(input$plan_emp_se) || !is.finite(input$plan_emp_se)) 0.10 else input$plan_emp_se
        plan_replications(target_mcse = mcse, metric = "bias", empirical_se = emp_se, convergence_rate = conv)
      } else {
        exp_val <- if (is.null(input$plan_expected) || !is.finite(input$plan_expected)) NULL else input$plan_expected
        plan_replications(target_mcse = mcse, metric = metric, expected = exp_val, convergence_rate = conv)
      },
      error = identity
    )
  })

  output$replication_plan_ui <- renderUI({
    pl <- current_replication_plan()
    if (inherits(pl, "error")) return(tags$div(class = "status-pill-err", conditionMessage(pl)))
    tags$div(
      class = "status-pill-ok",
      paste0("Recommended: ", format(pl$recommended_reps, big.mark = ","), " replications per condition (target ", pl$metric, " MCSE \u2264 ", pl$target_mcse, ").")
    )
  })

  observeEvent(input$apply_planned_reps, {
    pl <- current_replication_plan()
    if (!inherits(pl, "error")) updateNumericInput(session, "reps", value = pl$recommended_reps)
  })

  observeEvent(input$reset_alpha_btn, {
    updateNumericInput(session, "alpha", value = 0.05)
    showNotification("Significance level (alpha) reset to 0.05.", type = "message", duration = 3)
  })

  output$preflight_banner <- renderUI({
    val <- cached_preflight()
    if (any(val$level == "error")) {
      tags$div(class = "status-pill-err", "Blocking design issue found: fix before running.")
    } else if (any(val$level == "warning")) {
      tags$div(class = "status-pill-warn", "Ready to run, with warning(s) to review below.")
    } else {
      tags$div(class = "status-pill-ok", "All pre-flight design checks passed.")
    }
  })

  output$preflight_table <- renderTable({
    cached_preflight()
  }, striped = TRUE, bordered = TRUE)

  output$metric_glossary <- renderTable({
    metric_catalog(active_engine())
  }, striped = TRUE, bordered = TRUE)

  # ---- Run simulation (non-blocking background process with live Elapsed/ETA & Stop) ----
  active_run <- reactiveVal(NULL)
  run_poll_tick <- reactiveVal(0L)

  format_elapsed_clock <- function(sec) {
    sec <- max(0, as.numeric(sec))
    if (!is.finite(sec)) return("0:00")
    s <- as.integer(floor(sec))
    h <- s %/% 3600L
    m <- (s %% 3600L) %/% 60L
    r <- s %% 60L
    if (h > 0L) sprintf("%dh %02dm %02ds", h, m, r) else if (m > 0L) sprintf("%dm %02ds", m, r) else sprintf("0:%02d", r)
  }

  read_live_progress <- function(run_info) {
    if (is.null(run_info) || !dir.exists(run_info$progress_dir)) {
      return(list(n_done = 0L, last_label = NULL, mean_dur = NA_real_))
    }
    files <- list.files(run_info$progress_dir, pattern = "^done_[0-9]+\\.txt$", full.names = TRUE)
    n_done <- length(files)
    if (!n_done) return(list(n_done = 0L, last_label = NULL, mean_dur = NA_real_))
    mtimes <- file.info(files)$mtime
    latest_f <- files[which.max(mtimes)]
    last_line <- tryCatch(readLines(latest_f, warn = FALSE)[1L], error = function(e) "")
    parts <- strsplit(last_line, "\t", fixed = TRUE)[[1L]]
    last_lbl <- if (length(parts) >= 2L) parts[2L] else basename(latest_f)
    list(n_done = n_done, last_label = last_lbl)
  }

  kill_active_run <- function(silent = FALSE) {
    run_info <- isolate(active_run())
    if (is.null(run_info)) return(invisible(FALSE))
    el <- as.numeric(difftime(Sys.time(), run_info$started, units = "secs"))
    prog <- read_live_progress(run_info)

    # Signal cooperative cancel + terminate exact runner PID & all PSOCK worker PIDs
    if (dir.exists(run_info$progress_dir)) {
      tryCatch(writeLines("CANCEL", file.path(run_info$progress_dir, "CANCEL")), error = function(e) NULL)
    }
    pids <- integer()
    if (file.exists(run_info$pid_file)) {
      rp <- suppressWarnings(as.integer(readLines(run_info$pid_file, warn = FALSE)))
      pids <- c(pids, rp[is.finite(rp) & rp > 0L])
    }
    if (file.exists(run_info$worker_pids_file)) {
      wp <- suppressWarnings(as.integer(readLines(run_info$worker_pids_file, warn = FALSE)))
      pids <- c(pids, wp[is.finite(wp) & wp > 0L])
    }
    pids <- unique(pids)
    if (length(pids)) {
      if (identical(.Platform$OS.type, "windows")) {
        for (p in pids) {
          tryCatch(system2("taskkill", c("/PID", as.character(p), "/T", "/F"), stdout = FALSE, stderr = FALSE), error = function(e) NULL)
        }
      } else {
        tryCatch(tools::pskill(pids, signal = 15L), error = function(e) NULL)
        Sys.sleep(0.25)
        tryCatch(tools::pskill(pids, signal = 9L), error = function(e) NULL)
      }
    }
    active_run(NULL)
    tryCatch(session$sendCustomMessage("mc_running", list(active = FALSE)), error = function(e) NULL)
    unlink(run_info$run_dir, recursive = TRUE)
    if (!isTRUE(silent)) {
      ckpt_note <- if (!is.null(run_info$checkpoint_dir) && prog$n_done > 0L) {
        " Completed conditions remain saved in your checkpoint folder (turn on Resume in Run settings to continue)."
      } else {
        ""
      }
      showNotification(
        sprintf(
          "Simulation stopped after %s (%d of %d conditions finished).%s",
          format_elapsed_clock(el), prog$n_done, run_info$total, ckpt_note
        ),
        type = "warning",
        duration = 8
      )
    }
    invisible(TRUE)
  }

  session$onSessionEnded(function() {
    kill_active_run(silent = TRUE)
  })

  finalize_completed_study <- function(res, n_total_cond, elapsed_all) {
    study(res)
    if (!is.null(res$run_manifest) && nrow(res$run_manifest)) {
      manifest(res$run_manifest)
    }
    sm_p <- summary(res, metrics = c("empirical_se", "convergence_rate"))
    se_v <- sm_p$empirical_se[is.finite(sm_p$empirical_se) & sm_p$empirical_se > 0]
    if (length(se_v)) updateNumericInput(session, "plan_emp_se", value = round(max(se_v), 4))
    cv_v <- sm_p$convergence_rate[is.finite(sm_p$convergence_rate) & sm_p$convergence_rate > 0]
    if (length(cv_v)) updateNumericInput(session, "plan_conv", value = round(min(cv_v), 3))
    showNotification(
      sprintf("Simulation complete: %d condition(s) finished in %s.", n_total_cond, format_elapsed_clock(elapsed_all)),
      type = "message",
      duration = 6
    )
    nav_select("main_tabs", "step4", session = session)
    if (is_classification_study(res)) {
      nav_select("results_subtabs", "classification", session = session)
    } else {
      nav_select("results_subtabs", "visualizations", session = session)
    }
  }

  observe({
    run_info <- active_run()
    if (is.null(run_info)) return()
    on.exit({
      if (!is.null(isolate(active_run()))) invalidateLater(500, session)
    }, add = TRUE)
    run_poll_tick(isolate(run_poll_tick()) + 1L)

    if (file.exists(run_info$status_file)) {
      st_txt <- tryCatch(trimws(readLines(run_info$status_file, warn = FALSE)[1L]), error = function(e) "")
      elapsed_all <- as.numeric(difftime(Sys.time(), run_info$started, units = "secs"))
      if (identical(st_txt, "DONE") && file.exists(run_info$result_file)) {
        res <- tryCatch(readRDS(run_info$result_file), error = identity)
        active_run(NULL)
        tryCatch(session$sendCustomMessage("mc_running", list(active = FALSE)), error = function(e) NULL)
        unlink(run_info$run_dir, recursive = TRUE)
        if (inherits(res, "error")) {
          showNotification(paste0("Failed reading simulation result: ", conditionMessage(res)), type = "error", duration = NULL)
        } else {
          finalize_completed_study(res, run_info$total, elapsed_all)
        }
      } else if (identical(st_txt, "ERROR")) {
        err_msg <- if (file.exists(run_info$error_file)) {
          paste(readLines(run_info$error_file, warn = FALSE), collapse = "\n")
        } else {
          "Background simulation process failed."
        }
        active_run(NULL)
        tryCatch(session$sendCustomMessage("mc_running", list(active = FALSE)), error = function(e) NULL)
        unlink(run_info$run_dir, recursive = TRUE)
        showNotification(err_msg, type = "error", duration = NULL)
      }
    }
  })

  output$sidebar_stop_ui <- renderUI({
    if (is.null(active_run())) return(NULL)
    actionButton("sidebar_stop_sim_btn", "Stop Simulation", class = "btn-mc-stop w-100 mb-2")
  })
  outputOptions(output, "sidebar_stop_ui", suspendWhenHidden = FALSE)

  output$live_run_banner <- renderUI({
    run_info <- active_run()
    if (is.null(run_info)) return(NULL)
    run_poll_tick()
    el <- max(0, as.numeric(difftime(Sys.time(), run_info$started, units = "secs")))
    prog <- read_live_progress(run_info)
    n_done <- min(prog$n_done, run_info$total)
    pct <- if (run_info$total > 0L) round(100 * n_done / run_info$total) else 0L
    bar_w <- max(4L, min(100L, pct))
    eta_txt <- if (n_done <= 0L) {
      "Estimating after first condition finishes..."
    } else if (n_done >= run_info$total) {
      "Finalizing summary & tables..."
    } else {
      rem_sec <- (run_info$total - n_done) * (el / n_done)
      paste0("~", format_elapsed_clock(rem_sec), " remaining")
    }
    last_txt <- if (!is.null(prog$last_label) && nzchar(prog$last_label)) {
      paste0("Last finished: ", prog$last_label)
    } else {
      "Launching workers & running first conditions..."
    }
    tags$div(
      class = "live-run-banner",
      tags$div(
        class = "live-run-top",
        tags$div(
          class = "live-run-title",
          tags$span(class = "spinner-border spinner-border-sm text-danger", role = "status"),
          run_info$label
        ),
        actionButton("stop_sim_btn", "Stop Simulation", class = "btn-mc-stop btn-sm")
      ),
      tags$div(
        class = "live-run-track",
        tags$div(class = "live-run-fill", style = paste0("width: ", bar_w, "%;"))
      ),
      tags$div(
        class = "live-run-meta",
        tags$span(tags$strong(paste0(n_done, " / ", run_info$total, " conditions (", pct, "%)"))),
        tags$span(tags$strong("Elapsed: "), format_elapsed_clock(el)),
        tags$span(tags$strong("ETA: "), eta_txt),
        tags$span(tags$strong("Workers: "), run_info$workers),
        tags$span(last_txt)
      )
    )
  })
  outputOptions(output, "live_run_banner", suspendWhenHidden = FALSE)

  observeEvent(input$stop_sim_btn, kill_active_run(silent = FALSE))
  observeEvent(input$sidebar_stop_sim_btn, kill_active_run(silent = FALSE))

  execute_study <- function(pilot = FALSE) {
    if (!is.null(active_run())) {
      showNotification("A simulation is already running. Click Stop Simulation to cancel it first.", type = "warning", duration = 5)
      return(invisible(NULL))
    }
    cur <- tryCatch(spec(), error = identity)
    if (inherits(cur, "error")) {
      msg <- conditionMessage(cur)
      if (!nzchar(msg)) msg <- "Please resolve the highlighted design input before running."
      showNotification(
        paste0("Cannot start simulation: ", msg),
        type = "error",
        duration = 10
      )
      return(invisible(NULL))
    }
    ckpt <- input$checkpoint_dir
    pilot_single_pop <- FALSE
    if (pilot) {
      if (identical(as.integer(cur$reps), 1L) && identical(active_family(), "mixture_vs_ml") &&
          !is.null(cur$conditions$n) && any(cur$conditions$n > 2000L)) {
        cur$conditions$n <- pmin(as.integer(cur$conditions$n), 1000L)
        cur$n <- sort(unique(cur$conditions$n))
        pilot_single_pop <- TRUE
      } else {
        cur$reps <- min(20L, as.integer(cur$reps))
      }
      ckpt <- NULL
    } else if (!is.null(ckpt) && nzchar(trimws(ckpt))) {
      ckpt <- tryCatch(
        validate_safe_output_path(ckpt, app_output_dir, "Checkpoint directory"),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = NULL)
          NULL
        }
      )
      if (is.null(ckpt)) return(invisible(NULL))
    }
    n_total_cond <- tryCatch(nrow(simulation_condition_grid(cur)), error = function(e) 1L)
    label <- if (pilot_single_pop) {
      "Running instant single-population preview (N = 1,000, 1 draw)"
    } else if (pilot) {
      paste0("Running quick pilot (", cur$reps, " reps/condition)")
    } else if (identical(as.integer(cur$reps), 1L)) {
      paste0("Running single large pseudo-population (", n_total_cond, " conditions, 1 draw)")
    } else {
      paste0("Running full Monte Carlo simulation (", n_total_cond, " conditions \u00d7 ", cur$reps, " reps)")
    }

    # Synchronous execution inside testServer / unit tests; non-blocking background
    # Rscript process in live browser sessions so Elapsed, ETA, and Stop work cleanly.
    use_sync <- inherits(session, "MockShinySession") || isTRUE(getOption("mcsimr.sync_app_runs", FALSE))
    if (use_sync) {
      t_start <- proc.time()[["elapsed"]]
      tryCatch({
        res <- run_simulation_study(
          cur,
          workers = active_workers(),
          checkpoint_dir = ckpt,
          resume = isTRUE(input$resume_checkpoints)
        )
        finalize_completed_study(res, n_total_cond, proc.time()[["elapsed"]] - t_start)
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = NULL)
      })
      return(invisible(NULL))
    }

    run_dir <- tempfile("mcsimr-bg-")
    progress_dir <- file.path(run_dir, "progress")
    dir.create(progress_dir, recursive = TRUE, showWarnings = FALSE)
    input_file <- file.path(run_dir, "input.rds")
    result_file <- file.path(run_dir, "result.rds")
    status_file <- file.path(run_dir, "status.txt")
    error_file <- file.path(run_dir, "error.txt")
    pid_file <- file.path(run_dir, "runner.pid")
    worker_pids_file <- file.path(run_dir, "worker_pids.txt")
    runner_script <- file.path(run_dir, "runner.R")

    saveRDS(
      list(
        spec = cur,
        workers = active_workers(),
        checkpoint_dir = ckpt,
        resume = isTRUE(input$resume_checkpoints),
        progress_dir = progress_dir,
        worker_pids_file = worker_pids_file,
        result_file = result_file,
        status_file = status_file,
        error_file = error_file,
        pid_file = pid_file
      ),
      input_file
    )
    runner_lines <- c(
      sprintf("inp <- readRDS(%s)", deparse(input_file)),
      "writeLines(as.character(Sys.getpid()), inp$pid_file, useBytes = TRUE)",
      "options(mcsimr.progress_dir = inp$progress_dir, mcsimr.worker_pids_file = inp$worker_pids_file)",
      "suppressPackageStartupMessages(library(mcsimr))",
      "tryCatch({",
      "  res <- mcsimr::run_simulation_study(inp$spec, workers = inp$workers, checkpoint_dir = inp$checkpoint_dir, resume = inp$resume)",
      "  tmp_r <- paste0(inp$result_file, '.tmp')",
      "  saveRDS(res, tmp_r)",
      "  file.rename(tmp_r, inp$result_file)",
      "  writeLines('DONE', inp$status_file, useBytes = TRUE)",
      "}, error = function(e) {",
      "  writeLines(conditionMessage(e), inp$error_file, useBytes = TRUE)",
      "  writeLines('ERROR', inp$status_file, useBytes = TRUE)",
      "})"
    )
    writeLines(runner_lines, runner_script, useBytes = TRUE)

    rscript_bin <- file.path(R.home("bin"), if (identical(.Platform$OS.type, "windows")) "Rscript.exe" else "Rscript")
    tryCatch({
      system2(
        rscript_bin,
        args = c("--vanilla", runner_script),
        wait = FALSE,
        stdout = file.path(run_dir, "stdout.log"),
        stderr = file.path(run_dir, "stderr.log")
      )
      tryCatch(session$sendCustomMessage("mc_running", list(active = TRUE, label = label)), error = function(e) NULL)
      active_run(list(
        run_dir = run_dir,
        progress_dir = progress_dir,
        result_file = result_file,
        status_file = status_file,
        error_file = error_file,
        pid_file = pid_file,
        worker_pids_file = worker_pids_file,
        checkpoint_dir = ckpt,
        total = n_total_cond,
        workers = active_workers(),
        label = label,
        started = Sys.time()
      ))
    }, error = function(e) {
      unlink(run_dir, recursive = TRUE)
      showNotification(paste0("Could not launch background simulation runner: ", conditionMessage(e)), type = "error", duration = NULL)
    })
  }

  observeEvent(input$run, execute_study(pilot = FALSE))
  observeEvent(input$step3_run, execute_study(pilot = FALSE))
  observeEvent(input$run_pilot, execute_study(pilot = TRUE))
  observeEvent(input$step3_pilot, execute_study(pilot = TRUE))

  observeEvent(input$refresh_manifest, {
    tryCatch({
      safe_ckpt <- validate_safe_output_path(input$checkpoint_dir, app_output_dir, "Checkpoint directory")
      manifest(read_run_manifest(safe_ckpt))
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  observeEvent(input$retry_failed, {
    tryCatch({
      safe_ckpt <- validate_safe_output_path(input$checkpoint_dir, app_output_dir, "Checkpoint directory")
      retry_failed_conditions(spec(), checkpoint_dir = safe_ckpt, workers = active_workers())
      manifest(read_run_manifest(safe_ckpt))
      showNotification("Failed conditions retried.", type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  # ---- Step 4: Results, plots & diagnostics ----
  output$results_empty_state <- renderUI({
    if (!is.null(study())) return(NULL)
    tags$div(
      class = "empty-state",
      tags$h5("No simulation results yet"),
      tags$p(class = "text-muted", "Click Quick Pilot (20 reps) or Run Full Simulation in the sidebar to inspect recovery curves, APA tables, and diagnostics.")
    )
  })

  output$results_kpi_strip <- renderUI({
    req(study())
    st <- study()
    sm <- st$summary
    n_cond <- length(unique(st$raw_results$condition_id))
    min_conv <- if ("convergence_rate" %in% names(sm) && any(is.finite(sm$convergence_rate))) {
      paste0(round(100 * min(sm$convergence_rate, na.rm = TRUE), 1), "%")
    } else "N/A"
    is_clf <- is_classification_study(st)
    metric4_lbl <- if (identical(st$spec$type, "sem")) {
      "Max improper rate"
    } else if (is_clf) {
      "Best minority PPV"
    } else {
      "Max |bias|"
    }
    metric4_val <- if (identical(st$spec$type, "sem") && "improper_solution_rate" %in% names(sm) && any(is.finite(sm$improper_solution_rate))) {
      paste0(round(100 * max(sm$improper_solution_rate, na.rm = TRUE), 1), "%")
    } else if (is_clf && "mean_estimate" %in% names(sm)) {
      ppv_vals <- sm$mean_estimate[sm$term == "ppv" & is.finite(sm$mean_estimate)]
      if (length(ppv_vals)) paste0(round(100 * max(ppv_vals), 1), "%") else "N/A"
    } else if ("bias" %in% names(sm) && any(is.finite(sm$bias))) {
      formatC(max(abs(sm$bias), na.rm = TRUE), format = "f", digits = 3)
    } else "N/A"
    rt_val <- "N/A"
    if ("runtime_sec" %in% names(st$raw_results)) {
      key <- paste(st$raw_results$condition_id, st$raw_results$rep_id, sep = "|")
      rt_vec <- st$raw_results$runtime_sec[!duplicated(key)]
      rt_vec <- rt_vec[is.finite(rt_vec)]
      if (length(rt_vec)) {
        rt_val <- paste0(formatC(mean(rt_vec), format = "f", digits = 3), " s")
      }
    }
    dec <- if (nrow(st$readiness_decision)) st$readiness_decision$decision_label[[1L]] else "Review"
    tags$div(
      class = "kpi-grid",
      tags$div(class = "kpi-box", tags$div(class = "kpi-label", "Design run"), tags$div(class = "kpi-value", paste0(n_cond, " \u00d7 ", st$spec$reps))),
      tags$div(class = "kpi-box", tags$div(class = "kpi-label", "Min convergence"), tags$div(class = "kpi-value", min_conv)),
      tags$div(class = "kpi-box", tags$div(class = "kpi-label", metric4_lbl), tags$div(class = "kpi-value", metric4_val)),
      tags$div(class = "kpi-box", tags$div(class = "kpi-label", "Avg time / rep"), tags$div(class = "kpi-value", rt_val)),
      tags$div(class = "kpi-box", tags$div(class = "kpi-label", "Readiness"), tags$div(class = "kpi-value", dec))
    )
  })

  observeEvent(study(), {
    req(study())
    sm <- study()$summary
    avail <- intersect(metric_catalog(study()$spec$type)$metric, names(sm))
    if (length(avail)) {
      finite_avail <- avail[vapply(avail, function(m) any(is.finite(sm[[m]])), logical(1L))]
      pick_from <- if (length(finite_avail)) finite_avail else avail
      sel <- if (isTRUE(input$plot_metric %in% pick_from)) input$plot_metric else pick_from[[1L]]
      updateSelectInput(session, "plot_metric", choices = avail, selected = sel)
    }
  })

  cached_clf_table <- reactive({
    req(study())
    if (!is_classification_study(study())) return(NULL)
    classification_summary_table(study())
  })

  output$clf_cond_ui <- renderUI({
    tbl <- cached_clf_table()
    if (is.null(tbl)) return(NULL)
    conds <- unique(tbl$Condition)
    selectInput("clf_condition_filter", "Study condition", choices = conds, selected = conds[[1L]])
  })

  output$clf_table <- renderTable({
    req(study())
    tbl <- cached_clf_table()
    if (is.null(tbl)) {
      return(data.frame(Note = "Run a classification study (such as Harris & McCoach, 2025) to inspect confusion matrices and PPV/Sensitivity/Specificity.", stringsAsFactors = FALSE))
    }
    tbl
  }, striped = TRUE, bordered = TRUE, digits = 3)

  output$clf_plot <- renderPlot({
    req(study())
    validate(need(is_classification_study(study()), "Run a classification study (such as Mixture vs. ML) to view confusion matrices and classification profiles."))
    cf <- if (is.null(input$clf_condition_filter)) NULL else input$clf_condition_filter
    view <- if (is.null(input$clf_view)) "cm_grid" else input$clf_view
    if (identical(view, "profile")) {
      plot_classification_profile(study(), condition_filter = cf)
    } else {
      plot_confusion_matrices_grid(study(), condition_filter = cf)
    }
  }, res = 104)

  output$download_clf_png <- downloadHandler(
    filename = function() paste0("mcsimr-classification-", if (identical(input$clf_view, "profile")) "profile" else "confusion-matrices", ".png"),
    content = function(file) {
      req(study(), is_classification_study(study()))
      cf <- if (is.null(input$clf_condition_filter)) NULL else input$clf_condition_filter
      view <- if (is.null(input$clf_view)) "cm_grid" else input$clf_view
      grDevices::png(file, width = 1800, height = 1150, res = 160)
      on.exit(grDevices::dev.off(), add = TRUE)
      if (identical(view, "profile")) {
        plot_classification_profile(study(), condition_filter = cf)
      } else {
        plot_confusion_matrices_grid(study(), condition_filter = cf)
      }
    }
  )

  output$download_clf_csv <- downloadHandler(
    filename = function() "mcsimr-classification-confusion-table.csv",
    content = function(file) {
      tbl <- cached_clf_table()
      req(!is.null(tbl))
      utils::write.csv(tbl, file, row.names = FALSE)
    }
  )

  output$plot_term_ui <- renderUI({
    req(study())
    sm <- study()$summary
    terms <- unique(sm$term)
    is_single <- input$plot_type %in% c("boxplot", "zip")
    n_cmp <- if ("method" %in% names(sm)) length(unique(sm$method)) else if ("fitted_model" %in% names(sm)) length(unique(sm$fitted_model)) else 1L
    def_sel <- if (is_single || (n_cmp > 4L && length(terms) > 1L)) terms[[1L]] else terms
    selectInput(
      "plot_terms",
      if (is_single) "Parameter (single)" else "Parameters",
      choices = terms,
      selected = def_sel,
      multiple = !is_single
    )
  })

  output$plot_zip_cond_ui <- renderUI({
    req(study())
    grid <- simulation_condition_grid(study()$spec)
    cols <- setdiff(names(grid), c("condition_id", "parameter_conditions"))
    varying <- cols[vapply(cols, function(cl) length(unique(grid[[cl]])) > 1L, logical(1L))]
    short <- c(fitted_model = "model", method = "method", n = "N", estimator = "est", missing_rate = "miss", predictor_correlation = "r", error_sd = "sd")
    short_nm <- ifelse(varying %in% names(short), unname(short[varying]), varying)
    lbls <- if (length(varying)) {
      apply(grid[, varying, drop = FALSE], 1L, function(r) {
        paste(paste0(short_nm, "=", trimws(as.character(r))), collapse = ", ")
      })
    } else {
      paste("Cond", grid$condition_id)
    }
    choices <- stats::setNames(as.character(grid$condition_id), paste0("#", grid$condition_id, ": ", lbls))
    selectInput("plot_zip_cond", "Condition", choices = choices, selected = choices[[1L]])
  })

  output$plot_metric_help <- renderUI({
    req(study())
    ptype <- if (is.null(input$plot_type)) "line" else input$plot_type
    if (identical(ptype, "boxplot")) {
      return(tags$p(
        class = "text-muted mt-2", style = "font-size:0.82rem;",
        tags$strong("Box-and-whisker plot: "),
        "Shows the full sampling distribution (median, IQR, whiskers, outliers) of replication-level estimates across conditions alongside the dashed population truth line."
      ))
    }
    if (identical(ptype, "zip")) {
      return(tags$p(
        class = "text-muted mt-2", style = "font-size:0.82rem;",
        tags$strong("Zip plot (Morris et al., 2019): "),
        "Ranks replication confidence intervals by |z| from the truth. Blue intervals cover the true value; red intervals miss; horizontal green line marks nominal coverage."
      ))
    }
    if (identical(ptype, "irt_curves")) {
      return(tags$p(
        class = "text-muted mt-2", style = "font-size:0.82rem;",
        tags$strong("IRT Psychometric Suite (1PL\u20134PL, GRM, PCM, RSM, NRM, MIRT, NIRT): "),
        "Displays Item / Category Response Curves, 2D MIRT contours & MDISC biplots, NIRT 95% kernel bands, Fisher Item Information (IIF), Test Information (TIF) with SEM(theta), and Test Characteristic Curve (TCC)."
      ))
    }
    req(input$plot_metric)
    cat_tbl <- metric_catalog(study()$spec$type)
    hit <- cat_tbl$description[cat_tbl$metric == input$plot_metric]
    if (!length(hit)) return(NULL)
    prefix <- if (identical(ptype, "forest")) paste0("MCSE forest (", input$plot_metric, "): ") else paste0(input$plot_metric, ": ")
    tags$p(class = "text-muted mt-2", style = "font-size:0.82rem;", tags$strong(prefix), hit[[1L]])
  })

  draw_step4_irt_curves <- function(path = NULL) {
    mod <- if (is.null(input$plot_irt_model)) "2PL" else input$plot_irt_model
    view <- if (is.null(input$plot_irt_view)) "all" else input$plot_irt_view
    item_i <- if (is.null(input$plot_irt_item) || !is.finite(input$plot_irt_item)) 1L else as.integer(input$plot_irt_item)[1L]
    J <- max(3L, min(20L, as.integer(if (is.null(input$irtm_n_items)) 6L else input$irtm_n_items)[1L]))
    a_v <- parse_numeric(if (is.null(input$irtm_a)) "0.85, 1.05, 1.25, 1.45, 1.65, 1.85" else input$irtm_a)
    b_v <- parse_numeric(if (is.null(input$irtm_b)) "-1.4, -0.85, -0.3, 0.3, 0.85, 1.4" else input$irtm_b)
    c_v <- parse_numeric(if (is.null(input$irtm_c)) "0.20" else input$irtm_c)
    d_v <- parse_numeric(if (is.null(input$irtm_d)) "0.92" else input$irtm_d)
    a_v <- if (length(a_v) && all(is.finite(a_v) & a_v > 0)) rep_len(a_v, J) else seq(0.85, 1.85, length.out = J)
    b_v <- if (length(b_v) && all(is.finite(b_v))) rep_len(b_v, J) else seq(-1.4, 1.4, length.out = J)
    c_v <- if (length(c_v) && all(is.finite(c_v))) c_v else 0.20
    d_v <- if (length(d_v) && all(is.finite(d_v))) d_v else 0.92
    K <- max(3L, min(7L, as.integer(if (is.null(input$irtm_cats)) 5L else input$irtm_cats)[1L]))
    bw <- if (is.null(input$irtm_bandwidth) || !is.finite(input$irtm_bandwidth)) 0.45 else as.numeric(input$irtm_bandwidth)[1L]
    plot_irt_curves(model = mod, a = a_v, b = b_v, c = c_v, d = d_v, categories = K, bandwidth = bw, type = view, item = item_i, path = path)
  }

  output$metric_plot <- renderPlot({
    req(study())
    ptype <- if (is.null(input$plot_type)) "line" else input$plot_type
    sel_terms <- input$plot_terms
    first_term <- if (length(sel_terms)) sel_terms[[1L]] else NULL
    if (identical(ptype, "irt_curves")) {
      draw_step4_irt_curves(path = NULL)
    } else if (identical(ptype, "boxplot")) {
      plot_estimates_boxplot(study()$raw_results, term = first_term)
    } else if (identical(ptype, "zip")) {
      cid <- suppressWarnings(as.integer(input$plot_zip_cond)[1L])
      if (is.na(cid)) cid <- NULL
      plot_zip(study()$raw_results, term = first_term, condition_id = cid)
    } else if (identical(ptype, "forest")) {
      req(input$plot_metric %in% names(study()$summary))
      plot_metric_forest(study()$summary, metric = input$plot_metric, term = sel_terms)
    } else if (identical(ptype, "heatmap")) {
      req(input$plot_metric %in% names(study()$summary))
      plot_metric_heatmap(study()$summary, metric = input$plot_metric, term = sel_terms)
    } else {
      req(input$plot_metric %in% names(study()$summary))
      plot_metric(study()$summary, metric = input$plot_metric, term = sel_terms)
    }
  })

  output$apa_pretty <- renderUI({ req(study()); apa_table_ui(study()$apa_tables) })
  output$summary_table <- renderTable({ req(study()); study()$summary }, striped = TRUE, bordered = TRUE, digits = 4)
  output$timing_summary_table <- renderTable({ req(study()); build_timing_summary_table(study()) }, striped = TRUE, bordered = TRUE)
  output$diagnostics_table <- renderTable({ req(study()); study()$diagnostics }, striped = TRUE, bordered = TRUE)
  output$diagnostics_plot <- renderPlot({ req(study()); plot_diagnostics(study()$diagnostics) })
  output$recommendations_table <- renderTable({ req(study()); study()$publication_recommendations }, striped = TRUE, bordered = TRUE)
  output$checklist_table <- renderTable({ req(study()); study()$reporting_checklist }, striped = TRUE, bordered = TRUE)
  output$truth_map_table <- renderTable({
    req(study())
    tm <- study()$truth_map
    if (!nrow(tm)) data.frame(message = "Truth map applies to SEM studies.", stringsAsFactors = FALSE) else tm
  }, striped = TRUE, bordered = TRUE)
  output$missingness_table <- renderTable({
    req(study())
    md <- study()$missingness_diagnostics
    if (!nrow(md)) data.frame(message = "No missingness was imposed in this run.", stringsAsFactors = FALSE) else md
  }, striped = TRUE, bordered = TRUE, digits = 4)
  output$repro_table <- renderTable({
    req(study())
    r <- study()$reproducibility
    data.frame(
      field = c("Study", "Engine", "Seed", "Spec checksum", "R", "Platform"),
      value = c(r$study_name, r$study_type, r$seed, r$spec_checksum, r$r$version, r$r$platform),
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, bordered = TRUE)
  active_manifest <- reactive({
    cur <- manifest()
    if (!nrow(cur)) cur <- read_run_manifest(input$checkpoint_dir)
    cur
  })

  output$run_manifest_table <- renderTable({
    cur <- active_manifest()
    if (!nrow(cur)) return(data.frame(message = "No checkpoints written yet (Quick Pilot skips checkpoints).", stringsAsFactors = FALSE))
    keep <- intersect(c("condition_id", "status", "attempts", "n_rows", "duration_seconds", "resumed_from_checkpoint", "error"), names(cur))
    cur[, keep, drop = FALSE]
  }, striped = TRUE, bordered = TRUE)
  output$runtime_estimate_table <- renderTable({
    cur <- active_manifest()
    out <- runtime_estimate_from_manifest(cur)
    if (!nrow(out)) data.frame(message = "Run a checkpointed study to estimate total runtime.", stringsAsFactors = FALSE) else out
  }, striped = TRUE, bordered = TRUE, digits = 2)

  # ---- Step 5: Code, Methods & Quarto Export ----
  cached_r_code <- reactive({
    simulation_code(spec(), workers = active_workers(), checkpoint_dir = input$checkpoint_dir, resume = TRUE)
  })

  cached_methods_text <- reactive({
    if (!is.null(study())) study()$methods_text else simulation_methods_text(spec())
  })

  output$r_code_out <- renderText({
    cached_r_code()
  })

  output$methods_text_out <- renderText({
    cached_methods_text()
  })

  observeEvent(input$export_quarto, {
    tryCatch({
      safe_export <- validate_safe_output_path(input$export_path, app_output_dir, "Export directory")
      p <- export_quarto_project(
        spec(),
        path = safe_export,
        overwrite = TRUE,
        workers = active_workers(),
        checkpoint_dir = "results/checkpoints"
      )
      exported_path(p)
      export_status(paste("Exported reproducible Quarto project to:", p))
    }, error = function(e) {
      export_status(paste("Export failed:", conditionMessage(e)))
      showNotification(conditionMessage(e), type = "error")
    })
  })
  output$export_status <- renderText(export_status())

  # ---- Download handlers ----
  output$download_plot_png <- downloadHandler(
    filename = function() {
      ptype <- if (is.null(input$plot_type)) "line" else input$plot_type
      tag <- if (ptype %in% c("boxplot", "zip", "irt_curves")) ptype else paste0(input$plot_metric, "-", ptype)
      paste0("mcsimr-", tag, ".png")
    },
    content = function(file) {
      req(study())
      ptype <- if (is.null(input$plot_type)) "line" else input$plot_type
      sel_terms <- input$plot_terms
      first_term <- if (length(sel_terms)) sel_terms[[1L]] else NULL
      if (identical(ptype, "irt_curves")) {
        draw_step4_irt_curves(path = file)
      } else if (identical(ptype, "boxplot")) {
        plot_estimates_boxplot(study()$raw_results, term = first_term, path = file)
      } else if (identical(ptype, "zip")) {
        cid <- suppressWarnings(as.integer(input$plot_zip_cond)[1L])
        if (is.na(cid)) cid <- NULL
        plot_zip(study()$raw_results, term = first_term, condition_id = cid, path = file)
      } else if (identical(ptype, "forest")) {
        req(input$plot_metric %in% names(study()$summary))
        plot_metric_forest(study()$summary, metric = input$plot_metric, term = sel_terms, path = file)
      } else if (identical(ptype, "heatmap")) {
        req(input$plot_metric %in% names(study()$summary))
        plot_metric_heatmap(study()$summary, metric = input$plot_metric, term = sel_terms, path = file)
      } else {
        req(input$plot_metric %in% names(study()$summary))
        plot_metric(study()$summary, metric = input$plot_metric, term = sel_terms, path = file)
      }
    }
  )
  output$download_apa_word <- downloadHandler(
    filename = function() "mcsimr-apa-table.doc",
    content = function(file) { req(study()); write_apa_html(study()$apa_tables, file) }
  )
  output$download_apa_html <- downloadHandler(
    filename = function() "mcsimr-apa-table.html",
    content = function(file) { req(study()); write_apa_html(study()$apa_tables, file) }
  )
  output$download_apa_md <- downloadHandler(
    filename = function() "mcsimr-apa-table.md",
    content = function(file) { req(study()); write_apa_tables(study()$apa_tables, file) }
  )
  output$download_results_summary <- downloadHandler(
    filename = function() "mcsimr-summary.csv",
    content = function(file) { req(study()); utils::write.csv(study()$summary, file, row.names = FALSE) }
  )
  output$download_raw_results <- downloadHandler(
    filename = function() "mcsimr-raw-results.csv",
    content = function(file) { req(study()); utils::write.csv(study()$raw_results, file, row.names = FALSE) }
  )
  output$download_reproducibility <- downloadHandler(
    filename = function() "mcsimr-reproducibility.yml",
    content = function(file) { req(study()); write_reproducibility_manifest(study()$reproducibility, file) }
  )
  output$download_r_code <- downloadHandler(
    filename = function() "mcsimr-simulation.R",
    content = function(file) {
      writeLines(cached_r_code(), file)
    }
  )
  output$download_methods_text <- downloadHandler(
    filename = function() "mcsimr-methods.md",
    content = function(file) {
      writeLines(cached_methods_text(), file)
    }
  )
  output$download_export_zip <- downloadHandler(
    filename = function() "mcsimr-quarto-project.zip",
    content = function(file) {
      path <- exported_path()
      created_tmp <- FALSE
      if (is.null(path) || !dir.exists(path)) {
        path <- export_quarto_project(spec(), path = tempfile("mcsimr-q-"), overwrite = TRUE, workers = active_workers())
        created_tmp <- TRUE
        on.exit(unlink(path, recursive = TRUE), add = TRUE)
      }
      dest <- normalizePath(file, winslash = "/", mustWork = FALSE)
      old <- setwd(path)
      on.exit(setwd(old), add = TRUE)
      files <- list.files(".", recursive = TRUE, all.files = TRUE, no.. = TRUE)
      utils::zip(zipfile = dest, files = files)
    }
  )
}

shinyApp(ui, server)
