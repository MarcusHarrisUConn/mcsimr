# Modular UI panels for the 5-step mcsimr Shiny workbench.

step_header <- function(num, title, subtitle) {
  tags$div(
    class = "step-intro",
    tags$span(class = "step-badge", as.character(num)),
    tags$div(
      tags$h4(title),
      tags$p(subtitle)
    )
  )
}

step_nav_footer <- function(prev_id = NULL, prev_label = NULL,
                            next_id = NULL, next_label = NULL) {
  tags$div(
    class = "step-footer",
    if (!is.null(prev_id)) actionButton(prev_id, prev_label, class = "btn-mc-ghost") else tags$span(),
    if (!is.null(next_id)) actionButton(next_id, next_label, class = "btn-mc-primary") else tags$span()
  )
}

ui_step_0_overview <- function() {
  tagList(
    tags$div(
      class = "mc-hero",
      tags$h3("Design, Run, and Report Reproducible Monte Carlo Simulations"),
      tags$p(
        "mcsimr bridges the gap between learning how to fit a statistical model and designing a rigorous ",
        "Monte Carlo simulation study for coursework, methods research, or a dissertation, with plain-English ",
        "builders, automated design checks, APA tables, and downloadable R & Quarto code."
      ),
      actionButton("goto_step1_from_overview", "Start Building Your Study \u2192", class = "btn-hero")
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Why do researchers run Monte Carlo simulations?"),
        tags$p(
          "With real empirical data, we never know the true population parameters, so we cannot directly tell ",
          "whether an estimator is biased, whether 95% confidence intervals truly capture the truth 95% of the time, ",
          "or what sample size yields 80% power under realistic imperfections (like ordinal Likert scales, missing data, ",
          "correlated residuals, or small cluster counts)."
        ),
        tags$p(
          tags$strong("A Monte Carlo simulation reverses the usual workflow: "),
          "you play the role of nature, set the true population parameters yourself, and test how a statistical method behaves across repeated synthetic samples:"
        ),
        tags$div(
          class = "mc-cycle-grid",
          tags$div(
            class = "mc-cycle-tile",
            tags$div(tags$span(class = "mc-cycle-num", "1"), tags$strong("Fix the truth")),
            tags$p("Define a known population model (for example, factor loadings of 0.70 or a correlated residual of 0.25).")
          ),
          tags$div(
            class = "mc-cycle-tile",
            tags$span(class = "mc-cycle-num", "2"), tags$strong("Simulate samples"),
            tags$p("Draw R independent synthetic datasets (replications) from that population under each design cell.")
          ),
          tags$div(
            class = "mc-cycle-tile",
            tags$span(class = "mc-cycle-num", "3"), tags$strong("Fit the model"),
            tags$p("Estimate your analysis model (e.g., ML, WLSMV, REML, or OLS) on every simulated dataset.")
          ),
          tags$div(
            class = "mc-cycle-tile",
            tags$span(class = "mc-cycle-num", "4"), tags$strong("Score recovery"),
            tags$p("Evaluate Bias (accuracy), RMSE & EmpSE (precision), CI Coverage, Power / Type I error, and Convergence.")
          )
        ),
        tags$div(
          class = "info-callout",
          style = "margin-top: 0.75rem;",
          tags$strong("Two Simulation Paradigms Supported: "),
          "Use classic ", tags$strong("Repeated-Sample Monte Carlo"),
          " (many replications ", tags$code("R"), " per cell for bias, RMSE, coverage, and power) OR a ",
          tags$strong("Single Large Pseudo-Population"),
          " (1 draw with ", tags$code("N = 100,000"), ", no replications, as in Harris & McCoach, 2025, to study asymptotic classification recovery without sampling noise)."
        )
      ),
      card(
        card_header("What is a \"condition\" and how do conditions multiply?"),
        tags$p(
          tags$strong("A condition is one specific experimental scenario "),
          "(one unique combination of study settings, for example, N = 250 with loading = 0.70 and correlated residual = 0.25)."
        ),
        tags$p(
          "In ", tags$strong("Step 2: Conditions"), ", entering ", tags$strong("one value"),
          " holds that feature constant, while entering ", tags$strong("2 or more comma-separated values"),
          " turns it into a manipulated experimental factor. mcsimr crosses every manipulated factor into a full factorial grid:"
        ),
        tags$div(
          class = "cond-formula-bar",
          tags$div(
            class = "cond-formula-row",
            tags$span(class = "cond-pill", "Sample size (3)"),
            tags$span(class = "cond-op", "\u00d7"),
            tags$span(class = "cond-pill", "Loading level (3)"),
            tags$span(class = "cond-op", "\u00d7"),
            tags$span(class = "cond-pill", "Correlated residual (2)"),
            tags$span(class = "cond-op", "="),
            tags$span(class = "cond-pill cond-pill-total", "18 conditions")
          ),
          tags$p(
            class = "cond-formula-note",
            "With 100 replications per condition, 18 conditions \u00d7 100 reps = 1,800 total fitted models. ",
            "Watch the live formula bar in Step 2 to see exactly how every choice affects your design size."
          )
        )
      )
    ),
    card(
      card_header("Four Modeling Domains Built Into mcsimr"),
      tags$p(
        class = "text-muted",
        style = "margin-bottom: 0.75rem;",
        "In Step 1, start by picking one of 4 broad modeling domains, then choose the specific model inside it, all with plain-English controls and clean standalone R code in Step 5."
      ),
      tags$table(
        class = "table table-striped table-bordered",
        style = "margin-bottom: 0;",
        tags$thead(
          tags$tr(
            tags$th("Modeling Domain"),
            tags$th("Models Included"),
            tags$th("Key Capabilities")
          )
        ),
        tags$tbody(
          tags$tr(
            tags$td(tags$strong("1. Latent Variable & Psychometrics")),
            tags$td("SEM (lavaan) \u00b7 IRT Suite (10 Models) \u00b7 Reliability (\u03b1 vs. \u03c9) \u00b7 Cross-Paradigm (SEM \u2192 IRT)"),
            tags$td("1\u20136 factor visual SEM builder, direct covariance-matrix DGMs, Bifactor/Second-order/custom competing SEMs, 1PL\u20134PL / GRM / PCM / RSM / NRM / 2D MIRT / NIRT curves & SEM(\u03b8), ordinal WLSMV, missingness, and correlated residuals.")
          ),
          tags$tr(
            tags$td(tags$strong("2. Regression & Functional Forms")),
            tags$td("OLS Linear Regression \u00b7 Functional Forms & Links \u00b7 Ordinal Logistic \u00b7 Location-Scale"),
            tags$td("Compare linear OLS, polynomial, logistic (logit), probit, cloglog, log-link exponential GLM, log-OLS, and nonlinear-in-parameters models on paired samples; proportional-odds ordinal logit; heteroscedastic location-scale MLE; collinearity & omitted-variable bias.")
          ),
          tags$tr(
            tags$td(tags$strong("3. Multilevel & Classification")),
            tags$td("Multilevel R\u00b2 (Rights & Sterba, 2019) \u00b7 Mixture vs. ML (Harris & McCoach, 2025)"),
            tags$td("Two-level random-intercept/slope REML variance decomposition; full 10-method, 8-condition Big Five classification benchmark using single large pseudo-populations (N = 100,000, 1 draw, no reps) or repeated-sample Monte Carlo.")
          ),
          tags$tr(
            tags$td(tags$strong("4. Custom R Study")),
            tags$td("Any R Data Generator & Estimator"),
            tags$td("Plug in custom R functions, competing method lists, or external CRAN packages (e.g., lme4, mirt, ordinal, psych) with full seeding, checkpointing, timing, APA tables, and Quarto export.")
          )
        )
      )
    ),
    card(
      card_header("How to move through the 5-step workbench"),
      tags$div(
        class = "mc-cycle-grid",
        tags$div(class = "mc-cycle-tile", tags$strong("1. Data & Models"), tags$p("Set the true Data-Generating Process (population truth or covariance matrix) and the Analysis Model(s) to fit.")),
        tags$div(class = "mc-cycle-tile", tags$strong("2. Study Conditions"), tags$p("Choose what varies across experimental cells (N, loadings, errors, estimators, IRT models) and inspect the crossed grid.")),
        tags$div(class = "mc-cycle-tile", tags$strong("3. Plan & Check"), tags$p("Size replications by target MCSE (Morris et al., 2019) and run a Quick Pilot (20).")),
        tags$div(class = "mc-cycle-tile", tags$strong("4. Results & Plots"), tags$p("Explore recovery plots, APA Word/HTML tables, per-model runtime, and convergence audits.")),
        tags$div(class = "mc-cycle-tile", tags$strong("5. Export"), tags$p("Download standalone R code, methods prose, or a full Quarto project."))
      )
    ),
    accordion(
      id = "overview_pkgs_acc",
      open = FALSE,
      accordion_panel(
        "Optional CRAN Packages & One-Click Installer (Full Suite Setup)",
        uiOutput("overview_pkg_ui")
      )
    ),
    step_nav_footer(next_id = "goto_step1_footer", next_label = "Begin Step 1: Data & Models \u2192")
  )
}

ui_step_1_model <- function(default_custom_preset) {
  tagList(
    step_header(
      1,
      "Choose a Modeling Domain, Population Process & Analysis Model(s)",
      "Pick one of the 4 broad domains below, select the specific model inside it, and configure your true Data-Generating Process (how synthetic data are created) and fitted Analysis Model(s)."
    ),
    uiOutput("domain_cards_ui"),
    layout_columns(
      col_widths = c(6, 6),
      # ---- Left: Model Setup Card ----
      card(
        card_header(textOutput("step1_card_title", inline = TRUE)),
        uiOutput("submodel_pills_ui"),
        # 0. Dedicated 10-Model IRT Suite no-code builder
        conditionalPanel(
          "output.active_family == 'irt_models'",
          layout_columns(
            col_widths = c(8, 4),
            selectInput(
              "irtm_model",
              "IRT model to visualize & configure",
              choices = c(
                "1PL (Rasch: equal discrimination)" = "1PL",
                "2PL (Discrimination & difficulty)" = "2PL",
                "3PL (Lower pseudo-guessing c)" = "3PL",
                "4PL (Guessing c & upper slipping d)" = "4PL",
                "GRM (Graded Response: ordered Likert)" = "GRM",
                "PCM (Partial Credit: item-specific steps)" = "PCM",
                "RSM (Rating Scale: shared steps)" = "RSM",
                "NRM (Nominal Response: unordered options)" = "NRM",
                "MIRT (2D Multidimensional compensatory 2PL)" = "MIRT",
                "NIRT (Nonparametric kernel-smoothed IRT)" = "NIRT"
              ),
              selected = "2PL"
            ),
            numericInput("irtm_n_items", "Number of items", value = 6, min = 3, max = 20, step = 1)
          ),
          layout_columns(
            col_widths = c(6, 6),
            textInput("irtm_a", "Item discriminations (a, 1 value or per item)", "0.85, 1.05, 1.25, 1.45, 1.65, 1.85"),
            textInput("irtm_b", "Item difficulties / locations (b, per item)", "-1.4, -0.85, -0.3, 0.3, 0.85, 1.4")
          ),
          conditionalPanel(
            "input.irtm_model == '3PL' || input.irtm_model == '4PL'",
            layout_columns(
              col_widths = c(6, 6),
              textInput("irtm_c", "Lower asymptote / pseudo-guessing (c, 0 to 0.45)", "0.20"),
              conditionalPanel(
                "input.irtm_model == '4PL'",
                textInput("irtm_d", "Upper asymptote / slipping (d, 0.55 to 1.0)", "0.92")
              )
            )
          ),
          conditionalPanel(
            "input.irtm_model == 'GRM' || input.irtm_model == 'PCM' || input.irtm_model == 'RSM' || input.irtm_model == 'NRM'",
            numericInput("irtm_cats", "Response categories / options (K)", value = 5, min = 3, max = 7, step = 1)
          ),
          conditionalPanel(
            "input.irtm_model == 'NIRT'",
            numericInput("irtm_bandwidth", "Gaussian kernel bandwidth (h)", value = 0.45, min = 0.15, max = 1.50, step = 0.05)
          ),
          helpText(
            "Explore all 10 IRT families (1PL\u20134PL, GRM, PCM, RSM, NRM, 2D MIRT, and Nonparametric NIRT) with live Item/Category Response Curves, ",
            "2D MIRT contours & MDISC biplots, NIRT 95% kernel bands, Item Information (IIF), Test Information (TIF) with SEM(theta), and TCC on the right."
          )
        ),

        # 0a-ff. Functional Forms & Link Functions (Linear vs Logit vs Probit vs Exponential vs Nonlinear-in-Parameters)
        conditionalPanel(
          "output.active_family == 'functional_forms'",
          tags$div(
            class = "param-preview-box",
            tags$strong("Functional Form & Link Comparison: "),
            "Directly compare how predictor X and outcome Y relate mathematically, contrasting linear-in-parameters models (OLS / polynomial), generalized link models (logit, probit, cloglog, log-link exponential), log-transformed OLS, and truly nonlinear-in-parameters models on identical paired samples."
          ),
          selectInput(
            "ff_dgm",
            "True data-generating relationship (how X and Y actually relate)",
            choices = c(
              "Logistic / Linear in the Logit: P(Y=1|X) = plogis(b0 + b1*X)" = "logit",
              "Probit Link: P(Y=1|X) = Phi(b0 + b1*X)" = "probit",
              "Exponential / Log-Link GLM: E[Y|X] = exp(b0 + b1*X)" = "exponential",
              "Nonlinear-in-Parameters Saturation: b0 + a*(1 - exp(-g*X))" = "nonlinear_exp",
              "Quadratic (Linear in Parameters): b0 + b1*X + b2*X^2" = "quadratic",
              "Linear (Identity Link): E[Y|X] = b0 + b1*X" = "linear"
            ),
            selected = "logit"
          ),
          layout_columns(
            col_widths = c(6, 6),
            numericInput("ff_beta0", "Intercept / baseline (beta_0)", value = 0.0, step = 0.1),
            numericInput("ff_beta1", "Focal slope / rate (beta_1 or gamma)", value = 1.3, step = 0.1)
          ),
          conditionalPanel(
            "input.ff_dgm == 'quadratic' || input.ff_dgm == 'nonlinear_exp'",
            numericInput("ff_beta2", "Curvature (beta_2) or upper asymptote (alpha)", value = 3.0, step = 0.25)
          ),
          conditionalPanel(
            "input.ff_dgm != 'logit' && input.ff_dgm != 'probit'",
            numericInput("ff_noise_sd", "Outcome noise SD (or Gamma CV for exponential)", value = 0.50, min = 0.05, max = 5.0, step = 0.05)
          ),
          helpText(
            "All competing models are scored on a common scale: Average Marginal Effect (AME = E[dE[Y|X]/dX] with exact delta-method SE & 95% CI coverage), conditional mean curve RMSE, out-of-bounds prediction rate (for binary outcomes), and runtime."
          )
        ),

        # 0a. Cross-Paradigm: SEM Data -> IRT vs SEM no-code builder
        conditionalPanel(
          "output.active_family == 'irt_vs_sem'",
          tags$div(
            class = "param-preview-box",
            tags$strong("Cross-Paradigm Design: "),
            "Synthetic item responses are generated from a latent SEM/factor model (Part A), then fit simultaneously by Marginal ML IRT, Categorical SEM (WLSMV), and Continuous SEM (ML) on identical datasets to study cross-paradigm recovery and attenuation."
          ),
          numericInput("irt_n_items", "Number of items on the unidimensional scale", value = 5, min = 3, max = 12, step = 1),
          helpText(
            "All three models are placed on the common standardized factor loading metric so bias, RMSE, coverage, and runtime are directly comparable."
          )
        ),

        # 0b. Big Five Mixture vs ML (R-native adaptation of Harris & McCoach, 2025 DGM)
        conditionalPanel(
          "output.active_family == 'mixture_vs_ml'",
          tags$div(
            class = "cr-hint-banner",
            tags$strong("Methodological disclosure (R-native adaptation, not Mplus): "),
            "The Big Five population data-generating model matches the 8 conditions of Harris & McCoach (2025), ",
            "but all estimators here run natively in R. In the published paper, the 4 mixture models were estimated in Mplus ",
            "(FBITER = 50,000; STARTS = 200 50), so R mixture results here are for teaching, prototyping, and R-only comparisons rather than exact Mplus replications."
          ),
          radioButtons(
            "mix_paradigm",
            "Simulation paradigm",
            choices = c(
              "Single large pseudo-population (1 draw, no reps; Harris & McCoach, 2025 DGM)" = "single_pop",
              "Repeated-sample Monte Carlo (multiple replications)" = "repeated"
            ),
            selected = "single_pop"
          ),
          conditionalPanel(
            "input.mix_paradigm == 'single_pop'",
            selectInput(
              "mix_pop_n",
              "Pseudo-population size (N, 1 draw per condition)",
              choices = c(
                "N = 100,000 (Harris & McCoach, 2025 population size)" = "100000",
                "N = 10,000 (1/10th scale; fast for full CRAN packages)" = "10000",
                "N = 1,000 (Instant preview)" = "1000",
                "Custom N (enter in Step 2)" = "custom"
              ),
              selected = "100000"
            )
          ),
          radioButtons(
            "mix_fidelity",
            "R estimation engine & runtime tradeoff",
            choices = c(
              "Fast R-native approximations (~5 s/condition at N = 100k; prototyping & teaching)" = "fast",
              "CRAN R engines (rpart weighted+pruned, partykit::ctree, evtree, fastcluster + block-cov R EM; note: real evtree at N = 100k takes 10-60+ min/condition)" = "packages"
            ),
            selected = "fast"
          ),
          conditionalPanel(
            "input.mix_fidelity == 'packages'",
            uiOutput("mix_pkg_status_ui")
          ),
          accordion(
            id = "mix_fidelity_acc",
            open = FALSE,
            accordion_panel(
              "Exact practical differences: Fast R vs. CRAN R engines vs. published Mplus study",
              tags$ul(
                class = "summary-list",
                tags$li(tags$strong("Population DGM (exact match): "), "5 correlated Big Five factors (N = 100,000, 1 draw, 90/10 split, loadings = 0.70, r = +/-0.30, A2/C2 shifts, SmallVar FN = 0.50 & resid = 0.16)."),
                tags$li(tags$strong("4 Mixture Models (LCA, 90/10 LCA, Bayesian LCA, Factor Mixture): "), "Published paper used Mplus (full latent CFA mixture with STARTS = 200 50 and Bayes GIBBS(RW) FBITER = 50,000). R engines here use diagonal or within-factor block-cov Gaussian EM, composite-score FMM, and 18- or 120-sweep Gibbs: orders of magnitude faster, but NOT identical to Mplus."),
                tags$li(tags$strong("3 Supervised Trees (rpart, ctree, evtree) & Clustering (fastcluster, kmeans): "), "In CRAN R mode, rpart (with inverse-prevalence weights + CV prune + vectorized predict), partykit::ctree, evtree::evtree, fastcluster::hclust.vector(ward), and kmeans(nstart = 20) run the exact CRAN packages. Note that real evtree on 70,000 training rows takes 10-60+ minutes per condition; uncheck Evolutionary_Tree in Step 2 or use N = 10,000 for rapid CRAN runs.")
              )
            )
          ),
          radioButtons(
            "mix_design_mode",
            "Population DGM setup",
            choices = c(
              "Harris & McCoach (2025) Big Five DGM Parameters (25/40 vars, A2/C2 shifts, 8 conditions)" = "paper",
              "Custom Big Five / Factor Mixture parameters" = "custom"
            ),
            selected = "paper"
          ),
          conditionalPanel(
            "input.mix_design_mode == 'paper'",
            tags$div(
              class = "param-preview-box",
              tags$strong("Harris & McCoach (2025) Big Five DGM Parameters: "),
              "5 correlated latent factors (N, C, E, A, O; r = +0.30 among C/E/A/O, -0.30 with N), 25 or 40 indicators (loadings = 0.70, baseline resid. var = 0.51), ",
              "90% normative vs. 10% target minority class, exact A2 (+) and C2 (-) indicator intercept shifts, and SmallVar conditions (N factor var = 0.50, N resid. var = 0.16)."
            ),
            selectInput(
              "mix_preview_cond",
              "Preview exact paper condition in the Big Five visual on the right",
              choices = c(
                "C2E5V25 (25 vars, N +0.5 SD)" = "C2E5V25",
                "C2E10V25 (25 vars, N +1.0 SD)" = "C2E10V25",
                "C2E15V25 (25 vars, N +1.5 SD)" = "C2E15V25",
                "C2E5V40 (40 vars, N +0.5 SD)" = "C2E5V40",
                "C2E10V40 (40 vars, N +1.0 SD)" = "C2E10V40",
                "C2E15V40 (40 vars, N +1.5 SD)" = "C2E15V40",
                "C2E15V25_SmallVar (25 vars, N +1.5 SD, SmallVar)" = "C2E15V25_SmallVar",
                "C2E15V40_SmallVar (40 vars, N +1.5 SD, SmallVar)" = "C2E15V40_SmallVar"
              ),
              selected = "C2E15V25_SmallVar"
            )
          ),
          conditionalPanel(
            "input.mix_design_mode == 'custom'",
            layout_columns(
              col_widths = c(6, 6),
              numericInput("mix_n_factors", "Latent factors (2 to 5 Big Five)", value = 5, min = 2, max = 5, step = 1),
              numericInput("mix_n_indicators", "Indicators per factor (5 = 25 vars, 8 = 40 vars)", value = 5, min = 3, max = 8, step = 1)
            ),
            layout_columns(
              col_widths = c(6, 6),
              numericInput("mix_minority_prop", "Minority target class prevalence (0.10 = 90/10)", value = 0.10, min = 0.05, max = 0.50, step = 0.05),
              numericInput("mix_base_loading", "Population factor loading", value = 0.70, min = 0.30, max = 0.95, step = 0.05)
            ),
            checkboxInput("mix_ind_shifts", "Include A2 (+) and C2 (-) indicator intercept shifts in minority class", value = TRUE)
          ),
          helpText(
            "Compares all 10 classifiers from Harris & McCoach (2025) on identical paired samples: 4 latent mixture models (LCA, 90/10 LCA, Bayesian Gibbs LCA, 5-Factor Mixture), ",
            "3 unsupervised clustering algorithms (Complete-Linkage Hierarchical, K-means, K-medians), and 3 supervised tree models on 70/30 holdout splits (CART, Conditional Inference Tree, Evolutionary Tree)."
          )
        ),

        # 1. SEM visual builder
        conditionalPanel(
          "output.active_family == 'sem'",
          layout_columns(
            col_widths = c(8, 4),
            selectInput(
              "sem_starter",
              "Optional starter structure",
              choices = c(
                "Visual CFA / SEM builder" = "visual",
                stats::setNames(sem_model_presets()$name, sem_model_presets()$title)
              ),
              selected = "visual"
            ),
            tags$div(
              style = "padding-top: 1.85rem;",
              actionButton("apply_sem_starter", "Load starter", class = "btn-mc-secondary w-100")
            )
          ),
          conditionalPanel(
            "!input.sem_manual_syntax",
            tags$div(class = "sub-section-head", "Part A: True Data-Generating Process (How Synthetic Data Are Generated)"),
            radioButtons(
              "sem_dgm_source",
              "Population data source",
              choices = c(
                "Latent SEM model (per-factor visual builder)" = "latent",
                "Direct covariance / correlation matrix + means (numerical DGM)" = "cov_matrix"
              ),
              selected = "latent",
              inline = TRUE
            ),
            conditionalPanel(
              "input.sem_dgm_source == 'latent'",
              layout_columns(
                col_widths = c(5, 7),
                selectInput(
                  "sem_n_factors",
                  "Latent factors",
                  choices = c(
                    "1 factor" = 1, "2 factors" = 2, "3 factors" = 3,
                    "4 factors" = 4, "5 factors" = 5, "6 factors" = 6
                  ),
                  selected = 1
                ),
                selectInput(
                  "sem_ident",
                  "Identification scale",
                  choices = c("Standardized factor (std.lv = TRUE)" = "std_lv", "Marker variable (1st loading = 1)" = "marker"),
                  selected = "std_lv"
                )
              ),
              tags$label("Indicators & base factor loadings per factor (each factor can have its own count & loading pattern)", class = "control-label"),
              uiOutput("sem_per_factor_ui"),
              layout_columns(
                col_widths = c(6, 6),
                selectInput(
                  "sem_resid_mode",
                  "Measurement error (indicator residual variance)",
                  choices = c("Auto-standardized (1 - loading^2)" = "auto", "Custom residual variance" = "custom"),
                  selected = "auto"
                ),
                conditionalPanel(
                  "input.sem_resid_mode == 'custom'",
                  numericInput("sem_custom_resid_var", "Base residual variance (measurement error)", value = 0.50, min = 0.05, max = 5, step = 0.05)
                )
              ),
              conditionalPanel(
                "Number(input.sem_n_factors) >= 2",
                layout_columns(
                  col_widths = c(4, 8),
                  numericInput("sem_factor_corr", "Factor correlation", value = 0.40, min = -0.95, max = 0.95, step = 0.05),
                  textInput("sem_struct_paths", "Optional structural path(s) (e.g. f2 ~ 0.45*f1)", "")
                )
              ),
              tags$div(
                class = "cond-block mt-2",
                tags$strong("Population correlated residuals (optional; add any number of indicator pairs)"),
                tags$div(
                  class = "cr-hint-banner mt-1",
                  "Pick Indicator A & B below and click + Add pair. Added pairs appear in the table below and draw immediately as curved arcs underneath the error circles on the live SEM diagram."
                ),
                layout_columns(
                  col_widths = c(4, 4, 4),
                  selectInput("sem_cr_a", "Indicator A", choices = paste0("y", 1:4), selected = "y1"),
                  selectInput("sem_cr_b", "Indicator B", choices = paste0("y", 1:4), selected = "y2"),
                  numericInput("sem_cr_val", "Covariance", value = 0.25, min = -0.80, max = 0.80, step = 0.05)
                ),
                checkboxInput("sem_cr_omit", "Omit pair from baseline fitted model (study misspecification bias)", value = TRUE),
                tags$div(
                  class = "download-bar mb-2",
                  actionButton("add_sem_cr", "+ Add pair", class = "btn-mc-primary btn-sm"),
                  actionButton("remove_sem_cr", "Remove last", class = "btn-mc-ghost btn-sm"),
                  actionButton("clear_sem_cr", "Clear all", class = "btn-mc-ghost btn-sm")
                ),
                tableOutput("sem_step1_cr_table")
              )
            ),
            conditionalPanel(
              "input.sem_dgm_source == 'cov_matrix'",
              tags$div(
                class = "param-preview-box",
                tags$strong("Numerical Covariance & Mean Matrix DGM: "),
                "Generate synthetic data directly from a known population covariance/correlation matrix and mean vector without assuming a latent factor population model. Fit any SEM model(s) below in Part B to study misspecification, fit indices, and runtime."
              ),
              layout_columns(
                col_widths = c(4, 8),
                numericInput("sem_cov_p", "Observed variables", value = 4, min = 3, max = 10, step = 1),
                selectInput(
                  "sem_cov_pattern",
                  "Matrix structure",
                  choices = c(
                    "Equicorrelated (uniform off-diagonal r)" = "equicorr",
                    "Two-block correlated clusters" = "two_block",
                    "AR(1) longitudinal decay (r^|i-j|)" = "ar1",
                    "Custom symmetric matrix (paste numbers)" = "custom"
                  ),
                  selected = "equicorr"
                )
              ),
              conditionalPanel(
                "input.sem_cov_pattern != 'custom'",
                layout_columns(
                  col_widths = c(6, 6),
                  numericInput("sem_cov_r", "Correlation r (within-block / lag-1)", value = 0.45, min = -0.85, max = 0.95, step = 0.05),
                  conditionalPanel(
                    "input.sem_cov_pattern == 'two_block'",
                    numericInput("sem_cov_r_between", "Cross-block correlation", value = 0.15, min = -0.50, max = 0.85, step = 0.05)
                  )
                ),
                layout_columns(
                  col_widths = c(6, 6),
                  textInput("sem_cov_sds", "Variable SDs (1 value or per variable)", "1"),
                  textInput("sem_cov_means", "Variable means (1 value or per variable)", "0")
                )
              ),
              conditionalPanel(
                "input.sem_cov_pattern == 'custom'",
                textAreaInput(
                  "sem_cov_custom_mat",
                  "Symmetric covariance/correlation matrix (one row per line, comma-separated)",
                  "1.00, 0.50, 0.45, 0.35\n0.50, 1.00, 0.40, 0.30\n0.45, 0.40, 1.00, 0.55\n0.35, 0.30, 0.55, 1.00",
                  rows = 4
                ),
                textInput("sem_cov_custom_means", "Variable means (optional, 1 value or per variable)", "0")
              )
            )
          ),
          tags$div(
            class = "cond-block mt-2",
            layout_columns(
              col_widths = c(6, 3, 3),
              selectInput(
                "sem_scale_type",
                "Observed indicator scale",
                choices = c("Continuous" = "continuous", "Ordinal / Likert categories" = "ordinal"),
                selected = "continuous"
              ),
              conditionalPanel(
                "input.sem_scale_type == 'ordinal'",
                numericInput("sem_ord_cats", "Number of categories", value = 5, min = 2, max = 10, step = 1)
              ),
              conditionalPanel(
                "input.sem_scale_type == 'ordinal'",
                textInput("sem_ord_thresholds", "Thresholds (optional)", "")
              )
            )
          ),
          tags$div(class = "sub-section-head", "Part B: Fitted Analysis Model(s) (What Gets Estimated on Every Simulated Dataset)"),
          tags$div(
            class = "cond-block",
            checkboxInput(
              "sem_compare_models",
              "Compare multiple competing fitted SEM models (build 2+ custom models visually; no coding required)",
              value = FALSE
            ),
            conditionalPanel(
              "input.sem_compare_models",
              tags$div(
                class = "cond-block-body",
                tags$p(
                  class = "text-muted",
                  style = "font-size:0.81rem; margin-bottom:0.55rem;",
                  "Build as many custom fitted SEM models as you want below using dropdowns and indicator pickers. ",
                  "In Step 2, your sample size and parameter conditions are automatically paired across every model in this roster (each model is fit to the exact same simulated datasets)."
                ),
                layout_columns(
                  col_widths = c(6, 6),
                  textInput("sem_model_name", "New model label", "Model_2_Alt"),
                  selectInput(
                    "sem_model_tpl",
                    "Build method / quick blueprint",
                    choices = c(
                      "Custom visual builder (pick factors, items, paths, constraints)" = "visual",
                      "Match population model (baseline)" = "baseline",
                      "Omit all correlated residuals" = "omit_corr_resid",
                      "Estimate all population correlated residuals" = "with_corr_resid",
                      "Collapse all items onto 1 factor" = "one_factor",
                      "Orthogonal (uncorrelated) factors" = "orthogonal",
                      "Omit structural path" = "omit_structural",
                      "Linear growth curve (longitudinal)" = "growth_linear",
                      "Quadratic / nonlinear growth curve" = "growth_quadratic",
                      "Piecewise / spline growth curve" = "growth_spline",
                      "Latent basis nonlinear growth curve" = "growth_basis",
                      "Custom raw lavaan syntax (advanced)" = "custom"
                    ),
                    selected = "visual"
                  )
                ),
                conditionalPanel(
                  "input.sem_model_tpl == 'visual'",
                  layout_columns(
                    col_widths = c(4, 4, 4),
                    selectInput(
                      "cmp_structure",
                      "Model structure",
                      choices = c(
                        "Standard CFA / SEM" = "standard",
                        "Bifactor (General G + specific factors)" = "bifactor",
                        "Second-order (Higher-order G =~ factors)" = "second_order"
                      ),
                      selected = "standard"
                    ),
                    selectInput(
                      "cmp_n_factors",
                      "Specific / first-order factors",
                      choices = c(
                        "1 factor" = 1, "2 factors" = 2, "3 factors" = 3,
                        "4 factors" = 4, "5 factors" = 5, "6 factors" = 6
                      ),
                      selected = 1
                    ),
                    selectInput(
                      "cmp_constraints",
                      "Base loading/error constraints",
                      choices = c(
                        "Congeneric (free loadings & errors)" = "congeneric",
                        "Tau-equivalent (equal loadings per factor)" = "tau_equivalent",
                        "Parallel (equal loadings & equal errors)" = "parallel"
                      ),
                      selected = "congeneric"
                    )
                  ),
                  tags$div(
                    style = "font-size:0.8rem; margin-bottom:0.35rem;",
                    class = "text-muted",
                    "Assign observed indicators to each fitted factor below (assigning an item to two factors creates a cross-loading; picking fewer factors merges factors):"
                  ),
                  uiOutput("cmp_factor_ind_ui"),
                  conditionalPanel(
                    "input.cmp_structure == 'standard' && Number(input.cmp_n_factors) >= 2",
                    selectInput(
                      "cmp_factor_rel",
                      "Relationships among fitted factors",
                      choices = c(
                        "Allow all factors to correlate (standard CFA)" = "correlated",
                        "Orthogonal (fix all factor correlations to 0)" = "orthogonal",
                        "Specify directed structural path(s)" = "structural"
                      ),
                      selected = "correlated"
                    ),
                    conditionalPanel(
                      "input.cmp_factor_rel == 'structural'",
                      layout_columns(
                        col_widths = c(4, 5, 3),
                        selectInput("cmp_path_out", "Outcome factor", choices = c("f2", "f1"), selected = "f2"),
                        selectizeInput("cmp_path_pred", "Predictor factor(s)", choices = c("f1", "f2"), selected = "f1", multiple = TRUE),
                        tags$div(
                          style = "padding-top: 1.85rem;",
                          actionButton("add_cmp_path", "+ Add path", class = "btn-mc-secondary btn-sm w-100")
                        )
                      ),
                      uiOutput("cmp_struct_paths_ui")
                    )
                  ),
                  tags$div(
                    class = "mt-2",
                    uiOutput("cmp_cr_picker_ui"),
                    layout_columns(
                      col_widths = c(4, 4, 4),
                      selectInput("cmp_extra_cr_a", "Add residual pair: A", choices = paste0("y", 1:4), selected = "y1"),
                      selectInput("cmp_extra_cr_b", "Indicator B", choices = paste0("y", 1:4), selected = "y2"),
                      tags$div(
                        style = "padding-top: 1.85rem;",
                        actionButton("add_cmp_cr", "+ Include pair", class = "btn-mc-ghost btn-sm w-100")
                      )
                    )
                  ),
                  accordion(
                    id = "cmp_overrides_acc",
                    open = FALSE,
                    accordion_panel(
                      "Custom Parameter Overrides (fix any loading/path/covariance or set equal labels)",
                      layout_columns(
                        col_widths = c(5, 4, 3),
                        uiOutput("cmp_ovr_param_ui"),
                        selectInput(
                          "cmp_ovr_action",
                          "Constraint",
                          choices = c(
                            "Fix to 0" = "fix0",
                            "Fix to 1" = "fix1",
                            "Fix to number" = "fix_val",
                            "Equal label (tie params)" = "equal"
                          ),
                          selected = "fix0"
                        ),
                        conditionalPanel(
                          "input.cmp_ovr_action == 'fix_val' || input.cmp_ovr_action == 'equal'",
                          textInput("cmp_ovr_val", "Value / label", "eq1")
                        )
                      ),
                      tags$div(
                        class = "download-bar mb-2",
                        actionButton("add_cmp_ovr", "+ Apply override", class = "btn-mc-secondary btn-sm"),
                        actionButton("remove_cmp_ovr", "Remove last", class = "btn-mc-ghost btn-sm"),
                        actionButton("clear_cmp_ovr", "Clear overrides", class = "btn-mc-ghost btn-sm")
                      ),
                      tableOutput("cmp_overrides_table")
                    ),
                    accordion_panel(
                      "Optional: Fine-tune draft lavaan syntax directly",
                      checkboxInput("cmp_use_refined", "Use my direct edits below when clicking + Add model", value = FALSE),
                      textAreaInput("cmp_refined_syntax", "Editable draft syntax", "", rows = 4)
                    )
                  )
                ),
                conditionalPanel(
                  "input.sem_model_tpl == 'custom'",
                  textAreaInput("sem_model_custom_syntax", "Custom fitted lavaan syntax", "", rows = 4)
                ),
                uiOutput("cmp_model_preview_ui"),
                tags$div(
                  class = "download-bar mb-2",
                  actionButton("add_sem_model", "+ Add model to comparison", class = "btn-mc-primary btn-sm"),
                  actionButton("remove_sem_model", "Remove last", class = "btn-mc-ghost btn-sm"),
                  actionButton("clear_sem_models", "Clear roster", class = "btn-mc-ghost btn-sm")
                ),
                tags$h6("Competing Model Roster", style = "margin-top:0.5rem; margin-bottom:0.35rem;"),
                tags$div(class = "scroll-table", tableOutput("sem_competing_models_table"))
              )
            )
          ),
          accordion(
            id = "sem_advanced_drawer",
            open = FALSE,
            accordion_panel(
              "Advanced: Inspect or hand-edit raw lavaan syntax & LaTeX equations",
              checkboxInput("sem_manual_syntax", "Edit raw lavaan syntax manually (overrides visual controls above)", value = FALSE),
              textAreaInput("population_model", "Population model (true values)", rows = 6, value = ""),
              textAreaInput("fitted_model", "Fitted lavaan model", rows = 3, value = ""),
              selectInput(
                "sem_misspec_preset",
                "Optional fitted-model misspecification preset",
                choices = stats::setNames(sem_misspecification_presets()$name, sem_misspecification_presets()$title),
                selected = "none"
              ),
              tags$h6(class = "mt-2", "Generated LaTeX equations"),
              uiOutput("equations")
            )
          )
        ),

        # 2. OLS no-code builder
        conditionalPanel(
          "output.active_family == 'ols'",
          layout_columns(
            col_widths = c(8, 4),
            selectInput(
              "ols_preset",
              "Optional OLS starter",
              choices = stats::setNames(ols_model_presets()$name, ols_model_presets()$title),
              selected = "power_and_type_i"
            ),
            tags$div(
              style = "padding-top: 1.85rem;",
              actionButton("load_ols_preset", "Load starter", class = "btn-mc-secondary w-100")
            )
          ),
          tags$hr(style = "margin: 0.6rem 0;"),
          layout_columns(
            col_widths = c(8, 4),
            textInput("ols_betas", "True regression slopes (x1, x2, ...)", "0.20, 0.30, 0.00"),
            numericInput("ols_intercept", "Intercept", value = 0, step = 0.1)
          ),
          layout_columns(
            col_widths = c(6, 6),
            selectInput(
              "ols_fit_mode",
              "Fitted model specification",
              choices = c(
                "Full model (all predictors)" = "full",
                "Omit a predictor (test omitted-variable bias)" = "omit",
                "Custom R formula" = "custom"
              ),
              selected = "full"
            ),
            conditionalPanel(
              "input.ols_fit_mode == 'omit'",
              selectInput("ols_omit_var", "Predictor to omit from fitted model", choices = c("x2", "x3", "x1"), selected = "x2")
            ),
            conditionalPanel(
              "input.ols_fit_mode == 'custom'",
              textInput("ols_custom_formula", "Fitted formula", "y ~ x1 + x2 + x3")
            )
          )
        ),

        # 3. Reliability (Alpha vs Omega) no-code builder
        conditionalPanel(
          "output.active_family == 'reliability'",
          layout_columns(
            col_widths = c(4, 4, 4),
            numericInput("rel_n_items", "Number of items", value = 6, min = 3, max = 10, step = 1),
            numericInput("rel_tau_loading", "Tau-equivalent loading", value = 0.70, min = 0.20, max = 0.95, step = 0.05),
            selectInput("rel_scale", "Item scale", choices = c("Continuous" = "continuous", "Ordinal Likert (5-pt)" = "ordinal"), selected = "continuous")
          ),
          textInput("rel_cong_loadings", "Congeneric item loadings (comma-separated)", "0.40, 0.55, 0.70, 0.85, 0.90, 0.45"),
          helpText("Compares sample Cronbach's alpha against 1-factor CFA McDonald's omega against true composite reliability.")
        ),

        # 4. Multilevel Rights & Sterba R2 no-code builder
        conditionalPanel(
          "output.active_family == 'mlm_r2'",
          layout_columns(
            col_widths = c(6, 6),
            numericInput("mlm_gamma10", "Level-1 fixed slope (gamma_10)", value = 0.50, step = 0.05),
            numericInput("mlm_gamma01", "Level-2 fixed slope (gamma_01)", value = 0.40, step = 0.05)
          ),
          layout_columns(
            col_widths = c(6, 6),
            numericInput("mlm_tau00", "Random intercept variance (tau_00)", value = 0.40, min = 0.01, step = 0.05),
            numericInput("mlm_sigma2", "Level-1 residual variance (sigma^2)", value = 1.00, min = 0.05, step = 0.10)
          ),
          helpText("Fits exact two-level profile REML and tracks all six Rights & Sterba (2019) R-squared components: r2_f1, r2_f2, r2_f, r2_v, r2_m, and r2_fvm.")
        ),

        # 5. Location-Scale no-code builder
        conditionalPanel(
          "output.active_family == 'location_scale'",
          layout_columns(
            col_widths = c(4, 4, 4),
            numericInput("ls_beta0", "Location intercept (beta_0)", value = 0.0, step = 0.1),
            numericInput("ls_beta1", "Location slope (beta_1)", value = 0.50, step = 0.05),
            numericInput("ls_gamma0", "Log-scale intercept (gamma_0)", value = 0.0, step = 0.1)
          ),
          helpText("Jointly estimates conditional mean (location) and conditional log-SD (scale) parameters via BFGS maximum likelihood with Hessian SEs.")
        ),

        # 6. Ordinal Logistic no-code builder
        conditionalPanel(
          "output.active_family == 'ordinal_logistic'",
          layout_columns(
            col_widths = c(6, 6),
            numericInput("ol_beta1", "Predictor x1 log-odds slope (beta_1)", value = 0.60, step = 0.05),
            numericInput("ol_beta2", "Predictor x2 log-odds slope (beta_2; set 0 for Type I error)", value = -0.30, step = 0.05)
          ),
          helpText("Simulates a 4-category proportional-odds cumulative logit model and estimates slopes and Hessian SEs via maximum likelihood.")
        ),

        # 7. Advanced Custom R Code mode
        conditionalPanel(
          "output.active_family == 'custom_code'",
          layout_columns(
            col_widths = c(8, 4),
            selectInput(
              "custom_preset",
              "Starter R template",
              choices = stats::setNames(custom_model_presets()$name, custom_model_presets()$title),
              selected = "reliability_alpha_omega"
            ),
            tags$div(
              style = "padding-top: 1.85rem;",
              actionButton("load_custom_preset", "Load template", class = "btn-mc-secondary w-100")
            )
          ),
          layout_columns(
            col_widths = c(6, 6),
            textInput("custom_model_label", "Model label", default_custom_preset$spec$model_label),
            textInput("custom_packages", "External packages for workers", default_custom_preset$builder$packages)
          ),
          textAreaInput("custom_conditions_code", "Conditions (R list or data.frame)", default_custom_preset$builder$conditions_code, rows = 3),
          textAreaInput("custom_generate_code", "generate <- function(condition) ...", default_custom_preset$builder$generate_code, rows = 6),
          textAreaInput("custom_analyze_code", "analyze <- function(data, condition) ...", default_custom_preset$builder$analyze_code, rows = 7),
          textAreaInput("custom_truth_code", "truth (NULL, named vector, or function(condition))", default_custom_preset$builder$truth_code, rows = 3)
        )
      ),

      # ---- Right: Live Visual Model Diagram & Plain-English Summary ----
      card(
        full_screen = TRUE,
        card_header("Live model visual & summary"),
        conditionalPanel(
          "output.active_family == 'sem'",
          uiOutput("step1_sem_diag_picker")
        ),
        conditionalPanel(
          "output.active_family == 'irt_models' || output.active_family == 'irt_vs_sem'",
          layout_columns(
            col_widths = c(8, 4),
            selectInput(
              "step1_irt_curve_type",
              "IRT psychometric visualization",
              choices = c(
                "Full 2x2 Suite (ICC/CRC + IIF + TIF & SEM + TCC)" = "all",
                "Item / Category Response Curves (ICC / CRC)" = "icc",
                "Test Information & Standard Error (TIF & SEM)" = "tif_sem",
                "Item Information Functions (IIF)" = "iif",
                "Test Characteristic Curve (TCC)" = "tcc"
              ),
              selected = "all"
            ),
            numericInput("step1_irt_item", "Focal item (CRC/MIRT/NIRT)", value = 1, min = 1, max = 20, step = 1)
          )
        ),
        plotOutput("step1_model_diagram", height = "420px"),
        tags$div(
          class = "download-bar mt-2 mb-2",
          downloadButton("download_model_diagram", "Download diagram PNG", class = "btn-mc-ghost btn-sm")
        ),
        tags$hr(style = "margin: 0.65rem 0;"),
        uiOutput("model_plain_summary")
      )
    ),
    step_nav_footer(next_id = "goto_step2", next_label = "Continue to Step 2: Study Conditions \u2192")
  )
}

ui_step_2_conditions <- function() {
  tagList(
    step_header(
      2,
      "Choose Study Conditions (What Varies Across Experimental Cells)",
      "Step 1 fixed your baseline population and analysis model(s). Here in Step 2, pick what varies across simulation cells (sample size, loadings, errors, estimators, IRT models); each factor multiplies into the grid on the right."
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Manipulated design factors"),
        # ---- SEM Conditions ----
        conditionalPanel(
          "output.active_family == 'sem'",
          uiOutput("step2_competing_models_ui"),
          textInput("sem_n", "Sample sizes (N, comma-separated)", "100, 250, 500"),
          tags$div(
            class = "cond-block",
            tags$strong("Manipulated Model Parameters"),
            tags$p(
              class = "text-muted",
              style = "font-size:0.8rem; margin: 0.2rem 0 0.55rem 0;",
              "Pick which population parameter(s) to vary across your simulation conditions. Each item you add becomes one experimental factor in your design."
            ),
            selectInput(
              "sem_param_kind",
              "1. What kind of parameter do you want to vary?",
              choices = c(
                "Factor loadings" = "loadings",
                "Measurement errors (indicator residual variances)" = "errors",
                "Correlated residual (error covariance between two items)" = "corr_resid",
                "Structural path, factor correlation, or other parameter" = "other_param"
              ),
              selected = "loadings"
            ),
            conditionalPanel(
              "input.sem_param_kind == 'loadings' || input.sem_param_kind == 'errors'",
              radioButtons(
                "sem_param_scope",
                "2. Which specific parameter(s) should change?",
                choices = c(
                  "All in the model" = "all",
                  "All on one factor" = "factor",
                  "Pick individual parameter(s)" = "selected"
                ),
                selected = "all",
                inline = TRUE
              ),
              conditionalPanel(
                "input.sem_param_scope == 'factor'",
                selectInput("sem_rule_factor", "Choose factor", choices = "f", selected = "f")
              ),
              conditionalPanel(
                "input.sem_param_kind == 'loadings' && input.sem_param_scope == 'selected'",
                selectizeInput(
                  "sem_rule_loadings",
                  "Pick the exact factor loading(s) to vary",
                  choices = "f =~ y2",
                  selected = "f =~ y2",
                  multiple = TRUE
                )
              ),
              conditionalPanel(
                "input.sem_param_kind == 'errors' && input.sem_param_scope == 'selected'",
                selectizeInput(
                  "sem_rule_errors",
                  "Pick the exact indicator residual variance(s) to vary",
                  choices = "y4 ~~ y4",
                  selected = "y4 ~~ y4",
                  multiple = TRUE
                )
              )
            ),
            conditionalPanel(
              "input.sem_param_kind == 'corr_resid'",
              tags$label("2. Pick the two indicators for the correlated residual", class = "control-label"),
              layout_columns(
                col_widths = c(4, 4, 4),
                selectInput("sem_rule_cr_a", "Indicator A", choices = paste0("y", 1:4), selected = "y1"),
                selectInput("sem_rule_cr_b", "Indicator B", choices = paste0("y", 1:4), selected = "y2"),
                tags$div(
                  style = "padding-top: 1.8rem;",
                  checkboxInput("sem_rule_cr_omit", "Omit in baseline fit", value = TRUE)
                )
              )
            ),
            conditionalPanel(
              "input.sem_param_kind == 'other_param'",
              uiOutput("sem_extra_param_picker")
            ),
            uiOutput("sem_param_preview_ui"),
            uiOutput("sem_vals_mode_ui"),
            conditionalPanel(
              "!(input.sem_param_scope == 'selected' && input.sem_vals_mode == 'per_param')",
              textInput("sem_rule_vals", "3. Values to test (comma-separated)", "0.50, 0.70, 0.85")
            ),
            uiOutput("sem_per_param_vals_ui"),
            conditionalPanel(
              "input.sem_param_kind == 'loadings' && input.sem_param_scope != 'selected'",
              checkboxInput(
                "sem_rule_auto_resid",
                "Auto-adjust indicator residuals to 1 - loading^2 (keeps indicators standardized)",
                value = TRUE
              )
            ),
            uiOutput("sem_multi_mode_ui"),
            accordion(
              id = "sem_link_factor_acc",
              open = FALSE,
              accordion_panel(
                "Optional: Move in lockstep with another manipulated factor",
                tags$p(
                  class = "text-muted",
                  style = "font-size:0.79rem; margin-bottom:0.4rem;",
                  "Leave blank to keep this as its own independent design factor. Only enter a shared label if you want two separate additions with the same number of values to change together as one factor."
                ),
                textInput("sem_rule_group", "Shared factor label (optional)", "")
              )
            ),
            tags$div(
              class = "download-bar mt-2 mb-2",
              actionButton("add_sem_rule", "+ Add manipulated factor", class = "btn-mc-secondary btn-sm"),
              actionButton("remove_sem_rule", "Remove last", class = "btn-mc-ghost btn-sm"),
              actionButton("clear_sem_rules", "Clear all", class = "btn-mc-ghost btn-sm")
            ),
            tags$h6("Active manipulated parameter factors", style = "margin-top:0.45rem; margin-bottom:0.35rem;"),
            tags$div(class = "scroll-table", tableOutput("sem_param_rules_table"))
          ),
          tags$div(
            class = "cond-block",
            checkboxInput("sem_vary_est", "Compare SEM estimators (ML, MLR, MLM, WLSMV, DWLS, ULS)", value = FALSE),
            tags$p(
              class = "text-muted",
              style = "font-size:0.78rem; margin: 0.15rem 0 0 0;",
              "Want to compare linear vs. logistic (logit) vs. probit vs. exponential vs. nonlinear-in-parameters relationships? Use the Functional Forms & Links card in Step 1."
            ),
            conditionalPanel(
              "input.sem_vary_est",
              tags$div(
                class = "cond-block-body",
                selectizeInput(
                  "sem_estimators",
                  "Estimators to compare",
                  choices = c("ML", "MLR", "MLM", "WLSMV", "DWLS", "ULS"),
                  selected = "ML",
                  multiple = TRUE
                )
              )
            )
          ),
          tags$div(
            class = "cond-block",
            checkboxInput("sem_vary_missing", "Add missing data conditions (MCAR / MAR / MNAR)", value = FALSE),
            conditionalPanel(
              "input.sem_vary_missing",
              tags$div(
                class = "cond-block-body",
                layout_columns(
                  col_widths = c(4, 4, 4),
                  textInput("sem_missing_rate", "Missing rates (0 to <1)", "0, 0.15"),
                  selectInput("sem_missing_mech", "Mechanism(s)", choices = c("MCAR" = "mcar", "MAR" = "mar", "MNAR" = "mnar"), selected = "mcar", multiple = TRUE),
                  selectInput("sem_missing_handle", "lavaan handling", choices = c("fiml", "listwise", "pairwise"), selected = "fiml")
                ),
                layout_columns(
                  col_widths = c(4, 4, 4),
                  textInput("sem_missing_targets", "Targets (blank = auto)", ""),
                  textInput("sem_missing_driver", "MAR driver (blank = auto)", ""),
                  numericInput("sem_missing_slope", "Logistic slope", value = 1, min = -5, max = 5, step = 0.1)
                )
              )
            )
          ),
          tags$div(
            class = "cond-block",
            checkboxInput("sem_vary_nonnorm", "Add nonnormality (skewness / kurtosis)", value = FALSE),
            conditionalPanel(
              "input.sem_vary_nonnorm",
              tags$div(
                class = "cond-block-body",
                layout_columns(
                  col_widths = c(6, 6),
                  textInput("sem_skewness", "Skewness values", "0, 2"),
                  textInput("sem_kurtosis", "Excess kurtosis values", "0, 7")
                )
              )
            )
          ),
          tags$div(
            class = "cond-block",
            checkboxInput("sem_vary_groups", "Add multiple-group SEM", value = FALSE),
            conditionalPanel(
              "input.sem_vary_groups",
              tags$div(
                class = "cond-block-body",
                layout_columns(
                  col_widths = c(4, 4, 4),
                  textInput("sem_group_var", "Group variable", "group"),
                  textInput("sem_group_labels", "Group labels", "control, treatment"),
                  textInput("sem_group_props", "Proportions", "0.5, 0.5")
                )
              )
            )
          )
        ),

        # ---- 10-Model IRT Suite Conditions ----
        conditionalPanel(
          "output.active_family == 'irt_models'",
          checkboxGroupInput(
            "irtm_models_cond",
            "IRT model(s) to compare across conditions",
            choices = c(
              "1PL (Rasch)" = "1PL",
              "2PL" = "2PL",
              "3PL (Guessing c)" = "3PL",
              "4PL (Guessing c & Slipping d)" = "4PL",
              "GRM (Graded Response)" = "GRM",
              "PCM (Partial Credit)" = "PCM",
              "RSM (Rating Scale)" = "RSM",
              "NRM (Nominal Response)" = "NRM",
              "MIRT (2D Multidimensional)" = "MIRT",
              "NIRT (Nonparametric Kernel)" = "NIRT"
            ),
            selected = c("1PL", "2PL", "3PL", "GRM"),
            inline = TRUE
          ),
          textInput("irtm_n", "Sample sizes (N, comma-separated)", "250, 600"),
          tags$div(
            class = "cond-block",
            checkboxInput("irtm_vary_c", "Also vary 3PL / 4PL pseudo-guessing level (c)", value = FALSE),
            conditionalPanel(
              "input.irtm_vary_c",
              tags$div(
                class = "cond-block-body",
                textInput("irtm_c_vals", "Guessing values (c, 0 to 0.45)", "0.10, 0.25")
              )
            )
          )
        ),

        # ---- Functional Forms & Link Functions Conditions ----
        conditionalPanel(
          "output.active_family == 'functional_forms'",
          checkboxGroupInput(
            "ff_methods",
            "Competing functional forms & link functions (fitted on identical paired datasets)",
            choices = c(
              "Linear OLS (Identity link; linear in parameters)" = "Linear_OLS",
              "Quadratic OLS (Linear in parameters, curvilinear in X)" = "Quadratic_OLS",
              "Logistic Regression (Linear in the logit)" = "Logistic_Logit",
              "Probit Regression (Probit link)" = "Probit_Link",
              "Complementary Log-Log (Cloglog link)" = "Cloglog_Link",
              "Exponential GLM (Log link: log E[Y|X] = Xb)" = "LogLink_Exp_GLM",
              "Log-Transformed OLS (E[log Y|X] = Xb)" = "LogTransformed_OLS",
              "Nonlinear Exponential (NLS; nonlinear in parameters)" = "Nonlinear_Exp_NLS"
            ),
            selected = c("Linear_OLS", "Logistic_Logit", "Probit_Link", "Cloglog_Link")
          ),
          textInput("ff_n", "Sample sizes (N, comma-separated)", "150, 400"),
          tags$div(
            class = "cond-block",
            checkboxInput("ff_vary_dgm", "Also cross across multiple true data-generating relationships (DGMs)", value = FALSE),
            conditionalPanel(
              "input.ff_vary_dgm",
              tags$div(
                class = "cond-block-body",
                checkboxGroupInput(
                  "ff_dgms_cond",
                  "True DGM relationships to test",
                  choices = c(
                    "Logistic (logit)" = "logit",
                    "Probit" = "probit",
                    "Exponential (log-link)" = "exponential",
                    "Nonlinear saturation" = "nonlinear_exp",
                    "Quadratic (linear in params)" = "quadratic",
                    "Linear (identity)" = "linear"
                  ),
                  selected = c("logit", "exponential"),
                  inline = TRUE
                )
              )
            )
          ),
          tags$div(
            class = "cond-block",
            checkboxInput("ff_vary_beta1", "Also vary focal slope / rate (beta_1)", value = FALSE),
            conditionalPanel(
              "input.ff_vary_beta1",
              tags$div(
                class = "cond-block-body",
                textInput("ff_beta1_vals", "Slope / rate values (comma-separated)", "0.6, 1.3")
              )
            )
          )
        ),

        # ---- IRT vs SEM Conditions ----
        conditionalPanel(
          "output.active_family == 'irt_vs_sem'",
          checkboxGroupInput(
            "irt_methods",
            "Competing models to compare on identical simulated data",
            choices = c(
              "2PL / Graded IRT (Marginal ML)" = "IRT_MML",
              "Categorical SEM (lavaan WLSMV)" = "SEM_WLSMV",
              "Continuous SEM (lavaan ML)" = "SEM_ML"
            ),
            selected = c("IRT_MML", "SEM_WLSMV", "SEM_ML")
          ),
          textInput("irt_n", "Sample sizes (N, comma-separated)", "200, 500"),
          textInput("irt_loadings", "Uniform factor loading level(s)", "0.55, 0.80"),
          textInput("irt_categories", "Response categories (2 = binary, 5 = Likert)", "2, 5")
        ),

        # ---- Mixture Models vs ML Conditions (Harris & McCoach, 2025: all 10 methods & 8 conditions) ----
        conditionalPanel(
          "output.active_family == 'mixture_vs_ml'",
          checkboxGroupInput(
            "mix_methods",
            "All 10 Harris & McCoach (2025) competing classifiers (paired on identical simulated data)",
            choices = c(
              "[Mixture] LCA (Unconstrained 2-class LPA/LCA)" = "LCA",
              "[Mixture] LCA 90/10 (Prevalence-informed 90/10 LCA)" = "LCA_90_10",
              "[Mixture] Bayesian LCA (2-chain Gibbs MCMC)" = "Bayesian_LCA",
              "[Mixture] Factor Mixture Model (5-factor Big Five)" = "Factor_Mixture",
              "[Unsupervised ML] Hierarchical Clustering (Complete linkage)" = "Hierarchical_Clustering",
              "[Unsupervised ML] K-means Clustering (2-class)" = "Kmeans",
              "[Unsupervised ML] K-medians Clustering (L1 2-class)" = "Kmedians",
              "[Supervised ML 70/30] Classification Tree (Gini CART)" = "Classification_Tree",
              "[Supervised ML 70/30] Conditional Inference Tree (ctree)" = "Conditional_Inference_Tree",
              "[Supervised ML 70/30] Evolutionary Tree (evtree)" = "Evolutionary_Tree"
            ),
            selected = c(
              "LCA", "LCA_90_10", "Bayesian_LCA", "Factor_Mixture",
              "Hierarchical_Clustering", "Kmeans", "Kmedians",
              "Classification_Tree", "Conditional_Inference_Tree", "Evolutionary_Tree"
            )
          ),
          conditionalPanel(
            "input.mix_paradigm == 'single_pop'",
            tags$div(
              class = "param-preview-box",
              tags$strong("Single Large Pseudo-Population (reps = 1): "),
              "Matches Harris & McCoach (2025): generates one large synthetic population per checked condition (no repeated replications) and fits all selected classifiers on that exact same population. Click Quick Pilot in the sidebar for an instant N = 1,000 preview, or Run Full Simulation for your chosen N."
            )
          ),
          conditionalPanel(
            "input.mix_paradigm == 'repeated' || input.mix_pop_n == 'custom'",
            textInput("mix_n", "Sample size(s) (N, comma-separated)", "100000")
          ),
          conditionalPanel(
            "input.mix_design_mode == 'paper'",
            checkboxGroupInput(
              "mix_paper_conds",
              "Exact Harris & McCoach (2025) Table 2-5 conditions to run",
              choices = c(
                "C2E5V25 (25 vars, N +0.5 SD)" = "C2E5V25",
                "C2E10V25 (25 vars, N +1.0 SD)" = "C2E10V25",
                "C2E15V25 (25 vars, N +1.5 SD)" = "C2E15V25",
                "C2E5V40 (40 vars, N +0.5 SD)" = "C2E5V40",
                "C2E10V40 (40 vars, N +1.0 SD)" = "C2E10V40",
                "C2E15V40 (40 vars, N +1.5 SD)" = "C2E15V40",
                "C2E15V25_SmallVar (25 vars, N +1.5 SD, SmallVar)" = "C2E15V25_SmallVar",
                "C2E15V40_SmallVar (40 vars, N +1.5 SD, SmallVar)" = "C2E15V40_SmallVar"
              ),
              selected = c(
                "C2E5V25", "C2E10V25", "C2E15V25",
                "C2E5V40", "C2E10V40", "C2E15V40",
                "C2E15V25_SmallVar", "C2E15V40_SmallVar"
              ),
              inline = FALSE
            )
          ),
          conditionalPanel(
            "input.mix_design_mode == 'custom'",
            textInput("mix_effect_sizes", "Neuroticism mean difference (SD units)", "0.5, 1.0, 1.5"),
            textInput("mix_resid_vars", "Minority Neuroticism residual variance (0.51 normal, 0.16 SmallVar)", "0.51, 0.16")
          )
        ),

        # ---- OLS Conditions ----
        conditionalPanel(
          "output.active_family == 'ols'",
          textInput("ols_n", "Sample sizes (N, comma-separated)", "50, 150, 300"),
          tags$div(
            class = "cond-block",
            checkboxInput("ols_vary_rho", "Vary predictor correlation (collinearity)", value = TRUE),
            conditionalPanel(
              "input.ols_vary_rho",
              tags$div(class = "cond-block-body", textInput("ols_rho", "Predictor correlation(s) rho", "0.00, 0.50"))
            )
          ),
          tags$div(
            class = "cond-block",
            checkboxInput("ols_vary_sd", "Vary residual error SD", value = FALSE),
            conditionalPanel(
              "input.ols_vary_sd",
              tags$div(class = "cond-block-body", textInput("ols_error_sd", "Residual SD value(s)", "1, 2"))
            )
          )
        ),

        # ---- Reliability Conditions ----
        conditionalPanel(
          "output.active_family == 'reliability'",
          textInput("rel_n", "Sample sizes (N, comma-separated)", "100, 300"),
          checkboxGroupInput(
            "rel_patterns",
            "Loading patterns to compare",
            choices = c("Tau-equivalent (equal loadings)" = "tau_equivalent", "Congeneric (unequal loadings)" = "congeneric"),
            selected = c("tau_equivalent", "congeneric")
          ),
          tags$div(
            class = "cond-block",
            checkboxInput("rel_vary_ce", "Vary local dependence (correlated error between items 1 & 2)", value = FALSE),
            conditionalPanel(
              "input.rel_vary_ce",
              tags$div(class = "cond-block-body", textInput("rel_ce_vals", "Error covariance values (0 = none)", "0, 0.25"))
            )
          )
        ),

        # ---- MLM R2 Conditions ----
        conditionalPanel(
          "output.active_family == 'mlm_r2'",
          textInput("mlm_n_clusters", "Number of clusters (Level-2 J)", "30, 80"),
          textInput("mlm_cluster_size", "Observations per cluster (Level-1 n_j)", "15, 30"),
          textInput("mlm_tau11", "Random slope variance(s) (tau_11)", "0.05, 0.20")
        ),

        # ---- Location-Scale Conditions ----
        conditionalPanel(
          "output.active_family == 'location_scale'",
          textInput("ls_n", "Sample sizes (N, comma-separated)", "150, 400"),
          textInput("ls_gamma1", "Log-scale slope(s) gamma_1 (include 0 for Type I error)", "0.0, 0.40")
        ),

        # ---- Ordinal Logistic Conditions ----
        conditionalPanel(
          "output.active_family == 'ordinal_logistic'",
          textInput("ol_n", "Sample sizes (N, comma-separated)", "200, 500"),
          checkboxGroupInput(
            "ol_thresholds",
            "Category threshold profiles",
            choices = c("Symmetric (-1, 0, 1)" = "symmetric", "Skewed (0, 0.8, 1.8)" = "skewed"),
            selected = c("symmetric", "skewed")
          )
        ),

        # ---- Custom R Code Conditions note ----
        conditionalPanel(
          "output.active_family == 'custom_code'",
          tags$p(class = "text-muted", "Conditions for Advanced Custom R Code are defined by your `conditions` R expression in Step 1. Preview the expanded grid on the right.")
        )
      ),

      # ---- Right: Factor Audit Table & Live Crossed Condition Grid ----
      card(
        card_header(textOutput("condition_grid_title", inline = TRUE)),
        uiOutput("condition_guardrail_ui"),
        uiOutput("condition_breakdown_ui"),
        tags$h6("Factor Audit Table (what varies vs. stays fixed)", style = "margin-top:0.25rem; margin-bottom:0.45rem;"),
        tags$div(class = "scroll-table mb-3", tableOutput("factor_audit_step2")),
        accordion(
          id = "cond_grid_acc",
          open = "Expanded condition grid",
          accordion_panel(
            "Expanded condition grid",
            tags$div(class = "scroll-table", tableOutput("condition_grid_preview"))
          )
        )
      )
    ),
    step_nav_footer(
      prev_id = "back_to_step1", prev_label = "\u2190 Back to Step 1: Data & Models",
      next_id = "goto_step3", next_label = "Continue to Step 3: Plan & Check \u2192"
    )
  )
}

ui_step_3_plan <- function() {
  tagList(
    step_header(
      3,
      "Plan replications, audit conditions, and run pre-flight checks",
      "Verify every manipulated factor before running, justify replications by target MCSE (Morris, White, & Crowther, 2019), then launch a quick pilot or full study."
    ),
    card(
      card_header("Verify Your Design Before Running: Factor Audit Table"),
      uiOutput("step3_guardrail_ui"),
      tags$div(class = "scroll-table", tableOutput("factor_audit_step3"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Replications & Morris et al. (2019) MCSE Planner"),
        layout_columns(
          col_widths = c(6, 6),
          numericInput("reps", "Replications per condition", value = 100, min = 1, step = 10),
          tags$div(
            numericInput("alpha", "Significance level (alpha)", value = 0.05, min = 0.001, max = 0.50, step = 0.01),
            tags$div(
              class = "text-muted",
              style = "font-size: 0.78rem; margin-top: -0.55rem; margin-bottom: 0.45rem; white-space: nowrap;",
              "0 < alpha < 1 \u00b7 ",
              actionLink("reset_alpha_btn", "Reset to 0.05", style = "white-space: nowrap; font-weight: 600;")
            )
          )
        ),
        tags$hr(style = "margin: 0.6rem 0;"),
        tags$strong("MCSE replication calculator"),
        layout_columns(
          col_widths = c(6, 6),
          selectInput(
            "plan_metric",
            "Target metric",
            choices = c("CI coverage" = "coverage", "Statistical power" = "power", "Type I error" = "type_i_error", "Bias (uses pilot EmpSE)" = "bias"),
            selected = "coverage"
          ),
          numericInput("plan_mcse", "Target MCSE", value = 0.005, min = 0.0005, max = 0.1, step = 0.001)
        ),
        layout_columns(
          col_widths = c(4, 4, 4),
          numericInput("plan_expected", "Expected rate", value = 0.95, min = 0.01, max = 0.99, step = 0.01),
          numericInput("plan_emp_se", "Empirical SE", value = 0.10, min = 0.001, step = 0.01),
          numericInput("plan_conv", "Convergence", value = 1.00, min = 0.10, max = 1.00, step = 0.05)
        ),
        uiOutput("replication_plan_ui"),
        actionButton("apply_planned_reps", "Use recommended replications", class = "btn-mc-secondary btn-sm")
      ),
      card(
        card_header("Pre-flight design check"),
        uiOutput("preflight_banner"),
        tags$div(class = "scroll-table", tableOutput("preflight_table")),
        tags$hr(style = "margin: 0.75rem 0;"),
        tags$div(
          class = "download-bar",
          actionButton("step3_pilot", "Run Quick Pilot (20 reps)", class = "btn-mc-secondary"),
          actionButton("step3_run", "Run Full Simulation \u2192", class = "btn-mc-primary")
        )
      )
    ),
    card(
      card_header("Performance metrics to compute & report"),
      selectizeInput(
        "selected_metrics",
        NULL,
        choices = metric_catalog("sem")$metric,
        selected = default_metrics("sem"),
        multiple = TRUE,
        width = "100%"
      ),
      accordion(
        id = "metric_glossary_acc",
        open = FALSE,
        accordion_panel(
          "Plain-English metric glossary (Morris, White, & Crowther, 2019)",
          tags$div(class = "scroll-table", tableOutput("metric_glossary"))
        )
      )
    ),
    step_nav_footer(
      prev_id = "back_to_step2", prev_label = "\u2190 Back to Step 2: Conditions",
      next_id = "goto_step4", next_label = "Continue to Step 4: Results & Plots \u2192"
    )
  )
}

ui_step_4_results <- function() {
  tagList(
    step_header(
      4,
      "Explore results, plots, and publication diagnostics",
      "Inspect parameter recovery visually, download APA-ready tables, and review automated convergence and readiness audits."
    ),
    uiOutput("results_empty_state"),
    uiOutput("results_kpi_strip"),
    conditionalPanel(
      "output.has_study",
      navset_pill(
        id = "results_subtabs",
        nav_panel(
          "Visualizations",
          value = "visualizations",
          tags$div(style = "margin-top: 0.85rem;"),
          layout_columns(
            col_widths = c(4, 8),
            card(
              card_header("Plot controls"),
              selectInput(
                "plot_type",
                "Chart style",
                choices = c(
                  "Line / Comparison bars" = "line",
                  "Box-and-whisker plot" = "boxplot",
                  "MCSE forest plot (\u00b11.96)" = "forest",
                  "Zip plot (CI coverage)" = "zip",
                  "Heatmap" = "heatmap",
                  "IRT curves (ICC/CRC, TIF & SEM)" = "irt_curves"
                ),
                selected = "line"
              ),
              conditionalPanel(
                "input.plot_type != 'boxplot' && input.plot_type != 'zip' && input.plot_type != 'irt_curves'",
                selectInput("plot_metric", "Metric", choices = c("bias", "rmse", "coverage", "power", "type_i_error"))
              ),
              conditionalPanel(
                "input.plot_type != 'irt_curves'",
                uiOutput("plot_term_ui")
              ),
              conditionalPanel(
                "input.plot_type == 'zip'",
                uiOutput("plot_zip_cond_ui")
              ),
              conditionalPanel(
                "input.plot_type == 'irt_curves'",
                selectInput(
                  "plot_irt_model",
                  "IRT model",
                  choices = c(
                    "1PL (Rasch)" = "1PL",
                    "2PL" = "2PL",
                    "3PL (Guessing)" = "3PL",
                    "4PL (Guessing & Slipping)" = "4PL",
                    "GRM (Graded Response)" = "GRM",
                    "PCM (Partial Credit)" = "PCM",
                    "RSM (Rating Scale)" = "RSM",
                    "NRM (Nominal Response)" = "NRM",
                    "MIRT (2D Multidimensional)" = "MIRT",
                    "NIRT (Nonparametric Kernel)" = "NIRT"
                  ),
                  selected = "2PL"
                ),
                selectInput(
                  "plot_irt_view",
                  "IRT curve view",
                  choices = c(
                    "Full 2x2 Suite (ICC + IIF + TIF/SEM + TCC)" = "all",
                    "Item / Category Response Curves" = "icc",
                    "Test Information & SEM(theta)" = "tif_sem",
                    "Item Information (IIF) / MIRT Biplot" = "iif",
                    "Test Characteristic Curve (TCC)" = "tcc"
                  ),
                  selected = "all"
                ),
                numericInput("plot_irt_item", "Focal item (CRC/MIRT/NIRT)", value = 1, min = 1, max = 20, step = 1)
              ),
              uiOutput("plot_metric_help"),
              tags$hr(),
              downloadButton("download_plot_png", "Download PNG", class = "btn-mc-secondary w-100")
            ),
            card(
              full_screen = TRUE,
              card_header("Performance plot"),
              plotOutput("metric_plot", height = "480px")
            )
          )
        ),
        nav_panel(
          "Confusion Matrices & Classification",
          value = "classification",
          tags$div(style = "margin-top: 0.85rem;"),
          card(
            full_screen = TRUE,
            card_header("Classification Diagnostics & 2\u00d72 Confusion Matrices"),
            layout_columns(
              col_widths = c(4, 5, 3),
              uiOutput("clf_cond_ui"),
              selectInput(
                "clf_view",
                "Classification visual",
                choices = c(
                  "2\u00d72 Confusion Matrices (all classifiers)" = "cm_grid",
                  "4-Metric Comparison (Accuracy, PPV, Sensitivity, Specificity)" = "profile"
                ),
                selected = "cm_grid"
              ),
              tags$div(
                style = "padding-top: 1.85rem;",
                class = "download-bar",
                downloadButton("download_clf_png", "PNG", class = "btn-mc-secondary btn-sm"),
                downloadButton("download_clf_csv", "CSV", class = "btn-mc-ghost btn-sm")
              )
            ),
            plotOutput("clf_plot", height = "600px")
          ),
          card(
            card_header("Classification & Confusion Matrix Summary Table (TP, FP, FN, TN, Accuracy, PPV, Sensitivity, Specificity, F1)"),
            tags$p(
              class = "text-muted",
              style = "font-size: 0.82rem; margin-bottom: 0.45rem;",
              "Supervised trees (CART, Conditional Inference Tree, Evolutionary Tree) are evaluated on the 30% holdout test split; unsupervised mixture and clustering models are evaluated on all N observations."
            ),
            tags$div(class = "scroll-table", tableOutput("clf_table"))
          )
        ),
        nav_panel(
          "APA Table & Summary",
          tags$div(style = "margin-top: 0.85rem;"),
          card(
            card_header("Download tables & data"),
            tags$div(
              class = "download-bar",
              downloadButton("download_apa_word", "APA Word (.doc)", class = "btn-mc-primary"),
              downloadButton("download_apa_html", "APA HTML (.html)", class = "btn-mc-secondary"),
              downloadButton("download_apa_md", "APA Markdown (.md)", class = "btn-mc-ghost"),
              downloadButton("download_results_summary", "Summary CSV", class = "btn-mc-ghost"),
              downloadButton("download_raw_results", "Raw Replications CSV", class = "btn-mc-ghost")
            )
          ),
          card(
            full_screen = TRUE,
            card_header("APA-style performance table"),
            uiOutput("apa_pretty")
          ),
          card(
            full_screen = TRUE,
            card_header("Full metric summary"),
            tags$div(class = "scroll-table", tableOutput("summary_table"))
          )
        ),
        nav_panel(
          "Diagnostics & Readiness",
          tags$div(style = "margin-top: 0.85rem;"),
          card(
            card_header("Computational Cost & Model Runtime Comparison (per replication & total)"),
            tags$p(
              class = "text-muted",
              style = "font-size:0.82rem; margin-bottom:0.45rem;",
              "Per-replication elapsed wall-clock fitting time recorded automatically across every condition and competing model."
            ),
            tags$div(class = "scroll-table", tableOutput("timing_summary_table"))
          ),
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header("Automated diagnostics"),
              tags$div(class = "scroll-table", tableOutput("diagnostics_table")),
              tags$hr(),
              plotOutput("diagnostics_plot", height = "220px")
            ),
            card(
              card_header("Prioritized recommendations & checklist"),
              tags$div(class = "scroll-table", tableOutput("recommendations_table")),
              tags$hr(),
              tags$div(class = "scroll-table", tableOutput("checklist_table"))
            )
          ),
          accordion(
            id = "diag_details_acc",
            open = FALSE,
            accordion_panel("SEM truth map & missingness calibration", tableOutput("truth_map_table"), tags$hr(), tableOutput("missingness_table")),
            accordion_panel("Reproducibility metadata & checksum", tableOutput("repro_table"), downloadButton("download_reproducibility", "Download YAML", class = "btn-mc-ghost btn-sm"))
          )
        ),
        nav_panel(
          "Run Manifest",
          tags$div(style = "margin-top: 0.85rem;"),
          card(
            card_header("Checkpoints & execution log"),
            tags$div(
              class = "download-bar mb-2",
              actionButton("refresh_manifest", "Refresh manifest", class = "btn-mc-ghost btn-sm"),
              actionButton("retry_failed", "Retry failed conditions", class = "btn-mc-secondary btn-sm")
            ),
            tags$div(class = "scroll-table", tableOutput("run_manifest_table")),
            tags$hr(),
            tags$h6("Runtime estimate"),
            tableOutput("runtime_estimate_table")
          )
        )
      )
    ),
    step_nav_footer(
      prev_id = "back_to_step3", prev_label = "\u2190 Back to Step 3: Plan & Check",
      next_id = "goto_step5", next_label = "Continue to Step 5: Export & Reproduce \u2192"
    )
  )
}

ui_step_5_export <- function(app_output_dir) {
  tagList(
    step_header(
      5,
      "Export reproducible R code, methods prose, and Quarto project",
      "Every point-and-click choice translates cleanly into transparent, rerunnable R code and manuscript-ready prose."
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        full_screen = TRUE,
        card_header("Standalone reproducible R script"),
        tags$p(class = "text-muted", style = "font-size:0.86rem;", "Run this script in any R session or HPC cluster to reproduce the exact same random draws."),
        tags$div(class = "download-bar mb-2", downloadButton("download_r_code", "Download .R script", class = "btn-mc-primary")),
        tags$div(style = "max-height: 360px; overflow: auto;", verbatimTextOutput("r_code_out"))
      ),
      card(
        card_header("Draft methods text & Quarto project"),
        tags$h6("Methods paragraph"),
        tags$div(
          class = "download-bar mb-2",
          tags$button(id = "copy_methods_btn", type = "button", class = "btn btn-mc-ghost btn-sm", "Copy paragraph"),
          downloadButton("download_methods_text", "Download Methods (.md)", class = "btn-mc-secondary btn-sm")
        ),
        verbatimTextOutput("methods_text_out"),
        tags$hr(),
        tags$h6("Self-contained Quarto project"),
        textInput("export_path", "Export directory", file.path(app_output_dir, "quarto", "mcsimr_project")),
        tags$div(
          class = "download-bar mb-2",
          actionButton("export_quarto", "Export Quarto project", class = "btn-mc-primary"),
          downloadButton("download_export_zip", "Download project (.zip)", class = "btn-mc-secondary")
        ),
        verbatimTextOutput("export_status")
      )
    ),
    step_nav_footer(prev_id = "back_to_step4", prev_label = "\u2190 Back to Step 4: Results & Plots")
  )
}
