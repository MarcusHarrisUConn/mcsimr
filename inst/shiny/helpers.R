# Helper builders and utilities for the mcsimr Shiny workbench.
# Calls only base/stats/lavaan and exported mcsimr functions.

split_csv <- function(x) {
  if (is.null(x)) return(character())
  vals <- trimws(unlist(strsplit(as.character(x), ",", fixed = TRUE)))
  vals[nzchar(vals)]
}

parse_numeric <- function(x) {
  suppressWarnings(as.numeric(split_csv(x)))
}

parse_character <- function(x) {
  split_csv(x)
}

parse_optional_character <- function(x) {
  vals <- split_csv(x)
  vals <- vals[nzchar(vals)]
  if (!length(vals)) return(NULL)
  vals
}

validate_custom_code_ast <- function(expr, label = "Custom code") {
  if (isTRUE(getOption("mcsimr.allow_unsafe_code", FALSE))) {
    return(invisible(TRUE))
  }
  blocked_calls <- c(
    # OS, shell, process, and DoS primitives
    "system", "system2", "shell", "shell.exec", "pipe", "fifo", "browseURL", "Sys.sleep",
    # Filesystem write, modify, and delete
    "unlink", "file.remove", "file.rename", "file.copy", "file.create",
    "file.append", "file.chmod", "dir.create",
    "writeLines", "writeChar", "writeBin", "write.csv", "write.csv2", "write.table",
    "save", "saveRDS", "sink", "dput", "dump",
    # Filesystem read, listing, and connections
    "readLines", "readChar", "readBin", "readRDS", "read.csv", "read.csv2",
    "read.table", "read.delim", "scan", "load", "file", "gzfile", "bzfile",
    "xzfile", "unz", "open", "close", "list.files", "list.dirs", "dir",
    "file.info", "file.exists", "dir.exists", "Sys.glob", "normalizePath",
    "path.expand", "getwd", "setwd",
    # Environment variables, secrets, and runtime options
    "Sys.getenv", "Sys.setenv", "Sys.unsetenv", "Sys.chmod", "Sys.info",
    "Sys.which", "options", "getOption",
    # Network and parallel worker escapes
    "download.file", "url", "socketConnection", "socketSelect",
    "makeCluster", "makePSOCKcluster", "makeForkCluster", "curlGetHeaders",
    # Evaluation, parsing, reflection, and namespace manipulation
    "eval", "evalq", "eval.parent", "local", "parse", "str2lang", "str2expression",
    "source", "sys.source", "call", "as.call", "as.name", "as.symbol",
    "get", "mget", "get0", "exists", "assign", "rm", "remove", "match.fun",
    "getExportedValue", "getFromNamespace", "asNamespace", "getNamespace",
    "loadNamespace", "requireNamespace", "attachNamespace", "library", "require",
    "attach", "detach", "baseenv", "globalenv", "emptyenv", "parent.frame",
    "parent.env", "environment", "dyn.load", "dyn.unload",
    "assignInNamespace", "assignInMyNamespace", "unlockBinding", "lockBinding",
    "bindingIsLocked", "trace", "untrace", "debug", "Recall",
    "q", "quit", "stopApp"
  )
  safe_docall_targets <- c("rbind", "cbind", "c", "list", "data.frame")

  extract_head_name <- function(head_node) {
    if (is.symbol(head_node)) {
      return(as.character(head_node))
    }
    if (is.character(head_node) && length(head_node) == 1L) {
      return(head_node)
    }
    if (is.call(head_node)) {
      op <- as.character(head_node[[1L]])[1L]
      if (identical(op, ":::") && length(head_node) >= 3L) {
        stop(
          label, " blocked internal namespace access `:::`. Set options(mcsimr.allow_unsafe_code = TRUE) locally only if you trust this code.",
          call. = FALSE
        )
      }
      if (identical(op, "::") && length(head_node) >= 3L) {
        return(as.character(head_node[[3L]])[1L])
      }
      if (op %in% c("[[", "[", "$")) {
        stop(
          label, " blocked computed/indexed function invocation `", op, "()` in safe mode.",
          call. = FALSE
        )
      }
    }
    NULL
  }

  walk <- function(node) {
    if (is.null(node) || is.atomic(node) || is.symbol(node)) {
      return(invisible(NULL))
    }
    if (is.call(node)) {
      op_direct <- if (is.symbol(node[[1L]])) as.character(node[[1L]]) else ""
      if (identical(op_direct, ":::")) {
        stop(
          label, " blocked internal namespace access `:::`. Set options(mcsimr.allow_unsafe_code = TRUE) locally only if you trust this code.",
          call. = FALSE
        )
      }
      fn_nm <- extract_head_name(node[[1L]])
      if (!is.null(fn_nm)) {
        if (fn_nm %in% blocked_calls) {
          stop(
            label, " blocked unsafe call `", fn_nm,
            "()`. Set options(mcsimr.allow_unsafe_code = TRUE) locally only if you trust this code.",
            call. = FALSE
          )
        }
        if (identical(fn_nm, "cat")) {
          arg_nms <- names(node)
          if (!is.null(arg_nms) && "file" %in% arg_nms) {
            stop(
              label, " blocked file output in `cat(..., file = ...)` in safe mode.",
              call. = FALSE
            )
          }
        }
        if (identical(fn_nm, "do.call")) {
          tgt <- if (length(node) >= 2L) extract_head_name(node[[2L]]) else NULL
          if (is.null(tgt) || !(tgt %in% safe_docall_targets)) {
            stop(
              label, " blocked dynamic `do.call()` target. Only rbind/cbind/c/list/data.frame are permitted in safe mode.",
              call. = FALSE
            )
          }
        }
      }
      for (i in seq_along(node)) walk(node[[i]])
      return(invisible(NULL))
    }
    if (is.expression(node) || is.pairlist(node) || is.list(node)) {
      for (i in seq_along(node)) walk(node[[i]])
    }
    invisible(NULL)
  }

  walk(expr)
  invisible(TRUE)
}

validate_safe_output_path <- function(path, base_dir, label = "Output path") {
  if (is.null(path) || !length(path)) {
    stop(label, " cannot be empty.", call. = FALSE)
  }
  raw <- trimws(as.character(path)[1L])
  if (!nzchar(raw)) {
    stop(label, " cannot be empty.", call. = FALSE)
  }
  if (any(charToRaw(raw) == as.raw(0L)) || grepl("[[:cntrl:]]", raw)) {
    stop(label, " contains an invalid control character.", call. = FALSE)
  }
  if (grepl("(^|[\\\\/])\\.\\.([\\\\/]|$)", raw)) {
    stop(label, " cannot contain parent directory traversal (`..`).", call. = FALSE)
  }
  norm <- normalizePath(path.expand(raw), winslash = "/", mustWork = FALSE)
  home <- normalizePath(path.expand("~"), winslash = "/", mustWork = FALSE)
  if (norm %in% c("/", home) || grepl("^[A-Za-z]:/?$", norm)) {
    stop(label, " cannot target the filesystem root or home directory directly.", call. = FALSE)
  }
  if (isTRUE(getOption("mcsimr.restrict_paths", FALSE)) && !is.null(base_dir) && nzchar(base_dir)) {
    base_norm <- normalizePath(path.expand(base_dir), winslash = "/", mustWork = FALSE)
    prefix <- paste0(sub("/+$", "", base_norm), "/")
    if (!identical(norm, sub("/+$", "", base_norm)) && !startsWith(norm, prefix)) {
      stop(label, " must stay inside the configured app output directory: ", base_norm, call. = FALSE)
    }
  }
  norm
}

eval_custom_expr <- function(code, label) {
  if (!isTRUE(getOption("mcsimr.allow_custom_code", TRUE))) {
    stop(label, " disabled: options(mcsimr.allow_custom_code = FALSE).", call. = FALSE)
  }
  txt <- trimws(paste(as.character(code), collapse = "\n"))
  if (!nzchar(txt)) return(NULL)
  expr <- tryCatch(
    parse(text = txt),
    error = function(e) stop(label, " syntax error: ", conditionMessage(e), call. = FALSE)
  )
  validate_custom_code_ast(expr, label = label)
  non_global <- setdiff(search(), ".GlobalEnv")
  parent_env <- if (length(non_global)) as.environment(non_global[[1L]]) else baseenv()
  env <- new.env(parent = parent_env)
  tryCatch(
    eval(expr, envir = env),
    error = function(e) stop(label, " evaluation error: ", conditionMessage(e), call. = FALSE)
  )
}

model_domain_catalog <- function() {
  list(
    latent = list(
      id = "latent",
      title = "Latent Variable & Psychometrics",
      badge = "4 models",
      desc = "SEM (lavaan), 10-model IRT suite, alpha vs. omega reliability, and cross-paradigm SEM \u2192 IRT comparisons.",
      members = c("sem", "irt_models", "reliability", "irt_vs_sem"),
      default_member = "sem"
    ),
    regression = list(
      id = "regression",
      title = "Regression & Functional Forms",
      badge = "4 models",
      desc = "OLS linear regression, linear vs. logistic / probit / exponential links, ordinal logistic, and location-scale models.",
      members = c("ols", "functional_forms", "ordinal_logistic", "location_scale"),
      default_member = "ols"
    ),
    multilevel_class = list(
      id = "multilevel_class",
      title = "Multilevel & Classification",
      badge = "2 models",
      desc = "Two-level Rights & Sterba (2019) R-squared variance decomposition and Harris & McCoach (2025) mixture vs. ML.",
      members = c("mlm_r2", "mixture_vs_ml"),
      default_member = "mlm_r2"
    ),
    custom = list(
      id = "custom",
      title = "Custom R Study",
      badge = "Any R model",
      desc = "Write or load any R data generator, competing method list, or external CRAN package (e.g., lme4, mirt, ordinal).",
      members = "custom_code",
      default_member = "custom_code"
    )
  )
}

domain_for_family <- function(fid) {
  doms <- model_domain_catalog()
  for (did in names(doms)) {
    if (fid %in% doms[[did]]$members) return(did)
  }
  "latent"
}

model_family_catalog <- function() {
  list(
    irt_models = list(
      id = "irt_models",
      domain = "latent",
      short_title = "IRT Suite (10 Models)",
      group = "single",
      title = "IRT Suite (1PL\u20134PL, GRM, PCM, RSM, NRM, MIRT, NIRT)",
      badge = "10 IRT Models",
      tagline = "Dichotomous (1PL\u20134PL), polytomous (GRM, PCM, RSM, NRM), 2D MIRT contours, & nonparametric NIRT with ICC/CRC, IIF, TIF & SEM",
      engine = "custom",
      study_name = "IRT Parameter & Information Recovery Suite",
      research_question = "How accurately do Marginal Maximum Likelihood and kernel smoothing recover item parameters, marginal reliability, Standard Error of Measurement, and runtime across IRT models?"
    ),
    irt_vs_sem = list(
      id = "irt_vs_sem",
      domain = "latent",
      short_title = "Cross-Paradigm (SEM \u2192 IRT)",
      group = "compare",
      title = "Cross-Paradigm: SEM Data \u2192 IRT vs. SEM",
      badge = "Cross-Paradigm",
      tagline = "Generate data from an SEM/factor model and compare Marginal ML IRT, categorical SEM (WLSMV), and continuous SEM (ML) on identical samples",
      engine = "custom",
      study_name = "Cross-Paradigm Comparison: SEM Data to IRT vs. SEM",
      research_question = "When data are generated from a latent factor model with binary or Likert items, how accurately do IRT (MML), categorical SEM (WLSMV), and continuous SEM (ML) recover factor loadings?"
    ),
    functional_forms = list(
      id = "functional_forms",
      domain = "regression",
      short_title = "Functional Forms & Links",
      group = "compare",
      title = "Functional Forms & Links",
      badge = "Linear / Logit / Exp",
      tagline = "Compare linear OLS, linear-in-parameters polynomial, logistic (logit), probit, cloglog, log-link exponential GLM, log-OLS, & nonlinear-in-parameters models",
      engine = "custom",
      study_name = "Functional Form & Link Function Comparison",
      research_question = "How accurately do linear, linear-in-parameters polynomial, logistic/probit/cloglog link, log-link exponential GLM, log-transformed OLS, and nonlinear-in-parameters models recover Average Marginal Effects and conditional mean curves?"
    ),
    mixture_vs_ml = list(
      id = "mixture_vs_ml",
      domain = "multilevel_class",
      short_title = "Mixture vs. ML (Harris & McCoach, 2025)",
      group = "benchmark",
      title = "Mixture Models vs. Machine Learning (Harris & McCoach, 2025)",
      badge = "N = 100,000 · 1 Draw",
      tagline = "Single large pseudo-population (N = 100,000, no reps) across all 8 Big Five conditions and all 10 classifiers: LCA, 90/10 LCA, Bayesian Gibbs, 5-Factor Mixture, Hierarchical, K-means/medians, CART, ctree & evtree",
      engine = "custom",
      study_name = "Classify with Caution (Harris & McCoach, 2025): 10-Method Big Five Benchmark (N = 100,000)",
      research_question = "Across the 8 Big Five two-class mixture pseudo-populations (N = 100,000, single draw, no replications) of Harris & McCoach (2025), how do 4 probabilistic mixture models, 3 unsupervised clustering methods, and 3 supervised tree models compare on Accuracy, PPV, Sensitivity, Specificity, and Runtime?"
    ),
    sem = list(
      id = "sem",
      domain = "latent",
      short_title = "SEM (lavaan)",
      group = "single",
      title = "SEM (lavaan)",
      badge = "Multi-Model & Ordinal",
      tagline = "Vary all/selected loadings, measurement error, correlated residuals, direct covariance-matrix DGMs, ordinal Likert WLSMV, missingness, and competing fitted SEM models",
      engine = "sem",
      study_name = "SEM Monte Carlo Simulation",
      research_question = "How do sample size, factor loadings, measurement error, and competing SEM specifications affect parameter recovery?"
    ),
    ols = list(
      id = "ols",
      domain = "regression",
      short_title = "OLS Linear Regression",
      group = "single",
      title = "OLS Regression",
      badge = "Linear Models",
      tagline = "Power, Type I error, predictor collinearity, residual noise, and omitted-variable bias",
      engine = "ols",
      study_name = "OLS Monte Carlo Simulation",
      research_question = "How does OLS regression coefficient recovery vary across sample size, collinearity, and error variance?"
    ),
    reliability = list(
      id = "reliability",
      domain = "latent",
      short_title = "Reliability (Alpha vs. Omega)",
      group = "single",
      title = "Reliability (Alpha vs. Omega)",
      badge = "Psychometrics",
      tagline = "Compare Cronbach's alpha and McDonald's omega across loading patterns, scale type, and correlated errors",
      engine = "custom",
      study_name = "Reliability Estimation: Alpha vs. Omega",
      research_question = "How do Cronbach's alpha and McDonald's omega perform under tau-equivalent versus congeneric loadings?"
    ),
    mlm_r2 = list(
      id = "mlm_r2",
      domain = "multilevel_class",
      short_title = "Multilevel R\u00b2 (Rights & Sterba)",
      group = "single",
      title = "Multilevel R-Squared",
      badge = "Rights & Sterba (2019)",
      tagline = "Two-level random-intercept and random-slope variance decomposition across cluster designs via exact REML",
      engine = "custom",
      study_name = "Multilevel R-Squared Variance Decomposition",
      research_question = "How accurately does REML recover Rights and Sterba (2019) multilevel R-squared components across cluster designs?"
    ),
    location_scale = list(
      id = "location_scale",
      domain = "regression",
      short_title = "Location-Scale (Heteroscedastic)",
      group = "single",
      title = "Location-Scale Model",
      badge = "Heteroscedasticity",
      tagline = "Simultaneously model predictors of conditional mean (location) and log residual SD (scale)",
      engine = "custom",
      study_name = "Location-Scale Regression Simulation",
      research_question = "How well does joint MLE recover location slopes and log-scale variance effects across sample sizes?"
    ),
    ordinal_logistic = list(
      id = "ordinal_logistic",
      domain = "regression",
      short_title = "Ordinal Logistic",
      group = "single",
      title = "Ordinal Logistic",
      badge = "Proportional Odds",
      tagline = "Cumulative logit slope recovery, coverage, and power under symmetric versus skewed thresholds",
      engine = "custom",
      study_name = "Ordinal Logistic Regression Simulation",
      research_question = "How do skewed category thresholds and sample size affect proportional-odds slope recovery?"
    ),
    custom_code = list(
      id = "custom_code",
      domain = "custom",
      short_title = "Custom R Code",
      group = "advanced",
      title = "Custom R Code",
      badge = "Advanced",
      tagline = "Plug in any R data generator, competing method list, or external CRAN package (e.g., lme4, ordinal, psych)",
      engine = "custom",
      study_name = "Custom R Monte Carlo Simulation",
      research_question = "How does estimator performance vary across manipulated simulation conditions?"
    )
  )
}

# ---- Visual SEM syntax helpers ----

build_visual_sem_syntax <- function(n_factors = 1L,
                                    indicators_per_factor = 4L,
                                    loading_values = 0.70,
                                    loadings_by_factor = NULL,
                                    residual_mode = "auto",
                                    custom_residual_var = 0.50,
                                    factor_corr = 0.40,
                                    structural_paths = "",
                                    std_lv = TRUE,
                                    corr_resid_df = NULL) {
  nf <- max(1L, min(6L, as.integer(n_factors)[1L]))
  if (is.na(nf)) nf <- 1L
  ni_vec <- if (is.numeric(indicators_per_factor)) {
    suppressWarnings(as.integer(indicators_per_factor))
  } else {
    suppressWarnings(as.integer(parse_numeric(indicators_per_factor)))
  }
  ni_vec <- ni_vec[is.finite(ni_vec)]
  if (!length(ni_vec)) ni_vec <- 4L
  ni_vec <- pmax(3L, pmin(10L, rep_len(ni_vec, nf)))

  factors <- if (nf == 1L) "f" else paste0("f", seq_len(nf))
  loads_in <- suppressWarnings(as.numeric(loading_values))
  loads_in <- loads_in[is.finite(loads_in)]
  if (!length(loads_in)) loads_in <- 0.70
  res_custom <- suppressWarnings(as.numeric(custom_residual_var)[1L])
  if (!is.finite(res_custom) || res_custom <= 0) res_custom <- 0.50
  fcorr <- suppressWarnings(as.numeric(factor_corr)[1L])
  if (!is.finite(fcorr) || abs(fcorr) >= 0.99) fcorr <- 0.40

  pop_lines <- character()
  fit_lines <- character()
  resid_lines <- character()
  all_inds <- character()
  factor_ind_map <- list()

  idx <- 0L
  for (fi in seq_len(nf)) {
    fac <- factors[[fi]]
    ni <- ni_vec[[fi]]
    inds <- paste0("y", seq.int(idx + 1L, idx + ni))
    idx <- idx + ni
    all_inds <- c(all_inds, inds)
    factor_ind_map[[fac]] <- inds
    fac_loads <- NULL
    if (is.list(loadings_by_factor) && length(loadings_by_factor) >= fi) {
      lv <- suppressWarnings(as.numeric(loadings_by_factor[[fi]]))
      lv <- lv[is.finite(lv)]
      if (length(lv)) fac_loads <- lv
    }
    loads <- rep_len(if (!is.null(fac_loads)) fac_loads else loads_in, ni)
    if (!isTRUE(std_lv)) {
      loads[[1L]] <- 1.0
    }
    pop_terms <- paste0(format(round(loads, 4), trim = TRUE), "*", inds)
    pop_lines <- c(pop_lines, paste(fac, "=~", paste(pop_terms, collapse = " + ")))
    fit_lines <- c(fit_lines, paste(fac, "=~", paste(inds, collapse = " + ")))

    for (j in seq_along(inds)) {
      rvar <- if (identical(residual_mode, "custom")) {
        res_custom
      } else {
        if (!isTRUE(std_lv) && j == 1L) {
          0.50
        } else {
          round(max(0.05, 1 - loads[[j]]^2), 4)
        }
      }
      resid_lines <- c(resid_lines, paste0(inds[[j]], " ~~ ", format(rvar, trim = TRUE), "*", inds[[j]]))
    }
  }

  lat_var <- if (isTRUE(std_lv)) "1" else "0.5"
  for (fac in factors) {
    pop_lines <- c(pop_lines, paste0(fac, " ~~ ", lat_var, "*", fac))
  }

  struct_lines <- trimws(unlist(strsplit(as.character(structural_paths), "\n", fixed = TRUE)))
  struct_lines <- struct_lines[nzchar(struct_lines)]
  if (length(struct_lines)) {
    for (line in struct_lines) {
      pop_lines <- c(pop_lines, line)
      clean_line <- gsub("(^|[+~])\\s*-?[0-9.]+\\s*\\*", "\\1 ", line)
      clean_line <- gsub("\\s+", " ", trimws(clean_line))
      fit_lines <- c(fit_lines, clean_line)
    }
  } else if (nf >= 2L) {
    cov_val <- if (isTRUE(std_lv)) fcorr else round(fcorr * 0.5, 4)
    for (i in seq_len(nf - 1L)) {
      for (j in seq.int(i + 1L, nf)) {
        pop_lines <- c(pop_lines, paste0(factors[[i]], " ~~ ", format(cov_val, trim = TRUE), "*", factors[[j]]))
      }
    }
  }

  pop_lines <- c(pop_lines, resid_lines)

  if (is.data.frame(corr_resid_df) && nrow(corr_resid_df)) {
    seen <- character()
    for (r in seq_len(nrow(corr_resid_df))) {
      va <- as.character(corr_resid_df$var_a[[r]])
      vb <- as.character(corr_resid_df$var_b[[r]])
      cval <- suppressWarnings(as.numeric(corr_resid_df$value[[r]]))
      omit_fit <- isTRUE(corr_resid_df$omit_in_fitted[[r]])
      if (va %in% all_inds && vb %in% all_inds && !identical(va, vb) && is.finite(cval)) {
        key <- paste(sort(c(va, vb)), collapse = "~~")
        if (!key %in% seen) {
          seen <- c(seen, key)
          pop_lines <- c(pop_lines, paste0(va, " ~~ ", format(cval, trim = TRUE), "*", vb))
          if (!omit_fit) {
            fit_lines <- c(fit_lines, paste(va, "~~", vb))
          }
        }
      }
    }
  }

  list(
    population_model = paste(pop_lines, collapse = "\n"),
    fitted_model = paste(fit_lines, collapse = "\n"),
    indicators = all_inds,
    factors = factors,
    factor_ind_map = factor_ind_map
  )
}

build_cov_matrix_dgm_syntax <- function(n_vars = 4L,
                                        pattern = c("equicorr", "two_block", "ar1", "custom"),
                                        r_val = 0.45,
                                        r_between = 0.15,
                                        sds = 1,
                                        means = 0,
                                        custom_mat = NULL) {
  pattern <- match.arg(pattern)
  p <- max(3L, min(10L, as.integer(n_vars)[1L]))
  if (is.na(p)) p <- 4L
  r1 <- suppressWarnings(as.numeric(r_val)[1L])
  if (!is.finite(r1) || abs(r1) >= 0.98) r1 <- 0.45
  rb <- suppressWarnings(as.numeric(r_between)[1L])
  if (!is.finite(rb) || abs(rb) >= 0.98) rb <- 0.15

  sd_vec <- suppressWarnings(as.numeric(if (is.character(sds)) parse_numeric(sds) else sds))
  sd_vec <- sd_vec[is.finite(sd_vec) & sd_vec > 0]
  if (!length(sd_vec)) sd_vec <- 1
  sd_vec <- rep_len(sd_vec, p)

  mu_vec <- suppressWarnings(as.numeric(if (is.character(means)) parse_numeric(means) else means))
  mu_vec <- mu_vec[is.finite(mu_vec)]
  if (!length(mu_vec)) mu_vec <- 0
  mu_vec <- rep_len(mu_vec, p)

  if (identical(pattern, "custom") && !is.null(custom_mat) && nzchar(trimws(paste(custom_mat, collapse = "\n")))) {
    txt <- trimws(paste(custom_mat, collapse = "\n"))
    rows_txt <- trimws(unlist(strsplit(txt, "[\n;]+")))
    rows_txt <- rows_txt[nzchar(rows_txt)]
    parsed_rows <- lapply(rows_txt, function(ln) {
      toks <- trimws(unlist(strsplit(ln, "[,\\s]+")))
      toks <- toks[nzchar(toks)]
      suppressWarnings(as.numeric(toks))
    })
    p_in <- length(parsed_rows)
    if (p_in < 3L || any(vapply(parsed_rows, function(v) length(v) != p_in || any(!is.finite(v)), logical(1L)))) {
      stop("Custom covariance/correlation matrix must be a square (3x3 or larger) numeric matrix.", call. = FALSE)
    }
    p <- p_in
    S <- do.call(rbind, parsed_rows)
    if (max(abs(S - t(S))) > 1e-4) {
      stop("Custom covariance/correlation matrix must be symmetric.", call. = FALSE)
    }
    S <- 0.5 * (S + t(S))
    sd_vec <- sqrt(pmax(diag(S), 1e-8))
    mu_vec <- rep_len(mu_vec, p)
  } else {
    R <- diag(1, p)
    if (identical(pattern, "equicorr")) {
      R[,] <- r1
      diag(R) <- 1
    } else if (identical(pattern, "two_block")) {
      cut_k <- floor(p / 2L)
      for (i in seq_len(p)) {
        for (j in seq_len(p)) {
          if (i == j) next
          same_blk <- (i <= cut_k && j <= cut_k) || (i > cut_k && j > cut_k)
          R[i, j] <- if (same_blk) r1 else rb
        }
      }
    } else {
      # AR(1) longitudinal correlation structure
      for (i in seq_len(p)) {
        for (j in seq_len(p)) {
          R[i, j] <- r1^abs(i - j)
        }
      }
    }
    S <- outer(sd_vec, sd_vec, "*") * R
  }

  eigs <- eigen(S, symmetric = TRUE, only.values = TRUE)$values
  if (min(eigs) <= 1e-6) {
    stop(
      "Population covariance matrix is not positive definite (min eigenvalue = ",
      format(round(min(eigs), 4), trim = TRUE),
      "). Reduce off-diagonal correlations or check custom entries.",
      call. = FALSE
    )
  }

  vars <- paste0("y", seq_len(p))
  rownames(S) <- colnames(S) <- vars
  names(mu_vec) <- vars

  pop_lines <- character()
  for (i in seq_len(p)) {
    pop_lines <- c(pop_lines, paste0(vars[[i]], " ~~ ", format(round(S[i, i], 5), trim = TRUE), "*", vars[[i]]))
  }
  for (i in seq_len(p - 1L)) {
    for (j in seq.int(i + 1L, p)) {
      pop_lines <- c(pop_lines, paste0(vars[[i]], " ~~ ", format(round(S[i, j], 5), trim = TRUE), "*", vars[[j]]))
    }
  }
  for (i in seq_len(p)) {
    pop_lines <- c(pop_lines, paste0(vars[[i]], " ~ ", format(round(mu_vec[[i]], 5), trim = TRUE), "*1"))
  }

  fit_lines <- if (identical(pattern, "two_block") && p >= 6L) {
    cut_k <- floor(p / 2L)
    c(
      paste0("f1 =~ ", paste(vars[seq_len(cut_k)], collapse = " + ")),
      paste0("f2 =~ ", paste(vars[seq.int(cut_k + 1L, p)], collapse = " + "))
    )
  } else {
    paste0("f =~ ", paste(vars, collapse = " + "))
  }

  list(
    population_model = paste(pop_lines, collapse = "\n"),
    fitted_model = paste(fit_lines, collapse = "\n"),
    indicators = vars,
    factors = if (identical(pattern, "two_block") && p >= 6L) c("f1", "f2") else "f",
    cov_matrix = S,
    means = mu_vec
  )
}

ensure_sem_corr_resid_pair <- function(pop_model, fit_model, var_a, var_b,
                                       default_val = 0.20, omit_in_fitted = TRUE) {
  if (is.null(var_a) || is.null(var_b) || !nzchar(var_a) || !nzchar(var_b) || identical(var_a, var_b)) {
    return(list(population_model = pop_model, fitted_model = fit_model))
  }
  esc <- function(s) gsub("([.|()\\^{}+$*?\\[\\]\\\\])", "\\\\\\1", s)
  a <- esc(var_a)
  b <- esc(var_b)
  pair_rx <- paste0(
    "(^|\\n)\\s*(", a, "\\s*~~\\s*([^\\n+]*\\*)?\\s*", b,
    "|", b, "\\s*~~\\s*([^\\n+]*\\*)?\\s*", a, ")\\s*($|\\n|#)"
  )
  if (!grepl(pair_rx, pop_model, perl = TRUE)) {
    pop_model <- paste0(trimws(pop_model), "\n", var_a, " ~~ ", format(default_val, trim = TRUE), "*", var_b)
  }
  fit_lines <- strsplit(fit_model, "\n", fixed = TRUE)[[1L]]
  line_rx <- paste0(
    "^\\s*(", a, "\\s*~~\\s*([^+#]*\\*)?\\s*", b,
    "|", b, "\\s*~~\\s*([^+#]*\\*)?\\s*", a, ")\\s*(#.*)?$"
  )
  has_fit <- any(grepl(line_rx, fit_lines, perl = TRUE))
  if (isTRUE(omit_in_fitted) && has_fit) {
    fit_lines <- fit_lines[!grepl(line_rx, fit_lines, perl = TRUE)]
    fit_model <- paste(fit_lines, collapse = "\n")
  } else if (!isTRUE(omit_in_fitted) && !has_fit) {
    fit_model <- paste0(trimws(fit_model), "\n", var_a, " ~~ ", var_b)
  }
  list(population_model = pop_model, fitted_model = fit_model)
}

combine_sem_parameter_conditions <- function(entries) {
  entries <- Filter(function(e) !is.null(e) && nrow(e) > 0L, entries)
  if (!length(entries)) return(NULL)
  lhs <- unlist(lapply(entries, `[[`, "lhs"), use.names = FALSE)
  op <- unlist(lapply(entries, `[[`, "op"), use.names = FALSE)
  rhs <- unlist(lapply(entries, `[[`, "rhs"), use.names = FALSE)
  vals <- unlist(lapply(entries, `[[`, "values"), recursive = FALSE)
  lbl <- unlist(lapply(entries, `[[`, "label"), use.names = FALSE)
  grp <- unlist(lapply(seq_along(entries), function(i) {
    e <- entries[[i]]
    if ("group" %in% names(e)) {
      # Make default auto-generated group names unique across merged entries
      g <- as.character(e$group)
      is_def <- grepl("^param_[0-9]+$", g)
      g[is_def] <- paste0("e", i, "_", g[is_def])
      g
    } else {
      paste0("e", i, "_param_", seq_len(nrow(e)))
    }
  }), use.names = FALSE)
  canon <- ifelse(
    op == "~~",
    paste(pmin(lhs, rhs), op, pmax(lhs, rhs)),
    paste(lhs, op, rhs)
  )
  keep <- !duplicated(canon, fromLast = TRUE)
  sem_parameter_conditions(
    lhs = lhs[keep],
    op = op[keep],
    rhs = rhs[keep],
    values = vals[keep],
    label = lbl[keep],
    group = grp[keep]
  )
}

compile_sem_param_rules <- function(rules, pop_mod, fit_mod, std_lv = TRUE) {
  if (!length(rules)) {
    return(list(
      population_model = pop_mod,
      fitted_model = fit_mod,
      parameter_conditions = NULL,
      skipped = character()
    ))
  }
  pars_now <- tryCatch(sem_model_parameters(pop_mod), error = function(e) NULL)
  if (is.null(pars_now) || !nrow(pars_now)) {
    return(list(
      population_model = pop_mod,
      fitted_model = fit_mod,
      parameter_conditions = NULL,
      skipped = character()
    ))
  }
  latents <- unique(pars_now$lhs[pars_now$op == "=~"])
  obs_res_all <- pars_now[pars_now$op == "~~" & pars_now$lhs == pars_now$rhs & !(pars_now$lhs %in% latents), , drop = FALSE]

  # Track indicators that have explicit residual variance rules so auto-resid does not override them
  explicit_err_vars <- character()
  for (r in rules) {
    if (identical(r$type, "all_errors")) {
      explicit_err_vars <- union(explicit_err_vars, obs_res_all$lhs)
    } else if (identical(r$type, "factor_errors") && !is.null(r$factor)) {
      fac_inds <- unique(pars_now$rhs[pars_now$op == "=~" & pars_now$lhs == r$factor])
      explicit_err_vars <- union(explicit_err_vars, fac_inds)
    } else if (identical(r$type, "sel_errors") && length(r$params)) {
      pts <- lapply(r$params, function(s) trimws(strsplit(s, "~~", fixed = TRUE)[[1L]]))
      pts <- Filter(function(p) length(p) == 2L, pts)
      if (length(pts)) explicit_err_vars <- union(explicit_err_vars, vapply(pts, `[[`, character(1L), 1L))
    }
  }

  entries <- list()
  skipped <- character()
  for (idx in seq_along(rules)) {
    r <- rules[[idx]]
    vals <- as.numeric(r$values)
    vals <- vals[is.finite(vals)]
    if (!length(vals)) next
    grp_in <- trimws(if (is.null(r$group)) "" else as.character(r$group)[1L])

    if (identical(r$type, "all_loadings")) {
      load_rows <- pars_now[pars_now$op == "=~", , drop = FALSE]
      if (!isTRUE(std_lv) && nrow(load_rows) > 1L) {
        free_l <- load_rows[is.na(load_rows$value) | abs(load_rows$value - 1) > 1e-8, , drop = FALSE]
        if (nrow(free_l)) load_rows <- free_l
      }
      if (!nrow(load_rows)) {
        skipped <- c(skipped, "All loadings (none found)")
        next
      }
      l_lhs <- load_rows$lhs
      l_op <- rep("=~", nrow(load_rows))
      l_rhs <- load_rows$rhs
      l_vals <- rep(list(vals), nrow(load_rows))
      if (isTRUE(r$auto_resid)) {
        target_res <- obs_res_all[obs_res_all$lhs %in% load_rows$rhs & !(obs_res_all$lhs %in% explicit_err_vars), , drop = FALSE]
        if (nrow(target_res)) {
          res_vals <- round(pmax(0.05, 1 - vals^2), 4)
          l_lhs <- c(l_lhs, target_res$lhs)
          l_op <- c(l_op, rep("~~", nrow(target_res)))
          l_rhs <- c(l_rhs, target_res$rhs)
          l_vals <- c(l_vals, rep(list(res_vals), nrow(target_res)))
        }
      }
      grp_lbl <- if (nzchar(grp_in)) grp_in else "All loadings"
      entries[[length(entries) + 1L]] <- sem_parameter_conditions(
        lhs = l_lhs, op = l_op, rhs = l_rhs, values = l_vals,
        group = rep(grp_lbl, length(l_lhs))
      )
    } else if (identical(r$type, "factor_loadings")) {
      fac <- as.character(r$factor)[1L]
      if (!(fac %in% latents)) {
        if (identical(fac, "f") && "f1" %in% latents) {
          fac <- "f1"
        } else if (identical(fac, "f1") && "f" %in% latents && length(latents) == 1L) {
          fac <- "f"
        } else {
          skipped <- c(skipped, paste(fac, "loadings"))
          next
        }
      }
      load_rows <- pars_now[pars_now$op == "=~" & pars_now$lhs == fac, , drop = FALSE]
      if (!isTRUE(std_lv) && nrow(load_rows) > 1L) {
        free_l <- load_rows[is.na(load_rows$value) | abs(load_rows$value - 1) > 1e-8, , drop = FALSE]
        if (nrow(free_l)) load_rows <- free_l
      }
      if (!nrow(load_rows)) {
        skipped <- c(skipped, paste(fac, "loadings"))
        next
      }
      l_lhs <- load_rows$lhs
      l_op <- rep("=~", nrow(load_rows))
      l_rhs <- load_rows$rhs
      l_vals <- rep(list(vals), nrow(load_rows))
      if (isTRUE(r$auto_resid)) {
        target_res <- obs_res_all[obs_res_all$lhs %in% load_rows$rhs & !(obs_res_all$lhs %in% explicit_err_vars), , drop = FALSE]
        if (nrow(target_res)) {
          res_vals <- round(pmax(0.05, 1 - vals^2), 4)
          l_lhs <- c(l_lhs, target_res$lhs)
          l_op <- c(l_op, rep("~~", nrow(target_res)))
          l_rhs <- c(l_rhs, target_res$rhs)
          l_vals <- c(l_vals, rep(list(res_vals), nrow(target_res)))
        }
      }
      grp_lbl <- if (nzchar(grp_in)) grp_in else paste(fac, "loadings")
      entries[[length(entries) + 1L]] <- sem_parameter_conditions(
        lhs = l_lhs, op = l_op, rhs = l_rhs, values = l_vals,
        group = rep(grp_lbl, length(l_lhs))
      )
    } else if (identical(r$type, "sel_loadings")) {
      pts <- lapply(as.character(r$params), function(s) trimws(strsplit(s, "=~", fixed = TRUE)[[1L]]))
      pts <- Filter(function(p) {
        length(p) == 2L && any(pars_now$op == "=~" & pars_now$lhs == p[[1L]] & pars_now$rhs == p[[2L]])
      }, pts)
      if (!length(pts)) {
        skipped <- c(skipped, paste(r$params, collapse = ", "))
        next
      }
      coupled <- (length(pts) > 1L && !identical(r$coupling, "crossed")) || nzchar(grp_in)
      grp_lbl <- if (nzchar(grp_in)) {
        grp_in
      } else if (length(pts) > 1L) {
        paste0("Loadings (", paste(vapply(pts, `[[`, character(1L), 2L), collapse = ","), ")")
      } else {
        paste(pts[[1L]][1L], "=~", pts[[1L]][2L])
      }
      vals_per_p <- lapply(pts, function(p) {
        key <- paste(p[[1L]], "=~", p[[2L]])
        if (is.list(r$values_list) && key %in% names(r$values_list)) {
          vv <- as.numeric(r$values_list[[key]])
          vv <- vv[is.finite(vv)]
          if (length(vv)) return(vv)
        }
        vals
      })
      entries[[length(entries) + 1L]] <- sem_parameter_conditions(
        lhs = vapply(pts, `[[`, character(1L), 1L),
        op = rep("=~", length(pts)),
        rhs = vapply(pts, `[[`, character(1L), 2L),
        values = vals_per_p,
        group = if (coupled) rep(grp_lbl, length(pts)) else NULL
      )
    } else if (identical(r$type, "all_errors")) {
      if (!nrow(obs_res_all)) {
        skipped <- c(skipped, "All measurement errors")
        next
      }
      grp_lbl <- if (nzchar(grp_in)) grp_in else "All measurement errors"
      entries[[length(entries) + 1L]] <- sem_parameter_conditions(
        lhs = obs_res_all$lhs,
        op = rep("~~", nrow(obs_res_all)),
        rhs = obs_res_all$rhs,
        values = rep(list(vals), nrow(obs_res_all)),
        group = rep(grp_lbl, nrow(obs_res_all))
      )
    } else if (identical(r$type, "factor_errors")) {
      fac <- as.character(r$factor)[1L]
      if (!(fac %in% latents)) {
        if (identical(fac, "f") && "f1" %in% latents) {
          fac <- "f1"
        } else if (identical(fac, "f1") && "f" %in% latents && length(latents) == 1L) {
          fac <- "f"
        } else {
          skipped <- c(skipped, paste(fac, "errors"))
          next
        }
      }
      fac_inds <- unique(pars_now$rhs[pars_now$op == "=~" & pars_now$lhs == fac])
      target_res <- obs_res_all[obs_res_all$lhs %in% fac_inds, , drop = FALSE]
      if (!nrow(target_res)) {
        skipped <- c(skipped, paste(fac, "errors"))
        next
      }
      grp_lbl <- if (nzchar(grp_in)) grp_in else paste(fac, "errors")
      entries[[length(entries) + 1L]] <- sem_parameter_conditions(
        lhs = target_res$lhs,
        op = rep("~~", nrow(target_res)),
        rhs = target_res$rhs,
        values = rep(list(vals), nrow(target_res)),
        group = rep(grp_lbl, nrow(target_res))
      )
    } else if (identical(r$type, "sel_errors")) {
      pts <- lapply(as.character(r$params), function(s) trimws(strsplit(s, "~~", fixed = TRUE)[[1L]]))
      pts <- Filter(function(p) {
        length(p) == 2L && p[[1L]] == p[[2L]] && (p[[1L]] %in% obs_res_all$lhs)
      }, pts)
      if (!length(pts)) {
        skipped <- c(skipped, paste(r$params, collapse = ", "))
        next
      }
      coupled <- (length(pts) > 1L && !identical(r$coupling, "crossed")) || nzchar(grp_in)
      grp_lbl <- if (nzchar(grp_in)) {
        grp_in
      } else if (length(pts) > 1L) {
        paste0("Errors (", paste(vapply(pts, `[[`, character(1L), 1L), collapse = ","), ")")
      } else {
        paste(pts[[1L]][1L], "~~", pts[[1L]][2L])
      }
      vals_per_p <- lapply(pts, function(p) {
        key <- paste(p[[1L]], "~~", p[[2L]])
        if (is.list(r$values_list) && key %in% names(r$values_list)) {
          vv <- as.numeric(r$values_list[[key]])
          vv <- vv[is.finite(vv)]
          if (length(vv)) return(vv)
        }
        vals
      })
      entries[[length(entries) + 1L]] <- sem_parameter_conditions(
        lhs = vapply(pts, `[[`, character(1L), 1L),
        op = rep("~~", length(pts)),
        rhs = vapply(pts, `[[`, character(1L), 2L),
        values = vals_per_p,
        group = if (coupled) rep(grp_lbl, length(pts)) else NULL
      )
    } else if (identical(r$type, "corr_resid")) {
      va <- as.character(r$cr_a)[1L]
      vb <- as.character(r$cr_b)[1L]
      if (!va %in% obs_res_all$lhs || !vb %in% obs_res_all$lhs || identical(va, vb)) {
        skipped <- c(skipped, paste(va, "~~", vb))
        next
      }
      nz_v <- vals[abs(vals) > 0]
      def_v <- if (length(nz_v)) nz_v[[1L]] else vals[[1L]]
      patched <- ensure_sem_corr_resid_pair(
        pop_mod, fit_mod, va, vb,
        default_val = def_v, omit_in_fitted = isTRUE(r$cr_omit)
      )
      pop_mod <- patched$population_model
      fit_mod <- patched$fitted_model
      grp_lbl <- if (nzchar(grp_in)) grp_in else paste(va, "~~", vb)
      entries[[length(entries) + 1L]] <- sem_parameter_conditions(
        lhs = va, op = "~~", rhs = vb, values = list(vals), group = grp_lbl
      )
    } else if (identical(r$type, "other_param")) {
      pts <- strsplit(as.character(r$other_key)[1L], "|", fixed = TRUE)[[1L]]
      if (length(pts) != 3L) next
      hit <- any(
        (pars_now$lhs == pts[[1L]] & pars_now$op == pts[[2L]] & pars_now$rhs == pts[[3L]]) |
          (pts[[2L]] == "~~" & pars_now$lhs == pts[[3L]] & pars_now$op == "~~" & pars_now$rhs == pts[[1L]])
      )
      if (!hit) {
        skipped <- c(skipped, paste(pts, collapse = " "))
        next
      }
      grp_lbl <- if (nzchar(grp_in)) grp_in else paste(pts[[1L]], pts[[2L]], pts[[3L]])
      entries[[length(entries) + 1L]] <- sem_parameter_conditions(
        lhs = pts[[1L]], op = pts[[2L]], rhs = pts[[3L]], values = list(vals), group = grp_lbl
      )
    }
  }

  list(
    population_model = pop_mod,
    fitted_model = fit_mod,
    parameter_conditions = combine_sem_parameter_conditions(entries),
    skipped = skipped
  )
}

format_sem_param_rules_table <- function(rules) {
  if (!length(rules)) {
    return(data.frame(
      `#` = "-",
      `Manipulated factor` = "None (all model parameters stay fixed at Step 1 baseline values)",
      `Values tested` = "-",
      `Levels` = "× 1",
      check.names = FALSE,
      stringsAsFactors = FALSE
    ))
  }
  rows <- lapply(seq_along(rules), function(i) {
    r <- rules[[i]]
    has_vl <- is.list(r$values_list) && length(r$values_list) > 0L
    k_vals <- if (has_vl) length(as.numeric(r$values_list[[1L]])) else length(unique(as.numeric(r$values)))
    n_p <- if (r$type %in% c("sel_loadings", "sel_errors")) max(1L, length(r$params)) else 1L
    is_crossed <- r$type %in% c("sel_loadings", "sel_errors") && n_p > 1L && identical(r$coupling, "crossed")
    mode_tag <- if (r$type %in% c("sel_loadings", "sel_errors") && n_p > 1L) {
      if (is_crossed) " (varied separately)" else " (move together)"
    } else ""
    target <- switch(
      r$type,
      all_loadings = paste0("All factor loadings", if (isTRUE(r$auto_resid)) " (+ auto-adjusted residuals)" else ""),
      factor_loadings = paste0("All loadings on ", r$factor, if (isTRUE(r$auto_resid)) " (+ auto-adjusted residuals)" else ""),
      sel_loadings = paste0("Selected loadings: ", paste(r$params, collapse = ", "), mode_tag),
      all_errors = "All measurement errors (all indicators)",
      factor_errors = paste0("Measurement errors on ", r$factor),
      sel_errors = paste0("Selected errors: ", paste(r$params, collapse = ", "), mode_tag),
      corr_resid = paste0("Correlated residual ", r$cr_a, " ~~ ", r$cr_b, if (isTRUE(r$cr_omit)) " (omitted in baseline fit)" else " (estimated)"),
      other_param = paste0("Model parameter: ", gsub("|", " ", r$other_key, fixed = TRUE)),
      r$type
    )
    grp_in <- if (!is.null(r$group) && nzchar(trimws(r$group))) trimws(r$group) else ""
    if (nzchar(grp_in)) {
      target <- paste0(target, " [linked: ", grp_in, "]")
    }
    vals_disp <- if (has_vl) {
      paste(vapply(names(r$values_list), function(nm) {
        paste0(nm, ": [", paste(r$values_list[[nm]], collapse = ", "), "]")
      }, character(1L)), collapse = " ; ")
    } else {
      paste(r$values, collapse = ", ")
    }
    mult_txt <- if (is_crossed) {
      lens <- if (has_vl) vapply(r$values_list, function(v) length(unique(as.numeric(v))), integer(1L)) else rep(k_vals, n_p)
      paste0("\u00d7 ", paste(lens, collapse = " \u00d7 "), " (= ", prod(lens), ")")
    } else {
      paste0("\u00d7 ", k_vals)
    }
    data.frame(
      `#` = paste0("#", i),
      `Manipulated factor` = target,
      `Values tested` = vals_disp,
      `Levels` = mult_txt,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

default_factor_assignment <- function(pop_mod, target_n_factors = NULL) {
  pars <- tryCatch(sem_model_parameters(pop_mod), error = function(e) NULL)
  if (is.null(pars) || !nrow(pars)) {
    inds <- paste0("y", 1:4)
    return(list(f1 = inds))
  }
  load_rows <- pars[pars$op == "=~", , drop = FALSE]
  latents <- unique(load_rows$lhs)
  obs <- unique(load_rows$rhs)
  if (!length(obs)) obs <- paste0("y", 1:4)
  nf <- if (is.null(target_n_factors) || is.na(target_n_factors)) length(latents) else as.integer(target_n_factors)[1L]
  nf <- max(1L, min(6L, nf))

  if (nf == length(latents) && length(latents) >= 1L) {
    out <- lapply(latents, function(fac) unique(load_rows$rhs[load_rows$lhs == fac]))
    names(out) <- latents
    return(out)
  }
  fac_names <- if (nf == 1L) "f" else paste0("f", seq_len(nf))
  if (nf == 1L) {
    out <- list(obs)
    names(out) <- fac_names
    return(out)
  }
  # Partition observed indicators across nf factors cleanly
  bins <- ceiling(seq_along(obs) * nf / length(obs))
  out <- lapply(seq_len(nf), function(k) obs[bins == k])
  names(out) <- fac_names
  out
}

build_custom_fitted_sem_model <- function(factor_ind_list,
                                          factor_rel = "correlated",
                                          struct_paths = character(),
                                          corr_resid_pairs = character(),
                                          constraint_mode = "congeneric",
                                          structure_type = c("standard", "bifactor", "second_order"),
                                          param_overrides = NULL) {
  structure_type <- match.arg(structure_type)
  factor_ind_list <- Filter(function(x) length(x) > 0L, factor_ind_list)
  if (!length(factor_ind_list)) return("")
  facs <- names(factor_ind_list)
  if (is.null(facs) || any(!nzchar(facs))) {
    facs <- if (length(factor_ind_list) == 1L) "f" else paste0("f", seq_along(factor_ind_list))
    names(factor_ind_list) <- facs
  }
  all_inds <- unique(unlist(factor_ind_list, use.names = FALSE))

  lines <- character()
  if (identical(structure_type, "bifactor") && length(all_inds) >= 3L) {
    lines <- c(lines, paste0("G =~ ", paste(all_inds, collapse = " + ")))
  }

  for (fi in seq_along(facs)) {
    fac <- facs[[fi]]
    inds <- unique(as.character(factor_ind_list[[fi]]))
    if (!length(inds)) next
    if (constraint_mode %in% c("tau_equivalent", "parallel")) {
      lbl <- paste0("lam_", fac)
      rhs <- paste(paste0(lbl, "*", inds), collapse = " + ")
    } else {
      rhs <- paste(inds, collapse = " + ")
    }
    lines <- c(lines, paste0(fac, " =~ ", rhs))
  }

  if (identical(structure_type, "bifactor")) {
    for (fac in facs) {
      lines <- c(lines, paste0("G ~~ 0*", fac))
    }
    if (length(facs) >= 2L) {
      for (i in seq_len(length(facs) - 1L)) {
        for (j in seq.int(i + 1L, length(facs))) {
          lines <- c(lines, paste0(facs[[i]], " ~~ 0*", facs[[j]]))
        }
      }
    }
  } else if (identical(structure_type, "second_order") && length(facs) >= 2L) {
    if (length(facs) == 2L) {
      lines <- c(lines, paste0("G =~ g_eq*", facs[[1L]], " + g_eq*", facs[[2L]]))
    } else {
      lines <- c(lines, paste0("G =~ ", paste(facs, collapse = " + ")))
    }
  }

  if (identical(constraint_mode, "parallel")) {
    seen_ind <- character()
    for (fi in seq_along(facs)) {
      fac <- facs[[fi]]
      inds <- setdiff(unique(as.character(factor_ind_list[[fi]])), seen_ind)
      seen_ind <- c(seen_ind, inds)
      if (length(inds)) {
        elbl <- paste0("err_", fac)
        lines <- c(lines, paste0(inds, " ~~ ", elbl, "*", inds))
      }
    }
  }

  if (identical(structure_type, "standard") && length(facs) >= 2L) {
    if (identical(factor_rel, "orthogonal")) {
      for (i in seq_len(length(facs) - 1L)) {
        for (j in seq.int(i + 1L, length(facs))) {
          lines <- c(lines, paste0(facs[[i]], " ~~ 0*", facs[[j]]))
        }
      }
    } else if (identical(factor_rel, "structural") && length(struct_paths)) {
      sp <- trimws(as.character(struct_paths))
      sp <- sp[nzchar(sp)]
      lines <- c(lines, sp)
    }
  }

  cr <- unique(trimws(as.character(corr_resid_pairs)))
  cr <- cr[nzchar(cr)]
  if (length(cr)) {
    lines <- c(lines, cr)
  }

  # Apply point-and-click parameter constraint overrides (fix 0, fix 1, fix value, equal label)
  if (is.data.frame(param_overrides) && nrow(param_overrides)) {
    for (r in seq_len(nrow(param_overrides))) {
      pexpr <- trimws(as.character(param_overrides$param_expr[[r]]))
      act <- trimws(as.character(param_overrides$action[[r]]))
      val_raw <- trimws(as.character(param_overrides$value[[r]]))
      mod_tok <- switch(
        act,
        fix0 = "0",
        fix1 = "1",
        fix_val = {
          nv <- suppressWarnings(as.numeric(val_raw))
          if (is.finite(nv)) format(nv, trim = TRUE) else ""
        },
        equal = {
          clean_lbl <- gsub("[^A-Za-z0-9_]", "", val_raw)
          if (nzchar(clean_lbl) && grepl("^[A-Za-z]", clean_lbl)) clean_lbl else "eq1"
        },
        ""
      )
      if (!nzchar(pexpr) || !nzchar(mod_tok)) next

      if (grepl("=~", pexpr, fixed = TRUE)) {
        pts <- trimws(strsplit(pexpr, "=~", fixed = TRUE)[[1L]])
        if (length(pts) == 2L) {
          lhs <- pts[[1L]]; rhs <- pts[[2L]]
          for (li in seq_along(lines)) {
            if (grepl(paste0("^\\s*", lhs, "\\s*=~"), lines[[li]])) {
              mp <- trimws(strsplit(lines[[li]], "=~", fixed = TRUE)[[1L]])
              terms <- trimws(strsplit(mp[[2L]], "+", fixed = TRUE)[[1L]])
              raw_t <- sub("^.*\\*", "", terms)
              hit <- which(raw_t == rhs)
              if (length(hit)) {
                terms[hit] <- paste0(mod_tok, "*", rhs)
                lines[[li]] <- paste0(lhs, " =~ ", paste(terms, collapse = " + "))
              }
            }
          }
        }
      } else if (grepl("~~", pexpr, fixed = TRUE)) {
        pts <- trimws(strsplit(pexpr, "~~", fixed = TRUE)[[1L]])
        if (length(pts) == 2L) {
          lhs <- pts[[1L]]; rhs <- pts[[2L]]
          new_ln <- paste0(lhs, " ~~ ", mod_tok, "*", rhs)
          rx <- paste0("^\\s*(", lhs, "\\s*~~\\s*([^+#]*\\*)?", rhs, "|", rhs, "\\s*~~\\s*([^+#]*\\*)?", lhs, ")\\s*$")
          idx <- which(grepl(rx, lines, perl = TRUE))
          if (length(idx)) {
            lines[[idx[[1L]]]] <- new_ln
          } else {
            lines <- c(lines, new_ln)
          }
        }
      } else if (grepl("~", pexpr, fixed = TRUE)) {
        pts <- trimws(strsplit(pexpr, "~", fixed = TRUE)[[1L]])
        if (length(pts) == 2L) {
          lhs <- pts[[1L]]; rhs <- pts[[2L]]
          new_ln <- paste0(lhs, " ~ ", mod_tok, "*", rhs)
          rx <- paste0("^\\s*", lhs, "\\s*~\\s*([^+#]*\\*)?", rhs, "\\s*$")
          idx <- which(grepl(rx, lines, perl = TRUE))
          if (length(idx)) {
            lines[[idx[[1L]]]] <- new_ln
          } else {
            lines <- c(lines, new_ln)
          }
        }
      }
    }
  }

  paste(lines, collapse = "\n")
}

list_draft_sem_params <- function(syntax) {
  txt <- trimws(as.character(syntax)[1L])
  if (!nzchar(txt)) return(character())
  pars <- tryCatch(sem_model_parameters(txt), error = function(e) NULL)
  if (is.null(pars) || !nrow(pars)) return(character())
  latents <- unique(pars$lhs[pars$op == "=~"])
  obs <- unique(pars$rhs[pars$op == "=~"])
  out <- unique(pars$label)
  # Also offer indicator residual variances and factor covariances for easy overriding
  if (length(obs)) out <- unique(c(out, paste(obs, "~~", obs)))
  if (length(latents) >= 2L) {
    for (i in seq_len(length(latents) - 1L)) {
      for (j in seq.int(i + 1L, length(latents))) {
        out <- unique(c(out, paste(latents[[i]], "~~", latents[[j]])))
      }
    }
  }
  out
}

describe_fitted_sem_model <- function(syntax) {
  txt <- trimws(as.character(syntax)[1L])
  if (!nzchar(txt)) return("(empty specification)")
  lines <- trimws(strsplit(txt, "\n", fixed = TRUE)[[1L]])
  lines <- lines[nzchar(lines) & !grepl("^#", lines)]

  meas <- lines[grepl("=~", lines, fixed = TRUE)]
  regs <- lines[grepl("(?<![=~])~(?![=~1])", lines, perl = TRUE)]
  covs <- lines[grepl("~~", lines, fixed = TRUE)]

  fac_names <- character()
  ind_counts <- integer()
  all_inds <- character()
  has_eq_load <- FALSE
  has_fixed_load <- FALSE
  for (ln in meas) {
    pts <- trimws(strsplit(ln, "=~", fixed = TRUE)[[1L]])
    if (length(pts) == 2L) {
      fac_names <- c(fac_names, pts[[1L]])
      terms <- trimws(strsplit(pts[[2L]], "+", fixed = TRUE)[[1L]])
      ind_counts <- c(ind_counts, length(terms))
      raw_inds <- sub("^.*\\*", "", terms)
      all_inds <- c(all_inds, raw_inds)
      if (any(grepl("^[A-Za-z][A-Za-z0-9_]*\\*", terms))) has_eq_load <- TRUE
      if (any(grepl("^-?[0-9.]+\\*", terms))) has_fixed_load <- TRUE
    }
  }
  n_cross <- sum(duplicated(all_inds))

  n_orth <- sum(grepl("~~\\s*0\\*", covs))
  n_eq_err <- sum(grepl("~~\\s*[A-Za-z][A-Za-z0-9_]*\\*", covs))
  obs_set <- unique(setdiff(all_inds, fac_names))
  cr_pairs <- character()
  for (ln in covs) {
    pts <- trimws(strsplit(ln, "~~", fixed = TRUE)[[1L]])
    if (length(pts) == 2L) {
      lhs <- pts[[1L]]
      rhs <- sub("^.*\\*", "", pts[[2L]])
      if (lhs != rhs && lhs %in% obs_set && rhs %in% obs_set) {
        cr_pairs <- c(cr_pairs, paste(lhs, "~~", rhs))
      }
    }
  }

  is_second_order <- "G" %in% fac_names && any(all_inds %in% setdiff(fac_names, "G"))
  is_bifactor <- "G" %in% fac_names && !is_second_order && length(fac_names) >= 2L

  parts <- character()
  if (length(fac_names)) {
    if (is_bifactor) {
      parts <- c(parts, paste0("Bifactor (G + ", paste(setdiff(fac_names, "G"), collapse = ", "), ")"))
    } else if (is_second_order) {
      parts <- c(parts, paste0("Second-order (G =~ ", paste(setdiff(fac_names, "G"), collapse = ", "), ")"))
    } else if (has_fixed_load && all(fac_names %in% c("i", "s", "q", "s1", "s2"))) {
      parts <- c(parts, paste0("Growth (", paste(fac_names, collapse = ", "), "; ", length(unique(all_inds)), " waves)"))
    } else {
      fac_desc <- paste0(fac_names, ":", ind_counts, collapse = ", ")
      parts <- c(parts, paste0(length(fac_names), " factor", if (length(fac_names) == 1L) "" else "s", " (", fac_desc, ")"))
    }
  }
  if (n_cross > 0L && !has_fixed_load && !is_bifactor) parts <- c(parts, paste0(n_cross, " cross-loading", if (n_cross == 1L) "" else "s"))
  if (has_eq_load && n_eq_err > 0L) {
    parts <- c(parts, "Parallel")
  } else if (has_eq_load && !is_second_order) {
    parts <- c(parts, "Equality-constrained loadings")
  }
  if (has_fixed_load && !all(fac_names %in% c("i", "s", "q", "s1", "s2"))) {
    parts <- c(parts, "Custom fixed parameter(s)")
  }
  if (n_orth > 0L && !is_bifactor) parts <- c(parts, "Orthogonal factors")
  if (length(regs)) parts <- c(parts, paste0(length(regs), " structural path", if (length(regs) == 1L) "" else "s"))
  if (length(cr_pairs)) {
    parts <- c(parts, paste0(length(cr_pairs), " corr. resid (", paste(utils::head(cr_pairs, 2L), collapse = ", "), if (length(cr_pairs) > 2L) ", ..." else "", ")"))
  } else if (length(fac_names) && !has_fixed_load) {
    parts <- c(parts, "No corr. residuals")
  }
  if (!length(parts)) return(substr(txt, 1L, 65L))
  paste(parts, collapse = " \u00b7 ")
}

build_sem_model_template <- function(template_id, base_fit, pop_mod) {
  pars <- tryCatch(sem_model_parameters(pop_mod), error = function(e) NULL)
  latents <- if (!is.null(pars)) unique(pars$lhs[pars$op == "=~"]) else character()
  obs <- if (!is.null(pars)) unique(pars$rhs[pars$op == "=~"]) else character()

  if (identical(template_id, "baseline")) {
    return(base_fit)
  }
  if (identical(template_id, "omit_corr_resid")) {
    lines <- strsplit(base_fit, "\n", fixed = TRUE)[[1L]]
    keep <- vapply(lines, function(ln) {
      clean <- trimws(sub("#.*$", "", ln))
      if (!grepl("~~", clean, fixed = TRUE)) return(TRUE)
      pts <- trimws(strsplit(clean, "~~", fixed = TRUE)[[1L]])
      if (length(pts) != 2L) return(TRUE)
      lhs <- pts[[1L]]
      rhs <- sub("^.*\\*", "", pts[[2L]])
      !(lhs != rhs && lhs %in% obs && rhs %in% obs)
    }, logical(1L))
    return(paste(lines[keep], collapse = "\n"))
  }
  if (identical(template_id, "with_corr_resid")) {
    cr <- if (!is.null(pars)) {
      pars[pars$op == "~~" & pars$lhs != pars$rhs & pars$lhs %in% obs & pars$rhs %in% obs, , drop = FALSE]
    } else NULL
    if (!is.null(cr) && nrow(cr)) {
      out <- base_fit
      for (i in seq_len(nrow(cr))) {
        patched <- ensure_sem_corr_resid_pair(pop_mod, out, cr$lhs[[i]], cr$rhs[[i]], omit_in_fitted = FALSE)
        out <- patched$fitted_model
      }
      return(out)
    }
    return(base_fit)
  }
  if (identical(template_id, "one_factor")) {
    if (length(obs)) {
      return(paste0("f_all =~ ", paste(obs, collapse = " + ")))
    }
    return(base_fit)
  }
  if (identical(template_id, "orthogonal")) {
    if (length(latents) >= 2L) {
      orth <- character()
      for (i in seq_len(length(latents) - 1L)) {
        for (j in seq.int(i + 1L, length(latents))) {
          orth <- c(orth, paste0(latents[[i]], " ~~ 0*", latents[[j]]))
        }
      }
      return(paste(c(trimws(base_fit), orth), collapse = "\n"))
    }
    return(base_fit)
  }
  if (identical(template_id, "omit_structural")) {
    out <- tryCatch(apply_sem_misspecification(base_fit, "omit_structural_path", pop_mod), error = function(e) base_fit)
    return(out)
  }
  # Longitudinal functional-form templates (work on any 4+ wave indicators)
  waves <- if (length(obs) >= 4L) obs else paste0("y", 1:5)
  T_w <- length(waves)
  t_idx <- seq.int(0L, T_w - 1L)
  i_line <- paste0("i =~ ", paste(paste0("1*", waves), collapse = " + "))
  if (identical(template_id, "growth_linear")) {
    s_line <- paste0("s =~ ", paste(paste0(t_idx, "*", waves), collapse = " + "))
    return(paste(i_line, s_line, sep = "\n"))
  }
  if (identical(template_id, "growth_quadratic")) {
    s_line <- paste0("s =~ ", paste(paste0(t_idx, "*", waves), collapse = " + "))
    q_line <- paste0("q =~ ", paste(paste0(t_idx^2, "*", waves), collapse = " + "))
    return(paste(i_line, s_line, q_line, sep = "\n"))
  }
  if (identical(template_id, "growth_spline")) {
    knot <- floor((T_w - 1L) / 2L)
    w1 <- pmin(t_idx, knot)
    w2 <- pmax(0L, t_idx - knot)
    s1_line <- paste0("s1 =~ ", paste(paste0(w1, "*", waves), collapse = " + "))
    s2_line <- paste0("s2 =~ ", paste(paste0(w2, "*", waves), collapse = " + "))
    return(paste(i_line, s1_line, s2_line, sep = "\n"))
  }
  if (identical(template_id, "growth_basis")) {
    mid <- if (T_w > 2L) waves[2:(T_w - 1L)] else character()
    terms <- c(paste0("0*", waves[[1L]]), mid, paste0("1*", waves[[T_w]]))
    s_line <- paste0("s =~ ", paste(terms, collapse = " + "))
    return(paste(i_line, s_line, sep = "\n"))
  }
  base_fit
}

design_factor_audit_table <- function(spec) {
  grid <- simulation_condition_grid(spec)
  cols <- setdiff(names(grid), c("condition_id", "parameter_conditions"))
  pretty <- c(
    fitted_model = "Competing fitted models",
    method = "Competing analysis methods",
    irt_model = "IRT model family",
    guessing_c = "3PL/4PL guessing (c)",
    dgm = "True functional form (DGM)",
    beta1 = "Focal slope / rate (beta_1)",
    noise_sd = "Noise SD / CV",
    n = "Sample size (N)",
    loading = "Factor loading level",
    categories = "Response categories",
    condition_code = "Harris & McCoach (2025) condition",
    effect_size = "Effect size (SD)",
    resid_var = "Minority residual variance",
    predictor_correlation = "Predictor correlation (r)",
    error_sd = "Residual error SD",
    estimator = "Estimator",
    missing_rate = "Missing data rate",
    missing_mechanism = "Missingness mechanism",
    skewness = "Skewness",
    kurtosis = "Excess kurtosis",
    loading_pattern = "Loading pattern",
    correlated_error = "Correlated error",
    n_clusters = "Clusters (Level-2 J)",
    cluster_size = "Cluster size (Level-1 n_j)",
    tau11 = "Random slope variance (tau_11)",
    gamma_1 = "Scale slope (gamma_1)",
    thresholds = "Category thresholds"
  )
  drop_coupled <- character()
  if (identical(spec$type, "sem") && !is.null(spec$parameter_conditions) && nrow(spec$parameter_conditions)) {
    pc <- spec$parameter_conditions
    for (g in unique(pc$group)) {
      rows <- which(pc$group == g)
      lead_col <- paste0("param_", rows[[1L]])
      pretty[[lead_col]] <- if (length(rows) > 1L) paste0(g, " (", length(rows), " params coupled)") else pc$label[[rows[[1L]]]]
      if (length(rows) > 1L) drop_coupled <- c(drop_coupled, paste0("param_", rows[-1L]))
    }
  }
  cols <- setdiff(cols, drop_coupled)
  rows <- lapply(cols, function(cl) {
    u <- unique(grid[[cl]])
    lbl <- if (cl %in% names(pretty)) pretty[[cl]] else cl
    data.frame(
      Factor = lbl,
      Role = if (length(u) > 1L) "Manipulated" else "Held fixed",
      Levels = as.integer(length(u)),
      Values = paste(as.character(u), collapse = ", "),
      stringsAsFactors = FALSE
    )
  })
  tbl <- do.call(rbind, rows)
  # Order manipulated factors first, then held-fixed
  tbl <- tbl[order(tbl$Role != "Manipulated"), , drop = FALSE]
  varying_counts <- tbl$Levels[tbl$Role == "Manipulated"]
  mult_str <- if (length(varying_counts)) paste(varying_counts, collapse = " \u00d7 ") else "1"
  total_fits <- as.numeric(nrow(grid)) * as.numeric(spec$reps)
  footer <- data.frame(
    Factor = "TOTAL DESIGN",
    Role = mult_str,
    Levels = as.integer(nrow(grid)),
    Values = paste0(nrow(grid), " conditions \u00d7 ", spec$reps, " reps = ", format(total_fits, big.mark = ",", trim = TRUE), " model fits"),
    stringsAsFactors = FALSE
  )
  out <- rbind(tbl, footer)
  rownames(out) <- NULL
  out
}

build_functional_forms_spec <- function(n_vals,
                                        dgm_vals = "logit",
                                        beta0 = 0.0,
                                        beta1_vals = 1.3,
                                        beta2 = 0.45,
                                        noise_sd = 0.50,
                                        selected_methods = c("Linear_OLS", "Logistic_Logit", "Probit_Link", "Cloglog_Link"),
                                        reps = 40L,
                                        alpha = 0.05,
                                        seed = 20260608L,
                                        metrics = c("mean_estimate", "bias", "rmse", "empirical_se", "coverage", "convergence_rate", "mean_runtime_sec"),
                                        meta = list()) {
  all_dgms <- c("logit", "probit", "exponential", "nonlinear_exp", "quadratic", "linear")
  dgms <- intersect(as.character(dgm_vals), all_dgms)
  if (!length(dgms)) dgms <- "logit"
  b0 <- suppressWarnings(as.numeric(beta0)[1L]); if (!is.finite(b0)) b0 <- 0
  b1_v <- as.numeric(beta1_vals); b1_v <- b1_v[is.finite(b1_v)]
  if (!length(b1_v)) b1_v <- 1.2
  b2 <- suppressWarnings(as.numeric(beta2)[1L]); if (!is.finite(b2)) b2 <- 0.45
  nsd <- suppressWarnings(as.numeric(noise_sd)[1L]); if (!is.finite(nsd) || nsd <= 0.02) nsd <- 0.50

  preset <- custom_model_preset("functional_forms_links")
  all_methods <- preset$spec$analyze
  chosen <- intersect(as.character(selected_methods), names(all_methods))
  if (!length(chosen)) chosen <- c("Linear_OLS", "Logistic_Logit")

  conds <- list(n = as.integer(n_vals), dgm = dgms)
  if (length(b1_v) > 1L) {
    conds$beta1 <- b1_v
  }
  b1_fixed <- b1_v[[1L]]

  gen_fn <- eval(bquote(function(condition) {
    n <- as.integer(condition$n)
    dgm <- as.character(condition$dgm)
    b0 <- .(b0)
    b1 <- if ("beta1" %in% names(condition)) as.numeric(condition$beta1) else .(b1_fixed)
    b2 <- .(b2)
    noise_sd <- .(nsd)

    if (identical(dgm, "nonlinear_exp")) {
      x <- stats::runif(n, 0, 4)
      g_u <- max(0.10, abs(b1))
      a_u <- max(0.30, abs(b2))
      mu_true <- b0 + a_u * (1 - exp(-g_u * x))
      y <- mu_true + stats::rnorm(n, 0, noise_sd)
      return(data.frame(y = y, x = x, mu_true = mu_true, is_binary = FALSE))
    }

    x <- stats::rnorm(n)
    if (identical(dgm, "logit")) {
      mu_true <- stats::plogis(b0 + b1 * x)
      y <- as.numeric(stats::runif(n) < mu_true)
      return(data.frame(y = y, x = x, mu_true = mu_true, is_binary = TRUE))
    }
    if (identical(dgm, "probit")) {
      mu_true <- stats::pnorm(b0 + b1 * x)
      y <- as.numeric(stats::runif(n) < mu_true)
      return(data.frame(y = y, x = x, mu_true = mu_true, is_binary = TRUE))
    }
    if (identical(dgm, "exponential")) {
      b1_s <- max(-1.5, min(1.5, b1))
      mu_true <- exp(b0 + b1_s * x)
      cv <- max(0.15, noise_sd)
      shp <- 1 / (cv^2)
      y <- stats::rgamma(n, shape = shp, rate = shp / mu_true)
      return(data.frame(y = y, x = x, mu_true = mu_true, is_binary = FALSE))
    }
    if (identical(dgm, "quadratic")) {
      mu_true <- b0 + b1 * x + b2 * x^2
      y <- mu_true + stats::rnorm(n, 0, noise_sd)
      return(data.frame(y = y, x = x, mu_true = mu_true, is_binary = FALSE))
    }
    mu_true <- b0 + b1 * x
    y <- mu_true + stats::rnorm(n, 0, noise_sd)
    data.frame(y = y, x = x, mu_true = mu_true, is_binary = FALSE)
  }), envir = baseenv())

  truth_fn <- eval(bquote(function(condition) {
    dgm <- as.character(condition$dgm)
    b0 <- .(b0)
    b1 <- if ("beta1" %in% names(condition)) as.numeric(condition$beta1) else .(b1_fixed)
    b2 <- .(b2)
    if (identical(dgm, "nonlinear_exp")) {
      g_u <- max(0.10, abs(b1)); a_u <- max(0.30, abs(b2))
      true_ame <- (a_u / 4) * (1 - exp(-4 * g_u))
    } else if (identical(dgm, "logit")) {
      xg <- seq(-4.5, 4.5, length.out = 101L)
      wg <- stats::dnorm(xg); wg <- wg / sum(wg)
      p <- stats::plogis(b0 + b1 * xg)
      true_ame <- sum(wg * b1 * p * (1 - p))
    } else if (identical(dgm, "probit")) {
      true_ame <- b1 * stats::dnorm(b0 / sqrt(1 + b1^2)) / sqrt(1 + b1^2)
    } else if (identical(dgm, "exponential")) {
      b1_s <- max(-1.5, min(1.5, b1))
      true_ame <- b1_s * exp(b0 + 0.5 * b1_s^2)
    } else {
      true_ame <- b1
    }
    c(ame = true_ame, pred_rmse = 0, out_of_bounds = 0)
  }), envir = baseenv())

  custom_sim_spec(
    conditions = conds,
    generate = gen_fn,
    analyze = all_methods[chosen],
    truth = truth_fn,
    reps = reps,
    alpha = alpha,
    seed = seed,
    packages = character(),
    metrics = metrics,
    model_label = "functional form & link function comparison (linear, logit, probit, log-link exponential, nonlinear-in-parameters)",
    study_name = meta$study_name,
    research_question = meta$research_question,
    design_rationale = meta$design_rationale,
    metric_rationale = meta$metric_rationale,
    interpretation_plan = meta$interpretation_plan,
    readiness_mode = meta$readiness_mode
  )
}

build_irt_vs_sem_spec <- function(n_vals, n_items = 5L, loading_vals = c(0.55, 0.80),
                                  category_vals = c(2L, 5L),
                                  selected_methods = c("IRT_MML", "SEM_WLSMV", "SEM_ML"),
                                  reps = 50L, alpha = 0.05, seed = 20260608L,
                                  metrics = default_metrics("custom"), meta = list()) {
  k <- max(3L, min(12L, as.integer(n_items)[1L]))
  preset <- custom_model_preset("irt_vs_sem")
  all_methods <- preset$spec$analyze
  chosen <- intersect(selected_methods, names(all_methods))
  if (!length(chosen)) chosen <- names(all_methods)

  gen_fn <- eval(bquote(function(condition) {
    k <- .(k)
    n <- as.integer(condition$n)
    lam <- as.numeric(condition$loading)
    ncat <- as.integer(condition$categories)
    theta <- stats::rnorm(n)
    ystar <- outer(theta, rep(lam, k)) +
      matrix(stats::rnorm(n * k, sd = sqrt(max(0.05, 1 - lam^2))), nrow = n, ncol = k)
    cuts <- stats::qnorm(seq_len(ncat - 1L) / ncat)
    y <- matrix(0L, nrow = n, ncol = k)
    for (j in seq_len(k)) y[, j] <- findInterval(ystar[, j], cuts) + 1L
    colnames(y) <- paste0("y", seq_len(k))
    as.data.frame(y)
  }), envir = baseenv())

  ana_obj <- if (length(chosen) == 1L) all_methods[chosen] else all_methods[chosen]

  custom_sim_spec(
    conditions = list(
      n = as.integer(n_vals),
      loading = as.numeric(loading_vals),
      categories = as.integer(category_vals)
    ),
    generate = gen_fn,
    analyze = ana_obj,
    truth = preset$spec$truth,
    reps = reps,
    alpha = alpha,
    seed = seed,
    packages = "lavaan",
    metrics = metrics,
    model_label = "IRT vs. categorical and continuous SEM comparison",
    study_name = meta$study_name,
    research_question = meta$research_question,
    design_rationale = meta$design_rationale,
    metric_rationale = meta$metric_rationale,
    interpretation_plan = meta$interpretation_plan,
    readiness_mode = meta$readiness_mode
  )
}

harris_mccoach_condition_table <- function() {
  list(
    C2E5V25 = list(n_ind = 5L, n_m = 0.50, c_m = -0.25, eao_m = -0.10, a2 = 0.50, c2 = -0.50, n_v = 1.00, n_rv = 0.51),
    C2E10V25 = list(n_ind = 5L, n_m = 1.00, c_m = -0.25, eao_m = -0.10, a2 = 0.50, c2 = -0.50, n_v = 1.00, n_rv = 0.51),
    C2E15V25 = list(n_ind = 5L, n_m = 1.50, c_m = -1.00, eao_m = -0.50, a2 = 1.00, c2 = -1.00, n_v = 1.00, n_rv = 0.51),
    C2E5V40 = list(n_ind = 8L, n_m = 0.50, c_m = -0.50, eao_m = -0.25, a2 = 0.75, c2 = -0.75, n_v = 1.00, n_rv = 0.51),
    C2E10V40 = list(n_ind = 8L, n_m = 1.00, c_m = -0.50, eao_m = -0.25, a2 = 0.75, c2 = -0.75, n_v = 1.00, n_rv = 0.51),
    C2E15V40 = list(n_ind = 8L, n_m = 1.50, c_m = -1.00, eao_m = -0.50, a2 = 1.00, c2 = -1.00, n_v = 1.00, n_rv = 0.51),
    C2E15V25_SmallVar = list(n_ind = 5L, n_m = 1.50, c_m = -1.00, eao_m = -0.50, a2 = 1.00, c2 = -1.00, n_v = 0.50, n_rv = 0.16),
    C2E15V40_SmallVar = list(n_ind = 8L, n_m = 1.50, c_m = -1.00, eao_m = -0.50, a2 = 1.00, c2 = -1.00, n_v = 0.50, n_rv = 0.16)
  )
}

harris_mccoach_package_analyzers <- function() {
  fast_preset <- custom_model_preset("mixture_vs_ml")$spec$analyze
  list(
    LCA = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      p <- ncol(X)
      nf <- if (!is.null(data$n_factors)) as.integer(data$n_factors) else 5L
      ni <- if (!is.null(data$n_ind)) as.integer(data$n_ind) else as.integer(p / nf)
      # Within-factor block-covariance 2-class Gaussian EM matching Mplus LCAC2E*.inp
      # (a1 WITH a2-a5, c1 WITH c2-c5, ... estimated freely per class across 3 starts).
      blocks <- lapply(seq_len(nf), function(f) seq.int((f - 1L) * ni + 1L, f * ni))
      block_ll <- function(M, mu_k, Sig_list) {
        ll <- numeric(nrow(M))
        for (b in seq_along(blocks)) {
          idx <- blocks[[b]]
          d <- length(idx)
          D <- sweep(M[, idx, drop = FALSE], 2L, mu_k[idx], "-")
          R <- tryCatch(chol(Sig_list[[b]]), error = function(e) chol(Sig_list[[b]] + diag(0.1, d)))
          ld <- 2 * sum(log(diag(R)))
          Z <- backsolve(R, t(D), transpose = TRUE)
          ll <- ll - 0.5 * (d * log(2 * pi) + ld + colSums(Z * Z))
        }
        ll
      }
      best_ll <- -Inf
      best_r1 <- rep(0.5, n)
      best_mu <- NULL
      for (st in seq_len(3L)) {
        km <- suppressWarnings(stats::kmeans(X, centers = 2L, nstart = 2L, iter.max = 15L))
        r1 <- ifelse(km$cluster == 1L, 0.90, 0.10)
        pi_k <- c(mean(r1), 1 - mean(r1))
        for (it in seq_len(20L)) {
          r2 <- 1 - r1
          n1 <- max(sum(r1), ni + 2)
          n2 <- max(sum(r2), ni + 2)
          pi_k <- pmin(pmax(c(n1, n2) / n, 0.02), 0.98)
          mu1 <- as.numeric(crossprod(r1, X)) / n1
          mu2 <- as.numeric(crossprod(r2, X)) / n2
          S1 <- lapply(blocks, function(idx) {
            D <- sweep(X[, idx, drop = FALSE], 2L, mu1[idx], "-")
            crossprod(D * sqrt(r1)) / n1 + diag(0.05, length(idx))
          })
          S2 <- lapply(blocks, function(idx) {
            D <- sweep(X[, idx, drop = FALSE], 2L, mu2[idx], "-")
            crossprod(D * sqrt(r2)) / n2 + diag(0.05, length(idx))
          })
          lp1 <- log(pi_k[1L]) + block_ll(X, mu1, S1)
          lp2 <- log(pi_k[2L]) + block_ll(X, mu2, S2)
          mx <- pmax(lp1, lp2)
          tot_ll <- sum(mx + log(exp(lp1 - mx) + exp(lp2 - mx)))
          r1_new <- 1 / (1 + exp(pmin(pmax(lp2 - lp1, -35), 35)))
          if (it >= 4L && max(abs(r1_new - r1)) < 1e-3) {
            r1 <- r1_new
            break
          }
          r1 <- r1_new
        }
        if (tot_ll > best_ll) {
          best_ll <- tot_ll
          best_r1 <- r1
          best_mu <- rbind(mu1, mu2)
        }
      }
      pred <- as.integer(if (best_mu[2L, 1L] >= best_mu[1L, 1L]) best_r1 < 0.5 else best_r1 >= 0.5)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    LCA_90_10 = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      p <- ncol(X)
      nf <- if (!is.null(data$n_factors)) as.integer(data$n_factors) else 5L
      ni <- if (!is.null(data$n_ind)) as.integer(data$n_ind) else as.integer(p / nf)
      p_min <- if (!is.null(data$minority_prop)) as.numeric(data$minority_prop) else 0.10
      pi_fixed <- c(1 - p_min, p_min)
      blocks <- lapply(seq_len(nf), function(f) seq.int((f - 1L) * ni + 1L, f * ni))
      block_ll <- function(M, mu_k, Sig_list) {
        ll <- numeric(nrow(M))
        for (b in seq_along(blocks)) {
          idx <- blocks[[b]]
          d <- length(idx)
          D <- sweep(M[, idx, drop = FALSE], 2L, mu_k[idx], "-")
          R <- tryCatch(chol(Sig_list[[b]]), error = function(e) chol(Sig_list[[b]] + diag(0.1, d)))
          ld <- 2 * sum(log(diag(R)))
          Z <- backsolve(R, t(D), transpose = TRUE)
          ll <- ll - 0.5 * (d * log(2 * pi) + ld + colSums(Z * Z))
        }
        ll
      }
      sc <- rowMeans(X[, seq_len(ni), drop = FALSE])
      q_cut <- stats::quantile(sc, probs = 1 - p_min)
      r2 <- ifelse(sc >= q_cut, 0.85, 0.05)
      r1 <- 1 - r2
      for (it in seq_len(22L)) {
        n1 <- max(sum(r1), ni + 2)
        n2 <- max(sum(r2), ni + 2)
        mu1 <- as.numeric(crossprod(r1, X)) / n1
        mu2 <- as.numeric(crossprod(r2, X)) / n2
        S1 <- lapply(blocks, function(idx) {
          D <- sweep(X[, idx, drop = FALSE], 2L, mu1[idx], "-")
          crossprod(D * sqrt(r1)) / n1 + diag(0.05, length(idx))
        })
        S2 <- lapply(blocks, function(idx) {
          D <- sweep(X[, idx, drop = FALSE], 2L, mu2[idx], "-")
          crossprod(D * sqrt(r2)) / n2 + diag(0.05, length(idx))
        })
        lp1 <- log(pi_fixed[1L]) + block_ll(X, mu1, S1)
        lp2 <- log(pi_fixed[2L]) + block_ll(X, mu2, S2)
        r1_new <- 1 / (1 + exp(pmin(pmax(lp2 - lp1, -35), 35)))
        if (it >= 4L && max(abs(r1_new - r1)) < 1e-3) {
          r1 <- r1_new
          r2 <- 1 - r1
          break
        }
        r1 <- r1_new
        r2 <- 1 - r1
      }
      pred <- as.integer(r2 >= 0.5)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Bayesian_LCA = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      X2 <- X * X
      z_true <- data$true_class
      n <- nrow(X)
      p <- ncol(X)
      # 120-sweep conjugate Gibbs sampler with ordering constraint (m_high > m_low on N1)
      # matching Mplus LCAC2E*_Bayes.inp MODEL CONSTRAINT: m2 > m8.
      km <- suppressWarnings(stats::kmeans(X, centers = 2L, nstart = 3L, iter.max = 20L))
      z <- as.integer(km$cluster)
      if (mean(X[z == 2L, 1L]) < mean(X[z == 1L, 1L])) z <- 3L - z
      n_sweeps <- 120L
      burn <- 40L
      vote2 <- numeric(n)
      for (sw in seq_len(n_sweeps)) {
        idx1 <- z == 1L
        idx2 <- !idx1
        n1 <- sum(idx1)
        n2 <- sum(idx2)
        if (n1 < 5L || n2 < 5L) break
        g1 <- stats::rgamma(1L, shape = n1 + 1, rate = 1)
        g2 <- stats::rgamma(1L, shape = n2 + 1, rate = 1)
        pi_k <- c(g1, g2) / (g1 + g2)
        m1 <- colSums(X[idx1, , drop = FALSE]) / n1
        m2 <- colSums(X[idx2, , drop = FALSE]) / n2
        s1 <- pmax(colSums(X2[idx1, , drop = FALSE]) / n1 - m1^2, 0.08)
        s2 <- pmax(colSums(X2[idx2, , drop = FALSE]) / n2 - m2^2, 0.08)
        v1 <- 1 / stats::rgamma(p, shape = 0.5 * n1 + 2, rate = 0.5 * n1 * s1 + 1)
        v2 <- 1 / stats::rgamma(p, shape = 0.5 * n2 + 2, rate = 0.5 * n2 * s2 + 1)
        mu1 <- stats::rnorm(p, mean = m1, sd = sqrt(v1 / n1))
        mu2 <- stats::rnorm(p, mean = m2, sd = sqrt(v2 / n2))
        if (mu2[1L] < mu1[1L]) {
          tmp_m <- mu1; mu1 <- mu2; mu2 <- tmp_m
          tmp_v <- v1; v1 <- v2; v2 <- tmp_v
          pi_k <- rev(pi_k)
        }
        iv1 <- 1 / v1; iv2 <- 1 / v2
        lp1 <- log(pi_k[1L]) - 0.5 * sum(log(v1)) - 0.5 * as.numeric(X2 %*% iv1 - 2 * (X %*% (mu1 * iv1)) + sum(mu1^2 * iv1))
        lp2 <- log(pi_k[2L]) - 0.5 * sum(log(v2)) - 0.5 * as.numeric(X2 %*% iv2 - 2 * (X %*% (mu2 * iv2)) + sum(mu2^2 * iv2))
        p2 <- 1 / (1 + exp(pmin(pmax(lp1 - lp2, -35), 35)))
        z <- ifelse(stats::runif(n) < p2, 2L, 1L)
        if (sw > burn) vote2 <- vote2 + (z == 2L)
      }
      pred <- as.integer(vote2 >= 0.5 * (n_sweeps - burn))
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Factor_Mixture = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      p <- ncol(X)
      nf <- if (!is.null(data$n_factors)) as.integer(data$n_factors) else 5L
      ni <- if (!is.null(data$n_ind)) as.integer(data$n_ind) else as.integer(p / nf)
      # 4-start multivariate Gaussian EM on Big Five factor composites + A2/C2 shift residuals
      S <- matrix(0, nrow = n, ncol = nf)
      for (f in seq_len(nf)) {
        S[, f] <- rowMeans(X[, seq.int((f - 1L) * ni + 1L, f * ni), drop = FALSE])
      }
      extra <- list()
      if ("A2" %in% colnames(X)) extra[[length(extra) + 1L]] <- X[, "A2"] - S[, min(4L, nf)]
      if ("C2" %in% colnames(X)) extra[[length(extra) + 1L]] <- X[, "C2"] - S[, min(2L, nf)]
      if (length(extra)) S <- cbind(S, do.call(cbind, extra))
      d <- ncol(S)
      dmvn_log <- function(M, mu_k, Sig_k) {
        D <- sweep(M, 2L, mu_k, "-")
        R <- tryCatch(chol(Sig_k), error = function(e) chol(Sig_k + diag(0.1, d)))
        ld <- 2 * sum(log(diag(R)))
        Z <- backsolve(R, t(D), transpose = TRUE)
        -0.5 * (d * log(2 * pi) + ld + colSums(Z * Z))
      }
      best_ll <- -Inf
      best_r1 <- rep(0.5, n)
      best_mu <- NULL
      for (st in seq_len(4L)) {
        if (st == 1L) {
          q_hi <- stats::quantile(S[, 1L], 0.88)
          r1 <- ifelse(S[, 1L] >= q_hi, 0.15, 0.90)
        } else {
          km <- suppressWarnings(stats::kmeans(S, centers = 2L, nstart = 2L, iter.max = 15L))
          r1 <- ifelse(km$cluster == 1L, 0.85, 0.15)
        }
        for (it in seq_len(35L)) {
          r2 <- 1 - r1
          n1 <- max(sum(r1), d + 2)
          n2 <- max(sum(r2), d + 2)
          pi_k <- pmin(pmax(c(n1, n2) / n, 0.02), 0.98)
          mu1 <- as.numeric(crossprod(r1, S)) / n1
          mu2 <- as.numeric(crossprod(r2, S)) / n2
          D1 <- sweep(S, 2L, mu1, "-")
          D2 <- sweep(S, 2L, mu2, "-")
          Sig1 <- crossprod(D1 * sqrt(r1)) / n1 + diag(0.03, d)
          Sig2 <- crossprod(D2 * sqrt(r2)) / n2 + diag(0.03, d)
          lp1 <- log(pi_k[1L]) + dmvn_log(S, mu1, Sig1)
          lp2 <- log(pi_k[2L]) + dmvn_log(S, mu2, Sig2)
          mx <- pmax(lp1, lp2)
          tot_ll <- sum(mx + log(exp(lp1 - mx) + exp(lp2 - mx)))
          r1_new <- 1 / (1 + exp(pmin(pmax(lp2 - lp1, -35), 35)))
          if (it >= 5L && max(abs(r1_new - r1)) < 1e-4) {
            r1 <- r1_new
            break
          }
          r1 <- r1_new
        }
        if (tot_ll > best_ll) {
          best_ll <- tot_ll
          best_r1 <- r1
          best_mu <- rbind(mu1, mu2)
        }
      }
      pred <- as.integer(if (best_mu[2L, 1L] >= best_mu[1L, 1L]) best_r1 < 0.5 else best_r1 >= 0.5)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Hierarchical_Clustering = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      if (requireNamespace("fastcluster", quietly = TRUE)) {
        hc <- fastcluster::hclust.vector(X, method = "ward")
        cl <- stats::cutree(hc, k = 2L)
      } else if (n <= 1200L) {
        hc <- stats::hclust(stats::dist(X), method = "complete")
        cl <- stats::cutree(hc, k = 2L)
      } else {
        sub_i <- unique(as.integer(round(seq.int(1, n, length.out = min(n, 6000L)))))
        km_mc <- suppressWarnings(stats::kmeans(X[sub_i, , drop = FALSE], centers = 200L, iter.max = 15L, nstart = 2L, algorithm = "Lloyd"))
        C <- km_mc$centers
        hc <- stats::hclust(stats::dist(C), method = "complete")
        mc_cl <- stats::cutree(hc, k = 2L)
        c_norm <- rowSums(C * C)
        cl <- integer(n)
        blk <- 20000L
        for (st in seq.int(1L, n, by = blk)) {
          en <- min(n, st + blk - 1L)
          Xb <- X[st:en, , drop = FALSE]
          d_mat <- -2 * tcrossprod(Xb, C) + rep(c_norm, each = nrow(Xb))
          cl[st:en] <- mc_cl[max.col(-d_mat, ties.method = "first")]
        }
      }
      target_k <- if (mean(X[cl == 2L, 1L]) >= mean(X[cl == 1L, 1L])) 2L else 1L
      pred <- as.integer(cl == target_k)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Kmeans = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      # Exact nstart = 20 matching Ward's Hierarchical Clustering & K Means.Rmd
      km <- suppressWarnings(stats::kmeans(X, centers = 2L, nstart = 20L, iter.max = 50L))
      target_k <- if (km$centers[2L, 1L] >= km$centers[1L, 1L]) 2L else 1L
      pred <- as.integer(km$cluster == target_k)
      tp <- sum(pred == 1L & z_true == 1L)
      tn <- sum(pred == 0L & z_true == 0L)
      fp <- sum(pred == 1L & z_true == 0L)
      fn <- sum(pred == 0L & z_true == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / n,
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Kmedians = fast_preset$Kmedians,

    Classification_Tree = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      tr <- sample.int(n, size = floor(0.70 * n))
      te <- setdiff(seq_len(n), tr)
      if (requireNamespace("rpart", quietly = TRUE)) {
        df_tr <- as.data.frame(X[tr, , drop = FALSE])
        df_tr$class_y <- factor(z_true[tr], levels = c(0L, 1L))
        df_te <- as.data.frame(X[te, , drop = FALSE])
        y_te <- z_true[te]
        # Exact inverse-prevalence class weights & min-xerror pruning from original Rmd
        p1 <- mean(z_true[tr] == 1L)
        wght <- ifelse(z_true[tr] == 1L, 1 - p1, p1)
        fit <- rpart::rpart(class_y ~ ., data = df_tr, weights = wght, method = "class")
        min_loc <- which.min(fit$cptable[, "xerror"])
        fit_pruned <- rpart::prune(fit, cp = fit$cptable[min_loc, "CP"] + 1e-5)
        probs <- stats::predict(fit_pruned, newdata = df_te, type = "prob")
        pred <- as.integer(probs[, "1"] > 0.5)
      } else {
        res <- custom_model_preset("mixture_vs_ml")$spec$analyze$Classification_Tree(data, condition)
        res$estimate[res$term == "runtime_sec"] <- proc.time()[["elapsed"]] - t0
        return(res)
      }
      tp <- sum(pred == 1L & y_te == 1L)
      tn <- sum(pred == 0L & y_te == 0L)
      fp <- sum(pred == 1L & y_te == 0L)
      fn <- sum(pred == 0L & y_te == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / length(y_te),
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Conditional_Inference_Tree = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      tr <- sample.int(n, size = floor(0.70 * n))
      te <- setdiff(seq_len(n), tr)
      if (requireNamespace("partykit", quietly = TRUE)) {
        df_tr <- as.data.frame(X[tr, , drop = FALSE])
        df_tr$class_y <- factor(z_true[tr], levels = c(0L, 1L))
        df_te <- as.data.frame(X[te, , drop = FALSE])
        y_te <- z_true[te]
        fit <- partykit::ctree(class_y ~ ., data = df_tr)
        pred <- as.integer(as.character(stats::predict(fit, newdata = df_te)))
      } else {
        res <- custom_model_preset("mixture_vs_ml")$spec$analyze$Conditional_Inference_Tree(data, condition)
        res$estimate[res$term == "runtime_sec"] <- proc.time()[["elapsed"]] - t0
        return(res)
      }
      tp <- sum(pred == 1L & y_te == 1L)
      tn <- sum(pred == 0L & y_te == 0L)
      fp <- sum(pred == 1L & y_te == 0L)
      fn <- sum(pred == 0L & y_te == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / length(y_te),
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    },

    Evolutionary_Tree = function(data, condition) {
      t0 <- proc.time()[["elapsed"]]
      X <- data$X
      z_true <- data$true_class
      n <- nrow(X)
      tr <- sample.int(n, size = floor(0.70 * n))
      te <- setdiff(seq_len(n), tr)
      if (requireNamespace("evtree", quietly = TRUE)) {
        df_tr <- as.data.frame(X[tr, , drop = FALSE])
        df_tr$class_y <- factor(z_true[tr], levels = c(0L, 1L))
        df_te <- as.data.frame(X[te, , drop = FALSE])
        y_te <- z_true[te]
        fit <- evtree::evtree(class_y ~ ., data = df_tr)
        pred <- as.integer(as.character(stats::predict(fit, newdata = df_te)))
      } else {
        res <- custom_model_preset("mixture_vs_ml")$spec$analyze$Evolutionary_Tree(data, condition)
        res$estimate[res$term == "runtime_sec"] <- proc.time()[["elapsed"]] - t0
        return(res)
      }
      tp <- sum(pred == 1L & y_te == 1L)
      tn <- sum(pred == 0L & y_te == 0L)
      fp <- sum(pred == 1L & y_te == 0L)
      fn <- sum(pred == 0L & y_te == 1L)
      data.frame(
        term = c("accuracy", "ppv", "sensitivity", "specificity", "runtime_sec"),
        estimate = c(
          (tp + tn) / length(y_te),
          if ((tp + fp) > 0L) tp / (tp + fp) else 0,
          if ((tp + fn) > 0L) tp / (tp + fn) else 0,
          if ((tn + fp) > 0L) tn / (tn + fp) else 0,
          proc.time()[["elapsed"]] - t0
        ),
        converged = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      )
    }
  )
}

build_mixture_vs_ml_spec <- function(n_vals,
                                     paper_mode = TRUE,
                                     condition_codes = c(
                                       "C2E5V25", "C2E10V25", "C2E15V25",
                                       "C2E5V40", "C2E10V40", "C2E15V40",
                                       "C2E15V25_SmallVar", "C2E15V40_SmallVar"
                                     ),
                                     n_factors = 5L, indicators_per_factor = 5L,
                                     minority_prop = 0.10, base_loading = 0.70,
                                     include_indicator_shifts = TRUE,
                                     effect_sizes = c(0.5, 1.0, 1.5), resid_vars = c(0.51, 0.16),
                                     selected_methods = c(
                                       "LCA", "LCA_90_10", "Bayesian_LCA", "Factor_Mixture",
                                       "Hierarchical_Clustering", "Kmeans", "Kmedians",
                                       "Classification_Tree", "Conditional_Inference_Tree", "Evolutionary_Tree"
                                     ),
                                     fidelity = c("fast", "packages"),
                                     reps = 1L, alpha = 0.05, seed = 20260608L,
                                     metrics = c("mean_estimate", "convergence_rate", "mean_runtime_sec"),
                                     meta = list()) {
  fidelity <- match.arg(fidelity)
  preset <- custom_model_preset("mixture_vs_ml")
  all_methods <- if (identical(fidelity, "packages")) {
    harris_mccoach_package_analyzers()
  } else {
    preset$spec$analyze
  }
  chosen <- intersect(as.character(selected_methods), names(all_methods))
  if (!length(chosen)) chosen <- c("LCA", "LCA_90_10", "Kmeans", "Classification_Tree")

  if (isTRUE(paper_mode)) {
    all_codes <- names(harris_mccoach_condition_table())
    codes <- intersect(as.character(condition_codes), all_codes)
    if (!length(codes)) codes <- c("C2E5V25", "C2E15V25_SmallVar")
    conds <- list(
      n = as.integer(n_vals),
      condition_code = codes
    )
    gen_fn <- preset$spec$generate
    lbl <- if (identical(fidelity, "packages")) {
      "R-native Big Five mixture vs. ML comparison (Harris & McCoach, 2025 DGM; CRAN R engines, not Mplus)"
    } else {
      "R-native Big Five mixture vs. ML comparison (Harris & McCoach, 2025 DGM; fast R approximations, not Mplus)"
    }
  } else {
    nf <- max(2L, min(5L, as.integer(n_factors)[1L]))
    ni <- max(3L, min(8L, as.integer(indicators_per_factor)[1L]))
    pmin_val <- max(0.05, min(0.50, as.numeric(minority_prop)[1L]))
    lam_val <- max(0.30, min(0.95, as.numeric(base_loading)[1L]))
    use_shifts <- isTRUE(include_indicator_shifts)

    gen_fn <- eval(bquote(function(condition) {
      n <- as.integer(condition$n)
      p_min <- .(pmin_val)
      n_fac <- .(nf)
      n_ind <- .(ni)
      lam <- .(lam_val)
      es <- as.numeric(condition$effect_size)
      rv_small <- as.numeric(condition$resid_var)
      rv_large <- max(0.05, 1 - lam^2)

      n1 <- max(5L, as.integer(round(n * p_min)))
      n0 <- n - n1
      z <- c(rep(0L, n0), rep(1L, n1))

      R <- matrix(0.30, nrow = n_fac, ncol = n_fac)
      diag(R) <- 1.0
      if (n_fac >= 2L) {
        R[1L, 2:n_fac] <- -0.30
        R[2:n_fac, 1L] <- -0.30
      }
      L_R <- chol(R)

      F0 <- matrix(stats::rnorm(n0 * n_fac), nrow = n0) %*% L_R
      F1_raw <- matrix(stats::rnorm(n1 * n_fac), nrow = n1) %*% L_R
      if (rv_small < 0.35) F1_raw[, 1L] <- F1_raw[, 1L] * sqrt(0.5)
      c_shift <- if (es >= 1.25) -1.0 else -0.25 * es / 0.5
      eao_shift <- if (es >= 1.25) -0.50 else -0.10 * es / 0.5
      mu1 <- if (n_fac >= 2L) c(es, c_shift, rep(eao_shift, max(0L, n_fac - 2L))) else es
      F1 <- sweep(F1_raw, 2L, mu1, "+")
      F_all <- rbind(F0, F1)

      p_tot <- n_fac * n_ind
      fac_letters <- c("N", "C", "E", "A", "O")[seq_len(n_fac)]
      col_nms <- as.character(unlist(lapply(fac_letters, function(fl) paste0(fl, seq_len(n_ind)))))
      fac_idx <- rep(seq_len(n_fac), each = n_ind)
      X <- lam * F_all[, fac_idx, drop = FALSE]
      E_mat <- matrix(stats::rnorm(n * p_tot), nrow = n, ncol = p_tot) * sqrt(rv_large)
      idx1 <- seq.int(n0 + 1L, n)
      if (rv_small != rv_large) {
        E_mat[idx1, seq_len(n_ind)] <- E_mat[idx1, seq_len(n_ind)] * (sqrt(rv_small) / sqrt(rv_large))
      }
      X <- X + E_mat
      colnames(X) <- col_nms
      if (.(use_shifts)) {
        sh <- if (es >= 1.25) 1.0 else 0.50
        if ("A2" %in% col_nms) X[idx1, "A2"] <- X[idx1, "A2"] + sh
        if ("C2" %in% col_nms) X[idx1, "C2"] <- X[idx1, "C2"] - sh
      }
      list(X = X, true_class = z, n_factors = n_fac, n_ind = n_ind, minority_prop = p_min)
    }), envir = baseenv())

    conds <- list(
      n = as.integer(n_vals),
      effect_size = as.numeric(effect_sizes),
      resid_var = as.numeric(resid_vars)
    )
    lbl <- "custom Big Five factor mixture vs. machine learning comparison"
  }

  custom_sim_spec(
    conditions = conds,
    generate = gen_fn,
    analyze = all_methods[chosen],
    truth = NULL,
    reps = reps,
    alpha = alpha,
    seed = seed,
    packages = character(),
    metrics = metrics,
    model_label = lbl,
    study_name = meta$study_name,
    research_question = meta$research_question,
    design_rationale = meta$design_rationale,
    metric_rationale = meta$metric_rationale,
    interpretation_plan = meta$interpretation_plan,
    readiness_mode = meta$readiness_mode
  )
}

# ---- Parameterized no-code custom model builders ----
# Each uses bquote() + baseenv() so simulation_code() outputs 100% literal,
# self-contained, runnable R scripts with zero hidden closure variables.

build_reliability_spec <- function(n_vals, n_items = 6L, tau_loading = 0.70,
                                   cong_loadings = c(0.40, 0.55, 0.70, 0.85, 0.90, 0.45),
                                   patterns = c("tau_equivalent", "congeneric"),
                                   corr_err_vals = 0, ordinal_scale = FALSE,
                                   n_categories = 5L, reps = 100L, alpha = 0.05,
                                   seed = 20260608L, metrics = default_metrics("custom"),
                                   meta = list()) {
  k <- max(3L, min(10L, as.integer(n_items)[1L]))
  tau_l <- as.numeric(tau_loading)[1L]
  cong_l <- rep_len(as.numeric(cong_loadings), k)
  n_cat <- max(2L, min(11L, as.integer(n_categories)[1L]))
  use_ord <- isTRUE(ordinal_scale)
  if (!length(patterns)) patterns <- c("tau_equivalent", "congeneric")

  conds <- list(
    n = as.integer(n_vals),
    loading_pattern = as.character(patterns)
  )
  corr_err_vals <- unique(as.numeric(corr_err_vals))
  if (length(corr_err_vals) > 1L || any(abs(corr_err_vals) > 0)) {
    conds$correlated_error <- corr_err_vals
  }

  gen_fn <- eval(bquote(function(condition) {
    k <- .(k)
    lam <- if (identical(condition$loading_pattern, "tau_equivalent")) {
      rep(.(tau_l), k)
    } else {
      .(cong_l)
    }
    theta <- pmax(0.05, 1 - lam^2)
    f <- stats::rnorm(condition$n)
    err <- matrix(stats::rnorm(condition$n * k), nrow = condition$n, ncol = k)
    for (j in seq_len(k)) err[, j] <- err[, j] * sqrt(theta[[j]])
    ce <- if ("correlated_error" %in% names(condition)) as.numeric(condition$correlated_error) else 0
    if (is.finite(ce) && abs(ce) > 0 && k >= 2L) {
      max_ce <- 0.90 * sqrt(theta[[1L]] * theta[[2L]])
      ce_use <- max(-max_ce, min(max_ce, ce))
      r12 <- ce_use / sqrt(theta[[1L]] * theta[[2L]])
      z1 <- stats::rnorm(condition$n)
      z2 <- r12 * z1 + sqrt(max(1e-6, 1 - r12^2)) * stats::rnorm(condition$n)
      err[, 1L] <- z1 * sqrt(theta[[1L]])
      err[, 2L] <- z2 * sqrt(theta[[2L]])
    }
    y <- outer(f, lam) + err
    if (.(use_ord)) {
      cuts <- stats::qnorm(seq_len(.(n_cat) - 1L) / .(n_cat))
      for (j in seq_len(k)) y[, j] <- findInterval(y[, j], cuts) + 1
    }
    colnames(y) <- paste0("y", seq_len(k))
    as.data.frame(y)
  }), envir = baseenv())

  ana_fn <- eval(bquote(function(data, condition) {
    k <- ncol(data)
    S <- stats::cov(data)
    alpha_hat <- (k / (k - 1)) * (1 - sum(diag(S)) / sum(S))
    mod <- paste0("f =~ ", paste(names(data), collapse = " + "))
    fit <- suppressWarnings(tryCatch(
      lavaan::cfa(mod, data = data, std.lv = TRUE),
      error = function(e) NULL
    ))
    omega_hat <- NA_real_
    conv <- FALSE
    if (!is.null(fit) && isTRUE(lavaan::lavInspect(fit, "converged"))) {
      pe <- lavaan::parameterEstimates(fit)
      lam_hat <- pe$est[pe$op == "=~"]
      th_hat <- pe$est[pe$op == "~~" & pe$lhs == pe$rhs & pe$lhs %in% names(data)]
      if (length(lam_hat) == k && length(th_hat) == k && all(is.finite(lam_hat)) && all(th_hat > 0)) {
        omega_hat <- sum(lam_hat)^2 / (sum(lam_hat)^2 + sum(th_hat))
        conv <- TRUE
      }
    }
    data.frame(
      term = c("alpha", "omega"),
      estimate = c(alpha_hat, omega_hat),
      converged = c(is.finite(alpha_hat), conv),
      stringsAsFactors = FALSE
    )
  }), envir = baseenv())

  truth_fn <- eval(bquote(function(condition) {
    k <- .(k)
    lam <- if (identical(condition$loading_pattern, "tau_equivalent")) {
      rep(.(tau_l), k)
    } else {
      .(cong_l)
    }
    theta <- pmax(0.05, 1 - lam^2)
    ce <- if ("correlated_error" %in% names(condition)) as.numeric(condition$correlated_error) else 0
    if (!is.finite(ce)) ce <- 0
    max_ce <- 0.90 * sqrt(theta[[1L]] * theta[[2L]])
    ce_use <- max(-max_ce, min(max_ce, ce))
    rel <- sum(lam)^2 / (sum(lam)^2 + sum(theta) + 2 * ce_use)
    c(alpha = rel, omega = rel)
  }), envir = baseenv())

  custom_sim_spec(
    conditions = conds,
    generate = gen_fn,
    analyze = ana_fn,
    truth = truth_fn,
    reps = reps,
    alpha = alpha,
    seed = seed,
    packages = "lavaan",
    metrics = metrics,
    model_label = if (use_ord) "ordinal reliability (alpha vs. omega)" else "reliability (Cronbach's alpha vs. McDonald's omega)",
    study_name = meta$study_name,
    research_question = meta$research_question,
    design_rationale = meta$design_rationale,
    metric_rationale = meta$metric_rationale,
    interpretation_plan = meta$interpretation_plan,
    readiness_mode = meta$readiness_mode
  )
}

build_mlm_r2_spec <- function(n_clusters, cluster_size, gamma_10 = 0.50,
                              gamma_01 = 0.40, tau00 = 0.40, tau11 = c(0.05, 0.20),
                              sigma2 = 1.0, reps = 100L, alpha = 0.05,
                              seed = 20260608L, metrics = default_metrics("custom"),
                              meta = list()) {
  g10 <- as.numeric(gamma_10)[1L]
  g01 <- as.numeric(gamma_01)[1L]
  t00 <- as.numeric(tau00)[1L]
  s2 <- as.numeric(sigma2)[1L]
  conds <- list(
    n_clusters = as.integer(n_clusters),
    cluster_size = as.integer(cluster_size),
    tau11 = as.numeric(tau11)
  )

  gen_fn <- eval(bquote(function(condition) {
    J <- condition$n_clusters
    nj <- condition$cluster_size
    N <- J * nj
    cluster <- rep(seq_len(J), each = nj)
    x_raw <- stats::rnorm(N)
    x_cwc <- stats::ave(x_raw, cluster, FUN = function(v) v - mean(v))
    x_cwc <- x_cwc / stats::sd(x_cwc)
    w_j <- stats::rnorm(J)
    w <- w_j[cluster]
    u0 <- stats::rnorm(J, 0, sqrt(.(t00)))
    u1 <- stats::rnorm(J, 0, sqrt(condition$tau11))
    y <- .(g10) * x_cwc + .(g01) * w + u0[cluster] + u1[cluster] * x_cwc + stats::rnorm(N, 0, sqrt(.(s2)))
    data.frame(y = y, x_cwc = x_cwc, w = w, cluster = cluster)
  }), envir = baseenv())

  ana_fn <- eval(bquote(function(data, condition) {
    X <- cbind(1, data$x_cwc, data$w)
    y <- data$y
    idx_list <- split(seq_along(y), data$cluster)
    p <- ncol(X)
    N <- length(y)
    J <- length(idx_list)
    n_g <- numeric(J); s_x <- numeric(J); s_x2 <- numeric(J)
    Z1X <- matrix(0, nrow = J, ncol = p); Z2X <- matrix(0, nrow = J, ncol = p)
    z1y <- numeric(J); z2y <- numeric(J)
    for (g in seq_len(J)) {
      idx <- idx_list[[g]]
      Xg <- X[idx, , drop = FALSE]; x1 <- Xg[, 2L]; yg <- y[idx]
      n_g[g] <- length(idx); s_x[g] <- sum(x1); s_x2[g] <- sum(x1 * x1)
      Z1X[g, ] <- colSums(Xg); Z2X[g, ] <- as.numeric(crossprod(x1, Xg))
      z1y[g] <- sum(yg); z2y[g] <- sum(x1 * yg)
    }
    XtX_tot <- crossprod(X); Xty_tot <- as.numeric(crossprod(X, y)); yty_tot <- sum(y * y)

    reml_eval <- function(par) {
      r0 <- exp(par[[1L]])
      r1 <- exp(par[[2L]])
      m11 <- n_g + 1 / r0; m12 <- s_x; m22 <- s_x2 + 1 / r1
      det_g <- m11 * m22 - m12 * m12
      if (any(det_g <= 0)) return(list(nll = 1e12))
      logdetV <- J * (log(r0) + log(r1)) + sum(log(det_g))
      a11 <- m22 / det_g; a12 <- -m12 / det_g; a22 <- m11 / det_g
      inv_Z1X <- Z1X * a11 + Z2X * a12; inv_Z2X <- Z1X * a12 + Z2X * a22
      inv_z1y <- a11 * z1y + a12 * z2y; inv_z2y <- a12 * z1y + a22 * z2y
      XtViX <- XtX_tot - crossprod(Z1X, inv_Z1X) - crossprod(Z2X, inv_Z2X)
      XtViy <- Xty_tot - as.numeric(crossprod(Z1X, inv_z1y) + crossprod(Z2X, inv_z2y))
      ytViy <- yty_tot - sum(z1y * inv_z1y + z2y * inv_z2y)
      cholX <- tryCatch(chol(XtViX), error = function(e) NULL)
      if (is.null(cholX)) return(list(nll = 1e12))
      beta <- as.numeric(backsolve(cholX, forwardsolve(t(cholX), XtViy)))
      quad <- max(1e-10, ytViy - sum(beta * XtViy))
      sigma2_hat <- quad / (N - p)
      logdetX <- 2 * sum(log(diag(cholX)))
      nll <- 0.5 * ((N - p) * log(sigma2_hat) + logdetV + logdetX)
      list(nll = nll, beta = beta, sigma2 = sigma2_hat, tau00 = r0 * sigma2_hat, tau11 = r1 * sigma2_hat)
    }

    opt <- stats::optim(c(-0.9, -2.0), function(par) reml_eval(par)$nll, method = "BFGS")
    fit <- reml_eval(opt$par)
    if (!is.finite(fit$nll) || fit$nll >= 1e11) {
      return(data.frame(
        term = c("r2_f1", "r2_f2", "r2_f", "r2_v", "r2_m", "r2_fvm"),
        estimate = rep(NA_real_, 6L),
        converged = rep(FALSE, 6L),
        stringsAsFactors = FALSE
      ))
    }
    vf1 <- stats::var(fit$beta[[2L]] * data$x_cwc)
    vf2 <- stats::var(fit$beta[[3L]] * data$w)
    vf <- stats::var(fit$beta[[2L]] * data$x_cwc + fit$beta[[3L]] * data$w)
    vv <- fit$tau11 * stats::var(data$x_cwc)
    vm <- fit$tau00
    tot <- vf + vv + vm + fit$sigma2
    data.frame(
      term = c("r2_f1", "r2_f2", "r2_f", "r2_v", "r2_m", "r2_fvm"),
      estimate = c(vf1 / tot, vf2 / tot, vf / tot, vv / tot, vm / tot, (vf + vv + vm) / tot),
      converged = rep(identical(opt$convergence, 0L), 6L),
      stringsAsFactors = FALSE
    )
  }), envir = baseenv())

  truth_fn <- eval(bquote(function(condition) {
    vf1 <- .(g10)^2
    vf2 <- .(g01)^2
    vf <- vf1 + vf2
    vv <- condition$tau11
    vm <- .(t00)
    tot <- vf + vv + vm + .(s2)
    c(
      r2_f1 = vf1 / tot,
      r2_f2 = vf2 / tot,
      r2_f = vf / tot,
      r2_v = vv / tot,
      r2_m = vm / tot,
      r2_fvm = (vf + vv + vm) / tot
    )
  }), envir = baseenv())

  custom_sim_spec(
    conditions = conds,
    generate = gen_fn,
    analyze = ana_fn,
    truth = truth_fn,
    reps = reps,
    alpha = alpha,
    seed = seed,
    packages = character(),
    metrics = metrics,
    model_label = "two-level multilevel model (Rights & Sterba, 2019 R-squared)",
    study_name = meta$study_name,
    research_question = meta$research_question,
    design_rationale = meta$design_rationale,
    metric_rationale = meta$metric_rationale,
    interpretation_plan = meta$interpretation_plan,
    readiness_mode = meta$readiness_mode
  )
}

build_location_scale_spec <- function(n_vals, beta_0 = 0.0, beta_1 = 0.50,
                                      gamma_0 = 0.0, gamma_1_vals = c(0.0, 0.40),
                                      reps = 100L, alpha = 0.05,
                                      seed = 20260608L, metrics = default_metrics("custom"),
                                      meta = list()) {
  b0 <- as.numeric(beta_0)[1L]
  b1 <- as.numeric(beta_1)[1L]
  g0 <- as.numeric(gamma_0)[1L]
  conds <- list(n = as.integer(n_vals), gamma_1 = as.numeric(gamma_1_vals))

  gen_fn <- eval(bquote(function(condition) {
    x <- stats::rnorm(condition$n)
    mu <- .(b0) + .(b1) * x
    sd_i <- exp(.(g0) + condition$gamma_1 * x)
    data.frame(y = stats::rnorm(condition$n, mean = mu, sd = sd_i), x = x)
  }), envir = baseenv())

  ana_fn <- eval(bquote(function(data, condition) {
    xv <- data$x; yv <- data$y
    nll <- function(par) {
      mu <- par[[1L]] + par[[2L]] * xv
      lsd <- pmax(-8, pmin(8, par[[3L]] + par[[4L]] * xv))
      z <- (yv - mu) * exp(-lsd)
      sum(lsd + 0.5 * z * z)
    }
    gr <- function(par) {
      mu <- par[[1L]] + par[[2L]] * xv
      lsd <- pmax(-8, pmin(8, par[[3L]] + par[[4L]] * xv))
      inv_sd <- exp(-lsd)
      z <- (yv - mu) * inv_sd
      d_mu <- -z * inv_sd
      d_ls <- 1 - z * z
      c(sum(d_mu), sum(d_mu * xv), sum(d_ls), sum(d_ls * xv))
    }
    ols <- stats::lm.fit(cbind(1, xv), yv)
    init <- c(ols$coefficients[[1L]], ols$coefficients[[2L]], log(max(stats::sd(ols$residuals), 1e-4)), 0)
    opt <- stats::optim(init, nll, gr = gr, method = "BFGS", hessian = TRUE)
    vcov_mat <- tryCatch(solve(opt$hessian), error = function(e) NULL)
    se <- if (!is.null(vcov_mat) && all(diag(vcov_mat) > 0)) sqrt(diag(vcov_mat)) else rep(NA_real_, 4L)
    data.frame(
      term = c("beta_0", "beta_1", "gamma_0", "gamma_1"),
      estimate = opt$par,
      std_error = se,
      converged = rep(identical(opt$convergence, 0L), 4L),
      stringsAsFactors = FALSE
    )
  }), envir = baseenv())

  truth_fn <- eval(bquote(function(condition) {
    c(beta_0 = .(b0), beta_1 = .(b1), gamma_0 = .(g0), gamma_1 = condition$gamma_1)
  }), envir = baseenv())

  custom_sim_spec(
    conditions = conds,
    generate = gen_fn,
    analyze = ana_fn,
    truth = truth_fn,
    reps = reps,
    alpha = alpha,
    seed = seed,
    packages = character(),
    metrics = metrics,
    model_label = "location-scale regression model",
    study_name = meta$study_name,
    research_question = meta$research_question,
    design_rationale = meta$design_rationale,
    metric_rationale = meta$metric_rationale,
    interpretation_plan = meta$interpretation_plan,
    readiness_mode = meta$readiness_mode
  )
}

build_ordinal_logistic_spec <- function(n_vals, beta_1 = 0.60, beta_2 = -0.30,
                                        threshold_patterns = c("symmetric", "skewed"),
                                        reps = 100L, alpha = 0.05,
                                        seed = 20260608L, metrics = default_metrics("custom"),
                                        meta = list()) {
  b1 <- as.numeric(beta_1)[1L]
  b2 <- as.numeric(beta_2)[1L]
  if (!length(threshold_patterns)) threshold_patterns <- c("symmetric", "skewed")
  conds <- list(n = as.integer(n_vals), thresholds = as.character(threshold_patterns))

  gen_fn <- eval(bquote(function(condition) {
    x1 <- stats::rnorm(condition$n)
    x2 <- stats::rnorm(condition$n)
    ystar <- .(b1) * x1 + .(b2) * x2 + stats::rlogis(condition$n)
    cuts <- if (identical(condition$thresholds, "symmetric")) {
      c(-1.0, 0.0, 1.0)
    } else {
      c(0.0, 0.8, 1.8)
    }
    y <- findInterval(ystar, cuts) + 1L
    data.frame(y = y, x1 = x1, x2 = x2)
  }), envir = baseenv())

  ana_fn <- eval(bquote(function(data, condition) {
    if (length(unique(data$y)) < 4L) {
      return(data.frame(
        term = c("beta_1", "beta_2"),
        estimate = c(NA_real_, NA_real_),
        std_error = c(NA_real_, NA_real_),
        converged = c(FALSE, FALSE),
        stringsAsFactors = FALSE
      ))
    }
    x1 <- data$x1; x2 <- data$x2; y <- data$y
    i1 <- y == 1L; i2 <- y == 2L; i3 <- y == 3L; i4 <- y == 4L
    nll <- function(par) {
      t1 <- par[[3L]]
      t2 <- t1 + exp(par[[4L]])
      t3 <- t2 + exp(par[[5L]])
      eta <- par[[1L]] * x1 + par[[2L]] * x2
      c1 <- stats::plogis(t1 - eta); c2 <- stats::plogis(t2 - eta); c3 <- stats::plogis(t3 - eta)
      p <- numeric(length(y))
      p[i1] <- c1[i1]; p[i2] <- c2[i2] - c1[i2]; p[i3] <- c3[i3] - c2[i3]; p[i4] <- 1 - c3[i4]
      -sum(log(pmax(p, 1e-15)))
    }
    gr <- function(par) {
      t1 <- par[[3L]]; e4 <- exp(par[[4L]]); e5 <- exp(par[[5L]])
      t2 <- t1 + e4; t3 <- t2 + e5
      eta <- par[[1L]] * x1 + par[[2L]] * x2
      c1 <- stats::plogis(t1 - eta); c2 <- stats::plogis(t2 - eta); c3 <- stats::plogis(t3 - eta)
      d1 <- c1 * (1 - c1); d2 <- c2 * (1 - c2); d3 <- c3 * (1 - c3)
      p <- numeric(length(y))
      p[i1] <- c1[i1]; p[i2] <- c2[i2] - c1[i2]; p[i3] <- c3[i3] - c2[i3]; p[i4] <- 1 - c3[i4]
      p <- pmax(p, 1e-15)
      d_eta <- numeric(length(y))
      d_eta[i1] <- d1[i1] / p[i1]; d_eta[i2] <- (d2[i2] - d1[i2]) / p[i2]
      d_eta[i3] <- (d3[i3] - d2[i3]) / p[i3]; d_eta[i4] <- -d3[i4] / p[i4]
      gt1 <- -sum(d1[i1] / p[i1]) + sum(d1[i2] / p[i2])
      gt2 <- -sum(d2[i2] / p[i2]) + sum(d2[i3] / p[i3])
      gt3 <- -sum(d3[i3] / p[i3]) + sum(d3[i4] / p[i4])
      c(sum(d_eta * x1), sum(d_eta * x2), gt1 + gt2 + gt3, e4 * (gt2 + gt3), e5 * gt3)
    }
    opt <- stats::optim(c(0, 0, -1, 0, 0), nll, gr = gr, method = "BFGS", hessian = TRUE)
    vcov_mat <- tryCatch(solve(opt$hessian), error = function(e) NULL)
    se <- if (!is.null(vcov_mat) && all(diag(vcov_mat)[1:2] > 0)) sqrt(diag(vcov_mat)[1:2]) else c(NA_real_, NA_real_)
    data.frame(
      term = c("beta_1", "beta_2"),
      estimate = opt$par[1:2],
      std_error = se,
      converged = rep(identical(opt$convergence, 0L), 2L),
      stringsAsFactors = FALSE
    )
  }), envir = baseenv())

  truth_fn <- eval(bquote(function(condition) {
    c(beta_1 = .(b1), beta_2 = .(b2))
  }), envir = baseenv())

  custom_sim_spec(
    conditions = conds,
    generate = gen_fn,
    analyze = ana_fn,
    truth = truth_fn,
    reps = reps,
    alpha = alpha,
    seed = seed,
    packages = character(),
    metrics = metrics,
    model_label = "proportional-odds ordinal logistic regression",
    study_name = meta$study_name,
    research_question = meta$research_question,
    design_rationale = meta$design_rationale,
    metric_rationale = meta$metric_rationale,
    interpretation_plan = meta$interpretation_plan,
    readiness_mode = meta$readiness_mode
  )
}

build_irt_models_spec <- function(n_vals,
                                  irt_models = c("1PL", "2PL", "3PL", "GRM"),
                                  n_items = 6L,
                                  a_vals = c(0.85, 1.05, 1.25, 1.45, 1.65, 1.85),
                                  b_vals = c(-1.4, -0.85, -0.3, 0.3, 0.85, 1.4),
                                  c_val = 0.20,
                                  d_val = 0.92,
                                  c_vals_cond = NULL,
                                  categories = 5L,
                                  reps = 40L,
                                  alpha = 0.05,
                                  seed = 20260608L,
                                  metrics = c("mean_estimate", "bias", "empirical_se", "rmse", "convergence_rate", "mean_runtime_sec"),
                                  meta = list()) {
  J <- max(3L, min(20L, as.integer(n_items)[1L]))
  K <- max(3L, min(7L, as.integer(categories)[1L]))
  a_vec <- as.numeric(a_vals)
  a_vec <- a_vec[is.finite(a_vec) & a_vec > 0]
  if (!length(a_vec)) a_vec <- c(0.85, 1.05, 1.25, 1.45, 1.65, 1.85)
  a_vec <- rep_len(a_vec, J)
  b_vec <- as.numeric(b_vals)
  b_vec <- b_vec[is.finite(b_vec)]
  if (!length(b_vec)) b_vec <- seq(-1.4, 1.4, length.out = J)
  b_vec <- rep_len(b_vec, J)
  c_base <- pmin(pmax(as.numeric(c_val)[1L], 0), 0.45)
  if (!is.finite(c_base)) c_base <- 0.20
  d_base <- pmin(pmax(as.numeric(d_val)[1L], c_base + 0.05), 1.0)
  if (!is.finite(d_base)) d_base <- 0.92
  all_irt <- c("1PL", "2PL", "3PL", "4PL", "GRM", "PCM", "RSM", "NRM", "MIRT", "NIRT")
  mods <- intersect(as.character(irt_models), all_irt)
  if (!length(mods)) mods <- "2PL"

  conds <- list(n = as.integer(n_vals), irt_model = mods)
  if (!is.null(c_vals_cond) && length(c_vals_cond) >= 1L && any(mods %in% c("3PL", "4PL"))) {
    conds$guessing_c <- pmin(pmax(as.numeric(c_vals_cond), 0), 0.45)
  }

  preset_ana <- custom_model_preset("irt_models")$spec$analyze

  gen_fn <- eval(bquote(function(condition) {
    n <- as.integer(condition$n)
    mod <- as.character(condition$irt_model)
    J <- .(J)
    K <- .(K)
    a_base <- .(a_vec)
    b_base <- .(b_vec)
    c_in <- if ("guessing_c" %in% names(condition)) as.numeric(condition$guessing_c) else .(c_base)
    d_in <- .(d_base)

    if (identical(mod, "MIRT")) {
      angles <- seq(pi / 15, pi / 2 - pi / 15, length.out = J)
      a1 <- a_base * cos(angles)
      a2 <- a_base * sin(angles)
      d_int <- -a_base * b_base
      th1 <- stats::rnorm(n)
      th2 <- stats::rnorm(n)
      Y <- matrix(0L, nrow = n, ncol = J)
      for (j in seq_len(J)) {
        pj <- stats::plogis(a1[[j]] * th1 + a2[[j]] * th2 + d_int[[j]])
        Y[, j] <- as.integer(stats::runif(n) < pj)
      }
      colnames(Y) <- paste0("y", seq_len(J))
      return(list(Y = Y, theta = cbind(th1, th2), model = mod, categories = 2L, a_true = a_base, b_true = b_base, c_true = rep(0, J), d_true = rep(1, J)))
    }

    theta <- stats::rnorm(n)
    if (mod %in% c("GRM", "PCM", "RSM", "NRM")) {
      offs <- seq(-1.35, 1.35, length.out = K - 1L)
      Y <- matrix(0L, nrow = n, ncol = J)
      if (identical(mod, "GRM")) {
        for (j in seq_len(J)) {
          u <- stats::runif(n)
          score <- rep(1L, n)
          for (k in seq_len(K - 1L)) {
            pk <- stats::plogis(a_base[[j]] * (theta - (b_base[[j]] + offs[[k]])))
            score <- score + as.integer(u < pk)
          }
          Y[, j] <- score
        }
        a_ret <- a_base
      } else if (mod %in% c("PCM", "RSM")) {
        a_use <- rep(a_base[[1L]], J)
        spread_j <- if (identical(mod, "PCM")) seq(0.70, 1.30, length.out = J) else rep(1, J)
        for (j in seq_len(J)) {
          steps_j <- b_base[[j]] + spread_j[[j]] * offs
          eta <- matrix(0, nrow = n, ncol = K)
          for (m in seq_len(K - 1L)) eta[, m + 1L] <- eta[, m] + a_use[[j]] * (theta - steps_j[[m]])
          eta <- eta - apply(eta, 1L, max)
          ep <- exp(eta); pr <- ep / rowSums(ep)
          u <- stats::runif(n); cp <- t(apply(pr, 1L, cumsum))
          Y[, j] <- rowSums(cp < u) + 1L
        }
        a_ret <- a_use
      } else {
        s_k <- seq(-1, 1, length.out = K)
        mid_b <- 0.35 * (1 - s_k^2); mid_b <- mid_b - mean(mid_b)
        for (j in seq_len(J)) {
          ajk <- a_base[[j]] * s_k
          cjk <- -ajk * b_base[[j]] + mid_b
          eta <- outer(theta, ajk, "*") + matrix(cjk, nrow = n, ncol = K, byrow = TRUE)
          eta <- eta - apply(eta, 1L, max)
          ep <- exp(eta); pr <- ep / rowSums(ep)
          u <- stats::runif(n); cp <- t(apply(pr, 1L, cumsum))
          Y[, j] <- rowSums(cp < u) + 1L
        }
        a_ret <- a_base
      }
      colnames(Y) <- paste0("y", seq_len(J))
      return(list(Y = Y, theta = theta, model = mod, categories = K, a_true = a_ret, b_true = b_base, c_true = rep(0, J), d_true = rep(1, J)))
    }

    a_use <- if (identical(mod, "1PL")) rep(a_base[[1L]], J) else a_base
    c_use <- if (mod %in% c("3PL", "4PL")) rep(c_in, J) else rep(0, J)
    d_use <- if (identical(mod, "4PL")) rep(d_in, J) else rep(1, J)
    Y <- matrix(0L, nrow = n, ncol = J)
    for (j in seq_len(J)) {
      pj <- c_use[[j]] + (d_use[[j]] - c_use[[j]]) * stats::plogis(a_use[[j]] * (theta - b_base[[j]]))
      if (identical(mod, "NIRT") && j == 1L) {
        pj <- pmin(pmax(pj - 0.18 * exp(-((theta - 1.9)^2) / 0.65), 0.02), 0.98)
      }
      Y[, j] <- as.integer(stats::runif(n) < pj)
    }
    colnames(Y) <- paste0("y", seq_len(J))
    list(Y = Y, theta = theta, model = mod, categories = 2L, a_true = a_use, b_true = b_base, c_true = c_use, d_true = d_use)
  }), envir = baseenv())

  truth_fn <- eval(bquote(function(condition) {
    mod <- as.character(condition$irt_model)
    J <- .(J)
    K <- .(K)
    a_base <- .(a_vec)
    b_base <- .(b_vec)
    c_in <- if ("guessing_c" %in% names(condition)) as.numeric(condition$guessing_c) else .(c_base)
    d_in <- .(d_base)
    a_use <- if (mod %in% c("1PL", "PCM", "RSM")) rep(a_base[[1L]], J) else a_base
    c_use <- if (mod %in% c("3PL", "4PL")) rep(c_in, J) else rep(0, J)
    d_use <- if (identical(mod, "4PL")) rep(d_in, J) else rep(1, J)
    info_t <- mcsimr::irt_information_summary(model = mod, a = a_use, b = b_base, c = c_use, d = d_use, categories = K)
    mean_sem_t <- if (identical(mod, "MIRT")) mean(info_t$mirt$sem_2d) else mean(info_t$sem[abs(info_t$theta) <= 2])
    out <- c(
      mean_a = mean(a_use),
      mean_b = mean(b_base),
      marginal_reliability = info_t$marginal_reliability,
      mean_sem = mean_sem_t,
      theta_rmse = 0
    )
    if (identical(mod, "3PL")) {
      out <- c(out[1:2], mean_c = mean(c_use), out[3:5])
    } else if (identical(mod, "4PL")) {
      out <- c(out[1:2], mean_c = mean(c_use), mean_d = mean(d_use), out[3:5])
    }
    out
  }), envir = baseenv())

  custom_sim_spec(
    conditions = conds,
    generate = gen_fn,
    analyze = preset_ana,
    truth = truth_fn,
    reps = reps,
    alpha = alpha,
    seed = seed,
    packages = character(),
    metrics = metrics,
    model_label = "IRT Suite (1PL-4PL, GRM, PCM, RSM, NRM, MIRT, NIRT) MML recovery",
    study_name = meta$study_name,
    research_question = meta$research_question,
    design_rationale = meta$design_rationale,
    metric_rationale = meta$metric_rationale,
    interpretation_plan = meta$interpretation_plan,
    readiness_mode = meta$readiness_mode
  )
}

# ---- Conceptual model visualizers for non-SEM / non-IRT families ----

plot_mlm_r2_visual <- function(gamma10 = 0.50, gamma01 = 0.40, tau00 = 0.40, tau11 = 0.15, sigma2 = 1.0) {
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  var_f1 <- gamma10^2
  var_f2 <- gamma01^2
  var_v <- tau11
  var_m <- tau00
  tot <- var_f1 + var_f2 + var_v + var_m + sigma2
  props <- c(f1 = var_f1, f2 = var_f2, v = var_v, m = var_m, resid = sigma2) / tot

  graphics::par(mfrow = c(1L, 2L), mar = c(4.0, 2.2, 3.2, 1.4))
  # Panel 1: Two-level nested cluster diagram
  graphics::plot(c(0, 1), c(0, 1), type = "n", axes = FALSE, xlab = "", ylab = "", main = "Two-Level Nesting", cex.main = 0.92)
  cx <- c(0.20, 0.50, 0.80)
  for (i in seq_along(cx)) {
    graphics::rect(cx[i] - 0.12, 0.68, cx[i] + 0.12, 0.88, col = "#FBF3F4", border = "#8A1120", lwd = 1.8)
    graphics::text(cx[i], 0.78, labels = paste0("Cluster ", i, "\n(u0, u1)"), cex = 0.72, font = 2, col = "#5F0A15")
    ox <- cx[i] + c(-0.07, 0, 0.07)
    for (j in seq_along(ox)) {
      graphics::arrows(cx[i], 0.67, ox[j], 0.37, length = 0.055, angle = 22, col = "#1D4E89", lwd = 1.2)
      graphics::rect(ox[j] - 0.028, 0.25, ox[j] + 0.028, 0.36, col = "#FFFFFF", border = "#1D4E89", lwd = 1.3)
      graphics::text(ox[j], 0.305, labels = paste0("y", j), cex = 0.62, col = "#161922")
    }
  }
  graphics::text(0.5, 0.96, labels = paste0("Level-2: gamma_01 = ", gamma01, ", tau_00 = ", tau00, ", tau_11 = ", tau11), cex = 0.72, col = "#4A5264")
  graphics::text(0.5, 0.10, labels = paste0("Level-1: gamma_10 = ", gamma10, ", sigma^2 = ", sigma2), cex = 0.72, col = "#4A5264")

  # Panel 2: Exact Rights & Sterba (2019) variance decomposition bar
  cols <- c("#8A1120", "#1D4E89", "#B7791F", "#2F855A", "#CBD5E1")
  graphics::barplot(
    as.matrix(props),
    col = cols, border = "#FFFFFF", ylim = c(0, 1.05),
    ylab = "Proportion of Total Outcome Variance",
    main = "Rights & Sterba R2",
    cex.main = 0.92,
    names.arg = "Population Total"
  )
  graphics::legend(
    "topright",
    legend = c(
      sprintf("f1 L1 fixed (%.2f)", props["f1"]),
      sprintf("f2 L2 fixed (%.2f)", props["f2"]),
      sprintf("v rand slope (%.2f)", props["v"]),
      sprintf("m rand int (%.2f)", props["m"]),
      sprintf("L1 resid (%.2f)", props["resid"])
    ),
    fill = cols, bty = "n", cex = 0.72
  )
}

plot_location_scale_visual <- function(beta0 = 0, beta1 = 0.50, gamma0 = 0, gamma1 = 0.40) {
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  x <- seq(-2.5, 2.5, length.out = 200L)
  mu <- beta0 + beta1 * x
  sd_x <- exp(gamma0 + gamma1 * x)
  lo2 <- mu - 2 * sd_x
  hi2 <- mu + 2 * sd_x
  lo1 <- mu - sd_x
  hi1 <- mu + sd_x

  graphics::par(mar = c(4.4, 4.6, 3.8, 1.5))
  graphics::plot(
    range(x), range(c(lo2, hi2)), type = "n",
    xlab = "Predictor X",
    ylab = "Outcome Y (Mean & Conditional Spread)",
    main = "Location-Scale Conditional Distribution Fan"
  )
  graphics::grid(col = "#D6DBE5", lty = 3)
  graphics::polygon(c(x, rev(x)), c(lo2, rev(hi2)), col = grDevices::adjustcolor("#1D4E89", 0.14), border = NA)
  graphics::polygon(c(x, rev(x)), c(lo1, rev(hi1)), col = grDevices::adjustcolor("#1D4E89", 0.28), border = NA)
  graphics::lines(x, mu, col = "#8A1120", lwd = 2.6)
  graphics::mtext(
    sprintf("Location: E[Y|X] = %.2f + %.2f X   |   Scale: SD(Y|X) = exp(%.2f + %.2f X)", beta0, beta1, gamma0, gamma1),
    side = 3, line = 0.25, cex = 0.80, col = "#4A5264"
  )
  graphics::legend(
    "topleft",
    legend = c("Conditional Mean (Location)", "+/- 1 SD Band (Scale)", "+/- 2 SD Band (Scale)"),
    col = c("#8A1120", grDevices::adjustcolor("#1D4E89", 0.5), grDevices::adjustcolor("#1D4E89", 0.2)),
    lwd = c(2.6, 8, 8), bty = "n", cex = 0.82
  )
}

plot_ordinal_logistic_visual <- function(beta1 = 0.60, threshold_profile = "symmetric") {
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  x <- seq(-3, 3, length.out = 200L)
  cuts <- if (identical(threshold_profile, "skewed")) c(0.0, 0.8, 1.8) else c(-1.0, 0.0, 1.0)
  p1 <- stats::plogis(cuts[1L] - beta1 * x)
  p2 <- stats::plogis(cuts[2L] - beta1 * x) - p1
  p3 <- stats::plogis(cuts[3L] - beta1 * x) - stats::plogis(cuts[2L] - beta1 * x)
  p4 <- 1 - stats::plogis(cuts[3L] - beta1 * x)

  cols <- c("#8A1120", "#1D4E89", "#2F855A", "#B7791F")
  graphics::par(mar = c(4.4, 4.6, 3.8, 1.5))
  graphics::plot(
    range(x), c(0, 1), type = "n",
    xlab = "Predictor x1 (holding x2 = 0)",
    ylab = "Category Probability P(Y = k | x1)",
    main = paste0("Proportional-Odds Category Curves (", threshold_profile, " thresholds)")
  )
  graphics::grid(col = "#D6DBE5", lty = 3)
  graphics::lines(x, p1, col = cols[1L], lwd = 2.3)
  graphics::lines(x, p2, col = cols[2L], lwd = 2.3)
  graphics::lines(x, p3, col = cols[3L], lwd = 2.3)
  graphics::lines(x, p4, col = cols[4L], lwd = 2.3)
  graphics::mtext(
    sprintf("Slope beta_1 = %.2f   |   Thresholds = (%s)", beta1, paste(cuts, collapse = ", ")),
    side = 3, line = 0.25, cex = 0.80, col = "#4A5264"
  )
  graphics::legend(
    "topright",
    legend = paste("Category", 1:4),
    col = cols, lwd = 2.3, bty = "n", cex = 0.82
  )
}

plot_mixture_visual <- function(minority_prop = 0.10, effect_size = 1.5, resid_var = 0.51,
                                condition_code = NULL, paper_mode = TRUE) {
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  tbl <- harris_mccoach_condition_table()
  if (isTRUE(paper_mode) && !is.null(condition_code) && condition_code %in% names(tbl)) {
    cfg <- tbl[[condition_code]]
    p1 <- 0.10
    p0 <- 0.90
    es <- cfg$n_m
    sd1 <- sqrt(cfg$n_v)
    rv <- cfg$n_rv
    prof_vals <- c(N = cfg$n_m, C = cfg$c_m, E = cfg$eao_m, A = cfg$eao_m, O = cfg$eao_m, `A2 shift` = cfg$a2, `C2 shift` = cfg$c2)
    ttl_left <- sprintf("%s (%d vars)", condition_code, 5L * cfg$n_ind)
  } else {
    p1 <- pmin(pmax(as.numeric(minority_prop)[1L], 0.05), 0.50)
    p0 <- 1 - p1
    es <- max(0.1, as.numeric(effect_size)[1L])
    rv <- as.numeric(resid_var)[1L]
    sd1 <- if (rv < 0.35) sqrt(0.5) else 1.0
    c_sh <- if (es >= 1.25) -1.0 else -0.25 * es / 0.5
    eao_sh <- if (es >= 1.25) -0.50 else -0.10 * es / 0.5
    ind_sh <- if (es >= 1.25) 1.0 else 0.50
    prof_vals <- c(N = es, C = c_sh, E = eao_sh, A = eao_sh, O = eao_sh, `A2 shift` = ind_sh, `C2 shift` = -ind_sh)
    ttl_left <- "Custom Big Five Profile"
  }

  graphics::par(mfrow = c(1L, 2L), mar = c(4.8, 3.8, 3.4, 0.9))
  # Panel 1: Exact Big Five factor mean & A2/C2 indicator shifts
  bar_cols <- ifelse(prof_vals >= 0, "#C92438", "#1D4E89")
  ylim_p <- range(c(prof_vals, -1.2, 1.6)) * 1.18
  bp <- graphics::barplot(
    prof_vals,
    col = bar_cols, border = NA, ylim = ylim_p,
    ylab = "Minority Mean / Shift (SD)",
    main = ttl_left, las = 2, cex.names = 0.78, cex.main = 0.88
  )
  graphics::abline(h = 0, col = "#475569", lwd = 1.2)
  graphics::grid(nx = NA, ny = NULL, col = "#D6DBE5", lty = 3)
  graphics::text(
    bp,
    prof_vals + ifelse(prof_vals >= 0, 0.14, -0.16),
    labels = sprintf("%+.2f", prof_vals),
    cex = 0.68, col = "#161922", font = 2
  )

  # Panel 2: Weighted 90%/10% Neuroticism mixture overlap
  x <- seq(-3.5, es + 3.5, length.out = 260L)
  d0 <- p0 * stats::dnorm(x, mean = 0, sd = 1)
  d1 <- p1 * stats::dnorm(x, mean = es, sd = sd1)
  dtot <- d0 + d1
  graphics::plot(
    range(x), c(0, max(dtot) * 1.38), type = "n",
    xlab = "Neuroticism Factor (N)",
    ylab = "Weighted Density",
    main = "90/10 Mixture Overlap",
    cex.main = 0.88
  )
  graphics::grid(col = "#D6DBE5", lty = 3)
  graphics::polygon(c(x, rev(x)), c(d0, rep(0, length(x))), col = grDevices::adjustcolor("#1D4E89", 0.25), border = "#1D4E89", lwd = 1.8)
  graphics::polygon(c(x, rev(x)), c(d1, rep(0, length(x))), col = grDevices::adjustcolor("#C92438", 0.35), border = "#C92438", lwd = 2.0)
  graphics::lines(x, dtot, col = "#161922", lwd = 1.8, lty = 2)
  graphics::mtext(
    sprintf("N var = %.2f | resid = %.2f | %.0f/%.0f%%", sd1^2, rv, 100 * p0, 100 * p1),
    side = 3, line = 0.2, cex = 0.68, col = "#4A5264"
  )
  graphics::legend(
    "topright",
    legend = c(sprintf("Maj (%.0f%%)", 100 * p0), sprintf("Min (%.0f%%)", 100 * p1), "Combined"),
    col = c("#1D4E89", "#C92438", "#161922"),
    lwd = c(1.8, 2.0, 1.8), lty = c(1, 1, 2), bty = "n", cex = 0.68
  )
}

# ---- Formatting helpers ----

apa_table_ui <- function(apa) {
  tab <- apa$table
  header <- tags$tr(lapply(names(tab), tags$th))
  rows <- lapply(seq_len(nrow(tab)), function(i) {
    tags$tr(lapply(tab[i, , drop = TRUE], tags$td))
  })
  caption_lines <- strsplit(as.character(apa$caption)[1L], "\n", fixed = TRUE)[[1L]]
  caption_lines <- caption_lines[nzchar(trimws(caption_lines))]
  caption_node <- if (length(caption_lines) >= 2L) {
    tags$caption(
      caption_lines[[1L]],
      tags$br(),
      tags$span(
        style = "font-weight: normal; font-style: italic;",
        paste(caption_lines[-1L], collapse = " ")
      )
    )
  } else if (length(caption_lines) == 1L) {
    tags$caption(caption_lines[[1L]])
  } else {
    NULL
  }
  tagList(
    tags$table(
      class = "apa-table",
      caption_node,
      tags$thead(header),
      tags$tbody(rows)
    ),
    tags$div(class = "apa-note", "Note. Values are rounded for display; downloadable files retain full precision.")
  )
}

build_timing_summary_table <- function(st) {
  if (is.null(st) || !is.data.frame(st$raw_results) || !nrow(st$raw_results)) {
    return(data.frame(Message = "No timing measurements available yet.", stringsAsFactors = FALSE))
  }
  raw <- st$raw_results
  if (!("runtime_sec" %in% names(raw)) || !any(is.finite(raw$runtime_sec))) {
    return(data.frame(Message = "No per-replication timing recorded for this study.", stringsAsFactors = FALSE))
  }
  # Deduplicate to 1 row per (condition_id, rep_id) so multi-parameter models never inflate counts/totals
  key <- paste(raw$condition_id, raw$rep_id, sep = "|")
  rep_rows <- raw[!duplicated(key), , drop = FALSE]
  grid <- simulation_condition_grid(st$spec)
  cond_cols <- setdiff(names(grid), c("condition_id", "parameter_conditions"))
  varying <- cond_cols[vapply(cond_cols, function(cl) length(unique(grid[[cl]])) > 1L, logical(1L))]
  show_cols <- unique(c(intersect(c("fitted_model", "method", "irt_model", "estimator", "n"), names(grid)), varying))
  rows <- lapply(grid$condition_id, function(cid) {
    sub_r <- rep_rows[rep_rows$condition_id == cid, , drop = FALSE]
    rt <- sub_r$runtime_sec[is.finite(sub_r$runtime_sec)]
    g_row <- grid[grid$condition_id == cid, show_cols, drop = FALSE]
    out_r <- cbind(
      data.frame(Condition = cid, stringsAsFactors = FALSE),
      g_row,
      data.frame(
        Reps = nrow(sub_r),
        `Mean / rep (s)` = if (length(rt)) round(mean(rt), 4) else NA_real_,
        `Total time (s)` = if (length(rt)) round(sum(rt), 3) else NA_real_,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    )
    out_r
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# ---- Dedicated Classification & Confusion Matrix Summary + Visuals ----

is_classification_study <- function(st) {
  if (is.null(st) || is.null(st$summary) || !nrow(st$summary)) return(FALSE)
  terms <- unique(as.character(st$summary$term))
  all(c("accuracy", "ppv", "sensitivity", "specificity") %in% terms)
}

classification_summary_table <- function(st) {
  sm <- st$summary
  if (is.null(sm) || !nrow(sm)) return(data.frame())
  # Group by all condition columns except method/term/metrics
  cond_cols <- intersect(
    c("condition_code", "n", "effect_size", "resid_var"),
    names(sm)
  )
  has_method <- "method" %in% names(sm)
  grp_cols <- c(cond_cols, if (has_method) "method" else character())
  if (!length(grp_cols)) grp_cols <- "condition_id"

  key <- do.call(paste, c(lapply(grp_cols, function(cl) as.character(sm[[cl]])), sep = "||"))
  uk <- unique(key)
  sup_methods <- c("Classification_Tree", "Conditional_Inference_Tree", "Evolutionary_Tree")

  rows <- lapply(uk, function(k) {
    sub <- sm[key == k, , drop = FALSE]
    get_m <- function(tm) {
      idx <- which(sub$term == tm)
      if (!length(idx)) return(NA_real_)
      as.numeric(sub$mean_estimate[idx[1L]])
    }
    acc <- get_m("accuracy")
    ppv <- get_m("ppv")
    sens <- get_m("sensitivity")
    spec <- get_m("specificity")
    rt <- get_m("runtime_sec")
    if (!is.finite(rt) && "mean_runtime_sec" %in% names(sub)) {
      rt <- suppressWarnings(mean(sub$mean_runtime_sec, na.rm = TRUE))
    }
    meth <- if (has_method) as.character(sub$method[1L]) else "Model"
    n_tot <- if ("n" %in% names(sub) && is.finite(sub$n[1L])) as.integer(sub$n[1L]) else 1000L
    n_eval <- if (meth %in% sup_methods) max(1L, n_tot - as.integer(floor(0.70 * n_tot))) else n_tot
    # Infer true minority prevalence pi from accuracy = pi*sens + (1-pi)*spec (fallback 0.10)
    pi_hat <- if (is.finite(acc) && is.finite(sens) && is.finite(spec) && abs(sens - spec) > 0.02) {
      pmin(pmax((acc - spec) / (sens - spec), 0.01), 0.99)
    } else {
      0.10
    }
    n_pos <- max(1L, as.integer(round(n_eval * pi_hat)))
    n_neg <- max(1L, n_eval - n_pos)
    tp <- if (is.finite(sens)) as.integer(round(n_pos * sens)) else NA_integer_
    fn <- if (is.finite(tp)) n_pos - tp else NA_integer_
    tn <- if (is.finite(spec)) as.integer(round(n_neg * spec)) else NA_integer_
    fp <- if (is.finite(tn)) n_neg - tn else NA_integer_
    f1 <- if (is.finite(ppv) && is.finite(sens) && (ppv + sens) > 0) 2 * ppv * sens / (ppv + sens) else 0
    bal_acc <- if (is.finite(sens) && is.finite(spec)) 0.5 * (sens + spec) else NA_real_

    cond_lbl <- if ("condition_code" %in% names(sub)) {
      paste0(sub$condition_code[1L], " (N = ", format(n_tot, big.mark = ",", trim = TRUE), ")")
    } else {
      parts <- vapply(cond_cols, function(cl) paste0(cl, "=", sub[[cl]][1L]), character(1L))
      if (length(parts)) paste(parts, collapse = ", ") else paste0("Condition ", sub$condition_id[1L])
    }

    data.frame(
      Condition = cond_lbl,
      Method = meth,
      `Eval N` = n_eval,
      TP = tp,
      FP = fp,
      FN = fn,
      TN = tn,
      Accuracy = round(acc, 3),
      PPV = round(ppv, 3),
      Sensitivity = round(sens, 3),
      Specificity = round(spec, 3),
      F1 = round(f1, 3),
      `Bal. Acc` = round(bal_acc, 3),
      `Runtime (s)` = if (is.finite(rt)) round(rt, 3) else NA_real_,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

plot_confusion_matrices_grid <- function(st, condition_filter = NULL) {
  tbl <- classification_summary_table(st)
  if (!nrow(tbl)) return(invisible(NULL))
  if (is.null(condition_filter) || !(condition_filter %in% tbl$Condition)) {
    condition_filter <- tbl$Condition[[1L]]
  }
  sub <- tbl[tbl$Condition == condition_filter, , drop = FALSE]
  m <- nrow(sub)
  ncol_g <- if (m <= 2L) m else if (m <= 4L) 2L else if (m <= 6L) 3L else 4L
  nrow_g <- as.integer(ceiling(m / ncol_g))

  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  graphics::par(mfrow = c(nrow_g, ncol_g), mar = c(2.6, 3.8, 4.2, 1.0), oma = c(0.4, 0.4, 2.2, 0.4))

  for (i in seq_len(m)) {
    r <- sub[i, , drop = FALSE]
    tp <- as.numeric(r$TP); fp <- as.numeric(r$FP)
    fn <- as.numeric(r$FN); tn <- as.numeric(r$TN)
    n_neg <- max(1, tn + fp)
    n_pos <- max(1, tp + fn)
    # 2x2 matrix: rows = True (Minority top, Majority bottom), cols = Predicted (Majority left, Minority right)
    # Cells: [x=1,y=2]=FN, [x=2,y=2]=TP, [x=1,y=1]=TN, [x=2,y=1]=FP
    rates <- c(tn / n_neg, fp / n_neg, fn / n_pos, tp / n_pos)
    counts <- c(tn, fp, fn, tp)
    lbls <- c("TN", "FP", "FN", "TP")
    xs <- c(1, 2, 1, 2)
    ys <- c(1, 1, 2, 2)
    # Green/teal tint on correct diagonal (TN, TP), rose/crimson tint on errors (FP, FN)
    is_diag <- c(TRUE, FALSE, FALSE, TRUE)

    graphics::plot(
      c(0.5, 2.5), c(0.5, 2.5), type = "n", axes = FALSE, xlab = "", ylab = "", main = ""
    )
    graphics::title(main = gsub("_", " ", r$Method), cex.main = 0.88, line = 2.1)
    for (k in 1:4) {
      intensity <- min(0.88, max(0.08, rates[k]))
      fill_col <- if (is_diag[k]) {
        grDevices::rgb(1 - 0.80 * intensity, 1 - 0.36 * intensity, 1 - 0.50 * intensity)
      } else {
        grDevices::rgb(1 - 0.12 * intensity, 1 - 0.72 * intensity, 1 - 0.70 * intensity)
      }
      txt_col <- if (intensity > 0.58) "#FFFFFF" else "#161922"
      graphics::rect(xs[k] - 0.48, ys[k] - 0.48, xs[k] + 0.48, ys[k] + 0.48, col = fill_col, border = "#94A3B8", lwd = 1.1)
      graphics::text(
        xs[k], ys[k],
        labels = sprintf("%s\n%s\n(%.1f%%)", lbls[k], format(counts[k], big.mark = ",", trim = TRUE), 100 * rates[k]),
        col = txt_col, font = 2, cex = 0.78
      )
    }
    graphics::axis(1, at = c(1, 2), labels = c("Pred Maj", "Pred Min"), tick = FALSE, line = -0.7, cex.axis = 0.75)
    graphics::axis(2, at = c(1, 2), labels = c("True Maj", "True Min"), tick = FALSE, las = 1, line = -0.5, cex.axis = 0.75)
    graphics::mtext(
      sprintf("Acc %.2f | PPV %.2f\nSens %.2f | Spec %.2f", r$Accuracy, r$PPV, r$Sensitivity, r$Specificity),
      side = 3, line = 0.15, cex = 0.68, col = "#4A5264"
    )
  }
  graphics::mtext(paste0("2x2 Confusion Matrices by Classifier - ", condition_filter), outer = TRUE, cex = 1.05, font = 2, line = 0.5)
  invisible(sub)
}

plot_classification_profile <- function(st, condition_filter = NULL) {
  tbl <- classification_summary_table(st)
  if (!nrow(tbl)) return(invisible(NULL))
  if (is.null(condition_filter) || !(condition_filter %in% tbl$Condition)) {
    condition_filter <- tbl$Condition[[1L]]
  }
  sub <- tbl[tbl$Condition == condition_filter, , drop = FALSE]
  # Order methods by F1 / PPV descending for instant readability
  ord <- order(sub$PPV, sub$Sensitivity, decreasing = FALSE)
  sub <- sub[ord, , drop = FALSE]
  m <- nrow(sub)
  lbls <- gsub("_", " ", sub$Method)

  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  left_mar <- max(10.5, min(16.5, max(nchar(lbls)) * 0.48 + 1.4))
  graphics::par(mar = c(4.2, left_mar, 4.2, 1.8))

  ys <- seq_len(m)
  graphics::plot(
    c(0, 1.04), c(0.4, m + 0.6), type = "n", axes = FALSE,
    xlab = "Classification Performance (0.00 to 1.00)", ylab = "",
    main = paste0("Classification Metrics - ", condition_filter),
    cex.main = 0.94
  )
  graphics::abline(v = seq(0, 1, by = 0.2), col = "#E2E8F0", lty = 3)
  graphics::abline(h = ys, col = "#F1F5F9", lty = 1)
  graphics::axis(1, at = seq(0, 1, by = 0.2), labels = paste0(seq(0, 100, by = 20), "%"), cex.axis = 0.86)
  graphics::axis(2, at = ys, labels = lbls, las = 1, tick = FALSE, cex.axis = 0.86)

  offs <- c(0.21, 0.07, -0.07, -0.21)
  cols <- c("#334155", "#8A1120", "#1D4E89", "#2F855A")
  pchs <- c(15, 19, 17, 18)
  mets <- c("Accuracy", "PPV", "Sensitivity", "Specificity")

  for (j in seq_along(mets)) {
    vals <- as.numeric(sub[[mets[j]]])
    yj <- ys + offs[j]
    graphics::segments(0, yj, vals, yj, col = grDevices::adjustcolor(cols[j], 0.45), lwd = 2.4)
    graphics::points(vals, yj, pch = pchs[j], col = cols[j], cex = 1.25)
  }
  graphics::legend(
    "top", inset = c(0, -0.10), xpd = TRUE, horiz = TRUE, bty = "n",
    legend = c("Accuracy", "PPV (Minority)", "Sensitivity", "Specificity"),
    col = cols, pch = pchs, pt.cex = 1.2, lwd = 2, cex = 0.84
  )
  invisible(sub)
}
