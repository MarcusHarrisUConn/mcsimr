#' Inspect and install optional CRAN packages used across the mcsimr suite
#'
#' `mcsimr` keeps its core dependencies minimal so every built-in simulation
#' runs out of the box. Several workflows (the interactive Shiny workbench,
#' paper-faithful classification engines for Harris & McCoach (2025), Quarto
#' project export, and optional external modeling packages) can leverage
#' additional CRAN packages when installed.
#'
#' `mcsimr_optional_packages()` reports which optional CRAN packages are
#' installed on the current machine and what each package provides.
#' `install_mcsimr_extras()` installs only the missing packages from a vetted
#' allowlist of optional CRAN packages when explicitly called by the user.
#'
#' @param group Optional package group to inspect or install: `"all"` (default),
#'   `"workbench"` (`shiny`, `bslib`), `"classification"` (`rpart`, `partykit`,
#'   `evtree`, `fastcluster`, `mclust`), `"reporting"` (`knitr`, `rmarkdown`,
#'   `quarto`, `targets`), or `"modeling"` (`lme4`, `mirt`, `ordinal`).
#' @param packages Optional character vector of specific package names from
#'   `mcsimr_optional_packages("all")$package` to install. When supplied,
#'   overrides `group`.
#' @param repos CRAN repository URL(s) passed to [utils::install.packages()].
#'   Defaults to `getOption("repos")` (falling back to
#'   `"https://cloud.r-project.org"` if unset or `"@CRAN@"`).
#' @param quiet Logical; passed to [utils::install.packages()].
#' @param ... Additional arguments passed to [utils::install.packages()].
#'
#' @return `mcsimr_optional_packages()` returns a data frame with columns
#'   `package`, `group`, `installed`, `version`, and `purpose`.
#'
#'   `install_mcsimr_extras()` invisibly returns the updated data frame from
#'   `mcsimr_optional_packages()`.
#'
#' @examples
#' mcsimr_optional_packages("classification")
#'
#' if (interactive()) {
#'   install_mcsimr_extras("classification")
#' }
#' @export
mcsimr_optional_packages <- function(group = c("all", "workbench", "classification", "reporting", "modeling")) {
  group <- match.arg(group)
  tbl <- data.frame(
    package = c(
      "shiny", "bslib",
      "rpart", "partykit", "evtree", "fastcluster", "mclust",
      "knitr", "rmarkdown", "quarto", "targets",
      "lme4", "mirt", "ordinal"
    ),
    group = c(
      "workbench", "workbench",
      "classification", "classification", "classification", "classification", "classification",
      "reporting", "reporting", "reporting", "reporting",
      "modeling", "modeling", "modeling"
    ),
    purpose = c(
      "Interactive 5-step Monte Carlo Simulation Workbench UI",
      "Modern Bootstrap 5 Light/Dark theme and responsive cards for the workbench",
      "Weighted CART classification trees with cross-validated pruning (Harris & McCoach, 2025)",
      "Conditional inference trees via partykit::ctree() (Harris & McCoach, 2025)",
      "Globally optimal evolutionary classification trees via evtree::evtree() (replaces subsampled fallback)",
      "Exact O(N)-memory Ward/complete hierarchical clustering at N = 100,000 (replaces micro-cluster fallback)",
      "Gaussian finite mixture modeling for custom latent profile / mixture studies",
      "Dynamic report knitting and vignette generation",
      "PDF/HTML/Word rendering for vignettes and study reports",
      "Self-contained Quarto publication project export (export_quarto_project())",
      "Pipeline orchestration for large sharded HPC simulation workflows",
      "Mixed-effects / multilevel modeling in custom R simulation studies",
      "Multidimensional and polytomous IRT estimation in custom R simulation studies",
      "Cumulative link / ordinal regression models in custom R simulation studies"
    ),
    stringsAsFactors = FALSE
  )
  if (!identical(group, "all")) {
    tbl <- tbl[tbl$group == group, , drop = FALSE]
  }
  tbl$installed <- vapply(tbl$package, requireNamespace, logical(1L), quietly = TRUE)
  tbl$version <- vapply(seq_len(nrow(tbl)), function(i) {
    if (!tbl$installed[[i]]) return(NA_character_)
    tryCatch(as.character(utils::packageVersion(tbl$package[[i]])), error = function(e) NA_character_)
  }, character(1L))
  rownames(tbl) <- NULL
  tbl[, c("package", "group", "installed", "version", "purpose"), drop = FALSE]
}

#' @rdname mcsimr_optional_packages
#' @export
install_mcsimr_extras <- function(group = c("all", "workbench", "classification", "reporting", "modeling"),
                                  packages = NULL,
                                  repos = getOption("repos"),
                                  quiet = FALSE,
                                  ...) {
  all_tbl <- mcsimr_optional_packages("all")
  allowed <- all_tbl$package
  if (!is.null(packages)) {
    packages <- unique(as.character(packages))
    bad <- setdiff(packages, allowed)
    if (length(bad)) {
      stop(
        "Only vetted optional mcsimr CRAN packages may be installed via `install_mcsimr_extras()`. Unsupported: ",
        paste(bad, collapse = ", "),
        call. = FALSE
      )
    }
    target <- packages
  } else {
    group <- match.arg(group)
    target <- mcsimr_optional_packages(group)$package
  }

  missing_pkgs <- target[!vapply(target, requireNamespace, logical(1L), quietly = TRUE)]
  if (!length(missing_pkgs)) {
    if (!isTRUE(quiet)) {
      message("All requested optional mcsimr packages are already installed.")
    }
    return(invisible(mcsimr_optional_packages(if (is.null(packages)) group else "all")))
  }

  if (is.null(repos) || !length(repos) || any(is.na(repos)) || identical(unname(repos[[1L]]), "@CRAN@") || !nzchar(repos[[1L]])) {
    repos <- c(CRAN = "https://cloud.r-project.org")
  }
  utils::install.packages(missing_pkgs, repos = repos, quiet = quiet, ...)
  invisible(mcsimr_optional_packages(if (is.null(packages)) group else "all"))
}
