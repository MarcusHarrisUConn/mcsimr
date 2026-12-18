escape_latex <- function(x) {
  x <- gsub("_", "\\_", x, fixed = TRUE)
  x
}

ols_formula_latex <- function(formula_text) {
  form <- stats::as.formula(formula_text)
  response <- escape_latex(as.character(form[[2L]]))
  tt <- stats::terms(form)
  has_intercept <- attr(tt, "intercept") == 1L
  predictors <- attr(tt, "term.labels")
  parts <- character()
  if (has_intercept) {
    parts <- c(parts, "\\beta_0")
  }
  if (length(predictors) > 0L) {
    parts <- c(parts, paste0("\\beta_{", seq_along(predictors), "}", escape_latex(predictors)))
  }
  parts <- c(parts, "\\varepsilon")
  paste0(response, " = ", paste(parts, collapse = " + "))
}

#' Convert model syntax to LaTeX equations
#'
#' `sem_model_latex()` converts lavaan model syntax into LaTeX equations for
#' reports. `spec_equations()` returns the equations for the fitted model of
#' any simulation specification.
#'
#' The model is parsed with lavaan, and one equation is written for every
#' dependent variable. An indicator in a measurement statement (`=~`) is
#' written as a function of its factors, so `f =~ y1 + y2` gives
#' \eqn{y1 = \lambda_{y1,f} f + \varepsilon_{y1}} and a matching equation for
#' `y2`. Regressions (`~`) and intercepts (`~1`) on the same variable are
#' collected into the same equation. Variances and covariances (`~~`) follow
#' as separate statements, and they refer to the residual when the variable
#' is a dependent variable. Fixed numeric values are printed as numbers and
#' free parameters as symbols. Only statements written in the syntax are
#' shown, so variances that lavaan adds automatically do not appear.
#'
#' @param model lavaan model syntax as a single string.
#' @param std_lv How the latent scale is identified. `NULL`, the default,
#'   shows the syntax as written. `TRUE` adds the latent variances that are
#'   fixed to 1, and `FALSE` fixes the first loading of each factor to 1, as
#'   lavaan does when the model is fitted. Specifications created by
#'   [sem_sim_spec()] store equations that use their own `std_lv` setting.
#' @param spec A simulation specification created by [ols_sim_spec()] or
#'   [sem_sim_spec()].
#'
#' @return A character vector of LaTeX equation strings without math
#'   delimiters. Syntax that lavaan cannot parse is returned line by line as
#'   `\texttt{}` text so that report generation does not fail.
#'
#' @examples
#' sem_model_latex("f =~ y1 + y2 + y3\nf ~ x")
#' sem_model_latex("f =~ 0.7*y1 + 0.8*y2\nf ~~ 1*f\ny1 ~~ 0.51*y1")
#' sem_model_latex("f =~ y1 + y2 + y3", std_lv = FALSE)
#'
#' spec <- ols_sim_spec(n = 50, reps = 5, betas = c(0.2, 0.3))
#' spec_equations(spec)
#' @export
sem_model_latex <- function(model, std_lv = NULL) {
  model <- paste(as.character(model), collapse = "\n")
  if (!nzchar(trimws(model))) {
    return(character())
  }
  table <- sem_latex_partable(model, std_lv = std_lv)
  if (is.null(table)) {
    return(sem_latex_verbatim(model))
  }
  identifying <- isTRUE(std_lv) & table$op == "~~" & table$lhs == table$rhs &
    table$lhs %in% table$lhs[table$op == "=~"] & table$free == 0L &
    !is.na(table$ustart) & table$ustart == 1
  table <- table[table$user == 1L | identifying, , drop = FALSE]
  n_groups <- max(c(1L, table$group))

  # One row per distinct parameter, with a value only when it is fixed to
  # the same number in every group.
  key <- paste(table$lhs, table$op, table$rhs, sep = "\r")
  first <- !duplicated(key)
  pars <- table[first, c("lhs", "op", "rhs", "label"), drop = FALSE]
  pars$value <- vapply(key[first], function(k) {
    rows <- table[key == k, , drop = FALSE]
    fixed <- all(rows$free == 0L) && !anyNA(rows$ustart)
    if (fixed && length(unique(rows$ustart)) == 1L) rows$ustart[[1L]] else NA_real_
  }, numeric(1L))
  pars$by_group <- n_groups > 1L & is.na(pars$value)

  loadings <- pars[pars$op == "=~", , drop = FALSE]
  regressions <- pars[pars$op == "~", , drop = FALSE]
  intercepts <- pars[pars$op == "~1", , drop = FALSE]
  covariances <- pars[pars$op == "~~", , drop = FALSE]
  latent <- unique(loadings$lhs)
  dependent <- unique(c(loadings$rhs, regressions$lhs))

  residual <- function(variable) {
    paste0(if (variable %in% latent) "\\zeta" else "\\varepsilon", "_{", escape_latex(variable), "}")
  }
  symbol <- function(greek, row) {
    if (nzchar(row$label)) {
      return(escape_latex(row$label))
    }
    index <- if (identical(row$op, "~1")) {
      escape_latex(row$lhs)
    } else if (identical(row$op, "=~")) {
      paste0(escape_latex(row$rhs), ",", escape_latex(row$lhs))
    } else {
      paste0(escape_latex(row$lhs), ",", escape_latex(row$rhs))
    }
    paste0(greek, "_{", index, "}", if (row$by_group) "^{(g)}" else "")
  }

  equations <- vapply(dependent, function(variable) {
    terms <- list()
    own_intercept <- intercepts[intercepts$lhs == variable, , drop = FALSE]
    if (nrow(own_intercept)) {
      row <- own_intercept[1L, ]
      terms[[length(terms) + 1L]] <- list(
        value = row$value,
        symbol = symbol(if (variable %in% latent) "\\alpha" else "\\nu", row),
        variable = ""
      )
    }
    own_loadings <- loadings[loadings$rhs == variable, , drop = FALSE]
    for (i in seq_len(nrow(own_loadings))) {
      row <- own_loadings[i, ]
      terms[[length(terms) + 1L]] <- list(
        value = row$value, symbol = symbol("\\lambda", row), variable = escape_latex(row$lhs)
      )
    }
    own_regressions <- regressions[regressions$lhs == variable, , drop = FALSE]
    for (i in seq_len(nrow(own_regressions))) {
      row <- own_regressions[i, ]
      terms[[length(terms) + 1L]] <- list(
        value = row$value, symbol = symbol("\\beta", row), variable = escape_latex(row$rhs)
      )
    }
    paste0(escape_latex(variable), " = ", latex_sum(terms, residual(variable)))
  }, character(1L))

  exogenous_means <- intercepts[!intercepts$lhs %in% dependent, , drop = FALSE]
  means <- vapply(seq_len(nrow(exogenous_means)), function(i) {
    row <- exogenous_means[i, ]
    paste0(
      "\\mathrm{E}(", escape_latex(row$lhs), ") = ",
      if (is.na(row$value)) symbol(if (row$lhs %in% latent) "\\alpha" else "\\mu", row) else latex_number(row$value)
    )
  }, character(1L))

  moments <- vapply(seq_len(nrow(covariances)), function(i) {
    row <- covariances[i, ]
    term <- function(variable) {
      if (variable %in% dependent) residual(variable) else escape_latex(variable)
    }
    greek <- if (row$lhs %in% latent || row$rhs %in% latent) "\\psi" else "\\theta"
    left <- if (identical(row$lhs, row$rhs)) {
      paste0("\\mathrm{Var}(", term(row$lhs), ")")
    } else {
      paste0("\\mathrm{Cov}(", term(row$lhs), ", ", term(row$rhs), ")")
    }
    paste0(left, " = ", if (is.na(row$value)) symbol(greek, row) else latex_number(row$value))
  }, character(1L))

  defined <- table[table$op == ":=" & !duplicated(key), , drop = FALSE]
  definitions <- if (nrow(defined) > 0L) {
    paste0(escape_latex(defined$lhs), " = ", gsub("*", " \\cdot ", escape_latex(defined$rhs), fixed = TRUE))
  } else {
    character()
  }

  unname(c(equations, means, moments, definitions))
}

sem_latex_partable <- function(model, std_lv = NULL) {
  scale <- if (is.null(std_lv)) {
    list()
  } else if (isTRUE(std_lv)) {
    list(std.lv = TRUE)
  } else {
    list(auto.fix.first = TRUE)
  }
  parse <- function(...) {
    tryCatch(
      suppressWarnings(as.data.frame(
        do.call(lavaan::lavaanify, c(list(model, fixed.x = FALSE, ...), scale)),
        stringsAsFactors = FALSE
      )),
      error = function(e) NULL
    )
  }
  table <- parse()
  # Group-specific modifiers such as c(0.7, 0.8)*y1 only parse when the
  # number of groups is known.
  groups <- 2L
  while (is.null(table) && groups <= 8L) {
    table <- parse(ngroups = groups)
    groups <- groups + 1L
  }
  if (is.null(table) || !nrow(table)) {
    return(NULL)
  }
  if (is.null(table$group)) table$group <- 1L
  if (is.null(table$label)) table$label <- ""
  table
}

sem_latex_verbatim <- function(model) {
  lines <- trimws(unlist(strsplit(model, "\n", fixed = TRUE)))
  lines <- lines[nzchar(lines) & !grepl("^#", lines)]
  # Replace backslashes via a placeholder before escaping braces.
  placeholder <- "\001BACKSLASH\001"
  lines <- gsub("\\", placeholder, lines, fixed = TRUE)
  lines <- gsub("{", "\\{", lines, fixed = TRUE)
  lines <- gsub("}", "\\}", lines, fixed = TRUE)
  lines <- escape_latex(lines)
  lines <- gsub("%", "\\%", lines, fixed = TRUE)
  lines <- gsub("$", "\\$", lines, fixed = TRUE)
  lines <- gsub("&", "\\&", lines, fixed = TRUE)
  lines <- gsub("#", "\\#", lines, fixed = TRUE)
  lines <- gsub("^", "\\textasciicircum{}", lines, fixed = TRUE)
  lines <- gsub("~", "\\textasciitilde{}", lines, fixed = TRUE)
  lines <- gsub(placeholder, "\\textbackslash{}", lines, fixed = TRUE)
  paste0("\\texttt{", lines, "}")
}

latex_number <- function(x) {
  format(signif(x, 6L), trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
}

# Join signed terms as `a x + b z - c w + residual`. Terms fixed to zero are
# dropped and coefficients fixed to one are left implicit.
latex_sum <- function(terms, residual) {
  pieces <- character()
  for (term in terms) {
    negative <- FALSE
    if (is.na(term$value)) {
      body <- paste0(term$symbol, if (nzchar(term$variable)) " ", term$variable)
    } else if (term$value == 0) {
      next
    } else {
      negative <- term$value < 0
      size <- abs(term$value)
      body <- if (!nzchar(term$variable)) {
        latex_number(size)
      } else if (size == 1) {
        term$variable
      } else {
        paste(latex_number(size), term$variable)
      }
    }
    pieces <- c(pieces, if (!length(pieces)) {
      paste0(if (negative) "-", body)
    } else {
      paste(if (negative) "-" else "+", body)
    })
  }
  paste(c(pieces, if (length(pieces)) paste("+", residual) else residual), collapse = " ")
}
