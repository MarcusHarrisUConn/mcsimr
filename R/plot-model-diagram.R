#' Visual path and conceptual diagrams for simulation models
#'
#' Draws clean, publication-ready diagrams of statistical models directly from a
#' `lavaan` syntax string or an `mcsimr` simulation specification:
#' \itemize{
#'   \item `plot_sem_diagram()` draws a textbook structural equation model
#'     (SEM) path diagram with latent factor ovals, observed indicator
#'     rectangles, measurement loading arrows, structural regressions, curved
#'     factor correlation arcs, residual error nodes, and curved correlated
#'     residual arcs (highlighting pairs omitted from a competing fitted model
#'     as dashed crimson arcs).
#'   \item `plot_model_diagram()` dispatches automatically for
#'     [sem_sim_spec()], [ols_sim_spec()], and [custom_sim_spec()] objects,
#'     visualizing SEM path models, OLS regression paths with collinearity arcs,
#'     or custom model structures.
#' }
#'
#' @param model Either a `lavaan` model syntax string or an `mcsimr_sem_spec`
#'   object.
#' @param spec An `mcsimr` simulation specification created by
#'   [sem_sim_spec()], [ols_sim_spec()], or [custom_sim_spec()].
#' @param model_name Optional character string for [sem_sim_spec()] objects:
#'   `"population"` (default) draws the population model, `"fitted"` draws the
#'   baseline fitted model, or pass the name of any competing model in
#'   `spec$fitted_models`.
#' @param title Optional plot title.
#' @param fitted_model Optional `lavaan` syntax string of a fitted model. When
#'   supplied to `plot_sem_diagram()`, correlated residuals present in `model`
#'   but omitted from `fitted_model` are highlighted as dashed crimson arcs.
#' @param show_values Logical; whether to display parameter values or equality
#'   labels on paths and arcs.
#' @param path Optional PNG file path to write instead of drawing on the
#'   current graphics device.
#' @param width,height PNG dimensions in pixels when `path` is provided.
#'
#' @return `path`, invisibly (`NULL` when drawn on the current graphics device).
#'
#' @seealso [plot_irt_curves()], [spec_equations()], [sem_model_latex()]
#'
#' @examples
#' preset <- sem_model_preset("two_factor_cfa")
#' plot_sem_diagram(preset$population_model, fitted_model = preset$fitted_model)
#'
#' ols_sp <- ols_sim_spec(
#'   n = 150, reps = 20, betas = c(0.35, 0.25, 0.0),
#'   predictor_correlation = 0.45, fitted_formula = "y ~ x1 + x3"
#' )
#' plot_model_diagram(ols_sp)
#' @export
plot_sem_diagram <- function(model,
                             title = "SEM Path Diagram",
                             fitted_model = NULL,
                             show_values = TRUE,
                             path = NULL,
                             width = 950,
                             height = 600) {
  if (inherits(model, "mcsimr_sem_spec")) {
    if (is.null(fitted_model)) fitted_model <- model$fitted_model
    model <- model$population_model
  }
  if (!is.character(model) || length(model) != 1L || !nzchar(trimws(model))) {
    stop("`model` must be a non-empty lavaan model syntax string or `mcsimr_sem_spec`.", call. = FALSE)
  }

  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height, res = 110)
    on.exit(grDevices::dev.off(), add = TRUE)
  } else {
    old_par <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old_par), add = TRUE)
  }

  parsed <- parse_sem_diagram_elements(model)
  omitted_cr <- character()
  if (!is.null(fitted_model) && is.character(fitted_model) && nzchar(trimws(fitted_model))) {
    fit_p <- tryCatch(parse_sem_diagram_elements(fitted_model), error = function(e) NULL)
    if (!is.null(fit_p)) {
      fit_keys <- diagram_pair_keys(fit_p$corr_resid$lhs, fit_p$corr_resid$rhs)
      pop_keys <- diagram_pair_keys(parsed$corr_resid$lhs, parsed$corr_resid$rhs)
      omitted_cr <- setdiff(pop_keys, fit_keys)
    }
  }

  latents <- parsed$latents
  obs <- parsed$indicators
  graphics::par(mar = c(0.6, 0.6, 3.3, 0.6))
  graphics::plot(
    c(0, 1), c(0, 1),
    type = "n", axes = FALSE, xlab = "", ylab = ""
  )
  graphics::title(main = title, line = 1.7, cex.main = 1.04)

  if (!length(latents) && !length(obs)) {
    graphics::text(0.5, 0.5, "No structural or measurement paths parsed from syntax.", col = "#4A5264")
    return(invisible(path))
  }

  # Direct covariance / mean matrix DGM (no latent factors in population syntax)
  if (!length(latents) && length(obs) > 0L) {
    draw_cov_matrix_diagram(parsed, title = title)
    return(invisible(path))
  }

  n_lat <- length(latents)
  n_obs <- length(obs)
  has_cr <- nrow(parsed$corr_resid) > 0L

  # Coordinate layout bands (leave generous bottom band when correlated residuals exist)
  y_lat <- if (has_cr) 0.76 else 0.72
  y_obs <- if (has_cr) 0.42 else 0.31
  y_err <- if (has_cr) 0.25 else 0.14

  # Order indicators cleanly under their primary (first) latent factor
  if (n_obs > 0L && nrow(parsed$loadings)) {
    primary_fac <- vapply(obs, function(v) {
      hit <- parsed$loadings$lhs[parsed$loadings$rhs == v]
      if (length(hit)) hit[[1L]] else ""
    }, character(1L))
    ord_ind <- order(match(primary_fac, latents, nomatch = n_lat + 1L))
    obs <- obs[ord_ind]
    primary_fac <- primary_fac[ord_ind]
  } else {
    primary_fac <- character(n_obs)
  }

  # Horizontal positions for observed indicators
  obs_x <- if (n_obs == 1L) 0.5 else seq(0.08, 0.92, length.out = n_obs)
  names(obs_x) <- obs

  # Horizontal positions for latent factors (centered above their primary indicators when possible)
  if (n_lat == 1L) {
    lat_x <- 0.5
  } else {
    raw_x <- vapply(latents, function(f) {
      inds_f <- obs[primary_fac == f]
      if (length(inds_f)) mean(obs_x[inds_f]) else NA_real_
    }, numeric(1L))
    if (any(!is.finite(raw_x)) || length(unique(round(raw_x, 3))) < n_lat) {
      lat_x <- seq(0.16, 0.84, length.out = n_lat)
    } else {
      lat_x <- raw_x
      # Enforce minimum horizontal spacing between factor ovals
      min_gap <- min(0.18, 0.72 / max(1L, n_lat - 1L))
      if (min(diff(sort(lat_x))) < min_gap) {
        lat_x <- seq(0.14, 0.86, length.out = n_lat)
      }
    }
  }
  names(lat_x) <- latents

  # Node sizes adapt cleanly from 1..6 factors and 3..24+ indicators
  lat_rx <- min(0.085, max(0.048, 0.32 / max(2L, n_lat)))
  lat_ry <- 0.068
  obs_hw <- min(0.052, max(0.017, 0.38 / max(4L, n_obs)))
  obs_hh <- 0.046
  cex_obs <- if (n_obs <= 8L) 0.88 else if (n_obs <= 15L) 0.72 else 0.58
  cex_lbl <- if (n_obs <= 8L) 0.72 else if (n_obs <= 15L) 0.62 else 0.50

  # 1. Draw factor correlations / covariances (curved arcs ABOVE latent ovals)
  if (nrow(parsed$factor_covs) && n_lat >= 2L) {
    for (i in seq_len(nrow(parsed$factor_covs))) {
      f1 <- parsed$factor_covs$lhs[[i]]
      f2 <- parsed$factor_covs$rhs[[i]]
      if (!(f1 %in% latents && f2 %in% latents)) next
      x1 <- lat_x[[f1]]
      x2 <- lat_x[[f2]]
      span <- abs(x2 - x1)
      y_top <- y_lat + lat_ry
      apex <- min(0.97, y_top + 0.075 + 0.14 * span)
      is_zero <- isTRUE(parsed$factor_covs$is_zero[[i]])
      arc_col <- if (is_zero) "#9AA4B2" else "#1D4E89"
      arc_lty <- if (is_zero) 3 else 1
      lbl <- if (isTRUE(show_values)) parsed$factor_covs$tag[[i]] else ""
      draw_curved_double_arrow(
        x1, y_top + 0.004, x2, y_top + 0.004,
        apex_y = apex, col = arc_col, lty = arc_lty, lwd = 1.6,
        label = lbl, cex = 0.72
      )
    }
  }

  # 2. Draw structural regressions (bold crimson arrows between latent ovals)
  if (nrow(parsed$regressions)) {
    for (i in seq_len(nrow(parsed$regressions))) {
      to_v <- parsed$regressions$lhs[[i]]
      from_v <- parsed$regressions$rhs[[i]]
      if (!(from_v %in% latents && to_v %in% latents)) next
      x1 <- lat_x[[from_v]]
      x2 <- lat_x[[to_v]]
      dir_sign <- if (x2 >= x1) 1 else -1
      # If there is another latent factor between x1 and x2, curve gently above
      between <- any(lat_x > min(x1, x2) + 0.02 & lat_x < max(x1, x2) - 0.02)
      lbl <- if (isTRUE(show_values)) parsed$regressions$tag[[i]] else ""
      if (between) {
        draw_curved_single_arrow(
          x1, y_lat + lat_ry * 0.85, x2, y_lat + lat_ry * 0.85,
          apex_y = min(0.95, y_lat + lat_ry + 0.14),
          col = "#8A1120", lwd = 2.2, label = lbl, cex = 0.76
        )
      } else {
        sx <- x1 + dir_sign * (lat_rx + 0.006)
        ex <- x2 - dir_sign * (lat_rx + 0.006)
        graphics::arrows(sx, y_lat, ex, y_lat, length = 0.09, angle = 22, col = "#8A1120", lwd = 2.2)
        if (nzchar(lbl)) {
          draw_label_pill((sx + ex) / 2, y_lat + 0.032, lbl, cex = 0.76, col = "#8A1120")
        }
      }
    }
  }

  # 3. Draw measurement loadings (straight arrows from latent ovals to observed rectangles)
  if (nrow(parsed$loadings)) {
    is_growth <- n_lat >= 2L && all(latents %in% c("i", "s", "q", "s1", "s2"))
    for (i in seq_len(nrow(parsed$loadings))) {
      fac <- parsed$loadings$lhs[[i]]
      ind <- parsed$loadings$rhs[[i]]
      if (!(fac %in% latents && ind %in% obs)) next
      fx <- lat_x[[fac]]
      ox <- obs_x[[ind]]
      # Compute clean start point on oval boundary and end point on rectangle top
      dx <- ox - fx
      dy <- (y_obs + obs_hh) - y_lat
      ang <- atan2(dy, dx)
      sx <- fx + lat_rx * cos(ang)
      sy <- y_lat + lat_ry * sin(ang)
      ex <- ox
      ey <- y_obs + obs_hh + 0.005

      is_cross <- !is_growth && !identical(unname(primary_fac[match(ind, obs)]), unname(fac))
      arr_col <- if (is_cross) "#008080" else "#2D3748"
      arr_lty <- if (is_cross) 2 else 1
      graphics::arrows(sx, sy, ex, ey, length = 0.075, angle = 22, col = arr_col, lty = arr_lty, lwd = 1.35)

      lbl <- if (isTRUE(show_values)) parsed$loadings$tag[[i]] else ""
      if (nzchar(lbl) && (!is_growth || n_obs <= 6L)) {
        frac <- if (is_growth) {
          0.35 + 0.14 * ((match(fac, latents) - 1L) %% 3L)
        } else if (is_cross) {
          0.42
        } else if (n_obs >= 9L) {
          if (match(ind, obs) %% 2L == 1L) 0.50 else 0.72
        } else {
          0.62
        }
        lx <- sx + frac * (ex - sx)
        ly <- sy + frac * (ey - sy)
        draw_label_pill(lx, ly, lbl, cex = cex_lbl, col = arr_col)
      }
    }
  }

  # 4. Draw indicator residual arrows & error circles
  if (n_obs > 0L) {
    err_r <- min(0.022, obs_hw * 0.72)
    for (j in seq_along(obs)) {
      v <- obs[[j]]
      ox <- obs_x[[j]]
      graphics::arrows(ox, y_err + err_r + 0.003, ox, y_obs - obs_hh - 0.004, length = 0.055, angle = 22, col = "#64748B", lwd = 1.1)
      draw_ellipse_node(ox, y_err, rx = err_r, ry = err_r * 0.92, col = "#F2F4F8", border = "#64748B", lwd = 1.1)
      e_tag <- parsed$obs_res_tags[[v]]
      if (is.null(e_tag) || !nzchar(e_tag) || n_obs > 12L || !isTRUE(show_values)) {
        e_tag <- paste0("e", j)
      }
      graphics::text(ox, y_err, labels = e_tag, cex = max(0.46, cex_lbl * 0.85), col = "#4A5264")
    }
  }

  # 5. Draw correlated residuals (curved double-headed arcs BELOW error circles with non-occluding labels)
  if (has_cr) {
    n_cr <- nrow(parsed$corr_resid)
    for (i in seq_len(n_cr)) {
      va <- parsed$corr_resid$lhs[[i]]
      vb <- parsed$corr_resid$rhs[[i]]
      if (!(va %in% obs && vb %in% obs)) next
      x1 <- obs_x[[va]]
      x2 <- obs_x[[vb]]
      span <- abs(x2 - x1)
      y_start <- y_err - min(0.022, obs_hw * 0.72) - 0.006
      tier_drop <- 0.024 * ((i - 1L) %% 3L)
      apex <- max(0.055, y_start - 0.092 - 0.08 * span - tier_drop)
      key <- diagram_pair_keys(va, vb)
      is_omitted <- key %in% omitted_cr
      arc_col <- if (is_omitted) "#C92438" else "#008080"
      arc_lty <- if (is_omitted) 2 else 1
      raw_tag <- parsed$corr_resid$tag[[i]]
      lbl <- if (isTRUE(show_values)) {
        if (is_omitted) paste0(if (nzchar(raw_tag)) raw_tag else "cov", " (omitted)") else if (nzchar(raw_tag)) raw_tag else "cov"
      } else ""
      draw_curved_double_arrow(
        x1, y_start, x2, y_start,
        apex_y = apex, col = arc_col, lty = arc_lty, lwd = 2.2,
        label = lbl, cex = 0.68, label_offset = -0.028
      )
    }
  }

  # 6. Draw latent factor ovals & observed indicator rectangles ON TOP of arrows
  for (f in latents) {
    fx <- lat_x[[f]]
    draw_ellipse_node(fx, y_lat, rx = lat_rx, ry = lat_ry, col = "#FBF3F4", border = "#8A1120", lwd = 2.0)
    graphics::text(fx, y_lat, labels = f, font = 2, cex = if (n_lat <= 4L) 1.02 else 0.88, col = "#5F0A15")
  }
  for (v in obs) {
    ox <- obs_x[[v]]
    graphics::rect(
      ox - obs_hw, y_obs - obs_hh, ox + obs_hw, y_obs + obs_hh,
      col = "#FFFFFF", border = "#1D4E89", lwd = 1.5
    )
    graphics::text(ox, y_obs, labels = v, font = 2, cex = cex_obs, col = "#161922")
  }

  # 7. Crisp subtitle legend note
  legend_bits <- c("Ovals = latent factors", "Rectangles = observed indicators")
  if (has_cr) {
    if (length(omitted_cr)) {
      legend_bits <- c(legend_bits, "Dashed red arc = omitted corr. residual")
    } else {
      legend_bits <- c(legend_bits, "Teal arc = correlated residual")
    }
  }
  graphics::mtext(paste(legend_bits, collapse = "  \u00b7  "), side = 3, line = 0.2, cex = 0.78, col = "#4A5264")
  invisible(path)
}

#' @rdname plot_sem_diagram
#' @export
plot_model_diagram <- function(spec,
                               model_name = NULL,
                               title = NULL,
                               path = NULL,
                               width = 950,
                               height = 600) {
  if (inherits(spec, "mcsimr_sem_spec")) {
    if (!is.null(model_name) && identical(model_name, "fitted")) {
      ttl <- if (is.null(title)) "SEM Path Diagram: Baseline Fitted Model" else title
      return(plot_sem_diagram(spec$fitted_model, title = ttl, path = path, width = width, height = height))
    }
    if (!is.null(model_name) && !identical(model_name, "population") &&
        !is.null(spec$fitted_models) && model_name %in% names(spec$fitted_models)) {
      ttl <- if (is.null(title)) paste0("SEM Path Diagram: Fitted Model (", model_name, ")") else title
      return(plot_sem_diagram(spec$fitted_models[[model_name]], title = ttl, path = path, width = width, height = height))
    }
    ttl <- if (is.null(title)) "SEM Path Diagram: Population Model" else title
    return(plot_sem_diagram(
      spec$population_model,
      title = ttl,
      fitted_model = spec$fitted_model,
      path = path,
      width = width,
      height = height
    ))
  }

  if (inherits(spec, "mcsimr_ols_spec")) {
    return(plot_ols_diagram(spec, title = title, path = path, width = width, height = height))
  }

  if (inherits(spec, "mcsimr_custom_spec")) {
    return(plot_custom_spec_diagram(spec, title = title, path = path, width = width, height = height))
  }

  stop("`spec` must be an `mcsimr_sem_spec`, `mcsimr_ols_spec`, or `mcsimr_custom_spec`.", call. = FALSE)
}

# ---- Internal diagram helpers ----

parse_sem_diagram_elements <- function(syntax) {
  txt <- trimws(as.character(syntax)[1L])
  pt <- tryCatch(
    lavaan::lavaanify(txt, auto = FALSE, fixed.x = FALSE),
    error = function(e) NULL
  )
  if (is.null(pt) || !nrow(pt)) {
    return(list(
      latents = character(),
      indicators = character(),
      loadings = data.frame(),
      regressions = data.frame(),
      factor_covs = data.frame(),
      corr_resid = data.frame(),
      obs_res_tags = list()
    ))
  }
  fmt_tag <- function(ustart, label) {
    vapply(seq_along(ustart), function(i) {
      lb <- as.character(label[[i]])
      uv <- ustart[[i]]
      if (!is.na(lb) && nzchar(lb)) {
        lb
      } else if (is.finite(uv)) {
        format(round(uv, 2), trim = TRUE)
      } else {
        ""
      }
    }, character(1L))
  }

  load_df <- pt[pt$op == "=~", , drop = FALSE]
  latents <- unique(load_df$lhs)
  indicators <- unique(load_df$rhs)
  cov_all <- pt[pt$op == "~~", , drop = FALSE]
  if (!length(latents) && nrow(cov_all) > 0L) {
    indicators <- unique(c(cov_all$lhs, cov_all$rhs))
  }
  load_df$tag <- if (nrow(load_df)) fmt_tag(load_df$ustart, load_df$label) else character()

  reg_df <- pt[pt$op == "~", , drop = FALSE]
  reg_df$tag <- if (nrow(reg_df)) fmt_tag(reg_df$ustart, reg_df$label) else character()
  mean_df <- pt[pt$op == "~1", , drop = FALSE]
  # Factor covariances (explicit or implied freely correlated pairs when >=2 factors & no regressions)
  fcov <- cov_all[cov_all$lhs != cov_all$rhs & cov_all$lhs %in% latents & cov_all$rhs %in% latents, , drop = FALSE]
  if (nrow(fcov)) {
    fcov$tag <- fmt_tag(fcov$ustart, fcov$label)
    fcov$is_zero <- is.finite(fcov$ustart) & abs(fcov$ustart) < 1e-10
  } else if (length(latents) >= 2L && !nrow(reg_df) && !all(latents %in% c("i", "s", "q", "s1", "s2"))) {
    # Fitted CFA models correlate factors implicitly unless constrained
    pairs_l <- character()
    pairs_r <- character()
    for (i in seq_len(length(latents) - 1L)) {
      for (j in seq.int(i + 1L, length(latents))) {
        pairs_l <- c(pairs_l, latents[[i]])
        pairs_r <- c(pairs_r, latents[[j]])
      }
    }
    fcov <- data.frame(lhs = pairs_l, rhs = pairs_r, tag = rep("", length(pairs_l)), is_zero = rep(FALSE, length(pairs_l)), stringsAsFactors = FALSE)
  } else {
    fcov <- data.frame(lhs = character(), rhs = character(), tag = character(), is_zero = logical(), stringsAsFactors = FALSE)
  }

  # Correlated residuals between distinct observed indicators
  cr <- cov_all[cov_all$lhs != cov_all$rhs & cov_all$lhs %in% indicators & cov_all$rhs %in% indicators, , drop = FALSE]
  if (nrow(cr)) {
    cr$tag <- fmt_tag(cr$ustart, cr$label)
  } else {
    cr <- data.frame(lhs = character(), rhs = character(), tag = character(), stringsAsFactors = FALSE)
  }

  # Indicator residual variance tags
  ores <- cov_all[cov_all$lhs == cov_all$rhs & cov_all$lhs %in% indicators, , drop = FALSE]
  obs_res_tags <- list()
  if (nrow(ores)) {
    ot <- fmt_tag(ores$ustart, ores$label)
    for (i in seq_len(nrow(ores))) {
      obs_res_tags[[ores$lhs[[i]]]] <- ot[[i]]
    }
  }

  list(
    latents = latents,
    indicators = indicators,
    loadings = load_df,
    regressions = reg_df,
    factor_covs = fcov,
    corr_resid = cr,
    obs_res_tags = obs_res_tags,
    cov_all = cov_all,
    means = mean_df
  )
}

draw_cov_matrix_diagram <- function(parsed, title = "Population Covariance Matrix & Means (Numerical DGM)") {
  obs <- parsed$indicators
  p <- length(obs)
  S <- diag(1, p)
  rownames(S) <- colnames(S) <- obs
  cov_all <- parsed$cov_all
  if (is.data.frame(cov_all) && nrow(cov_all)) {
    for (i in seq_len(nrow(cov_all))) {
      a <- cov_all$lhs[[i]]
      b <- cov_all$rhs[[i]]
      v <- cov_all$ustart[[i]]
      if (a %in% obs && b %in% obs && is.finite(v)) {
        S[a, b] <- v
        S[b, a] <- v
      }
    }
  }
  mu <- stats::setNames(rep(0, p), obs)
  if (is.data.frame(parsed$means) && nrow(parsed$means)) {
    for (i in seq_len(nrow(parsed$means))) {
      nm <- parsed$means$lhs[[i]]
      mv <- parsed$means$ustart[[i]]
      if (nm %in% obs && is.finite(mv)) mu[[nm]] <- mv
    }
  }
  sds <- sqrt(pmax(diag(S), 1e-8))
  R <- S / outer(sds, sds, "*")
  diag(R) <- 1

  # Draw matrix heatmap + numeric cells + mean column cleanly in [0,1]^2 canvas
  graphics::mtext(
    sprintf("Direct numerical DGM (%d vars: diag = var, off-diag = cov)", p),
    side = 3, line = 0.25, cex = 0.72, col = "#4A5264"
  )
  x0 <- 0.14; x1 <- 0.76
  y0 <- 0.12; y1 <- 0.86
  cw <- (x1 - x0) / p
  ch <- (y1 - y0) / p
  pal <- grDevices::colorRampPalette(c("#1D4E89", "#DBEAFE", "#FFFFFF", "#FCE7F3", "#8A1120"))(41L)

  for (r in seq_len(p)) {
    for (c in seq_len(p)) {
      xl <- x0 + (c - 1L) * cw
      xr <- xl + cw
      yt <- y1 - (r - 1L) * ch
      yb <- yt - ch
      if (r == c) {
        fill_col <- "#EEF2F6"
        txt_col <- "#161922"
      } else {
        idx <- max(1L, min(41L, as.integer(round((max(-1, min(1, R[r, c])) + 1) * 20)) + 1L))
        fill_col <- pal[[idx]]
        txt_col <- if (abs(R[r, c]) > 0.65) "#FFFFFF" else "#161922"
      }
      graphics::rect(xl, yb, xr, yt, col = fill_col, border = "#CBD5E1", lwd = 1.0)
      val_txt <- formatC(S[r, c], format = "f", digits = 2)
      graphics::text((xl + xr) / 2, (yb + yt) / 2, labels = val_txt, cex = max(0.58, min(0.88, 3.6 / p)), font = if (r == c) 2 else 1, col = txt_col)
    }
    yc <- y1 - (r - 0.5) * ch
    graphics::text(x0 - 0.025, yc, labels = obs[[r]], adj = c(1, 0.5), font = 2, cex = 0.84, col = "#161922")
    # Mean vector box on right
    graphics::rect(0.81, yc - ch * 0.42, 0.94, yc + ch * 0.42, col = "#FBF3F4", border = "#8A1120", lwd = 1.1)
    graphics::text(0.875, yc, labels = formatC(mu[[r]], format = "f", digits = 2), cex = max(0.62, min(0.86, 3.6 / p)), col = "#5F0A15", font = 2)
  }
  for (c in seq_len(p)) {
    xc <- x0 + (c - 0.5) * cw
    graphics::text(xc, y1 + 0.035, labels = obs[[c]], font = 2, cex = 0.84, col = "#161922")
  }
  graphics::text(0.45, y1 + 0.09, labels = "Population Covariance Matrix (Sigma)", font = 2, cex = 0.88, col = "#1D4E89")
  graphics::text(0.875, y1 + 0.09, labels = "Means (mu)", font = 2, cex = 0.88, col = "#8A1120")
}

diagram_pair_keys <- function(a, b) {
  if (!length(a)) return(character())
  paste(pmin(as.character(a), as.character(b)), pmax(as.character(a), as.character(b)), sep = "~~")
}

draw_ellipse_node <- function(cx, cy, rx, ry, col = "#FBF3F4", border = "#8A1120", lwd = 1.8) {
  th <- seq(0, 2 * pi, length.out = 72L)
  graphics::polygon(cx + rx * cos(th), cy + ry * sin(th), col = col, border = border, lwd = lwd)
}

draw_label_pill <- function(x, y, label, cex = 0.72, col = "#161922", bg = "#FFFFFF") {
  if (is.null(label) || !nzchar(label)) return(invisible(NULL))
  w <- graphics::strwidth(label, cex = cex) * 0.62 + 0.012
  h <- graphics::strheight(label, cex = cex) * 0.75 + 0.008
  graphics::rect(x - w, y - h, x + w, y + h, col = grDevices::adjustcolor(bg, alpha.f = 0.92), border = NA)
  graphics::text(x, y, labels = label, cex = cex, col = col, font = 2)
}

draw_curved_double_arrow <- function(x1, y1, x2, y2, apex_y,
                                     col = "#1D4E89", lty = 1, lwd = 1.6,
                                     label = "", cex = 0.72, label_offset = 0) {
  t <- seq(0, 1, length.out = 40L)
  mx <- (x1 + x2) / 2
  # Quadratic Bezier with control point cy such that midpoint y(0.5) == apex_y
  cy <- 2 * apex_y - 0.5 * (y1 + y2)
  bx <- (1 - t)^2 * x1 + 2 * (1 - t) * t * mx + t^2 * x2
  by <- (1 - t)^2 * y1 + 2 * (1 - t) * t * cy + t^2 * y2
  graphics::lines(bx, by, col = col, lty = lty, lwd = lwd)
  # Arrowheads at both ends
  graphics::arrows(bx[3L], by[3L], bx[1L], by[1L], length = 0.06, angle = 24, col = col, lwd = lwd)
  n_b <- length(bx)
  graphics::arrows(bx[n_b - 2L], by[n_b - 2L], bx[n_b], by[n_b], length = 0.06, angle = 24, col = col, lwd = lwd)
  if (nzchar(label)) {
    ly <- max(0.02, min(0.98, apex_y + label_offset))
    draw_label_pill(mx, ly, label, cex = cex, col = col)
  }
}

draw_curved_single_arrow <- function(x1, y1, x2, y2, apex_y,
                                     col = "#8A1120", lty = 1, lwd = 2.0,
                                     label = "", cex = 0.75) {
  t <- seq(0, 1, length.out = 40L)
  mx <- (x1 + x2) / 2
  cy <- 2 * apex_y - 0.5 * (y1 + y2)
  bx <- (1 - t)^2 * x1 + 2 * (1 - t) * t * mx + t^2 * x2
  by <- (1 - t)^2 * y1 + 2 * (1 - t) * t * cy + t^2 * y2
  graphics::lines(bx, by, col = col, lty = lty, lwd = lwd)
  n_b <- length(bx)
  graphics::arrows(bx[n_b - 2L], by[n_b - 2L], bx[n_b], by[n_b], length = 0.08, angle = 22, col = col, lwd = lwd)
  if (nzchar(label)) {
    draw_label_pill(mx, apex_y, label, cex = cex, col = col)
  }
}

plot_ols_diagram <- function(spec, title = NULL, path = NULL, width = 900, height = 560) {
  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height, res = 110)
    on.exit(grDevices::dev.off(), add = TRUE)
  } else {
    old_par <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old_par), add = TRUE)
  }

  betas <- spec$betas
  p <- length(betas)
  x_names <- paste0("x", seq_len(p))
  fit_terms <- tryCatch(attr(stats::terms(stats::as.formula(spec$fitted_formula)), "term.labels"), error = function(e) x_names)
  rho_vals <- spec$predictor_correlation
  sd_vals <- spec$error_sd

  graphics::par(mar = c(0.6, 0.6, 2.4, 0.6))
  graphics::plot(
    c(0, 1), c(0, 1), type = "n", axes = FALSE, xlab = "", ylab = "",
    main = if (is.null(title)) "OLS Regression Path Diagram" else title,
    cex.main = 1.08
  )

  y_pos <- if (p == 1L) 0.52 else seq(0.82, 0.22, length.out = p)
  x_left <- 0.28
  x_right <- 0.72
  hw <- 0.075
  hh <- min(0.07, 0.24 / max(2L, p))

  # Predictor collinearity arcs on far left when rho != 0
  if (p >= 2L && any(abs(rho_vals) > 1e-8)) {
    rho_lbl <- paste0("r = ", paste(format(rho_vals, trim = TRUE), collapse = "/"))
    for (i in seq_len(p - 1L)) {
      y1 <- y_pos[[i]]
      y2 <- y_pos[[i + 1L]]
      t <- seq(0, 1, length.out = 30L)
      cx <- x_left - hw - 0.14
      bx <- (1 - t)^2 * (x_left - hw - 0.005) + 2 * (1 - t) * t * cx + t^2 * (x_left - hw - 0.005)
      by <- (1 - t)^2 * y1 + 2 * (1 - t) * t * ((y1 + y2) / 2) + t^2 * y2
      graphics::lines(bx, by, col = "#1D4E89", lwd = 1.6)
      graphics::arrows(bx[3L], by[3L], bx[1L], by[1L], length = 0.06, angle = 24, col = "#1D4E89", lwd = 1.6)
      graphics::arrows(bx[28L], by[28L], bx[30L], by[30L], length = 0.06, angle = 24, col = "#1D4E89", lwd = 1.6)
      if (i == 1L) draw_label_pill(x_left - hw - 0.095, (y1 + y2) / 2, rho_lbl, cex = 0.74, col = "#1D4E89")
    }
  }

  # Slopes arrows x_j -> y
  for (j in seq_len(p)) {
    included <- x_names[[j]] %in% fit_terms
    col_j <- if (!included) "#C92438" else if (abs(betas[[j]]) < 1e-10) "#64748B" else "#8A1120"
    lty_j <- if (!included || abs(betas[[j]]) < 1e-10) 2 else 1
    graphics::arrows(
      x_left + hw + 0.006, y_pos[[j]],
      x_right - hw - 0.008, 0.52 + (y_pos[[j]] - 0.52) * 0.12,
      length = 0.09, angle = 22, col = col_j, lty = lty_j, lwd = 2.0
    )
    tag <- paste0("b", j, " = ", format(betas[[j]], trim = TRUE), if (!included) " (omitted)" else if (abs(betas[[j]]) < 1e-10) " (null)" else "")
    draw_label_pill(0.50, y_pos[[j]] * 0.58 + 0.52 * 0.42, tag, cex = 0.76, col = col_j)
  }

  # Residual error node entering y from right
  err_x <- 0.91
  graphics::arrows(err_x - 0.05, 0.52, x_right + hw + 0.008, 0.52, length = 0.08, angle = 22, col = "#64748B", lwd = 1.6)
  draw_ellipse_node(err_x, 0.52, rx = 0.052, ry = 0.065, col = "#F2F4F8", border = "#64748B", lwd = 1.5)
  graphics::text(err_x, 0.52, labels = "e", font = 2, cex = 0.95, col = "#4A5264")
  graphics::text(err_x, 0.41, labels = paste0("SD = ", paste(sd_vals, collapse = "/")), cex = 0.72, col = "#4A5264")

  # Predictor & outcome boxes
  for (j in seq_len(p)) {
    graphics::rect(x_left - hw, y_pos[[j]] - hh, x_left + hw, y_pos[[j]] + hh, col = "#FFFFFF", border = "#1D4E89", lwd = 1.8)
    graphics::text(x_left, y_pos[[j]], labels = x_names[[j]], font = 2, cex = 0.98, col = "#161922")
  }
  graphics::rect(x_right - hw, 0.52 - 0.075, x_right + hw, 0.52 + 0.075, col = "#FBF3F4", border = "#8A1120", lwd = 2.2)
  graphics::text(x_right, 0.52, labels = "y", font = 2, cex = 1.1, col = "#5F0A15")

  graphics::mtext(
    paste0("Fitted formula: ", spec$fitted_formula, "  \u00b7  Intercept = ", spec$intercept),
    side = 3, line = 0.15, cex = 0.80, col = "#4A5264"
  )
  invisible(path)
}

plot_custom_spec_diagram <- function(spec, title = NULL, path = NULL, width = 950, height = 560) {
  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    grDevices::png(path, width = width, height = height, res = 110)
    on.exit(grDevices::dev.off(), add = TRUE)
  } else {
    old_par <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old_par), add = TRUE)
  }

  grid <- custom_condition_grid(spec)
  methods <- if (!is.null(spec$method_names)) spec$method_names else "Single analyzer"
  raw_title <- if (is.null(title)) paste0("Simulation Pipeline - ", spec$model_label) else title
  wrapped_title <- paste(strwrap(raw_title, width = 44L), collapse = "\n")
  graphics::par(mar = c(0.6, 0.6, 3.0, 0.6))
  graphics::plot(
    c(0, 1), c(0, 1), type = "n", axes = FALSE, xlab = "", ylab = "",
    main = wrapped_title,
    cex.main = 0.92
  )

  xs <- c(0.14, 0.40, 0.66, 0.89)
  titles <- c("1. Conditions", "2. Generate Data", "3. Fit Model(s)", "4. Score Metrics")
  sub_txt <- c(
    paste0(nrow(grid), " cell(s)\n", paste(utils::head(spec$condition_cols, 3L), collapse = ", ")),
    paste0(spec$reps, " reps / cell\nSeed: ", spec$seed),
    paste(utils::head(methods, 4L), collapse = "\n"),
    paste(utils::head(spec$metrics, 4L), collapse = "\n")
  )
  fills <- c("#FBF3F4", "#EEF4FB", "#ECFDF5", "#FFFBEB")
  borders <- c("#8A1120", "#1D4E89", "#2F855A", "#B7791F")
  for (i in seq_along(xs)) {
    graphics::rect(xs[i] - 0.10, 0.30, xs[i] + 0.10, 0.72, col = fills[i], border = borders[i], lwd = 2)
    graphics::text(xs[i], 0.63, labels = titles[i], font = 2, cex = 0.86, col = borders[i])
    graphics::text(xs[i], 0.45, labels = sub_txt[i], cex = 0.72, col = "#161922")
    if (i < length(xs)) {
      graphics::arrows(xs[i] + 0.105, 0.51, xs[i + 1L] - 0.105, 0.51, length = 0.08, angle = 22, col = "#4A5264", lwd = 2)
    }
  }
  invisible(path)
}
