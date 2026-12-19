#' Valid inspect-panel relationship kinds
#' @keywords internal
edge_rel_kind_choices <- function() {
  c(
    "Linear" = "linear",
    "Quadratic" = "quadratic",
    "Cubic" = "cubic",
    "Smooth (cubic in model)" = "loess"
  )
}

#' Mapped analysis column for a node, or NA if unmapped
#'
#' Unmapped nodes must not pull analysis data by id/label coincidence.
#' @keywords internal
node_analysis_column <- function(state, node_id) {
  state <- ensure_node_kind_columns(state)
  if (is.na(node_id) || !nzchar(as.character(node_id))) return(NA_character_)
  if (is_interaction_node(state, node_id)) return(NA_character_)
  col <- state$nodes$observed_column[match(node_id, state$nodes$id)]
  if (!is.na(col) && nzchar(as.character(col))) return(as.character(col))
  NA_character_
}

#' Column name used for plotting a node (mapped column, else sim/score key)
#' @keywords internal
node_plot_column <- function(state, node_id) {
  state <- ensure_node_kind_columns(state)
  if (is.na(node_id) || !nzchar(as.character(node_id))) return(NA_character_)
  if (is_interaction_node(state, node_id)) return(NA_character_)
  mapped <- node_analysis_column(state, node_id)
  if (!is.na(mapped) && nzchar(mapped)) return(mapped)
  # Unmapped observed or latent: stable node-id key for simulation / factor scores
  sanitize_id(as.character(node_id))
}

#' Ensure analysis data includes regression factor scores for latents (plots)
#'
#' Recomputes the same CFA regression scores used in the two-step path stage
#' (`attach_latent_factor_scores`) when score columns are missing.
#' @keywords internal
enrich_data_with_factor_scores <- function(state, data, score_method = "own") {
  if (is.null(data) || !nrow(data)) return(data)
  state <- ensure_node_kind_columns(state)
  if (!model_uses_latents(state, state$edges)) return(data)
  meas <- state$edges[state$edges$type == "measurement", , drop = FALSE]
  if (!nrow(meas)) return(data)
  score_method <- normalize_latent_score_method(score_method, state)
  latent_ids <- unique(as.character(meas$from))
  score_nms <- vapply(latent_ids, function(id) lavaan_var_name(state, id), character(1))
  if (all(score_nms %in% names(data))) {
    ok <- vapply(score_nms, function(nm) {
      any(is.finite(suppressWarnings(as.numeric(data[[nm]]))))
    }, logical(1))
    if (all(ok)) return(data)
  }
  tryCatch(
    attach_latent_factor_scores(state, data, score_method = score_method)$data,
    error = function(e) {
      if (exists("smt_debug", mode = "function")) {
        smt_debug("enrich_data_with_factor_scores failed: ", e$message)
      }
      data
    }
  )
}

#' Axis label for a plotted node (marks latent scores)
#' @keywords internal
node_plot_label <- function(state, node_id) {
  lab <- node_display_name(state, node_id)
  if (is_latent_node(state, node_id)) paste0(lab, " (score)") else lab
}

#' Prior band for an unstandardized slope Normal(b, σ_b)
#'
#' Matches Simulate when `intercept` is the DV's `sim_intercept`:
#' - linear: `y = a + b · (x − x̄)` (centered predictor, same as sim)
#' - quadratic/cubic: `y = a + b₁ x + b₂ x_c² (+ b₃ x_c³)` with
#'   `x_c = x − x̄` (same as [`expand_continuous_predictor`] / poly sim).
#'
#' If `intercept` is not finite, falls back to `a = ȳ` so the band still
#' sits on the plotted cloud. The ±1 SD ribbon uses the **linear** SD only.
#' @keywords internal
edge_prior_line_data <- function(x, y, prior_mean, prior_sd = 1,
                                 prior_mean2 = 0, prior_mean3 = 0,
                                 degree = 1L,
                                 intercept = NULL) {
  if (!is.finite(prior_mean)) return(NULL)
  if (!is.finite(prior_sd) || prior_sd < 0) prior_sd <- 0
  if (!is.finite(prior_mean2)) prior_mean2 <- 0
  if (!is.finite(prior_mean3)) prior_mean3 <- 0
  degree <- as.integer(degree %||% 1L)
  if (!is.finite(degree) || degree < 1L) degree <- 1L
  x <- suppressWarnings(as.numeric(x))
  y <- suppressWarnings(as.numeric(y))
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  if (length(x) < 2L) return(NULL)
  sx <- stats::sd(x)
  if (!is.finite(sx) || sx <= 0) return(NULL)
  mx <- mean(x)
  my <- mean(y)
  a <- if (is.finite(intercept)) as.numeric(intercept) else my
  if (degree < 2L) {
    xr <- range(x)
    dx <- xr - mx
    return(data.frame(
      x_plot = xr,
      y_plot = a + prior_mean * dx,
      ymin = a + (prior_mean - prior_sd) * dx,
      ymax = a + (prior_mean + prior_sd) * dx,
      stringsAsFactors = FALSE
    ))
  }
  xr <- range(x)
  xg <- seq(xr[[1]], xr[[2]], length.out = 51L)
  xc <- xg - mx
  # Match poly sim / expand: linear on raw x, powers on centered x
  y0 <- a + prior_mean * xg + prior_mean2 * xc^2
  if (degree >= 3L) y0 <- y0 + prior_mean3 * xc^3
  data.frame(
    x_plot = xg,
    y_plot = y0,
    ymin = y0 - prior_sd * abs(xc),
    ymax = y0 + prior_sd * abs(xc),
    stringsAsFactors = FALSE
  )
}

#' Gray prior mean line + ±1 SD ribbon for continuous-x plots
#' @keywords internal
edge_prior_overlay_layers <- function(line_df) {
  if (is.null(line_df) || !nrow(line_df)) return(list())
  layers <- list()
  if (all(c("ymin", "ymax") %in% names(line_df)) &&
        any(is.finite(line_df$ymin)) && any(is.finite(line_df$ymax)) &&
        !isTRUE(all.equal(line_df$ymin, line_df$ymax))) {
    layers[[length(layers) + 1L]] <- ggplot2::geom_ribbon(
      data = line_df,
      ggplot2::aes(x = .data$x_plot, ymin = .data$ymin, ymax = .data$ymax),
      fill = "#8E8E93",
      alpha = 0.18,
      inherit.aes = FALSE
    )
  }
  layers[[length(layers) + 1L]] <- ggplot2::geom_line(
    data = line_df,
    ggplot2::aes(x = .data$x_plot, y = .data$y_plot),
    color = "#8E8E93",
    linetype = "dashed",
    linewidth = 0.9,
    inherit.aes = FALSE
  )
  layers
}

#' Interaction partners for a main-effect edge into the same DV
#'
#' Finds × nodes that wire `from_id` and also have a structural edge into
#' `to_id` (optionally matching `to_level`). Returns the other factor(s).
#' @return List of lists with `ix_id`, `partner_id`, `partner_wire_level`.
#' @keywords internal
main_effect_interaction_partners <- function(state, from_id, to_id,
                                             to_level = NA_character_) {
  state <- ensure_edge_to_port(state)
  state <- ensure_node_kind_columns(state)
  if (is.na(from_id) || !nzchar(from_id) || is.na(to_id) || !nzchar(to_id)) {
    return(list())
  }
  ix_ids <- state$nodes$id[
    vapply(state$nodes$id, function(id) is_interaction_node(state, id), logical(1))
  ]
  if (!length(ix_ids)) return(list())

  to_level <- if (is.null(to_level) || is.na(to_level) || !nzchar(as.character(to_level))) {
    NA_character_
  } else {
    as.character(to_level)
  }

  out <- list()
  for (ix in ix_ids) {
    fac <- interaction_factors(state, ix)
    if (identical(fac$a, from_id)) {
      partner_id <- fac$b
      partner_wire_level <- fac$level_b
    } else if (identical(fac$b, from_id)) {
      partner_id <- fac$a
      partner_wire_level <- fac$level_a
    } else {
      next
    }
    if (is.na(partner_id) || !nzchar(as.character(partner_id))) next

    outs <- which(
      state$edges$from == ix &
        state$edges$to == to_id &
        !state$edges$type %in% c("measurement", "definitional")
    )
    if (!length(outs)) next
    if (!is.na(to_level) && "to_level" %in% names(state$edges)) {
      tl <- as.character(state$edges$to_level[outs])
      outs <- outs[is.na(tl) | !nzchar(tl) | tl == to_level]
      if (!length(outs)) next
    }

    out[[length(out) + 1L]] <- list(
      ix_id = ix,
      partner_id = as.character(partner_id),
      partner_wire_level = if (is.na(partner_wire_level) || !nzchar(as.character(partner_wire_level))) {
        NA_character_
      } else {
        as.character(partner_wire_level)
      }
    )
  }
  out
}

#' Row mask: partner at interaction reference (base / centered 0)
#'
#' @param sd_mult Half-width in SD units for continuous partners. `Inf` keeps
#'   all finite values (factors still use exact base). Used when intersecting
#'   several continuous holds would otherwise empty the plot.
#' @keywords internal
partner_reference_row_mask <- function(state, data, partner_id,
                                       sd_mult = 0.25) {
  n <- if (is.null(data)) 0L else nrow(data)
  empty <- list(ok = logical(n), label = NULL, n_keep = 0L, kind = NA_character_)
  if (!n) return(empty)
  col <- node_plot_column(state, partner_id)
  lab <- node_plot_label(state, partner_id)
  if (is.na(col) || !nzchar(col) || !col %in% names(data)) {
    return(list(ok = rep(TRUE, n), label = NULL, n_keep = n, kind = "missing"))
  }
  x <- data[[col]]
  kind <- classify_variable(x)

  if (kind %in% c("binary", "categorical")) {
    coding <- tryCatch(
      variable_coding_for_node(state, partner_id, data),
      error = function(e) NULL
    )
    base <- if (!is.null(coding) && !is.na(coding$base) && nzchar(coding$base)) {
      as.character(coding$base)
    } else {
      meta <- node_factor_coding(state, partner_id)
      if (!is.na(meta$base) && nzchar(meta$base)) {
        as.character(meta$base)
      } else if (is.factor(x)) {
        levels(droplevels(x))[[1]]
      } else {
        sort(unique(as.character(stats::na.omit(x))))[[1]]
      }
    }
    ok <- !is.na(x) & as.character(x) == as.character(base)
    list(
      ok = ok,
      label = sprintf("%s = %s", lab, base),
      n_keep = sum(ok, na.rm = TRUE),
      kind = kind
    )
  } else {
    xv <- suppressWarnings(as.numeric(x))
    mu <- mean(xv, na.rm = TRUE)
    s <- stats::sd(xv, na.rm = TRUE)
    if (!is.finite(mu)) {
      return(list(ok = rep(FALSE, n), label = NULL, n_keep = 0L, kind = "continuous"))
    }
    if (!is.finite(s) || s <= 0) s <- 1
    if (!is.finite(sd_mult) || sd_mult >= 1e6) {
      ok <- is.finite(xv)
      band_lab <- "all"
    } else {
      ok <- is.finite(xv) & abs(xv - mu) <= sd_mult * s
      # Single-covariate fallback: central quantile band when the SD window is tiny
      if (sum(ok, na.rm = TRUE) < 10L && sd_mult <= 0.25) {
        qs <- stats::quantile(xv, probs = c(0.4, 0.6), na.rm = TRUE, names = FALSE)
        ok <- is.finite(xv) & xv >= qs[[1]] & xv <= qs[[2]]
        band_lab <- "central 20%"
      } else {
        band_lab <- sprintf("\u00b1%.2g SD", sd_mult)
      }
    }
    list(
      ok = ok,
      label = sprintf("%s \u2248 mean (centered 0, %s)", lab, band_lab),
      n_keep = sum(ok, na.rm = TRUE),
      kind = "continuous"
    )
  }
}

#' Other predictors in the same DV equation to hold at reference
#'
#' For a focal structural edge `from_id → to_id`, returns node ids that should
#' be fixed when plotting the conditional effect (interaction partners and
#' any other co-predictors into the same DV / response level).
#' @keywords internal
co_predictor_ids_to_hold <- function(state, from_id, to_id,
                                     to_level = NA_character_) {
  state <- ensure_edge_to_port(state)
  state <- ensure_node_kind_columns(state)
  if (is.na(from_id) || !nzchar(from_id) || is.na(to_id) || !nzchar(to_id)) {
    return(character())
  }
  if (!nrow(state$edges)) return(character())

  to_level <- if (is.null(to_level) || is.na(to_level) || !nzchar(as.character(to_level))) {
    NA_character_
  } else {
    as.character(to_level)
  }

  hits <- which(
    state$edges$to == to_id &
      !state$edges$type %in% c("measurement", "definitional")
  )
  if (!length(hits)) return(character())
  if (!is.na(to_level) && "to_level" %in% names(state$edges)) {
    tl <- as.character(state$edges$to_level[hits])
    hits <- hits[is.na(tl) | !nzchar(tl) | tl == to_level]
  }
  if (!length(hits)) return(character())

  # Factors of the focal interaction (when plotting × → DV) stay free
  focal_free <- character()
  if (is_interaction_node(state, from_id)) {
    fac <- interaction_factors(state, from_id)
    focal_free <- unique(c(fac$a, fac$b))
    focal_free <- focal_free[!is.na(focal_free) & nzchar(as.character(focal_free))]
  }

  ids <- character()
  for (i in hits) {
    fr <- as.character(state$edges$from[[i]])
    if (identical(fr, as.character(from_id))) next
    if (is_interaction_node(state, fr)) {
      fac <- interaction_factors(state, fr)
      for (fid in c(fac$a, fac$b)) {
        if (is.na(fid) || !nzchar(as.character(fid))) next
        if (identical(as.character(fid), as.character(from_id))) next
        if (as.character(fid) %in% focal_free) next
        ids <- c(ids, as.character(fid))
      }
    } else {
      if (fr %in% focal_free) next
      ids <- c(ids, fr)
    }
  }
  unique(ids[nzchar(ids)])
}

#' Restrict rows so co-predictors sit at their reference / mean
#'
#' Makes the bivariate link plot match a conditional (partial) effect:
#' other predictors in the DV equation are held at treatment-coded 0 / base
#' or near their mean.
#'
#' Continuous holds start at \pm0.25 SD and widen until `min_keep` rows remain
#' (or all finite values). Exact factor/binary base filters are never relaxed —
#' an empty result then means no cases at those reference levels.
#' @keywords internal
filter_data_at_covariate_reference <- function(state, data, hold_ids,
                                              min_keep = 20L) {
  if (is.null(data) || !nrow(data) || !length(hold_ids)) {
    return(list(
      data = data, note = NULL, labels = character(),
      n_keep = nrow(data) %||% 0L, sd_mult = NA_real_
    ))
  }
  min_keep <- max(1L, as.integer(min_keep))
  # Widen continuous bands until the intersection is usable. Factors stay exact.
  sd_grid <- c(0.25, 0.5, 0.75, 1, 1.5, 2, Inf)
  best <- NULL
  for (sd_mult in sd_grid) {
    ok <- rep(TRUE, nrow(data))
    labels <- character()
    per <- list()
    for (pid in hold_ids) {
      m <- partner_reference_row_mask(state, data, pid, sd_mult = sd_mult)
      ok <- ok & m$ok
      per[[pid]] <- m$n_keep
      if (!is.null(m$label) && nzchar(m$label)) labels <- c(labels, m$label)
    }
    n_keep <- sum(ok, na.rm = TRUE)
    best <- list(
      ok = ok,
      labels = unique(labels),
      n_keep = n_keep,
      sd_mult = sd_mult,
      per = per
    )
    if (n_keep >= min_keep) break
  }
  labels <- best$labels
  note <- if (length(labels)) {
    paste0("holding ", paste(labels, collapse = ", "))
  } else {
    NULL
  }
  if (exists("smt_debug", mode = "function")) {
    smt_debug(
      "covar_ref filter | hold=", paste(hold_ids, collapse = ","),
      " sd_mult=", best$sd_mult,
      " n_keep=", best$n_keep, "/", nrow(data),
      " per=", paste(names(best$per), best$per, sep = "=", collapse = ";"),
      " min_keep=", min_keep
    )
  }
  list(
    data = data[best$ok, , drop = FALSE],
    note = note,
    labels = labels,
    n_keep = best$n_keep,
    sd_mult = best$sd_mult
  )
}

#' @keywords internal
filter_data_at_interaction_reference <- function(state, data, partners) {
  hold_ids <- unique(vapply(partners, function(p) {
    as.character(p$partner_id %||% NA_character_)
  }, character(1)))
  hold_ids <- hold_ids[!is.na(hold_ids) & nzchar(hold_ids)]
  filter_data_at_covariate_reference(state, data, hold_ids)
}

#' Build a ggplot for one edge's observed relationship
#'
#' @param state Model state (estimates used in subtitle when present).
#' @param data Analysis data frame.
#' @param edge_id Edge id to plot.
#' @param show_fit If TRUE, overlay the chosen relationship smooth / group means.
#' @param rel_kind One of linear / quadratic / cubic / loess / none.
#' @param prior_mean Optional override for the unstandardized expected slope `b`
#'   (defaults to the edge's stored prior mean).
#' @param prior_sd Optional override for prior uncertainty (SD).
#' @param prior_mean2,prior_mean3 Optional poly-term prior means (quadratic/cubic).
#' @param simulated If TRUE, titles say "simulated X → Y" (sim fallback data).
#' @return A ggplot object, or NULL if the edge cannot be plotted.
#' @keywords internal
edge_relationship_plot <- function(state, data, edge_id,
                                   show_fit = FALSE,
                                   rel_kind = NULL,
                                   prior_mean = NULL,
                                   prior_sd = NULL,
                                   prior_mean2 = NULL,
                                   prior_mean3 = NULL,
                                   simulated = FALSE,
                                   latent_score_method = "own",
                                   fit = NULL,
                                   points_mode = "observed") {
  points_mode <- normalize_edge_plot_points(points_mode)
  if (is.null(state) || is.null(data) || is.null(edge_id) || !nzchar(edge_id)) {
    return(NULL)
  }
  idx <- match(edge_id, state$edges$id)
  if (is.na(idx)) return(NULL)

  from_id <- state$edges$from[idx]
  to_id <- state$edges$to[idx]
  level <- if ("level" %in% names(state$edges)) state$edges$level[idx] else NA_character_
  etype <- state$edges$type[idx]
  est <- state$edges$estimate[idx]
  est_std <- if ("estimate_std" %in% names(state$edges)) state$edges$estimate_std[idx] else NA_real_
  if (is.null(rel_kind) || !nzchar(as.character(rel_kind))) {
    rel_kind <- if ("rel_kind" %in% names(state$edges)) state$edges$rel_kind[idx] else "linear"
  }
  if (is.na(rel_kind) || !nzchar(rel_kind)) rel_kind <- "linear"
  pr <- edge_prior(state, edge_id)
  if (is.null(prior_mean) || !is.finite(prior_mean)) prior_mean <- pr$mean
  if (is.null(prior_sd) || !is.finite(prior_sd) || prior_sd <= 0) prior_sd <- pr$sd
  if (is.null(prior_mean2) || !is.finite(prior_mean2)) prior_mean2 <- pr$mean2
  if (is.null(prior_mean3) || !is.finite(prior_mean3)) prior_mean3 <- pr$mean3
  # DV sim_intercept anchors the Expected band (centered-x form passes through
  # (x̄, a)). Leave non-finite as NULL so edge_prior_line_data falls back to ȳ.
  prior_intercept <- node_sim_params(state, to_id)$intercept
  if (!is.finite(prior_intercept)) prior_intercept <- NULL
  if (exists("smt_debug", mode = "function")) {
    smt_debug(
      "edge_prior intercept | to=", to_id,
      " a=", if (is.null(prior_intercept)) "NULL(mean_y)" else prior_intercept,
      " simulated=", isTRUE(simulated)
    )
  }

  to_level <- if ("to_level" %in% names(state$edges)) state$edges$to_level[idx] else NA_character_

  if (is_interaction_node(state, to_id)) {
    return(edge_plot_message(
      "Definitional link",
      "This wire feeds the × operator. Click the × → DV link for the interaction plot."
    ))
  }

  # Latents → regression factor scores (same as two-step path stage)
  data <- enrich_data_with_factor_scores(
    state, data, score_method = latent_score_method
  )

  if (is_interaction_node(state, from_id)) {
    return(edge_interaction_plot(
      state, data, from_id, to_id, est, est_std, etype,
      show_fit = show_fit, rel_kind = rel_kind,
      to_level = to_level,
      prior_mean = prior_mean,
      prior_sd = prior_sd,
      simulated = simulated,
      latent_score_method = latent_score_method,
      fit = fit,
      points_mode = points_mode
    ))
  }

  from_col <- node_plot_column(state, from_id)
  to_col <- node_plot_column(state, to_id)
  from_lab <- node_plot_label(state, from_id)
  to_lab <- node_plot_label(state, to_id)

  if (is.na(from_col) || !nzchar(from_col) || is.na(to_col) || !nzchar(to_col)) {
    return(edge_plot_message(
      "Cannot plot",
      "This link needs observed variables or a latent with measurement indicators."
    ))
  }
  if (!from_col %in% names(data) || !to_col %in% names(data)) {
    return(edge_plot_message(
      "Missing scores / data",
      "Could not build factor scores for this latent (check measurement links and data)."
    ))
  }

  # Search / pruned models: don't overlay a DV fit that omitted this predictor
  if (isTRUE(show_fit) && !is.null(fit) &&
        !identical(etype, "measurement") &&
        !identical(etype, "definitional")) {
    foc_cols <- predictor_fit_columns(state, fit, from_id)
    if (!length(foc_cols)) {
      return(edge_plot_message(
        "Not in selected model",
        sprintf(
          "This link is not in the fitted equation for %s. Pick an included link, or change framework / search settings.",
          to_lab
        )
      ))
    }
  }

  # Co-predictors: emmeans holds when a fit is available; otherwise subset rows
  hold_ids <- co_predictor_ids_to_hold(
    state, from_id, to_id, to_level = to_level
  )
  effect_kind <- if (length(hold_ids)) "conditional" else "marginal"
  effect_caption <- NULL
  hold_at <- list()
  use_emmeans <- !is.null(fit) && isTRUE(show_fit)
  if (length(hold_ids) && use_emmeans) {
    hs <- emmeans_hold_specs(state, data, fit, hold_ids)
    hold_at <- hs$at
    effect_caption <- edge_plot_effect_caption(effect_kind, hs$labels)
    if (exists("smt_debug", mode = "function")) {
      smt_debug(
        "edge_plot emmeans hold | from=", from_id, " to=", to_id,
        " hold=", paste(hold_ids, collapse = ","),
        " at_names=", paste(names(hold_at), collapse = ",")
      )
    }
  } else if (length(hold_ids)) {
    filt <- filter_data_at_covariate_reference(state, data, hold_ids)
    if (exists("smt_debug", mode = "function")) {
      smt_debug(
        "edge_plot covar hold | from=", from_id, " to=", to_id,
        " hold=", paste(hold_ids, collapse = ","),
        " n_keep=", filt$n_keep %||% 0L,
        " sd_mult=", filt$sd_mult %||% NA_real_
      )
    }
    if (is.null(filt$data) || !nrow(filt$data)) {
      labs <- vapply(hold_ids, function(id) node_plot_label(state, id), character(1))
      return(edge_plot_message(
        "No data at covariate reference",
        sprintf(
          "Conditional-effect plot needs cases with %s at reference (0 / base / mean).",
          paste(labs, collapse = " and ")
        )
      ))
    }
    data <- filt$data
    effect_caption <- edge_plot_effect_caption(effect_kind, filt$labels)
  } else {
    effect_caption <- edge_plot_effect_caption(effect_kind, character())
  }
  if (identical(points_mode, "partial") && is.null(fit)) {
    effect_caption <- paste0(
      effect_caption %||% "",
      if (nzchar(effect_caption %||% "")) " · " else "",
      "partial residuals need a Run fit (showing observed)"
    )
    points_mode <- "observed"
  }

  df <- data.frame(
    x_raw = data[[from_col]],
    y_raw = data[[to_col]],
    stringsAsFactors = FALSE
  )
  df <- df[stats::complete.cases(df), , drop = FALSE]
  if (!nrow(df)) {
    return(edge_plot_message("No data", "No complete cases for this pair."))
  }

  x_kind <- classify_variable(df$x_raw)
  y_kind <- classify_variable(df$y_raw)
  y_family <- tryCatch(
    resolve_outcome_family(state, data, to_id),
    error = function(e) node_outcome_family(state, to_id)
  )
  # Ordinal DV (clm/clmm/brms cumulative): plot category scores 1…K, not
  # one-vs-rest ports required for unordered multinomial splits.
  if (identical(y_family, "ordinal")) {
    df$y_raw <- tryCatch(
      as.numeric(as_ordered_outcome(df$y_raw, yname = to_lab)),
      error = function(e) as.numeric(df$y_raw)
    )
    y_kind <- "continuous"
  } else if (identical(y_kind, "categorical")) {
    # Split categorical DV: plot one-vs-rest for the wired response level
    if (is.na(to_level) || !nzchar(to_level)) {
      return(edge_plot_message(
        "Pick a response level",
        "Wire this link into a left-hand category port on the DV (split one-vs-rest)."
      ))
    }
    df$y_raw <- as.integer(as.character(df$y_raw) == as.character(to_level))
    y_kind <- "binary"
    to_lab <- dv_outcome_lhs(to_lab, to_level)
  } else if (identical(y_kind, "continuous")) {
    y_tr <- node_dv_transform(state, to_id)
    if (!identical(y_tr, "none")) {
      y_bounds <- node_dv_transform_bounds(state, to_id)
      df$y_raw <- apply_dv_transform(
        df$y_raw, y_tr, yname = to_lab,
        min = y_bounds$min, max = y_bounds$max
      )
      to_lab <- dv_transform_lhs(to_lab, y_tr)
    }
  }
  subtitle <- edge_plot_subtitle(
    est, est_std, etype, level, show_fit, rel_kind,
    prior_mean = prior_mean, prior_sd = prior_sd,
    prior_mean2 = prior_mean2, prior_mean3 = prior_mean3
  )
  title <- edge_plot_effect_title(
    from_lab, to_lab, effect = effect_kind, simulated = simulated
  )

  if (!is.na(level) && nzchar(level) && identical(x_kind, "categorical")) {
    meta <- node_factor_coding(state, from_id)
    df$x_raw <- coerce_with_factor_coding(
      df$x_raw, base = meta$base, levels_order = meta$levels, ordered = meta$ordered
    )
    coding <- variable_coding(
      df$x_raw, base = meta$base, levels_order = meta$levels
    )
    base <- coding$base
    # Only contrast level vs reference — drop remaining levels (no residual "other" bin)
    xr <- as.character(df$x_raw)
    keep <- xr %in% c(base, level)
    df <- df[keep, , drop = FALSE]
    if (!nrow(df)) {
      return(edge_plot_message(
        "No data",
        sprintf("No cases in levels '%s' or '%s'.", level, base)
      ))
    }
    df$x_plot <- factor(as.character(df$x_raw), levels = unique(c(base, level)))
    x_label <- sprintf("%s (%s vs %s)", from_lab, level, base)
    return(edge_plot_group(
      df, to_lab, y_kind, x_label, subtitle,
      highlight = level, show_fit = show_fit, simulated = simulated,
      effect = effect_kind, caption = effect_caption, title_override = title,
      fit = fit, focal = from_col, hold_at = hold_at, points_mode = points_mode
    ))
  }

  if (identical(x_kind, "categorical")) {
    meta_ord <- node_factor_coding(state, from_id)
    deg_plot <- rel_kind_degree(rel_kind)
    # Ordered + polynomial: keep level boxplots; overlay curved poly fit/prior
    if (isTRUE(meta_ord$ordered) && deg_plot >= 2L) {
      # Ordinal axis = factor_levels order (same as ordered_level_scores), not
      # base-first treatment coding — otherwise the curve misaligns with boxes.
      levs <- merge_level_order(meta_ord$levels, data_levels_chr(df$x_raw))
      if (!length(levs)) {
        coding_ord <- variable_coding(
          df$x_raw,
          base = meta_ord$base,
          levels_order = meta_ord$levels,
          force_factor = TRUE
        )
        levs <- coding_ord$all_levels
      }
      df$x_plot <- factor(as.character(df$x_raw), levels = levs)
      return(edge_plot_ordered_poly(
        df = df,
        from_lab = from_lab,
        to_lab = to_lab,
        y_kind = y_kind,
        title = title,
        subtitle = subtitle,
        caption = effect_caption,
        show_fit = show_fit,
        rel_kind = rel_kind,
        prior_mean = prior_mean,
        prior_sd = prior_sd,
        prior_mean2 = prior_mean2,
        prior_mean3 = prior_mean3,
        prior_intercept = prior_intercept,
        fit = fit,
        focal = from_col,
        levels_order = levs,
        base = meta_ord$base,
        points_mode = points_mode,
        effect = effect_kind,
        simulated = simulated
      ))
    }
    df$x_plot <- if (is.factor(df$x_raw)) droplevels(df$x_raw) else factor(df$x_raw)
    return(edge_plot_group(
      df, to_lab, y_kind, from_lab, subtitle,
      highlight = NULL, show_fit = show_fit, simulated = simulated,
      effect = effect_kind, caption = effect_caption, title_override = title,
      fit = fit, focal = from_col, hold_at = hold_at, points_mode = points_mode
    ))
  }

  if (identical(x_kind, "binary")) {
    df$x_plot <- factor(as_binary01(df$x_raw), levels = c(0, 1), labels = c("0", "1"))
    return(edge_plot_group(
      df, to_lab, y_kind, from_lab, subtitle,
      highlight = NULL, show_fit = show_fit, simulated = simulated,
      effect = effect_kind, caption = effect_caption, title_override = title,
      fit = fit, focal = from_col, hold_at = hold_at, points_mode = points_mode
    ))
  }

  # Continuous predictor
  edge_plot_continuous(
    df = df,
    from_lab = from_lab,
    to_lab = to_lab,
    y_kind = y_kind,
    title = title,
    subtitle = subtitle,
    caption = effect_caption,
    show_fit = show_fit,
    rel_kind = rel_kind,
    prior_mean = prior_mean,
    prior_sd = prior_sd,
    prior_mean2 = prior_mean2,
    prior_mean3 = prior_mean3,
    prior_intercept = prior_intercept,
    fit = fit,
    focal = from_col,
    hold_at = hold_at,
    points_mode = points_mode
  )
}

#' Continuous-X link plot (observed / partial / none + emmeans or smooth)
#' @keywords internal
edge_plot_continuous <- function(df, from_lab, to_lab, y_kind, title, subtitle,
                                 caption, show_fit, rel_kind, prior_mean, prior_sd,
                                 prior_mean2 = 0, prior_mean3 = 0,
                                 prior_intercept = NULL,
                                 fit = NULL, focal = NULL, hold_at = list(),
                                 points_mode = "observed") {
  points_mode <- normalize_edge_plot_points(points_mode)
  y_binary <- identical(y_kind, "binary")
  df$x_plot <- as.numeric(df$x_raw)
  if (y_binary) {
    df$y_plot <- as_binary01(df$y_raw)
    y_lab <- sprintf("P(%s = 1)", to_lab)
  } else {
    df$y_plot <- as.numeric(df$y_raw)
    y_lab <- to_lab
  }

  # Point cloud
  pts <- NULL
  if (identical(points_mode, "partial") && !is.null(fit) && !is.null(focal)) {
    pts <- partial_residual_xy(fit, focal)
    if (!is.null(pts)) {
      caption <- paste0(
        caption %||% "",
        if (nzchar(caption %||% "")) " · " else "",
        "partial residuals"
      )
    }
  }
  if (is.null(pts) && !identical(points_mode, "none")) {
    pts <- data.frame(x = df$x_plot, y = df$y_plot, stringsAsFactors = FALSE)
    pts <- pts[stats::complete.cases(pts), , drop = FALSE]
  }

  # Fit overlay: poly-aware predict when degree ≥ 2 (emmeans holds X_p2 fixed),
  # else emmeans when available, else bivariate smooth
  curve_df <- NULL
  if (isTRUE(show_fit) && !is.null(fit) && !is.null(focal) && nzchar(focal)) {
    x_rng <- range(df$x_plot, na.rm = TRUE)
    if (all(is.finite(x_rng)) && diff(x_rng) > 0) {
      x_grid <- seq(x_rng[[1]], x_rng[[2]], length.out = 51L)
    } else {
      x_grid <- stats::median(df$x_plot, na.rm = TRUE)
    }
    deg_fit <- rel_kind_degree(rel_kind)
    if (deg_fit >= 2L) {
      curve_df <- poly_edge_curve_data(
        fit, focal, x_grid = x_grid, y_binary = y_binary
      )
      if (exists("smt_debug", mode = "function")) {
        smt_debug(
          "edge_plot_continuous poly curve | focal=", focal,
          " deg=", deg_fit,
          " n=", if (is.null(curve_df)) 0L else nrow(curve_df)
        )
      }
    } else {
      curve_df <- emmeans_edge_curve(
        fit, focal, hold_at = hold_at, x_grid = x_grid
      )
    }
  }

  # Linear Expected-b band is on the plotted y scale. Skip it when the fit
  # curve is a non-identity link response (beta / binomial / …) or ordinal
  # mean-class — otherwise prior_sd ≈ 1 blows the axis to ±2 around unit data.
  show_prior_band <- !path_fit_use_response_scale(fit, y_binary = y_binary) &&
    !inherits(fit, c("clm", "clmm"))
  prior_line <- NULL
  if (isTRUE(show_prior_band)) {
    prior_y <- if (!is.null(pts) && nrow(pts)) pts$y else df$y_plot
    prior_x <- if (!is.null(pts) && nrow(pts)) pts$x else df$x_plot
    prior_line <- edge_prior_line_data(
      prior_x, prior_y, prior_mean, prior_sd = prior_sd,
      prior_mean2 = prior_mean2, prior_mean3 = prior_mean3,
      degree = rel_kind_degree(rel_kind),
      intercept = prior_intercept
    )
  }

  # Base data for ggplot scale when points are hidden
  base_df <- if (!is.null(pts) && nrow(pts)) {
    pts
  } else if (!is.null(curve_df) && nrow(curve_df)) {
    data.frame(x = curve_df$x, y = curve_df$y, stringsAsFactors = FALSE)
  } else {
    data.frame(x = df$x_plot, y = df$y_plot, stringsAsFactors = FALSE)
  }

  p <- ggplot2::ggplot(base_df, ggplot2::aes(x = .data$x, y = .data$y))
  if (!is.null(pts) && nrow(pts) && !identical(points_mode, "none")) {
    if (y_binary && identical(points_mode, "observed")) {
      p <- p + ggplot2::geom_jitter(
        data = pts,
        ggplot2::aes(x = .data$x, y = .data$y),
        inherit.aes = FALSE,
        height = 0.04, width = 0, alpha = 0.35, size = 1.6, color = "#2E86AB"
      )
    } else {
      p <- p + ggplot2::geom_point(
        data = pts,
        ggplot2::aes(x = .data$x, y = .data$y),
        inherit.aes = FALSE,
        alpha = 0.35, size = 1.8, color = "#2E86AB"
      )
    }
  }
  if (y_binary) {
    p <- p + ggplot2::coord_cartesian(ylim = c(-0.05, 1.05))
  }
  p <- p +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = from_lab,
      y = y_lab
    ) +
    edge_plot_theme()
  for (ly in edge_prior_overlay_layers(prior_line)) p <- p + ly
  if (isTRUE(show_fit)) {
    if (!is.null(curve_df) && nrow(curve_df)) {
      for (ly in emmeans_fit_layers(curve_df, categorical = FALSE, y_binary = y_binary)) {
        p <- p + ly
      }
    } else {
      sm <- edge_smooth_layer(rel_kind, y_binary = y_binary)
      if (!is.null(sm)) {
        # geom_smooth reads mapped x/y aesthetics
        p <- p + sm
      }
    }
  }
  p
}

#' Smooth / polynomial overlay for continuous-x plots
#' @keywords internal
edge_smooth_layer <- function(rel_kind, y_binary = FALSE) {
  if (is.null(rel_kind)) return(NULL)
  col <- if (y_binary) "#C0392B" else "#1F7A4D"
  fill <- if (y_binary) "#C0392B22" else "#1F7A4D22"
  method <- if (y_binary) "glm" else "lm"
  method_args <- if (y_binary) list(family = stats::binomial()) else list()

  formula <- switch(
    rel_kind,
    linear = y ~ x,
    quadratic = y ~ poly(x, 2),
    cubic = y ~ poly(x, 3),
    loess = y ~ x,
    y ~ x
  )
  if (identical(rel_kind, "loess")) {
    if (y_binary) {
      # LOESS not ideal for binary; fall back to linear logit
      method <- "glm"
      method_args <- list(family = stats::binomial())
      formula <- y ~ x
    } else {
      method <- "loess"
      method_args <- list()
    }
  }

  ggplot2::geom_smooth(
    method = method,
    formula = formula,
    method.args = method_args,
    se = TRUE,
    color = col,
    fill = fill,
    linewidth = 1
  )
}

#' Title for link plots: Conditional / Marginal / Interaction effects
#' @keywords internal
edge_plot_effect_title <- function(from_lab, to_lab,
                                   effect = c("conditional", "marginal", "interaction"),
                                   simulated = FALSE,
                                   moderator_lab = NULL) {
  effect <- match.arg(effect)
  pair <- if (identical(effect, "interaction") &&
                !is.null(moderator_lab) && nzchar(moderator_lab)) {
    paste(from_lab, "\u00D7", moderator_lab, "\u2192", to_lab)
  } else {
    paste0(from_lab, " \u2192 ", to_lab)
  }
  prefix <- switch(
    effect,
    conditional = "Conditional effect",
    marginal = "Marginal effect",
    interaction = "Conditional effects"
  )
  core <- paste0(prefix, ": ", pair)
  if (isTRUE(simulated)) paste("simulated", core) else core
}

#' Caption clarifying what the link plot represents
#' @keywords internal
edge_plot_effect_caption <- function(effect = c("conditional", "marginal", "interaction"),
                                     hold_labels = character()) {
  effect <- match.arg(effect)
  hold_labels <- hold_labels[!is.na(hold_labels) & nzchar(hold_labels)]
  if (identical(effect, "interaction")) {
    return("Conditional effects (simple slopes) by moderator level")
  }
  if (identical(effect, "conditional") && length(hold_labels)) {
    return(paste0("Conditional effect holding ", paste(hold_labels, collapse = ", ")))
  }
  if (identical(effect, "conditional")) {
    return("Conditional effect (co-predictors at reference)")
  }
  "Marginal effect (no co-predictors in this equation)"
}

#' Ordered factor + polynomial link: level boxplots with curved fit/prior
#'
#' ggplot places factor levels at integer positions 1…k, matching
#' [`ordered_level_scores`], so a numeric poly curve overlays cleanly.
#' @keywords internal
edge_plot_ordered_poly <- function(df, from_lab, to_lab, y_kind, title, subtitle,
                                   caption, show_fit, rel_kind,
                                   prior_mean, prior_sd,
                                   prior_mean2 = 0, prior_mean3 = 0,
                                   prior_intercept = NULL,
                                   fit = NULL, focal = NULL,
                                   levels_order = NULL, base = NULL,
                                   points_mode = "observed",
                                   effect = c("conditional", "marginal"),
                                   simulated = FALSE) {
  effect <- match.arg(effect)
  points_mode <- normalize_edge_plot_points(points_mode)
  if (identical(points_mode, "partial")) points_mode <- "observed"
  y_binary <- identical(y_kind, "binary")
  if (y_binary) {
    df$y_plot <- as_binary01(df$y_raw)
    y_lab <- sprintf("P(%s = 1)", to_lab)
  } else {
    df$y_plot <- as.numeric(df$y_raw)
    y_lab <- to_lab
  }
  df$hl <- "other"
  if (is.null(caption) || !nzchar(caption)) {
    caption <- edge_plot_effect_caption(effect)
  }

  levs <- levels(df$x_plot)
  if (!length(levs) && length(levels_order)) levs <- levels_order
  scores_obs <- ordered_level_scores(
    df$x_raw,
    levels_order = levs,
    base = base
  )
  score_rng <- range(scores_obs, na.rm = TRUE)
  if (!all(is.finite(score_rng))) {
    score_rng <- c(1, max(1L, length(levs)))
  }
  x_grid <- if (diff(score_rng) > 0) {
    seq(score_rng[[1]], score_rng[[2]], length.out = 51L)
  } else {
    score_rng[[1]]
  }

  curve_df <- NULL
  if (isTRUE(show_fit) && !is.null(fit) && !is.null(focal) && nzchar(focal)) {
    curve_df <- poly_edge_curve_data(
      fit, focal, x_grid = x_grid, y_binary = y_binary
    )
    if (exists("smt_debug", mode = "function")) {
      smt_debug(
        "edge_plot_ordered_poly | focal=", focal,
        " deg=", rel_kind_degree(rel_kind),
        " n_curve=", if (is.null(curve_df)) 0L else nrow(curve_df),
        " n_lev=", length(levs)
      )
    }
  }

  prior_line <- edge_prior_line_data(
    scores_obs, df$y_plot, prior_mean, prior_sd = prior_sd,
    prior_mean2 = prior_mean2, prior_mean3 = prior_mean3,
    degree = rel_kind_degree(rel_kind),
    intercept = prior_intercept
  )
  if (exists("smt_debug", mode = "function")) {
    smt_debug(
      "edge_prior poly | intercept=", prior_intercept,
      " mean=", prior_mean, " mean2=", prior_mean2,
      " y_range=", if (is.null(prior_line)) "NULL" else paste(round(range(prior_line$y_plot), 2), collapse = "..")
    )
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x_plot, y = .data$y_plot))
  if (!identical(points_mode, "none")) {
    if (y_binary) {
      p <- p +
        ggplot2::geom_jitter(
          height = 0.04, width = 0.12, alpha = 0.35, size = 1.6,
          color = "#2E86AB"
        )
    } else {
      p <- p +
        ggplot2::geom_jitter(
          width = 0.12, alpha = 0.35, size = 1.4, color = "#2E86AB"
        ) +
        ggplot2::scale_fill_manual(values = c(focus = "#D9C7F5", other = "#E8EEF5"))
    }
  }
  if (y_binary) {
    p <- p + ggplot2::coord_cartesian(ylim = c(-0.05, 1.05))
  }
  p <- p +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = from_lab,
      y = y_lab
    ) +
    edge_plot_theme()

  # Boxplots / means under the curve
  if (!identical(points_mode, "none") && !y_binary) {
    p <- p +
      ggplot2::geom_boxplot(
        width = 0.55, outlier.alpha = 0.35, color = "#4A5568",
        ggplot2::aes(fill = .data$hl), show.legend = FALSE, alpha = 0.55
      )
  } else if (y_binary && isTRUE(show_fit) && is.null(curve_df)) {
    p <- p +
      ggplot2::stat_summary(fun = mean, geom = "point", size = 3, color = "#C0392B") +
      ggplot2::stat_summary(
        fun.data = mean_se_fun, geom = "errorbar", width = 0.15, color = "#C0392B"
      )
  }

  for (ly in edge_prior_overlay_layers(prior_line)) p <- p + ly
  if (isTRUE(show_fit)) {
    if (!is.null(curve_df) && nrow(curve_df)) {
      for (ly in emmeans_fit_layers(curve_df, categorical = FALSE, y_binary = y_binary)) {
        p <- p + ly
      }
    } else if (!y_binary) {
      p <- p +
        ggplot2::stat_summary(fun = mean, geom = "point", size = 2.8, color = "#1F7A4D")
    }
  }
  p
}

edge_plot_group <- function(df, to_lab, y_kind, x_label, subtitle,
                            highlight = NULL, show_fit = FALSE,
                            simulated = FALSE,
                            effect = c("conditional", "marginal"),
                            caption = NULL,
                            title_override = NULL,
                            fit = NULL,
                            focal = NULL,
                            hold_at = list(),
                            points_mode = "observed") {
  effect <- match.arg(effect)
  points_mode <- normalize_edge_plot_points(points_mode)
  # Partial residuals are for continuous predictors; fall back to observed
  if (identical(points_mode, "partial")) points_mode <- "observed"
  if (!is.null(highlight) && highlight %in% levels(df$x_plot)) {
    df$hl <- ifelse(as.character(df$x_plot) == highlight, "focus", "other")
  } else {
    df$hl <- "other"
  }
  title <- if (!is.null(title_override) && nzchar(title_override)) {
    title_override
  } else {
    edge_plot_effect_title(x_label, to_lab, effect = effect, simulated = simulated)
  }
  if (is.null(caption) || !nzchar(caption)) {
    caption <- edge_plot_effect_caption(effect)
  }

  y_binary <- identical(y_kind, "binary")
  if (y_binary) {
    df$y_plot <- as_binary01(df$y_raw)
    y_lab <- sprintf("P(%s = 1)", to_lab)
  } else {
    df$y_plot <- as.numeric(df$y_raw)
    y_lab <- to_lab
  }

  # emmeans level means for 0/1 (or treatment-dummy) focals
  curve_df <- NULL
  if (isTRUE(show_fit) && !is.null(fit) && !is.null(focal) && nzchar(focal)) {
    lev <- levels(df$x_plot)
    mm_names <- path_model_matrix_names(fit)
    # Direct 0/1 column named like the focal
    if (focal %in% mm_names && all(lev %in% c("0", "1"))) {
      curve_df <- emmeans_edge_curve(
        fit, focal, hold_at = hold_at, x_levels = as.numeric(lev)
      )
      if (!is.null(curve_df)) {
        curve_df$x_lab <- as.character(curve_df$x_lab)
      }
    }
    # Treatment dummy (SMT Var__Level or brms-safe Var_Level): map base→0, level→1
    if (is.null(curve_df) && length(lev) == 2L) {
      dummies <- focal_dummy_columns(fit, focal)
      if (length(dummies) >= 1L) {
        curve_df <- emmeans_edge_curve(
          fit, dummies[[1]], hold_at = hold_at, x_levels = c(0, 1)
        )
        if (!is.null(curve_df) && nrow(curve_df)) {
          # x is 0/1; align labels to plot factor order (base, contrast)
          idx <- match(as.numeric(curve_df$x), c(0, 1))
          curve_df$x_lab <- ifelse(
            is.finite(idx), as.character(lev[idx]), as.character(curve_df$x)
          )
          curve_df$x <- factor(curve_df$x_lab, levels = lev)
        }
      }
    }
    # Omnibus / multi-level: one row per level via treatment-dummy pattern
    if (is.null(curve_df) && length(lev) >= 2L) {
      curve_df <- treatment_dummy_level_curve(
        fit, focal, lev, hold_at = hold_at
      )
    }
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x_plot, y = .data$y_plot))
  if (!identical(points_mode, "none")) {
    if (y_binary) {
      p <- p +
        ggplot2::geom_jitter(
          height = 0.04, width = 0.12, alpha = 0.35, size = 1.6,
          ggplot2::aes(color = .data$hl), show.legend = FALSE
        ) +
        ggplot2::scale_color_manual(values = c(focus = "#5B2C8B", other = "#2E86AB"))
    } else {
      p <- p +
        ggplot2::geom_jitter(
          width = 0.12, alpha = 0.35, size = 1.4, color = "#2E86AB"
        ) +
        ggplot2::scale_fill_manual(values = c(focus = "#D9C7F5", other = "#E8EEF5"))
    }
  }
  if (y_binary) {
    p <- p + ggplot2::coord_cartesian(ylim = c(-0.05, 1.05))
  }
  p <- p +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = x_label,
      y = y_lab
    ) +
    edge_plot_theme()

  if (isTRUE(show_fit)) {
    if (!is.null(curve_df) && nrow(curve_df)) {
      for (ly in emmeans_fit_layers(curve_df, categorical = TRUE, y_binary = y_binary)) {
        p <- p + ly
      }
    } else if (y_binary) {
      p <- p +
        ggplot2::stat_summary(fun = mean, geom = "point", size = 3, color = "#C0392B") +
        ggplot2::stat_summary(
          fun.data = mean_se_fun, geom = "errorbar", width = 0.15, color = "#C0392B"
        )
    } else if (!identical(points_mode, "none")) {
      p <- p +
        ggplot2::geom_boxplot(
          width = 0.55, outlier.alpha = 0.35, color = "#4A5568",
          ggplot2::aes(fill = .data$hl), show.legend = FALSE, alpha = 0.55
        ) +
        ggplot2::stat_summary(fun = mean, geom = "point", size = 2.8, color = "#1F7A4D")
    } else {
      p <- p +
        ggplot2::stat_summary(fun = mean, geom = "point", size = 2.8, color = "#1F7A4D") +
        ggplot2::stat_summary(
          fun.data = mean_se_fun, geom = "errorbar", width = 0.15, color = "#1F7A4D"
        )
    }
  }
  p
}

#' @keywords internal
mean_se_fun <- function(x) {
  x <- x[is.finite(x)]
  m <- mean(x)
  if (!length(x)) return(data.frame(y = NA_real_, ymin = NA_real_, ymax = NA_real_))
  s <- stats::sd(x) / sqrt(length(x))
  if (!is.finite(s)) s <- 0
  data.frame(y = m, ymin = m - s, ymax = m + s)
}

#' Mean ± 95% CI (Student-t) for `stat_summary`
#' @keywords internal
mean_ci95_fun <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (!n) return(data.frame(y = NA_real_, ymin = NA_real_, ymax = NA_real_))
  m <- mean(x)
  if (n < 2L) return(data.frame(y = m, ymin = m, ymax = m))
  se <- stats::sd(x) / sqrt(n)
  if (!is.finite(se)) se <- 0
  tcrit <- stats::qt(0.975, df = n - 1L)
  data.frame(y = m, ymin = m - tcrit * se, ymax = m + tcrit * se)
}

#' Shared dodge width for categorical/binary-X interaction summaries
#' @keywords internal
interaction_cat_dodge_width <- function() 0.55

#' Per-level x offsets matching ggplot2::position_dodge(width)
#' @keywords internal
interaction_group_dodge_offsets <- function(group_levels,
                                            width = interaction_cat_dodge_width()) {
  levs <- as.character(group_levels)
  levs <- levs[!is.na(levs) & nzchar(levs)]
  n <- length(levs)
  if (!n) return(numeric())
  if (n == 1L) return(stats::setNames(0, levs))
  offs <- ((seq_len(n) - 0.5) / n - 0.5) * as.numeric(width)
  stats::setNames(offs, levs)
}

#' Jittered raw points + mean + 95% CI for categorical/binary X interaction plots
#' @keywords internal
interaction_categorical_x_layers <- function(y_binary = FALSE,
                                             dodge = interaction_cat_dodge_width(),
                                             summary = c("mean", "median")) {
  summary <- match.arg(summary)
  fun <- if (identical(summary, "median")) stats::median else mean
  fun.data <- if (identical(summary, "median")) {
    median_iqr_fun
  } else {
    mean_ci95_fun
  }
  list(
    ggplot2::geom_point(
      position = ggplot2::position_jitterdodge(
        jitter.width = 0.16,
        jitter.height = if (isTRUE(y_binary)) 0.035 else 0,
        dodge.width = dodge
      ),
      alpha = 0.2,
      size = 1.45
    ),
    ggplot2::stat_summary(
      fun = fun,
      geom = "point",
      size = 3.8,
      position = ggplot2::position_dodge(width = dodge)
    ),
    ggplot2::stat_summary(
      fun.data = fun.data,
      geom = "errorbar",
      width = 0.16,
      linewidth = 0.75,
      position = ggplot2::position_dodge(width = dodge)
    )
  )
}

#' Median ± IQR for categorical interaction summaries (skewed beta / unit01*)
#' @keywords internal
median_iqr_fun <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (!length(x)) {
    return(data.frame(y = NA_real_, ymin = NA_real_, ymax = NA_real_))
  }
  data.frame(
    y = stats::median(x),
    ymin = unname(stats::quantile(x, 0.25, names = FALSE, type = 7)),
    ymax = unname(stats::quantile(x, 0.75, names = FALSE, type = 7))
  )
}

#' Structural-model simple-slope endpoints at dodged binary-X positions
#'
#' Uses the fitted (or prior) equation
#' `η = α + β_x x + β_z z + β_× x z` with `α` anchored at the reference
#' cell mean on the plot (`x=0`, `z=0`). Lines follow model slopes and need
#' not pass through the other cell means when covariates were adjusted.
#' @keywords internal
interaction_structural_line_df <- function(x, z01, y,
                                           beta_x = 0,
                                           beta_z = 0,
                                           beta_ix = 0,
                                           group_levels = NULL,
                                           link = c("identity", "logit"),
                                           dodge_width = interaction_cat_dodge_width()) {
  link <- match.arg(link)
  if (!is.finite(beta_x)) beta_x <- 0
  if (!is.finite(beta_z)) beta_z <- 0
  if (!is.finite(beta_ix)) beta_ix <- 0
  x <- as.numeric(x)
  z01 <- as.numeric(z01)
  y <- as.numeric(y)
  ok <- is.finite(x) & is.finite(z01) & is.finite(y)
  if (sum(ok) < 2L) return(NULL)
  x <- x[ok]
  z01 <- z01[ok]
  y <- y[ok]
  ref0 <- x <= 0.5 & z01 <= 0.5
  if (sum(ref0) < 1L) return(NULL)
  y_ref0 <- mean(y[ref0])
  if (!is.finite(y_ref0)) return(NULL)

  if (is.null(group_levels) || !length(group_levels)) {
    group_levels <- c("0", "1")
  }
  group_levels <- as.character(group_levels)
  if (!length(group_levels)) return(NULL)
  g_ref <- group_levels[[1]]
  g_act <- if (length(group_levels) >= 2L) group_levels[[2]] else group_levels[[1]]
  offs <- interaction_group_dodge_offsets(group_levels, dodge_width)

  eta0 <- interaction_arrow_to_eta(y_ref0, link)
  xs <- c(0, 1)
  # z = 0 (reference moderator)
  y_ref <- interaction_arrow_from_eta(eta0 + beta_x * xs, link)
  # z = 1 (active moderator)
  y_act <- interaction_arrow_from_eta(
    eta0 + beta_z + (beta_x + beta_ix) * xs,
    link
  )
  off_ref <- unname(offs[[g_ref]])
  off_act <- unname(offs[[g_act]])
  if (length(off_ref) != 1L || !is.finite(off_ref)) off_ref <- 0
  if (length(off_act) != 1L || !is.finite(off_act)) off_act <- 0

  rbind(
    data.frame(
      x = xs + off_ref,
      y = y_ref,
      z = factor(g_ref, levels = group_levels),
      stringsAsFactors = FALSE
    ),
    data.frame(
      x = xs + off_act,
      y = y_act,
      z = factor(g_act, levels = group_levels),
      stringsAsFactors = FALSE
    )
  )
}

#' Fitted simple-slope line endpoints at dodged binary-X positions
#'
#' For continuous DVs, endpoints are cell means (lm) or cell medians
#' (`location = "median"`). Medians track the dense point cloud on skewed
#' beta / unit01* plots where a few high outliers pull the mean off the swarm.
#'
#' @keywords internal
interaction_binary_x_fit_line_df <- function(plot_df,
                                             y_binary = FALSE,
                                             rel_kind = "linear",
                                             group_levels = NULL,
                                             dodge_width = interaction_cat_dodge_width(),
                                             location = c("mean", "median")) {
  location <- match.arg(location)
  if (is.null(plot_df) || !nrow(plot_df)) return(NULL)
  if (is.null(group_levels) || !length(group_levels)) {
    group_levels <- if (is.factor(plot_df$z)) {
      levels(plot_df$z)
    } else {
      unique(as.character(plot_df$z))
    }
  }
  group_levels <- as.character(group_levels)
  offs <- interaction_group_dodge_offsets(group_levels, dodge_width)
  # Only two X levels — higher-order smooths are not identifiable
  sm_rel <- as.character(rel_kind %||% "linear")
  if (isTRUE(y_binary) || sm_rel %in% c("quadratic", "cubic", "loess")) {
    sm_rel <- "linear"
  }
  xs <- c(0, 1)
  out <- list()
  for (g in group_levels) {
    sub <- plot_df[as.character(plot_df$z) == g, , drop = FALSE]
    sub <- sub[is.finite(sub$x) & is.finite(sub$y), , drop = FALSE]
    if (nrow(sub) < 2L) next
    pred <- NULL
    if (isTRUE(y_binary)) {
      fit <- tryCatch(
        stats::glm(y ~ x, data = sub, family = stats::binomial()),
        error = function(e) NULL
      )
      if (!is.null(fit)) {
        pred <- tryCatch(
          as.numeric(stats::predict(fit, newdata = data.frame(x = xs), type = "response")),
          error = function(e) NULL
        )
      }
    } else if (identical(location, "median")) {
      # Connect cell medians — matches the visible swarm on floor-piled beta
      pred <- c(
        stats::median(sub$y[sub$x <= 0.5]),
        stats::median(sub$y[sub$x > 0.5])
      )
    } else {
      fit <- tryCatch(stats::lm(y ~ x, data = sub), error = function(e) NULL)
      if (!is.null(fit)) {
        pred <- tryCatch(
          as.numeric(stats::predict(fit, newdata = data.frame(x = xs))),
          error = function(e) NULL
        )
      }
    }
    if (is.null(pred) || length(pred) != 2L || any(!is.finite(pred))) next
    off <- unname(offs[[g]])
    if (length(off) != 1L || !is.finite(off)) off <- 0
    out[[length(out) + 1L]] <- data.frame(
      x = xs + off,
      y = pred,
      z = factor(g, levels = group_levels),
      stringsAsFactors = FALSE
    )
  }
  if (!length(out)) return(NULL)
  do.call(rbind, out)
}

#' ggplot layers for dodged binary-X fitted simple slopes
#' @keywords internal
interaction_binary_x_fit_layers <- function(fit_df) {
  if (is.null(fit_df) || !nrow(fit_df)) return(list())
  list(
    ggplot2::geom_line(
      data = fit_df,
      ggplot2::aes(
        x = .data$x, y = .data$y,
        color = .data$z, group = .data$z
      ),
      linewidth = 1,
      inherit.aes = FALSE
    )
  )
}

#' @keywords internal
edge_plot_subtitle <- function(est, est_std, etype, level, show_fit = FALSE,
                               rel_kind = "linear", prior_mean = NULL,
                               prior_sd = NULL,
                               prior_mean2 = NULL, prior_mean3 = NULL) {
  parts <- character()
  if (!is.na(etype) && nzchar(etype) && !identical(etype, "definitional")) {
    parts <- c(parts, etype)
  }
  if (!is.na(level) && nzchar(level)) parts <- c(parts, paste0("level: ", level))
  prior_mean <- if (length(prior_mean) == 1L) as.numeric(prior_mean) else NA_real_
  prior_sd <- if (length(prior_sd) == 1L) as.numeric(prior_sd) else NA_real_
  prior_mean2 <- if (length(prior_mean2) == 1L) as.numeric(prior_mean2) else NA_real_
  prior_mean3 <- if (length(prior_mean3) == 1L) as.numeric(prior_mean3) else NA_real_
  est <- if (length(est) == 1L) as.numeric(est) else NA_real_
  est_std <- if (length(est_std) == 1L) as.numeric(est_std) else NA_real_
  if (is.finite(prior_mean)) {
    if (is.finite(prior_sd) && prior_sd > 0) {
      parts <- c(parts, sprintf("expected b = %.2f ± %.2f", prior_mean, prior_sd))
    } else {
      parts <- c(parts, sprintf("expected b = %.2f (dashed)", prior_mean))
    }
  }
  deg_sub <- rel_kind_degree(rel_kind)
  if (deg_sub >= 2L && is.finite(prior_mean2) && abs(prior_mean2) > 1e-12) {
    parts <- c(parts, sprintf("b\u00B2 = %.2f", prior_mean2))
  }
  if (deg_sub >= 3L && is.finite(prior_mean3) && abs(prior_mean3) > 1e-12) {
    parts <- c(parts, sprintf("b\u00B3 = %.2f", prior_mean3))
  }
  if (isTRUE(show_fit) && is.finite(est)) {
    parts <- c(parts, sprintf("b = %.3f", est))
  }
  if (isTRUE(show_fit) && is.finite(est_std)) {
    parts <- c(parts, sprintf("β = %.3f", est_std))
  }
  if (isTRUE(show_fit)) {
    parts <- c(parts, paste0("fit: ", rel_kind))
  } else if (!isTRUE(show_fit)) {
    parts <- c(parts, "raw data (run analysis to overlay fit)")
  }
  if (!length(parts)) return("Bivariate relationship")
  paste(parts, collapse = " · ")
}

#' @keywords internal
edge_plot_theme <- function() {
  ggplot2::theme_minimal(base_size = 12, base_family = "sans") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#2B2B2B"),
      plot.subtitle = ggplot2::element_text(size = 11, color = "#6B6B73"),
      plot.caption = ggplot2::element_text(
        size = 10, color = "#3F6F8A", face = "italic", hjust = 0,
        margin = ggplot2::margin(t = 6)
      ),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#ECECEE"),
      axis.title = ggplot2::element_text(size = 11, color = "#4A4A4A"),
      plot.margin = ggplot2::margin(6, 10, 4, 10)
    )
}

#' Prior or fitted β for a structural main-effect edge into a DV
#' @keywords internal
main_effect_beta_for_dv <- function(state, from_id, to_id,
                                    to_level = NA_character_,
                                    which = c("prior", "estimate")) {
  which <- match.arg(which)
  if (is.null(state) || is.na(from_id) || is.na(to_id)) return(NA_real_)
  if (is_interaction_node(state, from_id) || is_interaction_node(state, to_id)) {
    return(NA_real_)
  }
  hits <- which(
    state$edges$from == from_id &
      state$edges$to == to_id &
      !state$edges$type %in% c("measurement", "definitional")
  )
  if (!length(hits)) return(NA_real_)
  if (!is.na(to_level) && nzchar(as.character(to_level)) &&
        "to_level" %in% names(state$edges)) {
    tl <- as.character(state$edges$to_level[hits])
    hits2 <- hits[is.na(tl) | !nzchar(tl) | tl == as.character(to_level)]
    if (length(hits2)) hits <- hits2
  }
  eid <- state$edges$id[[hits[[1]]]]
  if (identical(which, "prior")) {
    pr <- edge_prior(state, eid)
    return(as.numeric(pr$mean))
  }
  as.numeric(state$edges$estimate[[hits[[1]]]])
}

#' Clamp probabilities away from 0/1 for logit transforms
#' @keywords internal
clamp_prob <- function(p, eps = 1e-6) {
  p <- as.numeric(p)
  p[!is.finite(p)] <- NA_real_
  pmax(eps, pmin(1 - eps, p))
}

#' Link for applying structural βs on an interaction plot
#'
#' Binary / binomial / beta path coefficients live on the logit scale while the
#' plot shows response probabilities / means in (0, 1). Gaussian and ordinal
#' score plots use identity.
#'
#' Prefer the fitted object when present (`glmmTMB` beta, `glm`/`glmer`
#' binomial): that matches the canvas engine even if `y_family` was lost.
#'
#' @keywords internal
edge_plot_effect_link <- function(y_kind = NULL, y_family = NULL,
                                  y_binary = FALSE, state = NULL,
                                  to_id = NULL, fit = NULL) {
  if (isTRUE(y_binary) || identical(y_kind, "binary")) return("logit")
  # Fitted path model is authoritative for the coefficient scale
  if (!is.null(fit) && isTRUE(path_fit_use_response_scale(fit, y_binary = FALSE))) {
    return("logit")
  }
  if (inherits(fit, "glmmTMB")) {
    fam_fit <- tryCatch(
      tolower(as.character(stats::family(fit)$family %||% "")[[1]]),
      error = function(e) ""
    )
    if (grepl("beta", fam_fit, fixed = TRUE)) return("logit")
  }
  # unit01 / unit01_open → response-scale plot; LP is logit for beta
  if (!is.null(state) && !is.null(to_id) && nzchar(as.character(to_id)[[1]])) {
    tr <- tryCatch(
      as.character(node_dv_transform(state, to_id))[[1]],
      error = function(e) "none"
    )
    if (tr %in% c("unit01", "unit01_open")) return("logit")
  }
  fam <- tolower(as.character(y_family %||% "")[[1]])
  if (is.na(fam) || !nzchar(fam) || identical(fam, "auto") ||
        identical(fam, "na")) {
    if (!is.null(state) && !is.null(to_id) && nzchar(as.character(to_id)[[1]])) {
      fam <- tryCatch(
        tolower(as.character(resolve_outcome_family(state, NULL, to_id))[[1]]),
        error = function(e) fam
      )
    }
  }
  if (!is.na(fam) && fam %in% c("binomial", "beta")) return("logit")
  "identity"
}

#' Whether the DV plot is on a (0,1) / probability response scale
#' @keywords internal
edge_plot_is_unit01_response <- function(state = NULL, to_id = NULL,
                                         y_family = NULL, y_binary = FALSE) {
  if (isTRUE(y_binary)) return(TRUE)
  fam <- tolower(as.character(y_family %||% "")[[1]])
  if (!is.na(fam) && fam %in% c("binomial", "beta")) return(TRUE)
  if (!is.null(state) && !is.null(to_id) && nzchar(as.character(to_id)[[1]])) {
    tr <- tryCatch(
      as.character(node_dv_transform(state, to_id))[[1]],
      error = function(e) "none"
    )
    if (tr %in% c("unit01", "unit01_open")) return(TRUE)
  }
  FALSE
}

#' Map plot-scale y to linear predictor (identity or logit)
#' @keywords internal
interaction_arrow_to_eta <- function(y_plot, link = "identity") {
  if (identical(link, "logit")) {
    return(stats::qlogis(clamp_prob(y_plot)))
  }
  as.numeric(y_plot)
}

#' Map linear predictor back to plot scale
#' @keywords internal
interaction_arrow_from_eta <- function(eta, link = "identity") {
  if (identical(link, "logit")) {
    return(stats::plogis(as.numeric(eta)))
  }
  as.numeric(eta)
}

#' Arrow + ghost-line data for interaction correction vs main-effects-only
#'
#' Coefficients (`beta_*`) are on the model linear-predictor scale. For binary
#' and beta DVs the plot is on the response / probability scale, so effects are
#' applied on the logit scale and mapped back with `plogis`.
#'
#' @param x Numeric x-axis values (0/1 if binary; raw if continuous).
#' @param z01 Moderator coded 0/1 (reference = 0).
#' @param y Outcome on the plot scale (probability / (0,1) mean for logit links).
#' @param link `"identity"` or `"logit"` (binomial / beta DV plots).
#' @param active_group Label of the moderator level the correction applies to.
#' @param group_levels Full moderator level order (matches plot colour scale).
#' @return data.frame with ghost start (`x0`,`y0`), arrow (`x`,`y`,`yend`),
#'   `label`, `group`, or NULL.
#' @keywords internal
interaction_correction_arrow_df <- function(x, z01, y,
                                            beta_ix,
                                            beta_x = 0,
                                            beta_z = 0,
                                            x_is_binary = FALSE,
                                            link = c("identity", "logit"),
                                            active_group = NULL,
                                            group_levels = NULL,
                                            end_at_mean = FALSE) {
  link <- match.arg(link)
  if (!is.finite(beta_ix)) return(NULL)
  if (!is.finite(beta_x)) beta_x <- 0
  if (!is.finite(beta_z)) beta_z <- 0
  x <- as.numeric(x)
  z01 <- as.numeric(z01)
  y <- as.numeric(y)
  ok <- is.finite(x) & is.finite(z01) & is.finite(y)
  if (sum(ok) < 4L) return(NULL)
  x <- x[ok]
  z01 <- z01[ok]
  y <- y[ok]

  if (is.null(active_group) || !nzchar(as.character(active_group))) {
    active_group <- "1"
  }
  active_group <- as.character(active_group)

  if (isTRUE(x_is_binary)) {
    ref0 <- x <= 0.5 & z01 <= 0.5
    act0 <- x <= 0.5 & z01 > 0.5
    x_star <- 1
    z_star <- 1
    x0 <- 0
    prod <- x_star * z_star
    delta <- beta_ix * prod
    if (!is.finite(delta) || abs(delta) < 1e-9) return(NULL)
    # Start the ghost on the active moderator cell at x=0 (Guidée|Faible),
    # not on Libre|Faible + β_z. Use the cell median so the start sits in the
    # dense swarm (means float above floor-piled beta outcomes).
    if (sum(act0) >= 1L) {
      y0 <- stats::median(y[act0])
    } else if (sum(ref0) >= 1L && is.finite(beta_z)) {
      y_ref <- stats::median(y[ref0])
      if (!is.finite(y_ref)) return(NULL)
      y0 <- interaction_arrow_from_eta(
        interaction_arrow_to_eta(y_ref, link) + beta_z * z_star,
        link
      )
    } else {
      return(NULL)
    }
    if (!is.finite(y0)) return(NULL)
    y_ref <- if (sum(ref0) >= 1L) stats::median(y[ref0]) else y0
    eta0 <- interaction_arrow_to_eta(y0, link)
    eta_mains <- eta0 + beta_x * x_star
    eta_full <- eta_mains + delta
    y_mains <- interaction_arrow_from_eta(eta_mains, link)
    y_full <- interaction_arrow_from_eta(eta_full, link)
  } else {
    # Continuous x: product uses mean-centered x (fit coding)
    x_mu <- mean(x)
    x_c <- x - x_mu
    act <- z01 > 0.5
    ref <- z01 <= 0.5
    if (sum(act) < 2L || sum(ref) < 2L) return(NULL)
    x_star <- mean(x[act])
    x_star_c <- mean(x_c[act])
    z_star <- 1
    prod <- x_star_c * z_star
    delta <- beta_ix * prod
    if (!is.finite(delta) || abs(delta) < 1e-9) return(NULL)
    # Ghost from reference-region x, anchored on active-group points there
    x0 <- mean(x[ref])
    band <- stats::sd(x)
    if (!is.finite(band) || band < .Machine$double.eps) band <- 1
    act_at_x0 <- act & abs(x - x0) <= band
    if (sum(act_at_x0) >= 1L) {
      y0 <- stats::median(y[act_at_x0])
    } else {
      y_ref <- stats::median(y[ref])
      if (!is.finite(y_ref)) return(NULL)
      y0 <- interaction_arrow_from_eta(
        interaction_arrow_to_eta(y_ref, link) +
          beta_x * (x0 - x_mu) + beta_z * z_star,
        link
      )
    }
    if (!is.finite(y0)) return(NULL)
    y_ref <- stats::median(y[ref])
    eta0 <- interaction_arrow_to_eta(y0, link)
    eta_mains <- eta0 + beta_x * (x_star - x0)
    eta_full <- eta_mains + delta
    y_mains <- interaction_arrow_from_eta(eta_mains, link)
    y_full <- interaction_arrow_from_eta(eta_full, link)
  }

  delta_plot <- y_full - y_mains
  if (exists("smt_debug", mode = "function")) {
    smt_debug(
      "ix correction arrow | link=", link,
      " x_bin=", isTRUE(x_is_binary),
      " x0=", round(x0, 4), " y0=", round(y0, 4),
      " y_ref=", round(y_ref, 4),
      " y_mains=", round(y_mains, 4),
      " y_full=", round(y_full, 4),
      " delta_lp=", round(delta, 4),
      " delta_plot=", round(delta_plot, 4)
    )
  }

  # Logit: label the LP coefficient (matches canvas b). Identity: label the
  # visible arrow length on the plot scale.
  label_delta <- if (identical(link, "logit")) delta else delta_plot
  out <- data.frame(
    x0 = x0,
    y0 = y0,
    x = x_star,
    y = y_mains,
    yend = y_full,
    label = sprintf("\u00D7 %+.2f", label_delta),
    group = active_group,
    stringsAsFactors = FALSE
  )
  if (!is.null(group_levels) && length(group_levels)) {
    out$group <- factor(out$group, levels = as.character(group_levels))
  }
  out
}

#' ggplot layers for interaction correction arrow + mains-only ghost line
#' @keywords internal
interaction_correction_arrow_layers <- function(arrow_df,
                                                linetype = "solid",
                                                linewidth = 0.8,
                                                x_offset = NULL,
                                                ghost_alpha = 0.55,
                                                arrow_alpha = 0.95) {
  if (is.null(arrow_df) || !nrow(arrow_df)) return(list())
  need <- c("x0", "y0", "x", "y", "yend", "label", "group")
  if (!all(need %in% names(arrow_df))) return(list())

  xr <- range(c(arrow_df$x0, arrow_df$x), na.rm = TRUE)
  span <- diff(xr)
  if (!is.finite(span) || span <= 0) span <- 1
  if (is.null(x_offset) || !is.finite(x_offset)) {
    # Small nudge; keep room for the inward label
    x_offset <- 0.045 * span
  }
  arrow_df$x_arr <- arrow_df$x + x_offset
  # Label sits to the right of the correction arrow
  arrow_df$x_lab <- arrow_df$x_arr + 0.02 * span

  ghost_df <- data.frame(
    x = arrow_df$x0,
    xend = arrow_df$x_arr,
    y = arrow_df$y0,
    yend = arrow_df$y,
    group = arrow_df$group,
    stringsAsFactors = FALSE
  )
  # Full simple slope (with ×): same start as the ghost, end at y_full
  full_df <- data.frame(
    x = arrow_df$x0,
    xend = arrow_df$x_arr,
    y = arrow_df$y0,
    yend = arrow_df$yend,
    group = arrow_df$group,
    stringsAsFactors = FALSE
  )

  list(
    # Counterfactual active-group line without the interaction term
    ggplot2::geom_segment(
      data = ghost_df,
      ggplot2::aes(
        x = .data$x, xend = .data$xend,
        y = .data$y, yend = .data$yend,
        color = .data$group
      ),
      linetype = "dashed",
      linewidth = max(0.55, linewidth * 0.85),
      alpha = ghost_alpha,
      inherit.aes = FALSE,
      show.legend = FALSE
    ),
    # Active-group line with the interaction (starts on the data)
    ggplot2::geom_segment(
      data = full_df,
      ggplot2::aes(
        x = .data$x, xend = .data$xend,
        y = .data$y, yend = .data$yend,
        color = .data$group
      ),
      linetype = linetype,
      linewidth = linewidth,
      alpha = arrow_alpha,
      inherit.aes = FALSE,
      show.legend = FALSE
    ),
    ggplot2::geom_segment(
      data = arrow_df,
      ggplot2::aes(
        x = .data$x_arr, xend = .data$x_arr,
        y = .data$y, yend = .data$yend,
        color = .data$group
      ),
      arrow = ggplot2::arrow(length = grid::unit(0.18, "cm"), type = "closed"),
      linetype = linetype,
      linewidth = linewidth,
      alpha = arrow_alpha,
      inherit.aes = FALSE,
      show.legend = FALSE
    ),
    ggplot2::geom_text(
      data = arrow_df,
      ggplot2::aes(
        x = .data$x_lab,
        y = (.data$y + .data$yend) / 2,
        label = .data$label,
        color = .data$group
      ),
      size = 3.1,
      hjust = -0.05,
      vjust = 0.5,
      inherit.aes = FALSE,
      show.legend = FALSE
    )
  )
}

#' Structural βs for interaction simple-slope / ghost overlays
#' @return list(beta_ix, beta_x, beta_z, use_fit) or NULL
#' @keywords internal
interaction_structural_betas <- function(state, ix_id, to_id, to_level,
                                         x_id, z_id,
                                         prior_mean,
                                         est,
                                         show_fit = FALSE) {
  use_fit <- isTRUE(show_fit) && is.finite(est)
  if (use_fit) {
    beta_ix <- as.numeric(est)
    which <- "estimate"
  } else if (is.finite(prior_mean)) {
    beta_ix <- as.numeric(prior_mean)
    which <- "prior"
  } else {
    return(NULL)
  }
  list(
    beta_ix = beta_ix,
    beta_x = main_effect_beta_for_dv(state, x_id, to_id, to_level, which),
    beta_z = main_effect_beta_for_dv(state, z_id, to_id, to_level, which),
    use_fit = use_fit
  )
}

#' Binary-X interaction lines (per-group lm/glm; structural only as last resort)
#'
#' Always prefer simple slopes fitted on the plotted points so lines track the
#' data. Reconstructing from canvas βs (identity or logit) floated above
#' floor-piled beta / unit01* outcomes when link detection missed.
#'
#' @keywords internal
interaction_binary_x_overlay_lines <- function(state, ix_id, to_id, to_level,
                                               x_id, z_id,
                                               x, z01, y,
                                               plot_df,
                                               group_levels,
                                               prior_mean,
                                               est,
                                               show_fit = FALSE,
                                               y_binary = FALSE,
                                               y_family = NULL,
                                               rel_kind = "linear",
                                               fit = NULL) {
  if (!isTRUE(show_fit)) return(NULL)
  link <- edge_plot_effect_link(
    y_family = y_family, y_binary = y_binary,
    state = state, to_id = to_id, fit = fit
  )
  if (exists("smt_debug", mode = "function")) {
    smt_debug(
      "ix overlay link=", link,
      " y_family=", y_family %||% "NULL",
      " fit=", paste(class(fit)[1:min(2L, length(class(fit)))], collapse = "/")
    )
  }
  # Prefer emmeans on the response scale (standard R A:B fits)
  if (!is.null(fit)) {
    hold <- list()
    if (!is.null(state) && !is.null(ix_id) && !is.null(to_id)) {
      hold_ids <- tryCatch(
        co_predictor_ids_to_hold(state, ix_id, to_id, to_level = to_level),
        error = function(e) character()
      )
      if (length(hold_ids)) {
        hs <- tryCatch(
          emmeans_hold_specs(state, NULL, fit, hold_ids),
          error = function(e) NULL
        )
        if (!is.null(hs)) hold <- hs$at %||% list()
      }
    }
    em_df <- tryCatch(
      emmeans_interaction_simple_slopes(
        fit, state, ix_id, x_id, z_id,
        group_levels = group_levels,
        hold_at = hold
      ),
      error = function(e) {
        if (exists("smt_debug", mode = "function")) {
          smt_debug("ix overlay emmeans failed: ", e$message)
        }
        NULL
      }
    )
    if (!is.null(em_df) && nrow(em_df)) {
      if (exists("smt_debug", mode = "function")) {
        smt_debug("ix overlay using emmeans type=response")
      }
      return(em_df[, c("x", "y", "z"), drop = FALSE])
    }
  }
  # No fit / emmeans unavailable: cell medians on unit01*/beta, else means
  loc <- if (edge_plot_is_unit01_response(state, to_id, y_family, y_binary) ||
               identical(link, "logit")) {
    "median"
  } else {
    "mean"
  }
  df <- interaction_binary_x_fit_line_df(
    plot_df,
    y_binary = isTRUE(y_binary),
    rel_kind = rel_kind,
    group_levels = group_levels,
    location = loc
  )
  if (!is.null(df) && nrow(df)) return(df)

  # Structural reconstruction only for identity-link outcomes. Never rebuild
  # from canvas βs on logit / unit01* plots — those lines float off the data.
  if (!identical(link, "identity")) return(NULL)
  if (edge_plot_is_unit01_response(state, to_id, y_family, y_binary)) {
    return(NULL)
  }
  betas <- interaction_structural_betas(
    state, ix_id, to_id, to_level, x_id, z_id, prior_mean, est, show_fit
  )
  if (!is.null(betas) && isTRUE(betas$use_fit)) {
    df <- interaction_structural_line_df(
      x, z01, y,
      beta_x = betas$beta_x,
      beta_z = betas$beta_z,
      beta_ix = betas$beta_ix,
      group_levels = group_levels,
      link = link
    )
    if (!is.null(df) && nrow(df)) return(df)
  }
  NULL
}

#' Build prior or fit correction arrows for an interaction plot
#'
#' Draws a single correction (fit estimate when available, otherwise prior)
#' so prior and fit do not stack as a double ghost/arrow.
#' @keywords internal
interaction_correction_arrows_for_plot <- function(state, ix_id, to_id, to_level,
                                                   x_id, z_id,
                                                   x, z01, y,
                                                   x_is_binary,
                                                   prior_mean,
                                                   est,
                                                   show_fit = FALSE,
                                                   active_group = NULL,
                                                   group_levels = NULL,
                                                   y_binary = FALSE,
                                                   y_family = NULL,
                                                   fit = NULL) {
  # Ghost + correction arrow only when the × → DV link is kept (not excluded)
  if (!is.null(state) && nrow(state$edges)) {
    state <- ensure_edge_to_port(state)
    hits <- which(
      state$edges$from == ix_id &
        state$edges$to == to_id &
        !state$edges$type %in% c("measurement", "definitional")
    )
    if (length(hits) && !is.na(to_level) && nzchar(as.character(to_level)) &&
          "to_level" %in% names(state$edges)) {
      tl <- as.character(state$edges$to_level[hits])
      hits2 <- hits[is.na(tl) | !nzchar(tl) | tl == as.character(to_level)]
      if (length(hits2)) hits <- hits2
    }
    if (length(hits)) {
      st_edge <- as.character(state$edges$status[[hits[[1]]]])
      if (identical(st_edge, "excluded")) return(list())
    }
  }

  link <- edge_plot_effect_link(
    y_family = y_family, y_binary = y_binary,
    state = state, to_id = to_id, fit = fit
  )
  # Canvas βs are on the LP for beta / unit01* / binomial — never apply them
  # with identity on the response-scale plot (that floats the ghost/arrow).
  if (edge_plot_is_unit01_response(state, to_id, y_family, y_binary)) {
    link <- "logit"
  }
  if (exists("smt_debug", mode = "function")) {
    smt_debug(
      "ix arrow link=", link,
      " y_family=", y_family %||% "NULL",
      " fit=", paste(class(fit)[1:min(2L, length(class(fit)))], collapse="/")
    )
  }

  betas <- interaction_structural_betas(
    state, ix_id, to_id, to_level, x_id, z_id, prior_mean, est, show_fit
  )
  if (is.null(betas)) return(list())
  if (isTRUE(betas$use_fit)) {
    lt <- "solid"
    lw <- 0.9
  } else {
    lt <- "dashed"
    lw <- 0.75
  }

  ad <- interaction_correction_arrow_df(
    x, z01, y,
    beta_ix = betas$beta_ix,
    beta_x = betas$beta_x,
    beta_z = betas$beta_z,
    x_is_binary = x_is_binary,
    link = link,
    active_group = active_group,
    group_levels = group_levels
  )
  # Shift ghost/arrow onto the dodged active-group track (binary/categorical X)
  if (!is.null(ad) && isTRUE(x_is_binary) &&
        !is.null(group_levels) && length(group_levels) &&
        !is.null(active_group) && nzchar(as.character(active_group))) {
    offs <- interaction_group_dodge_offsets(
      group_levels, interaction_cat_dodge_width()
    )
    off <- unname(offs[[as.character(active_group)]])
    if (length(off) == 1L && is.finite(off) && abs(off) > 0) {
      ad$x0 <- ad$x0 + off
      ad$x <- ad$x + off
    }
  }
  interaction_correction_arrow_layers(
    ad, linetype = lt, linewidth = lw, ghost_alpha = 0.55
  )
}

#' 0/1 coding for a binary node matching path-model treatment coding
#'
#' Base / first declared level → 0; the other level → 1. Falls back to
#' [as_binary01()] only when no node coding is available (alphabetical for
#' character — which can disagree with the model).
#' @keywords internal
binary01_for_node <- function(state, node_id, x) {
  if (is.null(x)) return(integer())
  xc <- as.character(x)
  base <- NA_character_
  levs <- character()
  if (!is.null(state) && !is.na(node_id) && nzchar(as.character(node_id))) {
    meta <- node_factor_coding(state, node_id)
    if (!is.na(meta$base) && nzchar(as.character(meta$base))) {
      base <- as.character(meta$base)
    }
    if (length(meta$levels)) levs <- as.character(meta$levels)
  }
  if ((is.na(base) || !nzchar(base)) && length(levs)) {
    base <- levs[[1]]
  }
  if (!is.na(base) && nzchar(base) && any(xc == base, na.rm = TRUE)) {
    return(as.integer(xc != base))
  }
  as_binary01(x)
}

#' Label of the level coded 1 under node treatment coding
#'
#' Used in path-coefficient `Level` and when tagging binary×… interaction terms.
#' @keywords internal
binary_one_level_label <- function(state, node_id, x = NULL) {
  labs <- binary_plot_level_labels(state, node_id, x)
  if (length(labs) >= 2L && nzchar(as.character(labs[[2]]))) {
    return(as.character(labs[[2]]))
  }
  NA_character_
}

#' Predictor contrast / base for canvas labels and hypothesis prose
#'
#' Prefers an explicit edge `level` (split categorical / leveled binary). For
#' unleveled binary predictors, falls back to treatment coding (coded-1 vs base).
#' @return list(`level`, `base`) — either may be "".
#' @keywords internal
edge_from_level_info <- function(state, i) {
  empty <- list(level = "", base = "")
  if (is.null(state) || is.null(state$edges) || !nrow(state$edges)) return(empty)
  i <- as.integer(i)[[1]]
  if (!is.finite(i) || i < 1L || i > nrow(state$edges)) return(empty)
  from <- as.character(state$edges$from[[i]])
  lv <- if ("level" %in% names(state$edges)) {
    edge_level_label(state$edges$level[[i]])
  } else {
    ""
  }
  if (identical(lv, "omnibus")) {
    return(list(level = "omnibus", base = ""))
  }
  kind <- tryCatch(
    node_sim_var_kind(state, from, data = NULL),
    error = function(e) ""
  )
  labs <- tryCatch(
    binary_plot_level_labels(state, from, NULL),
    error = function(e) character()
  )
  base <- if (length(labs) >= 1L && nzchar(as.character(labs[[1]]))) {
    as.character(labs[[1]])
  } else {
    ""
  }
  if (!nzchar(lv) && identical(kind, "binary") && length(labs) >= 2L) {
    lv <- as.character(labs[[2]])
  }
  if (!nzchar(lv) || identical(lv, "NA")) lv <- ""
  if (!nzchar(base) || identical(base, "NA") || identical(base, lv)) {
    base <- ""
  }
  list(level = lv, base = base)
}

#' Short link-label tag for predictor level (e.g. `·Front`)
#' @keywords internal
edge_from_level_tag <- function(state, i) {
  info <- edge_from_level_info(state, i)
  if (!nzchar(info$level) || identical(info$level, "omnibus")) {
    if (identical(info$level, "omnibus")) return("\u00B7omnibus")
    return("")
  }
  paste0("\u00B7", info$level)
}

#' Level labels for a binary node matching path-model / [binary01_for_node] coding
#' @keywords internal
binary_plot_level_labels <- function(state, node_id, x = NULL) {
  levs <- character()
  base <- NA_character_
  if (!is.null(state) && !is.na(node_id) && nzchar(as.character(node_id))) {
    meta <- node_factor_coding(state, node_id)
    if (length(meta$levels)) levs <- as.character(meta$levels)
    if (!is.na(meta$base) && nzchar(meta$base)) base <- as.character(meta$base)
    if (!length(levs)) {
      sim_levs <- tryCatch(
        node_sim_factor_levels(state, node_id, data = NULL),
        error = function(e) character()
      )
      if (length(sim_levs)) levs <- as.character(sim_levs)
    }
  }
  if (!length(levs) && !is.null(x)) {
    if (is.factor(x)) {
      levs <- levels(droplevels(x))
    } else {
      levs <- unique(as.character(stats::na.omit(x)))
      # Match as_binary01(character): sorted unique, second → 1
      levs <- sort(levs)
    }
  }
  if (!length(levs)) return(c("0", "1"))
  if (!is.na(base) && nzchar(base) && base %in% levs) {
    levs <- c(base, setdiff(levs, base))
  } else if (is.factor(x)) {
    # as_binary01(factor): first level → 0
    levs <- levels(droplevels(x))
  }
  if (length(levs) == 1L) levs <- c(levs[[1]], levs[[1]])
  c(as.character(levs[[1]]), as.character(levs[[min(2L, length(levs))]]))
}

#' Simple-slopes plot for an interaction product → DV edge
#' @keywords internal
edge_interaction_plot <- function(state, data, ix_id, to_id, est, est_std, etype,
                                  show_fit = FALSE, rel_kind = "linear",
                                  to_level = NA_character_,
                                  prior_mean = NULL,
                                  prior_sd = NULL,
                                  simulated = FALSE,
                                  latent_score_method = "own",
                                  fit = NULL,
                                  points_mode = "observed") {
  points_mode <- normalize_edge_plot_points(points_mode)
  state <- ensure_node_kind_columns(state)
  data <- enrich_data_with_factor_scores(
    state, data, score_method = latent_score_method
  )
  fac <- interaction_factors(state, ix_id)
  fa <- fac$a
  fb <- fac$b
  if (is.na(fa) || is.na(fb) || !nzchar(fa) || !nzchar(fb)) {
    return(edge_plot_message(
      "Incomplete interaction",
      "Wire two predictors into the × input ports first."
    ))
  }
  col_a <- node_plot_column(state, fa)
  col_b <- node_plot_column(state, fb)
  col_y <- node_plot_column(state, to_id)
  if (any(is.na(c(col_a, col_b, col_y))) ||
        !all(c(col_a, col_b, col_y) %in% names(data))) {
    return(edge_plot_message(
      "Missing scores / data",
      "Interaction factors or DV unavailable (latents need measurement indicators)."
    ))
  }

  # Hold other equation co-predictors at reference (not the × factors themselves)
  hold_ids <- co_predictor_ids_to_hold(
    state, ix_id, to_id, to_level = to_level
  )
  ix_hold_labels <- character()
  use_emmeans <- !is.null(fit) && isTRUE(show_fit)
  if (length(hold_ids) && use_emmeans) {
    hs <- emmeans_hold_specs(state, data, fit, hold_ids)
    ix_hold_labels <- hs$labels %||% character()
  } else if (length(hold_ids)) {
    filt <- filter_data_at_covariate_reference(state, data, hold_ids)
    if (is.null(filt$data) || !nrow(filt$data)) {
      labs <- vapply(hold_ids, function(id) node_plot_label(state, id), character(1))
      return(edge_plot_message(
        "No data at covariate reference",
        sprintf(
          "Conditional interaction plot needs cases with %s at reference.",
          paste(labs, collapse = " and ")
        )
      ))
    }
    data <- filt$data
    ix_hold_labels <- filt$labels %||% character()
  }
  ix_caption <- edge_plot_effect_caption("interaction")
  if (length(ix_hold_labels)) {
    ix_caption <- paste0(ix_caption, " · holding ", paste(ix_hold_labels, collapse = ", "))
  }

  df <- data.frame(
    a = data[[col_a]],
    b = data[[col_b]],
    y = data[[col_y]],
    stringsAsFactors = FALSE
  )
  df <- df[stats::complete.cases(df), , drop = FALSE]
  if (!nrow(df)) {
    return(edge_plot_message("No data", "No complete cases for this interaction."))
  }

  y_kind <- classify_variable(df$y)
  y_lab <- node_plot_label(state, to_id)
  y_family <- tryCatch(
    resolve_outcome_family(state, data, to_id),
    error = function(e) node_outcome_family(state, to_id)
  )
  if (identical(y_family, "ordinal")) {
    df$y <- tryCatch(
      as.numeric(as_ordered_outcome(df$y, yname = y_lab)),
      error = function(e) as.numeric(df$y)
    )
    y_kind <- "continuous"
  } else if (identical(y_kind, "categorical")) {
    if (is.na(to_level) || !nzchar(to_level)) {
      return(edge_plot_message(
        "Pick a response level",
        "Wire × into a left-hand category port on the DV (split one-vs-rest)."
      ))
    }
    df$y <- as.integer(as.character(df$y) == as.character(to_level))
    y_kind <- "binary"
    y_lab <- dv_outcome_lhs(y_lab, to_level)
  } else if (identical(y_kind, "binary")) {
    df$y <- as_binary01(df$y)
  } else {
    y_tr <- node_dv_transform(state, to_id)
    y_bounds <- node_dv_transform_bounds(state, to_id)
    df$y <- apply_dv_transform(
      as.numeric(df$y), y_tr, yname = y_lab,
      min = y_bounds$min, max = y_bounds$max
    )
    y_lab <- dv_transform_lhs(y_lab, y_tr)
  }

  a_kind <- classify_variable(df$a)
  b_kind <- classify_variable(df$b)
  fac_w <- interaction_factors(state, ix_id)
  x <- NULL
  z_raw <- NULL
  x_lab <- NULL
  z_lab <- NULL
  x_id <- NA_character_
  z_id <- NA_character_
  x_is_binary <- FALSE

  # Prefer continuous / binary as the x-axis when one side is categorical
  bin_x_num <- function(id, vec, kind) {
    if (identical(kind, "binary")) {
      as.numeric(binary01_for_node(state, id, vec))
    } else {
      factor_numeric_for_product(vec, center = FALSE)
    }
  }
  if (identical(a_kind, "categorical") || identical(b_kind, "categorical")) {
    # Use the continuous/binary factor as x when possible; otherwise message
    if (identical(a_kind, "categorical") &&
          (identical(b_kind, "continuous") || identical(b_kind, "binary"))) {
      x <- bin_x_num(fb, df$b, b_kind)
      z_raw <- df$a
      x_lab <- node_plot_label(state, fb)
      z_lab <- node_plot_label(state, fa)
      x_id <- fb
      z_id <- fa
      x_is_binary <- identical(b_kind, "binary")
      if (!is.na(fac_w$level_a) && nzchar(fac_w$level_a)) {
        keep_lv <- as.character(df$a) == fac_w$level_a |
          as.character(df$a) == variable_coding(df$a)$base
        df <- df[keep_lv, , drop = FALSE]
        x <- bin_x_num(fb, df$b, b_kind)
        z_raw <- df$a
        z_lab <- paste0(node_plot_label(state, fa), "[", fac_w$level_a, "]")
      }
    } else if (identical(b_kind, "categorical") &&
                 (identical(a_kind, "continuous") || identical(a_kind, "binary"))) {
      x <- bin_x_num(fa, df$a, a_kind)
      z_raw <- df$b
      x_lab <- node_plot_label(state, fa)
      z_lab <- node_plot_label(state, fb)
      x_id <- fa
      z_id <- fb
      x_is_binary <- identical(a_kind, "binary")
      if (!is.na(fac_w$level_b) && nzchar(fac_w$level_b)) {
        keep_lv <- as.character(df$b) == fac_w$level_b |
          as.character(df$b) == variable_coding(df$b)$base
        df <- df[keep_lv, , drop = FALSE]
        x <- bin_x_num(fa, df$a, a_kind)
        z_raw <- df$b
        z_lab <- paste0(node_plot_label(state, fb), "[", fac_w$level_b, "]")
      }
    } else {
      return(edge_plot_message(
        "Categorical \u00D7 categorical",
        "Plotting two categorical factors in an interaction is not supported yet."
      ))
    }
    if (!nrow(df)) {
      return(edge_plot_message("No data", "No cases for this interaction contrast."))
    }
  } else if (identical(a_kind, "continuous") ||
               (identical(a_kind, "binary") && !identical(b_kind, "continuous"))) {
    x <- bin_x_num(fa, df$a, a_kind)
    z_raw <- df$b
    x_lab <- node_plot_label(state, fa)
    z_lab <- node_plot_label(state, fb)
    x_id <- fa
    z_id <- fb
    x_is_binary <- identical(a_kind, "binary")
  } else {
    x <- bin_x_num(fb, df$b, b_kind)
    z_raw <- df$a
    x_lab <- node_plot_label(state, fb)
    z_lab <- node_plot_label(state, fa)
    x_id <- fb
    z_id <- fa
    x_is_binary <- identical(b_kind, "binary")
  }
  z_kind <- classify_variable(z_raw)
  if (identical(z_kind, "categorical")) {
    # Moderator is categorical — one smooth per level (incl. base)
    coding_z <- variable_coding(z_raw)
    z_fac <- factor(as.character(z_raw), levels = c(coding_z$base, coding_z$levels))
    plot_df <- data.frame(x = x, y = df$y, z = z_fac, stringsAsFactors = FALSE)
    plot_df <- plot_df[stats::complete.cases(plot_df), , drop = FALSE]
    subtitle <- edge_plot_subtitle(
      est, est_std, etype, NA_character_, show_fit, rel_kind,
      prior_mean = prior_mean, prior_sd = prior_sd
    )
    ylab <- if (identical(y_kind, "binary")) {
      sprintf("P(%s = 1)", y_lab)
    } else {
      y_lab
    }
    ix_title <- edge_plot_effect_title(
      x_lab, y_lab, effect = "interaction",
      simulated = simulated, moderator_lab = z_lab
    )
    p <- ggplot2::ggplot(
      plot_df,
      ggplot2::aes(x = .data$x, y = .data$y, color = .data$z, fill = .data$z, group = .data$z)
    )
    if (isTRUE(x_is_binary)) {
      cat_sum <- if (edge_plot_is_unit01_response(
        state, to_id, y_family, identical(y_kind, "binary")
      )) {
        "median"
      } else {
        "mean"
      }
      for (ly in interaction_categorical_x_layers(
        y_binary = identical(y_kind, "binary"), summary = cat_sum
      )) {
        p <- p + ly
      }
    } else {
      p <- p + ggplot2::geom_point(alpha = 0.55, size = 1.8)
    }
    p <- p +
      ggplot2::labs(
        title = ix_title,
        subtitle = subtitle,
        caption = ix_caption,
        x = x_lab,
        y = ylab,
        color = z_lab,
        fill = z_lab
      ) +
      edge_plot_theme() +
      ggplot2::theme(legend.position = "bottom")
    if (isTRUE(x_is_binary)) {
      x_labs <- binary_plot_level_labels(state, x_id, df[[if (identical(x_id, fa)) "a" else "b"]])
      p <- p + ggplot2::scale_x_continuous(breaks = c(0, 1), labels = x_labs)
    }
    z_levs <- levels(z_fac)
    if (isTRUE(show_fit)) {
      if (isTRUE(x_is_binary)) {
        z01_cat <- as.numeric(z_fac != levels(z_fac)[[1]])
        fit_df <- interaction_binary_x_overlay_lines(
          state, ix_id, to_id, to_level,
          x_id = x_id, z_id = z_id,
          x = x, z01 = z01_cat, y = df$y,
          plot_df = plot_df,
          group_levels = z_levs,
          prior_mean = prior_mean, est = est, show_fit = show_fit,
          y_binary = identical(y_kind, "binary"),
          y_family = y_family,
          rel_kind = rel_kind,
          fit = fit
        )
        for (ly in interaction_binary_x_fit_layers(fit_df)) p <- p + ly
      } else {
        sm_rel <- if (identical(rel_kind, "loess") && identical(y_kind, "binary")) {
          "linear"
        } else {
          rel_kind
        }
        formula <- switch(
          sm_rel,
          quadratic = y ~ poly(x, 2),
          cubic = y ~ poly(x, 3),
          y ~ x
        )
        method <- if (identical(y_kind, "binary")) {
          "glm"
        } else if (identical(sm_rel, "loess")) {
          "loess"
        } else {
          "lm"
        }
        method_args <- if (identical(y_kind, "binary")) {
          list(family = stats::binomial())
        } else {
          list()
        }
        # Do not hard-code color — inherit group aesthetics so each level gets a line
        p <- p + ggplot2::geom_smooth(
          method = method,
          formula = formula,
          method.args = method_args,
          se = TRUE,
          linewidth = 1,
          alpha = 0.15
        )
      }
    }
    # Interaction correction vs main effects (categorical moderator → 0/1 vs base)
    z01_cat <- as.numeric(z_fac != levels(z_fac)[[1]])
    active_z <- if (length(z_levs) >= 2L) z_levs[[2]] else z_levs[[1]]
    for (ly in interaction_correction_arrows_for_plot(
      state, ix_id, to_id, to_level,
      x_id = x_id, z_id = z_id,
      x = x, z01 = z01_cat, y = df$y,
      x_is_binary = x_is_binary,
      prior_mean = prior_mean, est = est, show_fit = show_fit,
      active_group = active_z, group_levels = z_levs,
      y_binary = identical(y_kind, "binary"),
      y_family = y_family,
      fit = fit
    )) {
      p <- p + ly
    }
    if (identical(edge_plot_effect_link(
      y_kind = y_kind, y_family = y_family, state = state, to_id = to_id,
      fit = fit
    ), "logit")) {
      p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
    }
    return(p)
  }
  z01_bin <- NULL
  if (identical(z_kind, "binary")) {
    z_src <- if (identical(z_id, fa)) df$a else if (identical(z_id, fb)) df$b else z_raw
    z_labs <- binary_plot_level_labels(state, z_id, z_src)
    z01_bin <- binary01_for_node(state, z_id, z_raw)
    z_fac <- factor(z01_bin, levels = c(0, 1), labels = z_labs)
  } else {
    z_num <- as.numeric(z_raw)
    mu <- mean(z_num)
    s <- stats::sd(z_num)
    if (!is.finite(s) || s < .Machine$double.eps) {
      z_fac <- factor(rep(sprintf("%s (mean)", z_lab), length(z_num)))
    } else {
      lo <- mu - s
      hi <- mu + s
      keep <- z_num <= lo | z_num >= hi
      if (sum(keep) < 8L) {
        keep <- rep(TRUE, length(z_num))
        z_fac <- factor(
          ifelse(z_num <= mu, sprintf("%s (low)", z_lab), sprintf("%s (high)", z_lab))
        )
      } else {
        df <- df[keep, , drop = FALSE]
        x <- x[keep]
        z_num <- z_num[keep]
        z_fac <- factor(
          ifelse(z_num <= lo, sprintf("%s (−1 SD)", z_lab), sprintf("%s (+1 SD)", z_lab))
        )
      }
    }
  }

  plot_df <- data.frame(x = x, y = df$y, z = z_fac)
  subtitle <- edge_plot_subtitle(
    est, est_std, etype, NA_character_, show_fit, rel_kind,
    prior_mean = prior_mean, prior_sd = prior_sd
  )
  ylab <- if (identical(y_kind, "binary")) {
    sprintf("P(%s = 1)", y_lab)
  } else {
    y_lab
  }

  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$x, y = .data$y, color = .data$z, group = .data$z))
  if (isTRUE(x_is_binary)) {
    cat_sum <- if (edge_plot_is_unit01_response(
      state, to_id, y_family, identical(y_kind, "binary")
    )) {
      "median"
    } else {
      "mean"
    }
    for (ly in interaction_categorical_x_layers(
      y_binary = identical(y_kind, "binary"), summary = cat_sum
    )) {
      p <- p + ly
    }
  } else {
    p <- p + ggplot2::geom_point(alpha = 0.3, size = 1.6)
  }
  p <- p +
    ggplot2::labs(
      title = edge_plot_effect_title(
        x_lab, y_lab, effect = "interaction",
        simulated = simulated, moderator_lab = z_lab
      ),
      subtitle = subtitle,
      caption = ix_caption,
      x = x_lab,
      y = ylab,
      color = z_lab
    ) +
    edge_plot_theme() +
    ggplot2::theme(legend.position = "bottom")

  if (isTRUE(x_is_binary)) {
    x_src <- if (identical(x_id, fa)) df$a else if (identical(x_id, fb)) df$b else NULL
    x_labs <- binary_plot_level_labels(state, x_id, x_src)
    p <- p + ggplot2::scale_x_continuous(breaks = c(0, 1), labels = x_labs)
  }

  z_levs <- levels(z_fac)
  z01_plot <- if (!is.null(z01_bin)) {
    as.numeric(z01_bin)
  } else {
    # Continuous moderator split into low/high: treat high (+1 SD) as 1
    as.numeric(grepl("\\+|high", as.character(z_fac), ignore.case = TRUE))
  }
  if (isTRUE(show_fit)) {
    if (isTRUE(x_is_binary)) {
      fit_df <- interaction_binary_x_overlay_lines(
        state, ix_id, to_id, to_level,
        x_id = x_id, z_id = z_id,
        x = x, z01 = z01_plot, y = df$y,
        plot_df = plot_df,
        group_levels = z_levs,
        prior_mean = prior_mean, est = est, show_fit = show_fit,
        y_binary = identical(y_kind, "binary"),
        y_family = y_family,
        rel_kind = rel_kind,
        fit = fit
      )
      for (ly in interaction_binary_x_fit_layers(fit_df)) p <- p + ly
    } else {
      sm_rel <- if (identical(rel_kind, "loess") && identical(y_kind, "binary")) {
        "linear"
      } else {
        rel_kind
      }
      formula <- switch(
        sm_rel,
        quadratic = y ~ poly(x, 2),
        cubic = y ~ poly(x, 3),
        y ~ x
      )
      method <- if (identical(y_kind, "binary")) {
        "glm"
      } else if (identical(sm_rel, "loess")) {
        "loess"
      } else {
        "lm"
      }
      method_args <- if (identical(y_kind, "binary")) {
        list(family = stats::binomial())
      } else {
        list()
      }
      p <- p + ggplot2::geom_smooth(
        method = method,
        formula = formula,
        method.args = method_args,
        se = TRUE,
        linewidth = 1
      )
    }
  }
  active_z <- if (!is.null(z01_bin) && length(z_levs) >= 2L) {
    z_levs[[2]]
  } else if (length(z_levs) >= 2L) {
    hit <- grepl("\\+|high", z_levs, ignore.case = TRUE)
    if (any(hit)) z_levs[[which(hit)[[1]]]] else z_levs[[length(z_levs)]]
  } else {
    z_levs[[1]]
  }
  for (ly in interaction_correction_arrows_for_plot(
    state, ix_id, to_id, to_level,
    x_id = x_id, z_id = z_id,
    x = x, z01 = z01_plot, y = df$y,
    x_is_binary = x_is_binary,
    prior_mean = prior_mean, est = est, show_fit = show_fit,
    active_group = active_z, group_levels = z_levs,
    y_binary = identical(y_kind, "binary"),
    y_family = y_family,
    fit = fit
  )) {
    p <- p + ly
  }
  if (identical(edge_plot_effect_link(
    y_kind = y_kind, y_family = y_family, state = state, to_id = to_id,
    fit = fit
  ), "logit")) {
    p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
  }
  p
}

#' Placeholder ggplot with a short message
#' @keywords internal
edge_plot_message <- function(title, detail) {
  ggplot2::ggplot() +
    ggplot2::annotate(
      "text", x = 0.5, y = 0.58, label = title,
      size = 4.2, fontface = "bold", color = "#3D3D3D"
    ) +
    ggplot2::annotate(
      "text", x = 0.5, y = 0.42, label = detail,
      size = 3.6, color = "#6B6B73"
    ) +
    ggplot2::xlim(0, 1) +
    ggplot2::ylim(0, 1) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.margin = ggplot2::margin(8, 8, 8, 8))
}

#' Default empty panel under the canvas
#' @keywords internal
edge_plot_placeholder <- function() {
  edge_plot_message(
    "Inspect a link",
    "Select a link to explore the raw relationship. Run analysis to overlay a fit."
  )
}
