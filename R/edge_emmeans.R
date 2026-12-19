#' Resolve the path-equation fit used for an edge's DV plot
#'
#' @param result Fit result (`engine == "path"`) or NULL.
#' @param to_id DV node id.
#' @param to_level Optional split categorical response level.
#' @return A fitted `lm`/`glm`/`lmerMod`/`glmerMod`, or NULL.
#' @keywords internal
edge_fit_for_plot <- function(result, to_id, to_level = NA_character_) {
  fits <- dv_result_fits(result, to_id)
  if (!length(fits)) return(NULL)
  to_id <- as.character(to_id)
  key <- if (!is.null(to_level) && !is.na(to_level) && nzchar(as.character(to_level))) {
    paste0(to_id, "::", as.character(to_level))
  } else {
    to_id
  }
  if (key %in% names(fits)) return(fits[[key]])
  if (to_id %in% names(fits)) return(fits[[to_id]])
  if (length(fits) == 1L) return(fits[[1L]])
  NULL
}

#' Normalize points-mode UI values
#' @keywords internal
normalize_edge_plot_points <- function(mode) {
  mode <- as.character(mode %||% "observed")
  if (identical(mode, "partial") || identical(mode, "partial_residuals")) {
    return("partial")
  }
  if (identical(mode, "none")) return("none")
  "observed"
}

#' Plain fixed-effects formula for model.matrix (unwraps brmsformula + drops bars)
#' @keywords internal
path_fixed_formula <- function(fit) {
  bf <- tryCatch(stats::formula(fit), error = function(e) NULL)
  if (is.null(bf)) return(NULL)
  fml <- if (inherits(bf, "brmsformula") || inherits(bf, "bform")) {
    bf$formula
  } else {
    bf
  }
  if (is.null(fml)) return(NULL)
  if (requireNamespace("reformulas", quietly = TRUE)) {
    return(reformulas::nobars(fml))
  }
  if (requireNamespace("lme4", quietly = TRUE)) {
    return(lme4::nobars(fml))
  }
  fml
}

#' Unwrap model.matrix() when packages return a list (e.g. ordinal::clm → `$X`)
#' @keywords internal
path_model_matrix_matrix <- function(fit) {
  mm <- tryCatch(stats::model.matrix(fit), error = function(e) NULL)
  if (is.null(mm)) return(NULL)
  if (is.matrix(mm) || is.data.frame(mm)) return(as.matrix(mm))
  if (is.list(mm)) {
    if (!is.null(mm$X) && (is.matrix(mm$X) || is.data.frame(mm$X))) {
      return(as.matrix(mm$X))
    }
    for (el in mm) {
      if (is.matrix(el) || is.data.frame(el)) return(as.matrix(el))
    }
  }
  NULL
}

#' Column names of the fixed-effect model matrix (lm/glm/merMod/brms/clm/glmmTMB)
#' @keywords internal
path_model_matrix_names <- function(fit) {
  mm <- path_model_matrix_matrix(fit)
  if (!is.null(mm)) {
    cn <- colnames(mm)
    if (length(cn)) return(cn)
  }
  if (!inherits(fit, "brmsfit") || !is.data.frame(fit$data)) return(character())
  tryCatch({
    fml <- path_fixed_formula(fit)
    if (is.null(fml)) return(character())
    colnames(stats::model.matrix(fml, data = fit$data))
  }, error = function(e) character())
}

#' Whether emmeans / predict should use the response (mu) scale for this fit
#' @keywords internal
path_fit_use_response_scale <- function(fit, y_binary = FALSE) {
  if (isTRUE(y_binary)) return(TRUE)
  if (inherits(fit, "glm") || inherits(fit, "glmerMod")) return(TRUE)
  if (inherits(fit, "glmmTMB")) {
    fam <- tryCatch(stats::family(fit)$family, error = function(e) "")
    fam <- as.character(fam %||% "")[[1]]
    return(!identical(fam, "gaussian") && nzchar(fam))
  }
  if (inherits(fit, "brmsfit")) {
    fl <- brms_view_family(fit)
    fam <- as.character(fl$family %||% "")[[1]]
    return(fam %in% c(
      "bernoulli", "binomial", "Beta", "beta", "cumulative",
      "poisson", "negbinomial"
    ))
  }
  # Ordinal clm/clmm: latent/link emmeans does not match category scores; callers
  # use ordinal_edge_curve() instead.
  FALSE
}

#' Model frame, or the data stored on a brms fit
#' @keywords internal
path_model_frame <- function(fit) {
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (!is.null(mf)) return(mf)
  if (inherits(fit, "brmsfit") && is.data.frame(fit$data)) return(fit$data)
  NULL
}

#' Dummy / 0–1 design columns for a categorical focal in the fitted model
#'
#' Handles SMT `Var__Level` names and brms-safe `Var_Level` renames.
#' @keywords internal
focal_dummy_columns <- function(fit, focal) {
  focal <- as.character(focal %||% "")[[1]]
  if (!nzchar(focal)) return(character())
  mm <- setdiff(path_model_matrix_names(fit), "(Intercept)")
  if (!length(mm)) return(character())
  sx <- sanitize_id(focal)
  pref_dum <- paste0(sx, "__")
  poly_re <- paste0("^", sx, "_p[0-9]+$")
  out <- mm[startsWith(mm, pref_dum)]
  out <- c(out, mm[
    startsWith(mm, paste0(sx, "_")) &
      !grepl(poly_re, mm) &
      !mm %in% c(focal, sx)
  ])
  to_safe <- tryCatch(fit$smt_brms_to_safe, error = function(e) NULL)
  if (length(to_safe)) {
    for (orig in names(to_safe)) {
      if (startsWith(orig, pref_dum)) {
        safe <- unname(to_safe[[orig]])
        if (is.character(safe) && length(safe) == 1L && safe %in% mm) {
          out <- c(out, safe)
        }
      }
    }
  }
  unique(out[nzchar(out)])
}

#' Model-matrix / coef names belonging to a predictor node
#' @keywords internal
predictor_fit_columns <- function(state, fit, node_id) {
  xn <- tryCatch(lavaan_var_name(state, node_id), error = function(e) NA_character_)
  if (is.na(xn) || !nzchar(xn)) return(character())
  mm <- path_model_matrix_names(fit)
  mm <- setdiff(mm, "(Intercept)")
  if (!length(mm)) return(character())
  sx <- sanitize_id(xn)
  out <- character()
  if (xn %in% mm) out <- c(out, xn)
  if (sx %in% mm && !sx %in% out) out <- c(out, sx)
  # SMT treatment dummies: Var__Level
  pref_dum <- paste0(sx, "__")
  out <- c(out, mm[startsWith(mm, pref_dum)])
  # brms-safe rename collapses __ → _ (Condition__Treat → Condition_Treat)
  poly_re <- paste0("^", sx, "_p[0-9]+$")
  pref_brms <- paste0(sx, "_")
  out <- c(out, mm[
    startsWith(mm, pref_brms) &
      !grepl(poly_re, mm) &
      !mm %in% c(xn, sx)
  ])
  out <- c(out, mm[grepl(poly_re, mm)])
  # Prefer mapped safe names stored on the fit when present
  to_safe <- tryCatch(fit$smt_brms_to_safe, error = function(e) NULL)
  if (length(to_safe)) {
    for (orig in names(to_safe)) {
      if (identical(orig, xn) || identical(orig, sx) ||
            startsWith(orig, pref_dum)) {
        safe <- unname(to_safe[[orig]])
        if (is.character(safe) && length(safe) == 1L && safe %in% mm) {
          out <- c(out, safe)
        }
      }
    }
  }
  # Continuous × continuous interaction product column named like the × node
  if (is_interaction_node(state, node_id) && xn %in% mm) {
    out <- c(out, xn)
  }
  unique(out[nzchar(out)])
}

#' Build emmeans `at=` holds + caption labels for co-predictors
#'
#' Continuous predictors are fixed at their model-frame mean (poly powers at 0
#' when centered). Binary / dummy columns are fixed at 0 (treatment reference).
#' @keywords internal
emmeans_hold_specs <- function(state, data, fit, hold_ids) {
  at <- list()
  labels <- character()
  if (is.null(fit) || !length(hold_ids)) {
    return(list(at = at, labels = labels))
  }
  mf <- path_model_frame(fit)

  for (pid in hold_ids) {
    cols <- predictor_fit_columns(state, fit, pid)
    if (!length(cols)) next
    lab <- node_plot_label(state, pid)
    xn <- tryCatch(lavaan_var_name(state, pid), error = function(e) NA_character_)
    raw <- if (!is.na(xn) && !is.null(data) && xn %in% names(data)) {
      data[[xn]]
    } else if (!is.na(xn) && !is.null(mf) && xn %in% names(mf)) {
      mf[[xn]]
    } else {
      NULL
    }
    kind <- if (!is.null(raw)) classify_variable(raw) else "continuous"
    # Dummy columns: SMT Var__Level or brms-safe Var_Level (not poly Var_p2)
    is_main <- cols %in% c(xn, sanitize_id(xn))
    is_poly <- grepl("_p[0-9]+$", cols)
    has_dummy <- any(grepl("__", cols, fixed = TRUE)) ||
      any(!is_main & !is_poly)

    if (kind %in% c("binary", "categorical") || isTRUE(has_dummy)) {
      for (cn in cols) at[[cn]] <- 0
      base <- NA_character_
      coding <- tryCatch(
        variable_coding_for_node(state, pid, data),
        error = function(e) NULL
      )
      if (!is.null(coding) && !is.na(coding$base) && nzchar(coding$base)) {
        base <- as.character(coding$base)
      } else if (identical(kind, "binary")) {
        base <- "0"
      } else {
        base <- "reference"
      }
      labels <- c(labels, sprintf("%s = %s", lab, base))
    } else {
      # Continuous (and interaction product treated as numeric)
      mu <- if (!is.null(mf) && !is.na(xn) && xn %in% names(mf)) {
        mean(as.numeric(mf[[xn]]), na.rm = TRUE)
      } else if (!is.null(raw)) {
        mean(as.numeric(raw), na.rm = TRUE)
      } else {
        0
      }
      if (!is.finite(mu)) mu <- 0
      for (cn in cols) {
        if (identical(cn, xn) || identical(cn, sanitize_id(xn))) {
          at[[cn]] <- mu
        } else {
          # Centered poly powers are 0 at the training mean
          at[[cn]] <- 0
        }
      }
      labels <- c(labels, sprintf("%s = mean", lab))
    }
  }
  list(at = at, labels = unique(labels))
}

#' Focal predictor grid for emmeans (`at` entries for the focal terms)
#' @keywords internal
emmeans_focal_at <- function(fit, focal, x_grid) {
  at <- list()
  if (is.null(fit) || is.null(focal) || !nzchar(focal) || !length(x_grid)) {
    return(at)
  }
  x_grid <- as.numeric(x_grid)
  x_grid <- x_grid[is.finite(x_grid)]
  if (!length(x_grid)) return(at)
  at[[focal]] <- x_grid
  mf <- path_model_frame(fit)
  x_mu <- if (!is.null(mf) && focal %in% names(mf)) {
    mean(as.numeric(mf[[focal]]), na.rm = TRUE)
  } else {
    mean(x_grid, na.rm = TRUE)
  }
  if (!is.finite(x_mu)) x_mu <- 0
  xc <- x_grid - x_mu
  mm <- path_model_matrix_names(fit)
  sx <- sanitize_id(focal)
  for (d in 2:6) {
    pn <- poly_col_name(focal, d)
    if (!pn %in% mm) {
      pn2 <- poly_col_name(sx, d)
      if (pn2 %in% mm) pn <- pn2 else next
    }
    at[[pn]] <- xc^d
  }
  at
}

#' Interval columns from an emmeans `summary()` data frame
#'
#' lm/glm use `lower.CL` / `upper.CL`; asymptotic GLMs use `asymp.LCL` /
#' `asymp.UCL`; brms (Bayesian) emmeans use `lower.HPD` / `upper.HPD`.
#' @keywords internal
emmeans_summary_ci_bounds <- function(s, ycol) {
  lo <- if ("lower.CL" %in% names(s)) {
    s$lower.CL
  } else if ("asymp.LCL" %in% names(s)) {
    s$asymp.LCL
  } else if ("lower.HPD" %in% names(s)) {
    s$lower.HPD
  } else if ("lower.HDI" %in% names(s)) {
    s$lower.HDI
  } else {
    s[[ycol]]
  }
  hi <- if ("upper.CL" %in% names(s)) {
    s$upper.CL
  } else if ("asymp.UCL" %in% names(s)) {
    s$asymp.UCL
  } else if ("upper.HPD" %in% names(s)) {
    s$upper.HPD
  } else if ("upper.HDI" %in% names(s)) {
    s$upper.HDI
  } else {
    s[[ycol]]
  }
  list(lo = as.numeric(lo), hi = as.numeric(hi))
}

#' Level means for SMT treatment-dummy coding (omnibus / multi-level factors)
#'
#' Model matrix uses `Var__Level` columns rather than a factor named `Var`, so
#' emmeans(`~ Var`) fails. For each plotted level, set that level's dummy to 1
#' (base = all 0) and evaluate one prediction.
#'
#' @param levels Character factor levels in plot order (base first).
#' @return data.frame with `x`, `x_lab`, `y`, `ymin`, `ymax`, or NULL.
#' @keywords internal
treatment_dummy_level_curve <- function(fit, focal, levels, hold_at = list()) {
  if (is.null(fit) || is.null(focal) || !nzchar(as.character(focal))) {
    return(NULL)
  }
  levels <- as.character(levels %||% character())
  levels <- levels[nzchar(levels)]
  if (length(levels) < 2L) return(NULL)
  dummies <- focal_dummy_columns(fit, focal)
  if (!length(dummies)) return(NULL)

  sx <- sanitize_id(as.character(focal)[[1]])
  # Map level label → dummy column (prefer Var__Level, then Var_Level)
  col_for_level <- function(lev) {
    candidates <- c(paste0(sx, "__", lev), paste0(sx, "_", lev))
    hit <- candidates[candidates %in% dummies]
    if (length(hit)) hit[[1]] else NA_character_
  }
  mapped <- vapply(levels[-1L], col_for_level, character(1))
  if (!any(nzchar(mapped) & !is.na(mapped))) return(NULL)

  rows <- vector("list", length(levels))
  for (i in seq_along(levels)) {
    at <- hold_at %||% list()
    for (d in dummies) at[[d]] <- 0
    if (i > 1L && !is.na(mapped[[i - 1L]]) && nzchar(mapped[[i - 1L]])) {
      at[[mapped[[i - 1L]]]] <- 1
    }
    # Vary the first dummy so emmeans/ref_grid has a focal; then read the
    # prediction at this pattern. Prefer ordinal / response helpers that accept
    # hold_at for all dummies via a dedicated predict path.
    cell <- treatment_dummy_predict_cell(fit, at)
    if (is.null(cell)) return(NULL)
    rows[[i]] <- data.frame(
      x = i,
      x_lab = levels[[i]],
      y = cell$y,
      ymin = cell$ymin,
      ymax = cell$ymax,
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, rows)
  if (is.null(out) || !nrow(out)) return(NULL)
  out$x <- factor(out$x_lab, levels = levels)
  out
}

#' One prediction (+ CI when available) at a fully specified dummy `at` list
#' @keywords internal
treatment_dummy_predict_cell <- function(fit, at) {
  at <- at %||% list()
  foc <- names(at)[1]
  if (is.null(foc) || !nzchar(foc)) return(NULL)
  if (!requireNamespace("emmeans", quietly = TRUE)) return(NULL)

  use_mean_class <- inherits(fit, c("clm", "clmm"))
  use_response <- path_fit_use_response_scale(fit)
  em <- tryCatch(
    {
      if (use_mean_class) {
        emmeans::emmeans(
          fit,
          specs = stats::as.formula(paste("~", foc)),
          at = at,
          mode = "mean.class"
        )
      } else {
        rg <- emmeans::ref_grid(fit, at = at)
        emmeans::emmeans(rg, stats::as.formula(paste("~", foc)))
      }
    },
    error = function(e) {
      if (exists("smt_debug", mode = "function")) {
        smt_debug("treatment_dummy_predict_cell failed: ", e$message)
      }
      NULL
    }
  )
  if (is.null(em)) return(NULL)
  s <- tryCatch(
    {
      if (use_mean_class) {
        summary(em)
      } else {
        summary(em, type = if (use_response) "response" else "link")
      }
    },
    error = function(e) tryCatch(summary(em), error = function(e2) NULL)
  )
  if (is.null(s) || !nrow(s)) return(NULL)
  s <- as.data.frame(s)
  ycol <- if ("mean.class" %in% names(s)) {
    "mean.class"
  } else if ("emmean" %in% names(s)) {
    "emmean"
  } else if ("response" %in% names(s)) {
    "response"
  } else if ("prob" %in% names(s)) {
    "prob"
  } else if ("rate" %in% names(s)) {
    "rate"
  } else if ("prediction" %in% names(s)) {
    "prediction"
  } else {
    return(NULL)
  }
  # Prefer the row matching the requested at value when multiple rows appear
  row_i <- 1L
  if (foc %in% names(s) && foc %in% names(at)) {
    want <- at[[foc]]
    hit <- which(s[[foc]] == want)
    if (length(hit)) row_i <- hit[[1]]
  }
  bounds <- emmeans_summary_ci_bounds(s, ycol)
  list(
    y = as.numeric(s[[ycol]][[row_i]]),
    ymin = as.numeric(bounds$lo[[row_i]]),
    ymax = as.numeric(bounds$hi[[row_i]])
  )
}

#' Expected category score curve for ordinal::clm / clmm
#'
#' Uses emmeans `mode = "mean.class"` (Σ k · P(Y = k) with SE / CI). Latent-mode
#' emmeans do not share the 1…K axis of observed Likert scores. Falls back to
#' `predict(..., type = "prob")` without intervals when emmeans is unavailable.
#'
#' @return data.frame with `x`, `y`, `ymin`, `ymax`, `x_lab`, or NULL.
#' @keywords internal
ordinal_edge_curve <- function(fit, focal, hold_at = list(),
                               x_grid = NULL, x_levels = NULL) {
  if (is.null(fit) || is.null(focal) || !nzchar(as.character(focal))) {
    return(NULL)
  }
  if (!inherits(fit, c("clm", "clmm"))) return(NULL)
  focal <- as.character(focal)[[1]]

  if (!is.null(x_levels) && length(x_levels)) {
    xs <- x_levels
  } else if (!is.null(x_grid) && length(x_grid)) {
    xs <- as.numeric(x_grid)
    xs <- xs[is.finite(xs)]
  } else {
    return(NULL)
  }
  if (!length(xs)) return(NULL)

  at <- hold_at %||% list()
  at[[focal]] <- xs

  if (requireNamespace("emmeans", quietly = TRUE)) {
    em <- tryCatch(
      emmeans::emmeans(
        fit,
        specs = stats::as.formula(paste("~", focal)),
        at = at,
        mode = "mean.class"
      ),
      error = function(e) {
        if (exists("smt_debug", mode = "function")) {
          smt_debug("ordinal_edge_curve emmeans failed: ", e$message)
        }
        NULL
      }
    )
    if (!is.null(em)) {
      s <- tryCatch(
        as.data.frame(summary(em)),
        error = function(e) NULL
      )
      if (!is.null(s) && nrow(s)) {
        ycol <- if ("mean.class" %in% names(s)) {
          "mean.class"
        } else if ("emmean" %in% names(s)) {
          "emmean"
        } else {
          NA_character_
        }
        if (!is.na(ycol) && focal %in% names(s)) {
          bounds <- emmeans_summary_ci_bounds(s, ycol)
          x_raw <- s[[focal]]
          x_num <- suppressWarnings(as.numeric(x_raw))
          return(data.frame(
            x = if (all(is.finite(x_num))) x_num else as.numeric(seq_along(x_raw)),
            x_lab = as.character(x_raw),
            y = as.numeric(s[[ycol]]),
            ymin = as.numeric(bounds$lo),
            ymax = as.numeric(bounds$hi),
            stringsAsFactors = FALSE
          ))
        }
      }
    }
  }

  # Fallback: point expected category, no interval
  mf <- path_model_frame(fit)
  if (is.null(mf) || !nrow(mf) || !focal %in% names(mf)) return(NULL)
  n <- length(xs)
  nd <- mf[rep(1L, n), , drop = FALSE]
  rownames(nd) <- NULL
  for (nm in names(hold_at %||% list())) {
    if (!nm %in% names(nd)) next
    val <- hold_at[[nm]]
    if (length(val) == 1L) nd[[nm]] <- val
    else if (length(val) == n) nd[[nm]] <- val
  }
  nd[[focal]] <- xs
  fml <- path_fixed_formula(fit)
  if (!is.null(fml)) {
    lhs <- tryCatch(fml[[2L]], error = function(e) NULL)
    resp <- if (!is.null(lhs)) as.character(lhs)[[1]] else NA_character_
    if (length(resp) == 1L && !is.na(resp) && nzchar(resp) && resp %in% names(nd)) {
      nd[[resp]] <- NULL
    }
  }
  pr <- tryCatch(
    stats::predict(fit, newdata = nd, type = "prob"),
    error = function(e) NULL
  )
  if (is.null(pr)) return(NULL)
  if (is.list(pr) && !is.null(pr$fit)) pr <- pr$fit
  pr <- as.matrix(pr)
  if (!nrow(pr) || !ncol(pr) || nrow(pr) != n) return(NULL)
  y <- as.numeric(pr %*% seq_len(ncol(pr)))
  data.frame(
    x = if (is.numeric(xs)) as.numeric(xs) else as.numeric(seq_along(xs)),
    x_lab = as.character(xs),
    y = y,
    ymin = y,
    ymax = y,
    stringsAsFactors = FALSE
  )
}

#' emmeans prediction curve / level means for a focal predictor
#'
#' @return data.frame with `x`, `y`, `ymin`, `ymax` (and optional `x_lab`), or NULL.
#' @keywords internal
emmeans_edge_curve <- function(fit, focal, hold_at = list(),
                               x_grid = NULL, x_levels = NULL) {
  if (is.null(fit) || is.null(focal) || !nzchar(as.character(focal))) {
    return(NULL)
  }

  # Ordinal models: expected category on the 1…K score axis
  if (inherits(fit, c("clm", "clmm"))) {
    return(ordinal_edge_curve(
      fit, focal, hold_at = hold_at, x_grid = x_grid, x_levels = x_levels
    ))
  }

  if (!requireNamespace("emmeans", quietly = TRUE)) return(NULL)

  focal <- as.character(focal)
  at <- hold_at %||% list()
  specs <- stats::as.formula(paste("~", focal))

  if (!is.null(x_levels) && length(x_levels)) {
    at[[focal]] <- x_levels
  } else if (!is.null(x_grid) && length(x_grid)) {
    at <- utils::modifyList(at, emmeans_focal_at(fit, focal, x_grid))
  } else {
    return(NULL)
  }

  use_response <- path_fit_use_response_scale(fit)
  em <- tryCatch(
    {
      rg <- emmeans::ref_grid(fit, at = at)
      emmeans::emmeans(rg, specs)
    },
    error = function(e) {
      if (exists("smt_debug", mode = "function")) {
        smt_debug("emmeans_edge_curve failed: ", e$message)
      }
      NULL
    }
  )
  if (is.null(em)) return(NULL)

  s <- tryCatch(
    summary(em, type = if (use_response) "response" else "link"),
    error = function(e) tryCatch(summary(em), error = function(e2) NULL)
  )
  if (is.null(s) || !nrow(s)) return(NULL)
  s <- as.data.frame(s)

  ycol <- if ("mean.class" %in% names(s)) {
    "mean.class"
  } else if ("emmean" %in% names(s)) {
    "emmean"
  } else if ("response" %in% names(s)) {
    "response"
  } else if ("prob" %in% names(s)) {
    "prob"
  } else if ("rate" %in% names(s)) {
    "rate"
  } else if ("prediction" %in% names(s)) {
    "prediction"
  } else {
    return(NULL)
  }
  bounds <- emmeans_summary_ci_bounds(s, ycol)
  lo <- bounds$lo
  hi <- bounds$hi

  x_raw <- s[[focal]]
  x_num <- suppressWarnings(as.numeric(x_raw))
  data.frame(
    x = if (all(is.finite(x_num))) x_num else as.numeric(as.factor(x_raw)),
    x_lab = as.character(x_raw),
    y = as.numeric(s[[ycol]]),
    ymin = as.numeric(lo),
    ymax = as.numeric(hi),
    stringsAsFactors = FALSE
  )
}

#' Predicted curve for a polynomial-expanded focal predictor
#'
#' `emmeans` holds higher-power columns (e.g. `X_p2`) fixed when varying `X`,
#' which yields a straight line. This helper rebuilds centered powers to match
#' [`expand_continuous_predictor`] and uses `predict()`.
#' @keywords internal
poly_edge_curve_data <- function(fit, focal, x_grid, y_binary = FALSE) {
  if (is.null(fit) || is.null(focal) || !nzchar(as.character(focal))) {
    return(NULL)
  }
  x_grid <- suppressWarnings(as.numeric(x_grid))
  x_grid <- x_grid[is.finite(x_grid)]
  if (!length(x_grid)) return(NULL)
  focal <- as.character(focal)[[1]]
  mf <- path_model_frame(fit)
  if (is.null(mf) || !focal %in% names(mf)) return(NULL)
  x_train <- suppressWarnings(as.numeric(mf[[focal]]))
  center <- mean(x_train, na.rm = TRUE)
  if (!is.finite(center)) center <- 0

  n <- length(x_grid)
  nd <- mf[rep(1L, n), , drop = FALSE]
  rownames(nd) <- NULL
  # Drop response so predict() doesn't require it. brmsformula[[2]] is not the
  # LHS — unwrap via path_fixed_formula() first.
  resp <- NA_character_
  fml <- path_fixed_formula(fit)
  if (!is.null(fml)) {
    lhs <- tryCatch(fml[[2L]], error = function(e) NULL)
    if (!is.null(lhs)) {
      resp <- as.character(lhs)[[1]]
    }
  }
  if (length(resp) == 1L && !is.na(resp) && nzchar(resp) &&
        resp %in% names(nd)) {
    nd[[resp]] <- NULL
  }
  nd[[focal]] <- x_grid
  xc <- x_grid - center
  for (d in 2:6) {
    nm <- poly_col_name(focal, d)
    if (nm %in% names(mf)) {
      nd[[nm]] <- xc^d
    }
  }

  use_response <- path_fit_use_response_scale(fit, y_binary = y_binary)
  if (inherits(fit, c("clm", "clmm"))) {
    return(ordinal_edge_curve(fit, focal, x_grid = x_grid))
  }
  # brms::predict returns a summary matrix (Estimate / Est.Error / …), not
  # list(fit=, se.fit=). Prefer posterior_epred when available.
  if (inherits(fit, "brmsfit")) {
    pe <- tryCatch(
      brms::posterior_epred(fit, newdata = nd),
      error = function(e) {
        if (exists("smt_debug", mode = "function")) {
          smt_debug("poly_edge_curve_data brms epred failed: ", e$message)
        }
        NULL
      }
    )
    if (is.null(pe) || !is.matrix(pe) || ncol(pe) != n) return(NULL)
    fit_y <- as.numeric(colMeans(pe, na.rm = TRUE))
    se <- as.numeric(apply(pe, 2L, stats::sd, na.rm = TRUE))
  } else {
    pred <- tryCatch(
      {
        if (use_response) {
          stats::predict(fit, newdata = nd, type = "response", se.fit = TRUE)
        } else {
          stats::predict(fit, newdata = nd, se.fit = TRUE)
        }
      },
      error = function(e) {
        if (exists("smt_debug", mode = "function")) {
          smt_debug("poly_edge_curve_data failed: ", e$message)
        }
        NULL
      }
    )
    if (is.null(pred)) return(NULL)
    if (is.list(pred) && !is.null(pred$fit)) {
      fit_y <- as.numeric(pred$fit)
      se <- as.numeric(pred$se.fit)
    } else if (is.matrix(pred) && "Estimate" %in% colnames(pred)) {
      fit_y <- as.numeric(pred[, "Estimate"])
      se <- if ("Est.Error" %in% colnames(pred)) {
        as.numeric(pred[, "Est.Error"])
      } else {
        rep(NA_real_, length(fit_y))
      }
    } else if (is.atomic(pred)) {
      fit_y <- as.numeric(pred)
      se <- rep(NA_real_, length(fit_y))
    } else {
      return(NULL)
    }
  }
  if (!length(fit_y) || length(fit_y) != n) return(NULL)
  if (!length(se) || length(se) != n || any(!is.finite(se))) {
    se <- rep(0, n)
  }
  data.frame(
    x = x_grid,
    x_lab = as.character(x_grid),
    y = fit_y,
    ymin = fit_y - 1.96 * se,
    ymax = fit_y + 1.96 * se,
    stringsAsFactors = FALSE
  )
}

#' Partial-residual coordinates for a focal continuous predictor
#'
#' Uses `residuals(fit, type = "partial")` for the linear term column. Falls
#' back to NULL when unavailable (caller should use observed points).
#' @keywords internal
partial_residual_xy <- function(fit, focal) {
  if (is.null(fit) || is.null(focal) || !nzchar(focal)) return(NULL)
  pr <- tryCatch(
    stats::residuals(fit, type = "partial"),
    error = function(e) NULL
  )
  if (is.null(pr)) return(NULL)
  pr <- as.matrix(pr)
  if (!focal %in% colnames(pr)) return(NULL)
  mf <- path_model_frame(fit)
  if (is.null(mf) || !focal %in% names(mf)) return(NULL)
  x <- as.numeric(mf[[focal]])
  y <- as.numeric(pr[, focal])
  ok <- is.finite(x) & is.finite(y)
  if (!any(ok)) return(NULL)
  data.frame(x = x[ok], y = y[ok], stringsAsFactors = FALSE)
}

#' Interaction simple slopes via emmeans on the response scale
#'
#' With formula terms `A + B + A:B`, `emmeans(~ A * B, type = "response")`
#' returns cell means on the plot scale. Used for × → DV overlays.
#'
#' @return data.frame with `x`, `y`, `z` (and optional ymin/ymax), or NULL
#' @keywords internal
emmeans_interaction_simple_slopes <- function(fit, state, ix_id, x_id, z_id,
                                              group_levels = NULL,
                                              hold_at = list(),
                                              dodge_width = interaction_cat_dodge_width()) {
  if (is.null(fit) || !requireNamespace("emmeans", quietly = TRUE)) {
    return(NULL)
  }
  if (inherits(fit, c("clm", "clmm"))) return(NULL)
  x_nm <- tryCatch(lavaan_var_name(state, x_id), error = function(e) NA_character_)
  z_nm <- tryCatch(lavaan_var_name(state, z_id), error = function(e) NA_character_)
  if (is.na(x_nm) || is.na(z_nm) || !nzchar(x_nm) || !nzchar(z_nm)) {
    return(NULL)
  }
  mf <- path_model_frame(fit)
  if (is.null(mf) || !x_nm %in% names(mf) || !z_nm %in% names(mf)) {
    return(NULL)
  }

  # Binary / 0-1 coded sides: grid at 0 and 1
  x_vals <- sort(unique(as.numeric(mf[[x_nm]])))
  z_vals <- sort(unique(as.numeric(mf[[z_nm]])))
  x_vals <- x_vals[is.finite(x_vals)]
  z_vals <- z_vals[is.finite(z_vals)]
  if (length(x_vals) < 2L || length(z_vals) < 2L) {
    # Fall back to 0/1 treatment coding
    x_vals <- c(0, 1)
    z_vals <- c(0, 1)
  } else {
    x_vals <- range(x_vals)
    z_vals <- range(z_vals)
  }

  if (is.null(group_levels) || length(group_levels) < 2L) {
    group_levels <- c("0", "1")
  }
  group_levels <- as.character(group_levels)
  g_ref <- group_levels[[1]]
  g_act <- group_levels[[min(2L, length(group_levels))]]

  at <- hold_at %||% list()
  at[[x_nm]] <- x_vals
  at[[z_nm]] <- z_vals

  use_response <- path_fit_use_response_scale(fit)
  specs <- stats::as.formula(paste("~", x_nm, "*", z_nm))
  em <- tryCatch(
    {
      rg <- emmeans::ref_grid(fit, at = at)
      emmeans::emmeans(rg, specs)
    },
    error = function(e) {
      if (exists("smt_debug", mode = "function")) {
        smt_debug("emmeans_interaction_simple_slopes failed: ", e$message)
      }
      NULL
    }
  )
  if (is.null(em)) return(NULL)
  s <- tryCatch(
    summary(em, type = if (use_response) "response" else "link"),
    error = function(e) tryCatch(summary(em), error = function(e2) NULL)
  )
  if (is.null(s) || !nrow(s)) return(NULL)
  s <- as.data.frame(s)
  ycol <- if ("response" %in% names(s)) {
    "response"
  } else if ("emmean" %in% names(s)) {
    "emmean"
  } else if ("prob" %in% names(s)) {
    "prob"
  } else if ("rate" %in% names(s)) {
    "rate"
  } else {
    return(NULL)
  }
  if (!x_nm %in% names(s) || !z_nm %in% names(s)) return(NULL)

  offs <- interaction_group_dodge_offsets(group_levels, dodge_width)
  z_num <- suppressWarnings(as.numeric(s[[z_nm]]))
  z_is_act <- if (all(is.finite(z_num))) {
    z_num >= mean(range(z_vals))
  } else {
    as.integer(as.factor(s[[z_nm]])) > 1L
  }
  x_num <- suppressWarnings(as.numeric(s[[x_nm]]))
  if (!all(is.finite(x_num))) {
    x_num <- as.numeric(as.factor(s[[x_nm]])) - 1
  }
  # Map to plot 0/1 axis
  x01 <- if (diff(range(x_vals)) > 0) {
    (x_num - min(x_vals)) / diff(range(x_vals))
  } else {
    x_num
  }

  out <- data.frame(
    x = x01,
    y = as.numeric(s[[ycol]]),
    z = factor(
      ifelse(z_is_act, g_act, g_ref),
      levels = group_levels
    ),
    stringsAsFactors = FALSE
  )
  for (g in group_levels) {
    off <- unname(offs[[g]])
    if (length(off) == 1L && is.finite(off)) {
      hit <- as.character(out$z) == g
      out$x[hit] <- out$x[hit] + off
    }
  }
  bounds <- emmeans_summary_ci_bounds(s, ycol)
  out$ymin <- as.numeric(bounds$lo)
  out$ymax <- as.numeric(bounds$hi)
  out
}

#' ggplot layers for an emmeans curve / categorical means
#' @keywords internal
emmeans_fit_layers <- function(curve_df, categorical = FALSE,
                               y_binary = FALSE) {
  if (is.null(curve_df) || !nrow(curve_df)) return(list())
  col <- if (y_binary) "#C0392B" else "#1F7A4D"
  fill <- if (y_binary) "#C0392B55" else "#1F7A4D55"
  if (isTRUE(categorical)) {
    list(
      ggplot2::geom_errorbar(
        data = curve_df,
        ggplot2::aes(x = .data$x_lab, y = .data$y, ymin = .data$ymin, ymax = .data$ymax),
        inherit.aes = FALSE,
        width = 0.15,
        color = col,
        linewidth = 0.7
      ),
      ggplot2::geom_point(
        data = curve_df,
        ggplot2::aes(x = .data$x_lab, y = .data$y),
        inherit.aes = FALSE,
        size = 3,
        color = col
      )
    )
  } else {
    list(
      ggplot2::geom_ribbon(
        data = curve_df,
        ggplot2::aes(x = .data$x, ymin = .data$ymin, ymax = .data$ymax),
        inherit.aes = FALSE,
        fill = fill,
        alpha = 0.35
      ),
      ggplot2::geom_line(
        data = curve_df,
        ggplot2::aes(x = .data$x, y = .data$y),
        inherit.aes = FALSE,
        color = col,
        linewidth = 1.05
      )
    )
  }
}
