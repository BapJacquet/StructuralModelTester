#' Topological order of structural DV node ids
#' @keywords internal
structural_dv_topo_order <- function(state) {
  state <- ensure_edge_to_port(state)
  dvs <- structural_dv_ids(state)
  if (!length(dvs)) return(character())
  struct <- state$edges[
    !state$edges$type %in% c("measurement", "definitional") &
      state$edges$to %in% dvs,
    ,
    drop = FALSE
  ]
  if (!nrow(struct)) return(dvs)

  # Predecessors that are themselves structural DVs (mediators)
  pred_dvs <- lapply(dvs, function(dv) {
    fr <- unique(as.character(struct$from[struct$to == dv]))
    intersect(fr, dvs)
  })
  names(pred_dvs) <- dvs

  remaining <- dvs
  ordered <- character()
  while (length(remaining)) {
    ready <- remaining[
      vapply(remaining, function(dv) {
        all(pred_dvs[[dv]] %in% ordered)
      }, logical(1))
    ]
    if (!length(ready)) {
      # Cycle or incomplete — append rest in current order
      return(c(ordered, remaining))
    }
    ordered <- c(ordered, ready)
    remaining <- setdiff(remaining, ready)
  }
  ordered
}

#' Column name used when writing simulated variables
#' @keywords internal
node_sim_column <- function(state, node_id) {
  lavaan_var_name(state, node_id)
}

#' Mean-center a numeric vector (0 if empty / all non-finite)
#'
#' Used for continuous predictors in simulation so edge prior means are
#' unstandardized slopes `b` (no intercept in the sim equation).
#' @keywords internal
sim_center <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  ok <- is.finite(x)
  out <- rep(0, length(x))
  if (!any(ok)) return(out)
  out[ok] <- x[ok] - mean(x[ok])
  out
}

#' Draw one exogenous continuous simulation column
#' @keywords internal
sim_draw_continuous_column <- function(state, node_id, n) {
  sp <- node_sim_params(state, node_id)
  x <- stats::rnorm(n, mean = sp$mean, sd = sp$sd)
  sim_clamp_values(x, min = sp$min, max = sp$max)
}

#' Assign factor levels across `n` units (subjects or rows)
#'
#' Probability mode: multinomial draws. Exact mode: balanced tiling of
#' per-level counts (shuffled), recycled to length `n`.
#' @keywords internal
sim_assign_factor_levels <- function(state, node_id, n) {
  levs <- node_sim_factor_levels(state, node_id, data = NULL)
  if (!length(levs)) {
    return(sim_draw_continuous_column(state, node_id, n))
  }
  alloc <- node_sim_alloc_mode(state, node_id)
  if (identical(alloc, "exact")) {
    counts <- node_sim_level_counts(state, node_id, data = NULL)
    w <- as.integer(counts[levs])
    w[!is.finite(w) | is.na(w) | w < 0L] <- 0L
    if (sum(w) <= 0L) w[] <- 1L
    block <- rep(levs, times = w)
    if (!length(block)) block <- levs
    reps <- max(1L, as.integer(ceiling(n / length(block))))
    pool <- sample(rep(block, times = reps))
    return(factor(pool[seq_len(n)], levels = levs))
  }
  props <- node_sim_level_props(state, node_id, data = NULL)
  props <- normalize_sim_props(props, levs)
  drawn <- sample(levs, size = n, replace = TRUE, prob = as.numeric(props[levs]))
  factor(drawn, levels = levs)
}

#' Draw one exogenous simulation column for a node (legacy row-wise helper)
#' @keywords internal
sim_draw_node_column <- function(state, node_id, n) {
  kind <- node_sim_var_kind(state, node_id, data = NULL)
  if (kind %in% c("categorical", "binary")) {
    return(sim_assign_factor_levels(state, node_id, n))
  }
  sim_draw_continuous_column(state, node_id, n)
}

#' Within-subject cell grid from all intra categorical factors
#'
#' Cartesian product of levels; cell weight = product of exact counts
#' (probability-mode intra factors contribute weight 1 per level).
#' @return data.frame of factor columns (already expanded by weight), or
#'   NULL when there are no intra factors.
#' @keywords internal
sim_build_intra_design <- function(state, intra_ids) {
  if (!length(intra_ids)) return(NULL)
  level_lists <- list()
  weights_by_factor <- list()
  col_names <- character(length(intra_ids))
  for (i in seq_along(intra_ids)) {
    id <- intra_ids[[i]]
    nm <- node_sim_column(state, id)
    levs <- node_sim_factor_levels(state, id, data = NULL)
    if (!length(levs)) {
      stop(
        sprintf("Intra factor '%s' needs at least one level to simulate.", nm),
        call. = FALSE
      )
    }
    col_names[[i]] <- nm
    level_lists[[nm]] <- levs
    if (identical(node_sim_alloc_mode(state, id), "exact")) {
      counts <- node_sim_level_counts(state, id, data = NULL)
      w <- as.integer(counts[levs])
      w[!is.finite(w) | is.na(w) | w < 0L] <- 0L
      if (sum(w) <= 0L) w[] <- 1L
      weights_by_factor[[nm]] <- stats::setNames(w, levs)
    } else {
      weights_by_factor[[nm]] <- stats::setNames(rep(1L, length(levs)), levs)
    }
  }
  grid <- expand.grid(level_lists, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  w <- rep(1L, nrow(grid))
  for (nm in names(weights_by_factor)) {
    w <- w * as.integer(weights_by_factor[[nm]][as.character(grid[[nm]])])
  }
  w[!is.finite(w) | is.na(w) | w < 0L] <- 0L
  if (all(w == 0L)) w[] <- 1L
  expanded <- grid[rep(seq_len(nrow(grid)), times = w), , drop = FALSE]
  rownames(expanded) <- NULL
  for (nm in names(level_lists)) {
    expanded[[nm]] <- factor(as.character(expanded[[nm]]), levels = level_lists[[nm]])
  }
  expanded
}

#' Numeric predictor contribution for a simulated edge
#' @keywords internal
sim_edge_predictor <- function(state, dat, from_id, level = NA_character_) {
  from_nm <- node_sim_column(state, from_id)
  x <- dat[[from_nm]]
  kind <- node_sim_var_kind(state, from_id, data = NULL)
  if (kind %in% c("categorical", "binary") || is.factor(x) || is.character(x)) {
    levs <- node_sim_factor_levels(state, from_id, data = NULL)
    base <- levs[[1]]
    x_chr <- as.character(x)
    if (!is.na(level) && nzchar(as.character(level))) {
      return(as.numeric(x_chr == as.character(level)))
    }
    # Omnibus / unleveled: equal prior applied to every non-base level later
    # by returning a matrix of indicators (list) — caller handles vectors.
    non_base <- setdiff(levs, base)
    if (!length(non_base)) return(rep(0, length(x_chr)))
    inds <- lapply(non_base, function(lv) as.numeric(x_chr == lv))
    names(inds) <- non_base
    return(inds)
  }
  # Continuous: unstandardized expected b on mean-centered X
  sim_center(x)
}

#' Numeric series for one side of a simulated interaction (match fit coding)
#'
#' Mirrors `interaction_factor_series`:
#' binary → 0/1 vs declared base ([binary01_for_node]), continuous →
#' mean-centered, categorical → non-base (or level-restricted) indicators.
#' Returns a list of numeric vectors (length 1 for binary/continuous/split;
#' one per non-base level for omnibus categorical).
#' @keywords internal
sim_interaction_factor_series <- function(state, dat, node_id,
                                         level = NA_character_) {
  nm <- node_sim_column(state, node_id)
  x <- dat[[nm]]
  n <- length(x)
  kind <- node_sim_var_kind(state, node_id, data = NULL)
  level <- if (is.null(level) || is.na(level) || !nzchar(as.character(level))) {
    NA_character_
  } else {
    as.character(level)
  }

  if (identical(kind, "categorical")) {
    levs <- node_sim_factor_levels(state, node_id, data = NULL)
    if (!length(levs)) return(list(rep(0, n)))
    base <- levs[[1]]
    non_base <- setdiff(levs, base)
    cm <- node_cat_mode(state, node_id)
    if (!is.na(level)) {
      return(list(as.numeric(as.character(x) == level)))
    }
    if (identical(cm, "omnibus") || !length(non_base)) {
      if (!length(non_base)) return(list(rep(0, n)))
      return(lapply(non_base, function(lv) {
        as.numeric(as.character(x) == lv)
      }))
    }
    # Split categorical without a level: no well-defined product term
    return(list(rep(0, n)))
  }

  if (identical(kind, "binary")) {
    return(list(as.numeric(binary01_for_node(state, node_id, x))))
  }

  # Continuous: mean-centered product coding (same as factor_numeric_for_product)
  xv <- suppressWarnings(as.numeric(x))
  ok <- is.finite(xv)
  out <- rep(0, n)
  if (any(ok)) out[ok] <- xv[ok] - mean(xv[ok])
  list(out)
}

#' Interaction product contribution matching the analysis coding
#'
#' For omnibus categorical sides, applies the same prior mean to every
#' non-base × partner product (sum of products), matching how confirmatory
#' omnibus mains reuse one prior across indicators.
#' @keywords internal
sim_interaction_predictor <- function(state, dat, ix_id) {
  fac <- interaction_factors(state, ix_id)
  if (is.na(fac$a) || is.na(fac$b) || !nzchar(fac$a) || !nzchar(fac$b)) {
    return(NULL)
  }
  series_a <- sim_interaction_factor_series(state, dat, fac$a, fac$level_a)
  series_b <- sim_interaction_factor_series(state, dat, fac$b, fac$level_b)
  if (!length(series_a) || !length(series_b)) return(NULL)
  n <- length(series_a[[1]])
  prod <- rep(0, n)
  for (va in series_a) {
    for (vb in series_b) {
      prod <- prod + as.numeric(va) * as.numeric(vb)
    }
  }
  prod
}

#' TRUE if node is only (or also) a measurement indicator
#'
#' Targets of `measurement` edges are generated from latent scores, not as
#' independent exogenous draws.
#' @keywords internal
is_measurement_indicator_node <- function(state, node_id) {
  state <- ensure_edge_to_port(state)
  if (!nrow(state$edges)) return(FALSE)
  any(state$edges$type == "measurement" & state$edges$to == node_id)
}

#' Loading used when simulating an indicator from a latent
#'
#' Uses the measurement edge Expected effect (`prior_mean`). Unset / zero
#' loadings default to 1 so indicators are not pure noise out of the box.
#' @keywords internal
sim_measurement_loading <- function(state, edge_id) {
  lam <- edge_prior(state, edge_id)$mean
  if (!is.finite(lam)) lam <- 0
  if (abs(as.numeric(lam)) <= 1e-12) 1 else as.numeric(lam)
}

#' Residual noise SD so realized Var(Y) ≈ outcome_sd² given predictor η
#'
#' `sim_outcome_sd` is the **target outcome SD**. Noise is
#' `σ = sqrt(sy² − Var(η))` when structural variance is below the target;
#' otherwise σ is floored and `overshoot = TRUE` (η is not rescaled, so
#' Expected raw slopes stay intact).
#'
#' @return list(sigma, overshoot, outcome_sd, var_eta)
#' @keywords internal
sim_backsolve_noise_sd <- function(eta, outcome_sd, floor = 0.01) {
  outcome_sd <- as.numeric(outcome_sd)[[1]]
  if (!is.finite(outcome_sd) || outcome_sd <= 0) outcome_sd <- 1
  floor <- as.numeric(floor)[[1]]
  if (!is.finite(floor) || floor < 0) floor <- 0.01
  eta <- as.numeric(eta)
  eta <- eta[is.finite(eta)]
  v <- if (length(eta) >= 2L) stats::var(eta) else 0
  if (!is.finite(v) || v < 0) v <- 0
  target_v <- outcome_sd * outcome_sd
  if (v >= target_v) {
    return(list(
      sigma = floor,
      overshoot = TRUE,
      outcome_sd = outcome_sd,
      var_eta = v
    ))
  }
  sigma <- sqrt(target_v - v)
  if (!is.finite(sigma) || sigma < floor) sigma <- floor
  list(
    sigma = as.numeric(sigma),
    overshoot = FALSE,
    outcome_sd = outcome_sd,
    var_eta = v
  )
}

#' Beta precision φ from a target outcome SD on the observed scale
#'
#' Uses the Beta variance at μ = 0.5: `sd² = 0.25 / (φ + 1)`.
#' `unit_range` is `(max − min)` when the DV is stored on a raw scale and
#' fitted after `unit01` / `unit01_open`; otherwise 1 (already on (0, 1)).
#' Impossible / huge SDs fall back to φ = 10 (mild concentration).
#'
#' @keywords internal
sim_beta_precision <- function(outcome_sd, unit_range = 1) {
  outcome_sd <- as.numeric(outcome_sd)[[1]]
  unit_range <- as.numeric(unit_range)[[1]]
  if (!is.finite(unit_range) || unit_range <= 0) unit_range <- 1
  sd_u <- if (is.finite(outcome_sd) && outcome_sd > 0) {
    outcome_sd / unit_range
  } else {
    NA_real_
  }
  phi <- if (is.finite(sd_u) && sd_u > 0) {
    0.25 / (sd_u * sd_u) - 1
  } else {
    NA_real_
  }
  if (!is.finite(phi) || phi < 2) phi <- 10
  if (phi > 1e6) phi <- 1e6
  as.numeric(phi)
}

#' Observed-scale bounds for beta simulation (unit01* transform or sim clamp)
#'
#' @return list(min, max, unit_range) with unit_range = 1 when draws stay in (0, 1)
#' @keywords internal
sim_beta_observed_bounds <- function(state, node_id, sp = NULL) {
  tr <- node_dv_transform(state, node_id)
  b <- node_dv_transform_bounds(state, node_id)
  lo <- suppressWarnings(as.numeric(b$min)[[1]])
  hi <- suppressWarnings(as.numeric(b$max)[[1]])
  if ((!is.finite(lo) || !is.finite(hi) || hi <= lo) && !is.null(sp)) {
    lo <- suppressWarnings(as.numeric(sp$min)[[1]])
    hi <- suppressWarnings(as.numeric(sp$max)[[1]])
  }
  if (tr %in% c("unit01", "unit01_open") &&
        is.finite(lo) && is.finite(hi) && hi > lo) {
    return(list(min = lo, max = hi, unit_range = hi - lo))
  }
  list(min = NA_real_, max = NA_real_, unit_range = 1)
}

#' Map a (0, 1) beta draw onto the DV's observed / storage scale
#' @keywords internal
sim_beta_to_observed <- function(y01, bounds) {
  y01 <- as.numeric(y01)
  lo <- suppressWarnings(as.numeric(bounds$min)[[1]])
  hi <- suppressWarnings(as.numeric(bounds$max)[[1]])
  if (is.finite(lo) && is.finite(hi) && hi > lo) {
    return(lo + y01 * (hi - lo))
  }
  y01
}

#' Draw a beta DV from linear predictor η (logit mean)
#'
#' @return list(y, mu, phi, bounds)
#' @keywords internal
sim_draw_beta_outcome <- function(eta, outcome_sd, bounds) {
  mu <- stats::plogis(as.numeric(eta))
  mu[!is.finite(mu)] <- 0.5
  mu <- pmax(1e-6, pmin(1 - 1e-6, mu))
  phi <- sim_beta_precision(outcome_sd, unit_range = bounds$unit_range %||% 1)
  shape1 <- mu * phi
  shape2 <- (1 - mu) * phi
  # Guard tiny shapes from extreme μ
  shape1 <- pmax(shape1, 1e-6)
  shape2 <- pmax(shape2, 1e-6)
  y01 <- stats::rbeta(length(mu), shape1 = shape1, shape2 = shape2)
  y01 <- pmax(1e-6, pmin(1 - 1e-6, y01))
  list(
    y = sim_beta_to_observed(y01, bounds),
    mu = mu,
    phi = phi,
    bounds = bounds
  )
}

#' Generate observed indicators from simulated latent scores
#'
#' For each measurement edge `latent → indicator`:
#' `y = λ · η + ε`, with `λ` from the edge prior and noise backsolved so the
#' indicator's `sim_outcome_sd` is a target outcome SD (default 1). Several
#' latents loading on the same indicator are summed.
#'
#' @return Named list of columns (same shape as `dat`), with indicator columns
#'   added or replaced.
#' @keywords internal
sim_generate_measurement_indicators <- function(state, dat) {
  state <- ensure_edge_to_port(state)
  state <- ensure_edge_priors(state)
  state <- ensure_node_sim_columns(state)
  meas <- state$edges[state$edges$type == "measurement", , drop = FALSE]
  if (!nrow(meas) || !length(dat)) return(dat)

  n_rows <- length(dat[[1]])
  ind_ids <- unique(as.character(meas$to))
  for (ind_id in ind_ids) {
    if (is.na(ind_id) || !nzchar(ind_id)) next
    if (is_interaction_node(state, ind_id) || is_latent_node(state, ind_id)) next
    hits <- meas[meas$to == ind_id, , drop = FALSE]
    eta_sum <- rep(0, n_rows)
    any_lat <- FALSE
    for (i in seq_len(nrow(hits))) {
      lat_id <- hits$from[[i]]
      if (!is_latent_node(state, lat_id)) next
      lat_nm <- node_sim_column(state, lat_id)
      if (!lat_nm %in% names(dat)) {
        if (exists("smt_debug", mode = "function")) {
          smt_debug(
            "sim measurement skip | missing latent col=", lat_nm,
            " for indicator=", ind_id
          )
        }
        next
      }
      lam <- sim_measurement_loading(state, hits$id[[i]])
      eta_sum <- eta_sum + lam * as.numeric(dat[[lat_nm]])
      any_lat <- TRUE
      if (exists("smt_debug", mode = "function")) {
        smt_debug(
          "sim measurement | ", lat_nm, " -> ", node_sim_column(state, ind_id),
          " lambda=", lam
        )
      }
    }
    if (!any_lat) next
    sp <- node_sim_params(state, ind_id)
    noise <- sim_backsolve_noise_sd(eta_sum, sp$outcome_sd)
    if (isTRUE(noise$overshoot) && exists("smt_debug", mode = "function")) {
      smt_debug(
        "sim measurement outcome SD overshoot | ind=", ind_id,
        " sy=", round(noise$outcome_sd, 4),
        " sd_eta=", round(sqrt(noise$var_eta), 4),
        " sigma_floor=", noise$sigma
      )
    }
    y_draw <- eta_sum + stats::rnorm(n_rows, mean = 0, sd = noise$sigma)
    dat[[node_sim_column(state, ind_id)]] <- sim_clamp_values(
      y_draw, min = sp$min, max = sp$max
    )
  }
  dat
}

#' Simulate a path dataset from priors + node sim knobs
#'
#' Exogenous continuous nodes: Normal(sim_mean, sim_sd), then clamped to
#' optional `sim_min` / `sim_max` when set.
#' Exogenous categorical/binary: probability (`sim_level_props`) or exact
#' (`sim_level_counts`) allocation; `sim_design_mode` `"intra"` factors expand
#' a within-subject Cartesian design (Samples = subjects), `"inter"` factors
#' are assigned once per subject (or once per row when all factors are inter).
#' Structural DVs (topo order): `sim_intercept` + edge prior means × predictors —
#' unstandardized continuous mains (`b` on mean-centered X), treatment-coded
#' factor mains, and interaction products coded like the fit (binary 0/1,
#' continuous centered). Continuous Gaussian DVs then get noise backsolved to
#' hit target outcome SD (`sim_outcome_sd`) and optional `sim_min` / `sim_max`
#' clamps. Binary DVs use a Bernoulli draw on `plogis(η)`. Beta DVs use
#' `Y ~ Beta(μφ, (1−μ)φ)` with `μ = plogis(η)` and φ from outcome SD (at μ = 0.5);
#' with `unit01` / `unit01_open` bounds, draws are stored on the raw scale.
#' Measurement indicators (targets of `measurement` edges) are then drawn as
#' `y = λ · η + ε` from simulated latent scores (`λ` = Expected effect on the
#' measurement link; unset/0 defaults to 1). They are not independent exogs.
#'
#' When any factor is intra, the result includes a `subject` column.
#'
#' @return A data frame (`n` rows, or `n × within-cells` when intra factors exist).
#' @keywords internal
simulate_path_data <- function(state, n = 500L, seed = 1L) {
  n <- as.integer(n)
  if (!is.finite(n) || n < 2L) {
    stop("Simulation needs at least 2 samples.", call. = FALSE)
  }
  seed <- as.integer(seed)
  if (!is.finite(seed)) seed <- 1L
  # -1 (or any negative): draw a fresh seed for this run
  if (seed < 0L) {
    seed <- sample.int(.Machine$integer.max, 1L)
  }

  state <- ensure_edge_to_port(state)
  state <- ensure_node_sim_columns(state)
  state <- ensure_node_factor_coding_columns(state)
  state <- ensure_node_outcome_family_columns(state)
  state <- ensure_node_transform_columns(state)
  state <- ensure_edge_priors(state)

  set.seed(seed)

  exog_ids <- character()
  for (id in state$nodes$id) {
    if (is_interaction_node(state, id)) next
    # Indicators are generated from latents after the structural path
    if (is_measurement_indicator_node(state, id)) next
    if (!node_is_structural_exogenous(state, id)) next
    exog_ids <- c(exog_ids, id)
  }

  cat_ids <- character()
  cont_ids <- character()
  for (id in exog_ids) {
    kind <- node_sim_var_kind(state, id, data = NULL)
    if (kind %in% c("categorical", "binary")) {
      cat_ids <- c(cat_ids, id)
    } else {
      cont_ids <- c(cont_ids, id)
    }
  }
  intra_ids <- cat_ids[
    vapply(cat_ids, function(id) identical(node_sim_design_mode(state, id), "intra"), logical(1))
  ]
  inter_ids <- setdiff(cat_ids, intra_ids)
  has_intra <- length(intra_ids) > 0L

  n_subj <- n
  within <- sim_build_intra_design(state, intra_ids)
  n_within <- if (is.null(within)) 1L else nrow(within)
  if (has_intra && n_within < 1L) {
    stop("Intra design produced no within-subject cells.", call. = FALSE)
  }
  n_rows <- as.integer(n_subj * n_within)

  dat <- list()
  if (has_intra) {
    dat[["subject"]] <- factor(
      rep(sprintf("S%04d", seq_len(n_subj)), each = n_within),
      levels = sprintf("S%04d", seq_len(n_subj))
    )
    within_all <- within[rep(seq_len(n_within), times = n_subj), , drop = FALSE]
    rownames(within_all) <- NULL
    for (nm in names(within_all)) {
      dat[[nm]] <- within_all[[nm]]
    }
  }

  for (id in inter_ids) {
    nm <- node_sim_column(state, id)
    vals_subj <- sim_assign_factor_levels(state, id, n_subj)
    dat[[nm]] <- if (has_intra) {
      factor(rep(as.character(vals_subj), each = n_within), levels = levels(vals_subj))
    } else {
      vals_subj
    }
  }

  for (id in cont_ids) {
    nm <- node_sim_column(state, id)
    vals_subj <- sim_draw_continuous_column(state, id, n_subj)
    dat[[nm]] <- if (has_intra) rep(vals_subj, each = n_within) else vals_subj
  }

  ensure_col <- function(id) {
    if (is_interaction_node(state, id)) return(invisible(NULL))
    nm <- node_sim_column(state, id)
    if (nm %in% names(dat)) return(invisible(NULL))
    # Fallback for mediators referenced before generation — row-wise draw
    dat[[nm]] <<- sim_draw_node_column(state, id, n_rows)
    invisible(NULL)
  }

  dv_order <- structural_dv_topo_order(state)
  struct <- state$edges[
    !state$edges$type %in% c("measurement", "definitional"),
    ,
    drop = FALSE
  ]

  for (dv in dv_order) {
    dv_nm <- node_sim_column(state, dv)
    inc <- struct[struct$to == dv, , drop = FALSE]
    sp_dv <- node_sim_params(state, dv)
    intercept <- sp_dv$intercept
    if (!is.finite(intercept)) intercept <- 0
    eta <- rep(intercept, n_rows)

    if (nrow(inc)) {
      for (i in seq_len(nrow(inc))) {
        eid <- inc$id[[i]]
        from_id <- inc$from[[i]]
        pr <- edge_prior(state, eid)
        beta <- pr$mean
        if (!is.finite(beta)) beta <- 0
        rk <- if ("rel_kind" %in% names(inc)) {
          as.character(inc$rel_kind[[i]] %||% "linear")
        } else {
          "linear"
        }
        if (is.na(rk) || !nzchar(rk)) rk <- "linear"
        deg <- rel_kind_degree(rk)

        if (is_interaction_node(state, from_id)) {
          fac <- interaction_factors(state, from_id)
          if (is.na(fac$a) || is.na(fac$b) || !nzchar(fac$a) || !nzchar(fac$b)) {
            if (exists("smt_debug", mode = "function")) {
              smt_debug("sim skip incomplete ix | edge=", eid, " from=", from_id)
            }
            next
          }
          ensure_col(fac$a)
          ensure_col(fac$b)
          prod <- sim_interaction_predictor(state, dat, from_id)
          if (is.null(prod)) {
            if (exists("smt_debug", mode = "function")) {
              smt_debug("sim skip null ix product | edge=", eid, " from=", from_id)
            }
            next
          }
          eta <- eta + beta * prod
          if (exists("smt_debug", mode = "function")) {
            smt_debug(
              "sim apply ix | edge=", eid, " beta=", beta,
              " mean_prod=", round(mean(prod), 4)
            )
          }
          next
        }

        ensure_col(from_id)
        from_kind <- node_sim_var_kind(state, from_id, data = NULL)
        meta_ord <- node_factor_coding(state, from_id)
        use_poly <- deg >= 2L && (
          identical(from_kind, "continuous") ||
            (identical(from_kind, "categorical") && isTRUE(meta_ord$ordered))
        )
        if (use_poly) {
          from_nm <- node_sim_column(state, from_id)
          x_raw <- dat[[from_nm]]
          if (identical(from_kind, "categorical") && isTRUE(meta_ord$ordered)) {
            x_num <- ordered_level_scores(
              x_raw,
              levels_order = meta_ord$levels,
              base = meta_ord$base
            )
          } else {
            x_num <- as.numeric(x_raw)
          }
          x_num[!is.finite(x_num)] <- NA_real_
          mx <- mean(x_num, na.rm = TRUE)
          if (!is.finite(mx)) mx <- 0
          xc <- x_num - mx
          # Match expand_continuous_predictor: linear on raw x, powers on centered x
          contrib <- beta * x_num
          if (deg >= 2L) {
            b2 <- pr$mean2
            if (!is.finite(b2)) b2 <- 0
            contrib <- contrib + b2 * xc^2
          }
          if (deg >= 3L) {
            b3 <- pr$mean3
            if (!is.finite(b3)) b3 <- 0
            contrib <- contrib + b3 * xc^3
          }
          contrib[!is.finite(contrib)] <- 0
          eta <- eta + contrib
          if (exists("smt_debug", mode = "function")) {
            smt_debug(
              "sim apply poly | edge=", eid, " from=", from_id,
              " deg=", deg, " beta=", beta,
              " mean2=", pr$mean2, " mean3=", pr$mean3,
              " mean_contrib=", round(mean(contrib, na.rm = TRUE), 4)
            )
          }
          next
        }

        lv <- if ("level" %in% names(inc)) inc$level[[i]] else NA_character_
        pred <- sim_edge_predictor(state, dat, from_id, level = lv)
        if (is.list(pred)) {
          # Omnibus: same prior mean on each non-base indicator
          for (ind in pred) {
            eta <- eta + beta * ind
          }
          if (exists("smt_debug", mode = "function")) {
            smt_debug(
              "sim apply omnibus | edge=", eid, " from=", from_id,
              " beta=", beta, " n_ind=", length(pred)
            )
          }
        } else {
          eta <- eta + beta * pred
          if (exists("smt_debug", mode = "function")) {
            smt_debug(
              "sim apply | edge=", eid, " from=", from_id,
              " beta=", beta, " mean_pred=", round(mean(pred), 4)
            )
          }
        }
      }
    }

    y_kind <- node_sim_var_kind(state, dv, data = NULL)
    if (identical(y_kind, "binary")) {
      # Logistic / Bernoulli DV: η is the logit; no extra Gaussian residual
      p <- stats::plogis(eta)
      p[!is.finite(p)] <- 0.5
      p <- pmax(1e-8, pmin(1 - 1e-8, p))
      y01 <- stats::rbinom(n_rows, size = 1L, prob = p)
      levs <- node_sim_factor_levels(state, dv, data = NULL)
      if (length(levs) < 2L) levs <- c("0", "1")
      # Match as_binary01 / treatment coding: first level = 0, second = 1
      dat[[dv_nm]] <- factor(
        ifelse(y01 == 1L, levs[[2]], levs[[1]]),
        levels = levs[seq_len(2L)]
      )
      if (exists("smt_debug", mode = "function")) {
        smt_debug(
          "sim DV binary/logit | dv=", dv_nm,
          " mean_p=", round(mean(p), 4),
          " rate=", round(mean(y01), 4)
        )
      }
    } else if (identical(y_kind, "categorical")) {
      stop(
        "Categorical DVs are not simulated yet. Set the DV simulation type to ",
        "binary (logistic) or continuous, or use Prepare / real data.",
        call. = FALSE
      )
    } else if (identical(resolve_outcome_family(state, NULL, dv), "beta")) {
      # Beta DV: η is logit(μ); draw Y ~ Beta(μφ, (1−μ)φ). No Gaussian residual.
      # When unit01* bounds exist, store on the raw scale so Run's transform
      # recovers (0, 1) the same way as mapped data.
      bounds <- sim_beta_observed_bounds(state, dv, sp = sp_dv)
      draw <- sim_draw_beta_outcome(eta, sp_dv$outcome_sd, bounds)
      dat[[dv_nm]] <- draw$y
      if (exists("smt_debug", mode = "function")) {
        smt_debug(
          "sim DV beta/logit | dv=", dv_nm,
          " mean_mu=", round(mean(draw$mu), 4),
          " phi=", round(draw$phi, 4),
          " mean_y=", round(mean(draw$y), 4),
          " sd_y=", round(stats::sd(draw$y), 4),
          " unit_range=", round(bounds$unit_range, 4)
        )
      }
    } else {
      # sim_outcome_sd = target outcome SD; backsolve residual noise from Var(η)
      noise <- sim_backsolve_noise_sd(eta, sp_dv$outcome_sd)
      if (isTRUE(noise$overshoot) && exists("smt_debug", mode = "function")) {
        smt_debug(
          "sim DV outcome SD overshoot | dv=", dv_nm,
          " sy=", round(noise$outcome_sd, 4),
          " sd_eta=", round(sqrt(noise$var_eta), 4),
          " sigma_floor=", noise$sigma
        )
      }
      y_draw <- eta + stats::rnorm(n_rows, mean = 0, sd = noise$sigma)
      dat[[dv_nm]] <- sim_clamp_values(y_draw, min = sp_dv$min, max = sp_dv$max)
    }
  }

  # Measurement DGP: indicators from latent scores (after structural η exists)
  dat <- sim_generate_measurement_indicators(state, dat)

  if (!length(dat)) {
    stop(
      "Nothing to simulate. Add exogenous continuous nodes and/or structural links.",
      call. = FALSE
    )
  }
  out <- as.data.frame(dat, optional = TRUE, stringsAsFactors = FALSE)
  # Preserve factor columns (as.data.frame may strip with optional=TRUE in some cases)
  for (nm in names(dat)) {
    if (is.factor(dat[[nm]])) out[[nm]] <- dat[[nm]]
  }
  attr(out, "sim_seed") <- as.integer(seed)
  attr(out, "sim_n_subjects") <- as.integer(n_subj)
  attr(out, "sim_has_intra") <- isTRUE(has_intra)
  out
}

#' Temporarily map unmapped observed nodes onto simulated column names for fitting
#'
#' Does not invent mappings for true latents (those still need measurement links).
#' Safe to use only on a copy of state passed into the fit engine — restore
#' original `observed_column` / `node_kind` before writing state back to the UI.
#'
#' @keywords internal
bind_sim_columns_to_state <- function(state, data) {
  if (is.null(data) || !ncol(data)) return(state)
  state <- ensure_node_kind_columns(state)
  for (i in seq_len(nrow(state$nodes))) {
    id <- state$nodes$id[[i]]
    if (is_interaction_node(state, id)) next
    if (is_latent_node(state, id)) next
    col <- state$nodes$observed_column[[i]]
    if (!is.na(col) && nzchar(col) && col %in% names(data)) next
    nm <- node_sim_column(state, id)
    if (!nm %in% names(data)) next
    state$nodes$observed_column[[i]] <- nm
    state$nodes$node_kind[[i]] <- "observed"
  }
  state
}

#' Restore observed mappings after a simulated fit
#' @keywords internal
restore_column_mappings <- function(fitted_state, source_state) {
  if (is.null(fitted_state) || is.null(source_state)) return(fitted_state)
  fitted_state <- ensure_node_kind_columns(fitted_state)
  source_state <- ensure_node_kind_columns(source_state)
  idx <- match(fitted_state$nodes$id, source_state$nodes$id)
  ok <- !is.na(idx)
  if (!any(ok)) return(fitted_state)
  fitted_state$nodes$observed_column[ok] <- source_state$nodes$observed_column[idx[ok]]
  fitted_state$nodes$node_kind[ok] <- source_state$nodes$node_kind[idx[ok]]
  fitted_state
}

#' Indicator column names for latents (measurement links)
#' @keywords internal
latent_indicator_columns <- function(state, latent_ids) {
  state <- ensure_node_kind_columns(state)
  meas <- state$edges[state$edges$type == "measurement", , drop = FALSE]
  if (!nrow(meas)) return(character())
  latent_ids <- unique(as.character(latent_ids))
  latent_ids <- latent_ids[!is.na(latent_ids) & nzchar(latent_ids)]
  if (!length(latent_ids)) return(character())
  hits <- meas[meas$from %in% latent_ids, , drop = FALSE]
  if (!nrow(hits)) return(character())
  unique(vapply(hits$to, function(id) lavaan_var_name(state, id), character(1)))
}

#' TRUE when measurement indicators for latents are present in `dat`
#' @keywords internal
latent_indicators_available <- function(state, dat, latent_ids) {
  if (is.null(dat) || !NROW(dat)) return(FALSE)
  inds <- latent_indicator_columns(state, latent_ids)
  if (!length(inds)) return(FALSE)
  all(vapply(inds, function(col) {
    !is.null(col) && !is.na(col) && nzchar(col) &&
      col %in% names(dat) && sum(!is.na(dat[[col]])) > 0L
  }, logical(1)))
}

#' Prefer analysis data only when nodes are mapped; else simulated data
#'
#' Analysis columns are used only via `observed_column` mappings — never by
#' matching an unmapped node id/label to a dataset column.
#'
#' Latents are not mapped columns: before an analysis they cannot be plotted;
#' after an analysis, factor scores are built from the measurement model on the
#' chosen dataset (see `enrich_data_with_factor_scores`).
#'
#' @param node_ids Character vector of endpoint node ids (and interaction factors).
#' @param has_result TRUE when a fitted result is available (factor scores OK).
#' @param prefer_simulated When TRUE and sim columns exist, use simulated data
#'   even if analysis columns are mapped (so prior overlays match Simulate).
#' @return list(data, simulated) or list(data=NULL, simulated=FALSE, reason=..., title=...)
#' @keywords internal
pick_plot_data_for_nodes <- function(state, analysis, sim, node_ids,
                                     has_result = FALSE,
                                     prefer_simulated = FALSE) {
  node_ids <- unique(as.character(node_ids))
  node_ids <- node_ids[!is.na(node_ids) & nzchar(node_ids)]
  node_ids <- node_ids[
    !vapply(node_ids, function(id) is_interaction_node(state, id), logical(1))
  ]
  col_ok <- function(dat, col) {
    !is.null(col) && !is.na(col) && nzchar(col) &&
      !is.null(dat) && col %in% names(dat) && sum(!is.na(dat[[col]])) > 0L
  }

  is_lat <- vapply(node_ids, function(id) is_latent_node(state, id), logical(1))
  lat_ids <- node_ids[is_lat]
  obs_ids <- node_ids[!is_lat]

  if (length(lat_ids) && !isTRUE(has_result)) {
    labs <- vapply(lat_ids, function(id) node_display_name(state, id), character(1))
    return(list(
      data = NULL,
      simulated = FALSE,
      title = "Run analysis",
      reason = paste0(
        "Latent variable", if (length(lat_ids) > 1L) "s" else "", " (",
        paste(unique(labs), collapse = ", "),
        ") cannot be plotted before an analysis. ",
        "Run the analysis to compute factor scores from the measurement model."
      )
    ))
  }

  obs_analysis_ok <- function() {
    if (!length(obs_ids)) {
      return(!is.null(analysis) && NROW(analysis) > 0L)
    }
    mapped <- vapply(obs_ids, function(id) node_analysis_column(state, id), character(1))
    all(!is.na(mapped) & nzchar(mapped)) &&
      all(vapply(mapped, function(c) col_ok(analysis, c), logical(1)))
  }
  obs_sim_ok <- function() {
    if (!length(obs_ids)) {
      return(!is.null(sim) && NROW(sim) > 0L)
    }
    cols <- vapply(obs_ids, function(id) node_plot_column(state, id), character(1))
    all(vapply(cols, function(c) col_ok(sim, c), logical(1)))
  }

  # Post-analysis: admit analysis/sim even though latents are unmapped, then
  # enrich_data_with_factor_scores attaches CFA regression scores.
  if (length(lat_ids) && isTRUE(has_result)) {
    if (obs_analysis_ok() && latent_indicators_available(state, analysis, lat_ids)) {
      return(list(data = analysis, simulated = FALSE))
    }
    if (obs_sim_ok() && latent_indicators_available(state, sim, lat_ids)) {
      return(list(data = sim, simulated = TRUE))
    }
    labs <- vapply(lat_ids, function(id) node_display_name(state, id), character(1))
    no_meas <- !length(latent_indicator_columns(state, lat_ids))
    return(list(
      data = NULL,
      simulated = FALSE,
      title = if (no_meas) "Measurement needed" else "Missing indicators",
      reason = if (no_meas) {
        paste0(
          "Latent variable", if (length(lat_ids) > 1L) "s" else "", " (",
          paste(unique(labs), collapse = ", "),
          ") need measurement links to observed indicators before scores can be plotted."
        )
      } else {
        paste0(
          "Could not find measurement indicators for ",
          paste(unique(labs), collapse = ", "),
          " in the analysis or simulated data. ",
          "Map indicator nodes to columns (or include them in Simulate)."
        )
      }
    ))
  }

  plot_cols <- vapply(node_ids, function(id) node_plot_column(state, id), character(1))
  sim_ok <- length(plot_cols) > 0L &&
    all(vapply(plot_cols, function(c) col_ok(sim, c), logical(1)))
  if (isTRUE(prefer_simulated) && isTRUE(sim_ok)) {
    if (exists("smt_debug", mode = "function")) {
      smt_debug("pick_plot_data prefer sim | n=", NROW(sim))
    }
    return(list(data = sim, simulated = TRUE))
  }

  mapped <- vapply(node_ids, function(id) node_analysis_column(state, id), character(1))
  all_mapped <- length(mapped) > 0L && all(!is.na(mapped) & nzchar(mapped))
  if (all_mapped && all(vapply(mapped, function(c) col_ok(analysis, c), logical(1)))) {
    return(list(data = analysis, simulated = FALSE))
  }

  if (isTRUE(sim_ok)) {
    return(list(data = sim, simulated = TRUE))
  }

  missing_sim <- plot_cols[!vapply(plot_cols, function(c) col_ok(sim, c), logical(1))]
  list(
    data = NULL,
    simulated = FALSE,
    title = "No data",
    reason = paste0(
      "No plottable data. ",
      if (length(missing_sim)) {
        paste0(
          "Run Simulate (missing sim columns: ",
          paste(unique(missing_sim), collapse = ", "),
          "). "
        )
      } else {
        ""
      },
      "Map nodes to columns to use the analysis dataset."
    )
  )
}

