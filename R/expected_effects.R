#' Predictor / outcome SDs for expected-effect standardization
#'
#' Prefers mapped data columns; falls back to node simulation knobs.
#' Categorical predictors use a 0/1 contrast SD of 0.5 (balanced Bernoulli).
#'
#' @return list(sx, sy, x_kind, y_family, x_lab, y_lab)
#' @keywords internal
expected_effect_scales <- function(state, data, edge_id) {
  idx <- match(edge_id, state$edges$id)
  if (is.na(idx)) {
    return(list(
      sx = 1, sy = 1, x_kind = "continuous", y_family = "gaussian",
      x_lab = "X", y_lab = "Y"
    ))
  }
  from_id <- state$edges$from[[idx]]
  to_id <- state$edges$to[[idx]]
  x_lab <- tryCatch(node_plot_label(state, from_id), error = function(e) from_id)
  y_lab <- tryCatch(node_plot_label(state, to_id), error = function(e) to_id)

  x_col <- tryCatch(node_plot_column(state, from_id), error = function(e) NA_character_)
  y_col <- tryCatch(node_plot_column(state, to_id), error = function(e) NA_character_)
  x_kind <- tryCatch(
    node_sim_var_kind(state, from_id, data = data),
    error = function(e) "continuous"
  )
  if (!is.null(data) && is.data.frame(data) && !is.na(x_col) && x_col %in% names(data)) {
    x_kind <- classify_variable(data[[x_col]])
  }

  y_family <- tryCatch(
    resolve_outcome_family(state, data, to_id),
    error = function(e) "gaussian"
  )

  sx <- NA_real_
  if (identical(x_kind, "categorical") || identical(x_kind, "binary")) {
    sx <- 0.5
    if (!is.null(data) && is.data.frame(data) && !is.na(x_col) && x_col %in% names(data)) {
      xr <- data[[x_col]]
      if (identical(x_kind, "binary")) {
        x01 <- as_binary01(xr)
        sx <- stats::sd(x01, na.rm = TRUE)
      } else {
        # Omnibus / split: SD of a typical 0/1 dummy ≈ sqrt(p(1-p))
        tab <- table(as.character(xr))
        if (length(tab) >= 2L) {
          p <- min(as.numeric(tab)) / sum(as.numeric(tab))
          sx <- sqrt(max(p * (1 - p), 1e-6))
        }
      }
    }
  } else if (!is.null(data) && is.data.frame(data) && !is.na(x_col) &&
               x_col %in% names(data)) {
    sx <- stats::sd(as.numeric(data[[x_col]]), na.rm = TRUE)
  }
  if (!is.finite(sx) || sx <= 0) {
    spx <- node_sim_params(state, from_id)
    sx <- if (is.finite(spx$sd) && spx$sd > 0) spx$sd else 1
  }

  sy <- NA_real_
  if (identical(y_family, "binomial") || identical(y_family, "beta") ||
        identical(y_family, "ordinal")) {
    # Standardized β on latent / probability scale uses unit outcome SD by default
    sy <- 1
  } else if (!is.null(data) && is.data.frame(data) && !is.na(y_col) &&
               y_col %in% names(data)) {
    sy <- stats::sd(as.numeric(data[[y_col]]), na.rm = TRUE)
  }
  if (!is.finite(sy) || sy <= 0) {
    # Fallback: DV sim knob is target outcome SD (not residual noise)
    spy <- node_sim_params(state, to_id)
    sy <- if (is.finite(spy$outcome_sd) && spy$outcome_sd > 0) spy$outcome_sd else 1
  }

  list(
    sx = as.numeric(sx),
    sy = as.numeric(sy),
    x_kind = x_kind,
    y_family = y_family,
    x_lab = x_lab,
    y_lab = y_lab
  )
}

#' Convert standardized β to raw b (and back)
#' @keywords internal
std_beta_to_raw_b <- function(beta, sx, sy) {
  beta <- as.numeric(beta)
  sx <- as.numeric(sx)[[1]]
  sy <- as.numeric(sy)[[1]]
  if (!is.finite(sx) || sx <= 0) sx <- 1
  if (!is.finite(sy) || sy <= 0) sy <- 1
  beta * sy / sx
}

#' @keywords internal
raw_b_to_std_beta <- function(b, sx, sy) {
  b <- as.numeric(b)
  sx <- as.numeric(sx)[[1]]
  sy <- as.numeric(sy)[[1]]
  if (!is.finite(sx) || sx <= 0) sx <- 1
  if (!is.finite(sy) || sy <= 0) sy <- 1
  b * sx / sy
}

#' Structural prior edges for the expected-effects editor
#'
#' Confirmatory first when `prefer_confirmatory` is TRUE (power entry).
#' @keywords internal
expected_effects_edge_ids <- function(state, prefer_confirmatory = FALSE,
                                      focus_id = NULL) {
  pe <- structural_prior_edges(state)
  if (!nrow(pe)) return(character())
  ids <- as.character(pe$id)
  if (isTRUE(prefer_confirmatory)) {
    conf <- ids[pe$type == "confirmatory"]
    other <- setdiff(ids, conf)
    ids <- c(conf, other)
  }
  if (!is.null(focus_id) && nzchar(as.character(focus_id)) &&
        as.character(focus_id) %in% ids) {
    fid <- as.character(focus_id)[[1]]
    ids <- c(fid, setdiff(ids, fid))
  }
  ids
}

#' Labels for expected-effects edge selectInput
#' @keywords internal
expected_effects_edge_choices <- function(state, edge_ids) {
  if (!length(edge_ids)) return(character())
  labs <- vapply(edge_ids, function(eid) {
    idx <- match(eid, state$edges$id)
    if (is.na(idx)) return(eid)
    from <- state$edges$from[[idx]]
    to <- state$edges$to[[idx]]
    fl <- tryCatch(node_plot_label(state, from), error = function(e) from)
    tl <- tryCatch(node_plot_label(state, to), error = function(e) to)
    typ <- type_short_label(state$edges$type[[idx]])
    lv <- if ("level" %in% names(state$edges)) state$edges$level[[idx]] else NA_character_
    bit <- sprintf("%s: %s \u2192 %s", typ, fl, tl)
    if (!is.na(lv) && nzchar(as.character(lv))) {
      bit <- paste0(bit, " [", lv, "]")
    }
    bit
  }, character(1))
  stats::setNames(edge_ids, labs)
}

#' Theoretical expected-effect preview (no sampling)
#'
#' @param prior list with mean, sd, mean2, mean3 (raw b scale)
#' @return ggplot, or a message ggplot when the edge cannot be previewed
#' @keywords internal
expected_effect_preview_plot <- function(state, data, edge_id, prior = NULL) {
  idx <- match(edge_id, state$edges$id)
  if (is.na(idx)) {
    return(expected_effect_preview_message("Select a link to preview."))
  }
  from_id <- state$edges$from[[idx]]
  to_id <- state$edges$to[[idx]]
  if (is.null(prior)) prior <- edge_prior(state, edge_id)
  sc <- expected_effect_scales(state, data, edge_id)
  rk <- if ("rel_kind" %in% names(state$edges)) {
    as.character(state$edges$rel_kind[[idx]] %||% "linear")
  } else {
    "linear"
  }
  deg <- rel_kind_degree(rk)
  b <- as.numeric(prior$mean %||% 0)
  b2 <- as.numeric(prior$mean2 %||% 0)
  b3 <- as.numeric(prior$mean3 %||% 0)
  if (!is.finite(b)) b <- 0
  if (!is.finite(b2)) b2 <- 0
  if (!is.finite(b3)) b3 <- 0

  spy <- node_sim_params(state, to_id)
  a <- spy$intercept
  if (!is.finite(a)) {
    a <- if (sc$y_family %in% c("binomial", "beta")) 0 else 0
  }
  # Knob is target outcome SD; ribbon uses implied residual σ
  sy_target <- spy$outcome_sd
  if (!is.finite(sy_target) || sy_target <= 0) sy_target <- sc$sy
  if (!is.finite(sy_target) || sy_target <= 0) sy_target <- 1

  x_kind <- sc$x_kind
  y_fam <- sc$y_family
  title <- sprintf("Expected: %s \u2192 %s", sc$x_lab, sc$y_lab)

  if (identical(x_kind, "categorical") || identical(x_kind, "binary")) {
    # Explained ≈ b² · sx² for a 0/1 contrast SD
    explained <- (b * sc$sx)^2
    resid <- sqrt(max(sy_target^2 - explained, 0.01^2))
    return(expected_effect_preview_categorical(
      sc = sc, a = a, b = b, y_fam = y_fam, title = title, resid = resid
    ))
  }

  # Continuous predictor grid (theoretical, not sampled)
  spx <- node_sim_params(state, from_id)
  mx <- if (is.finite(spx$mean)) spx$mean else 0
  sx <- sc$sx
  xg <- seq(mx - 2.5 * sx, mx + 2.5 * sx, length.out = 81L)
  xc <- xg - mx
  # Linear: centered X (same as sim_edge_predictor). Poly: linear on raw x,
  # powers on centered x (same as expand_continuous_predictor / poly sim).
  if (deg < 2L) {
    eta <- a + b * xc
  } else {
    eta <- a + b * xg
    if (deg >= 2L) eta <- eta + b2 * xc^2
    if (deg >= 3L) eta <- eta + b3 * xc^3
  }
  noise <- sim_backsolve_noise_sd(eta, sy_target)
  resid <- noise$sigma

  if (identical(y_fam, "binomial")) {
    y <- stats::plogis(eta)
    df <- data.frame(x = xg, y = y)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_line(color = "#5B2C8B", linewidth = 1.1) +
      ggplot2::coord_cartesian(ylim = c(0, 1)) +
      ggplot2::labs(
        title = title,
        subtitle = "Logistic mean (no sampling)",
        x = sc$x_lab,
        y = sprintf("P(%s = 1)", sc$y_lab)
      )
  } else if (identical(y_fam, "beta")) {
    y <- stats::plogis(eta)
    df <- data.frame(x = xg, y = y)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_line(color = "#5B2C8B", linewidth = 1.1) +
      ggplot2::coord_cartesian(ylim = c(0, 1)) +
      ggplot2::labs(
        title = title,
        subtitle = "Beta mean on logit link (no sampling)",
        x = sc$x_lab,
        y = sc$y_lab
      )
  } else if (identical(y_fam, "ordinal")) {
    # Illustrative K=5 cumulative logit with equal thresholds around 0
    cuts <- c(-1.5, -0.5, 0.5, 1.5)
    K <- length(cuts) + 1L
    # P(Y <= k) = plogis(cut_k - eta); expected score 1..K
    cdf <- sapply(cuts, function(c0) stats::plogis(c0 - eta))
    if (is.null(dim(cdf))) cdf <- matrix(cdf, ncol = 1L)
    # probs
    pmat <- matrix(NA_real_, nrow = length(eta), ncol = K)
    pmat[, 1] <- cdf[, 1]
    if (K > 2L) {
      for (k in 2:(K - 1L)) pmat[, k] <- cdf[, k] - cdf[, k - 1L]
    }
    pmat[, K] <- 1 - cdf[, K - 1L]
    y <- as.numeric(pmat %*% seq_len(K))
    df <- data.frame(x = xg, y = y)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_line(color = "#5B2C8B", linewidth = 1.1) +
      ggplot2::coord_cartesian(ylim = c(1, K)) +
      ggplot2::labs(
        title = title,
        subtitle = "Expected category (illustrative thresholds; no sampling)",
        x = sc$x_lab,
        y = sprintf("E[%s]", sc$y_lab)
      )
  } else {
    # Gaussian continuous
    df <- data.frame(
      x = xg, y = eta,
      ymin = eta - resid, ymax = eta + resid
    )
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = .data$ymin, ymax = .data$ymax),
        fill = "#5B2C8B", alpha = 0.15
      ) +
      ggplot2::geom_line(color = "#5B2C8B", linewidth = 1.1) +
      ggplot2::labs(
        title = title,
        subtitle = sprintf(
          "Mean \u00b1 implied residual SD (%.2f); outcome SD = %.2f; no sampling",
          resid, sy_target
        ),
        x = sc$x_lab,
        y = sc$y_lab
      )
  }
  p + expected_effect_preview_theme()
}

#' @keywords internal
expected_effect_preview_categorical <- function(sc, a, b, y_fam, title, resid) {
  # Base vs one contrast at b (treatment coding sketch)
  levs <- c("base", "contrast")
  eta <- c(a, a + b)
  if (identical(y_fam, "binomial") || identical(y_fam, "beta")) {
    y <- stats::plogis(eta)
    ylab <- if (identical(y_fam, "binomial")) {
      sprintf("P(%s = 1)", sc$y_lab)
    } else {
      sc$y_lab
    }
    df <- data.frame(x = factor(levs, levels = levs), y = y)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_col(fill = "#5B2C8B", width = 0.55, alpha = 0.85) +
      ggplot2::coord_cartesian(ylim = c(0, 1)) +
      ggplot2::labs(
        title = title,
        subtitle = "Group means from Expected b (no sampling)",
        x = sc$x_lab,
        y = ylab
      )
  } else if (identical(y_fam, "ordinal")) {
    y <- c(3 + a * 0, 3 + b) # rough score shift sketch
    y <- pmin(pmax(y, 1), 5)
    df <- data.frame(x = factor(levs, levels = levs), y = y)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_col(fill = "#5B2C8B", width = 0.55, alpha = 0.85) +
      ggplot2::coord_cartesian(ylim = c(1, 5)) +
      ggplot2::labs(
        title = title,
        subtitle = "Illustrative expected category shift (no sampling)",
        x = sc$x_lab,
        y = sprintf("E[%s]", sc$y_lab)
      )
  } else {
    y <- eta
    df <- data.frame(
      x = factor(levs, levels = levs), y = y,
      ymin = y - resid, ymax = y + resid
    )
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_col(fill = "#5B2C8B", width = 0.55, alpha = 0.75) +
      ggplot2::geom_errorbar(
        ggplot2::aes(ymin = .data$ymin, ymax = .data$ymax),
        width = 0.12, color = "#3D3D3D"
      ) +
      ggplot2::labs(
        title = title,
        subtitle = sprintf(
          "Group means \u00b1 implied residual SD (%.2f); no sampling",
          resid
        ),
        x = sc$x_lab,
        y = sc$y_lab
      )
  }
  p + expected_effect_preview_theme()
}

#' @keywords internal
expected_effect_preview_message <- function(msg) {
  ggplot2::ggplot() +
    ggplot2::annotate(
      "text", x = 0.5, y = 0.5, label = msg,
      size = 4, color = "#6B6B73"
    ) +
    ggplot2::xlim(0, 1) +
    ggplot2::ylim(0, 1) +
    ggplot2::theme_void()
}

#' @keywords internal
expected_effect_preview_theme <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", color = "#2C2C34"),
      plot.subtitle = ggplot2::element_text(color = "#6B6B73", size = 10),
      panel.grid.minor = ggplot2::element_blank()
    )
}

#' Expected-effects editor modal
#'
#' @param edge_choices named character vector (labels → ids)
#' @param selected_id initially selected edge id
#' @param scale `"raw"` or `"std"`
#' @param return_to_power if TRUE, Close/Apply should restore the power modal
#' @keywords internal
smt_expected_effects_modal <- function(edge_choices,
                                       selected_id = NULL,
                                       scale = c("raw", "std"),
                                       return_to_power = FALSE) {
  scale <- match.arg(scale)
  if (!length(edge_choices)) {
    return(shiny::modalDialog(
      title = NULL,
      easyClose = TRUE,
      size = "l",
      footer = shiny::modalButton("Close"),
      shiny::div(
        class = "smt-effects-modal",
        shiny::h3("Expected effects"),
        shiny::p("No structural links carry Expected coefficients.")
      )
    ))
  }
  if (is.null(selected_id) || !selected_id %in% unname(edge_choices)) {
    selected_id <- unname(edge_choices)[[1]]
  }
  shiny::modalDialog(
    title = NULL,
    easyClose = TRUE,
    fade = TRUE,
    size = "l",
    footer = shiny::tagList(
      if (isTRUE(return_to_power)) {
        shiny::actionButton(
          "eff_back_to_power",
          "Back to power",
          class = "smt-btn"
        )
      } else {
        shiny::modalButton("Close")
      },
      shiny::actionButton(
        "eff_apply",
        "Apply",
        class = "smt-btn smt-btn-primary"
      )
    ),
    shiny::div(
      class = "smt-effects-modal",
      shiny::div(
        class = "smt-effects-modal-hero",
        shiny::div(class = "smt-welcome-kicker", "Priors / simulation"),
        shiny::h3("Expected effects"),
        shiny::p(
          class = "smt-effects-modal-lead",
          "Enter slopes as raw b or standardized \u03B2 — Apply stores whichever scale ",
          "you are editing; the other is inferred from data/sim SDs (sx, sy). ",
          "Simulate, power, and Bayesian priors always use raw b."
        )
      ),
      shiny::div(
        class = "smt-effects-modal-grid",
        shiny::div(
          class = "smt-effects-modal-controls",
          shiny::selectInput(
            "eff_edge_id",
            "Link",
            choices = edge_choices,
            selected = selected_id,
            width = "100%"
          ),
          shiny::radioButtons(
            "eff_scale",
            "Scale",
            choiceNames = list("Raw b", "Standardized \u03B2"),
            choiceValues = list("raw", "std"),
            selected = scale,
            inline = TRUE
          ),
          shiny::uiOutput("eff_scale_note"),
          shiny::div(
            class = "smt-effects-fields",
            shiny::numericInput(
              "eff_mean", "Mean (linear)",
              value = 0, step = 0.1, width = "100%"
            ),
            shiny::numericInput(
              "eff_sd", "Uncertainty SD",
              value = 1, min = 0.01, step = 0.1, width = "100%"
            ),
            shiny::conditionalPanel(
              condition = "output.eff_show_poly2 === true",
              shiny::numericInput(
                "eff_mean2", "Mean (quadratic b\u00B2)",
                value = 0, step = 0.1, width = "100%"
              ),
              shiny::numericInput(
                "eff_sd2", "SD (quadratic)",
                value = 1, min = 0.01, step = 0.1, width = "100%"
              )
            ),
            shiny::conditionalPanel(
              condition = "output.eff_show_poly3 === true",
              shiny::numericInput(
                "eff_mean3", "Mean (cubic b\u00B3)",
                value = 0, step = 0.1, width = "100%"
              ),
              shiny::numericInput(
                "eff_sd3", "SD (cubic)",
                value = 1, min = 0.01, step = 0.1, width = "100%"
              )
            )
          ),
          shiny::helpText(
            "Power and Simulate use the mean(s). Uncertainty SD is the Bayesian prior width."
          )
        ),
        shiny::div(
          class = "smt-effects-modal-plot",
          shiny::plotOutput("eff_preview_plot", height = "280px")
        )
      ),
      # Hidden flag for return-to-power
      shiny::tags$input(
        id = "eff_return_to_power",
        type = "hidden",
        value = if (isTRUE(return_to_power)) "1" else "0"
      )
    )
  )
}
