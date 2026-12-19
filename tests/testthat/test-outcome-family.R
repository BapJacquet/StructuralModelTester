test_that("unit01 and unit01_open transforms use min/max", {
  x <- c(10, 20, 30, 40)
  u <- StructuralModelTester:::apply_dv_transform(
    x, "unit01", yname = "y", min = 10, max = 40
  )
  expect_equal(u, c(0, 1 / 3, 2 / 3, 1), tolerance = 1e-10)

  o <- StructuralModelTester:::apply_dv_transform(
    x, "unit01_open", yname = "y", min = 10, max = 40
  )
  n <- 4
  expect_equal(o, (u * (n - 1) + 0.5) / n, tolerance = 1e-10)
  expect_true(all(o > 0 & o < 1))

  expect_error(
    StructuralModelTester:::apply_dv_transform(x, "unit01", min = 0, max = 30),
    "outside"
  )
})

test_that("resolve_outcome_family defaults ordered / omnibus multi-level to ordinal", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "Y", observed_column = "Y")
  st <- StructuralModelTester:::add_node(st, "X", observed_column = "X")
  st <- StructuralModelTester:::add_edge(
    st, st$nodes$id[[2]], st$nodes$id[[1]], type = "confirmatory"
  )
  dat <- data.frame(
    Y = factor(c("lo", "mid", "hi", "mid", "hi", "lo"),
               levels = c("lo", "mid", "hi")),
    X = rnorm(6)
  )
  # Default cat_mode is split → one-vs-rest binomial
  expect_equal(
    StructuralModelTester:::resolve_outcome_family(st, dat, st$nodes$id[[1]]),
    "binomial"
  )
  st <- StructuralModelTester:::set_node_cat_mode(st, st$nodes$id[[1]], "omnibus")
  expect_equal(
    StructuralModelTester:::resolve_outcome_family(st, dat, st$nodes$id[[1]]),
    "ordinal"
  )
  expect_equal(
    StructuralModelTester:::dv_model_engine(st, dat, st$nodes$id[[1]]),
    "clm"
  )
  st <- StructuralModelTester:::set_node_cat_mode(st, st$nodes$id[[1]], "split")
  st <- StructuralModelTester:::set_node_factor_coding(
    st, st$nodes$id[[1]], ordered = TRUE, levels = c("lo", "mid", "hi")
  )
  expect_equal(
    StructuralModelTester:::resolve_outcome_family(st, dat, st$nodes$id[[1]]),
    "ordinal"
  )
  st <- StructuralModelTester:::set_node_outcome_family(st, st$nodes$id[[1]], "beta")
  expect_equal(
    StructuralModelTester:::resolve_outcome_family(st, dat, st$nodes$id[[1]]),
    "beta"
  )
})

test_that("omnibus factor into beta + ordinal does not hit index errors", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("ordinal")
  set.seed(4)
  n <- 90L
  induction <- factor(rep(c("negative", "neutre", "positive"), length.out = n))
  x <- as.numeric(induction == "positive") - as.numeric(induction == "negative")
  score <- pmin(pmax(rbeta(n, 8 + x, 3), 1e-3), 1 - 1e-3)
  confiance <- as.integer(cut(0.6 * x + rnorm(n), breaks = 5))
  dat <- data.frame(induction = induction, score = score, confiance = confiance)
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "induction", observed_column = "induction")
  st <- StructuralModelTester:::add_node(st, "score", observed_column = "score")
  st <- StructuralModelTester:::add_node(st, "confiance_ordinal", observed_column = "confiance")
  st <- StructuralModelTester:::set_node_cat_mode(st, "induction", "omnibus")
  st <- StructuralModelTester:::set_node_outcome_family(st, "score", "beta")
  st <- StructuralModelTester:::set_node_outcome_family(st, "confiance_ordinal", "ordinal")
  st <- StructuralModelTester:::add_edge(st, "induction", "score", type = "confirmatory")
  st <- StructuralModelTester:::add_edge(
    st, "induction", "confiance_ordinal", type = "confirmatory"
  )
  res <- StructuralModelTester:::fit_pvalue_model(st, dat, mark_nonsig = FALSE)
  expect_true(inherits(res$fit$score, "glmmTMB"))
  expect_true(inherits(res$fit$confiance_ordinal, "clm"))
  omni <- res$estimates[res$estimates$kind == "omnibus", , drop = FALSE]
  expect_gte(nrow(omni), 1L)
  expect_true(any(is.finite(omni$pvalue)))
})

test_that("numeric Likert with Outcome model = Ordinal fits clm", {
  skip_if_not_installed("ordinal")
  set.seed(3)
  n <- 60L
  x <- rnorm(n)
  y <- as.integer(cut(0.9 * x + rnorm(n), breaks = 5))
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "X", observed_column = "X")
  st <- StructuralModelTester:::add_node(st, "confiance_ordinal", observed_column = "confiance_ordinal")
  st <- StructuralModelTester:::add_edge(
    st, st$nodes$id[[1]], st$nodes$id[[2]], type = "confirmatory"
  )
  st <- StructuralModelTester:::set_node_outcome_family(st, st$nodes$id[[2]], "ordinal")
  dat <- data.frame(X = x, confiance_ordinal = y)
  expect_equal(
    StructuralModelTester:::dv_model_engine(st, dat, st$nodes$id[[2]]),
    "clm"
  )
  res <- StructuralModelTester:::fit_pvalue_model(st, dat, mark_nonsig = FALSE)
  expect_true(inherits(res$fit[[st$nodes$id[[2]]]], "clm"))
  expect_match(res$syntax, "clm:")
})

test_that("beta family selects glmmTMB and fits on (0,1) data", {
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  n <- 60L
  x <- rnorm(n)
  eta <- 0.3 * x
  mu <- 1 / (1 + exp(-eta))
  y <- pmin(pmax(rbeta(n, mu * 20, (1 - mu) * 20), 1e-4), 1 - 1e-4)
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "X", observed_column = "X")
  st <- StructuralModelTester:::add_node(st, "Y", observed_column = "Y")
  st <- StructuralModelTester:::add_edge(
    st, st$nodes$id[[1]], st$nodes$id[[2]], type = "confirmatory"
  )
  st <- StructuralModelTester:::set_node_outcome_family(st, st$nodes$id[[2]], "beta")
  expect_equal(
    StructuralModelTester:::dv_model_engine(
      st, data.frame(X = x, Y = y), st$nodes$id[[2]]
    ),
    "glmmTMB"
  )
  res <- StructuralModelTester:::fit_pvalue_model(
    st, data.frame(X = x, Y = y), mark_nonsig = FALSE
  )
  expect_true(inherits(res$fit[[st$nodes$id[[2]]]], "glmmTMB"))
  expect_match(res$syntax, "glmmTMB\\(beta\\)")
  row <- res$estimates[res$estimates$rhs == "X" & res$estimates$kind == "effect", ]
  expect_equal(nrow(row), 1L)
  expect_true(is.finite(row$est[[1]]))
})

test_that("ordinal DV fits with clm", {
  skip_if_not_installed("ordinal")
  set.seed(2)
  n <- 80L
  x <- rnorm(n)
  # latent cutpoints → ordered response
  z <- 0.8 * x + rnorm(n)
  y <- cut(z, breaks = c(-Inf, -0.5, 0.5, Inf), labels = c("lo", "mid", "hi"),
           ordered_result = TRUE)
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "X", observed_column = "X")
  st <- StructuralModelTester:::add_node(st, "Y", observed_column = "Y")
  st <- StructuralModelTester:::add_edge(
    st, st$nodes$id[[1]], st$nodes$id[[2]], type = "confirmatory"
  )
  st <- StructuralModelTester:::set_node_factor_coding(
    st, st$nodes$id[[2]], ordered = TRUE, levels = c("lo", "mid", "hi")
  )
  dat <- data.frame(X = x, Y = y)
  expect_equal(
    StructuralModelTester:::dv_model_engine(st, dat, st$nodes$id[[2]]),
    "clm"
  )
  res <- StructuralModelTester:::fit_pvalue_model(st, dat, mark_nonsig = FALSE)
  expect_true(inherits(res$fit[[st$nodes$id[[2]]]], "clm"))
  expect_match(res$syntax, "clm:")
  row <- res$estimates[res$estimates$rhs == "X" & res$estimates$kind == "effect", ]
  expect_equal(nrow(row), 1L)
  expect_true(is.finite(row$est[[1]]))
})

test_that("beta and clm link plots use response / category scale", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("ordinal")
  set.seed(11)
  n <- 80L
  x <- rnorm(n)
  mu <- 1 / (1 + exp(-(0.4 * x)))
  y_beta <- pmin(pmax(rbeta(n, mu * 25, (1 - mu) * 25), 1e-4), 1 - 1e-4)
  z <- 0.7 * x + rnorm(n)
  y_ord <- cut(
    z, breaks = c(-Inf, -0.4, 0.4, Inf),
    labels = c("lo", "mid", "hi"), ordered_result = TRUE
  )

  # Beta (glmmTMB): emmeans curve on (0,1), not logit
  st_b <- StructuralModelTester:::empty_model_state()
  st_b <- StructuralModelTester:::add_node(st_b, "X", observed_column = "X")
  st_b <- StructuralModelTester:::add_node(st_b, "Y", observed_column = "Y")
  st_b <- StructuralModelTester:::add_edge(
    st_b, st_b$nodes$id[[1]], st_b$nodes$id[[2]], type = "confirmatory"
  )
  st_b <- StructuralModelTester:::set_node_outcome_family(
    st_b, st_b$nodes$id[[2]], "beta"
  )
  dat_b <- data.frame(X = x, Y = y_beta)
  res_b <- StructuralModelTester:::fit_pvalue_model(st_b, dat_b, mark_nonsig = FALSE)
  fit_b <- StructuralModelTester:::edge_fit_for_plot(res_b, st_b$nodes$id[[2]])
  curve_b <- StructuralModelTester:::emmeans_edge_curve(
    fit_b, "X", x_grid = seq(-1, 1, length.out = 9)
  )
  expect_false(is.null(curve_b))
  expect_true(all(curve_b$y > 0 & curve_b$y < 1))
  p_b <- StructuralModelTester:::edge_relationship_plot(
    st_b, dat_b, st_b$edges$id[[1]], show_fit = TRUE, fit = fit_b
  )
  expect_s3_class(p_b, "ggplot")
  expect_match(p_b$labels$title %||% "", "Marginal effect")

  # Ordinal (clm): model.matrix names resolve; expected category on 1…K
  st_o <- StructuralModelTester:::empty_model_state()
  st_o <- StructuralModelTester:::add_node(st_o, "X", observed_column = "X")
  st_o <- StructuralModelTester:::add_node(st_o, "Y", observed_column = "Y")
  st_o <- StructuralModelTester:::add_edge(
    st_o, st_o$nodes$id[[1]], st_o$nodes$id[[2]], type = "confirmatory"
  )
  st_o <- StructuralModelTester:::set_node_outcome_family(
    st_o, st_o$nodes$id[[2]], "ordinal"
  )
  dat_o <- data.frame(X = x, Y = y_ord)
  res_o <- StructuralModelTester:::fit_pvalue_model(st_o, dat_o, mark_nonsig = FALSE)
  fit_o <- StructuralModelTester:::edge_fit_for_plot(res_o, st_o$nodes$id[[2]])
  expect_true("X" %in% StructuralModelTester:::path_model_matrix_names(fit_o))
  expect_true(length(
    StructuralModelTester:::predictor_fit_columns(st_o, fit_o, st_o$nodes$id[[1]])
  ) >= 1L)
  curve_o <- StructuralModelTester:::emmeans_edge_curve(
    fit_o, "X", x_grid = seq(-1, 1, length.out = 9)
  )
  expect_false(is.null(curve_o))
  expect_true(all(curve_o$y >= 1 & curve_o$y <= 3))
  # mean.class intervals should have positive width
  expect_true(all(curve_o$ymax > curve_o$ymin))
  p_o <- StructuralModelTester:::edge_relationship_plot(
    st_o, dat_o, st_o$edges$id[[1]], show_fit = TRUE, fit = fit_o
  )
  expect_s3_class(p_o, "ggplot")
  expect_match(p_o$labels$title %||% "", "Marginal effect")
  # Prior ±1 band must not expand the axis off the 1…K / (0,1) scale
  gb <- ggplot2::ggplot_build(p_o)
  yr <- gb$layout$panel_params[[1]]$y.range
  expect_true(yr[[1]] > 0 && yr[[2]] < 5)
})

test_that("simulate_path_data draws beta DVs on (0,1), not Gaussian", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "X", kind = "observed")
  st <- StructuralModelTester:::add_node(st, "Y", kind = "observed")
  xid <- st$nodes$id[[1]]
  yid <- st$nodes$id[[2]]
  st <- StructuralModelTester:::set_node_sim_var_kind(st, xid, "continuous")
  st <- StructuralModelTester:::set_node_sim_exogenous(st, xid, mean = 0, sd = 1)
  st <- StructuralModelTester:::set_node_sim_var_kind(st, yid, "continuous")
  st <- StructuralModelTester:::set_node_outcome_family(st, yid, "beta")
  st <- StructuralModelTester:::set_node_sim_intercept(st, yid, intercept = 0)
  st <- StructuralModelTester:::set_node_sim_outcome_sd(st, yid, outcome_sd = 0.15)
  st <- StructuralModelTester:::add_edge(st, xid, yid, type = "confirmatory")
  st <- StructuralModelTester:::set_edge_prior(
    st, st$edges$id[[1]], mean = 0.8, sd = 0.5, scale = "raw"
  )

  dat <- StructuralModelTester:::simulate_path_data(st, n = 400L, seed = 11L)
  y <- dat[[StructuralModelTester:::node_sim_column(st, yid)]]
  expect_true(all(is.finite(y)))
  expect_true(all(y > 0 & y < 1))
  # Gaussian DGP with intercept 0 would center near 0 and often go negative
  expect_gt(mean(y), 0.2)
  expect_lt(mean(y), 0.8)
  expect_lt(sd(y), 0.35)
})

test_that("beta sim with unit01_open stores on raw scale and fits", {
  skip_if_not_installed("glmmTMB")
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "X", kind = "observed")
  st <- StructuralModelTester:::add_node(st, "Y", kind = "observed")
  xid <- st$nodes$id[[1]]
  yid <- st$nodes$id[[2]]
  st <- StructuralModelTester:::set_node_sim_var_kind(st, xid, "continuous")
  st <- StructuralModelTester:::set_node_sim_exogenous(st, xid, mean = 0, sd = 1)
  st <- StructuralModelTester:::set_node_sim_var_kind(st, yid, "continuous")
  st <- StructuralModelTester:::set_node_outcome_family(st, yid, "beta")
  st <- StructuralModelTester:::set_node_dv_transform(
    st, yid, "unit01_open", min = 0, max = 100
  )
  st <- StructuralModelTester:::set_node_sim_intercept(st, yid, intercept = 0)
  st <- StructuralModelTester:::set_node_sim_outcome_sd(st, yid, outcome_sd = 10)
  st <- StructuralModelTester:::add_edge(st, xid, yid, type = "confirmatory")
  st <- StructuralModelTester:::set_edge_prior(
    st, st$edges$id[[1]], mean = 0.6, sd = 0.5, scale = "raw"
  )

  dat <- StructuralModelTester:::simulate_path_data(st, n = 120L, seed = 7L)
  y_nm <- StructuralModelTester:::node_sim_column(st, yid)
  y <- dat[[y_nm]]
  expect_true(all(y > 0 & y < 100))
  expect_gt(mean(y), 20)
  expect_lt(mean(y), 80)

  st_fit <- StructuralModelTester:::bind_sim_columns_to_state(st, dat)
  res <- StructuralModelTester:::fit_pvalue_model(st_fit, dat, mark_nonsig = FALSE)
  expect_true(inherits(res$fit[[yid]], "glmmTMB"))
  expect_match(res$syntax, "glmmTMB\\(beta\\)")
})

test_that("beta interaction overlay lines track response-scale points", {
  set.seed(31)
  n <- 160L
  fa <- factor(rep(c("Faible", "Fort"), each = n / 2L), levels = c("Faible", "Fort"))
  cond <- factor(rep(c("Libre", "Guidée"), length.out = n), levels = c("Libre", "Guidée"))
  # Near-floor raw scores → unit01* near 0 (identity overlay used to float to ~0.28)
  y_raw <- rep(0.2, n) + as.numeric(cond == "Guidée") * 0.05 + rnorm(n, 0, 0.02)
  y_raw <- pmin(pmax(y_raw, 0.05), 5)
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "ForceArgument", kind = "observed")
  st <- StructuralModelTester:::add_node(st, "Condition", kind = "observed")
  st <- StructuralModelTester:::add_node(st, "Revision", kind = "observed")
  st <- StructuralModelTester:::add_interaction_node(st)
  ix <- st$nodes$id[st$nodes$node_kind == "interaction"][[1]]
  st <- StructuralModelTester:::set_node_outcome_family(st, "Revision", "beta")
  st <- StructuralModelTester:::set_node_dv_transform(
    st, "Revision", "unit01_open", min = 0, max = 100
  )
  # Wire mains + interaction so structural βs exist (would float if used)
  st <- StructuralModelTester:::add_edge(
    st, "Condition", "Revision", type = "confirmatory"
  )
  st$edges$estimate[st$edges$from == "Condition" & st$edges$to == "Revision"] <- 0.19
  st <- StructuralModelTester:::add_edge(
    st, "ForceArgument", "Revision", type = "confirmatory"
  )
  st$edges$estimate[st$edges$from == "ForceArgument" & st$edges$to == "Revision"] <- -0.14
  st <- StructuralModelTester:::add_edge(
    st, ix, "Revision", type = "confirmatory"
  )
  st$edges$estimate[st$edges$from == ix & st$edges$to == "Revision"] <- 0.24
  y01 <- StructuralModelTester:::apply_dv_transform(
    y_raw, "unit01_open", min = 0, max = 100
  )
  x <- as.numeric(fa == "Fort")
  z01 <- as.numeric(cond == "Guidée")
  plot_df <- data.frame(
    x = x, y = y01,
    z = factor(as.character(cond), levels = c("Libre", "Guidée"))
  )
  ov <- StructuralModelTester:::interaction_binary_x_overlay_lines(
    st, ix, "Revision", NA_character_,
    x_id = "ForceArgument", z_id = "Condition",
    x = x, z01 = z01, y = y01,
    plot_df = plot_df,
    group_levels = c("Libre", "Guidée"),
    prior_mean = 0.4, est = 0.24, show_fit = TRUE,
    y_binary = FALSE, y_family = "beta", rel_kind = "linear", fit = NULL
  )
  expect_false(is.null(ov))
  # Must track unit01* points, not float to identity-scale ~0.19 / −0.14
  expect_true(all(ov$y < 0.12))
  expect_true(abs(mean(ov$y) - mean(y01)) < 0.05)

  # Correction arrow starts on Guidée|Faible points (not Libre + β_z ≈ 0.19)
  ad <- StructuralModelTester:::interaction_correction_arrow_df(
    x, z01, y01,
    beta_ix = 0.24, beta_x = -0.14, beta_z = 0.19,
    x_is_binary = TRUE, link = "logit",
    active_group = "Guidée", group_levels = c("Libre", "Guidée")
  )
  expect_false(is.null(ad))
  y0_guidee <- stats::median(y01[x < 0.5 & z01 > 0.5])
  expect_equal(ad$y0, y0_guidee)
  expect_true(all(c(ad$y0, ad$y, ad$yend) < 0.05))
  expect_true(all(c(ad$y0, ad$y, ad$yend) > 0))

  arrows <- StructuralModelTester:::interaction_correction_arrows_for_plot(
    st, ix, "Revision", NA_character_,
    x_id = "ForceArgument", z_id = "Condition",
    x = x, z01 = z01, y = y01,
    x_is_binary = TRUE,
    prior_mean = 0.4, est = 0.24, show_fit = TRUE,
    active_group = "Guidée", group_levels = c("Libre", "Guidée"),
    y_binary = FALSE, y_family = "beta", fit = NULL
  )
  expect_gt(length(arrows), 0L)
})

test_that("beta interaction: point cloud vs correction-arrow geometry", {
  # Floor-piled unit01* points (the Zeineb-style bug case): identity arrows
  # sat at ~β_z / β_ix on the y-axis while points hugged 0.
  set.seed(42)
  n <- 200L
  x <- rep(c(0, 1), each = n / 2L)
  z01 <- rep(rep(c(0, 1), each = n / 4L), 2L)
  # Four cells, all near the floor on the plot scale
  y <- 0.004 + 0.001 * z01 + 0.0005 * x + rnorm(n, 0, 0.0004)
  y <- pmin(pmax(y, 1e-4), 1 - 1e-4)

  cell_med <- function(xx, zz) stats::median(y[x == xx & z01 == zz])
  pts <- list(
    ref_Libre_Faible = cell_med(0, 0),
    Libre_Fort = cell_med(1, 0),
    Guidee_Faible = cell_med(0, 1),
    Guidee_Fort = cell_med(1, 1)
  )
  point_lo <- min(y)
  point_hi <- max(y)

  bx <- -0.14
  bz <- 0.19
  bix <- 0.24

  ad <- StructuralModelTester:::interaction_correction_arrow_df(
    x, z01, y,
    beta_ix = bix, beta_x = bx, beta_z = bz,
    x_is_binary = TRUE, link = "logit",
    active_group = "Guidée", group_levels = c("Libre", "Guidée")
  )
  expect_false(is.null(ad))

  # --- Where the points are ---
  expect_lt(pts$ref_Libre_Faible, 0.01)
  expect_lt(point_hi, 0.02)
  expect_gt(point_lo, 0)

  # --- Where the logit arrow is (ghost start, mains tip, full tip) ---
  # Ghost starts on Guidée|Faible points — not Libre|Faible + β_z (~0.19).
  expect_equal(ad$x0, 0)
  expect_equal(ad$x, 1)
  expect_equal(ad$y0, pts$Guidee_Faible)
  expect_lt(ad$y0, point_hi + 0.02)
  expect_lt(ad$y, point_hi + 0.02)
  expect_lt(ad$yend, point_hi + 0.02)
  expect_gt(ad$y0, 0)
  expect_gt(ad$y, 0)
  expect_gt(ad$yend, 0)
  # Arrow length on the plot is small near the floor; label still shows LP b
  expect_lt(abs(ad$yend - ad$y), 0.01)
  expect_match(ad$label, "0\\.24")

  # Old identity reconstruction from Libre + β_z floats; empirical start does not
  y0_floated <- pts$ref_Libre_Faible + bz
  expect_gt(y0_floated, point_hi + 0.1)
  expect_lt(ad$y0, 0.02)
  expect_gt(y0_floated - ad$y0, 0.1)

  ad_id <- StructuralModelTester:::interaction_correction_arrow_df(
    x, z01, y,
    beta_ix = bix, beta_x = bx, beta_z = bz,
    x_is_binary = TRUE, link = "identity",
    active_group = "Guidée", group_levels = c("Libre", "Guidée")
  )
  # Even with identity link, empirical Guidée|Faible start stays on the points
  expect_equal(ad_id$y0, pts$Guidee_Faible)
  expect_lt(ad_id$y0, 0.02)

  # Mid-scale points: logit arrow still sits among the data, not at ±β
  y_mid <- 0.45 + 0.05 * z01 - 0.03 * x + 0.04 * x * z01 + rnorm(n, 0, 0.02)
  y_mid <- pmin(pmax(y_mid, 1e-3), 1 - 1e-3)
  pts_mid_lo <- min(y_mid)
  pts_mid_hi <- max(y_mid)
  ad_mid <- StructuralModelTester:::interaction_correction_arrow_df(
    x, z01, y_mid,
    beta_ix = bix, beta_x = bx, beta_z = bz,
    x_is_binary = TRUE, link = "logit",
    active_group = "Guidée", group_levels = c("Libre", "Guidée")
  )
  expect_false(is.null(ad_mid))
  expect_true(ad_mid$y0 >= pts_mid_lo - 0.05)
  expect_true(ad_mid$y0 <= pts_mid_hi + 0.05)
  expect_true(ad_mid$yend >= pts_mid_lo - 0.05)
  expect_true(ad_mid$yend <= pts_mid_hi + 0.05)

  # Full plot helper still emits arrow layers for beta (not skipped)
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "ForceArgument", kind = "observed")
  st <- StructuralModelTester:::add_node(st, "Condition", kind = "observed")
  st <- StructuralModelTester:::add_node(st, "Revision", kind = "observed")
  st <- StructuralModelTester:::add_interaction_node(st)
  ix <- st$nodes$id[st$nodes$node_kind == "interaction"][[1]]
  st <- StructuralModelTester:::set_node_outcome_family(st, "Revision", "beta")
  st <- StructuralModelTester:::set_node_dv_transform(
    st, "Revision", "unit01_open", min = 0, max = 100
  )
  st <- StructuralModelTester:::add_edge(st, "Condition", "Revision", type = "confirmatory")
  st$edges$estimate[st$edges$from == "Condition" & st$edges$to == "Revision"] <- bz
  st <- StructuralModelTester:::add_edge(st, "ForceArgument", "Revision", type = "confirmatory")
  st$edges$estimate[st$edges$from == "ForceArgument" & st$edges$to == "Revision"] <- bx
  st <- StructuralModelTester:::add_edge(st, ix, "Revision", type = "confirmatory")
  st$edges$estimate[st$edges$from == ix & st$edges$to == "Revision"] <- bix

  layers <- StructuralModelTester:::interaction_correction_arrows_for_plot(
    st, ix, "Revision", NA_character_,
    x_id = "ForceArgument", z_id = "Condition",
    x = x, z01 = z01, y = y,
    x_is_binary = TRUE,
    prior_mean = 0.4, est = bix, show_fit = TRUE,
    active_group = "Guidée", group_levels = c("Libre", "Guidée"),
    y_binary = FALSE, y_family = "beta", fit = NULL
  )
  expect_gte(length(layers), 1L)
})

test_that("beta interaction overlays use logit link, not identity", {
  expect_equal(
    StructuralModelTester:::edge_plot_effect_link(y_family = "beta"),
    "logit"
  )
  expect_equal(
    StructuralModelTester:::edge_plot_effect_link(y_family = "Beta"),
    "logit"
  )
  expect_equal(
    StructuralModelTester:::edge_plot_effect_link(y_family = "binomial"),
    "logit"
  )
  expect_equal(
    StructuralModelTester:::edge_plot_effect_link(y_binary = TRUE),
    "logit"
  )
  expect_equal(
    StructuralModelTester:::edge_plot_effect_link(y_family = "gaussian"),
    "identity"
  )
  # Fitted glmmTMB wins even if y_family was lost / wrong
  skip_if_not_installed("glmmTMB")
  set.seed(21)
  n <- 40L
  x <- rnorm(n)
  mu <- 1 / (1 + exp(-0.3 * x))
  y <- pmin(pmax(rbeta(n, mu * 20, (1 - mu) * 20), 1e-4), 1 - 1e-4)
  fit_b <- glmmTMB::glmmTMB(
    y ~ x, data = data.frame(y = y, x = x),
    family = glmmTMB::beta_family()
  )
  expect_equal(
    StructuralModelTester:::edge_plot_effect_link(
      y_family = "gaussian", fit = fit_b
    ),
    "logit"
  )

  # Near-floor response + logit βs must not float lines to β on the y-axis
  x <- rep(c(0, 1), each = 40L)
  z01 <- rep(rep(c(0, 1), each = 20L), 2L)
  y <- rep(0.001, length(x))
  bx <- -0.04
  bz <- 0.37
  bix <- 0.22
  bad <- StructuralModelTester:::interaction_structural_line_df(
    x, z01, y,
    beta_x = bx, beta_z = bz, beta_ix = bix,
    group_levels = c("Libre", "Guidée"),
    link = "identity"
  )
  good <- StructuralModelTester:::interaction_structural_line_df(
    x, z01, y,
    beta_x = bx, beta_z = bz, beta_ix = bix,
    group_levels = c("Libre", "Guidée"),
    link = "logit"
  )
  expect_true(any(bad$y > 0.3))
  expect_true(all(good$y < 0.01))
})

test_that("interactions fit as formula A:B and emmeans type=response works", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("emmeans")
  set.seed(11)
  n <- 120L
  dat <- data.frame(
    ForceArgument = factor(rep(c("Faible", "Fort"), length.out = n)),
    Condition = factor(rep(c("Libre", "Guidée"), each = n / 2L)),
    Revision = pmin(pmax(rbeta(n, 2, 2) * 100, 0.1), 99.9),
    id = factor(rep(seq_len(n / 2L), each = 2L))
  )
  st <- StructuralModelTester:::empty_model_state()
  for (nm in c("ForceArgument", "Condition", "Revision")) {
    st <- StructuralModelTester:::add_node(
      st, nm, kind = "observed", observed_column = nm
    )
  }
  st <- StructuralModelTester:::set_node_outcome_family(st, "Revision", "beta")
  st <- StructuralModelTester:::set_node_dv_transform(
    st, "Revision", "unit01_open", min = 0, max = 100
  )
  st <- StructuralModelTester:::add_interaction_node(st)
  ix <- smt_interaction_id(st)
  st <- StructuralModelTester:::add_edge(
    st, "ForceArgument", ix, type = "confirmatory", to_port = "a"
  )
  st <- StructuralModelTester:::add_edge(
    st, "Condition", ix, type = "confirmatory", to_port = "b"
  )
  ix <- smt_interaction_id(st)
  expect_identical(ix, "Condition:ForceArgument")
  st <- StructuralModelTester:::add_edge(st, "Condition", "Revision", type = "confirmatory")
  st <- StructuralModelTester:::add_edge(st, "ForceArgument", "Revision", type = "confirmatory")
  st <- StructuralModelTester:::add_edge(st, ix, "Revision", type = "confirmatory")
  res <- StructuralModelTester:::fit_pvalue_model(st, dat, mark_nonsig = FALSE)
  fit <- res$fit[["Revision"]]
  expect_true(inherits(fit, "glmmTMB"))
  fml <- as.character(stats::formula(fit))
  ftxt <- paste(fml, collapse = " ")
  expect_true(grepl("Condition:ForceArgument|ForceArgument:Condition", ftxt))
  expect_false(grepl("ix__", ftxt, fixed = TRUE))
  # Estimate mapped back onto the × → DV edge
  est <- res$state$edges$estimate[
    res$state$edges$from == ix & res$state$edges$to == "Revision"
  ]
  expect_true(is.finite(est[[1]]))
  # emmeans response cell means
  em <- emmeans::emmeans(fit, ~ ForceArgument * Condition, type = "response")
  s <- as.data.frame(summary(em, type = "response"))
  expect_true(nrow(s) >= 4L)
  ycol <- if ("response" %in% names(s)) "response" else "emmean"
  expect_true(all(s[[ycol]] > 0 & s[[ycol]] < 1))
})

test_that("ggplot layers: beta interaction lines sit on the point-cloud medians", {
  # End-to-end: build the real plot and compare layer y to cell medians.
  # Regression for "lines miss the swarm" (means pulled up by outliers / identity β).
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("ggplot2")

  set.seed(7)
  n <- 400L
  FA <- factor(rep(c("Faible", "Fort"), each = n / 2L), levels = c("Faible", "Fort"))
  Cond <- factor(rep(rep(c("Libre", "Guidée"), each = n / 4L), 2L),
                 levels = c("Libre", "Guidée"))
  # Floor pile + rare high outliers (Zeineb crushed-sim shape)
  y01 <- rep(6e-4, n)
  hi <- sample.int(n, size = 20L)
  y01[hi] <- runif(20L, 0.4, 0.65)
  y_raw <- y01 * 100
  dat <- data.frame(
    ForceArgument = FA,
    Condition = Cond,
    Revision = y_raw,
    id = factor(rep(seq_len(n / 2L), each = 2L)),
    stringsAsFactors = FALSE
  )

  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "ForceArgument", kind = "observed")
  st <- StructuralModelTester:::add_node(st, "Condition", kind = "observed")
  st <- StructuralModelTester:::add_node(st, "Revision", kind = "observed")
  st <- StructuralModelTester:::set_node_outcome_family(st, "Revision", "beta")
  st <- StructuralModelTester:::set_node_dv_transform(
    st, "Revision", "unit01_open", min = 0, max = 100
  )
  st <- StructuralModelTester:::add_interaction_node(st)
  ix <- smt_interaction_id(st)
  # Wire × factors (to_port triggers definitional rewrite → A:B id)
  st <- StructuralModelTester:::add_edge(
    st, "ForceArgument", ix, type = "confirmatory", to_port = "a"
  )
  st <- StructuralModelTester:::add_edge(
    st, "Condition", ix, type = "confirmatory", to_port = "b"
  )
  ix <- smt_interaction_id(st)
  st <- StructuralModelTester:::add_edge(st, "Condition", "Revision", type = "confirmatory")
  st$edges$estimate[st$edges$from == "Condition" & st$edges$to == "Revision"] <- 0.33
  st <- StructuralModelTester:::add_edge(st, "ForceArgument", "Revision", type = "confirmatory")
  st$edges$estimate[st$edges$from == "ForceArgument" & st$edges$to == "Revision"] <- 0
  st <- StructuralModelTester:::add_edge(st, ix, "Revision", type = "confirmatory")
  st$edges$estimate[st$edges$from == ix & st$edges$to == "Revision"] <- 0.12
  eix <- st$edges$id[st$edges$from == ix & st$edges$to == "Revision"][[1]]

  p <- StructuralModelTester:::edge_relationship_plot(
    state = st, data = dat, edge_id = eix,
    show_fit = TRUE, simulated = TRUE, fit = NULL
  )
  expect_true(inherits(p, "ggplot"))
  gb <- ggplot2::ggplot_build(p)

  # Raw jitter points = largest layer
  ns <- vapply(gb$data, nrow, integer(1))
  pts <- gb$data[[which.max(ns)]]
  expect_gt(nrow(pts), 100L)
  pts$xbin <- ifelse(pts$x < 0.5, 0L, 1L)

  # Overlay simple-slope endpoints (4 rows, no yend)
  line_i <- which(vapply(gb$data, function(d) {
    nrow(d) == 4L && "y" %in% names(d) && !("yend" %in% names(d)) &&
      !("ymin" %in% names(d))
  }, logical(1)))
  expect_true(length(line_i) >= 1L)
  lines <- gb$data[[line_i[[1]]]]

  # Every line endpoint must sit on that colour×xbin cell median (the swarm)
  for (i in seq_len(nrow(lines))) {
    col <- lines$colour[[i]]
    xb <- if (lines$x[[i]] < 0.5) 0L else 1L
    cell <- pts$y[pts$colour == col & pts$xbin == xb]
    expect_gt(length(cell), 10L)
    med <- stats::median(cell)
    expect_lt(
      abs(lines$y[[i]] - med), 0.01,
      label = sprintf(
        "line y=%.4f vs cell median=%.4f (colour=%s xbin=%d)",
        lines$y[[i]], med, col, xb
      )
    )
  }

  # Correction segments must not float to identity-scale β_z≈0.33
  seg_ys <- unlist(lapply(gb$data, function(d) {
    if (!("yend" %in% names(d))) return(NULL)
    c(d$y, d$yend)
  }), use.names = FALSE)
  expect_true(length(seg_ys) > 0L)
  swarm_med <- stats::median(pts$y)
  expect_lt(swarm_med, 0.01)
  expect_true(
    all(seg_ys < swarm_med + 0.05),
    info = sprintf(
      "segment ys=[%s] float above swarm median=%.4f",
      paste(round(seg_ys, 4), collapse = ","), swarm_med
    )
  )
})
