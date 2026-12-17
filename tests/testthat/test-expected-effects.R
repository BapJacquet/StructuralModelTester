test_that("raw ↔ β round-trip with known sx/sy", {
  sx <- 2
  sy <- 4
  beta <- 0.5
  b <- StructuralModelTester:::std_beta_to_raw_b(beta, sx, sy)
  expect_equal(b, 1)
  expect_equal(
    StructuralModelTester:::raw_b_to_std_beta(b, sx, sy),
    beta
  )
  # Vector means
  expect_equal(
    StructuralModelTester:::raw_b_to_std_beta(
      StructuralModelTester:::std_beta_to_raw_b(c(-1, 0, 2), 3, 6),
      3, 6
    ),
    c(-1, 0, 2)
  )
})

test_that("expected_effect_scales prefers data SDs", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(
    st, "X", kind = "observed", observed_column = "X"
  )
  st <- StructuralModelTester:::add_node(
    st, "Y", kind = "observed", observed_column = "Y"
  )
  st <- StructuralModelTester:::add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  dat <- data.frame(X = c(0, 2, 4, 6), Y = c(10, 20, 30, 40))
  sc <- StructuralModelTester:::expected_effect_scales(st, dat, eid)
  expect_equal(sc$sx, stats::sd(dat$X), tolerance = 1e-9)
  expect_equal(sc$sy, stats::sd(dat$Y), tolerance = 1e-9)
})

test_that("preview plot returns ggplot for family stubs without sampling", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(
    st, "X", kind = "observed", observed_column = "X"
  )
  st <- StructuralModelTester:::add_node(
    st, "Y", kind = "observed", observed_column = "Y"
  )
  st <- StructuralModelTester:::add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  st <- StructuralModelTester:::set_edge_prior(st, eid, mean = 0.4, sd = 0.2)
  prior <- StructuralModelTester:::edge_prior(st, eid)

  for (fam in c("gaussian", "binomial", "beta", "ordinal")) {
    st2 <- StructuralModelTester:::set_node_outcome_family(
      st, st$nodes$id[[2]], fam
    )
    p <- StructuralModelTester:::expected_effect_preview_plot(
      st2, NULL, eid, prior = prior
    )
    expect_true(inherits(p, "ggplot"), info = fam)
  }

  # Categorical predictor stub
  st_c <- StructuralModelTester:::empty_model_state()
  st_c <- StructuralModelTester:::add_node(
    st_c, "G", kind = "observed", observed_column = "G"
  )
  st_c <- StructuralModelTester:::add_node(
    st_c, "Y", kind = "observed", observed_column = "Y"
  )
  st_c <- StructuralModelTester:::set_node_sim_var_kind(
    st_c, st_c$nodes$id[[1]], "categorical"
  )
  st_c <- StructuralModelTester:::add_edge(
    st_c, "G", "Y", type = "confirmatory"
  )
  eid_c <- st_c$edges$id[[1]]
  st_c <- StructuralModelTester:::set_edge_prior(st_c, eid_c, mean = 0.8)
  p_c <- StructuralModelTester:::expected_effect_preview_plot(
    st_c, NULL, eid_c
  )
  expect_true(inherits(p_c, "ggplot"))
})

test_that("Apply path: set_edge_prior clears zero gate for confirmatory", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(
    st, "X", kind = "observed", observed_column = "X"
  )
  st <- StructuralModelTester:::add_node(
    st, "Y", kind = "observed", observed_column = "Y"
  )
  st <- StructuralModelTester:::add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  expect_equal(
    StructuralModelTester:::confirmatory_zero_prior_edge_ids(st),
    eid
  )
  st <- StructuralModelTester:::set_edge_prior(st, eid, mean = 0.35, sd = 0.5)
  expect_equal(st$edges$prior_mean[[1]], 0.35)
  expect_identical(st$edges$prior_scale[[1]], "raw")
  expect_identical(
    StructuralModelTester:::confirmatory_zero_prior_edge_ids(st),
    character()
  )
})

test_that("stored β is kept; edge_prior infers raw b", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(
    st, "X", kind = "observed", observed_column = "X"
  )
  st <- StructuralModelTester:::add_node(
    st, "Y", kind = "observed", observed_column = "Y"
  )
  st <- StructuralModelTester:::add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  dat <- data.frame(X = c(0, 2, 4, 6), Y = c(10, 20, 30, 40))
  sc <- StructuralModelTester:::expected_effect_scales(st, dat, eid)
  beta <- 0.5
  st <- StructuralModelTester:::set_edge_prior(
    st, eid, mean = beta, sd = 0.25, scale = "std"
  )
  entered <- StructuralModelTester:::edge_prior_entered(st, eid)
  expect_identical(entered$scale, "std")
  expect_equal(entered$mean, beta)
  expect_equal(st$edges$prior_mean[[1]], beta)

  raw <- StructuralModelTester:::edge_prior(st, eid, data = dat)
  expect_identical(raw$scale, "raw")
  expect_equal(raw$mean, beta * sc$sy / sc$sx, tolerance = 1e-9)
  expect_equal(raw$sd, 0.25 * sc$sy / sc$sx, tolerance = 1e-9)

  # Non-zero β clears the confirmatory zero gate via inferred raw
  expect_identical(
    StructuralModelTester:::confirmatory_zero_prior_edge_ids(st),
    character()
  )

  js <- StructuralModelTester:::model_to_json(st)
  st2 <- StructuralModelTester:::model_from_json(js)
  expect_identical(st2$edges$prior_scale[[1]], "std")
  expect_equal(st2$edges$prior_mean[[1]], beta)
  raw2 <- StructuralModelTester:::edge_prior(st2, eid, data = dat)
  expect_equal(raw2$mean, raw$mean, tolerance = 1e-9)
})

test_that("stored raw stays raw; std is inferred only on demand", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(
    st, "X", kind = "observed", observed_column = "X"
  )
  st <- StructuralModelTester:::add_node(
    st, "Y", kind = "observed", observed_column = "Y"
  )
  st <- StructuralModelTester:::add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  dat <- data.frame(X = c(0, 2, 4, 6), Y = c(10, 20, 30, 40))
  sc <- StructuralModelTester:::expected_effect_scales(st, dat, eid)
  st <- StructuralModelTester:::set_edge_prior(
    st, eid, mean = 1.2, sd = 0.4, scale = "raw"
  )
  entered <- StructuralModelTester:::edge_prior_entered(st, eid)
  expect_identical(entered$scale, "raw")
  expect_equal(entered$mean, 1.2)
  raw <- StructuralModelTester:::edge_prior(st, eid, data = dat)
  expect_equal(raw$mean, 1.2)
  as_std <- StructuralModelTester:::convert_prior_scale_values(
    entered, from_scale = "raw", to_scale = "std", sx = sc$sx, sy = sc$sy
  )
  expect_equal(as_std$mean, 1.2 * sc$sx / sc$sy, tolerance = 1e-9)
})

test_that("expected-effects modal and power targets expose editor entry", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(
    st, "X", kind = "observed", observed_column = "X"
  )
  st <- StructuralModelTester:::add_node(
    st, "Y", kind = "observed", observed_column = "Y"
  )
  st <- StructuralModelTester:::add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  ids <- StructuralModelTester:::expected_effects_edge_ids(
    st, prefer_confirmatory = TRUE
  )
  expect_identical(ids, eid)
  choices <- StructuralModelTester:::expected_effects_edge_choices(st, ids)
  modal <- StructuralModelTester:::smt_expected_effects_modal(
    edge_choices = choices,
    selected_id = eid,
    return_to_power = TRUE
  )
  html <- as.character(modal)
  expect_true(grepl("eff_apply", html, fixed = TRUE))
  expect_true(grepl("eff_scale", html, fixed = TRUE))
  expect_true(grepl("eff_back_to_power", html, fixed = TRUE))
  expect_false(grepl("prior_mean_selected", html, fixed = TRUE))

  targets <- StructuralModelTester:::smt_power_targets_ui(st)
  th <- as.character(targets)
  expect_true(grepl("open_expected_effects_from_power", th, fixed = TRUE))
})

test_that("inspector UI no longer exposes prior numericInputs", {
  ui <- StructuralModelTester:::smt_ui()
  html <- paste(as.character(ui), collapse = "\n")
  expect_false(grepl("prior_mean_selected", html, fixed = TRUE))
  expect_false(grepl("prior_sd_selected", html, fixed = TRUE))
  expect_true(grepl("open_expected_effects", html, fixed = TRUE))
  expect_true(grepl("Expected effects", html, fixed = TRUE))
})
