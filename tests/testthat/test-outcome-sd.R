test_that("sim_backsolve_noise_sd matches target when Var(eta) < sy^2", {
  set.seed(1)
  eta <- rnorm(400, mean = 0, sd = 0.5)
  noise <- StructuralModelTester:::sim_backsolve_noise_sd(eta, outcome_sd = 2)
  expect_false(noise$overshoot)
  expect_equal(
    noise$sigma^2 + stats::var(eta),
    4,
    tolerance = 1e-9
  )
})

test_that("sim_backsolve_noise_sd floors when structural variance exceeds target", {
  eta <- rnorm(200, mean = 0, sd = 3)
  noise <- StructuralModelTester:::sim_backsolve_noise_sd(
    eta, outcome_sd = 1, floor = 0.01
  )
  expect_true(noise$overshoot)
  expect_equal(noise$sigma, 0.01)
})

test_that("continuous sim hits target outcome SD when effect is modest", {
  set.seed(42)
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(
    st, "X", kind = "observed", observed_column = "X"
  )
  st <- StructuralModelTester:::add_node(
    st, "Y", kind = "observed", observed_column = "Y"
  )
  st <- StructuralModelTester:::add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  xid <- st$nodes$id[[1]]
  yid <- st$nodes$id[[2]]
  st <- StructuralModelTester:::set_node_sim_exogenous(
    st, xid, mean = 0, sd = 1
  )
  st <- StructuralModelTester:::set_node_sim_outcome_sd(st, yid, outcome_sd = 2)
  st <- StructuralModelTester:::set_edge_prior(st, eid, mean = 0.3, sd = 0.5)

  sim <- StructuralModelTester:::simulate_path_data(st, n = 8000L, seed = 7L)
  expect_true("Y" %in% names(sim))
  expect_lt(abs(stats::sd(sim$Y) - 2), 0.05)
})

test_that("overshoot sim still runs and preserves Expected slope", {
  set.seed(9)
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(
    st, "X", kind = "observed", observed_column = "X"
  )
  st <- StructuralModelTester:::add_node(
    st, "Y", kind = "observed", observed_column = "Y"
  )
  st <- StructuralModelTester:::add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  xid <- st$nodes$id[[1]]
  yid <- st$nodes$id[[2]]
  st <- StructuralModelTester:::set_node_sim_exogenous(st, xid, mean = 0, sd = 1)
  # Tiny outcome SD vs large b → structural variance exceeds target
  st <- StructuralModelTester:::set_node_sim_outcome_sd(st, yid, outcome_sd = 0.2)
  st <- StructuralModelTester:::set_edge_prior(st, eid, mean = 2, sd = 0.5)

  sim <- StructuralModelTester:::simulate_path_data(st, n = 1500L, seed = 3L)
  ycol <- if ("Y" %in% names(sim)) "Y" else yid
  xcol <- if ("X" %in% names(sim)) "X" else xid
  expect_gt(stats::sd(sim[[ycol]]), 0.2)
  fit <- stats::lm(
    stats::as.formula(paste(ycol, "~ I(", xcol, "- mean(", xcol, "))")),
    data = sim
  )
  expect_lt(abs(unname(coef(fit)[[2]]) - 2), 0.15)
})

test_that("β→b without data uses outcome SD knob as sy", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(
    st, "X", kind = "observed", observed_column = "X"
  )
  st <- StructuralModelTester:::add_node(
    st, "Y", kind = "observed", observed_column = "Y"
  )
  st <- StructuralModelTester:::add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  xid <- st$nodes$id[[1]]
  yid <- st$nodes$id[[2]]
  st <- StructuralModelTester:::set_node_sim_exogenous(st, xid, mean = 0, sd = 2)
  st <- StructuralModelTester:::set_node_sim_outcome_sd(st, yid, outcome_sd = 4)
  st <- StructuralModelTester:::set_edge_prior(
    st, eid, mean = 0.5, sd = 0.1, scale = "std"
  )
  # No data: sx from sim_sd=2, sy from outcome SD=4 → b = 0.5 * 4/2 = 1
  sc <- StructuralModelTester:::expected_effect_scales(st, NULL, eid)
  expect_equal(sc$sx, 2)
  expect_equal(sc$sy, 4)
  raw <- StructuralModelTester:::edge_prior(st, eid, data = NULL)
  expect_equal(raw$mean, 1, tolerance = 1e-9)
  expect_equal(raw$sd, 0.2, tolerance = 1e-9)
})
