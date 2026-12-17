test_that("null links lock Expected means at 0 and stay out of expected-effects list", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "X", observed_column = "X")
  st <- StructuralModelTester:::add_node(st, "Y", observed_column = "Y")
  st <- StructuralModelTester:::add_edge(
    st, st$nodes$id[[1]], st$nodes$id[[2]], type = "null"
  )
  eid <- st$edges$id[[1]]
  expect_identical(st$edges$type[[1]], "null")
  expect_identical(StructuralModelTester:::type_short_label("null"), "N")
  expect_equal(st$edges$prior_mean[[1]], 0)

  st <- StructuralModelTester:::set_edge_prior(
    st, eid, mean = 0.8, sd = 0.5, mean2 = 0.3, mean3 = -0.2
  )
  pr <- StructuralModelTester:::edge_prior(st, eid)
  expect_equal(pr$mean, 0)
  expect_equal(pr$mean2, 0)
  expect_equal(pr$mean3, 0)
  expect_equal(pr$sd, 0.5)

  prior_ids <- StructuralModelTester:::structural_prior_edges(st)$id
  expect_false(eid %in% prior_ids)
})

test_that("null_edge_weight_decision uses T and 1-T symmetrically", {
  expect_identical(
    StructuralModelTester:::null_edge_weight_decision(0.05, 0.9),
    "supported"
  )
  expect_identical(
    StructuralModelTester:::null_edge_weight_decision(0.5, 0.9),
    "undecided"
  )
  expect_identical(
    StructuralModelTester:::null_edge_weight_decision(0.95, 0.9),
    "rejected"
  )
  # Overlap at T = 0.5: prefer reject when ws >= T
  expect_identical(
    StructuralModelTester:::null_edge_weight_decision(0.5, 0.5),
    "rejected"
  )
  expect_identical(
    StructuralModelTester:::null_edge_weight_decision(0.49, 0.5),
    "supported"
  )
})

test_that("mark_edges_below_weight rejects null when Σw >= T", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "X", observed_column = "X")
  st <- StructuralModelTester:::add_node(st, "Y", observed_column = "Y")
  st <- StructuralModelTester:::add_edge(
    st, st$nodes$id[[1]], st$nodes$id[[2]], type = "null"
  )
  eid <- st$edges$id[[1]]
  st$edges$status[1] <- "included"
  st$edges$estimate[1] <- 0.1

  st_hi <- StructuralModelTester:::mark_edges_below_weight(
    st, setNames(list(0.95), eid), min_weight = 0.9, mark = TRUE
  )
  expect_identical(st_hi$edges$status[[1]], "excluded")

  st_lo <- StructuralModelTester:::mark_edges_below_weight(
    st, setNames(list(0.05), eid), min_weight = 0.9, mark = TRUE
  )
  expect_identical(st_lo$edges$status[[1]], "included")

  st_mid <- StructuralModelTester:::mark_edges_below_weight(
    st, setNames(list(0.5), eid), min_weight = 0.9, mark = TRUE
  )
  expect_identical(st_mid$edges$status[[1]], "included")
})

test_that("p-value marking: null rejected only when significant", {
  set.seed(3)
  n <- 80L
  x <- rnorm(n)
  # Strong effect → null rejected
  y_sig <- 1.2 * x + rnorm(n, sd = 0.3)
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "X", observed_column = "X")
  st <- StructuralModelTester:::add_node(st, "Y", observed_column = "Y")
  st <- StructuralModelTester:::add_edge(
    st, st$nodes$id[[1]], st$nodes$id[[2]], type = "null"
  )
  res <- StructuralModelTester:::fit_pvalue_model(
    st, data.frame(X = x, Y = y_sig), alpha = 0.05, mark_nonsig = TRUE
  )
  expect_identical(res$state$edges$status[[1]], "excluded")

  # Near-zero effect → undecided (included)
  y_ns <- 0.01 * x + rnorm(n, sd = 1)
  res2 <- StructuralModelTester:::fit_pvalue_model(
    st, data.frame(X = x, Y = y_ns), alpha = 0.05, mark_nonsig = TRUE
  )
  expect_identical(res2$state$edges$status[[1]], "included")
})
