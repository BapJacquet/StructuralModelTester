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

test_that("resolve_outcome_family defaults ordered multi-level to ordinal", {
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
  expect_equal(
    StructuralModelTester:::resolve_outcome_family(st, dat, st$nodes$id[[1]]),
    "binomial"
  )
  st <- StructuralModelTester:::set_node_factor_coding(
    st, st$nodes$id[[1]], ordered = TRUE, levels = c("lo", "mid", "hi")
  )
  expect_equal(
    StructuralModelTester:::resolve_outcome_family(st, dat, st$nodes$id[[1]]),
    "ordinal"
  )
  expect_equal(
    StructuralModelTester:::dv_model_engine(st, dat, st$nodes$id[[1]]),
    "clm"
  )
  st <- StructuralModelTester:::set_node_outcome_family(st, st$nodes$id[[1]], "beta")
  # Still categorical data → explicit beta preference is returned by resolve
  expect_equal(
    StructuralModelTester:::resolve_outcome_family(st, dat, st$nodes$id[[1]]),
    "beta"
  )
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
