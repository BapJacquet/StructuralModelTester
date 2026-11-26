test_that("field help catalog covers analysis topics and builds a modal", {
  topics <- StructuralModelTester:::smt_field_help_topics()
  expect_true(length(topics) >= 8L)
  expect_true(all(c(
    "inference_mode", "bayes_structure", "conf_p_adjust",
    "uncertainty_method", "latent_score_method",
    "outcome_family", "dv_transform"
  ) %in% names(topics)))
  for (id in names(topics)) {
    topic <- topics[[id]]
    expect_true(is.character(topic$title) && nzchar(topic$title))
    expect_true(is.character(topic$lead) && nzchar(topic$lead))
    expect_true(length(topic$options) >= 1L)
    modal <- StructuralModelTester:::smt_field_help_modal(id)
    expect_true(inherits(modal, "shiny.tag") || inherits(modal, "shiny.tag.list"))
  }
  btn <- StructuralModelTester:::smt_help_button("inference_mode")
  expect_true(inherits(btn, "shiny.tag"))
  lab <- StructuralModelTester:::smt_label_with_help("Framework", "inference_mode")
  expect_true(inherits(lab, "shiny.tag"))
})

test_that("ROPE help cites APA sources and renders a Sources block", {
  topics <- StructuralModelTester:::smt_field_help_topics()
  rope <- topics$bayes_rope_k
  expect_true(length(rope$sources) >= 1L)
  expect_true(grepl("sd(y)", rope$lead, fixed = TRUE))
  expect_true(grepl("sd(x)", rope$lead, fixed = TRUE))
  expect_false(grepl("Expected prior SD", rope$lead, fixed = TRUE))
  expect_false(grepl("SE of b", rope$lead, fixed = TRUE))
  lines <- StructuralModelTester:::smt_help_format_sources(rope$sources)
  expect_true(any(grepl("Kruschke, J\\. K\\. \\(2018\\)", lines)))
  expect_true(any(grepl("Makowski, D\\.", lines)))
  expect_true(any(grepl("https://doi\\.org/", lines)))
  modal <- StructuralModelTester:::smt_field_help_modal("bayes_rope_k")
  html <- as.character(modal)
  expect_true(grepl("smt-help-sources", html, fixed = TRUE))
  expect_true(grepl("Kruschke", html, fixed = TRUE))
  expect_true(grepl("standardized", html, ignore.case = TRUE))
})

test_that("ROPE half-width uses data SDs on the standardized-effect scale", {
  # |b| × sx/sy < 0.1 ⇔ |b| < 0.1 × sy/sx
  expect_equal(
    unname(StructuralModelTester:::rope_bounds_from_std_effect(2, 1, 0.1)),
    c(-0.2, 0.2)
  )
  expect_equal(
    unname(StructuralModelTester:::rope_bounds_from_std_effect(1, 1, 0.1)),
    c(-0.1, 0.1)
  )
  expect_equal(
    unname(StructuralModelTester:::rope_bounds_from_std_effect(1, 0.5, 0.1)),
    c(-0.2, 0.2)
  )
  # Prior SD must not drive the data-scale helper
  set.seed(1)
  dat <- data.frame(X = rnorm(80, sd = 2), Y = rnorm(80, sd = 3))
  dat$Y <- dat$Y + 0.4 * dat$X
  fit <- stats::lm(Y ~ X, data = dat)
  rope <- StructuralModelTester:::rope_bounds_for_fit_term(fit, "X", 0.1)
  sy <- stats::sd(dat$Y)
  sx <- stats::sd(dat$X)
  expect_equal(unname(rope), unname(c(-0.1, 0.1) * sy / sx), tolerance = 1e-8)
})
