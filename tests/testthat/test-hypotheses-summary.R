test_that("confirmatory_hypothesis_sentence describes direction and magnitude ± SD", {
  st <- empty_model_state()
  st <- add_node(st, "X", kind = "observed")
  st <- add_node(st, "Z", kind = "observed")
  st <- add_node(st, "Y", kind = "observed")
  st <- add_edge(st, "X", "Y", type = "confirmatory")
  st <- add_edge(st, "Z", "Y", type = "exploratory")
  xid <- st$edges$id[st$edges$from == "X" & st$edges$to == "Y"][[1]]
  st <- set_edge_prior(st, xid, mean = 0.35, sd = 0.2)

  sent <- confirmatory_hypothesis_sentence(st, xid)
  expect_match(sent, "positive", ignore.case = TRUE)
  expect_match(sent, "X", fixed = TRUE)
  expect_match(sent, "Y", fixed = TRUE)
  expect_match(sent, "0.35", fixed = TRUE)
  expect_match(sent, "0.2", fixed = TRUE)
  expect_false(grepl("at level NA", sent, fixed = TRUE))

  st <- set_edge_prior(st, xid, mean = -2, sd = 0.5)
  sent_neg <- confirmatory_hypothesis_sentence(st, xid)
  expect_match(sent_neg, "negative", ignore.case = TRUE)
  expect_match(sent_neg, "2", fixed = TRUE)
  expect_match(sent_neg, "0.5", fixed = TRUE)

  df <- confirmatory_hypotheses_df(st)
  expect_equal(nrow(df), 1L)
  expect_equal(df$id, xid)
  expect_true(nzchar(df$sentence))

  ui <- confirmatory_hypotheses_ui(st)
  expect_true(!is.null(ui))
  expect_true(inherits(ui, "shiny.tag") || inherits(ui, "shiny.tag.list"))
})

test_that("binary predictors show contrast vs base in hypotheses and link tags", {
  st <- empty_model_state()
  st <- add_node(st, "Cond", kind = "observed")
  st <- add_node(st, "PMI", kind = "observed")
  st <- add_edge(st, "Cond", "PMI", type = "confirmatory")
  eid <- st$edges$id[[1]]
  st <- set_edge_prior(st, eid, mean = 0.5, sd = 0.4)
  st <- set_node_sim_var_kind(st, "Cond", "binary")
  idx <- match("Cond", st$nodes$id)
  st$nodes$factor_base[[idx]] <- "Interior"
  st$nodes$factor_levels[[idx]] <- "Interior\nFront"

  sent <- confirmatory_hypothesis_sentence(st, eid)
  expect_match(sent, "Front", fixed = TRUE)
  expect_match(sent, "Interior", fixed = TRUE)
  expect_match(sent, "vs", fixed = TRUE)
  expect_false(grepl("at level NA", sent, fixed = TRUE))

  phrase <- confirmatory_hypothesis_predictor_phrase(st, eid)
  expect_identical(phrase, "Cond (Front vs Interior)")

  st <- clear_fit_results(st)
  lab <- st$edges$label[st$edges$id == eid][[1]]
  expect_match(lab, "Front", fixed = TRUE)
  expect_match(lab, "C", fixed = TRUE)

  warn <- confirmatory_edge_warning_labels(st, eid)
  expect_match(warn, "Front", fixed = TRUE)
})

test_that("confirmatory_hypotheses_ui is NULL without confirmatory links", {
  st <- empty_model_state()
  st <- add_node(st, "X", kind = "observed")
  st <- add_node(st, "Y", kind = "observed")
  st <- add_edge(st, "X", "Y", type = "exploratory")
  expect_null(confirmatory_hypotheses_ui(st))
  expect_equal(nrow(confirmatory_hypotheses_df(st)), 0L)
})

test_that("hypotheses is a pinnable report module without needing a fit", {
  types <- report_module_types()
  expect_true("hypotheses" %in% names(types))
  expect_identical(types$hypotheses$needs, character())

  mods <- empty_report_modules()
  mods <- report_add_module(mods, "hypotheses")
  expect_length(mods, 1L)
  expect_identical(mods[[1]]$type, "hypotheses")

  st <- empty_model_state()
  st <- add_node(st, "Age", kind = "observed")
  st <- add_node(st, "Score", kind = "observed")
  st <- add_edge(st, "Age", "Score", type = "confirmatory")
  eid <- st$edges$id[[1]]
  st <- set_edge_prior(st, eid, mean = 0.4, sd = 0.1)

  tex <- report_module_tex_clipboard(mods[[1]], st)
  expect_match(tex, "Hypotheses", fixed = TRUE)
  expect_match(tex, "positive", ignore.case = TRUE)
  expect_match(tex, "Age", fixed = TRUE)
  expect_match(tex, "Score", fixed = TRUE)

  html <- report_module_html_clipboard(mods[[1]], st)
  expect_true(is.list(html))
  expect_match(html$html, "positive", ignore.case = TRUE)
})

test_that("confirmatory_hypothesis_verdict is confirmed / infirmed / undecided after fit", {
  st <- empty_model_state()
  st <- add_node(st, "X", kind = "observed")
  st <- add_node(st, "Y", kind = "observed")
  st <- add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  st <- set_edge_prior(st, eid, mean = 0.5, sd = 0.2)

  expect_true(is.na(confirmatory_hypothesis_verdict(st, eid, result = NULL)))

  st_fit <- st
  st_fit$pvalue_alpha <- 0.05
  st_fit$edges$estimate[1] <- 0.4
  st_fit$edges$pvalue[1] <- 0.01
  res <- list(state = st_fit)
  expect_identical(
    confirmatory_hypothesis_verdict(st, eid, result = res),
    "confirmed"
  )

  st_fit$edges$estimate[1] <- -0.4
  res$state <- st_fit
  expect_identical(
    confirmatory_hypothesis_verdict(st, eid, result = res),
    "infirmed"
  )

  st_fit$edges$estimate[1] <- 0.4
  st_fit$edges$pvalue[1] <- 0.40
  res$state <- st_fit
  expect_identical(
    confirmatory_hypothesis_verdict(st, eid, result = res),
    "undecided"
  )

  # Bayesian ROPE accept of a non-zero expected effect → infirmed
  st_fit$edges$pvalue[1] <- NA_real_
  st_fit$edges$rope_decision <- "accept"
  res$state <- st_fit
  expect_identical(
    confirmatory_hypothesis_verdict(st, eid, result = res),
    "infirmed"
  )

  df <- confirmatory_hypotheses_df(st, result = list(state = {
    st2 <- st
    st2$pvalue_alpha <- 0.05
    st2$edges$estimate[1] <- 0.4
    st2$edges$pvalue[1] <- 0.01
    st2
  }))
  expect_identical(df$verdict, "confirmed")
  ui <- confirmatory_hypotheses_ui(st, result = list(state = {
    st2 <- st
    st2$pvalue_alpha <- 0.05
    st2$edges$estimate[1] <- 0.4
    st2$edges$pvalue[1] <- 0.01
    st2
  }))
  html <- as.character(ui)
  expect_true(any(grepl("smt-hyp-badge-confirmed", html, fixed = TRUE)))
})
