test_that("run_confirmatory_power_at_n evaluates a single N", {
  st <- empty_model_state()
  st <- add_node(st, "X", kind = "observed")
  st <- add_node(st, "Y", kind = "observed")
  st <- add_edge(st, "X", "Y", type = "confirmatory")
  eid <- st$edges$id[[1]]
  st <- set_edge_prior(st, eid, mean = 0.5, sd = 0.2)
  st <- set_node_sim_exogenous(st, "X", mean = 0, sd = 1)
  st <- set_node_sim_intercept(st, "Y", intercept = 0)
  st <- set_node_sim_resid_sd(st, "Y", resid_sd = 1)
  st <- set_node_sim_var_kind(st, "X", "continuous")
  st <- set_node_sim_var_kind(st, "Y", "continuous")

  pw <- run_confirmatory_power_at_n(
    st,
    n = 40L,
    n_reps = 12L,
    seed = 1L,
    mode = "pvalue",
    alpha = 0.05,
    conf_adjust = "none"
  )
  expect_true(isTRUE(pw$quick_at_n))
  expect_equal(as.integer(pw$n_data), 40L)
  expect_true(nrow(pw$power) >= 1L)
  expect_true(40L %in% as.integer(pw$power$n))
  expect_true(!is.null(pw$edge_fdr) && nrow(pw$edge_fdr) >= 1L)
  metrics <- format_power_metrics_at_n(pw$power, pw$fdr, 40)
  expect_true(is.character(metrics))

  hyp <- smt_power_at_n_hypothesis_rates(pw)
  expect_equal(as.integer(hyp$n), 40L)
  expect_true(nzchar(hyp$metrics))
  expect_true(eid %in% hyp$rates$edge_id)
  expect_true(is.finite(hyp$rates$power[hyp$rates$edge_id == eid][[1]]))
  expect_true(is.finite(hyp$rates$fdr[hyp$rates$edge_id == eid][[1]]))

  ui <- confirmatory_hypotheses_ui(st, power_at_n = pw)
  expect_true(!is.null(ui))
  ui_html <- as.character(ui)
  expect_match(ui_html, "power", ignore.case = TRUE)
  expect_match(ui_html, "false det", ignore.case = TRUE)
  expect_false(grepl("N\\*", ui_html))

  summary_ui <- smt_power_at_n_summary_ui(pw)
  expect_true(!is.null(summary_ui))
  offer <- smt_power_at_n_offer_modal(n = 40L, n_conf = 1L, reps = 12L)
  expect_true(inherits(offer, "shiny.tag") || inherits(offer, "shiny.tag.list"))
})
