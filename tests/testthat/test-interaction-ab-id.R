test_that("wired interaction nodes rename from ix to alphabetized A:B", {
  st <- StructuralModelTester:::empty_model_state()
  st <- StructuralModelTester:::add_node(st, "Dose", kind = "observed")
  st <- StructuralModelTester:::add_node(st, "Group", kind = "observed")
  st <- StructuralModelTester:::add_node(st, "Score", kind = "observed")
  st <- StructuralModelTester:::add_interaction_node(st)
  expect_true(StructuralModelTester:::is_legacy_interaction_id(smt_interaction_id(st)))

  ix0 <- smt_interaction_id(st)
  st <- StructuralModelTester:::add_edge(
    st, "Dose", ix0, type = "confirmatory", to_port = "a", level = "High"
  )
  # One port only → still temporary ix
  expect_true(StructuralModelTester:::is_legacy_interaction_id(smt_interaction_id(st)))

  st <- StructuralModelTester:::add_edge(
    st, "Group", ix0, type = "confirmatory", to_port = "b", level = "Treat"
  )
  ix <- smt_interaction_id(st)
  expect_identical(ix, "Dose:Group")
  expect_match(st$nodes$label[st$nodes$id == ix], ":", fixed = TRUE)
  expect_false(grepl("\u00D7", st$nodes$label[st$nodes$id == ix], fixed = TRUE))
  expect_true(any(st$edges$to == ix & st$edges$type == "definitional"))
  expect_false(any(st$edges$from == "ix" | st$edges$to == "ix"))
})

test_that("model_from_json migrates legacy ix interaction ids to A:B", {
  js <- StructuralModelTester:::smt_sample_path("interaction_demo_model.json")
  skip_if_not(nzchar(js), "interaction_demo_model.json missing")
  raw <- paste(readLines(js, warn = FALSE), collapse = "\n")
  # Simulate a legacy on-disk id even if the sample was already migrated
  legacy <- gsub('"id": "Gender:Method"', '"id": "ix"', raw, fixed = TRUE)
  legacy <- gsub('"to": "Gender:Method"', '"to": "ix"', legacy, fixed = TRUE)
  legacy <- gsub('"from": "Gender:Method"', '"from": "ix"', legacy, fixed = TRUE)
  st <- StructuralModelTester:::model_from_json(legacy)
  expect_true("Gender:Method" %in% st$nodes$id)
  expect_false("ix" %in% st$nodes$id)
  expect_true(any(st$edges$from == "Gender:Method" | st$edges$to == "Gender:Method"))
})
