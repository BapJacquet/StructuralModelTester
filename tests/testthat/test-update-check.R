test_that("smt_parse_github_slug handles https and ssh remotes", {
  expect_equal(
    StructuralModelTester:::smt_parse_github_slug(
      "https://github.com/BapJacquet/StructuralModelTester.git"
    ),
    "BapJacquet/StructuralModelTester"
  )
  expect_equal(
    StructuralModelTester:::smt_parse_github_slug(
      "git@github.com:BapJacquet/StructuralModelTester.git"
    ),
    "BapJacquet/StructuralModelTester"
  )
  expect_true(is.na(StructuralModelTester:::smt_parse_github_slug("not-a-url")))
})

test_that("smt_version_is_newer compares package versions", {
  expect_true(StructuralModelTester:::smt_version_is_newer("0.2.4", "0.2.3"))
  expect_false(StructuralModelTester:::smt_version_is_newer("0.2.3", "0.2.3"))
  expect_false(StructuralModelTester:::smt_version_is_newer("0.2.2", "0.2.3"))
  expect_false(StructuralModelTester:::smt_version_is_newer(NA, "0.2.3"))
})

test_that("smt_update_check returns a structured list from the local clone", {
  root <- tryCatch(
    StructuralModelTester:::smt_find_pkg_root(),
    error = function(e) ""
  )
  skip_if_not(nzchar(root) && dir.exists(file.path(root, ".git")))

  info <- StructuralModelTester:::smt_update_check(
    timeout_sec = 12,
    root = root,
    local_version = "0.0.0.9000"
  )
  expect_type(info, "list")
  expect_true("update_available" %in% names(info))
  expect_true("message" %in% names(info))
  expect_true(is.logical(info$update_available))
  # Local 0.0.0.9000 should be older than anything on main, or at least
  # git-behind / version fields should be populated when online.
  expect_true(nzchar(info$message))
})

test_that("smt_apply_update refuses when no update is available", {
  res <- StructuralModelTester:::smt_apply_update(
    list(update_available = FALSE, message = "Up to date.")
  )
  expect_false(isTRUE(res$ok))
  expect_match(res$message, "No update", ignore.case = TRUE)
})

test_that("smt_update_confirm_modal mentions unsaved project", {
  info <- list(
    update_available = TRUE,
    local_version = "0.2.0",
    remote_version = "0.2.12",
    behind = 3L,
    message = "behind",
    repo = "BapJacquet/StructuralModelTester"
  )
  m <- StructuralModelTester:::smt_update_confirm_modal(info)
  expect_s3_class(m, "shiny.tag")
  html <- as.character(m)
  expect_match(html, "unsaved project", ignore.case = TRUE)
  expect_match(html, "smt_update_confirm", fixed = TRUE)
})

test_that("smt_github_install_backend prefers remotes then devtools", {
  b <- StructuralModelTester:::smt_github_install_backend()
  # At least one of remotes/devtools should be available in this test env
  # (devtools is a Suggests; remotes preferred when both present).
  expect_true(b %in% c("remotes", "devtools") || is.na(b))
  if (requireNamespace("remotes", quietly = TRUE)) {
    expect_identical(b, "remotes")
  } else if (requireNamespace("devtools", quietly = TRUE)) {
    expect_identical(b, "devtools")
  }
})
