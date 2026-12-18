context("tools/select_tests.R picks the tests a PR can affect")

# Run the CI test selector on a fake changed-file list and return the test files it prints.
select_for <- function(changed) {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
  skip_if_not(file.exists(file.path(root, "tools", "select_tests.R")) && dir.exists(file.path(root, "R")))
  f <- tempfile()
  writeLines(changed, f)
  old <- setwd(root)
  on.exit(setwd(old), add = TRUE)
  system2(file.path(R.home("bin"), "Rscript"), c("tools/select_tests.R", "--changed-from", f), stdout = TRUE, stderr = FALSE)
}

test_that("a docs-only change selects no test", {
  expect_equal(length(select_for(c("README.md", "docs/foo.md", ".github/PULL_REQUEST_TEMPLATE.md"))), 0)
})

test_that("a file that every test depends on selects all tests", {
  all_tests <- sort(list.files(".", pattern = "^test.*\\.R$"))
  expect_equal(sort(select_for("DESCRIPTION")), all_tests)
  expect_equal(sort(select_for("tests/testthat/helper-split.R")), all_tests)
})

test_that("an unclassified file fails safe to all tests", {
  expect_equal(length(select_for("some/new/dir/file.txt")), length(list.files(".", pattern = "^test.*\\.R$")))
})

test_that("a change to a model builder selects its tests and not the whole suite", {
  selected <- select_for("R/arima.R")
  expect_true(all(c("test_arima_1.R", "test_arima_2.R") %in% selected))
  expect_lt(length(selected), 20)
})

test_that("a changed test file selects itself", {
  expect_true("test_select_tests.R" %in% select_for("tests/testthat/test_select_tests.R"))
})
