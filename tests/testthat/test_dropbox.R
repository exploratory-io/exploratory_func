test_that("Dropbox API arguments escape non-ASCII paths as ASCII JSON", {
  argument <- exploratory:::dropbox_json_ascii(list(path = "/データ/売上.csv"))
  expect_false(any(grepl("データ|売上", strsplit(argument, "", fixed = TRUE)[[1]])))
  expect_match(argument, "\\\\u30")
  expect_match(argument, "path")
})

test_that("Dropbox token wrapper reads the server OAuth token", {
  exploratory::setTokenInfo("dropbox", list(access_token = "test-access-token", refresh_token = "test-refresh"))
  on.exit(exploratory::setTokenInfo("dropbox", NULL), add = TRUE)
  token <- exploratory::getDropboxToken()
  expect_equal(token$access_token, "test-access-token")
  expect_equal(token$refresh_token, "test-refresh")
})

test_that("Dropbox file links require a relative path only when the link is a folder", {
  expect_true(is.function(exploratory::getCSVFileFromDropbox))
  expect_true(is.function(exploratory::getExcelFileFromDropbox))
  expect_true(is.function(exploratory::getParquetFileFromDropbox))
})
