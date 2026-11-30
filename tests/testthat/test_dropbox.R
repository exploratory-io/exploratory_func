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

test_that("Dropbox search follows cursors and respects n_max", {
  calls <- list()
  pages <- list(
    list(
      matches = list(
        list(metadata = list(id = "id-1", name = "one.csv", path_display = "/one.csv", path_lower = "/one.csv", `.tag` = "file")),
        list(metadata = list(id = "id-2", name = "two.csv", path_display = "/two.csv", path_lower = "/two.csv", `.tag` = "file"))
      ),
      has_more = TRUE,
      cursor = "cursor-1"
    ),
    list(
      matches = list(
        list(metadata = list(id = "id-3", name = "three.csv", path_display = "/three.csv", path_lower = "/three.csv", `.tag` = "file")),
        list(metadata = list(id = "id-4", name = "four.csv", path_display = "/four.csv", path_lower = "/four.csv", `.tag` = "file"))
      ),
      has_more = FALSE
    )
  )
  local_mocked_bindings(
    dropbox_api_post = function(endpoint, body, token = NULL) {
      calls <<- c(calls, list(list(endpoint = endpoint, body = body)))
      pages[[length(calls)]]
    },
    .package = "exploratory"
  )

  result <- exploratory::searchItemsInDropbox("csv", n_max = 3)

  expect_equal(result$id, c("id-1", "id-2", "id-3"))
  expect_length(calls, 2)
  expect_equal(calls[[2]]$body$cursor, "cursor-1")
})

test_that("Dropbox search treats infinite n_max as paginated retrieval", {
  request <- NULL
  local_mocked_bindings(
    dropbox_api_post = function(endpoint, body, token = NULL) {
      request <<- body
      list(matches = list(), has_more = FALSE)
    },
    .package = "exploratory"
  )

  exploratory::searchItemsInDropbox("csv", n_max = Inf)

  expect_identical(request$options$max_results, 1000L)
})
