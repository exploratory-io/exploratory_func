# Helpers ------------------------------------------------------------------------------------------

# Build a fake httr response. When `path` is given the body lives on disk like httr::write_disk().
dropbox_fake_response <- function(status = 200L, body = list(), headers = list(), path = NULL) {
  json <- if (is.character(body)) body else as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))
  content <- if (is.null(path)) {
    charToRaw(json)
  } else {
    writeLines(json, path)
    structure(path, class = "path")
  }
  structure(list(status_code = status, headers = headers, content = content, url = "https://example.test"),
            class = "response")
}

# Replace dropbox_perform with a scripted sequence of handlers. Each handler receives the request
# arguments and returns a fake response. Requests are recorded in `calls`.
dropbox_script_requests <- function(handlers, env = parent.frame()) {
  state <- new.env()
  state$calls <- list()
  testthat::local_mocked_bindings(
    dropbox_perform = function(url, body = NULL, api_arg = NULL, dest = NULL, token, root_id = NULL) {
      state$calls[[length(state$calls) + 1L]] <- list(url = url, body = body, api_arg = api_arg, dest = dest, root_id = root_id)
      handler <- handlers[[min(length(state$calls), length(handlers))]]
      handler(state$calls[[length(state$calls)]])
    },
    dropbox_sleep = function(seconds) {
      state$slept <- c(state$slept, seconds)
    },
    .package = "exploratory",
    .env = env
  )
  state
}

dropbox_set_token <- function(env = parent.frame(), ...) {
  exploratory::setTokenInfo("dropbox", list(access_token = "test-access-token", ...))
  withr::defer(exploratory::setTokenInfo("dropbox", NULL), envir = env)
}

# A handler that writes `text` to the download destination, like a successful file download.
dropbox_file_handler <- function(text) {
  function(call) {
    writeLines(text, call$dest)
    dropbox_fake_response(200L, list(), path = NULL)
  }
}

error_handler <- function(status, summary, headers = list()) {
  function(call) {
    if (is.null(call$dest)) {
      dropbox_fake_response(status, list(error_summary = summary), headers)
    } else {
      dropbox_fake_response(status, list(error_summary = summary), headers, path = call$dest)
    }
  }
}

entry <- function(id, name, tag = "file", size = 10, hash = "h") {
  base <- list(`.tag` = tag, id = id, name = name,
               path_display = paste0("/", name), path_lower = paste0("/", tolower(name)))
  if (tag == "file") base <- c(base, list(size = size, server_modified = "2026-01-02T03:04:05Z", content_hash = hash))
  base
}

# Header and token ---------------------------------------------------------------------------------

test_that("Dropbox API arguments escape non-ASCII paths as ASCII JSON", {
  argument <- exploratory:::dropbox_json_ascii(list(path = "/データ/売上.csv"))
  expect_false(any(grepl("データ|売上", strsplit(argument, "", fixed = TRUE)[[1]])))
  expect_match(argument, "\\\\u30")
  expect_match(argument, "path")
  # astral plane characters are written as surrogate pairs
  expect_match(exploratory:::dropbox_json_ascii(list(path = "/\U0001F600.csv")), "\\\\ud83d\\\\ude00")
})

test_that("Dropbox token wrapper reads the server OAuth token", {
  dropbox_set_token(refresh_token = "test-refresh")
  token <- exploratory::getDropboxToken()
  expect_equal(token$access_token, "test-access-token")
  expect_equal(token$refresh_token, "test-refresh")
})

test_that("a missing Dropbox token fails fast with a marker", {
  exploratory::setTokenInfo("dropbox", NULL)
  expect_error(exploratory::getDropboxToken(), "^DROPBOX_TOKEN_MISSING")
  expect_error(exploratory::listItemsInDropbox(), "^DROPBOX_TOKEN_MISSING")
})

# Error mapping and retries ------------------------------------------------------------------------

test_that("Dropbox API errors map to DROPBOX_* markers", {
  dropbox_set_token()
  cases <- list(
    list(401L, "invalid_access_token/", "^DROPBOX_TOKEN_EXPIRED"),
    list(409L, "path/not_found/..", "^DROPBOX_FILE_NOT_FOUND"),
    list(409L, "shared_link_not_found/", "^DROPBOX_FILE_NOT_FOUND"),
    list(409L, "shared_link_access_denied/", "^DROPBOX_LINK_ACCESS_DENIED"),
    list(409L, "shared_link_is_directory/", "^DROPBOX_SHARED_LINK_PATH_REQUIRED"),
    list(409L, "path/restricted_content/", "^DROPBOX_RESTRICTED_CONTENT"),
    list(403L, "invalid_account_type/feature/", "^DROPBOX_TRANSFER_LIMIT"),
    list(400L, "something_else/", "^Dropbox API request failed 400 something_else/")
  )
  for (case in cases) {
    dropbox_script_requests(list(error_handler(case[[1]], case[[2]])))
    expect_error(exploratory::listItemsInDropbox(), case[[3]])
  }
})

test_that("429 waits for Retry-After and then succeeds", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(
    error_handler(429L, "too_many_requests/", list(`retry-after` = "7")),
    function(call) dropbox_fake_response(200L, list(entries = list(entry("id:1", "a.csv")), has_more = FALSE))
  ))
  result <- exploratory::listItemsInDropbox()
  expect_equal(result$id, "id:1")
  expect_equal(state$slept, 7)
  expect_length(state$calls, 2)
})

test_that("429 gives up after the maximum tries and caps the wait", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(error_handler(429L, "too_many_requests/", list(`retry-after` = "600"))))
  expect_error(exploratory::listItemsInDropbox(), "^DROPBOX_RATE_LIMITED")
  expect_length(state$calls, exploratory:::DROPBOX_MAX_TRIES)
  expect_true(all(state$slept == exploratory:::DROPBOX_MAX_RETRY_WAIT_SECONDS))
  expect_length(state$slept, exploratory:::DROPBOX_MAX_TRIES - 1L)
})

test_that("429 without Retry-After backs off exponentially", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(
    error_handler(429L, "too_many_requests/"),
    error_handler(429L, "too_many_requests/"),
    function(call) dropbox_fake_response(200L, list(entries = list(), has_more = FALSE))
  ))
  exploratory::listItemsInDropbox()
  expect_equal(state$slept, c(2, 4))
})

test_that("a 422 path_root error retries once with the new root namespace id", {
  dropbox_set_token(root_namespace_id = "100")
  state <- dropbox_script_requests(list(
    function(call) dropbox_fake_response(422L, list(error_summary = "invalid_root/",
                                                    error = list(root_info = list(root_namespace_id = "200")))),
    function(call) dropbox_fake_response(200L, list(entries = list(), has_more = FALSE))
  ))
  exploratory::listItemsInDropbox()
  expect_equal(vapply(state$calls, function(call) call$root_id, character(1)), c("100", "200"))
})

test_that("a 422 without a usable new root id is reported, not retried forever", {
  dropbox_set_token(root_namespace_id = "100")
  state <- dropbox_script_requests(list(error_handler(422L, "invalid_root/")))
  expect_error(exploratory::listItemsInDropbox(), "422")
  expect_length(state$calls, 1)
})

# Listing and search -------------------------------------------------------------------------------

test_that("listing follows cursors, keeps size and modified time, and lists folders first", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(
    function(call) dropbox_fake_response(200L, list(entries = list(entry("id:1", "b.csv"), entry("id:2", "Docs", "folder")),
                                                    has_more = TRUE, cursor = "c1")),
    function(call) dropbox_fake_response(200L, list(entries = list(entry("id:3", "a.csv"), list(`.tag` = "deleted", name = "x")),
                                                    has_more = FALSE, cursor = "c2"))
  ))
  result <- exploratory::listItemsInDropbox(path = "/")
  expect_equal(result$name, c("Docs", "a.csv", "b.csv"))
  expect_equal(result$size[result$name == "a.csv"], 10)
  expect_true(is.na(result$size[result$name == "Docs"]))
  expect_s3_class(result$server_modified, "POSIXct")
  expect_equal(result$content_hash[result$name == "b.csv"], "h")
  expect_equal(state$calls[[1]]$body$path, "")
  expect_equal(state$calls[[2]]$body$cursor, "c1")
})

test_that("listing stops fetching pages once n_max matching items are collected", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(
    function(call) dropbox_fake_response(200L, list(entries = list(entry("id:1", "a.csv"), entry("id:2", "b.csv")),
                                                    has_more = TRUE, cursor = "c1"))
  ))
  result <- exploratory::listItemsInDropbox(n_max = 2)
  expect_equal(nrow(result), 2)
  expect_length(state$calls, 1)
})

test_that("listing filters by extension and keeps folders only when asked", {
  dropbox_set_token()
  dropbox_script_requests(list(
    function(call) dropbox_fake_response(200L, list(entries = list(entry("id:1", "a.CSV"), entry("id:2", "b.pdf"),
                                                                   entry("id:3", "Docs", "folder")), has_more = FALSE))
  ))
  expect_equal(exploratory::listItemsInDropbox(type = c("csv"))$name, "a.CSV")
  expect_equal(exploratory::listItemsInDropbox(type = c("csv", "folder"))$name, c("Docs", "a.CSV"))
})

test_that("a page listing returns has_more and the cursor", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(
    function(call) dropbox_fake_response(200L, list(entries = list(entry("id:1", "a.csv")), has_more = TRUE, cursor = "next")),
    function(call) dropbox_fake_response(200L, list(entries = list(entry("id:2", "b.csv")), has_more = FALSE, cursor = "end"))
  ))
  first <- exploratory::listItemsInDropboxPage("/Data", limit = 1)
  expect_true(first$has_more)
  expect_equal(first$cursor, "next")
  expect_equal(state$calls[[1]]$body$path, "/Data")
  second <- exploratory::listItemsInDropboxPage(cursor = first$cursor)
  expect_false(second$has_more)
  expect_equal(second$items$id, "id:2")
  expect_equal(state$calls[[2]]$body$cursor, "next")
})

test_that("Dropbox search unwraps the real search_v2 shape, follows cursors and respects n_max", {
  dropbox_set_token()
  match_of <- function(file) list(metadata = list(`.tag` = "metadata", metadata = file))
  state <- dropbox_script_requests(list(
    function(call) dropbox_fake_response(200L, list(matches = list(match_of(entry("id-1", "one.csv")), match_of(entry("id-2", "two.csv"))),
                                                    has_more = TRUE, cursor = "cursor-1")),
    function(call) dropbox_fake_response(200L, list(matches = list(match_of(entry("id-3", "three.csv")), match_of(entry("id-4", "four.csv"))),
                                                    has_more = FALSE))
  ))
  result <- exploratory::searchItemsInDropbox("csv", n_max = 3, path = "/Reports")
  expect_equal(sort(result$id), c("id-1", "id-2", "id-3"))
  expect_length(state$calls, 2)
  expect_equal(state$calls[[2]]$body$cursor, "cursor-1")
  expect_equal(state$calls[[1]]$body$options$path, "/Reports")
})

test_that("Dropbox search treats infinite n_max as paginated retrieval and n_max 0 as empty", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(function(call) dropbox_fake_response(200L, list(matches = list(), has_more = FALSE))))
  exploratory::searchItemsInDropbox("csv", n_max = Inf)
  expect_identical(state$calls[[1]]$body$options$max_results, 1000L)
  expect_null(state$calls[[1]]$body$options$path)
  calls_before <- length(state$calls)
  expect_equal(nrow(exploratory::searchItemsInDropbox("csv", n_max = 0)), 0)
  expect_length(state$calls, calls_before)
})

# Download -----------------------------------------------------------------------------------------

test_that("download prefers the file id and sends the path in Dropbox-API-Arg", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(dropbox_file_handler("a,b")))
  path <- exploratory::downloadDataFileFromDropbox(fileId = "id:abc", filePath = "/x/a.csv", fileName = "a.csv")
  withr::defer(unlink(path))
  expect_match(path, "\\.csv$")
  expect_equal(state$calls[[1]]$api_arg$path, "id:abc")
  expect_match(state$calls[[1]]$url, "files/download$")
})

test_that("download falls back to the known path when the id is no longer found", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(error_handler(409L, "path/not_found/"), dropbox_file_handler("a,b")))
  path <- exploratory::downloadDataFileFromDropbox(fileId = "id:old", filePath = "/x/a.csv")
  withr::defer(unlink(path))
  expect_equal(vapply(state$calls, function(call) call$api_arg$path, character(1)), c("id:old", "/x/a.csv"))
  expect_true(file.exists(path))
})

test_that("download without a known path reports the missing file and leaves no temp file", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(error_handler(409L, "path/not_found/")))
  expect_error(exploratory::downloadDataFileFromDropbox(fileId = "id:old"), "^DROPBOX_FILE_NOT_FOUND")
  expect_false(file.exists(state$calls[[1]]$dest))
})

test_that("a failing path fallback does not retry again and leaves no temp file", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(error_handler(409L, "path/not_found/")))
  expect_error(exploratory::downloadDataFileFromDropbox(fileId = "id:old", filePath = "/gone.csv"),
               "^DROPBOX_FILE_NOT_FOUND")
  expect_length(state$calls, 2)
  expect_false(file.exists(state$calls[[2]]$dest))
})

test_that("download requires an id, path or shared link", {
  dropbox_set_token()
  expect_error(exploratory::downloadDataFileFromDropbox(), "^DROPBOX_FILE_NOT_FOUND")
  expect_error(exploratory::downloadDataFileFromDropbox(fileId = "", filePath = ""), "^DROPBOX_FILE_NOT_FOUND")
})

test_that("shared links use get_shared_link_file with a normalized relative path", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(dropbox_file_handler("a,b")))
  path <- exploratory::downloadDataFileFromDropbox(sharedLinkUrl = "https://www.dropbox.com/scl/fo/x", sharedLinkPath = "sub/a.csv")
  withr::defer(unlink(path))
  expect_match(state$calls[[1]]$url, "sharing/get_shared_link_file$")
  expect_equal(state$calls[[1]]$api_arg$url, "https://www.dropbox.com/scl/fo/x")
  expect_equal(state$calls[[1]]$api_arg$path, "/sub/a.csv")
})

test_that("a folder link without a relative path asks for one", {
  dropbox_set_token()
  dropbox_script_requests(list(error_handler(409L, "shared_link_is_directory/")))
  expect_error(exploratory::downloadDataFileFromDropbox(sharedLinkUrl = "https://www.dropbox.com/scl/fo/x"),
               "^DROPBOX_SHARED_LINK_PATH_REQUIRED")
})

test_that("a file link is downloaded without a path", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(dropbox_file_handler("a,b")))
  path <- exploratory::downloadDataFileFromDropbox(sharedLinkUrl = "https://www.dropbox.com/scl/fi/x/a.csv")
  withr::defer(unlink(path))
  expect_null(state$calls[[1]]$api_arg$path)
})

test_that("tam.should.cache.datafile reuses the downloaded file for the same file and type", {
  dropbox_set_token()
  withr::local_options(tam.should.cache.datafile = TRUE)
  state <- dropbox_script_requests(list(dropbox_file_handler("a,b")))
  first <- exploratory::downloadDataFileFromDropbox(fileId = "id:cache-test", type = "csv")
  withr::defer(unlink(first))
  second <- exploratory::downloadDataFileFromDropbox(fileId = "id:cache-test", type = "csv")
  expect_equal(first, second)
  expect_length(state$calls, 1)
  exploratory::downloadDataFileFromDropbox(fileId = "id:cache-test", type = "excel")
  expect_length(state$calls, 2)
})

# Readers ------------------------------------------------------------------------------------------

test_that("getCSVFileFromDropbox downloads and parses a CSV and removes the temp file", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(dropbox_file_handler("x,y\n1,a\n2,b")))
  df <- exploratory::getCSVFileFromDropbox(fileId = "id:1", fileName = "data.csv", delim = ",")
  expect_equal(nrow(df), 2)
  expect_equal(colnames(df), c("x", "y"))
  expect_false(file.exists(state$calls[[1]]$dest))
})

test_that("getCSVFilesFromDropbox merges files and adds an id column with the file name", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(
    function(call) { writeLines("x\n1", call$dest); dropbox_fake_response(200L) },
    function(call) { writeLines("x\n2", call$dest); dropbox_fake_response(200L) }
  ))
  df <- exploratory::getCSVFilesFromDropbox(fileIds = c("id:1", "id:2"), fileNames = c("one.csv", "two.csv"),
                                            filePaths = c("/one.csv", "/two.csv"), delim = ",")
  expect_equal(colnames(df), c("id", "x"))
  expect_equal(df$id, c("one.csv", "two.csv"))
  expect_equal(df$x, c("1", "2"))
  expect_equal(vapply(state$calls, function(call) call$api_arg$path, character(1)), c("id:1", "id:2"))
})

test_that("multi-file preview reads only the first file", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(dropbox_file_handler("x\n1")))
  df <- exploratory::getCSVFilesFromDropbox(fileIds = c("id:1", "id:2"), fileNames = c("one.csv", "two.csv"),
                                            forPreview = TRUE, delim = ",")
  expect_equal(df$id, "one.csv")
  expect_length(state$calls, 1)
})

test_that("multi-file import avoids a conflict with an existing id column", {
  dropbox_set_token()
  dropbox_script_requests(list(dropbox_file_handler("id,x\n7,1")))
  df <- exploratory::getCSVFilesFromDropbox(fileIds = "id:1", fileNames = "one.csv", delim = ",")
  expect_equal(ncol(df), 3)
  expect_equal(df[[1]], "one.csv")
  expect_true("id" %in% colnames(df))
})

test_that("multi-file import derives file names from paths and reads folder-link files by relative path", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(dropbox_file_handler("x\n1")))
  df <- exploratory::getCSVFilesFromDropbox(sharedLinkUrl = "https://www.dropbox.com/scl/fo/x",
                                            sharedLinkPaths = c("/a/one.csv", "/a/two.csv"), delim = ",")
  expect_equal(df$id, c("one.csv", "two.csv"))
  expect_equal(vapply(state$calls, function(call) call$api_arg$path, character(1)), c("/a/one.csv", "/a/two.csv"))
  expect_error(exploratory::getCSVFilesFromDropbox(), "^DROPBOX_FILE_NOT_FOUND")
})

test_that("searchAndGetCSVFilesFromDropbox filters by extension and keyword and merges", {
  dropbox_set_token()
  state <- dropbox_script_requests(list(
    function(call) dropbox_fake_response(200L, list(entries = list(entry("id:1", "sales_2024.csv"), entry("id:2", "sales_2025.csv"),
                                                                   entry("id:3", "other.csv"), entry("id:4", "sales.xlsx"),
                                                                   entry("id:5", "sales", "folder")), has_more = FALSE)),
    dropbox_file_handler("x\n1")
  ))
  df <- exploratory::searchAndGetCSVFilesFromDropbox(folderPath = "/Reports", searchKeyword = "SALES", delim = ",")
  expect_equal(df$id, c("sales_2024.csv", "sales_2025.csv"))
  expect_equal(state$calls[[1]]$body$path, "/Reports")
  expect_equal(state$calls[[2]]$api_arg$path, "id:1")
})

test_that("searchAndGet reports a missing folder and no matches with markers", {
  dropbox_set_token()
  dropbox_script_requests(list(error_handler(409L, "path/not_found/")))
  expect_error(exploratory::searchAndGetCSVFilesFromDropbox(folderPath = "/Nope"), "^DROPBOX_FOLDER_NOT_FOUND")
  dropbox_script_requests(list(function(call) dropbox_fake_response(200L, list(entries = list(entry("id:1", "a.csv")), has_more = FALSE))))
  expect_error(exploratory::searchAndGetCSVFilesFromDropbox(searchKeyword = "zzz"), "^DROPBOX_NO_MATCHING_FILES")
  expect_error(exploratory::searchAndGetExcelFilesFromDropbox(), "^DROPBOX_NO_MATCHING_FILES")
  expect_error(exploratory::searchAndGetParquetFilesFromDropbox(), "^DROPBOX_NO_MATCHING_FILES")
})

test_that("Excel readers list sheets and merge files", {
  skip_if_not_installed("writexl")
  dropbox_set_token()
  make_xlsx <- function(value) {
    function(call) {
      writexl::write_xlsx(list(Sheet1 = data.frame(x = value), Other = data.frame(z = 1)), call$dest)
      dropbox_fake_response(200L)
    }
  }
  dropbox_script_requests(list(make_xlsx(1)))
  expect_equal(exploratory::getExcelSheetsFromDropboxExcelFile(fileId = "id:1", fileName = "a.xlsx"), c("Sheet1", "Other"))
  dropbox_script_requests(list(make_xlsx(1), make_xlsx(2)))
  df <- exploratory::getExcelFilesFromDropbox(fileIds = c("id:1", "id:2"), fileNames = c("a.xlsx", "b.xlsx"))
  expect_equal(df$id, c("a.xlsx", "b.xlsx"))
  expect_equal(as.character(df$x), c("1", "2"))
})

test_that("Parquet readers merge files", {
  skip_if_not_installed("arrow")
  dropbox_set_token()
  make_parquet <- function(value) {
    function(call) {
      arrow::write_parquet(data.frame(x = value), call$dest)
      dropbox_fake_response(200L)
    }
  }
  dropbox_script_requests(list(make_parquet(1), make_parquet(2)))
  df <- exploratory::getParquetFilesFromDropbox(fileIds = c("id:1", "id:2"), fileNames = c("a.parquet", "b.parquet"))
  expect_equal(df$id, c("a.parquet", "b.parquet"))
  expect_equal(df$x, c(1, 2))
})

test_that("readTextFileFromDropbox decodes the first lines with the given encoding", {
  dropbox_set_token()
  text <- c("名前,値", "売上,1", "費用,2")
  dropbox_script_requests(list(function(call) {
    writeBin(iconv(paste0(paste(text, collapse = "\n"), "\n"), "UTF-8", "CP932", toRaw = TRUE)[[1]], call$dest)
    dropbox_fake_response(200L)
  }))
  lines <- exploratory::readTextFileFromDropbox(fileId = "id:1", firstNrow = 2, encoding = "CP932")
  expect_equal(lines, text[1:2])
})

test_that("guessFileEncodingForDropboxFile returns readr's encoding guess for the downloaded file", {
  dropbox_set_token()
  body <- paste(rep("名前,売上,費用,地域,担当者", 40), collapse = "\n")
  dropbox_script_requests(list(function(call) {
    writeLines(body, call$dest, useBytes = TRUE)
    dropbox_fake_response(200L)
  }))
  guessed <- exploratory::guessFileEncodingForDropboxFile(fileId = "id:1")
  expect_equal(colnames(guessed), c("encoding", "confidence"))
  expect_equal(guessed$encoding[[1]], "UTF-8")
})

test_that("account details return the root namespace id", {
  dropbox_set_token()
  dropbox_script_requests(list(function(call) {
    dropbox_fake_response(200L, list(account_id = "dbid:1", name = list(display_name = "Taro"), email = "t@example.com",
                                     root_info = list(root_namespace_id = "200", home_namespace_id = "100")))
  }))
  details <- exploratory::getDropboxAccountDetails()
  expect_equal(details$root_namespace_id, "200")
  expect_equal(details$name, "Taro")
})

test_that("error messages never include the access token", {
  dropbox_set_token()
  dropbox_script_requests(list(error_handler(400L, "bad_request/")))
  err <- tryCatch(exploratory::listItemsInDropbox(), error = function(e) conditionMessage(e))
  expect_false(grepl("test-access-token", err, fixed = TRUE))
})
