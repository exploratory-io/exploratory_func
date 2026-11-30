# Dropbox file data source helpers.
# The Desktop/server OAuth flow stores a refreshed token with setTokenInfo("dropbox").
# Error markers (stop() messages starting with DROPBOX_*) are matched by Desktop, see
# docs/plans/design/13100_spec.md in the tam repo.

DROPBOX_API_URL <- "https://api.dropboxapi.com/2"
DROPBOX_CONTENT_URL <- "https://content.dropboxapi.com/2"
DROPBOX_MAX_TRIES <- 5L
DROPBOX_MAX_RETRY_WAIT_SECONDS <- 60
DROPBOX_LIST_PAGE_LIMIT <- 2000L
DROPBOX_SEARCH_PAGE_LIMIT <- 1000L

# Extensions that Drive-style pickers offer for each reader type.
DROPBOX_CSV_TYPES <- c("csv", "tsv", "txt")
DROPBOX_EXCEL_TYPES <- c("xls", "xlsx", "xlsm")
DROPBOX_PARQUET_TYPES <- c("parquet")

#' Encode a value as JSON with every non-ASCII character escaped as \\uXXXX.
#' Dropbox requires this for the Dropbox-API-Arg and Dropbox-API-Path-Root headers.
#' @param value Any value jsonlite can serialize.
#' @return A length-one character vector of ASCII-only JSON.
#' @noRd
dropbox_json_ascii <- function(value) {
  json <- jsonlite::toJSON(value, auto_unbox = TRUE, null = "null")
  chars <- strsplit(enc2utf8(as.character(json)), "", fixed = TRUE)[[1]]
  paste(vapply(chars, function(char) {
    codepoint <- utf8ToInt(char)
    if (length(codepoint) == 1L && codepoint > 127L) {
      if (codepoint <= 0xffff) {
        sprintf("\\u%04x", codepoint)
      } else {
        codepoint <- codepoint - 0x10000
        sprintf("\\u%04x\\u%04x", 0xd800 + (codepoint %/% 0x400), 0xdc00 + (codepoint %% 0x400))
      }
    } else {
      char
    }
  }, character(1)), collapse = "")
}

#' Return the OAuth token pushed by Desktop/server, or stop fast when it is missing.
#' @noRd
dropbox_token_info <- function() {
  token <- getTokenInfo("dropbox")
  if (is.null(token) || is.null(token$access_token) || !nzchar(token$access_token)) {
    stop("DROPBOX_TOKEN_MISSING :: Dropbox OAuth token is not set. Please authorize Dropbox again.", call. = FALSE)
  }
  token
}

#' Get the current Dropbox OAuth token.
#' @param tokenFileId Reserved for plugin compatibility.
#' @param useCache Reserved for plugin compatibility.
#' @return A token object containing the server-provided access token and metadata.
#' @export
getDropboxToken <- function(tokenFileId = "", useCache = TRUE) {
  dropbox_token_info()
}

#' Build the httr headers for one Dropbox request.
#' @param token Token object from dropbox_token_info().
#' @param api_arg Optional list sent as the Dropbox-API-Arg header (content endpoints).
#' @param root_id Optional root namespace id for the Dropbox-API-Path-Root header.
#' @noRd
dropbox_headers <- function(token, api_arg = NULL, root_id = NULL) {
  headers <- list(Authorization = paste("Bearer", token$access_token))
  if (!is.null(root_id) && nzchar(root_id)) {
    headers$`Dropbox-API-Path-Root` <- dropbox_json_ascii(list(".tag" = "root", root = root_id))
  }
  if (!is.null(api_arg)) {
    headers$`Dropbox-API-Arg` <- dropbox_json_ascii(api_arg)
  }
  do.call(httr::add_headers, headers)
}

#' Seconds to sleep between retries. Wrapped so tests can replace it.
#' @noRd
dropbox_sleep <- function(seconds) {
  Sys.sleep(seconds)
}

#' Send one HTTP request to Dropbox. Wrapped so tests can replace it.
#' @param url Endpoint URL.
#' @param body Optional list sent as the JSON body (RPC endpoints).
#' @param api_arg Optional list sent as Dropbox-API-Arg (content endpoints).
#' @param dest Optional file path the response body is written to (downloads).
#' @param token Token object.
#' @param root_id Root namespace id for Dropbox-API-Path-Root, or NULL.
#' @noRd
dropbox_perform <- function(url, body = NULL, api_arg = NULL, dest = NULL, token, root_id = NULL) {
  args <- list(url, dropbox_headers(token, api_arg, root_id))
  if (!is.null(body)) {
    args <- c(args, list(httr::content_type_json(), body = jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")))
  }
  if (!is.null(dest)) {
    args <- c(args, list(httr::write_disk(dest, overwrite = TRUE)))
  }
  do.call(httr::POST, args)
}

#' Read a response body as UTF-8 text, also when it was written to disk by write_disk().
#' @noRd
dropbox_response_text <- function(response) {
  content <- response$content
  raw <- if (inherits(content, "path")) {
    if (file.exists(content)) readBin(content, "raw", file.info(content)$size) else raw(0)
  } else if (is.raw(content)) {
    content
  } else {
    raw(0)
  }
  text <- rawToChar(raw)
  Encoding(text) <- "UTF-8"
  text
}

dropbox_response_json <- function(response) {
  tryCatch(jsonlite::fromJSON(dropbox_response_text(response), simplifyVector = FALSE),
           error = function(e) NULL)
}

#' Seconds to wait after a 429, from Retry-After or exponential backoff, capped.
#' @noRd
dropbox_retry_wait <- function(response, attempt) {
  retry_after <- suppressWarnings(as.numeric(httr::headers(response)[["retry-after"]]))
  wait <- if (length(retry_after) == 1L && !is.na(retry_after)) retry_after else 2^attempt
  min(DROPBOX_MAX_RETRY_WAIT_SECONDS, max(0, wait))
}

#' New root namespace id from a 422 path_root error body, or NULL when not present.
#' The exact body shape comes from Dropbox's PathRootError docs: error.root_info.root_namespace_id.
#' @noRd
dropbox_new_root_id <- function(response) {
  json <- dropbox_response_json(response)
  root_id <- tryCatch(json$error$root_info$root_namespace_id, error = function(e) NULL)
  if (is.character(root_id) && length(root_id) == 1L && nzchar(root_id)) root_id else NULL
}

#' Stop with a DROPBOX_* marker for a failed response. Removes the partial download first.
#' @noRd
dropbox_error <- function(response, dest = NULL, default_message = "Dropbox API request failed") {
  status <- httr::status_code(response)
  json <- dropbox_response_json(response)
  summary <- tryCatch(as.character(json$error_summary %||% ""), error = function(e) "")
  if (length(summary) != 1L) summary <- ""
  if (!is.null(dest)) unlink(dest)
  starts <- function(prefix) startsWith(summary, prefix)
  if (status == 401L) {
    stop("DROPBOX_TOKEN_EXPIRED :: Dropbox authorization has expired or was revoked.", call. = FALSE)
  }
  if (starts("shared_link_is_directory")) {
    stop("DROPBOX_SHARED_LINK_PATH_REQUIRED :: A folder link requires the relative path of the file to import.", call. = FALSE)
  }
  if (starts("shared_link_access_denied")) {
    stop("DROPBOX_LINK_ACCESS_DENIED :: The Dropbox link is password protected or you do not have access to it. Password protected links are not supported.", call. = FALSE)
  }
  if (starts("shared_link_not_found") || starts("path/not_found") || starts("path/lookup/not_found") ||
      starts("not_found") || starts("from_lookup/not_found") || status == 404L) {
    stop("DROPBOX_FILE_NOT_FOUND :: The Dropbox file or folder was not found.", call. = FALSE)
  }
  if (starts("path/restricted_content") || starts("restricted_content")) {
    stop("DROPBOX_RESTRICTED_CONTENT :: Dropbox blocked access to this file.", call. = FALSE)
  }
  if (status == 403L && starts("invalid_account_type")) {
    stop("DROPBOX_TRANSFER_LIMIT :: The Dropbox plan's data transfer limit was reached.", call. = FALSE)
  }
  if (status == 429L) {
    stop("DROPBOX_RATE_LIMITED :: Dropbox is rate limiting requests. Please retry later.", call. = FALSE)
  }
  stop(paste(default_message, status, summary, sep = " "), call. = FALSE)
}

#' Send a Dropbox request with the shared retry rules.
#'
#' - 2xx: returns the response.
#' - 429: waits Retry-After (or exponential backoff, capped) and retries up to DROPBOX_MAX_TRIES times.
#' - 422 with a new root namespace id: retries once with that root id (the root changes when a user joins or leaves a team).
#' - anything else: stops with a DROPBOX_* marker.
#' @noRd
dropbox_http <- function(url, body = NULL, api_arg = NULL, dest = NULL, token = dropbox_token_info(),
                         max_tries = DROPBOX_MAX_TRIES) {
  root_id <- token$root_namespace_id
  root_retried <- FALSE
  attempt <- 0L
  repeat {
    attempt <- attempt + 1L
    response <- dropbox_perform(url, body = body, api_arg = api_arg, dest = dest, token = token, root_id = root_id)
    status <- httr::status_code(response)
    if (status >= 200L && status < 300L) {
      return(response)
    }
    if (status == 429L && attempt < max_tries) {
      dropbox_sleep(dropbox_retry_wait(response, attempt))
      next
    }
    if (status == 422L && !root_retried) {
      new_root_id <- dropbox_new_root_id(response)
      if (!is.null(new_root_id) && !identical(new_root_id, root_id)) {
        root_id <- new_root_id
        root_retried <- TRUE
        next
      }
    }
    dropbox_error(response, dest = dest)
  }
}

dropbox_api_post <- function(endpoint, body, token = dropbox_token_info()) {
  response <- dropbox_http(endpoint, body = body, token = token)
  dropbox_response_json(response) %||% list()
}

dropbox_list_page <- function(path = "", recursive = FALSE, limit = DROPBOX_LIST_PAGE_LIMIT, token = dropbox_token_info()) {
  dropbox_api_post(paste0(DROPBOX_API_URL, "/files/list_folder"), list(
    path = dropbox_folder_path(path),
    recursive = recursive,
    include_deleted = FALSE,
    include_media_info = FALSE,
    limit = as.integer(min(max(limit, 1L), DROPBOX_LIST_PAGE_LIMIT))
  ), token)
}

dropbox_list_continue <- function(cursor, token = dropbox_token_info()) {
  dropbox_api_post(paste0(DROPBOX_API_URL, "/files/list_folder/continue"), list(cursor = cursor), token)
}

#' Dropbox uses "" for the root folder; accept "/" and NULL too.
#' @noRd
dropbox_folder_path <- function(path) {
  if (is.null(path) || length(path) == 0L || is.na(path) || identical(path, "/")) "" else path
}

#' Unwrap a search_v2 match (MetadataV2 with .tag "metadata") or return a list_folder entry as is.
#' @noRd
dropbox_unwrap_metadata <- function(entry) {
  if (identical(entry[[".tag"]], "metadata") && !is.null(entry$metadata)) entry$metadata else entry
}

#' Turn Dropbox metadata entries into a data frame.
#' size is NA for folders, content_hash is "" for folders, server_modified is POSIXct (UTC).
#' @noRd
dropbox_entries_frame <- function(entries) {
  metas <- lapply(entries, dropbox_unwrap_metadata)
  text <- function(field) vapply(metas, function(m) as.character(m[[field]] %||% ""), character(1))
  modified <- as.POSIXct(text("server_modified"), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  data.frame(
    id = text("id"),
    name = text("name"),
    path_display = text("path_display"),
    path_lower = text("path_lower"),
    tag = text(".tag"),
    size = vapply(metas, function(m) as.numeric(m[["size"]] %||% NA_real_), numeric(1)),
    server_modified = modified,
    content_hash = text("content_hash"),
    stringsAsFactors = FALSE
  )
}

#' Keep files/folders only, optionally filter by extension ("folder" keeps folders).
#' With sort = TRUE folders come first, then names. Search results keep Dropbox's relevance order.
#' @noRd
dropbox_filter_items <- function(items, type = NULL, sort = TRUE) {
  items <- items[items$tag %in% c("file", "folder"), , drop = FALSE]
  if (!is.null(type)) {
    type <- tolower(type)
    extension <- tolower(tools::file_ext(items$name))
    keep <- (items$tag == "folder" & "folder" %in% type) | (items$tag == "file" & extension %in% type)
    items <- items[keep, , drop = FALSE]
  }
  if (!sort) return(items)
  items[order(items$tag != "folder", tolower(items$name)), , drop = FALSE]
}

#' List files and folders in a Dropbox folder.
#'
#' Pages are fetched until n_max items match, so a huge folder is not read in full.
#' @param path Dropbox folder path, or empty string for the root.
#' @param recursive Whether to include descendants.
#' @param n_max Maximum number of returned entries.
#' @param type Optional extensions to keep (e.g. c("csv", "xlsx")); "folder" keeps folders.
#' @return A data frame with id, name, path_display, path_lower, tag, size, server_modified, content_hash.
#' @export
listItemsInDropbox <- function(path = "", recursive = FALSE, n_max = 5000, type = NULL) {
  token <- dropbox_token_info()
  page <- dropbox_list_page(path, recursive, limit = min(n_max, DROPBOX_LIST_PAGE_LIMIT), token = token)
  result <- dropbox_filter_items(dropbox_entries_frame(page$entries %||% list()), type)
  while (isTRUE(page$has_more) && nrow(result) < n_max) {
    page <- dropbox_list_continue(page$cursor, token)
    more <- dropbox_filter_items(dropbox_entries_frame(page$entries %||% list()), type)
    result <- rbind(result, more)
  }
  result <- dropbox_filter_items(result, NULL)
  utils::head(result, n_max)
}

#' List one page of a Dropbox folder, for "Load more" in the file list dialog.
#' @param path Dropbox folder path (ignored when cursor is given).
#' @param cursor Cursor from a previous page, or NULL for the first page.
#' @param limit Maximum entries in the page.
#' @param type Optional extensions to keep; "folder" keeps folders.
#' @return A list with items (data frame as in listItemsInDropbox), has_more and cursor.
#' @export
listItemsInDropboxPage <- function(path = "", cursor = NULL, limit = 500, type = NULL) {
  page <- if (is.null(cursor) || !nzchar(cursor)) {
    dropbox_list_page(path, FALSE, limit = limit)
  } else {
    dropbox_list_continue(cursor)
  }
  list(
    items = dropbox_filter_items(dropbox_entries_frame(page$entries %||% list()), type),
    has_more = isTRUE(page$has_more),
    cursor = as.character(page$cursor %||% "")
  )
}

#' Current Dropbox account details, including the root namespace id used for team folders.
#' @export
getDropboxAccountDetails <- function() {
  account <- dropbox_http(paste0(DROPBOX_API_URL, "/users/get_current_account"), body = NULL)
  json <- dropbox_response_json(account) %||% list()
  list(
    account_id = as.character(json$account_id %||% ""),
    name = as.character(json$name$display_name %||% ""),
    email = as.character(json$email %||% ""),
    root_namespace_id = as.character(json$root_info$root_namespace_id %||% ""),
    home_namespace_id = as.character(json$root_info$home_namespace_id %||% "")
  )
}

#' Search Dropbox file names.
#' @param searchKeyword Search text passed to Dropbox search_v2.
#' @param n_max Maximum number of returned entries.
#' @param path Optional folder to search in; the whole Dropbox when empty.
#' @param type Optional extensions to keep; "folder" keeps folders.
#' @return A data frame with id, name, path_display, path_lower, tag, size, server_modified, content_hash.
#' @export
searchItemsInDropbox <- function(searchKeyword = "", n_max = 5000, path = NULL, type = NULL) {
  if (!nzchar(searchKeyword)) stop("searchKeyword must not be empty.", call. = FALSE)
  if (length(n_max) != 1L || is.na(n_max) || n_max < 0) {
    stop("n_max must be a non-negative number.", call. = FALSE)
  }
  if (n_max == 0) {
    return(dropbox_entries_frame(list())[0, , drop = FALSE])
  }
  max_results <- if (is.infinite(n_max)) {
    DROPBOX_SEARCH_PAGE_LIMIT
  } else {
    max(1L, min(as.integer(n_max), DROPBOX_SEARCH_PAGE_LIMIT))
  }
  options <- list(max_results = max_results, file_status = "active")
  scope <- dropbox_folder_path(path)
  if (nzchar(scope)) options$path <- scope
  result <- dropbox_api_post(paste0(DROPBOX_API_URL, "/files/search_v2"), list(
    query = searchKeyword,
    options = options
  ))
  entries <- lapply(result$matches %||% list(), function(match) match$metadata)
  while (isTRUE(result$has_more) && length(entries) < n_max) {
    result <- dropbox_api_post(
      paste0(DROPBOX_API_URL, "/files/search/continue_v2"),
      list(cursor = result$cursor)
    )
    entries <- c(entries, lapply(result$matches %||% list(), function(match) match$metadata))
  }
  items <- dropbox_filter_items(dropbox_entries_frame(entries), type, sort = FALSE)
  utils::head(items, n_max)
}

# ---- Download ---------------------------------------------------------------------------------

#' Normalize the identifiers of one file into a list(kind, id, path, url, link_path).
#' Shared link wins over id, id wins over path. Empty strings count as missing.
#' @noRd
dropbox_target <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL, sharedLinkPath = NULL) {
  present <- function(x) !is.null(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  if (present(sharedLinkUrl)) {
    link_path <- if (present(sharedLinkPath)) {
      if (startsWith(sharedLinkPath, "/")) sharedLinkPath else paste0("/", sharedLinkPath)
    } else {
      NULL
    }
    return(list(kind = "link", url = sharedLinkUrl, link_path = link_path, id = NULL, path = NULL))
  }
  if (present(fileId)) {
    return(list(kind = "id", id = fileId, path = if (present(filePath)) filePath else NULL, url = NULL, link_path = NULL))
  }
  if (present(filePath)) {
    return(list(kind = "path", id = NULL, path = filePath, url = NULL, link_path = NULL))
  }
  stop("DROPBOX_FILE_NOT_FOUND :: A Dropbox file id, path or shared link is required.", call. = FALSE)
}

dropbox_download_to <- function(target, dest) {
  if (target$kind == "link") {
    argument <- list(url = target$url)
    if (!is.null(target$link_path)) argument$path <- target$link_path
    endpoint <- paste0(DROPBOX_CONTENT_URL, "/sharing/get_shared_link_file")
  } else {
    argument <- list(path = if (target$kind == "id") target$id else target$path)
    endpoint <- paste0(DROPBOX_CONTENT_URL, "/files/download")
  }
  dropbox_http(endpoint, api_arg = argument, dest = dest)
  dest
}

dropbox_file_extension <- function(fileName, type) {
  extension <- if (is.null(fileName) || is.na(fileName)) "" else tools::file_ext(fileName)
  if (nzchar(extension)) return(extension)
  switch(type, csv = "csv", excel = "xlsx", parquet = "parquet", "dat")
}

dropbox_should_cache <- function() {
  isTRUE(getOption("tam.should.cache.datafile"))
}

dropbox_cache_key <- function(target, type) {
  parts <- c(target$kind, target$id, target$path, target$url, target$link_path, type)
  digest::digest(paste(parts, collapse = "|"), "md5", serialize = FALSE)
}

#' Download a Dropbox file to a temporary path.
#'
#' The file is addressed by shared link, else by id (falling back to the known path when the id is
#' no longer found, e.g. the file was deleted and uploaded again), else by path. With the
#' tam.should.cache.datafile option the temporary file is reused for the same file and type.
#' @param fileId Dropbox file id ("id:...").
#' @param filePath Known Dropbox path, used when fileId is missing or no longer found.
#' @param sharedLinkUrl Dropbox shared link URL.
#' @param sharedLinkPath Path relative to a folder shared link.
#' @param fileName File name, used for the temporary file extension.
#' @param type One of csv, excel, parquet; picks the extension when fileName has none.
#' @return Path of the downloaded temporary file.
#' @export
downloadDataFileFromDropbox <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL,
                                        sharedLinkPath = NULL, fileName = NULL, type = "csv") {
  target <- dropbox_target(fileId, filePath, sharedLinkUrl, sharedLinkPath)
  key <- dropbox_cache_key(target, type)
  if (dropbox_should_cache()) {
    cached <- getDownloadedFilePath(key)
    if (!is.null(cached) && file.exists(cached)) return(cached)
  }
  # Rserve on Linux may not have created tempdir() yet.
  dir.create(tempdir(), showWarnings = FALSE)
  tmp <- tempfile(fileext = paste0(".", dropbox_file_extension(fileName, type)))
  tryCatch(
    dropbox_download_to(target, tmp),
    error = function(e) {
      can_fall_back <- target$kind == "id" && !is.null(target$path) &&
        startsWith(conditionMessage(e), "DROPBOX_FILE_NOT_FOUND")
      if (!can_fall_back) stop(e)
      dropbox_download_to(dropbox_target(filePath = target$path), tmp)
    }
  )
  if (dropbox_should_cache()) setDownloadedFilePath(key, tmp)
  tmp
}

#' Download, run reader(path), and delete the temporary file unless caching keeps it.
#' @noRd
dropbox_with_file <- function(reader, fileId, filePath, sharedLinkUrl, sharedLinkPath, fileName, type) {
  path <- downloadDataFileFromDropbox(fileId = fileId, filePath = filePath, sharedLinkUrl = sharedLinkUrl,
                                      sharedLinkPath = sharedLinkPath, fileName = fileName, type = type)
  if (!dropbox_should_cache()) on.exit(unlink(path), add = TRUE)
  reader(path)
}

# ---- Single file readers ----------------------------------------------------------------------

#' Import one CSV file from Dropbox.
#' @export
getCSVFileFromDropbox <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL, sharedLinkPath = NULL,
                                  fileName = NULL, delim = NULL, quote = '"',
                                  escape_backslash = FALSE, escape_double = TRUE,
                                  col_names = TRUE, col_types = NULL,
                                  locale = readr::default_locale(),
                                  na = c("", "NA"), quoted_na = TRUE,
                                  comment = "", trim_ws = FALSE,
                                  skip = 0, n_max = Inf, guess_max = min(1000, n_max),
                                  progress = interactive()) {
  dropbox_with_file(function(path) {
    exploratory::read_delim_file(path, delim = delim, quote = quote,
                                 escape_backslash = escape_backslash, escape_double = escape_double,
                                 col_names = col_names, col_types = col_types, locale = locale,
                                 na = na, quoted_na = quoted_na, comment = comment, trim_ws = trim_ws,
                                 skip = skip, n_max = n_max, guess_max = guess_max, progress = progress)
  }, fileId, filePath, sharedLinkUrl, sharedLinkPath, fileName, "csv")
}

#' Import one Excel file from Dropbox.
#' @export
getExcelFileFromDropbox <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL, sharedLinkPath = NULL,
                                    fileName = NULL, sheet = 1, col_names = TRUE, col_types = NULL, na = "",
                                    skip = 0, trim_ws = TRUE, n_max = Inf, use_readxl = NULL, detectDates = FALSE,
                                    skipEmptyRows = FALSE, skipEmptyCols = FALSE, check.names = FALSE,
                                    tzone = NULL, convertDataTypeToChar = FALSE, ...) {
  dropbox_with_file(function(path) {
    exploratory::read_excel_file(path = path, sheet = sheet, col_names = col_names, col_types = col_types,
                                 na = na, skip = skip, trim_ws = trim_ws, n_max = n_max, use_readxl = use_readxl,
                                 detectDates = detectDates, skipEmptyRows = skipEmptyRows,
                                 skipEmptyCols = skipEmptyCols, check.names = FALSE, tzone = tzone,
                                 convertDataTypeToChar = convertDataTypeToChar, ...)
  }, fileId, filePath, sharedLinkUrl, sharedLinkPath, fileName, "excel")
}

#' Import one Parquet file from Dropbox.
#' @export
getParquetFileFromDropbox <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL, sharedLinkPath = NULL,
                                      fileName = NULL, col_select = NULL, skip_nul = FALSE) {
  dropbox_with_file(function(path) {
    exploratory::read_parquet_file(path, col_select = col_select, skip_nul = skip_nul)
  }, fileId, filePath, sharedLinkUrl, sharedLinkPath, fileName, "parquet")
}

#' Wrapper for readxl::excel_sheets to support Dropbox Excel files.
#' @export
getExcelSheetsFromDropboxExcelFile <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL,
                                               sharedLinkPath = NULL, fileName = NULL) {
  dropbox_with_file(readxl::excel_sheets, fileId, filePath, sharedLinkUrl, sharedLinkPath, fileName, "excel")
}

#' Read the first lines of a Dropbox text file with the given encoding.
#'
#' Used by the import dialog to preview how a CSV decodes with a chosen encoding.
#' @param firstNrow Number of lines to read.
#' @param encoding Encoding name, e.g. "UTF-8" or "CP932".
#' @return A character vector of lines.
#' @export
readTextFileFromDropbox <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL, sharedLinkPath = NULL,
                                    fileName = NULL, firstNrow = 10, encoding = "UTF-8") {
  loc <- readr::locale(encoding = encoding)
  dropbox_with_file(function(path) {
    readr::read_lines(path, n_max = firstNrow, locale = loc)
  }, fileId, filePath, sharedLinkUrl, sharedLinkPath, fileName, "csv")
}

#' Wrapper for readr::guess_encoding to support Dropbox CSV files.
#' @export
guessFileEncodingForDropboxFile <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL,
                                            sharedLinkPath = NULL, fileName = NULL, n_max = 1e4, threshold = 0.20) {
  dropbox_with_file(function(path) {
    readr::guess_encoding(path, n_max, threshold)
  }, fileId, filePath, sharedLinkUrl, sharedLinkPath, fileName, "csv")
}

# ---- Multiple files (same structure, merged) --------------------------------------------------

#' Read several Dropbox files with the single-file reader and bind them, adding an id column
#' that holds the file name (named like Google Drive's: "id", or a non-conflicting variant).
#'
#' Files are identified by fileIds and/or filePaths (parallel vectors), or by sharedLinkPaths
#' relative to one folder sharedLinkUrl.
#' @noRd
dropbox_merge_files <- function(reader, fileIds, fileNames, filePaths, sharedLinkUrl, sharedLinkPaths,
                                forPreview, reader_args) {
  count <- max(length(fileIds), length(filePaths), length(sharedLinkPaths))
  if (count == 0L) {
    stop("DROPBOX_FILE_NOT_FOUND :: No Dropbox files were specified.", call. = FALSE)
  }
  if (length(fileNames) != count) {
    source <- if (length(filePaths) == count) filePaths else if (length(sharedLinkPaths) == count) sharedLinkPaths else fileIds
    fileNames <- basename(as.character(source))
  }
  # for preview mode, just use the first file.
  indexes <- if (isTRUE(forPreview)) 1L else seq_len(count)
  pick <- function(values, i) if (length(values) >= i) values[[i]] else NULL
  targets <- lapply(indexes, function(i) {
    list(fileId = pick(fileIds, i), filePath = pick(filePaths, i), sharedLinkPath = pick(sharedLinkPaths, i))
  })
  names(targets) <- fileNames[indexes]
  df <- purrr::imap_dfr(targets, function(target, name) {
    do.call(reader, c(list(fileId = target$fileId, filePath = target$filePath,
                           sharedLinkUrl = sharedLinkUrl, sharedLinkPath = target$sharedLinkPath,
                           fileName = name), reader_args))
  }, .id = "exp.file.id")
  df <- dplyr::mutate(df, exp.file.id = basename(exp.file.id))
  id_col <- avoid_conflict(colnames(df), "id")
  # copy internal exp.file.id to the id column.
  df[[id_col]] <- df[["exp.file.id"]]
  # drop internal column and move the id column to the very beginning.
  dplyr::select(df, !!rlang::sym(id_col), dplyr::everything(), -exp.file.id)
}

#' List the matching files of a Dropbox folder for the searchAndGet* functions.
#' @noRd
dropbox_find_files <- function(folderPath, searchKeyword, type) {
  items <- tryCatch(
    listItemsInDropbox(path = folderPath, type = type),
    error = function(e) {
      if (startsWith(conditionMessage(e), "DROPBOX_FILE_NOT_FOUND")) {
        stop("DROPBOX_FOLDER_NOT_FOUND :: The specified Dropbox folder does not exist.", call. = FALSE)
      }
      stop(e)
    }
  )
  items <- items[items$tag == "file", , drop = FALSE]
  if (!is.null(searchKeyword) && nzchar(searchKeyword)) {
    # case insensitive regular expression, same as the Google Drive and S3 versions.
    items <- items[stringr::str_detect(items$name, stringr::str_c("(?i)", searchKeyword)), , drop = FALSE]
  }
  if (nrow(items) == 0L) {
    stop("DROPBOX_NO_MATCHING_FILES :: There is no file in the Dropbox folder that matches with the specified condition.", call. = FALSE)
  }
  items
}

#' API that imports multiple same structure CSV files from Dropbox and merges them into a single data frame.
#'
#' For col_types, by default every column is character so the merge cannot fail on type mismatch;
#' Exploratory Desktop restores the column types afterwards with readr::type_convert.
#' @export
getCSVFilesFromDropbox <- function(fileIds = NULL, fileNames = NULL, filePaths = NULL, forPreview = FALSE,
                                   sharedLinkUrl = NULL, sharedLinkPaths = NULL,
                                   delim = NULL, quote = '"',
                                   escape_backslash = FALSE, escape_double = TRUE,
                                   col_names = TRUE, col_types = readr::cols(.default = readr::col_character()),
                                   locale = readr::default_locale(),
                                   na = c("", "NA"), quoted_na = TRUE,
                                   comment = "", trim_ws = FALSE,
                                   skip = 0, n_max = Inf, guess_max = min(1000, n_max),
                                   progress = interactive()) {
  dropbox_merge_files(exploratory::getCSVFileFromDropbox, fileIds, fileNames, filePaths, sharedLinkUrl,
                      sharedLinkPaths, forPreview,
                      list(delim = delim, quote = quote, escape_backslash = escape_backslash,
                           escape_double = escape_double, col_names = col_names, col_types = col_types,
                           locale = locale, na = na, quoted_na = quoted_na, comment = comment,
                           trim_ws = trim_ws, skip = skip, n_max = n_max, guess_max = guess_max,
                           progress = progress))
}

#' API that searches a Dropbox folder by file name and imports the matching CSV files as one data frame.
#' @param folderPath Dropbox folder path, "" for the root.
#' @param searchKeyword Case insensitive regular expression matched against file names; all files when empty.
#' @export
searchAndGetCSVFilesFromDropbox <- function(folderPath = "", searchKeyword = "", forPreview = FALSE,
                                            delim = NULL, quote = '"',
                                            escape_backslash = FALSE, escape_double = TRUE,
                                            col_names = TRUE, col_types = readr::cols(.default = readr::col_character()),
                                            locale = readr::default_locale(),
                                            na = c("", "NA"), quoted_na = TRUE,
                                            comment = "", trim_ws = FALSE,
                                            skip = 0, n_max = Inf, guess_max = min(1000, n_max),
                                            progress = interactive()) {
  items <- dropbox_find_files(folderPath, searchKeyword, DROPBOX_CSV_TYPES)
  exploratory::getCSVFilesFromDropbox(fileIds = items$id, fileNames = items$name, filePaths = items$path_display,
                                      forPreview = forPreview, delim = delim, quote = quote,
                                      escape_backslash = escape_backslash, escape_double = escape_double,
                                      col_names = col_names, col_types = col_types, locale = locale, na = na,
                                      quoted_na = quoted_na, comment = comment, trim_ws = trim_ws, skip = skip,
                                      n_max = n_max, guess_max = guess_max, progress = progress)
}

#' API that imports multiple same structure Excel files from Dropbox and merges them into a single data frame.
#' @export
getExcelFilesFromDropbox <- function(fileIds = NULL, fileNames = NULL, filePaths = NULL, forPreview = FALSE,
                                     sharedLinkUrl = NULL, sharedLinkPaths = NULL,
                                     sheet = 1, col_names = TRUE, col_types = NULL, na = "", skip = 0,
                                     trim_ws = TRUE, n_max = Inf, use_readxl = NULL, detectDates = FALSE,
                                     skipEmptyRows = FALSE, skipEmptyCols = FALSE, check.names = FALSE,
                                     convertDataTypeToChar = TRUE, tzone = NULL, ...) {
  dropbox_merge_files(exploratory::getExcelFileFromDropbox, fileIds, fileNames, filePaths, sharedLinkUrl,
                      sharedLinkPaths, forPreview,
                      c(list(sheet = sheet, col_names = col_names, col_types = col_types, na = na, skip = skip,
                             trim_ws = trim_ws, n_max = n_max, use_readxl = use_readxl, detectDates = detectDates,
                             skipEmptyRows = skipEmptyRows, skipEmptyCols = skipEmptyCols, check.names = check.names,
                             convertDataTypeToChar = convertDataTypeToChar, tzone = tzone), list(...)))
}

#' API that searches a Dropbox folder by file name and imports the matching Excel files as one data frame.
#' @param folderPath Dropbox folder path, "" for the root.
#' @param searchKeyword Case insensitive regular expression matched against file names; all files when empty.
#' @export
searchAndGetExcelFilesFromDropbox <- function(folderPath = "", searchKeyword = "", forPreview = FALSE,
                                              sheet = 1, col_names = TRUE, col_types = NULL, na = "", skip = 0,
                                              trim_ws = TRUE, n_max = Inf, use_readxl = NULL, detectDates = FALSE,
                                              skipEmptyRows = FALSE, skipEmptyCols = FALSE, check.names = FALSE,
                                              convertDataTypeToChar = TRUE, tzone = NULL, ...) {
  items <- dropbox_find_files(folderPath, searchKeyword, DROPBOX_EXCEL_TYPES)
  exploratory::getExcelFilesFromDropbox(fileIds = items$id, fileNames = items$name, filePaths = items$path_display,
                                        forPreview = forPreview, sheet = sheet, col_names = col_names,
                                        col_types = col_types, na = na, skip = skip, trim_ws = trim_ws,
                                        n_max = n_max, use_readxl = use_readxl, detectDates = detectDates,
                                        skipEmptyRows = skipEmptyRows, skipEmptyCols = skipEmptyCols,
                                        check.names = check.names, convertDataTypeToChar = convertDataTypeToChar,
                                        tzone = tzone, ...)
}

#' API that imports multiple same structure Parquet files from Dropbox and merges them into a single data frame.
#' @export
getParquetFilesFromDropbox <- function(fileIds = NULL, fileNames = NULL, filePaths = NULL, forPreview = FALSE,
                                       sharedLinkUrl = NULL, sharedLinkPaths = NULL,
                                       col_select = NULL, skip_nul = FALSE) {
  dropbox_merge_files(exploratory::getParquetFileFromDropbox, fileIds, fileNames, filePaths, sharedLinkUrl,
                      sharedLinkPaths, forPreview, list(col_select = col_select, skip_nul = skip_nul))
}

#' API that searches a Dropbox folder by file name and imports the matching Parquet files as one data frame.
#' @param folderPath Dropbox folder path, "" for the root.
#' @param searchKeyword Case insensitive regular expression matched against file names; all files when empty.
#' @export
searchAndGetParquetFilesFromDropbox <- function(folderPath = "", searchKeyword = "", forPreview = FALSE,
                                                col_select = NULL, skip_nul = FALSE) {
  items <- dropbox_find_files(folderPath, searchKeyword, DROPBOX_PARQUET_TYPES)
  exploratory::getParquetFilesFromDropbox(fileIds = items$id, fileNames = items$name, filePaths = items$path_display,
                                          forPreview = forPreview, col_select = col_select, skip_nul = skip_nul)
}
