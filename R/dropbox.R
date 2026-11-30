# Dropbox file data source helpers.
# The Desktop/server OAuth flow stores a refreshed token with setTokenInfo("dropbox").

dropbox_json_ascii <- function(value) {
  json <- jsonlite::toJSON(value, auto_unbox = TRUE, null = "null")
  chars <- strsplit(enc2utf8(json), "", fixed = TRUE)[[1]]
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

dropbox_token_info <- function() {
  token <- getTokenInfo("dropbox")
  if (is.null(token) || is.null(token$access_token) || !nzchar(token$access_token)) {
    stop("DROPBOX_TOKEN_EXPIRED :: Dropbox OAuth token is not set. Please authorize Dropbox again.", call. = FALSE)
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

dropbox_headers <- function(token = dropbox_token_info(), api_arg = NULL) {
  headers <- list(Authorization = paste("Bearer", token$access_token))
  if (!is.null(token$root_namespace_id) && nzchar(token$root_namespace_id)) {
    headers$`Dropbox-API-Path-Root` <- dropbox_json_ascii(list(
      ".tag" = "root", root = token$root_namespace_id
    ))
  }
  if (!is.null(api_arg)) {
    headers$`Dropbox-API-Arg` <- dropbox_json_ascii(api_arg)
  }
  do.call(httr::add_headers, headers)
}

dropbox_error <- function(response, default_message = "Dropbox API request failed") {
  status <- httr::status_code(response)
  body <- tryCatch(httr::content(response, as = "text", encoding = "UTF-8"), error = function(e) "")
  body_json <- tryCatch(jsonlite::fromJSON(body, simplifyVector = FALSE), error = function(e) NULL)
  summary <- if (is.list(body_json)) body_json$error_summary %||% "" else ""
  if (status == 401L) {
    stop("DROPBOX_TOKEN_EXPIRED :: Dropbox authorization has expired or was revoked.", call. = FALSE)
  }
  if (status == 404L || grepl("path_not_found|not_found", body, ignore.case = TRUE)) {
    stop("DROPBOX_FILE_NOT_FOUND :: The Dropbox file was not found.", call. = FALSE)
  }
  if (status == 429L) {
    stop("DROPBOX_RATE_LIMITED :: Dropbox is rate limiting requests. Please retry.", call. = FALSE)
  }
  stop(paste(default_message, status, summary, sep = " "), call. = FALSE)
}

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

dropbox_api_post <- function(endpoint, body, token = dropbox_token_info()) {
  response <- httr::POST(
    endpoint,
    dropbox_headers(token),
    httr::content_type_json(),
    body = jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")
  )
  if (httr::status_code(response) < 200L || httr::status_code(response) >= 300L) {
    dropbox_error(response)
  }
  httr::content(response, as = "parsed", type = "application/json", encoding = "UTF-8")
}

dropbox_list_page <- function(path = "", recursive = FALSE, token = dropbox_token_info()) {
  dropbox_api_post("https://api.dropboxapi.com/2/files/list_folder", list(
    path = path,
    recursive = recursive,
    include_deleted = FALSE,
    include_media_info = FALSE
  ), token)
}

dropbox_list_all <- function(path = "", recursive = FALSE, token = dropbox_token_info()) {
  first <- dropbox_list_page(path, recursive, token)
  entries <- first$entries %||% list()
  cursor <- first$cursor %||% ""
  has_more <- isTRUE(first$has_more)
  while (has_more) {
    next_page <- dropbox_api_post(
      "https://api.dropboxapi.com/2/files/list_folder/continue",
      list(cursor = cursor), token
    )
    entries <- c(entries, next_page$entries %||% list())
    cursor <- next_page$cursor %||% ""
    has_more <- isTRUE(next_page$has_more)
  }
  entries
}

dropbox_entries_frame <- function(entries) {
  if (length(entries) == 0L) {
    return(data.frame(id = character(), name = character(), path_display = character(),
                      path_lower = character(), tag = character(), stringsAsFactors = FALSE))
  }
  rows <- lapply(entries, function(entry) {
    metadata <- entry$metadata %||% entry
    data.frame(
      id = as.character(metadata$id %||% ""),
      name = as.character(metadata$name %||% ""),
      path_display = as.character(metadata$path_display %||% ""),
      path_lower = as.character(metadata$path_lower %||% ""),
      tag = as.character(metadata$`.tag` %||% ""),
      stringsAsFactors = FALSE
    )
  })
  dplyr::bind_rows(rows)
}

#' List files and folders in Dropbox.
#' @param path Dropbox folder path, or empty string for the root.
#' @param recursive Whether to include descendants.
#' @param n_max Maximum number of returned entries.
#' @export
listItemsInDropbox <- function(path = "", recursive = FALSE, n_max = 5000) {
  result <- dropbox_entries_frame(dropbox_list_all(path, recursive))
  result <- result[result$tag %in% c("file", "folder"), , drop = FALSE]
  utils::head(result, n_max)
}

#' Search Dropbox file names.
#' @param searchKeyword Search text passed to Dropbox search_v2.
#' @param n_max Maximum number of returned entries.
#' @export
searchItemsInDropbox <- function(searchKeyword = "", n_max = 5000) {
  if (!nzchar(searchKeyword)) stop("searchKeyword must not be empty.", call. = FALSE)
  if (length(n_max) != 1L || is.na(n_max) || n_max < 0) {
    stop("n_max must be a non-negative number.", call. = FALSE)
  }
  max_results <- if (is.infinite(n_max)) {
    1000L
  } else {
    min(as.integer(n_max), 1000L)
  }
  result <- dropbox_api_post("https://api.dropboxapi.com/2/files/search_v2", list(
    query = searchKeyword,
    options = list(max_results = max_results, file_status = "active")
  ))
  entries <- lapply(result$matches %||% list(), function(match) match$metadata)
  while (isTRUE(result$has_more) && length(entries) < n_max) {
    result <- dropbox_api_post(
      "https://api.dropboxapi.com/2/files/search/continue_v2",
      list(cursor = result$cursor)
    )
    entries <- c(entries, lapply(result$matches %||% list(), function(match) match$metadata))
  }
  result <- dropbox_entries_frame(entries)[, c("id", "name", "path_display", "path_lower", "tag"), drop = FALSE]
  utils::head(result, n_max)
}

dropbox_download <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL,
                             sharedLinkPath = NULL, fileName = "file") {
  token <- dropbox_token_info()
  if (!is.null(sharedLinkUrl) && nzchar(sharedLinkUrl)) {
    if (!is.null(sharedLinkPath) && !nzchar(sharedLinkPath)) sharedLinkPath <- NULL
    argument <- list(url = sharedLinkUrl)
    if (!is.null(sharedLinkPath)) argument$path <- sharedLinkPath
    endpoint <- "https://content.dropboxapi.com/2/sharing/get_shared_link_file"
  } else {
    target <- if (!is.null(fileId) && nzchar(fileId)) fileId else filePath
    if (is.null(target) || !nzchar(target)) stop("DROPBOX_FILE_NOT_FOUND :: A Dropbox file id or path is required.", call. = FALSE)
    argument <- list(path = target)
    endpoint <- "https://content.dropboxapi.com/2/files/download"
  }
  dir.create(tempdir(), showWarnings = FALSE)
  extension <- tools::file_ext(fileName)
  tmp <- tempfile(fileext = if (nzchar(extension)) paste0(".", extension) else "")
  response <- httr::POST(endpoint, dropbox_headers(token, argument), httr::write_disk(tmp, overwrite = TRUE))
  if (httr::status_code(response) < 200L || httr::status_code(response) >= 300L) dropbox_error(response)
  tmp
}

#' Download a Dropbox file to a temporary path.
#' @export
downloadDataFileFromDropbox <- dropbox_download

dropbox_shared_link_metadata <- function(url, path = NULL) {
  body <- list(url = url)
  if (!is.null(path) && nzchar(path)) body$path <- path
  dropbox_api_post("https://api.dropboxapi.com/2/sharing/get_shared_link_metadata", body)
}

dropbox_file_path <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL, sharedLinkPath = NULL) {
  if (!is.null(sharedLinkUrl) && nzchar(sharedLinkUrl)) {
    metadata <- dropbox_shared_link_metadata(sharedLinkUrl, sharedLinkPath)
    if (identical(metadata$`.tag`, "folder") && (is.null(sharedLinkPath) || !nzchar(sharedLinkPath))) {
      stop("DROPBOX_SHARED_LINK_PATH_REQUIRED :: A folder link requires the relative path of the file to import.", call. = FALSE)
    }
  }
  list(fileId = fileId, filePath = filePath, sharedLinkUrl = sharedLinkUrl, sharedLinkPath = sharedLinkPath)
}

dropbox_read_file <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL, sharedLinkPath = NULL,
                              fileName = "file", type = c("csv", "excel", "parquet"), ...) {
  type <- match.arg(type)
  target <- dropbox_file_path(fileId, filePath, sharedLinkUrl, sharedLinkPath)
  path <- do.call(dropbox_download, c(target, list(fileName = fileName)))
  on.exit(unlink(path), add = TRUE)
  switch(type,
    csv = exploratory::read_delim_file(path, ...),
    excel = exploratory::read_excel_file(path = path, ...),
    parquet = exploratory::read_parquet_file(path, ...)
  )
}

#' Import one CSV file from Dropbox.
#' @export
getCSVFileFromDropbox <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL, sharedLinkPath = NULL,
                                  fileName = "file.csv", delim = NULL, quote = '"', col_names = TRUE,
                                  col_types = NULL, locale = readr::default_locale(), na = c("", "NA"),
                                  skip = 0, n_max = Inf, guess_max = min(1000, n_max), ...) {
  dropbox_read_file(fileId, filePath, sharedLinkUrl, sharedLinkPath, fileName, "csv",
                    delim = delim, quote = quote, col_names = col_names, col_types = col_types,
                    locale = locale, na = na, skip = skip, n_max = n_max, guess_max = guess_max, ...)
}

#' Import one Excel file from Dropbox.
#' @export
getExcelFileFromDropbox <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL, sharedLinkPath = NULL,
                                    fileName = "file.xlsx", sheet = 1, col_names = TRUE, col_types = NULL,
                                    na = "", skip = 0, n_max = Inf, ...) {
  dropbox_read_file(fileId, filePath, sharedLinkUrl, sharedLinkPath, fileName, "excel",
                    sheet = sheet, col_names = col_names, col_types = col_types, na = na,
                    skip = skip, n_max = n_max, ...)
}

#' Import one Parquet file from Dropbox.
#' @export
getParquetFileFromDropbox <- function(fileId = NULL, filePath = NULL, sharedLinkUrl = NULL, sharedLinkPath = NULL,
                                      fileName = "file.parquet", col_select = NULL, skip_nul = FALSE, ...) {
  dropbox_read_file(fileId, filePath, sharedLinkUrl, sharedLinkPath, fileName, "parquet",
                    col_select = col_select, skip_nul = skip_nul, ...)
}
