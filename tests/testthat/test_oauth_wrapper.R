# #41230 / tam#39034: wrapper tokens must not leave cache_path as FALSE, or
# refresh() -> cache() errors with "invalid 'file' argument".
context("HttrOAuthToken cache path")

test_that("HttrOAuthToken2.0 cache_path is NULL and cache() does not error", {
  token <- exploratory::HttrOAuthToken2.0$new(
    authorize = "https://example.com/auth", access = "https://example.com/token",
    appname = "google",
    credentials = list(access_token = "a", refresh_token = "r", token_type = "Bearer"))
  expect_null(token$cache_path)
  expect_error(token$cache(), NA)
})

test_that("HttrOAuthToken1.0 cache_path is NULL and cache() does not error", {
  token <- exploratory::HttrOAuthToken1.0$new(
    request = "https://example.com/request", authorize = "https://example.com/auth",
    access = "https://example.com/token", appname = "twitter",
    credentials = list(oauth_token = "a", oauth_token_secret = "s"))
  expect_null(token$cache_path)
  expect_error(token$cache(), NA)
})
