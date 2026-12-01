# #41230: wrapper tokens must not leave cache_path as FALSE, or refresh() -> cache() errors with
# "invalid 'file' argument" (httr only skips caching when cache_path is NULL).
context("test oauth_wrapper token cache_path")

test_that("HttrOAuthToken2.0 cache_path is NULL and cache() does not error", {
  t <- exploratory::HttrOAuthToken2.0$new(authorize = "a", access = "b", appname = "g",
                                          credentials = list(access_token = "x"))
  expect_null(t$cache_path)
  expect_error(t$cache(), NA)
})

test_that("HttrOAuthToken1.0 cache_path is NULL and cache() does not error", {
  t <- exploratory::HttrOAuthToken1.0$new(request = "r", authorize = "a", access = "b", appname = "g",
                                          credentials = list(oauth_token = "x"))
  expect_null(t$cache_path)
  expect_error(t$cache(), NA)
})
