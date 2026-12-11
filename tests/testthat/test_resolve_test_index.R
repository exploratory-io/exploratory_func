# resolve_test_index(): the one place that turns a `split` spec into test row indices (tam #41427, PR 1a).
context("resolve_test_index")

idx_data <- function(n = 40) {
  set.seed(1)
  tibble::tibble(
    y = rnorm(n),
    grp = paste0("g", rep(1:8, each = n / 8)),
    .row_id = sample(seq_len(n) + 500L),
    is_test = rep(c(TRUE, FALSE, FALSE, FALSE), n / 4)
  )
}

test_that("split = NULL reproduces sample_df_index for random, ordered and stratified", {
  d <- idx_data()
  for (tst in c("random", "ordered", "stratified")) {
    set.seed(7)
    expected <- sample_df_index(d, rate = 0.3, ordered = (tst == "ordered"),
                                stratify_by = if (tst == "stratified") d$y else NULL)
    set.seed(7)
    actual <- resolve_test_index(d, NULL, test_rate = 0.3, test_split_type = tst, seed = 7, target_col = "y")
    expect_identical(actual, expected, info = tst)
  }
  expect_null(resolve_test_index(d, NULL, test_rate = 0, test_split_type = "random", seed = 7, target_col = "y"))
})

test_that("split = NULL draws from the current RNG stream and does not reseed", {
  d <- idx_data()
  set.seed(7)
  runif(3) # e.g. the max_nrow sampling the model does before splitting
  expected <- sample_df_index(d, rate = 0.3)
  set.seed(7)
  runif(3)
  expect_identical(resolve_test_index(d, NULL, test_rate = 0.3, test_split_type = "random", seed = 7, target_col = "y"), expected)
})

test_that("random / stratified / ordered methods match sample_df_index with the split seed and rate", {
  d <- idx_data()
  set.seed(11)
  expected <- sample_df_index(d, rate = 0.25)
  expect_identical(resolve_test_index(d, list(method = "random", test_rate = 0.25, seed = 11), target_col = "y"), expected)

  set.seed(11)
  expected <- sample_df_index(d, rate = 0.25, stratify_by = d$y)
  expect_identical(resolve_test_index(d, list(method = "stratified", test_rate = 0.25, seed = 11), target_col = "y"), expected)

  expect_equal(resolve_test_index(d, list(method = "ordered", test_rate = 0.25), target_col = "y"), 31:40)
})

test_that("split$test_rate and split$seed fall back to the test_rate and seed arguments", {
  d <- idx_data()
  a <- resolve_test_index(d, list(method = "random"), test_rate = 0.25, seed = 11, target_col = "y")
  b <- resolve_test_index(d, list(method = "random", test_rate = 0.25, seed = 11), target_col = "y")
  expect_identical(a, b)
  expect_length(a, 10)
})

test_that("a seeded split leaves the caller's RNG stream untouched", {
  d <- idx_data()
  set.seed(5)
  expected <- runif(3)
  set.seed(5)
  resolve_test_index(d, list(method = "random", test_rate = 0.3, seed = 123), target_col = "y")
  expect_identical(runif(3), expected)
})

test_that("row_ids matches .row_id values, not positions", {
  d <- idx_data()
  ids <- d$.row_id[c(2, 9, 30)]
  idx <- resolve_test_index(d, list(method = "row_ids", test_row_ids = ids), target_col = "y")
  expect_identical(idx, c(2L, 9L, 30L))
  expect_identical(d$.row_id[idx], ids)
  # Shuffling the rows moves the indices with the ids.
  d2 <- d[c(40:1), ]
  idx2 <- resolve_test_index(d2, list(method = "row_ids", test_row_ids = ids), target_col = "y")
  expect_setequal(d2$.row_id[idx2], ids)
})

test_that("row_ids errors on a missing .row_id column, an unknown id, duplicate ids and no training rows", {
  d <- idx_data()
  expect_error(resolve_test_index(d[, c("y", "grp")], list(method = "row_ids", test_row_ids = 501), target_col = "y"),
               "\\.row_id")
  expect_error(resolve_test_index(d, list(method = "row_ids", test_row_ids = c(501, 9999)), target_col = "y"),
               "not found.*9999")
  d_dup <- d
  d_dup$.row_id[2] <- d_dup$.row_id[1]
  expect_error(resolve_test_index(d_dup, list(method = "row_ids", test_row_ids = d_dup$.row_id[3]), target_col = "y"),
               "unique")
  expect_error(resolve_test_index(d, list(method = "row_ids", test_row_ids = d$.row_id), target_col = "y"),
               "no training rows")
  expect_error(resolve_test_index(d, list(method = "row_ids"), target_col = "y"), "test_row_ids")
  expect_error(resolve_test_index(d, list(method = "row_ids", test_row_ids = c(501, NA)), target_col = "y"), "NA")
})

test_that("row_ids with require_all_row_ids = FALSE skips ids the data no longer has", {
  d <- idx_data()
  idx <- resolve_test_index(d, list(method = "row_ids", test_row_ids = c(d$.row_id[4], 9999)), target_col = "y",
                            require_all_row_ids = FALSE)
  expect_identical(idx, 4L)
})

test_that("group split holds out whole groups, about test_rate of the rows, reproducibly", {
  d <- idx_data()
  split <- list(method = "group", group_col = "grp", test_rate = 0.3, seed = 3)
  idx <- resolve_test_index(d, split, target_col = "y")
  expect_length(intersect(unique(d$grp[idx]), unique(d$grp[-idx])), 0)
  # 8 groups of 5 rows: 0.3 * 40 = 12 rows, so the closest whole-group count is 2 groups (10 rows).
  expect_length(idx, 10)
  expect_identical(resolve_test_index(d, split, target_col = "y"), idx)
  # The groups picked do not depend on the row order.
  d2 <- d[40:1, ]
  idx2 <- resolve_test_index(d2, split, target_col = "y")
  expect_setequal(unique(d2$grp[idx2]), unique(d$grp[idx]))
  # Another seed picks other groups.
  idx3 <- resolve_test_index(d, list(method = "group", group_col = "grp", test_rate = 0.3, seed = 4), target_col = "y")
  expect_false(identical(sort(unique(d$grp[idx3])), sort(unique(d$grp[idx]))))
})

test_that("group split always leaves at least one group on each side", {
  d <- idx_data()
  d$grp2 <- ifelse(seq_len(nrow(d)) <= 38, "big", "small")
  idx <- resolve_test_index(d, list(method = "group", group_col = "grp2", test_rate = 0.9, seed = 1), target_col = "y")
  expect_true(length(idx) > 0 && length(idx) < nrow(d))
})

test_that("group split works with the stress-test column name and treats NA as its own group", {
  col <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
  d <- idx_data()
  d[[col]] <- d$grp
  d[[col]][1:5] <- NA
  idx <- resolve_test_index(d, list(method = "group", group_col = col, test_rate = 0.3, seed = 3), target_col = "y")
  test_g <- unique(d[[col]][idx])
  train_g <- unique(d[[col]][-idx])
  expect_length(intersect(test_g, train_g), 0)
})

test_that("group split errors with fewer than 2 groups or a missing group column", {
  d <- idx_data()
  d$one <- "a"
  expect_error(resolve_test_index(d, list(method = "group", group_col = "one", test_rate = 0.3), target_col = "y"),
               "at least 2")
  expect_error(resolve_test_index(d, list(method = "group", test_rate = 0.3), target_col = "y"), "group_col")
  expect_error(resolve_test_index(d, list(method = "group", group_col = "nope", test_rate = 0.3), target_col = "y"),
               "nope")
})

test_that("column split: logical TRUE and \"test\" / \"train\" values mark the same rows", {
  col <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
  d <- idx_data()
  d[[col]] <- ifelse(d$is_test, "Test", "train")
  d[[col]][2] <- NA # NA is a training row
  from_logical <- resolve_test_index(d, list(method = "column", split_col = "is_test"), target_col = "y")
  from_chr <- resolve_test_index(d, list(method = "column", split_col = col), target_col = "y")
  expect_identical(from_logical, which(d$is_test))
  expect_identical(from_chr, from_logical)
  d$fct <- factor(ifelse(d$is_test, "test", "train"))
  expect_identical(resolve_test_index(d, list(method = "column", split_col = "fct"), target_col = "y"), from_logical)
  d$lgl_na <- d$is_test
  d$lgl_na[1] <- NA
  expect_identical(resolve_test_index(d, list(method = "column", split_col = "lgl_na"), target_col = "y"),
                   setdiff(from_logical, 1L))
})

test_that("column split errors on other values, other types, no test rows or no training rows", {
  d <- idx_data()
  d$bad <- ifelse(d$is_test, "test", "holdout")
  expect_error(resolve_test_index(d, list(method = "column", split_col = "bad"), target_col = "y"), "holdout")
  d$num <- as.numeric(d$is_test)
  expect_error(resolve_test_index(d, list(method = "column", split_col = "num"), target_col = "y"), "logical")
  d$none <- FALSE
  expect_error(resolve_test_index(d, list(method = "column", split_col = "none"), target_col = "y"), "no test rows")
  d$all <- TRUE
  expect_error(resolve_test_index(d, list(method = "column", split_col = "all"), target_col = "y"), "no training rows")
  expect_error(resolve_test_index(d, list(method = "column"), target_col = "y"), "split_col")
})

test_that("invalid split specs stop with a clear message", {
  d <- idx_data()
  expect_error(resolve_test_index(d, list(method = "kfold", test_rate = 0.3), target_col = "y"), "method must be one of")
  expect_error(resolve_test_index(d, list(test_rate = 0.3), target_col = "y"), "method must be one of")
  expect_error(resolve_test_index(d, "random", target_col = "y"), "list")
  expect_error(resolve_test_index(d, list(method = "random", test_rat = 0.3), target_col = "y"), "test_rat")
  for (rate in list(0, 1, -0.1, 1.5, NA_real_, "0.3")) {
    expect_error(resolve_test_index(d, list(method = "random", test_rate = rate), target_col = "y"),
                 "test_rate", info = format(rate))
  }
  expect_error(resolve_test_index(d, list(method = "random", test_rate = 0.3, seed = "a"), target_col = "y"), "seed")
})

test_that("an ordered split with order_col holds out the last rows by that column, ties in row order", {
  df <- data.frame(when = as.Date("2024-01-01") + c(5, 1, 9, 3, 9, 0, 7, 2, 8, 4))
  idx <- resolve_test_index(df, list(method = "ordered", test_rate = 0.3, order_col = "when"))
  expect_identical(sort(idx), c(3L, 5L, 9L)) # The 9th, 9th and 8th days.
  # Without order_col the last rows of the data, as before.
  expect_equal(resolve_test_index(df, list(method = "ordered", test_rate = 0.3)), 8:10)
  # Through a key column, as the model functions call it.
  keyed <- data.frame(.split_key = df$when)
  expect_identical(sort(resolve_test_index(keyed, list(method = "ordered", test_rate = 0.3, order_col = "when"),
                                           key_col = ".split_key")), c(3L, 5L, 9L))
  df$when[2] <- NA
  expect_error(resolve_test_index(df, list(method = "ordered", test_rate = 0.3, order_col = "when")), "1 missing values")
  expect_error(resolve_test_index(df, list(method = "group", test_rate = 0.3, group_col = "when", order_col = "when")),
               "only for the \"ordered\" split")
})
