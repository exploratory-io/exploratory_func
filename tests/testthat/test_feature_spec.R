# Tests for the model-independent feature spec (tam#41427, PR 2a).

fs_data <- function(n = 100, seed = 7) {
  set.seed(seed)
  tibble::tibble(
    plan = sample(c("basic", "pro", "team", NA), n, replace = TRUE),
    region = sample(letters[1:5], n, replace = TRUE),
    income = ifelse(runif(n) < 0.2, NA, round(rnorm(n, 50, 10), 1)),
    signup = as.Date("2024-01-01") + sample(0:300, n, replace = TRUE),
    spend = rnorm(n, 100, 20),
    churned = runif(n) < 0.3,
    tier = sample(c("gold", "silver", "bronze"), n, replace = TRUE)
  )
}

fs_specs <- function() {
  list(
    list(name = "plan_te", kind = "target_encoding", source = "plan", params = list(smoothing = 20, inner_folds = 5)),
    list(name = "plan_freq", kind = "frequency_encoding", source = "plan", params = list()),
    list(name = "income_is_na", kind = "missing_flag", source = "income", params = list(impute = "median")),
    list(name = "signup_parts", kind = "date_parts", source = "signup", params = list())
  )
}

test_that("missing_flag adds a flag column and fills NA with the training median", {
  train <- tibble::tibble(x = c(1, NA, 3, 10, NA), y = c(1, 2, 3, 4, 5))
  state <- fit_feature_spec(list(list(name = "x_na", kind = "missing_flag", source = "x", params = list(impute = "median"))), train, "y")
  out <- apply_feature_spec(state, tibble::tibble(x = c(NA, 7, NA), y = c(0, 0, 0)))
  expect_equal(out$x_na, c(TRUE, FALSE, TRUE))
  expect_equal(out$x, c(3, 7, 3))
  expect_equal(names(out), c("x", "y", "x_na"))
  # An integer source becomes double whether or not the median is whole.
  int_train <- tibble::tibble(x = c(1L, NA, 3L, 4L))
  int_state <- fit_feature_spec(list(list(name = "x_na", kind = "missing_flag", source = "x")), int_train, NULL)
  expect_type(apply_feature_spec(int_state, int_train)$x, "double")
  expect_type(apply_feature_spec(int_state, tibble::tibble(x = 5L))$x, "double")

  # target_col is optional when no target encoding is requested.
  no_target_state <- fit_feature_spec(
    list(list(name = "x_na", kind = "missing_flag", source = "x")),
    int_train
  )
  expect_identical(no_target_state$target_col, NA_character_)
})

test_that("frequency_encoding uses training shares, NA is its own value, unseen gets 0", {
  train <- tibble::tibble(g = c("a", "a", "b", NA), y = 1:4)
  state <- fit_feature_spec(list(list(name = "g_freq", kind = "frequency_encoding", source = "g")), train, "y")
  out <- apply_feature_spec(state, tibble::tibble(g = c("b", "zzz", NA, "a")))
  expect_equal(out$g_freq, c(0.25, 0, 0.25, 0.5))
})

test_that("target_encoding full-train values follow the smoothing formula", {
  train <- tibble::tibble(g = c("a", "a", "a", "b"), y = c(1, 2, 3, 10))
  state <- fit_feature_spec(list(list(name = "g_te", kind = "target_encoding", source = "g", params = list(smoothing = 2, inner_folds = 4))), train, "y")
  out <- apply_feature_spec(state, tibble::tibble(g = c("a", "b", "new")))
  global <- mean(c(1, 2, 3, 10))
  expect_equal(out$g_te, c((6 + 2 * global) / (3 + 2), (10 + 2 * global) / (1 + 2), global))
})

test_that("target_encoding training rows get leave-own-target-out values (inner_folds = n)", {
  train <- tibble::tibble(g = c("a", "a", "a", "b"), y = c(1, 2, 3, 10))
  state <- fit_feature_spec(list(list(name = "g_te", kind = "target_encoding", source = "g", params = list(smoothing = 2, inner_folds = 4))), train, "y")
  out <- apply_feature_spec(state, train, training = TRUE)
  # With one row per fold, each row is encoded from the other three rows only.
  expected <- vapply(1:4, function(i) {
    others <- train[-i, ]
    g_mean <- mean(others$y)
    in_group <- others$y[others$g == train$g[i]]
    (sum(in_group) + 2 * g_mean) / (length(in_group) + 2)
  }, numeric(1))
  expect_equal(out$g_te, expected)
})

test_that("target_encoding keeps sparse valid targets out of their own fallback fold", {
  train <- tibble::tibble(
    g = rep("a", 10),
    y = c(10, 20, rep(NA_real_, 8))
  )
  state <- fit_feature_spec(
    list(list(
      name = "g_te", kind = "target_encoding", source = "g",
      params = list(smoothing = 2, inner_folds = 5)
    )),
    train,
    "y",
    seed = 1
  )
  out <- apply_feature_spec(state, train, training = TRUE)

  # Both labeled rows land in the same fold for this seed. Their fallback
  # values must still exclude their own targets: row 1 sees 20 and row 2 sees 10.
  expect_equal(out$g_te[1:2], c(20, 10))
})

test_that("out-of-fold: a row's own target never changes its own training encoding", {
  df <- fs_data()
  specs <- list(list(name = "plan_te", kind = "target_encoding", source = "plan", params = list(smoothing = 5, inner_folds = 5)))
  base <- apply_feature_spec(fit_feature_spec(specs, df, "spend"), df, training = TRUE)$plan_te
  for (i in c(1, 17, 58, 100)) {
    changed <- df
    changed$spend[i] <- changed$spend[i] + 1000
    enc <- apply_feature_spec(fit_feature_spec(specs, changed, "spend"), changed, training = TRUE)$plan_te
    expect_equal(enc[i], base[i])
    expect_true(any(abs(enc[-i] - base[-i]) > 1e-9))
  }
})

test_that("all three target types encode, and multiclass names columns <name>_<class>", {
  df <- fs_data()
  te <- function(target) {
    state <- fit_feature_spec(list(list(name = "plan_te", kind = "target_encoding", source = "plan")), df, target)
    list(state = state, out = apply_feature_spec(state, df), oof = apply_feature_spec(state, df, training = TRUE))
  }
  reg <- te("spend")
  expect_equal(reg$state$target_type, "regression")
  expect_true(is.numeric(reg$out$plan_te))

  bin <- te("churned")
  expect_equal(bin$state$target_type, "binary")
  expect_true(all(bin$out$plan_te >= 0 & bin$out$plan_te <= 1))
  # The binary encoding is the rate of TRUE: unseen values get the overall TRUE rate.
  unseen <- apply_feature_spec(bin$state, tibble::tibble(plan = "never"))
  expect_equal(unseen$plan_te, mean(df$churned))

  multi <- te("tier")
  expect_equal(multi$state$target_type, "multiclass")
  cls <- c("bronze", "gold", "silver")
  expect_true(all(paste0("plan_te_", cls) %in% names(multi$out)))
  expect_false("plan_te" %in% names(multi$out))
  rates <- as.matrix(multi$out[paste0("plan_te_", cls)])
  expect_equal(unname(rowSums(rates)), rep(1, nrow(df)))
  expect_true(all(paste0("plan_te_", cls) %in% names(multi$oof)))
})

test_that("the state depends only on df_train, and apply is row-wise", {
  full <- fs_data(150)
  train <- full[1:100, ]
  state <- fit_feature_spec(fs_specs(), train, "spend")
  other <- full
  other[101:150, ] <- fs_data(50, seed = 99)
  expect_identical(fit_feature_spec(fs_specs(), other[1:100, ], "spend"), state)

  test <- full[101:150, ]
  extra <- fs_data(30, seed = 3)
  before <- state
  out_test <- apply_feature_spec(state, test)
  out_more <- apply_feature_spec(state, dplyr::bind_rows(test, extra))
  expect_identical(state, before)
  expect_equal(out_more[1:50, ], out_test)
})

test_that("apply never drops or reorders rows, unseen values and new NAs do not error", {
  df <- fs_data()
  state <- fit_feature_spec(fs_specs(), df, "spend")
  newdata <- tibble::tibble(
    id = 1:6,
    plan = c("enterprise", NA, "basic", "pro", "unknown", "team"),
    region = "z",
    income = c(NA, NA, 40, NA, 1, NA),
    signup = as.Date(NA),
    spend = NA_real_,
    churned = NA,
    tier = NA_character_
  )
  out <- apply_feature_spec(state, newdata)
  expect_equal(nrow(out), 6)
  expect_equal(out$id, 1:6)
  expect_equal(out$plan, newdata$plan)
  expect_equal(out$plan_freq[c(1, 5)], c(0, 0))
  expect_false(any(is.na(out$plan_te)))
  expect_equal(out$income_is_na, is.na(newdata$income))
  expect_false(any(is.na(out$income)))
  expect_equal(out$income[newdata$id[is.na(newdata$income)]], rep(median(df$income, na.rm = TRUE), 4))
})

test_that("apply passes other columns through and works without the target column", {
  df <- fs_data()
  state <- fit_feature_spec(fs_specs(), df, "spend")
  newdata <- df[1:10, setdiff(names(df), "spend")]
  out <- apply_feature_spec(state, newdata)
  expect_equal(out$region, newdata$region)
  expect_equal(out$signup, newdata$signup)
  expect_equal(names(out), c(names(newdata), "plan_te", "plan_freq", "income_is_na"))
  # Output column names do not depend on the order of the input columns.
  out_rev <- apply_feature_spec(state, newdata[rev(names(newdata))])
  expect_equal(names(out_rev), c(rev(names(newdata)), "plan_te", "plan_freq", "income_is_na"))
})

test_that("training = TRUE refuses rows that are not the training rows", {
  df <- fs_data()
  state <- fit_feature_spec(fs_specs(), df, "spend")
  expect_error(apply_feature_spec(state, df[1:50, ], training = TRUE), "training rows")
  # Swap row 1 with the first row whose plan differs, so the source column changes order.
  j <- which(vapply(df$plan, function(p) !identical(p, df$plan[1]), logical(1)))[1]
  order <- seq_len(nrow(df))
  order[c(1, j)] <- c(j, 1)
  shuffled <- df[order, ]
  expect_error(apply_feature_spec(state, shuffled, training = TRUE), "training rows")
})

test_that("the same seed gives the same state, a different seed gives different folds", {
  df <- fs_data(200)
  a <- fit_feature_spec(fs_specs(), df, "spend", seed = 1)
  b <- fit_feature_spec(fs_specs(), df, "spend", seed = 1)
  c <- fit_feature_spec(fs_specs(), df, "spend", seed = 2)
  expect_identical(a, b)
  oof_a <- apply_feature_spec(a, df, training = TRUE)$plan_te
  oof_c <- apply_feature_spec(c, df, training = TRUE)$plan_te
  expect_false(isTRUE(all.equal(oof_a, oof_c)))
  # The full-train tables do not depend on the seed.
  expect_equal(apply_feature_spec(a, df)$plan_te, apply_feature_spec(c, df)$plan_te)
})

test_that("fitting does not disturb the caller's random stream", {
  df <- fs_data()
  set.seed(42)
  expected <- runif(3)
  set.seed(42)
  fit_feature_spec(fs_specs(), df, "spend", seed = 5)
  expect_equal(runif(3), expected)
})

test_that("the state is a plain list that survives saveRDS/readRDS", {
  df <- fs_data()
  state <- fit_feature_spec(fs_specs(), df, "tier")
  check_plain <- function(x) {
    expect_false(is.environment(x) || is.function(x))
    if (is.list(x)) for (el in x) check_plain(el)
  }
  check_plain(state)
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(state, path)
  restored <- readRDS(path)
  expect_identical(restored, state)
  expect_identical(apply_feature_spec(restored, df), apply_feature_spec(state, df))
  expect_identical(apply_feature_spec(restored, df, training = TRUE), apply_feature_spec(state, df, training = TRUE))
  expect_equal(state$train_rows, nrow(df))
})

test_that("the state records each feature's output columns", {
  df <- fs_data()
  state <- fit_feature_spec(c(fs_specs(), list(list(name = "plan_tier", kind = "target_encoding", source = "plan"))), df, "tier")
  cols <- lapply(state$features, function(f) f$output_columns)
  expect_equal(cols, list(
    c("plan_te_bronze", "plan_te_gold", "plan_te_silver"),
    "plan_freq",
    "income_is_na",
    character(0),
    c("plan_tier_bronze", "plan_tier_gold", "plan_tier_silver")
  ))
  out <- apply_feature_spec(state, df)
  expect_equal(setdiff(names(out), names(df)), unlist(cols))
})

test_that("describe_feature_spec returns one readable row per feature", {
  df <- fs_data(7000)
  state <- fit_feature_spec(fs_specs(), df, "churned")
  desc <- describe_feature_spec(state)
  expect_s3_class(desc, "data.frame")
  expect_equal(names(desc), c("name", "kind", "source", "description", "learned", "train_rows"))
  expect_equal(desc$name, c("plan_te", "plan_freq", "income_is_na", "signup_parts"))
  expect_equal(desc$kind, c("target_encoding", "frequency_encoding", "missing_flag", "date_parts"))
  expect_equal(desc$source, c("plan", "plan", "income", "signup"))
  expect_equal(desc$train_rows, rep(7000L, 4))
  expect_match(desc$description[2], "share of rows per value of plan, computed from 7,000 training rows", fixed = TRUE)
  expect_match(desc$description[1], "churned", fixed = TRUE)
  expect_match(desc$description[1], "smoothing 20", fixed = TRUE)
  expect_match(desc$learned[2], "4 values", fixed = TRUE)
  expect_match(desc$learned[3], format(median(df$income, na.rm = TRUE)), fixed = TRUE)
  expect_false(any(is.na(desc$description)))
})

test_that("feature descriptions expose date-part output columns", {
  state <- fit_feature_spec(
    list(list(name = "signup_parts", kind = "date_parts", source = "signup")),
    data.frame(signup = as.Date("2020-01-01") + 0:2)
  )
  description <- get_feature_spec_description(list(feature_spec_state = state))
  expect_equal(description$name, "signup_parts")
  expect_equal(description$output_columns[[1]], feature_importance_columns(state$features[[1]]))
  expect_true(length(description$output_columns[[1]]) > 0)
})

test_that("column names with special characters work as source and target", {
  weird <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
  weird_target <- paste0(weird, " target")
  df <- fs_data()
  df[[weird]] <- df$plan
  df[[paste0(weird, " num")]] <- df$income
  df[[weird_target]] <- df$spend
  specs <- list(
    list(name = paste0(weird, " te"), kind = "target_encoding", source = weird),
    list(name = paste0(weird, " freq"), kind = "frequency_encoding", source = weird),
    list(name = paste0(weird, " na"), kind = "missing_flag", source = paste0(weird, " num"))
  )
  state <- fit_feature_spec(specs, df, weird_target)
  out <- apply_feature_spec(state, df)
  oof <- apply_feature_spec(state, df, training = TRUE)
  expect_true(all(paste0(weird, c(" te", " freq", " na")) %in% names(out)))
  expect_true(weird_target %in% names(out))
  expect_false(any(is.na(out[[paste0(weird, " te")]])))
  expect_false(any(is.na(oof[[paste0(weird, " te")]])))
  expect_equal(out[[paste0(weird, " na")]], is.na(df$income))
  # The weird target as a multiclass target, and the weird column as the target-encoded source.
  df[[weird_target]] <- df$tier
  state_m <- fit_feature_spec(specs[1], df, weird_target)
  out_m <- apply_feature_spec(state_m, df)
  expect_true(paste0(weird, " te_gold") %in% names(out_m))
  expect_true(nrow(describe_feature_spec(state_m)) == 1)
  # The exact stress-test name as the target column.
  df[[weird]] <- df$spend
  state_t <- fit_feature_spec(list(list(name = "region_te", kind = "target_encoding", source = "region")), df, weird)
  out_t <- apply_feature_spec(state_t, df, training = TRUE)
  expect_false(any(is.na(out_t$region_te)))
  expect_match(describe_feature_spec(state_t)$description, weird, fixed = TRUE)
})

test_that("invalid specs fail with clear messages", {
  df <- fs_data()
  fit <- function(spec, target = "spend") fit_feature_spec(list(spec), df, target)
  expect_error(fit(list(name = "a", kind = "bogus", source = "plan")), "unknown kind")
  expect_error(fit(list(name = "a", kind = "frequency_encoding", source = "nope")), "not found")
  expect_error(fit(list(name = "a", kind = "missing_flag", source = "plan")), "numeric")
  expect_error(fit(list(name = "a", kind = "missing_flag", source = "income", params = list(impute = "mean"))), "median")
  expect_error(fit(list(name = "a", kind = "date_parts", source = "plan")), "date")
  expect_error(fit(list(kind = "frequency_encoding", source = "plan")), "name")
  expect_error(fit(list(name = "region", kind = "frequency_encoding", source = "plan")), "already")
  expect_error(fit(list(name = "a", kind = "target_encoding", source = "spend")), "target")
  expect_error(fit(list(name = "a", kind = "target_encoding", source = "plan", params = list(smoothing = -1))), "smoothing")
  expect_error(fit(list(name = "a", kind = "target_encoding", source = "plan", params = list(inner_folds = 1))), "inner_folds")
  expect_error(fit(list(name = "a", kind = "target_encoding", source = "plan", params = list(foo = 1))), "unknown param")
  expect_error(fit(list(name = "a", kind = "target_encoding", source = "plan"), target = "nope"), "target")
  df$empty_target <- NA_character_
  expect_error(fit(list(name = "a", kind = "target_encoding", source = "plan"), target = "empty_target"), "no values")
  expect_error(fit_feature_spec(list(
    list(name = "a", kind = "frequency_encoding", source = "plan"),
    list(name = "a", kind = "frequency_encoding", source = "region")
  ), df, "spend"), "duplicate")
})

test_that("the date parts description lists the date as a number and gives the hour to a date-time only", {
  dat <- data.frame(day = as.Date("2020-01-01") + 0:2,
                    stamp = as.POSIXct("2020-01-01", tz = "UTC") + c(0, 3600, 7200))
  state <- fit_feature_spec(list(list(name = "day_parts", kind = "date_parts", source = "day"),
                                 list(name = "stamp_parts", kind = "date_parts", source = "stamp")), dat)
  desc <- describe_feature_spec(state)$description
  expect_identical(desc[[1]], "the date as a number, year, month, day, day of week and day of year of day, computed by the model's date preprocessing")
  expect_identical(desc[[2]], "the date as a number, year, month, day, day of week, day of year and hour of stamp, computed by the model's date preprocessing")
  # A state fitted before the source type was recorded keeps the hedged text.
  state$features[[1]]$learned <- list()
  expect_match(describe_feature_spec(state)$description[[1]], "hour (date-time only) of day", fixed = TRUE)
})
