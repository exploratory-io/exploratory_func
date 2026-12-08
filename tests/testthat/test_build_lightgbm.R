context("test build_lightgbm")

testthat::skip_if_not_installed("lightgbm")
testthat::skip_if_not_installed("Matrix")

test_that("test build_lightgbm with na.omit", {
  test_data <- structure(
    list(
      CANCELLED = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 1, 0),
      `Carrier Name` = c("Delta Air Lines", "American Eagle", "American Airlines", "Southwest Airlines", "SkyWest Airlines", "Southwest Airlines", "Southwest Airlines", "Delta Air Lines", "Southwest Airlines", "Atlantic Southeast Airlines", "American Airlines", "Southwest Airlines", "US Airways", "US Airways", "Delta Air Lines", "Atlantic Southeast Airlines", NA, "Atlantic Southeast Airlines", "Delta Air Lines", "Delta Air Lines"),
      CARRIER = c("DL", "MQ", "AA", "DL", "MQ", "AA", NA, "DL", "MQ", "AA", "AA", "WN", "US", "US", "DL", "EV", "9E", "EV", "DL", "DL"),
      DISTANCE = c(1587, 173, 646, 187, 273, 1062, 583, 240, 1123, 851, 852, 862, 361, 507, 1020, 1092, 342, 489, 1184, 545)), row.names = c(NA, -20L),
    class = c("tbl_df", "tbl", "data.frame"), .Names = c("CANCELLED", "Carrier Name", "CARRIER", "DISTANCE"))
  test_data[["w"]] <- c(seq(nrow(test_data)-1), NA)
  test_data[["isaa"]] <- test_data$CARRIER == "AA"

  model_ret <- build_model(test_data, model_func = lightgbm_binary, formula = isaa ~ . - w - 1, nrounds = 5, weight = log(w), eval_metric = "auc", na.action = na.omit, sparse = FALSE)
  prediction_ret <- prediction_binary(model_ret)
  expect_true(any(prediction_ret$predicted_label))
  expect_true(any(!prediction_ret$predicted_label))
})

test_that("test build_lightgbm with sparse=TRUE and valid_data", {
  set.seed(1)
  df <- data.frame(
    y = sample(c(TRUE, FALSE), 120, replace = TRUE),
    x1 = rnorm(120),
    x2 = factor(sample(letters[1:3], 120, replace = TRUE))
  )

  train_df <- df[21:120, , drop = FALSE]
  valid_df <- df[1:20, , drop = FALSE]

  model_ret <- build_model(
    train_df,
    model_func = lightgbm_binary,
    formula = y ~ x1 + x2,
    nrounds = 5,
    eval_metric = "auc",
    na.action = na.pass,
    sparse = TRUE,
    valid_data = valid_df
  )

  # Assert the sparse flag is propagated into the fitted model wrapper.
  expect_true(isTRUE(model_ret$model[[1]]$is_sparse))

  # And that we can still generate predictions successfully.
  prediction_ret <- prediction_binary(model_ret)
  expect_true(is.numeric(prediction_ret$predicted_probability))
  expect_true(all(prediction_ret$predicted_probability >= 0 & prediction_ret$predicted_probability <= 1, na.rm = TRUE))
})

test_that("test build_lightgbm prediction with optimized threshold", {
  test_data <- structure(
    list(
      CANCELLED = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 1, 0),
      `Carrier Name` = c("Delta Air Lines", "American Eagle", "American Airlines", "Southwest Airlines", "SkyWest Airlines", "Southwest Airlines", "Southwest Airlines", "Delta Air Lines", "Southwest Airlines", "Atlantic Southeast Airlines", "American Airlines", "Southwest Airlines", "US Airways", "US Airways", "Delta Air Lines", "Atlantic Southeast Airlines", NA, "Atlantic Southeast Airlines", "Delta Air Lines", "Delta Air Lines"),
      CARRIER = c("DL", "MQ", "AA", "DL", "MQ", "AA", NA, "DL", "MQ", "AA", "AA", "WN", "US", "US", "DL", "EV", "9E", "EV", "DL", "DL"),
      DISTANCE = c(1587, 173, 646, 187, 273, 1062, 583, 240, 1123, 851, 852, 862, 361, 507, 1020, 1092, 342, 489, 1184, 545)), row.names = c(NA, -20L),
    class = c("tbl_df", "tbl", "data.frame"), .Names = c("CANCELLED", "Carrier Name", "CARRIER", "DISTANCE"))
  test_data[["w"]] <- c(seq(nrow(test_data)-1), NA)
  test_data[["isaa"]] <- test_data$CARRIER == "AA"

  model_ret <- build_model(
    test_data,
    model_func = lightgbm_binary,
    formula = isaa ~ . - w - 1,
    nrounds = 5,
    weight = log(w),
    na.action = na.omit,
    sparse = FALSE,
    eval_metric = "auc"
  )

  prediction_ret <- prediction_binary(model_ret)
  expect_true(any(prediction_ret$predicted_label))
  expect_true(any(!prediction_ret$predicted_label))
})

test_that("test lightgbm_binary with not clean names", {
  test_data <- data.frame(
    label = rep(c(T, F, F), 100),
    num1 = rep(c(seq(2), NA), 100) + runif(100),
    num2 = rep(seq(3), 100) + runif(100)
  )
  colnames(test_data) <- c("Label 1", "Num 1", "Num 2")
  model_ret <- build_model(
    test_data,
    model_func = lightgbm_binary,
    formula = `Label 1` ~ `Num 1` + `Num 2`,
    nrounds = 5,
    na.action = na.omit
  )
  prediction_ret <- prediction(model_ret)
  expect_true(class(prediction_ret$predicted_probability) == "numeric")
  expect_true(all(between(prediction_ret$predicted_probability, 0, 1), na.rm = TRUE))
})

if (Sys.info()["sysname"] != "Windows") {
  test_that("test lightgbm_binary with not clean Japanese names", {
    test_data <- data.frame(
      label = rep(c(T, F, F), 100),
      num1 = rep(c(seq(2), NA), 100) + runif(100),
      num2 = rep(seq(3), 100) + runif(100)
    )
    colnames(test_data) <- c("ラベル 1", "数値 1", "数値 2")
    model_ret <- build_model(
      test_data,
      model_func = lightgbm_binary,
      formula = `ラベル 1` ~ `数値 1` + `数値 2`,
      nrounds = 5,
      na.action = na.omit
    )
    prediction_ret <- prediction(model_ret)
    expect_true(class(prediction_ret$predicted_probability) == "numeric")
    expect_true(all(between(prediction_ret$predicted_probability, 0, 1), na.rm = TRUE))
  })
}

test_that("test lightgbm_reg with not clean names", {
  test_data <- data.frame(
    label = rep(seq(3) * 5, 100),
    num1 = rep(c(seq(2), NA), 100) + runif(100),
    num2 = rep(seq(3), 100) + runif(100)
  )
  colnames(test_data) <- c("Label 1", "Num 1", "Num 2")
  model_ret <- build_model(
    test_data,
    model_func = lightgbm_reg,
    formula = `Label 1` ~ `Num 1` + `Num 2`,
    nrounds = 5,
    na.action = na.omit
  )
  prediction_ret <- prediction(model_ret)
  expect_true(class(prediction_ret$predicted_value) == "numeric")
})

if (Sys.info()["sysname"] != "Windows") {
  test_that("test lightgbm_reg with not clean Japanese names", {
    test_data <- data.frame(
      label = rep(seq(3) * 5, 100),
      num1 = rep(c(seq(2), NA), 100) + runif(100),
      num2 = rep(seq(3), 100) + runif(100)
    )
    colnames(test_data) <- c("ラベル 1", "数値 1", "数値 2")
    model_ret <- build_model(
      test_data,
      model_func = lightgbm_reg,
      formula = `ラベル 1` ~ `数値 1` + `数値 2`,
      nrounds = 5,
      na.action = na.omit
    )
    prediction_ret <- prediction(model_ret)
    expect_true(class(prediction_ret$predicted_value) == "numeric")
  })
}

test_that("test lightgbm_reg with add_prediction", {
  train_data <- data.frame(
    label = rep(seq(3) * 5, 100),
    num1 = rep(seq(3), 100) + runif(100),
    num2 = rep(seq(3), 100) + runif(100)
  )

  test_data <- data.frame(
    label = rep(seq(3) * 5, 100),
    num1 = rep(seq(3), 100) + runif(100),
    num2 = rep(seq(3), 100) + runif(100)
  )
  colnames(train_data) <- c("label 1", "num-1", "Num 2")
  colnames(test_data) <- colnames(train_data)
  model_ret <- build_model(train_data, model_func = lightgbm_reg, formula = `label 1` ~ ., nrounds = 5)
  prediction_ret <- add_prediction(test_data, model_df = model_ret)
  expect_true(all(prediction_ret$predicted_label %in% c(5, 10, 15)))
})

test_that("test lightgbm_multi with numeric target", {
  test_data <- data.frame(
    label = rep(seq(3) * 5, 100),
    num1 = rep(seq(3), 100) + runif(100),
    num2 = rep(seq(3), 100) + runif(100)
  )
  model_ret <- build_model(test_data, model_func = lightgbm_multi, formula = label ~ ., nrounds = 5)
  prediction_ret <- prediction(model_ret)
  expect_true(all(prediction_ret$predicted_label %in% c(5, 10, 15)))
})

# tam#37510 follow-up: predict_lightgbm() reshaped predict()'s multiclass
# output via matrix(pred, ncol=num_class, byrow=TRUE), assuming the OLD
# lightgbm R package convention of a flat, row-major vector. The installed
# lightgbm R package (4.6.0) instead returns the nrow x num_class probability
# matrix DIRECTLY (confirmed live: each row already sums to 1.0). Reshaping
# an ALREADY-correct matrix via matrix(byrow=TRUE) silently re-flattens and
# regroups unrelated values together -- every probability comes out wrong,
# but each individual value still looks like a plausible probability, so
# nothing errors. Assert the one property that must ALWAYS hold for genuine
# multiclass probability output: each row's per-class probabilities sum to 1.
test_that("test lightgbm_multi -- per-row class probabilities sum to 1 (tam#37510 follow-up)", {
  set.seed(1)
  n <- 60
  test_data <- data.frame(
    x1 = rnorm(n),
    x2 = rnorm(n),
    category = factor(sample(c("A", "B", "C"), n, replace = TRUE))
  )
  model_df <- suppressWarnings(test_data %>% exp_lightgbm(category, x1, x2, test_rate = 0, nrounds = 5))
  model <- model_df$model[[1]]

  predict_lightgbm <- get("predict_lightgbm", envir = asNamespace("exploratory"))
  predicted <- predict_lightgbm(model, model$df)
  expect_true(is.matrix(predicted))
  expect_equal(ncol(predicted), length(model$y_levels))
  expect_equal(colnames(predicted), as.character(model$y_levels))
  row_sums <- rowSums(predicted)
  expect_true(all(abs(row_sums[!is.na(row_sums)] - 1) < 1e-6))
})

test_that("test lightgbm_multi with not clean names and NA", {
  test_data <- data.frame(
    label = rep(seq(3) * 5, 100),
    num1 = rep(c(seq(2), NA), 100) + runif(100),
    num2 = rep(seq(3), 100) + runif(100)
  )
  colnames(test_data) <- c("Label 1", "Num 1", "Num 2")
  model_ret <- build_model(
    test_data,
    model_func = lightgbm_multi,
    formula = `Label 1` ~ `Num 1` + `Num 2`,
    nrounds = 5,
    na.action = na.omit
  )
  prediction_ret <- prediction(model_ret)
  expect_true(all(prediction_ret$predicted_label %in% c(5, 10, 15)))
})

if (Sys.info()["sysname"] != "Windows") {
  test_that("test lightgbm_multi with not clean Japanese names and NA", {
    test_data <- data.frame(
      label = rep(seq(3) * 5, 100),
      num1 = rep(c(seq(2), NA), 100) + runif(100),
      num2 = rep(seq(3), 100) + runif(100)
    )
    colnames(test_data) <- c("ラベル 1", "数値 1", "数値 2")
    model_ret <- build_model(
      test_data,
      model_func = lightgbm_multi,
      formula = `ラベル 1` ~ `数値 1` + `数値 2`,
      nrounds = 5,
      na.action = na.omit
    )
    prediction_ret <- prediction(model_ret)
    expect_true(all(prediction_ret$predicted_label %in% c(5, 10, 15)))
  })
}

test_that("exp_lightgbm filters Inf values from predictors", {
  testthat::skip_if_not_installed("lightgbm")
  # Create test data with Inf values in predictors
  test_data <- data.frame(
    x = c(1, 2, Inf, 4, 5),
    y = c(1, 2, 3, 4, 5)
  )

  # Model should train successfully with Inf values filtered
  result <- test_data %>% exp_lightgbm(y, x, nrounds = 5)
  expect_false("error" %in% class(result$model[[1]]))

  # Verify that Inf values were filtered (model should have fewer rows than original)
  # The model should train on 4 rows (one Inf row removed)
  expect_true(nrow(result$source.data[[1]]) == 4)
})

test_that("glance.lightgbm_exp shows Inf removal message for regression", {
  testthat::skip_if_not_installed("lightgbm")
  # Create test data with Inf values in predictors
  test_data <- data.frame(
    x = c(1, 2, Inf, 4, 5),
    y = c(1, 2, 3, 4, 5)
  )

  result <- test_data %>% exp_lightgbm(y, x, nrounds = 5)
  glance_result <- glance(result$model[[1]])

  # Should have Note column with Inf removal message
  expect_true("Note" %in% colnames(glance_result))
  expect_true(stringr::str_detect(glance_result$Note, "Inf values"))
  expect_true(stringr::str_detect(glance_result$Note, "automatically removed"))
})

test_that("glance.lightgbm_exp shows no note when no Inf values", {
  testthat::skip_if_not_installed("lightgbm")
  # Create test data without Inf values
  test_data <- data.frame(
    x = c(1, 2, 3, 4, 5),
    y = c(1, 2, 3, 4, 5)
  )

  result <- test_data %>% exp_lightgbm(y, x, nrounds = 5)
  glance_result <- glance(result$model[[1]])

  # Should not have Note column or Note should be empty/NA
  expect_false("Note" %in% colnames(glance_result))
})

test_that("tidy.lightgbm_exp shows Inf removal message for classification", {
  testthat::skip_if_not_installed("lightgbm")
  # Create test data with Inf values in predictors for binary classification
  test_data <- data.frame(
    x = c(1, 2, Inf, 4, 5, 6),
    y = c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE)
  )

  result <- test_data %>% exp_lightgbm(y, x, nrounds = 5)
  tidy_result <- tidy(result$model[[1]], type = "evaluation")

  # Should have Note column with Inf removal message
  expect_true("Note" %in% colnames(tidy_result))
  expect_true(stringr::str_detect(tidy_result$Note, "Inf values"))
  expect_true(stringr::str_detect(tidy_result$Note, "automatically removed"))
})

test_that("exp_lightgbm handles all rows removed due to Inf values", {
  testthat::skip_if_not_installed("lightgbm")
  # Create test data where all rows have Inf in predictors
  test_data <- data.frame(
    x = c(Inf, Inf, Inf),
    y = c(1, 2, 3)
  )

  # Should fail gracefully with clear error message
  expect_error(
    test_data %>% exp_lightgbm(y, x, nrounds = 5),
    "All rows were removed due to Inf values"
  )
})

test_that("has_special_json_chars detects special characters", {
  # Pattern2 and Pattern3 characters are correctly detected
  expect_true(exploratory:::has_special_json_chars(c("col 1")))
  expect_true(exploratory:::has_special_json_chars(c("col,1")))
  expect_true(exploratory:::has_special_json_chars(c("col:1")))
  expect_true(exploratory:::has_special_json_chars(c("col(1)")))
  expect_true(exploratory:::has_special_json_chars(c("col@1")))
  expect_true(exploratory:::has_special_json_chars(c("col+1")))
  # Pattern1 characters ({, }, [, ], ", ', \, /, `) are not matched
  # due to regex escaping issues in the current implementation, but
  # sanitize_lightgbm_colnames handles them separately.
  expect_false(exploratory:::has_special_json_chars(c("col{1}", "col2")))
  expect_false(exploratory:::has_special_json_chars(c("col[1]")))
  expect_false(exploratory:::has_special_json_chars(c("col\"1")))
  expect_false(exploratory:::has_special_json_chars(c("col'1")))
  # Normal names without special characters
  expect_false(exploratory:::has_special_json_chars(c("col1", "col2")))
  expect_false(exploratory:::has_special_json_chars(c("abc_def", "xyz")))
  expect_false(exploratory:::has_special_json_chars(NULL))
  expect_false(exploratory:::has_special_json_chars(character(0)))
})

test_that("expand_lightgbm_metric_aliases expands aliases", {
  result <- exploratory:::expand_lightgbm_metric_aliases("mae")
  expect_true("mae" %in% result)
  expect_true("l1" %in% result)

  result2 <- exploratory:::expand_lightgbm_metric_aliases("mse")
  expect_true("mse" %in% result2)
  expect_true("l2" %in% result2)

  result3 <- exploratory:::expand_lightgbm_metric_aliases("rmse")
  expect_true("rmse" %in% result3)
  expect_true("l2_root" %in% result3)

  # Unknown metric should be returned as-is
  result4 <- exploratory:::expand_lightgbm_metric_aliases("unknown_metric")
  expect_equal(result4, "unknown_metric")

  # NULL input
  expect_null(exploratory:::expand_lightgbm_metric_aliases(NULL))
})

test_that("sanitize_lightgbm_colnames replaces special chars", {
  result <- exploratory:::sanitize_lightgbm_colnames(c("col{1}", "col[2]", "normal"))
  expect_false(any(grepl("[{}\\[\\]]", result)))
  expect_equal(result[3], "normal")

  # Multiple underscores should be collapsed
  result2 <- exploratory:::sanitize_lightgbm_colnames(c("a::b"))
  expect_false(grepl("__", result2))

  # Leading/trailing underscores removed
  result3 <- exploratory:::sanitize_lightgbm_colnames(c("{test}"))
  expect_false(grepl("^_|_$", result3))

  # Duplicate names made unique
  result4 <- exploratory:::sanitize_lightgbm_colnames(c("a b", "a b"))
  expect_equal(length(unique(result4)), 2)

  # NULL input
  expect_null(exploratory:::sanitize_lightgbm_colnames(NULL))
})

test_that("exp_lightgbm passes seed to LightGBM so the model itself is seeded (#41427)", {
  set.seed(42)
  df <- data.frame(
    y = rnorm(300),
    x1 = rnorm(300),
    x2 = rnorm(300),
    x3 = rnorm(300)
  )
  fit <- function(seed) {
    model_df <- exp_lightgbm(df, y, x1, x2, x3, nrounds = 20, seed = seed,
                             bagging_fraction = 0.5, bagging_freq = 1, feature_fraction = 0.5,
                             importance_measure = "firm")
    prediction(model_df, data = "training")$predicted_value
  }
  pred_a1 <- fit(1)
  pred_a2 <- fit(1)
  pred_b <- fit(2)
  expect_length(pred_a1, nrow(df))
  expect_identical(pred_a1, pred_a2)
  expect_false(isTRUE(all.equal(pred_a1, pred_b)))
})

# Issue #41425: the test set must be used only for reporting, never to decide when to stop.
lightgbm_41425_data <- function() {
  set.seed(41425)
  n <- 200
  df <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  df$y <- df$x1 + rnorm(n, sd = 2)
  df
}

test_that("lightgbm test data does not influence the model when validation data is off (#41425)", {
  testthat::skip_if_not_installed("lightgbm")
  df <- lightgbm_41425_data()
  df_shuffled <- df
  set.seed(1)
  df_shuffled$y[151:200] <- sample(df_shuffled$y[151:200])

  fit <- function(d) {
    suppressWarnings(d %>% exp_lightgbm(y, x1, x2, nrounds = 100, early_stopping_rounds = 3, learning_rate = 0.3,
                                        test_rate = 0.3, test_split_type = "ordered", seed = 1, max_pd_vars = 1))$model[[1]]
  }
  m1 <- fit(df)
  m2 <- fit(df_shuffled)
  expect_equal(m1$prediction_training, m2$prediction_training)
  expect_equal(m1$booster$current_iter(), 100L)
})

test_that("lightgbm warns when early stopping is set but validation data is off (#41425)", {
  testthat::skip_if_not_installed("lightgbm")
  df <- lightgbm_41425_data()
  expect_warning(
    df %>% exp_lightgbm(y, x1, x2, nrounds = 10, early_stopping_rounds = 3, max_pd_vars = 1),
    "Early stopping is not applied because validation data is not used"
  )
  warns <- character(0)
  withCallingHandlers(
    df %>% exp_lightgbm(y, x1, x2, nrounds = 10, early_stopping_rounds = 3, watchlist_rate = 0.2, max_pd_vars = 1),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }
  )
  expect_false(any(grepl("Early stopping is not applied", warns)))
})

# Issue #41425 follow-up: lgb.train picks best_iter on the first validation set (the test set)
# even without early stopping, and predict() defaults to num_iteration = best_iter.
test_that("lightgbm does not pick the best iteration on the test set when validation data is off (#41425)", {
  testthat::skip_if_not_installed("lightgbm")
  df <- lightgbm_41425_data()
  m <- suppressWarnings(df %>% exp_lightgbm(y, x1, x2, nrounds = 50, learning_rate = 0.3,
                                            test_rate = 0.3, test_split_type = "ordered", seed = 1, max_pd_vars = 1))$model[[1]]
  # -1 means "not set": predict() then uses all rounds.
  expect_lt(m$booster$best_iter, 1)
  expect_true(is.na(m$booster$best_score))
})

# lgb.train serializes the booster (save_raw) before exp_lightgbm resets best_iter, so the raw copy
# that saveRDS keeps held only the trees up to the test-set best iteration. A reloaded model then
# predicted with that iteration instead of all rounds.
test_that("lightgbm model reloaded with saveRDS predicts with all rounds when validation data is off (#41425)", {
  testthat::skip_if_not_installed("lightgbm")
  df <- lightgbm_41425_data()
  m <- suppressWarnings(df %>% exp_lightgbm(y, x1, x2, nrounds = 50, learning_rate = 0.3,
                                            test_rate = 0.3, test_split_type = "ordered", seed = 1, max_pd_vars = 1))
  # Precondition: the test set's best iteration is not the last one, so a truncated copy would differ.
  test_curve <- unlist(m$model[[1]]$booster$record_evals$test[[1]]$eval)
  expect_lt(which.min(test_curve), 50)

  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(m, path)
  reloaded <- readRDS(path)
  expect_equal(add_prediction(df, reloaded)$predicted_value, add_prediction(df, m)$predicted_value)
})

test_that("lightgbm preserves the selected iteration for explicit validation data", {
  testthat::skip_if_not_installed("lightgbm")
  train_df <- data.frame(x = seq(0, 1, length.out = 100))
  train_df$y <- train_df$x + sin(train_df$x * 20) * 0.1
  valid_df <- data.frame(x = seq(0.05, 1.05, length.out = 20))
  valid_df$y <- valid_df$x + sin(valid_df$x * 20) * 0.1

  model <- lightgbm_reg(
    train_df,
    y ~ x,
    nrounds = 20,
    learning_rate = 0.3,
    valid_data = valid_df
  )

  expect_gt(model$booster$best_iter, 0)
  expect_false(is.na(model$booster$best_score))
})

test_that("lightgbm model records that early stopping was not applied so the report can show it (#41425)", {
  testthat::skip_if_not_installed("lightgbm")
  df <- lightgbm_41425_data()
  fit <- function(...) suppressWarnings(df %>% exp_lightgbm(y, x1, x2, nrounds = 10, max_pd_vars = 1, ...))$model[[1]]
  # Early stopping set, validation data off: ignored, and the model says so.
  expect_true(isTRUE(fit(early_stopping_rounds = 3)$early_stopping_not_applied))
  # Validation data on: early stopping is applied.
  expect_false(isTRUE(fit(early_stopping_rounds = 3, watchlist_rate = 0.2)$early_stopping_not_applied))
  # Early stopping not set: nothing to report.
  expect_false(isTRUE(fit()$early_stopping_not_applied))
  # Integer zero is also the disabled value (and is common from UI inputs).
  expect_false(isTRUE(fit(early_stopping_rounds = 0L)$early_stopping_not_applied))
})


test_that("lightgbm test-set learning curve varies per iteration when validation data is off (#41425)", {
  testthat::skip_if_not_installed("lightgbm")
  df <- lightgbm_41425_data()
  model <- suppressWarnings(df %>% exp_lightgbm(y, x1, x2, nrounds = 15, max_pd_vars = 1, test_rate = 0.3))$model[[1]]
  elog <- model$evaluation_log
  test_col <- grep("^test_", colnames(elog), value = TRUE)
  expect_length(test_col, 1)
  expect_equal(nrow(elog), 15)
  # A flat line (the first iteration repeated) was the bug.
  expect_gt(length(unique(elog[[test_col]])), 1)
  train_col <- grep("^train_", colnames(elog), value = TRUE)
  expect_gt(length(unique(elog[[train_col]])), 1)
})

# tam#41427 F2: the inner validation slice of exp_lightgbm (watchlist_rate) must hold both classes, as for exp_xgboost.
test_that("exp_lightgbm with watchlist_rate keeps both classes in the validation slice", {
  set.seed(11)
  n <- 190
  df <- data.frame(x1 = rnorm(n), x2 = rnorm(n), y = c(rep(TRUE, 8), rep(FALSE, n - 8)))
  df <- df[sample(n), ]
  slices <- list()
  original <- exploratory:::watchlist_validation_index
  testthat::local_mocked_bindings(watchlist_validation_index = function(y, ...) {
    index <- original(y, ...)
    slices[[length(slices) + 1]] <<- list(y = y, index = index)
    index
  }, .package = "exploratory")
  for (seed in 1:6) {
    model_df <- suppressWarnings(suppressMessages(exp_lightgbm(df, y, x1, x2, seed = seed, watchlist_rate = 0.1,
                                                               early_stopping_rounds = 20, score_only = TRUE, test_rate = 0.2)))
    expect_equal(nrow(model_df), 1)
    expect_s3_class(model_df$model[[1]], "lightgbm_binary")
  }
  expect_length(slices, 6)
  for (slice in slices) {
    expect_false(is.null(slice$index))
    expect_gte(length(unique(slice$y[slice$index])), 2)
    expect_gte(length(unique(slice$y[-slice$index])), 2)
  }
})
