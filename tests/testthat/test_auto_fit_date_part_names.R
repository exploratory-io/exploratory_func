# tam#41427: Auto Fit names date parts with the rule of the column settings dialog
# (<date>_y, <date>_m, <date>_dom, <date>_dow, ...), not <date>_m_ / <date>_w_.
context("Auto Fit date part names")

DP_STRESS <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
DP_SHORT <- c("_abs", "_dow", "_dom", "_doy", "_m", "_y")
DP_LEGACY <- c("_abs_time", "_w_", "_day_of_month", "_day_of_year", "_m_", "_year")

date_part_data <- function(n = 150) {
  set.seed(21)
  dat <- data.frame(x = rnorm(n))
  dat[["入社日"]] <- as.Date("2020-01-01") + sample(0:700, n, replace = TRUE)
  dat[[DP_STRESS]] <- as.POSIXct("2021-01-01", tz = "UTC") + sample(0:2000, n, replace = TRUE) * 3600
  dat[["入社日_m"]] <- rnorm(n) # Collides with the month part of 入社日.
  dat$y <- dat$x + as.integer(format(dat[["入社日"]], "%m")) / 6 + rnorm(n, sd = 0.2)
  dat
}

fit_date_parts <- function(fn, dat, short, features = NULL) {
  split <- list(method = "random", test_rate = 0.2, seed = 1)
  if (short) split$date_part_names <- "short"
  suppressWarnings(suppressMessages(
    fn(dat, y, x, `入社日`, `入社日_m`, !!rlang::sym(DP_STRESS), split = split, features = features, seed = 1)))
}

date_part_feature_specs <- function() {
  list(list(name = "dp_hire", kind = "date_parts", source = "入社日", params = list()),
       list(name = "dp_stress", kind = "date_parts", source = DP_STRESS, params = list()))
}

legacy_fixture <- function() readRDS(test_path("fixtures", "auto_fit_legacy_date_parts.rds"))

test_that("the short names follow the column settings dialog, dodge an existing column and keep symbols", {
  dat <- date_part_data(10)
  names <- date_part_short_names(dat, c("x", "入社日", "入社日_m", DP_STRESS))
  expect_identical(names(names), c("入社日", DP_STRESS))
  # 入社日_m is already a column, so the month part is 入社日_m_2.
  expect_identical(unname(names[["入社日"]]), c("入社日_abs", "入社日_dow", "入社日_dom", "入社日_doy", "入社日_m_2", "入社日_y"))
  expect_identical(names(names[["入社日"]]), c("abs", "dow", "dom", "doy", "m", "y"))
  # A date-time also gets the hour.
  expect_identical(unname(names[[DP_STRESS]]), paste0(DP_STRESS, c(DP_SHORT, "_hr")))
})

for (model in c("xgboost", "random_forest")) {
  fn <- if (model == "xgboost") exp_xgboost else calc_feature_imp
  test_that(paste(model, "names date parts the short way only when the split asks, and fits the same model"), {
    dat <- date_part_data()
    legacy <- fit_date_parts(fn, dat, short = FALSE)
    short <- fit_date_parts(fn, dat, short = TRUE)
    legacy_map <- legacy$model[[1]]$terms_mapping
    short_map <- short$model[[1]]$terms_mapping
    # Same cleaned columns, only the display names differ.
    expect_identical(names(short_map), names(legacy_map))
    expect_true(all(paste0("入社日", DP_LEGACY) %in% legacy_map))
    expect_true(all(c("入社日_abs", "入社日_dow", "入社日_dom", "入社日_doy", "入社日_m_2", "入社日_y") %in% short_map))
    expect_true(all(paste0(DP_STRESS, c(DP_SHORT, "_hr")) %in% short_map))
    expect_false(any(grepl("_w_$|_m_$|_abs_time$|_day_of_|_year$|_hour$", short_map)))
    expect_false(anyDuplicated(short_map) > 0)
    # The name is all that changes: the predictions and importance values are the same.
    pred <- function(m) suppressWarnings(m %>% prediction(data = "test") %>% dplyr::pull(predicted_value))
    expect_equal(pred(short), pred(legacy))
    imp <- function(m) {
      d <- suppressWarnings(m %>% tidy_rowwise(model, type = "importance"))
      stats::setNames(d$importance, as.character(d$variable))
    }
    legacy_imp <- imp(legacy)
    short_imp <- imp(short)
    rename <- stats::setNames(unname(short_map), unname(legacy_map))
    expect_equal(short_imp[rename[names(legacy_imp)]], stats::setNames(unname(legacy_imp), rename[names(legacy_imp)]))
  })

  test_that(paste(model, "with short date part names predicts new data and records the names in its feature state"), {
    dat <- date_part_data()
    m <- fit_date_parts(fn, dat, short = TRUE, features = date_part_feature_specs())
    state <- m$model[[1]]$feature_spec_state
    expect_identical(feature_importance_columns(state$features[[1]]),
                     c("入社日_abs", "入社日_dow", "入社日_dom", "入社日_doy", "入社日_m_2", "入社日_y"))
    new_data <- dat[1:20, ]
    predicted <- suppressWarnings(add_prediction(new_data, model_df = m))
    expect_equal(nrow(predicted), 20)
    expect_true(all(is.finite(predicted$predicted_value)))
    # The user's own 入社日_m column is left as it was.
    expect_equal(predicted[["入社日_m"]], new_data[["入社日_m"]])
  })
}

test_that("other callers keep the original names: no split field means no change", {
  dat <- date_part_data()
  m <- suppressWarnings(suppressMessages(exp_xgboost(dat, y, x, `入社日`, test_rate = 0.2, features = date_part_feature_specs()[1])))
  expect_true(all(paste0("入社日", DP_LEGACY) %in% m$model[[1]]$terms_mapping))
  expect_null(m$model[[1]]$date_part_columns)
  expect_null(m$model[[1]]$feature_spec_state$features[[1]]$learned$columns)
  expect_error(exp_xgboost(dat, y, x, `入社日`, split = list(method = "random", date_part_names = "long")),
               "date_part_names must be \"short\"")
})

test_that("exp_auto_fit shows short names in importance, features and recipes, and the recipe replays the score", {
  dat <- date_part_data()
  result <- suppressWarnings(suppressMessages(
    exp_auto_fit(dat, y, x, `入社日`, `入社日_m`, !!rlang::sym(DP_STRESS), models = "xgboost", cv_folds = 2,
                 trials_per_model = 1, automatic_features = "date_parts", feature_selection = "none",
                 time_limit = 120, seed = 1)))
  expect_identical(result$settings$date_part_names, "short")
  winner_imp <- tidy_auto_fit(result, type = "winner_importance", pretty.name = FALSE)
  expect_true("入社日_m_2" %in% winner_imp$feature)
  expect_true("入社日_m" %in% winner_imp$feature) # The user's own column.
  expect_false(any(grepl("_w_$|_m_$|_abs_time$|_day_of_|_year$|_hour$", winner_imp$feature)))
  features <- tidy_auto_fit(result, type = "features", pretty.name = FALSE)
  expect_true(all(is.finite(features$importance_mean)))
  # Every candidate, the baseline (no feature spec) included, replays with the short names and its score.
  for (candidate in result$leaderboard$candidate_index[result$leaderboard$status == "ok"]) {
    recipe <- jsonlite::fromJSON(auto_fit_recipe_args(result, candidate), simplifyVector = FALSE)
    expect_identical(recipe$split$date_part_names, "short")
    model_df <- suppressWarnings(suppressMessages(rlang::exec(
      exp_xgboost, df = dat, target = rlang::sym("y"), rlang::sym("x"), rlang::sym("入社日"), rlang::sym("入社日_m"),
      rlang::sym(DP_STRESS), !!!recipe$args[!vapply(recipe$args, is.null, logical(1))],
      split = as.character(jsonlite::toJSON(recipe$split, auto_unbox = TRUE, digits = I(17))),
      features = as.character(jsonlite::toJSON(recipe$features, auto_unbox = TRUE, digits = I(17))))))
    expect_true("入社日_m_2" %in% model_df$model[[1]]$terms_mapping)
    if (!is.null(recipe$expected$holdout_score)) {
      evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df))
      score <- evaluation[[recipe$expected$column]][evaluation$is_test_data %in% TRUE][[1]]
      expect_equal(score, recipe$expected$holdout_score, tolerance = 1e-6)
    }
  }
})

test_that("a 17.0.19 Auto Fit result keeps its original names in every table, and its recipes replay them", {
  fixture <- legacy_fixture()
  result <- fixture$result
  expect_null(result$settings$date_part_names)
  winner_imp <- tidy_auto_fit(result, type = "winner_importance", pretty.name = FALSE)
  expect_true("入社日_m_" %in% winner_imp$feature)
  expect_true(all(winner_imp$origin[winner_imp$feature %in% paste0("入社日", DP_LEGACY)] == "Auto"))
  features <- tidy_auto_fit(result, type = "features", pretty.name = FALSE)
  expect_true(all(is.finite(features$importance_mean)))
  expect_match(features$description[features$feature == "auto_入社日_date_parts"], "day of year of 入社日", fixed = TRUE)
  # "Create analytics" from the winner: the recipe has no date_part_names, so the analytics keeps the
  # original names, and it scores what the leaderboard says.
  winner <- result$leaderboard$candidate_index[result$leaderboard$rank %in% 1L]
  recipe <- jsonlite::fromJSON(auto_fit_recipe_args(result, winner), simplifyVector = FALSE)
  expect_null(recipe$split$date_part_names)
  model_df <- suppressWarnings(suppressMessages(rlang::exec(
    get(recipe[["function"]], mode = "function"), df = fixture$data, target = rlang::sym("y"),
    rlang::sym("x"), rlang::sym("入社日"), rlang::sym("stamp"), !!!recipe$args[!vapply(recipe$args, is.null, logical(1))],
    split = as.character(jsonlite::toJSON(recipe$split, auto_unbox = TRUE, digits = I(17))),
    features = as.character(jsonlite::toJSON(recipe$features, auto_unbox = TRUE, digits = I(17))))))
  expect_true("入社日_m_" %in% model_df$model[[1]]$terms_mapping)
  evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df))
  score <- evaluation[[recipe$expected$column]][evaluation$is_test_data %in% TRUE][[1]]
  expect_equal(score, result$winner$score, tolerance = 1e-6)
})

test_that("17.0.19 models with original date part names predict new data", {
  fixture <- legacy_fixture()
  new_data <- fixture$data[1:25, ]
  for (model in c("xgboost", "random_forest")) {
    m <- fixture[[model]]
    expect_true("入社日_m_" %in% m$model[[1]]$terms_mapping)
    expect_null(m$model[[1]]$date_part_columns)
    predicted <- suppressWarnings(add_prediction(new_data, model_df = m))
    expect_equal(nrow(predicted), 25)
    expect_true(all(is.finite(predicted$predicted_value)))
    # Predicting the training rows as new data gives the model's own training predictions.
    training <- suppressWarnings(m %>% prediction(data = "training"))
    again <- suppressWarnings(add_prediction(fixture$data, model_df = m))
    expect_equal(again$predicted_value[match(training$x, fixture$data$x)], training$predicted_value, tolerance = 1e-6)
  }
})
