# tam#41427 R-5 / AC4: auto_fit_recipe_args() gives the model call that "create analytics"
# runs for a leaderboard row. Replaying it the way tam does (auto_fit_prepare_data with
# split$prepare, then the model with split and features as JSON text) must reproduce the
# engine's holdout score.

RECIPE_STRESS <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
RECIPE_GROUP <- paste0(RECIPE_STRESS, " グループ")

auto_fit_recipe_data <- function(n = 240) {
  set.seed(42)
  dat <- data.frame(y = rnorm(n), x = rnorm(n), z = runif(n), check.names = FALSE)
  # Over 12 distinct values, so the stress-named column is the source of the automatic features.
  dat[[RECIPE_STRESS]] <- paste0("店舗_", sample(1:20, n, replace = TRUE))
  dat[[RECIPE_GROUP]] <- rep(paste0("g", 1:12), length.out = n)
  dat$is_test <- seq_len(n) %% 4 == 0
  dat$y <- dat$y + 2 * dat$x + (as.integer(factor(dat[[RECIPE_STRESS]])) %% 3)
  dat$y[c(3, 50, 51, 199)] <- NA # NA targets are dropped by the preparation.
  dat$won <- dat$y > 1
  dat
}

AUTO_FIT_RECIPE_PREDICTORS <- c("x", "z", RECIPE_STRESS)

run_recipe_auto_fit <- function(dat, model, target = "y", max_nrow = 50000, ...) {
  pred_syms <- setNames(lapply(AUTO_FIT_RECIPE_PREDICTORS, rlang::sym), AUTO_FIT_RECIPE_PREDICTORS)
  rlang::exec(
    exp_auto_fit, df = dat, target = rlang::sym(target), !!!pred_syms,
    models = model, test_rate = 0.25, cv_folds = 3, trials_per_model = 2,
    automatic_features = c("frequency_encoding", "target_encoding"), feature_selection = "none",
    time_limit = 300, seed = 7, max_nrow = max_nrow, ...
  )
}

# Replays a recipe the way tam does and returns the test score of the recipe's metric column:
# the RAW data frame and the split WITH prepare go to the model, which prepares the data itself.
replay_recipe <- function(dat, target, json) {
  recipe <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  expect_false(is.null(recipe$split$prepare))
  split <- recipe$split
  args <- recipe$args[!vapply(recipe$args, is.null, logical(1))]
  model_df <- rlang::exec(
    get(recipe[["function"]], mode = "function"), df = dat, target = rlang::sym(target),
    !!!lapply(AUTO_FIT_RECIPE_PREDICTORS, rlang::sym), !!!args,
    split = as.character(jsonlite::toJSON(split, auto_unbox = TRUE, digits = I(17))),
    features = as.character(jsonlite::toJSON(recipe$features, auto_unbox = TRUE, digits = I(17)))
  )
  evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df))
  evaluation[[recipe$expected$column]][evaluation$is_test_data %in% TRUE][[1]]
}

# The engine's own holdout fit of any candidate (the winner's is result$winner$score).
engine_holdout_score <- function(dat, target, result, candidate) {
  prepared <- auto_fit_prepare_data(dat, !!rlang::sym(target), max_nrow = result$max_nrow, seed = result$seed)
  metric <- list(name = result$metric$name, column = AUTO_FIT_METRICS[[result$metric$name]]$column)
  auto_fit_evaluate_holdout(prepared, target, AUTO_FIT_RECIPE_PREDICTORS, result$recipes[[candidate]],
                            result$holdout_row_ids, metric, result$max_nrow)$score
}

# AC4: the winner's recipe reproduces expected.holdout_score, and every ok candidate's recipe
# reproduces the engine's holdout fit of that candidate (search seeds and features included).
expect_recipes_replay <- function(dat, result, target = "y") {
  expect_true(is.finite(result$winner$score))
  ok <- result$leaderboard$candidate_index[result$leaderboard$status == "ok"]
  winner <- result$leaderboard$candidate_index[result$leaderboard$rank %in% 1L]
  expect_true(any(vapply(result$recipes[ok], function(r) length(r$features) > 0, logical(1))))
  for (candidate in ok) {
    json <- auto_fit_recipe_args(result, candidate)
    expected <- jsonlite::fromJSON(json, simplifyVector = FALSE)$expected
    replayed <- replay_recipe(dat, target, json)
    if (candidate == winner) {
      expect_equal(replayed, expected$holdout_score, tolerance = 1e-6)
      expect_equal(expected$holdout_score, result$winner$score, tolerance = 1e-12)
    } else {
      expect_null(expected$holdout_score)
      expect_equal(replayed, engine_holdout_score(dat, target, result, candidate), tolerance = 1e-6)
    }
  }
}

test_that("auto_fit_recipe_args returns the contract's JSON with full-digit numbers", {
  dat <- auto_fit_recipe_data()
  result <- run_recipe_auto_fit(dat, "xgboost", max_nrow = 200)
  expect_equal(result$max_nrow, 200)
  expect_equal(result$seed, 7)
  winner <- result$leaderboard$candidate_index[result$leaderboard$rank %in% 1L]
  for (candidate in result$leaderboard$candidate_index) {
    json <- auto_fit_recipe_args(result, candidate)
    expect_type(json, "character")
    expect_length(json, 1)
    recipe <- jsonlite::fromJSON(json, simplifyVector = FALSE)
    engine <- result$recipes[[candidate]]
    expect_identical(names(recipe), c("function", "args", "split", "features", "expected"))
    expect_identical(recipe[["function"]], "exp_xgboost")
    # The holdout fit's seed is the candidate's (run seed + trial for a search row); the
    # split and the preparation use the run seed.
    expect_equal(recipe$args$seed, engine$seed)
    expect_equal(recipe$args$nrounds_fixed, max(1L, as.integer(stats::median(engine$cv_rounds))))
    expect_equal(recipe$args$watchlist_rate, 0.1)
    expect_equal(recipe$args$early_stopping_rounds, 20)
    expect_equal(recipe$args$max_nrow, 200) # The model keeps every prepared row, as the engine's fits do.
    expect_false(is.null(recipe$args$eta)) # Sent even at the R default, which tam's default differs from.
    expect_false(is.null(recipe$args$nrounds))
    expect_length(intersect(names(recipe$args), c("split", "features", "score_only")), 0)
    for (key in names(engine$params)) {
      # Full digits, no rounding (JSON turns whole numbers into integers).
      expect_identical(as.numeric(recipe$args[[key]]), as.numeric(engine$params[[key]]))
    }
    expect_equal(recipe$split, list(method = "random", test_rate = 0.25, seed = 7,
                                    prepare = list(max_nrow = 200, seed = 7), date_part_names = "short"))
    expect_equal(recipe$expected$metric, "rmse")
    expect_equal(recipe$expected$column, "root_mean_square_error")
    if (candidate == winner) {
      expect_identical(recipe$expected$holdout_score, result$winner$score)
    } else {
      expect_null(recipe$expected$holdout_score)
      expect_match(json, "\"holdout_score\":null", fixed = TRUE)
    }
    if (length(engine$features) == 0) {
      expect_match(json, "\"features\":[]", fixed = TRUE)
    } else {
      expect_equal(vapply(recipe$features, function(f) f$source, character(1)),
                   rep(RECIPE_STRESS, length(engine$features)))
    }
  }
  baseline <- jsonlite::fromJSON(auto_fit_recipe_args(result, 1), simplifyVector = FALSE)
  # tam's default settings, which the baseline used (C12), not exp_xgboost's formals (10 rounds at eta 0.3).
  expect_equal(baseline$args$eta, 0.1)
  expect_equal(baseline$args$nrounds, 200)
})

test_that("auto_fit_recipe_args rejects a candidate without a recipe", {
  dat <- auto_fit_recipe_data()
  result <- run_recipe_auto_fit(dat, "xgboost")
  expect_error(auto_fit_recipe_args(result, 0), "candidate must be one candidate_index")
  expect_error(auto_fit_recipe_args(result, nrow(result$leaderboard) + 1), "candidate must be one candidate_index")
  broken <- result
  broken$leaderboard$status[broken$leaderboard$candidate_index == 2] <- "error"
  expect_error(auto_fit_recipe_args(broken, 2), "status error")
  partial <- auto_fit_partial_result(list())
  expect_error(auto_fit_recipe_args(partial, 1), "no recipes")
  expect_error(auto_fit_recipe_args(list(), 1), "exp_auto_fit result")
})

test_that("xgboost recipes replay the engine's holdout fit, unsampled and sampled", {
  dat <- auto_fit_recipe_data()
  unsampled <- run_recipe_auto_fit(dat, "xgboost")
  expect_gt(unsampled$max_nrow, nrow(dat)) # Only the NA targets are dropped.
  expect_recipes_replay(dat, unsampled)
  sampled <- run_recipe_auto_fit(dat, "xgboost", max_nrow = 200)
  expect_true(sampled$sampled)
  expect_recipes_replay(dat, sampled)
})

test_that("xgboost recipes replay every split method", {
  dat <- auto_fit_recipe_data()
  expect_recipes_replay(dat, run_recipe_auto_fit(dat, "xgboost", target = "won", test_split_type = "stratified",
                                                 max_nrow = 200), target = "won")
  expect_recipes_replay(dat, run_recipe_auto_fit(dat, "xgboost", test_split_type = "ordered"))
  grouped <- run_recipe_auto_fit(dat, "xgboost", test_split_type = "group", group_col = RECIPE_GROUP, max_nrow = 200)
  expect_equal(jsonlite::fromJSON(auto_fit_recipe_args(grouped, 1))$split$group_col, RECIPE_GROUP)
  expect_recipes_replay(dat, grouped)
  expect_recipes_replay(dat, run_recipe_auto_fit(dat, "xgboost", test_split_type = "column", split_col = "is_test"))
})

test_that("random forest recipes replay the engine's holdout fit, unsampled and sampled", {
  dat <- auto_fit_recipe_data()
  expect_recipes_replay(dat, run_recipe_auto_fit(dat, "random_forest"))
  expect_recipes_replay(dat, run_recipe_auto_fit(dat, "random_forest", max_nrow = 200))
})

test_that("lightgbm recipes replay the engine's holdout fit, unsampled and sampled", {
  skip_if_not_installed("lightgbm")
  dat <- auto_fit_recipe_data()
  expect_recipes_replay(dat, run_recipe_auto_fit(dat, "lightgbm"))
  expect_recipes_replay(dat, run_recipe_auto_fit(dat, "lightgbm", max_nrow = 200))
})

test_that("catboost recipes replay the engine's holdout fit, unsampled and sampled", {
  skip_if_not_installed("catboost")
  dat <- auto_fit_recipe_data()
  dat[[RECIPE_STRESS]] <- NULL # CatBoost gets no target encoding; keep a numeric-only fit fast.
  dat$x[c(5, 17, 60)] <- NA
  pred_syms <- rlang::syms(c("x", "z"))
  run <- function(max_nrow) {
    rlang::exec(exp_auto_fit, df = dat, target = rlang::sym("y"), !!!pred_syms, models = "catboost",
                test_rate = 0.25, cv_folds = 3, trials_per_model = 2, automatic_features = "missing_flag",
                feature_selection = "none", time_limit = 300, seed = 7, max_nrow = max_nrow)
  }
  for (result in list(run(50000), run(200))) {
    winner <- result$leaderboard$candidate_index[result$leaderboard$rank %in% 1L]
    json <- auto_fit_recipe_args(result, winner)
    recipe <- jsonlite::fromJSON(json, simplifyVector = FALSE)
    expect_equal(recipe$args$od_wait, 20)
    split <- recipe$split
    model_df <- rlang::exec(exp_catboost, df = dat, target = rlang::sym("y"), !!!pred_syms,
                            !!!recipe$args[!vapply(recipe$args, is.null, logical(1))],
                            split = as.character(jsonlite::toJSON(split, auto_unbox = TRUE, digits = I(17))),
                            features = as.character(jsonlite::toJSON(recipe$features, auto_unbox = TRUE, digits = I(17))))
    evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df))
    expect_equal(evaluation$root_mean_square_error[evaluation$is_test_data %in% TRUE][[1]],
                 recipe$expected$holdout_score, tolerance = 1e-6)
  }
})

test_that("the model functions take split and features as JSON text and as lists alike", {
  dat <- auto_fit_recipe_data()
  dat <- dat[!is.na(dat$y), , drop = FALSE]
  features <- list(list(name = paste0("auto_", RECIPE_STRESS, "_frequency"), kind = "frequency_encoding",
                        source = RECIPE_STRESS, params = list()))
  split <- list(method = "group", test_rate = 0.25, seed = 3, group_col = RECIPE_GROUP)
  split_json <- as.character(jsonlite::toJSON(split, auto_unbox = TRUE, digits = I(17)))
  features_json <- as.character(jsonlite::toJSON(features, auto_unbox = TRUE, digits = I(17)))
  score <- function(fn, split, features, ...) {
    model_df <- rlang::exec(fn, df = dat, target = rlang::sym("y"), !!!rlang::syms(AUTO_FIT_RECIPE_PREDICTORS),
                            split = split, features = features, seed = 5, ...)
    evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df))
    evaluation$root_mean_square_error[evaluation$is_test_data %in% TRUE][[1]]
  }
  fns <- list(exp_xgboost = list(nrounds = 20), calc_feature_imp = list(ntree = 50))
  if (requireNamespace("lightgbm", quietly = TRUE)) fns$exp_lightgbm <- list(nrounds = 20)
  if (requireNamespace("catboost", quietly = TRUE)) fns$exp_catboost <- list(iterations = 20)
  for (fn_name in names(fns)) {
    fn <- get(fn_name, mode = "function")
    from_list <- rlang::exec(score, fn, split, features, !!!fns[[fn_name]])
    expect_identical(rlang::exec(score, fn, split_json, features_json, !!!fns[[fn_name]]), from_list)
    # An empty features array is no features, as NULL is.
    expect_identical(rlang::exec(score, fn, split_json, "[]", !!!fns[[fn_name]]),
                     rlang::exec(score, fn, split, NULL, !!!fns[[fn_name]]))
    expect_error(rlang::exec(score, fn, "{\"method\":", NULL, !!!fns[[fn_name]]), "split is not valid JSON")
    expect_error(rlang::exec(score, fn, 3, NULL, !!!fns[[fn_name]]), "split must be NULL, a list with a method field, or JSON text of one")
    expect_error(rlang::exec(score, fn, "[1, 2]", NULL, !!!fns[[fn_name]]), "split JSON must be an object")
    expect_error(rlang::exec(score, fn, split_json, "{\"name\": \"a\"}", !!!fns[[fn_name]]),
                 "features JSON must be an array")
    expect_error(rlang::exec(score, fn, "{\"method\": \"random\", \"prepare\": {\"max_nrow\": 0, \"seed\": 1}}", NULL,
                             !!!fns[[fn_name]]), "split\\$prepare")
    expect_error(rlang::exec(score, fn, "{\"method\": \"random\", \"prepare\": {\"seed\": 1}}", NULL,
                             !!!fns[[fn_name]]), "split\\$prepare")
  }
})

# A split with prepare makes the model prepare the data itself (tam#41427 D18): the same
# rows, split and score as the engine, on the raw frame the user's step produces.
model_fns <- function() {
  fns <- list(exp_xgboost = list(nrounds = 20), calc_feature_imp = list(ntree = 50))
  if (requireNamespace("lightgbm", quietly = TRUE)) fns$exp_lightgbm <- list(nrounds = 20)
  if (requireNamespace("catboost", quietly = TRUE)) fns$exp_catboost <- list(iterations = 20)
  fns
}

test_that("split$prepare equals preparing the data first, for every model and split method", {
  dat <- auto_fit_recipe_data()
  splits <- list(
    list(method = "random", test_rate = 0.25, seed = 3),
    list(method = "stratified", test_rate = 0.25, seed = 3),
    list(method = "ordered", test_rate = 0.25),
    list(method = "group", test_rate = 0.25, seed = 3, group_col = RECIPE_GROUP),
    list(method = "column", split_col = "is_test")
  )
  for (fn_name in names(model_fns())) {
    fn <- get(fn_name, mode = "function")
    for (split in splits) {
      target <- if (split$method == "stratified") "won" else "y"
      for (max_nrow in c(50000, 150)) {
        prepared <- auto_fit_prepare_data(dat, !!rlang::sym(target), max_nrow = max_nrow, seed = 5)
        fit <- function(df, split) {
          model_df <- rlang::exec(fn, df = df, target = rlang::sym(target), !!!rlang::syms(AUTO_FIT_RECIPE_PREDICTORS),
                                  split = as.character(jsonlite::toJSON(split, auto_unbox = TRUE, digits = I(17))),
                                  seed = 5, !!!model_fns()[[fn_name]])
          evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df))
          list(model_df = model_df, score = evaluation$root_mean_square_error[evaluation$is_test_data %in% TRUE])
        }
        with_prepare <- fit(dat, c(split, list(prepare = list(max_nrow = max_nrow, seed = 5))))
        by_hand <- fit(prepared, split)
        label <- paste(fn_name, split$method, max_nrow)
        expect_identical(with_prepare$score, by_hand$score, label = label)
        # .row_id is neither a predictor nor an output column.
        source_data <- with_prepare$model_df$source.data[[1]]
        expect_true(is.data.frame(source_data) && nrow(source_data) > 0, label = label)
        expect_false(".row_id" %in% colnames(source_data), label = label)
        expect_false(".row_id" %in% colnames(suppressWarnings(rf_importance(with_prepare$model_df))), label = label)
      }
    }
  }
})

test_that("split$prepare removes NA targets and samples once, and a split without prepare is unchanged", {
  dat <- auto_fit_recipe_data()
  split_json <- "{\"method\":\"random\",\"test_rate\":0.25,\"seed\":3}"
  prep_json <- "{\"method\":\"random\",\"test_rate\":0.25,\"seed\":3,\"prepare\":{\"max_nrow\":100,\"seed\":9}}"
  run <- function(df, split) {
    exp_xgboost(df, y, x, z, nrounds = 10, split = split, seed = 5)
  }
  m <- run(dat, prep_json)
  # Prepare samples 100 of the rows, then drops the NA targets among them (the engine's order); the model's own 50000 does not resample.
  expect_equal(nrow(m$source.data[[1]]), nrow(auto_fit_prepare_data(dat, y, max_nrow = 100, seed = 9)))
  expect_lt(nrow(m$source.data[[1]]), 100)
  expect_false(anyNA(m$source.data[[1]]$y))
  # Without prepare the model sees exactly the rows it is given, as before.
  clean <- dat[!is.na(dat$y), , drop = FALSE]
  expect_equal(nrow(run(clean, split_json)$source.data[[1]]), nrow(clean))
  # NA targets stay for the model to drop on its own when there is no prepare.
  expect_identical(run(dat, split_json)$source.data[[1]], run(clean, split_json)$source.data[[1]])
  expect_false(".row_id" %in% colnames(m$source.data[[1]]))
})

test_that("a model trained with split$prepare predicts new data without sampling", {
  dat <- auto_fit_recipe_data()
  prep_json <- "{\"method\":\"random\",\"test_rate\":0.25,\"seed\":3,\"prepare\":{\"max_nrow\":100,\"seed\":9}}"
  model_df <- exp_xgboost(dat, y, x, z, nrounds = 10, split = prep_json, seed = 5)
  new_data <- dat[1:200, c("x", "z")]
  predicted <- add_prediction(new_data, model_df = model_df)
  expect_equal(nrow(predicted), 200)
  expect_false(".row_id" %in% colnames(predicted))
})

test_that("an ordered split by a date column holds out the latest rows, and every model's recipe replays it (PRD 8.2)", {
  dat <- auto_fit_recipe_data()
  set.seed(9)
  # Dates out of row order, so the order column and the row order give different holdouts.
  dat[[paste(RECIPE_STRESS, "date")]] <- as.Date("2023-01-01") + sample(0:899, nrow(dat))
  order_col <- paste(RECIPE_STRESS, "date")
  for (model in c("xgboost", "random_forest", "lightgbm", "catboost")) {
    if (model %in% c("lightgbm", "catboost") && !requireNamespace(model, quietly = TRUE)) next
    result <- run_recipe_auto_fit(dat, model, test_split_type = "ordered", order_col = order_col)
    prepared <- auto_fit_prepare_data(dat, y, max_nrow = result$max_nrow, seed = result$seed)
    held <- prepared[[order_col]][prepared$.row_id %in% result$holdout_row_ids]
    kept <- prepared[[order_col]][!prepared$.row_id %in% result$holdout_row_ids]
    expect_gt(min(held), max(kept)) # The holdout is the latest rows by the date.
    expect_equal(length(held), floor(nrow(prepared) * 0.25))
    for (fold in result$fold_row_ids) {
      train <- setdiff(prepared$.row_id[!prepared$.row_id %in% result$holdout_row_ids], fold)
      fold_dates <- prepared[[order_col]][prepared$.row_id %in% fold]
      train_dates <- prepared[[order_col]][prepared$.row_id %in% train]
      expect_gt(min(fold_dates), min(train_dates))
    }
    recipe <- jsonlite::fromJSON(auto_fit_recipe_args(result, 1), simplifyVector = FALSE)
    expect_identical(recipe$split$order_col, order_col)
    expect_recipes_replay(dat, result)
  }
})

test_that("an ordered split's order column must be a date, date-time or number without NA", {
  dat <- data.frame(y = rnorm(40), x = rnorm(40), when = as.Date("2023-01-01") + 0:39, label = letters[1:20])
  run <- function(df, ...) exp_auto_fit(df, y, x, models = "xgboost", automatic_features = character(0),
                                        feature_selection = "none", trials_per_model = 0, time_limit = 60, ...)
  expect_error(run(dat, order_col = "when"), "only for the ordered split")
  expect_error(run(dat, test_split_type = "ordered", order_col = "label"), "must be a date, date-time or number")
  dat$when[c(2, 5)] <- NA
  expect_error(run(dat, test_split_type = "ordered", order_col = "when"), "has 2 missing values.*Filter out the rows")
  dat$y[c(2, 5)] <- NA # Rows without a target are removed first, so their missing dates do not matter.
  expect_error(run(dat, test_split_type = "ordered", order_col = "when"), NA)
  # A number orders too, and the column may also be a predictor.
  dat$seq <- rev(seq_len(40))
  result <- exp_auto_fit(dat, y, x, seq, models = "xgboost", automatic_features = character(0), feature_selection = "none",
                         trials_per_model = 0, time_limit = 60, test_split_type = "ordered", order_col = "seq")
  prepared <- auto_fit_prepare_data(dat, y)
  expect_true(all(prepared$seq[prepared$.row_id %in% result$holdout_row_ids] > max(prepared$seq[!prepared$.row_id %in% result$holdout_row_ids])))
  expect_identical(tidy_auto_fit(result, type = "settings", pretty.name = FALSE)$value[[4]], "ordered by seq, test rate 0.3")
  # The model functions check the same things on their own split.
  dat$y[c(2, 5)] <- rnorm(2)
  expect_error(exp_xgboost(dat, y, x, split = list(method = "ordered", order_col = "when"), test_rate = 0.3),
               "has 2 missing values")
  expect_error(exp_xgboost(dat, y, x, split = list(method = "random", order_col = "seq"), test_rate = 0.3),
               "only for the \"ordered\" split")
})
