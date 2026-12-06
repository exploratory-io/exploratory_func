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

# Replays a recipe the way tam does and returns the test score of the recipe's metric column.
replay_recipe <- function(dat, target, json) {
  recipe <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  prepare <- recipe$split$prepare
  prepared <- auto_fit_prepare_data(dat, !!rlang::sym(target), max_nrow = prepare$max_nrow, seed = prepare$seed)
  split <- recipe$split
  split$prepare <- NULL # tam sends the split without prepare, which is its own step.
  args <- recipe$args[!vapply(recipe$args, is.null, logical(1))]
  model_df <- rlang::exec(
    get(recipe[["function"]], mode = "function"), df = prepared, target = rlang::sym(target),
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
                            result$holdout_row_ids, metric)$score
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
    expect_false(is.null(recipe$args$eta)) # Sent even at the R default, which tam's default differs from.
    expect_false(is.null(recipe$args$nrounds))
    expect_length(intersect(names(recipe$args), c("split", "features", "score_only")), 0)
    for (key in names(engine$params)) {
      # Full digits, no rounding (JSON turns whole numbers into integers).
      expect_identical(as.numeric(recipe$args[[key]]), as.numeric(engine$params[[key]]))
    }
    expect_equal(recipe$split, list(method = "random", test_rate = 0.25, seed = 7,
                                    prepare = list(max_nrow = 200, seed = 7)))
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
  expect_equal(baseline$args$eta, 0.3) # exp_xgboost's formal default, which the baseline used.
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
    prepared <- auto_fit_prepare_data(dat, y, max_nrow = recipe$split$prepare$max_nrow, seed = recipe$split$prepare$seed)
    split <- recipe$split
    split$prepare <- NULL
    model_df <- rlang::exec(exp_catboost, df = prepared, target = rlang::sym("y"), !!!pred_syms,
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
    expect_error(rlang::exec(score, fn, "{\"method\": \"random\", \"prepare\": {\"max_nrow\": 10}}", NULL,
                             !!!fns[[fn_name]]), "Unknown split field")
  }
})
