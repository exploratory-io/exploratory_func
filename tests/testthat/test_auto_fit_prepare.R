# AC4 / D19 (tam#41427): "Create analytics" from a leaderboard row runs
# auto_fit_prepare_data() and then the model function, and must reproduce the
# holdout score the engine reported for that row.

auto_fit_replay_data <- function(n = 240) {
  set.seed(42)
  stress <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
  dat <- data.frame(y = rnorm(n), x = rnorm(n), z = runif(n), check.names = FALSE)
  dat[[stress]] <- rep(c("東京", "大阪", "名古屋"), length.out = n)
  dat$shop <- paste0("shop_", sample(1:20, n, replace = TRUE)) # Over 12 values, so it gets an encoding.
  dat$y <- dat$y + 2 * dat$x + ifelse(dat[[stress]] == "東京", 1, 0)
  dat$y[c(3, 50, 51, 199)] <- NA # NA targets are dropped before the split.
  list(data = dat, predictors = c("x", "z", stress, "shop"))
}

test_that("auto_fit_prepare_data samples with the seed, drops NA targets and numbers the rows", {
  stress <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
  dat <- data.frame(a = c(1, NA, 3, 4, NA, 6, 7, 8), b = letters[1:8], check.names = FALSE)
  names(dat)[1] <- stress

  all_rows <- auto_fit_prepare_data(dat, !!rlang::sym(stress), max_nrow = 100, seed = 1)
  expect_equal(all_rows$b, c("a", "c", "d", "f", "g", "h"))
  expect_equal(all_rows$.row_id, 1:6)

  sampled <- auto_fit_prepare_data(dat, !!rlang::sym(stress), max_nrow = 5, seed = 3)
  expect_identical(sampled, auto_fit_prepare_data(dat, !!rlang::sym(stress), max_nrow = 5, seed = 3))
  expect_lte(nrow(sampled), 5)
  expect_false(anyNA(sampled[[stress]]))
  expect_equal(sampled$.row_id, seq_len(nrow(sampled)))
  expect_true(all(diff(match(sampled$b, dat$b)) > 0)) # Sampled rows keep the input order.
})

test_that("a model built from the winner recipe on the replayed data reproduces the holdout score (xgboost)", {
  fixture <- auto_fit_replay_data()
  dat <- fixture$data
  predictors <- fixture$predictors
  pred_syms <- setNames(lapply(predictors, rlang::sym), predictors)
  seed <- 7
  max_nrow <- 200 # Smaller than the data, so the replay must redo the seeded sampling.

  result <- rlang::exec(
    exp_auto_fit, df = dat, target = rlang::sym("y"), !!!pred_syms,
    models = "xgboost", test_rate = 0.25, cv_folds = 3, trials_per_model = 2,
    automatic_features = "frequency_encoding", feature_selection = "none",
    time_limit = 120, seed = seed, max_nrow = max_nrow
  )
  expect_true(result$sampled)
  expect_true(is.finite(result$winner$score))
  recipe <- result$winner_recipe
  # The baseline is allowed to win when the generated feature does not improve CV.
  # Still require that the automatic feature candidate was built so this test covers
  # its training-row-only state and the winner replay path.
  expect_true(any(vapply(result$recipes, function(x) length(x$features) > 0, logical(1))))

  prepared <- auto_fit_prepare_data(dat, y, max_nrow = max_nrow, seed = seed)
  replay <- function(split) {
    model_df <- rlang::exec(
      exp_xgboost, df = prepared, target = rlang::sym("y"), !!!pred_syms, !!!recipe$params,
      nrounds_fixed = max(1L, as.integer(stats::median(recipe$cv_rounds))),
      seed = seed, features = recipe$features, split = split,
      watchlist_rate = 0.1, early_stopping_rounds = 20
    )
    evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df))
    evaluation$root_mean_square_error[evaluation$is_test_data %in% TRUE][[1]]
  }

  # The engine's holdout row ids.
  expect_equal(replay(list(method = "row_ids", test_row_ids = result$holdout_row_ids)),
               result$winner$score, tolerance = 1e-6)
  # The split the run reports (method, rate, seed), resolved again on the replayed data.
  expect_equal(replay(result$split), result$winner$score, tolerance = 1e-6)
})

# Rows whose numeric predictor is NA are dropped by the model's cleanup (unless a missing_flag
# feature keeps them). The split must still pick the same rows as the engine, which resolves it
# before that cleanup (tam#41427 AC4; biopsy V6, wa_churn total_charges).
auto_fit_na_replay <- function(model, target, metric_col, ...) {
  fixture <- auto_fit_replay_data()
  dat <- fixture$data
  dat$x[c(5, 17, 18, 60, 61, 62, 120, 180, 230)] <- NA
  dat$won <- dat$y > 0 # Binary target with an NA wherever y is NA.
  predictors <- fixture$predictors
  pred_syms <- setNames(lapply(predictors, rlang::sym), predictors)
  seed <- 7
  result <- rlang::exec(
    exp_auto_fit, df = dat, target = rlang::sym(target), !!!pred_syms,
    models = model, test_rate = 0.25, cv_folds = 3, trials_per_model = 1,
    automatic_features = "frequency_encoding", feature_selection = "none",
    time_limit = 120, seed = seed, ...
  )
  expect_true(is.finite(result$winner$score))
  recipe <- result$winner_recipe
  prepared <- auto_fit_prepare_data(dat, !!rlang::sym(target), seed = seed)
  expect_true(anyNA(prepared$x))
  params <- recipe$params
  if (model == "xgboost") params$nrounds_fixed <- max(1L, as.integer(stats::median(recipe$cv_rounds)))
  replay <- function(split) {
    args <- c(params, list(seed = seed, features = recipe$features, split = split))
    if (model == "xgboost") args <- c(args, list(watchlist_rate = 0.1, early_stopping_rounds = 20))
    fn <- if (model == "xgboost") exp_xgboost else calc_feature_imp
    model_df <- rlang::exec(fn, df = prepared, target = rlang::sym(target), !!!pred_syms, !!!args)
    evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df))
    evaluation[[metric_col]][evaluation$is_test_data %in% TRUE][[1]]
  }
  expect_equal(replay(list(method = "row_ids", test_row_ids = result$holdout_row_ids)),
               result$winner$score, tolerance = 1e-6)
  expect_equal(replay(result$split), result$winner$score, tolerance = 1e-6)
}

test_that("the replayed split matches the engine when a numeric predictor has NA (xgboost, binary)", {
  auto_fit_na_replay("xgboost", "won", "auc")
})

test_that("the replayed split matches the engine when a numeric predictor has NA (xgboost, regression)", {
  auto_fit_na_replay("xgboost", "y", "root_mean_square_error")
})

test_that("the replayed split matches the engine when a numeric predictor has NA (random forest)", {
  auto_fit_na_replay("random_forest", "y", "root_mean_square_error")
})

test_that("a split whose training rows all have NA predictors errors instead of training on nothing", {
  dat <- data.frame(y = rnorm(40), x = rnorm(40), is_test = rep(c(TRUE, FALSE), 20))
  dat$x[!dat$is_test] <- NA
  expect_error(exp_xgboost(dat, y, x, split = list(method = "column", split_col = "is_test")),
               "no training rows")
})
