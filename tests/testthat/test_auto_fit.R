test_that("exp_auto_fit keeps one holdout and one fold plan for every candidate", {
  set.seed(123)
  n <- 90
  stress <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
  dat <- data.frame(
    target = rnorm(n),
    age = rnorm(n, 40, 10),
    category = paste0("category_", seq_len(n)),
    check.names = FALSE
  )
  dat$target <- dat$target + dat$age / 10
  dat[[stress]] <- rep(c("東京", "大阪", "名古屋"), length.out = n)
  dat$age[c(4, 17)] <- NA

  predictors <- c("age", "category", stress)
  result <- rlang::exec(
    exp_auto_fit, df = dat, target = rlang::sym("target"),
    !!!setNames(lapply(predictors, rlang::sym), predictors),
    models = "xgboost", test_rate = 0.2, cv_folds = 3,
    trials_per_model = 1, automatic_features = "missing_flag",
    feature_selection = "none", time_limit = 60, seed = 7
  )

  expect_s3_class(result, "auto_fit_result")
  expect_equal(nrow(result$leaderboard), 2)
  expect_true(all(result$leaderboard$status == "ok"))
  expect_equal(length(result$holdout_row_ids), 18)
  expect_length(result$fold_row_ids, 3)
  expect_length(intersect(result$holdout_row_ids, unlist(result$fold_row_ids)), 0)
  expect_true(all(result$leaderboard$folds == 3))
  expect_true(is.finite(result$winner$score))
})

test_that("exp_auto_fit is deterministic and supports cancellation", {
  set.seed(321)
  dat <- data.frame(target = rnorm(60), x = rnorm(60), z = rnorm(60))
  args <- list(models = "xgboost", test_rate = 0.2, cv_folds = 3,
               trials_per_model = 1, automatic_features = character(0),
               feature_selection = "none", time_limit = 60, seed = 11)
  one <- rlang::exec(exp_auto_fit, df = dat, target = rlang::sym("target"),
                     x = rlang::sym("x"), z = rlang::sym("z"), !!!args)
  two <- rlang::exec(exp_auto_fit, df = dat, target = rlang::sym("target"),
                     x = rlang::sym("x"), z = rlang::sym("z"), !!!args)
  expect_equal(one$holdout_row_ids, two$holdout_row_ids)
  expect_equal(one$fold_row_ids, two$fold_row_ids)
  expect_equal(one$leaderboard$cv_score, two$leaderboard$cv_score)
  expect_equal(one$leaderboard$candidate_index, two$leaderboard$candidate_index)
  expect_equal(one$leaderboard$rank, two$leaderboard$rank)
  expect_equal(one$winner$score, two$winner$score)

  stopped <- exp_auto_fit(dat, target, x, z, models = "xgboost", cv_folds = 3,
                          trials_per_model = 10, automatic_features = character(0),
                          feature_selection = "none", time_limit = 60,
                          cancel_callback = function() TRUE)
  expect_equal(nrow(stopped$leaderboard), 0)
  expect_true(stopped$cancelled)
})

test_that("exp_auto_fit rejects missing group and column split arguments", {
  dat <- data.frame(target = 1:10, x = 1:10)
  expect_error(exp_auto_fit(dat, target, x, models = "xgboost", test_split_type = "group"), "group_col")
  expect_error(exp_auto_fit(dat, target, x, models = "xgboost", test_split_type = "column"), "split_col")
})

# Helpers for the review fixes (tam#41427 PR 3).

# Run exp_auto_fit with predictors given as a character vector.
run_auto_fit <- function(dat, target, predictors, ...) {
  rlang::exec(exp_auto_fit, df = dat, target = rlang::sym(target),
              !!!setNames(lapply(predictors, rlang::sym), predictors), ...)
}

# Record every model fit Auto Fit makes: the .row_id values of the data it gets,
# the test row ids of its split, score_only and the feature kinds it gets.
spy_auto_fit_calls <- function(env = parent.frame()) {
  calls <- new.env()
  calls$list <- list()
  original <- auto_fit_call_model
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(data, target_col, predictor_cols, model_name, params,
                                   feature_specs, split, seed, max_nrow, score_only = TRUE, threads = NULL) {
      calls$list[[length(calls$list) + 1L]] <- list(
        row_ids = data$.row_id, test_row_ids = split$test_row_ids, score_only = score_only,
        kinds = vapply(feature_specs, function(spec) spec$kind, character(1)))
      original(data, target_col, predictor_cols, model_name, params, feature_specs, split, seed, max_nrow, score_only,
               threads = threads)
    },
    .package = "exploratory", .env = env)
  calls
}

# Record the target values of every training frame a feature spec is fit on.
spy_feature_fits <- function(env = parent.frame()) {
  fits <- new.env()
  fits$targets <- list()
  original <- fit_feature_spec
  testthat::local_mocked_bindings(
    fit_feature_spec = function(specs, df_train, target_col = NULL, seed = 1) {
      fits$targets[[length(fits$targets) + 1L]] <- df_train[[target_col]]
      original(specs, df_train, target_col, seed)
    },
    .package = "exploratory", .env = env)
  fits
}

leak_check_data <- function(n = 120) {
  set.seed(42)
  dat <- data.frame(y = rnorm(n), x = rnorm(n),
                    shop = paste0("shop_", sample(1:20, n, replace = TRUE)),
                    stringsAsFactors = FALSE)
  dat$y <- dat$y + dat$x + as.integer(factor(dat$shop)) / 10
  dat$is_test <- seq_len(n) %% 4 == 0
  dat
}

expect_holdout_untouched <- function(result, calls, fits, dat) {
  holdout <- result$holdout_row_ids
  expect_gt(length(holdout), 0)
  touched <- vapply(calls$list, function(cl) any(cl$row_ids %in% holdout), logical(1))
  # Baseline, feature selection and search fits never see a holdout row; only the
  # final winner fit does, and its test rows are exactly the holdout.
  expect_equal(sum(touched), 1)
  expect_true(touched[[length(touched)]])
  expect_setequal(calls$list[[length(calls$list)]]$test_row_ids, holdout)
  expect_setequal(calls$list[[length(calls$list)]]$row_ids, seq_len(nrow(dat))) # Trained on the rest.
  # The test is not vacuous: selection ran and a target encoding was fit.
  expect_true(any(!vapply(calls$list, function(cl) cl$score_only, logical(1))))
  expect_true(any(vapply(calls$list, function(cl) "target_encoding" %in% cl$kinds, logical(1))))
  expect_gt(length(fits$targets), 0)
  holdout_targets <- dat$y[holdout]
  for (targets in fits$targets) {
    expect_gt(length(targets), 0)
    expect_false(any(targets %in% holdout_targets))
  }
}

test_that("a higher-is-better metric ranks the highest cv_score first (PRD 8.4)", {
  set.seed(5)
  n <- 200
  dat <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  dat$y <- (dat$x1 + 0.5 * dat$x2 + rnorm(n)) > 0
  result <- exp_auto_fit(dat, y, x1, x2, x3, models = "xgboost", eval_metric = "auc",
                         cv_folds = 3, trials_per_model = 3, automatic_features = character(0),
                         feature_selection = "none", time_limit = 120, seed = 3)
  lb <- result$leaderboard
  ok <- lb[lb$status == "ok", ]
  expect_gt(length(unique(ok$cv_score)), 1)
  expect_equal(lb$cv_score[lb$rank %in% 1], max(ok$cv_score))
  expect_equal(lb$rank[lb$status == "ok"], seq_len(nrow(ok)))
  expect_true(all(lb$higher_is_better))
  expect_true(all(lb$metric == "auc"))
  expect_equal(result$metric$name, "auc")
  expect_true(result$metric$higher_is_better)
  expect_identical(result$winner_recipe, result$recipes[[lb$candidate_index[lb$rank %in% 1]]])
})

test_that("a lower-is-better metric ranks the lowest cv_score first", {
  set.seed(6)
  n <- 150
  dat <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  dat$y <- dat$x1 * 2 + rnorm(n)
  result <- exp_auto_fit(dat, y, x1, x2, models = "xgboost", eval_metric = "rmse",
                         cv_folds = 3, trials_per_model = 2, automatic_features = character(0),
                         feature_selection = "none", time_limit = 120, seed = 4)
  lb <- result$leaderboard
  expect_equal(lb$cv_score[lb$rank %in% 1], min(lb$cv_score[lb$status == "ok"]))
  expect_false(any(lb$higher_is_better))
  expect_false(result$metric$higher_is_better)
})

test_that("ranking breaks ties by sd, then the shorter training time, and ranks only ok rows (PRD 8.4)", {
  lb <- data.frame(candidate_index = 1:6, model = "xgboost", kind = "search",
                   cv_score = c(0.80, 0.90, 0.90, 0.90, NA, 0.99),
                   cv_sd = c(0.01, 0.02, 0.01, 0.01, NA, 0.01),
                   elapsed_seconds = c(1, 1, 2, 1, NA, 1),
                   status = c("ok", "ok", "ok", "ok", "error", "incomplete"),
                   stringsAsFactors = FALSE)
  higher <- auto_fit_rank_leaderboard(lb, higher_is_better = TRUE)
  expect_equal(higher$candidate_index, c(4, 3, 2, 1, 5, 6)) # 4 trained faster than 3.
  expect_equal(higher$rank, c(1, 2, 3, 4, NA, NA))
  lower <- auto_fit_rank_leaderboard(lb, higher_is_better = FALSE)
  expect_equal(lower$candidate_index, c(1, 4, 3, 2, 5, 6))
})

test_that("ranks that tie on the CV score and SD go to the shorter training time, then the earlier candidate", {
  lb <- data.frame(candidate_index = c(4L, 2L, 7L, 3L), model = "lightgbm", kind = "search",
                   cv_score = 0.5, cv_sd = 0.02, elapsed_seconds = 1,
                   status = "ok", stringsAsFactors = FALSE)
  for (higher_is_better in c(TRUE, FALSE)) {
    lb$elapsed_seconds <- c(3, 1, 4, 2)
    ranked <- auto_fit_rank_leaderboard(lb, higher_is_better)
    expect_equal(ranked$candidate_index, c(2, 3, 4, 7))
    lb$elapsed_seconds <- c(1, 4, 2, 3)
    expect_equal(auto_fit_rank_leaderboard(lb, higher_is_better)$candidate_index, c(4, 7, 3, 2))
    lb$elapsed_seconds <- 0.5 # Equal times: the earlier candidate.
    ranked <- auto_fit_rank_leaderboard(lb, higher_is_better)
    expect_equal(ranked$candidate_index, c(2, 3, 4, 7))
    expect_equal(ranked$rank, 1:4)
  }
})

test_that("a target with one value, or fewer training rows than folds, refuses to run with the reason and a fix (PRD 17)", {
  dat <- data.frame(target = TRUE, x = rnorm(40), z = rnorm(40))
  dat$target[1:3] <- NA # NA is not a second value.
  run <- function(df, ...) exp_auto_fit(df, target, x, z, models = "xgboost", automatic_features = character(0),
                                        feature_selection = "none", time_limit = 60, trials_per_model = 0, ...)
  expect_error(run(dat), "only one value \\(TRUE\\).*Choose a target with at least two values")
  dat$target <- 5
  expect_error(run(dat), "only one value (5)", fixed = TRUE)
  dat$target <- NA_real_
  expect_error(run(dat), "has no value")
  dat$target <- rnorm(40)
  # 40 rows, 30% test: 28 training rows, fewer than 30 folds.
  expect_error(run(dat, cv_folds = 30), "There are 28 training rows, fewer than the 30 cross-validation folds. Use fewer folds")
  expect_error(run(dat, cv_folds = 28), NA) # As many rows as folds still runs.
})

test_that("ordered CV refuses when there are not enough rows for k plus one time blocks", {
  data <- data.frame(.row_id = seq_len(5), y = seq_len(5), order = seq_len(5))

  expect_error(
    auto_fit_make_folds(data, "y", 5, list(method = "ordered", order_col = "order"), seed = 1),
    "Ordered cross-validation with 5 folds needs more than 5 training rows"
  )
})

test_that("LightGBM search draws lambda_l1 and lambda_l2 from 0 to 10 and keeps the earlier draws (PRD 11.2)", {
  for (seed in 1:20) {
    params <- auto_fit_random_params("lightgbm", c("a", "b"), seed)
    expect_true(params$lambda_l1 >= 0 && params$lambda_l1 <= 10)
    expect_true(params$lambda_l2 >= 0 && params$lambda_l2 <= 10)
    expect_identical(tail(names(params), 2), c("lambda_l1", "lambda_l2"))
  }
  # The settings drawn before them are what the same seed gave before they were added.
  expect_equal(auto_fit_random_params("lightgbm", c("a", "b"), 3)$num_leaves,
               with_split_seed(3, base::round(exp(runif(1, log(15), log(255))))))
})

test_that("stratified CV folds spread each quantile bin of a numeric target over the folds (PRD 8.2)", {
  set.seed(2)
  n <- 200
  data <- data.frame(.row_id = seq_len(n), y = rexp(n))
  folds <- auto_fit_make_folds(data, "y", 4, list(method = "stratified"), seed = 1)
  bins <- stratum_ids_for_sampling(data$y)
  for (fold in folds) {
    per_bin <- table(factor(bins[data$.row_id %in% fold$test_row_ids], levels = 1:5))
    expect_true(all(per_bin == 10)) # 40 rows per bin, 4 folds.
  }
})

test_that("a model whose package cannot be loaded is left out and named in the checks (PRD 17)", {
  dat <- data.frame(target = rnorm(60), x = rnorm(60), z = rnorm(60))
  testthat::local_mocked_bindings(auto_fit_model_available = function(model_name) model_name != "catboost",
                                  .package = "exploratory")
  result <- exp_auto_fit(dat, target, x, z, models = c("xgboost", "catboost"), cv_folds = 2, trials_per_model = 0,
                         automatic_features = character(0), feature_selection = "none", time_limit = 60, seed = 1)
  expect_identical(unique(result$leaderboard$model), "xgboost")
  expect_identical(result$settings$models, "xgboost")
  expect_identical(result$settings$unavailable_models, "catboost")
  checks <- tidy_auto_fit(result, type = "checks", pretty.name = FALSE)
  expect_identical(checks$message[checks$check == "Model failures"],
                   "CatBoost: the package could not be loaded, so the model was left out of the run.")
  expect_error(exp_auto_fit(dat, target, x, z, models = "catboost", automatic_features = character(0),
                            feature_selection = "none", time_limit = 60),
               "None of the selected models can run: the package of CatBoost could not be loaded")
})

test_that("no CV, selection or target-encoding fit sees a holdout row (AC3, random split)", {
  dat <- leak_check_data()
  calls <- spy_auto_fit_calls()
  fits <- spy_feature_fits()
  result <- run_auto_fit(dat, "y", c("x", "shop"), models = "xgboost", test_rate = 0.25,
                         cv_folds = 3, trials_per_model = 1, automatic_features = "target_encoding",
                         feature_selection = "permutation", time_limit = 120, seed = 9)
  expect_true(is.finite(result$winner$score))
  expect_holdout_untouched(result, calls, fits, dat)
})

test_that("no CV, selection or target-encoding fit sees a holdout row (AC3, column split)", {
  dat <- leak_check_data()
  calls <- spy_auto_fit_calls()
  fits <- spy_feature_fits()
  result <- run_auto_fit(dat, "y", c("x", "shop"), models = "xgboost",
                         test_split_type = "column", split_col = "is_test",
                         cv_folds = 3, trials_per_model = 1, automatic_features = "target_encoding",
                         feature_selection = "permutation", time_limit = 120, seed = 9)
  expect_setequal(result$holdout_row_ids, which(dat$is_test))
  expect_holdout_untouched(result, calls, fits, dat)
})

test_that("an all-error run keeps candidate indices and returns without a winner", {
  dat <- data.frame(target = rnorm(30), x = rnorm(30))
  testthat::local_mocked_bindings(auto_fit_call_model = function(...) stop("boom"),
                                  .package = "exploratory")
  result <- exp_auto_fit(dat, target, x, models = "xgboost", cv_folds = 3, trials_per_model = 2,
                         automatic_features = character(0), feature_selection = "none",
                         time_limit = 60, seed = 1)
  lb <- result$leaderboard
  expect_equal(lb$candidate_index, 1:3)
  expect_true(all(lb$status == "error"))
  expect_true(all(grepl("boom", lb$error)))
  expect_true(all(is.na(lb$rank)))
  expect_null(result$winner_recipe)
  expect_true(is.na(result$winner$score))
  expect_length(result$recipes, 3)
})

test_that("search errors keep their index and the winner is the ok baseline", {
  set.seed(8)
  dat <- data.frame(target = rnorm(60), x = rnorm(60))
  original <- auto_fit_call_model
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(data, target_col, predictor_cols, model_name, params, ...) {
      if (identical(params$nrounds, 1000)) stop("search failed") # Only search trials draw a 1000-round cap.
      original(data, target_col, predictor_cols, model_name, params, ...)
    },
    .package = "exploratory")
  result <- exp_auto_fit(dat, target, x, models = "xgboost", cv_folds = 3, trials_per_model = 2,
                         automatic_features = character(0), feature_selection = "none",
                         time_limit = 60, seed = 1)
  lb <- result$leaderboard
  expect_setequal(lb$candidate_index, 1:3)
  expect_equal(lb$kind[lb$rank %in% 1], "baseline")
  expect_true(all(is.na(lb$rank[lb$status == "error"])))
  expect_identical(result$winner_recipe, result$recipes[[1]])
  expect_true(is.finite(result$winner$score))
})

test_that("a candidate cut off by the time limit is incomplete and never ranked", {
  set.seed(9)
  dat <- data.frame(target = rnorm(60), x = rnorm(60), z = rnorm(60))
  state <- new.env()
  state$fits <- 0L
  original <- auto_fit_call_model
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(...) {
      state$fits <- state$fits + 1L
      original(...)
    },
    # The budget runs out after the baseline's 3 folds and the first search fold.
    auto_fit_should_stop = function(started, time_limit, cancel_callback) state$fits >= 4L,
    .package = "exploratory")
  result <- exp_auto_fit(dat, target, x, z, models = "xgboost", cv_folds = 3, trials_per_model = 3,
                         automatic_features = character(0), feature_selection = "none",
                         time_limit = 60, seed = 2)
  lb <- result$leaderboard
  expect_equal(nrow(lb), 2)
  search <- lb[lb$kind == "search", ]
  expect_equal(search$status, "incomplete")
  expect_equal(search$folds, 1)
  expect_true(is.na(search$rank))
  expect_true(is.na(search$holdout_score))
  expect_equal(lb$kind[lb$rank %in% 1], "baseline")
  expect_identical(result$winner_recipe, result$recipes[[lb$candidate_index[lb$rank %in% 1]]])
})

test_that("target encoding, like frequency encoding, needs more than 12 distinct values (PRD 9.2)", {
  dat <- data.frame(y = rnorm(40),
                    twelve = rep(paste0("a", 1:12), length.out = 40),
                    thirteen = rep(paste0("b", 1:13), length.out = 40),
                    stringsAsFactors = FALSE)
  dat$factor13 <- factor(dat$thirteen)
  specs <- auto_fit_feature_specs(dat, "y", c("twelve", "thirteen", "factor13"),
                                  c("frequency_encoding", "target_encoding"), 1)
  sources_of <- function(kind) {
    vapply(Filter(function(spec) spec$kind == kind, specs), function(spec) spec$source, character(1))
  }
  expect_equal(sources_of("target_encoding"), c("thirteen", "factor13"))
  expect_equal(sources_of("frequency_encoding"), c("thirteen", "factor13"))
})

test_that("boruta feature selection fails loudly instead of running permutation", {
  dat <- data.frame(target = rnorm(20), x = rnorm(20))
  expect_error(exp_auto_fit(dat, target, x, models = "xgboost", feature_selection = "boruta",
                            cv_folds = 2, trials_per_model = 0, automatic_features = character(0),
                            time_limit = 5),
               "boruta")
})

test_that("a metric that does not fit the target type fails before any fit", {
  dat <- data.frame(target = rnorm(20), x = rnorm(20))
  calls <- spy_auto_fit_calls()
  expect_error(exp_auto_fit(dat, target, x, models = "xgboost", eval_metric = "auc",
                            cv_folds = 2, trials_per_model = 0, automatic_features = character(0),
                            feature_selection = "none", time_limit = 5),
               "auc")
  expect_length(calls$list, 0)
})

test_that("feature selection for CatBoost never brings target encoding back", {
  dat <- leak_check_data(60)
  # Every fit fails, so selection keeps every spec it was given.
  testthat::local_mocked_bindings(auto_fit_call_model = function(...) stop("boom"),
                                  .package = "exploratory")
  result <- run_auto_fit(dat, "y", c("x", "shop"), models = "catboost", cv_folds = 2,
                         trials_per_model = 1, automatic_features = c("frequency_encoding", "target_encoding"),
                         feature_selection = "permutation", time_limit = 60, seed = 1)
  search <- result$recipes[[2]]
  expect_equal(vapply(search$features, function(spec) spec$kind, character(1)), "frequency_encoding")
})

test_that("each fold's round count is the best iteration, not the log length (PRD 8.3)", {
  set.seed(1)
  n <- 400
  dat <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  dat$y <- dat$x1 + rnorm(n, sd = 2)
  dat$.row_id <- seq_len(n)
  split <- list(method = "row_ids", test_row_ids = 1:80)
  params <- list(xgboost = list(nrounds = 1000, eta = 0.3),
                 lightgbm = list(nrounds = 1000, learning_rate = 0.3),
                 catboost = list(iterations = 1000, learning_rate = 0.3))
  for (model_name in names(params)) {
    model_df <- suppressWarnings(auto_fit_call_model(dat, "y", c("x1", "x2"), model_name,
                                                     params[[model_name]], NULL, split, 1, n))
    log <- as.data.frame(model_df$model[[1]]$evaluation_log)
    expect_lt(nrow(log), 1000) # Early stopping fired, so the log runs past the best round.
    expect_equal(auto_fit_model_rounds(model_df), which.min(log$validation_rmse), info = model_name)
  }
})

test_that("selection matches a spec by the columns it made, as multiclass target encoding has one per class", {
  dat <- leak_check_data(90)
  dat$cls <- c("p", "q", "r")[(as.integer(factor(dat$shop)) %% 3) + 1]
  # Only one class column of the target encoding is important.
  testthat::local_mocked_bindings(
    rf_importance = function(data, ...) {
      data.frame(variable = c("auto_shop_frequency", "auto_shop_target_q"), importance = c(0, 1),
                 stringsAsFactors = FALSE)
    },
    .package = "exploratory")
  result <- run_auto_fit(dat, "cls", c("x", "shop"), models = "xgboost", cv_folds = 2,
                         trials_per_model = 1, automatic_features = c("frequency_encoding", "target_encoding"),
                         feature_selection = "permutation", time_limit = 120, seed = 1)
  search <- result$recipes[[2]]
  expect_equal(vapply(search$features, function(spec) spec$kind, character(1)), "target_encoding")
})

test_that("feature selection uses the mean importance across folds", {
  specs <- list(
    list(name = "first", kind = "missing_flag", source = "x", params = list()),
    list(name = "second", kind = "missing_flag", source = "z", params = list())
  )
  importance <- list(
    data.frame(variable = c("first", "second"), importance = c(1, 1)),
    data.frame(variable = c("first", "second"), importance = c(-2, 1))
  )
  expect_identical(
    auto_fit_select_positive_mean_features(importance, specs, list()),
    c(FALSE, TRUE)
  )
})

# The training rows of one recorded fit: the rows it got minus its test rows.
fit_training_ids <- function(cl) setdiff(cl$row_ids, cl$test_row_ids)

test_that("group split CV never puts one group on both sides of a fold (RG3, PRD 8.2)", {
  dat <- leak_check_data()
  # The group column is not a predictor: a validation group's level would be unseen in training.
  dat$customer <- paste0("customer_", rep(1:24, length.out = nrow(dat)))
  calls <- spy_auto_fit_calls()
  fits <- spy_feature_fits()
  result <- run_auto_fit(dat, "y", c("x", "shop"), models = "xgboost",
                         test_split_type = "group", group_col = "customer", test_rate = 0.2,
                         cv_folds = 3, trials_per_model = 1, automatic_features = "target_encoding",
                         feature_selection = "permutation", time_limit = 120, seed = 9)
  expect_true(is.finite(result$winner$score))
  expect_length(result$fold_row_ids, 3)
  for (cl in calls$list) {
    expect_length(intersect(dat$customer[fit_training_ids(cl)], dat$customer[cl$test_row_ids]), 0)
  }
  # Each training group is validated in exactly one fold.
  fold_of_group <- lapply(result$fold_row_ids, function(ids) unique(dat$customer[ids]))
  expect_equal(anyDuplicated(unlist(fold_of_group)), 0)
  expect_holdout_untouched(result, calls, fits, dat)
})

test_that("ordered split CV trains on earlier rows and validates the next block (RG3, PRD 8.2)", {
  dat <- leak_check_data()
  calls <- spy_auto_fit_calls()
  fits <- spy_feature_fits()
  result <- run_auto_fit(dat, "y", c("x", "shop"), models = "xgboost",
                         test_split_type = "ordered", test_rate = 0.2,
                         cv_folds = 3, trials_per_model = 1, automatic_features = "target_encoding",
                         feature_selection = "permutation", time_limit = 120, seed = 9)
  expect_true(is.finite(result$winner$score))
  expect_length(result$fold_row_ids, 3)
  for (cl in calls$list) {
    expect_lt(max(fit_training_ids(cl)), min(cl$test_row_ids))
  }
  # The validation blocks are contiguous and move forward in time.
  starts <- vapply(result$fold_row_ids, min, numeric(1))
  expect_false(is.unsorted(starts, strictly = TRUE))
  for (ids in result$fold_row_ids) expect_equal(sort(ids), seq(min(ids), max(ids)))
  expect_holdout_untouched(result, calls, fits, dat)
})

test_that("group CV folds shrink to the number of training groups and need two", {
  dat <- data.frame(y = rnorm(30), g = rep(c("a", "b", NA), each = 10), .row_id = 1:30)
  folds <- auto_fit_make_folds(dat, "y", 5, list(method = "group", group_col = "g"), seed = 1)
  expect_length(folds, 3) # NA is a group of its own.
  one_group <- dat[dat$g %in% "a", ]
  expect_error(auto_fit_make_folds(one_group, "y", 5, list(method = "group", group_col = "g"), seed = 1),
               "group")
})

# Engine follow-ups (tam#41427 RG1/RG2/RG5/RG7).

test_that("models take turns, so a short budget still tries every model (PRD 11.1)", {
  dat <- data.frame(target = rnorm(30), x = rnorm(30))
  state <- new.env()
  state$fits <- 0L
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(...) {
      state$fits <- state$fits + 1L
      stop("boom") # One call per candidate: the first fold fails.
    },
    .package = "exploratory")
  turns <- exp_auto_fit(dat, target, x, models = AUTO_FIT_MODELS, cv_folds = 2, trials_per_model = 2,
                        automatic_features = character(0), feature_selection = "none",
                        time_limit = 60, seed = 1)
  expect_equal(turns$leaderboard$model, rep(AUTO_FIT_MODELS, 3))

  state$fits <- 0L
  testthat::local_mocked_bindings(
    auto_fit_should_stop = function(started, time_limit, cancel_callback) state$fits >= 4L,
    .package = "exploratory")
  short <- exp_auto_fit(dat, target, x, models = AUTO_FIT_MODELS, cv_folds = 2, trials_per_model = 2,
                        automatic_features = character(0), feature_selection = "none",
                        time_limit = 60, seed = 1)
  expect_equal(short$leaderboard$model, AUTO_FIT_MODELS)
  expect_true(all(short$leaderboard$kind == "baseline"))
})

test_that("the default settings are what a new analytics sends from tam (C12)", {
  # tam's CommandGeneratorBase.js sends these for a new XGBoost, LightGBM and CatBoost analytics, and nothing
  # of its own for Random Forest. The R formals differ (xgboost 10 rounds at eta 0.3), so the table must not.
  expect_equal(AUTO_FIT_MODEL_DEFAULTS, list(
    xgboost = list(nrounds = 200, eta = 0.1),
    lightgbm = list(nrounds = 200, learning_rate = 0.1),
    catboost = list(iterations = 200, learning_rate = 0.1),
    random_forest = list()))
  dat <- data.frame(target = rnorm(40), x = rnorm(40), z = rnorm(40))
  dat$x[c(3, 9)] <- NA
  calls <- list()
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(data, target_col, predictor_cols, model_name, params, feature_specs, split, seed,
                                   max_nrow, score_only = TRUE, threads = NULL) {
      calls[[length(calls) + 1L]] <<- list(model = model_name, params = params, score_only = score_only)
      stop("boom")
    },
    .package = "exploratory")
  result <- exp_auto_fit(dat, target, x, z, models = AUTO_FIT_MODELS, cv_folds = 2, trials_per_model = 1,
                         automatic_features = "missing_flag", feature_selection = "permutation",
                         time_limit = 60, seed = 1)
  for (model_name in AUTO_FIT_MODELS) {
    model_calls <- Filter(function(call) call$model == model_name, calls)
    # Baseline, the selection fits (score_only = FALSE) and the first search trial all use the defaults.
    expect_true(any(!vapply(model_calls, function(call) call$score_only, logical(1))), info = model_name)
    for (call in model_calls) expect_equal(call$params, AUTO_FIT_MODEL_DEFAULTS[[model_name]], info = model_name)
  }
})

test_that("the first search trial uses the default settings with the selected features (PRD 11.2)", {
  dat <- data.frame(target = rnorm(30), x = rnorm(30))
  dat$x[c(3, 9)] <- NA
  testthat::local_mocked_bindings(auto_fit_call_model = function(...) stop("boom"),
                                  .package = "exploratory")
  result <- exp_auto_fit(dat, target, x, models = "xgboost", cv_folds = 2, trials_per_model = 2,
                         automatic_features = "missing_flag", feature_selection = "none",
                         time_limit = 60, seed = 1)
  kinds <- function(recipe) vapply(recipe$features, function(spec) spec$kind, character(1))
  expect_length(result$recipes, 3)
  expect_equal(result$recipes[[1]]$params, AUTO_FIT_MODEL_DEFAULTS$xgboost)
  expect_equal(result$recipes[[2]]$params, AUTO_FIT_MODEL_DEFAULTS$xgboost)
  expect_equal(kinds(result$recipes[[2]]), "missing_flag")
  expect_false(is.null(result$recipes[[3]]$params$eta))
  expect_equal(kinds(result$recipes[[3]]), "missing_flag")

  # With no selected feature, defaults would repeat the baseline, so the first trial draws settings.
  plain <- exp_auto_fit(dat, target, x, models = "xgboost", cv_folds = 2, trials_per_model = 1,
                        automatic_features = character(0), feature_selection = "none",
                        time_limit = 60, seed = 1)
  expect_false(is.null(plain$recipes[[2]]$params$eta))
})

test_that("a recipe keeps its search seed, so a rebuilt analytics matches the holdout score (PRD 13, AC4)", {
  set.seed(14)
  n <- 120
  dat <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  dat$target <- dat$x1 + 0.5 * dat$x2 + rnorm(n)
  original <- auto_fit_call_model
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(data, target_col, predictor_cols, model_name, params, ...) {
      if (identical(params, AUTO_FIT_MODEL_DEFAULTS[[model_name]])) stop("baseline off") # The winner must be a search trial.
      original(data, target_col, predictor_cols, model_name, params, ...)
    },
    .package = "exploratory")
  run_seed <- 21
  result <- exp_auto_fit(dat, target, x1, x2, x3, models = "xgboost", test_rate = 0.25, cv_folds = 2,
                         trials_per_model = 2, automatic_features = character(0),
                         feature_selection = "none", time_limit = 120, seed = run_seed)
  recipe <- result$winner_recipe
  expect_true(is.numeric(recipe$seed))
  expect_false(recipe$seed == run_seed) # A search trial draws with its own seed.
  expect_lt(recipe$params$subsample, 1) # Seed-sensitive settings, so the seed matters.
  expect_equal(result$recipes[[1]]$seed, run_seed)

  # What "create analytics" builds from the recipe: its settings, its round count and its seed.
  rebuild <- function(seed) {
    df <- dat
    df$.row_id <- seq_len(nrow(df))
    model_df <- rlang::exec(exp_xgboost, df = df, target = rlang::sym("target"),
                            x1 = rlang::sym("x1"), x2 = rlang::sym("x2"), x3 = rlang::sym("x3"),
                            !!!recipe$params, features = recipe$features,
                            nrounds_fixed = max(1L, as.integer(stats::median(recipe$cv_rounds))),
                            split = list(method = "row_ids", test_row_ids = result$holdout_row_ids),
                            seed = seed)
    auto_fit_test_evaluation(model_df, list(name = "rmse", column = "root_mean_square_error"))$root_mean_square_error
  }
  expect_equal(rebuild(recipe$seed), result$winner$score, tolerance = 1e-6)
  expect_false(isTRUE(all.equal(rebuild(run_seed), result$winner$score, tolerance = 1e-6)))
})

test_that("selection keeps date parts that matter, matched by the columns preprocessing makes (PRD 9.2, 10)", {
  stress <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
  set.seed(31)
  n <- 160
  dat <- data.frame(x = rnorm(n))
  dat[[stress]] <- as.Date("2020-01-01") + sample(0:729, n, replace = TRUE)
  dat$stamp <- as.POSIXct("2021-01-01", tz = "UTC") + sample(0:47, n, replace = TRUE) * 3600
  hour <- as.integer(format(dat$stamp, "%H", tz = "UTC"))
  dat$y <- dat$x + 3 * as.integer(format(dat[[stress]], "%m")) / 12 + 2 * (hour >= 12) + rnorm(n, sd = 0.2)
  result <- run_auto_fit(dat, "y", c("x", stress, "stamp"), models = "xgboost", cv_folds = 2,
                         trials_per_model = 1, automatic_features = "date_parts",
                         feature_selection = "permutation", time_limit = 120, seed = 1)
  search <- result$recipes[[2]]
  expect_setequal(vapply(search$features, function(spec) spec$source, character(1)), c(stress, "stamp"))
})

test_that("a predictor column named like a model argument stays a predictor (hpc_data 'iterations')", {
  set.seed(1)
  n <- 120
  dat <- data.frame(x = rnorm(n), iterations = rnorm(n), nrounds = rnorm(n),
                    cls = rep(c("a", "b", "c"), length.out = n))
  dat$.row_id <- seq_len(n)
  split <- list(method = "row_ids", test_row_ids = 1:24)
  predictors <- c("x", "iterations", "nrounds")
  cases <- list(list(model = "catboost", params = list()), # The baseline: the column reached the iterations formal.
                list(model = "catboost", params = list(iterations = 50)), # A trial: iterations matched twice.
                list(model = "xgboost", params = list(nrounds = 50)))
  for (case in cases) {
    model_df <- suppressWarnings(auto_fit_call_model(dat, "cls", predictors, case$model, case$params, NULL, split, 1, n))
    model <- model_df$model[[1]]
    expect_setequal(unname(model$terms_mapping[intersect(model$x_names, names(model$terms_mapping))]), predictors)
  }
})

# tam#41427 F3: rows dropped for a missing target are not sampling.
test_that("NA target rows are not reported as sampled, only max_nrow sampling is", {
  set.seed(5)
  n <- 90
  dat <- data.frame(target = rnorm(n), x = rnorm(n), z = rnorm(n))
  dat$target[c(3, 10, 22, 40, 41, 77)] <- NA
  args <- list(models = "xgboost", test_rate = 0.2, cv_folds = 2, trials_per_model = 0,
               automatic_features = character(0), feature_selection = "none", time_limit = 60, seed = 3)

  unsampled <- rlang::exec(exp_auto_fit, df = dat, target = rlang::sym("target"),
                           x = rlang::sym("x"), z = rlang::sym("z"), !!!args)
  expect_false(unsampled$sampled)
  expect_equal(unsampled$settings$rows_total, 90)
  expect_equal(unsampled$settings$rows_used, 84)
  expect_equal(unsampled$settings$rows_missing_target, 6)

  sampled <- rlang::exec(exp_auto_fit, df = dat, target = rlang::sym("target"),
                         x = rlang::sym("x"), z = rlang::sym("z"), !!!args, max_nrow = 60)
  expect_true(sampled$sampled)
  expect_equal(sampled$settings$rows_total, 90)
  expect_equal(sampled$settings$rows_used + sampled$settings$rows_missing_target, 60)

  # Exactly max_nrow rows is not sampling either.
  exact <- rlang::exec(exp_auto_fit, df = dat, target = rlang::sym("target"),
                       x = rlang::sym("x"), z = rlang::sym("z"), !!!args, max_nrow = 90)
  expect_false(exact$sampled)
})

# Auto Fit samples to its own max_nrow once. Each model function has its own max_nrow
# (default 50000) and must get Auto Fit's, or it samples the prepared rows again.
test_that("every model fit gets Auto Fit's max_nrow, CV and holdout fits alike", {
  set.seed(6)
  dat <- data.frame(target = rnorm(60), x = rnorm(60), z = rnorm(60))
  seen <- list()
  original <- auto_fit_model_function
  testthat::local_mocked_bindings(
    auto_fit_model_function = function(model_name) {
      fn <- original(model_name)
      function(..., max_nrow, score_only) {
        seen[[length(seen) + 1L]] <<- list(model = model_name, score_only = score_only,
                                           max_nrow = if (missing(max_nrow)) NA else max_nrow)
        if (missing(max_nrow)) fn(..., score_only = score_only) else fn(..., max_nrow = max_nrow, score_only = score_only)
      }
    },
    .package = "exploratory")
  result <- suppressWarnings(exp_auto_fit(dat, target, x, z, models = AUTO_FIT_MODELS, test_rate = 0.2, cv_folds = 2,
                                          trials_per_model = 0, automatic_features = character(0),
                                          feature_selection = "none", time_limit = 120, seed = 1, max_nrow = 60000))
  expect_setequal(unique(vapply(seen, function(s) s$model, character(1))), AUTO_FIT_MODELS)
  expect_true(any(!vapply(seen, function(s) s$score_only, logical(1)))) # The winner's holdout fit.
  for (s in seen) expect_identical(s$max_nrow, 60000, info = paste(s$model, s$score_only))
})

test_that("max_nrow = Inf reaches Random Forest without breaking its sample fraction", {
  set.seed(6)
  dat <- data.frame(target = rnorm(80), x = rnorm(80), z = rnorm(80))
  result <- suppressWarnings(exp_auto_fit(dat, target, x, z, models = "random_forest", cv_folds = 2,
                                          trials_per_model = 0, automatic_features = character(0),
                                          feature_selection = "none", time_limit = 60, seed = 1, max_nrow = Inf))
  expect_identical(result$leaderboard$status, "ok")
  expect_true(is.finite(result$winner$score))
})

test_that("a fit trains on every prepared row when Auto Fit's max_nrow is over 50000", {
  set.seed(7)
  n <- 52000
  dat <- data.frame(target = rnorm(n), x = rnorm(n))
  rows <- c()
  original <- auto_fit_call_model
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(...) {
      model_df <- original(...)
      rows <<- c(rows, sum(suppressWarnings(rf_evaluation_training_and_test(model_df))$n))
      model_df
    },
    .package = "exploratory")
  result <- suppressWarnings(exp_auto_fit(dat, target, x, models = "xgboost", test_rate = 0.2, cv_folds = 2,
                                          trials_per_model = 0, automatic_features = character(0),
                                          feature_selection = "none", time_limit = 300, seed = 1, max_nrow = 60000))
  expect_equal(result$settings$rows_used, n)
  # The holdout fit gets all n rows (training plus holdout); a 50000 cap inside the model would drop 2000.
  expect_equal(max(rows), n)
})

# tam#41427 F6: a Date / datetime target is not a classification label.
test_that("exp_auto_fit rejects a Date or datetime target with a clear message", {
  dat <- data.frame(x = rnorm(30), z = rnorm(30))
  dat$when <- as.Date("2024-01-01") + seq_len(30)
  expect_error(exp_auto_fit(dat, when, x, z, models = "xgboost"), "Date or datetime")
  dat$when <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + 3600 * seq_len(30)
  expect_error(exp_auto_fit(dat, when, x, z, models = "xgboost"), "Date or datetime")
})
