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
