# `score_only` argument of exp_xgboost, exp_lightgbm, exp_catboost and calc_feature_imp (tam #41427, PR 1b).
# score_only = TRUE skips variable importance and partial dependence, but the test score must stay
# identical to a normal run (PRD D19), since Auto Fit scores its CV folds with score_only = TRUE.
context("score_only argument")

score_only_fits <- list(
  exp_xgboost = function(df, ...) exp_xgboost(df, ..., nrounds = 5),
  exp_lightgbm = function(df, ...) exp_lightgbm(df, ..., nrounds = 5),
  exp_catboost = function(df, ...) exp_catboost(df, ..., iterations = 10),
  calc_feature_imp = function(df, ...) calc_feature_imp(df, ..., ntree = 20)
)

score_only_data <- function() {
  set.seed(3)
  n <- 120
  d <- tibble::tibble(x1 = rnorm(n), x2 = rnorm(n), x3 = sample(c("a", "b", "c"), n, TRUE))
  d$y <- d$x1 * 2 + d$x2 + rnorm(n)
  d$flag <- d$y > 0
  d$cls <- cut(d$y, 3, labels = c("lo", "mid", "hi"))
  d[[SPLIT_STRESS_COL]] <- rnorm(n)
  d
}

for (label in names(score_only_fits)) {
  fit <- score_only_fits[[label]]
  d <- score_only_data()

  for (target in c("y", "flag", "cls")) {
    test_that(paste(label, target, "score_only = TRUE gives the same test score as a normal run (PRD D19)"), {
      args <- list(d, rlang::sym(target), quote(x1), quote(x2), quote(x3), rlang::sym(SPLIT_STRESS_COL),
                   test_rate = 0.3, seed = 7)
      full <- do.call(fit, args)
      fast <- do.call(fit, c(args, list(score_only = TRUE)))

      expect_equal(fast$model[[1]]$prediction_test, full$model[[1]]$prediction_test)
      expect_equal(fast$model[[1]]$prediction_training, full$model[[1]]$prediction_training)
      expect_equal(rf_evaluation_training_and_test(fast), rf_evaluation_training_and_test(full))
      if (target == "cls") {
        expect_equal(rf_evaluation_training_and_test(fast, type = "evaluation_by_class"),
                     rf_evaluation_training_and_test(full, type = "evaluation_by_class"))
      }
      if (target != "y") { # A confusion matrix exists only for classification.
        expect_equal(rf_evaluation_training_and_test(fast, type = "conf_mat"),
                     rf_evaluation_training_and_test(full, type = "conf_mat"))
      }
    })
  }

  test_that(paste(label, "score_only = TRUE skips importance and partial dependence and marks the model"), {
    m <- fit(d, y, x1, x2, x3, test_rate = 0.3, seed = 7, score_only = TRUE, pd_with_bin_means = TRUE)
    model <- m$model[[1]]
    expect_true(isTRUE(model$score_only))
    expect_true(inherits(model$imp_df, "error"))
    expect_match(conditionMessage(model$imp_df), "score_only")
    expect_length(model$imp_vars, 0)
    expect_null(model$partial_dependence)
    expect_null(model$partial_binning)
    imp <- m %>% tidy_rowwise(model, type = "importance")
    expect_equal(nrow(imp), 0)
    pd <- m %>% tidy_rowwise(model, type = "partial_dependence")
    expect_equal(nrow(pd), 0)
  })

  test_that(paste(label, "score_only defaults to FALSE and keeps importance and partial dependence"), {
    m <- fit(d, y, x1, x2, x3, test_rate = 0.3, seed = 7)
    model <- m$model[[1]]
    expect_false(isTRUE(model$score_only))
    expect_false(inherits(model$imp_df, "error"))
    expect_true(length(model$imp_vars) > 0)
    expect_false(is.null(model$partial_dependence))
  })

  test_that(paste(label, "score_only must be TRUE or FALSE"), {
    expect_error(fit(d, y, x1, x2, score_only = "yes"), "score_only")
    expect_error(fit(d, y, x1, x2, score_only = NA), "score_only")
    expect_error(fit(d, y, x1, x2, score_only = c(TRUE, FALSE)), "score_only")
  })
}

test_that("calc_feature_imp score_only = TRUE skips Boruta too", {
  d <- score_only_data()
  full <- calc_feature_imp(d, y, x1, x2, x3, ntree = 20, test_rate = 0.3, seed = 7, with_boruta = TRUE, boruta_max_runs = 11)
  fast <- calc_feature_imp(d, y, x1, x2, x3, ntree = 20, test_rate = 0.3, seed = 7, with_boruta = TRUE, boruta_max_runs = 11,
                           score_only = TRUE)
  expect_false(is.null(full$model[[1]]$boruta))
  expect_null(fast$model[[1]]$boruta)
  expect_equal(fast$model[[1]]$prediction_test, full$model[[1]]$prediction_test)
})
