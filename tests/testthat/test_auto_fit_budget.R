# RG4 (tam#41427, PRD 11.1 / 18 / AC8): the time limit also stops a fit that is running.
# Each test makes the first search trial slow and checks that Auto Fit returns soon after
# time_limit with that trial incomplete, instead of waiting for the slow fit to end.

# Slack over time_limit for the baseline's cleanup and the winner's holdout fit.
BUDGET_TEST_SLACK <- 15

budget_test_data <- function(n) {
  set.seed(1)
  x <- matrix(rnorm(n * 20), n)
  dat <- data.frame(target = rowSums(sin(x)) + x[, 1] * x[, 2], x)
  dat
}

run_budget_test <- function(dat, model_name, time_limit) {
  predictors <- setdiff(names(dat), "target")
  started <- Sys.time()
  result <- suppressWarnings(rlang::exec(
    exp_auto_fit, df = dat, target = rlang::sym("target"),
    !!!setNames(lapply(predictors, rlang::sym), predictors),
    models = model_name, cv_folds = 2, trials_per_model = 3,
    automatic_features = character(0), feature_selection = "none",
    time_limit = time_limit, seed = 1))
  list(result = result, seconds = as.numeric(difftime(Sys.time(), started, units = "secs")))
}

expect_cut_search <- function(run, time_limit, model_name) {
  expect_lt(run$seconds, time_limit + BUDGET_TEST_SLACK, label = paste(model_name, "seconds"))
  lb <- run$result$leaderboard
  search <- lb[lb$kind == "search", ]
  # CatBoost's cut comes from an iteration cap that can end a fit before the limit, so a
  # cheaper trial may start after it; every slow trial is still incomplete.
  expect_gte(nrow(search), 1)
  expect_true(all(search$status == "incomplete"), info = model_name)
  expect_true(all(is.na(search$rank)), info = model_name)
  expect_equal(lb$status[lb$kind == "baseline"], "ok", info = model_name)
}

test_that("the time limit stops a slow fit in R code and the trial is incomplete", {
  dat <- budget_test_data(200)
  state <- new.env()
  state$fits <- 0L
  original <- auto_fit_call_model
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(...) {
      state$fits <- state$fits + 1L
      if (state$fits == 3L) { # The first search fold, after the baseline's 2 folds.
        ends <- Sys.time() + 120
        while (Sys.time() < ends) NULL
      }
      original(...)
    },
    .package = "exploratory")
  run <- run_budget_test(dat, "xgboost", time_limit = 5)
  expect_cut_search(run, 5, "slow R fit")
  expect_equal(state$fits, 4L) # The 3rd call was cut; the 4th is the winner's holdout fit.
})

test_that("the time limit stops a long native fit of each model (AC8)", {
  # Keep enough rows for a genuinely long native fit, while leaving headroom for
  # the other R Unit Test shards running on the same Jenkins node. The assertion
  # is about the budget transition, not the dataset size.
  slow_params <- list(
    xgboost = list(nrounds = 20000, eta = 0.0005, max_depth = 10),
    lightgbm = list(nrounds = 20000, learning_rate = 0.0005, num_leaves = 255),
    catboost = list(iterations = 20000, learning_rate = 0.0005, depth = 10),
    random_forest = list(ntree = 20000)
  )
  testthat::local_mocked_bindings(
    auto_fit_random_params = function(model_name, predictor_cols, seed) slow_params[[model_name]],
    .package = "exploratory")
  time_limit <- 8
  for (model_name in names(slow_params)) {
    # ranger's baseline uses 200 trees and cannot be interrupted safely while it
    # is running. Keep that baseline comfortably inside the budget on shared CI
    # workers (the 5000-row version took 25-29 s there, twice); the 20,000-tree search candidate remains large enough to exercise
    # the tree cap and budget transition.
    dat <- budget_test_data(if (model_name == "random_forest") 2000 else 15000)
    run <- run_budget_test(dat, model_name, time_limit)
    expect_cut_search(run, time_limit, model_name)
  }
})
