# RG4 (tam#41427, PRD 11.1 / 18 / AC8): the time limit also stops a fit that is running.
# Each test makes the first search trial slow and checks that Auto Fit returns soon after
# time_limit with that trial incomplete, instead of waiting for the slow fit to end.

# Slack over time_limit for a fit that cannot be interrupted while it runs.
BUDGET_TEST_SLACK <- 15
# The tests' limit is at least BUDGET_TEST_MIN_LIMIT seconds (the slow R fit test uses 5), and
# at least BUDGET_TEST_BASELINE_FACTOR times the measured baseline, so a slow or busy CI box
# still completes every baseline (AC8 keeps it ok).
BUDGET_TEST_MIN_LIMIT <- 8
BUDGET_TEST_BASELINE_FACTOR <- 3

budget_test_data <- function(n) {
  set.seed(1)
  x <- matrix(rnorm(n * 20), n)
  dat <- data.frame(target = rowSums(sin(x)) + x[, 1] * x[, 2], x)
  dat
}

run_budget_test <- function(dat, model_name, time_limit, trials_per_model = 3) {
  predictors <- setdiff(names(dat), "target")
  started <- Sys.time()
  result <- suppressWarnings(rlang::exec(
    exp_auto_fit, df = dat, target = rlang::sym("target"),
    !!!setNames(lapply(predictors, rlang::sym), predictors),
    models = model_name, cv_folds = 2, trials_per_model = trials_per_model,
    automatic_features = character(0), feature_selection = "none",
    time_limit = time_limit, seed = 1))
  list(result = result, seconds = as.numeric(difftime(Sys.time(), started, units = "secs")))
}

# What this box needs for the fixed work around the search: a baseline-only run (data
# preparation, the baseline's folds, and the winner's holdout fit with its permutation
# importance) with a limit that never binds. AC8 allows the holdout after the limit.
calibrate_budget <- function(dat, model_name) {
  run <- run_budget_test(dat, model_name, time_limit = 600, trials_per_model = 0)
  lb <- run$result$leaderboard
  list(baseline_seconds = lb$elapsed_seconds[lb$kind == "baseline"], fixed_seconds = run$seconds)
}

# The limit for a test: min_limit, or BUDGET_TEST_BASELINE_FACTOR times the measured baseline.
budget_test_limit <- function(fixed, min_limit) {
  max(min_limit, ceiling(BUDGET_TEST_BASELINE_FACTOR * fixed$baseline_seconds))
}

# allowance: seconds over time_limit that the work outside the search may take (the winner's
# holdout fit has no budget of its own). The search itself must end within BUDGET_TEST_SLACK.
expect_cut_search <- function(run, time_limit, model_name, allowance = BUDGET_TEST_SLACK) {
  lb <- run$result$leaderboard
  expect_lt(run$seconds, time_limit + allowance, label = paste(model_name, "seconds"))
  expect_lt(max(lb$finished_seconds), time_limit + BUDGET_TEST_SLACK,
            label = paste(model_name, "search seconds"))
  search <- lb[lb$kind == "search", ]
  # CatBoost's cut comes from an iteration cap that can end a fit before the limit, so a
  # cheaper trial may start after it; every slow trial is still incomplete.
  expect_gte(nrow(search), 1, label = paste(model_name, "search rows"))
  expect_true(all(search$status == "incomplete"), info = model_name)
  expect_true(all(is.na(search$rank)), info = model_name)
  expect_equal(lb$status[lb$kind == "baseline"], "ok", info = model_name)
}

test_that("the time limit stops a slow fit in R code and the trial is incomplete", {
  dat <- budget_test_data(200)
  # Calibrated before the mock: the limit must leave the baseline's 2 folds inside it, or the
  # slow call below would be the winner's holdout fit, which has no budget (busy CI node).
  fixed <- calibrate_budget(dat, "xgboost")
  time_limit <- budget_test_limit(fixed, 5)
  state <- new.env()
  state$fits <- 0L
  original <- auto_fit_call_model
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(...) {
      state$fits <- state$fits + 1L
      if (state$fits == 3L) { # The first search fold, after the baseline's 2 folds.
        ends <- Sys.time() + time_limit + 100
        while (Sys.time() < ends) NULL
      }
      original(...)
    },
    .package = "exploratory")
  run <- run_budget_test(dat, "xgboost", time_limit = time_limit)
  expect_cut_search(run, time_limit, "slow R fit", allowance = BUDGET_TEST_SLACK + fixed$fixed_seconds)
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
    # ranger is not interrupted, only capped when the requested trees do not fit in the budget.
    # A fast box fits 20,000 trees inside the limit, so ask for far more than any box can.
    random_forest = list(ntree = 1000000)
  )
  testthat::local_mocked_bindings(
    auto_fit_random_params = function(model_name, predictor_cols, seed) slow_params[[model_name]],
    .package = "exploratory")
  for (model_name in names(slow_params)) {
    # The search candidate (20,000 rounds, 1,000,000 trees) is far longer than any limit here, while the
    # baseline is small: ranger's baseline cannot be interrupted while it is running.
    dat <- budget_test_data(if (model_name == "random_forest") 2000 else 6000)
    # The limit follows this box's speed: a busy CI node ran the baseline of one model past
    # a fixed 8 s limit (incomplete baseline, no search rows) and the winner's holdout fit
    # took 22 s there. A baseline-only run measures both on the same box and load.
    fixed <- calibrate_budget(dat, model_name)
    time_limit <- budget_test_limit(fixed, BUDGET_TEST_MIN_LIMIT)
    run <- run_budget_test(dat, model_name, time_limit)
    expect_cut_search(run, time_limit, model_name,
                      allowance = BUDGET_TEST_SLACK + fixed$fixed_seconds)
  }
})
