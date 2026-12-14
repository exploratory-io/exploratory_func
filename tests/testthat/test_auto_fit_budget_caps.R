# tam#41680 Phase 0 A: the speeds the budget caps use, the caps themselves, why a candidate is
# incomplete, and which candidates the dispatchers start near the time limit.

#' A run context with only what auto_fit_call_within_budget reads besides the data.
#' @noRd
budget_unit_run <- function(time_limit = 600, speed = list()) {
  list(time_limit = time_limit, started = Sys.time(), speed = list2env(speed, envir = new.env()),
       data = NULL, target_col = "target", predictor_cols = "x", max_nrow = 100, threads_per_trial = NULL)
}

#' A fitted model data frame as auto_fit_call_within_budget reads it: Random Forest's tree count, or a
#' CatBoost model without a best iteration (it trained every iteration it was given).
#' @noRd
budget_fake_model_df <- function(num_trees = NULL) {
  tibble::tibble(model = list(list(num.trees = num_trees)))
}

test_that("a feature selection fit does not set the speed the caps use; a search or baseline fit does", {
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(data, target_col, predictor_cols, model_name, params, ...) {
      budget_fake_model_df(if (model_name == "random_forest") params$ntree else NULL)
    },
    .package = "exploratory")
  for (model_name in c("random_forest", "catboost")) {
    params <- if (model_name == "random_forest") list(ntree = 50) else list(iterations = 20, depth = 6)
    run <- budget_unit_run()
    fit <- auto_fit_call_within_budget(run, model_name, params, NULL, NULL, 1, score_only = FALSE)
    expect_false(fit$timed_out, info = model_name)
    expect_false(exists(model_name, envir = run$speed, inherits = FALSE), info = model_name)
    auto_fit_call_within_budget(run, model_name, params, NULL, NULL, 1, score_only = TRUE)
    expect_true(exists(model_name, envir = run$speed, inherits = FALSE), info = model_name)
  }
})
