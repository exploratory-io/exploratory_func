# tam#41680: the trial loop is a plan (task list) run by a dispatcher. These tests pin the
# sequential behavior to a snapshot taken from the loop before the refactor (AC1), so the
# refactor and the parallel executor that follows cannot change what a sequential run does.
#
# Refresh the snapshot only on purpose, from code whose sequential behavior is known good:
#   AUTO_FIT_UPDATE_SNAPSHOT=true Rscript -e 'testthat::test_file("tests/testthat/test_auto_fit_parallel.R")'

AUTO_FIT_SNAPSHOT_FILE <- "fixtures/auto_fit_sequential_snapshot.rds"
AUTO_FIT_SNAPSHOT_TOLERANCE <- 1e-8

#' Small deterministic data with every automatic feature kind: a date column (date parts), a numeric
#' column with missing values (missing flag) and a category with more than 12 values (encodings).
#' @noRd
parallel_snapshot_data <- function(n = 300) {
  set.seed(41680)
  dat <- data.frame(x = rnorm(n), z = runif(n),
                    when = as.Date("2024-01-01") + sample(0:365, n, replace = TRUE),
                    shop = sample(paste0("s", 1:20), n, replace = TRUE), stringsAsFactors = FALSE)
  dat$target <- 2 * dat$x + dat$z + as.numeric(format(dat$when, "%m")) / 6 +
    as.numeric(sub("s", "", dat$shop)) / 10 + rnorm(n, sd = 0.3)
  dat$x[seq(5, n, by = 17)] <- NA
  dat
}

#' Run Auto Fit on the snapshot data with a trial budget (not a time budget).
#' @noRd
run_parallel_snapshot <- function(...) {
  args <- list(models = AUTO_FIT_MODELS, cv_folds = 3, trials_per_model = 3, time_limit = 3600, seed = 7)
  args <- utils::modifyList(args, list(...))
  rlang::exec(exp_auto_fit, df = parallel_snapshot_data(), target = rlang::sym("target"),
              rlang::sym("x"), rlang::sym("z"), rlang::sym("when"), rlang::sym("shop"), !!!args)
}

#' What a sequential run must reproduce: the leaderboard without its timings, each candidate's
#' settings and features, the selected features and how the run ended.
#' @noRd
parallel_snapshot_of <- function(result) {
  lb <- result$leaderboard
  list(
    leaderboard = lb[, c("candidate_index", "model", "kind", "cv_score", "cv_sd", "folds", "status",
                         "params_summary", "feature_set_size", "rank", "holdout_score")],
    params = lapply(result$recipes, function(recipe) recipe$params),
    seeds = vapply(result$recipes, function(recipe) recipe$seed, numeric(1)),
    features = lapply(result$recipes, function(recipe) vapply(recipe$features, function(s) s$name, character(1))),
    selection = lapply(result$selection, function(s) s$kept),
    end_reason = result$end_reason
  )
}

#' The snapshot scenarios: selection on, selection off, target encoding only (CatBoost then has no
#' candidate feature, so no selection and drawn settings on its first search trial), and a Stop after
#' 6 trials (it lands just before the third model's feature selection).
#' @noRd
parallel_snapshot_scenarios <- function() {
  completed <- 0L
  list(
    selection_on = parallel_snapshot_of(run_parallel_snapshot(feature_selection = "permutation")),
    selection_off = parallel_snapshot_of(run_parallel_snapshot(feature_selection = "none")),
    catboost_no_features = parallel_snapshot_of(run_parallel_snapshot(
      feature_selection = "permutation", automatic_features = "target_encoding", trials_per_model = 2)),
    cancel_after_6 = parallel_snapshot_of(run_parallel_snapshot(
      feature_selection = "permutation",
      progress_callback = function(row) completed <<- completed + 1L,
      cancel_callback = function() completed >= 6L))
  )
}

all_auto_fit_models_available <- function() {
  all(vapply(AUTO_FIT_MODELS, auto_fit_model_available, logical(1)))
}

test_that("AC1: a sequential run reproduces the snapshot taken before the plan/dispatcher refactor", {
  skip_on_cran()
  # The snapshot covers all four models; a machine without one of them runs a different search.
  skip_if_not(all_auto_fit_models_available(), "the snapshot needs every Auto Fit model package")
  actual <- parallel_snapshot_scenarios()
  if (identical(Sys.getenv("AUTO_FIT_UPDATE_SNAPSHOT"), "true")) {
    saveRDS(actual, test_path(AUTO_FIT_SNAPSHOT_FILE))
  }
  expected <- readRDS(test_path(AUTO_FIT_SNAPSHOT_FILE))
  for (scenario in names(expected)) {
    expect_equal(actual[[scenario]], expected[[scenario]], tolerance = AUTO_FIT_SNAPSHOT_TOLERANCE,
                 info = scenario)
  }
  # The scenarios exercise what they are named for.
  expect_identical(expected$cancel_after_6$end_reason, "stopped")
  expect_equal(nrow(expected$cancel_after_6$leaderboard), 6)
  expect_true(length(expected$selection_on$selection) == length(AUTO_FIT_MODELS))
})
