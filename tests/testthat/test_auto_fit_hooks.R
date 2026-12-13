# Engine hooks for the Auto Fit background runner (tam#41427, D3 design section 11):
# E1 cancel inside a candidate and inside feature selection, E2 progress row fields,
# E3 phase announcements, E6 a partial result built from streamed rows.

hooks_data <- function(n = 60) {
  set.seed(5)
  dat <- data.frame(target = rnorm(n), x = rnorm(n), z = rnorm(n))
  dat$target <- dat$target + 2 * dat$x
  dat$x[c(3, 11, 25)] <- NA # Gives x a missing_flag feature for feature selection.
  dat
}

# Count the model fits; cancel_callback reads the count.
counting_fits <- function() {
  state <- new.env()
  state$fits <- 0L
  original <- auto_fit_call_model
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(...) {
      state$fits <- state$fits + 1L
      original(...)
    },
    .package = "exploratory", .env = parent.frame())
  state
}

# The runner's events.ndjson round trip of one progress row (tam public/lib/auto_fit_runner.R).
runner_round_trip <- function(row) {
  line <- jsonlite::toJSON(list(type = "trial", row = row), auto_unbox = TRUE, na = "null", null = "null", digits = NA)
  jsonlite::fromJSON(as.character(line), simplifyVector = TRUE)$row
}

test_that("E1: cancel stops a candidate after the running fold, and the candidate is incomplete", {
  state <- counting_fits()
  # The baseline uses 3 folds; cancel arrives during the first search fold.
  result <- exp_auto_fit(hooks_data(), target, x, z, models = "xgboost", cv_folds = 3, trials_per_model = 3,
                         automatic_features = character(0), feature_selection = "none", time_limit = 60, seed = 2,
                         cancel_callback = function() state$fits >= 4L)
  expect_equal(state$fits, 4L + 1L) # 4 CV fits, then the winner's holdout fit.
  search <- result$leaderboard[result$leaderboard$kind == "search", ]
  expect_equal(search$status, "incomplete")
  expect_equal(search$folds, 1)
  expect_true(is.na(search$rank))
  expect_true(result$cancelled)
  expect_equal(result$leaderboard$kind[result$leaderboard$rank %in% 1], "baseline")
})

test_that("E1: cancel stops feature selection after the running fold", {
  state <- counting_fits()
  result <- exp_auto_fit(hooks_data(), target, x, z, models = "xgboost", cv_folds = 3, trials_per_model = 3,
                         automatic_features = "missing_flag", feature_selection = "permutation",
                         time_limit = 60, seed = 2, cancel_callback = function() state$fits >= 4L)
  # 3 baseline folds, 1 selection fold, no search trial, then the winner's holdout fit.
  expect_equal(state$fits, 5L)
  expect_equal(result$leaderboard$kind, "baseline")
  expect_true(result$cancelled)
})

test_that("E2: every progress row and leaderboard row carries params_summary, feature_set_size and rounds", {
  rows <- list()
  result <- exp_auto_fit(hooks_data(), target, x, z, models = "xgboost", cv_folds = 3, trials_per_model = 2,
                         automatic_features = "missing_flag", feature_selection = "none", time_limit = 60, seed = 2,
                         progress_callback = function(row) rows[[length(rows) + 1L]] <<- row)
  expect_length(rows, 3)
  for (row in rows) {
    expect_true(all(c("params_summary", "feature_set_size", "rounds") %in% names(row)))
    expect_type(row$params_summary, "character")
    expect_true(row$rounds >= 1)
    expect_match(row$params_summary, paste0("rounds ", row$rounds, "$"))
  }
  baseline <- rows[[1]]
  expect_equal(baseline$kind, "baseline")
  expect_equal(baseline$feature_set_size, 0L) # 0 = original columns.
  # The default settings (tam's nrounds 200, eta 0.1) and the formal defaults of the other main settings.
  expect_equal(baseline$params_summary, paste0("max_depth 6, eta 0.1, subsample 1, rounds ", baseline$rounds))
  expect_equal(rows[[2]]$params_summary, paste0("max_depth 6, eta 0.1, subsample 1, rounds ", rows[[2]]$rounds))
  expect_equal(rows[[2]]$feature_set_size, 1L)
  search <- rows[[3]] # A drawn-settings trial (the first search trial may use the defaults).
  expect_equal(search$feature_set_size, 1L)
  expect_match(search$params_summary, "^max_depth [0-9]+, eta [0-9.]+, subsample [0-9.]+, rounds [0-9]+$")
  # The recipe's holdout fit trains with the same round count the row shows.
  recipe <- result$recipes[[search$candidate_index]]
  expect_equal(search$rounds, max(1L, as.integer(stats::median(recipe$cv_rounds))))

  lb <- result$leaderboard[order(result$leaderboard$candidate_index), ]
  expect_equal(lb$params_summary, vapply(rows, function(r) r$params_summary, character(1)))
  expect_equal(lb$feature_set_size, vapply(rows, function(r) r$feature_set_size, integer(1)))
})

test_that("E2: random forest has no round count, so its summary lists settings only", {
  details <- auto_fit_row_details("random_forest", list(ntree = 300L, mtry = 2, nodesize = 5L, max.depth = NULL),
                                  NULL, numeric(0))
  expect_equal(details$params_summary, "ntree 300, mtry 2, nodesize 5")
  expect_true(is.na(details$rounds))
  expect_equal(details$feature_set_size, 0L)
})

test_that("E2: a default-settings candidate shows the settings it runs with, never an empty cell", {
  # Random Forest's default settings send nothing, so the cell shows exp's formal defaults.
  rf <- auto_fit_row_details("random_forest", AUTO_FIT_MODEL_DEFAULTS$random_forest,
                             list(list(name = "auto_a_missing", kind = "missing_flag", source = "a", params = list())),
                             numeric(0))
  expect_equal(rf$params_summary, "ntree 200, nodesize 12")
  expect_equal(auto_fit_row_details("catboost", AUTO_FIT_MODEL_DEFAULTS$catboost, NULL, 40)$params_summary,
               "depth 6, learning_rate 0.1, l2_leaf_reg 3, rounds 40")
  expect_equal(auto_fit_row_details("lightgbm", AUTO_FIT_MODEL_DEFAULTS$lightgbm, NULL, 40)$params_summary,
               "num_leaves 31, learning_rate 0.1, min_data_in_leaf 20, rounds 40")
})

test_that("E3: phase_callback announces the plan, feature selection per model and the holdout evaluation", {
  phases <- list()
  rows <- list()
  record <- function(event) phases[[length(phases) + 1L]] <<- c(event, list(after_rows = length(rows)))
  exp_auto_fit(hooks_data(), target, x, z, models = "xgboost", cv_folds = 3, trials_per_model = 1,
               automatic_features = "missing_flag", feature_selection = "permutation", time_limit = 60, seed = 2,
               progress_callback = function(row) rows[[length(rows) + 1L]] <<- row,
               phase_callback = record)
  expect_equal(vapply(phases, function(p) p$phase, character(1)), c("plan", "feature_selection", "holdout"))
  expect_equal(vapply(phases, function(p) p$model, character(1)), c(NA, "xgboost", "xgboost"))
  # The plan comes before any row, selection after the baseline row, the holdout after every row.
  expect_equal(vapply(phases, function(p) p$after_rows, integer(1)), c(0L, 1L, 2L))
})

test_that("E3: only the plan is announced when selection is off and nothing is ranked", {
  phases <- list()
  exp_auto_fit(hooks_data(), target, x, z, models = "xgboost", cv_folds = 3, trials_per_model = 0,
               automatic_features = character(0), feature_selection = "none", time_limit = 60,
               cancel_callback = function() TRUE,
               phase_callback = function(event) phases[[length(phases) + 1L]] <<- event)
  expect_equal(vapply(phases, function(p) p$phase, character(1)), "plan") # tam#41680: the plan always comes first.
})

test_that("E6: a partial result from streamed rows ranks them as the engine does, with no recipes", {
  rows <- list()
  full <- exp_auto_fit(hooks_data(), target, x, z, models = c("xgboost", "random_forest"), cv_folds = 3,
                       trials_per_model = 1, automatic_features = character(0), feature_selection = "none",
                       time_limit = 60, seed = 2,
                       progress_callback = function(row) rows[[length(rows) + 1L]] <<- runner_round_trip(row))
  partial <- auto_fit_partial_result(rows)

  expect_s3_class(partial, "auto_fit_result")
  expect_true(partial$partial)
  expect_true(partial$cancelled)
  expect_length(partial$recipes, 0)
  expect_null(partial$winner_recipe)
  expect_true(is.na(partial$winner$score))
  expect_equal(partial$metric, full$metric)
  expect_equal(partial$leaderboard$candidate_index, full$leaderboard$candidate_index)
  expect_equal(partial$leaderboard$rank, full$leaderboard$rank)
  expect_equal(partial$leaderboard$cv_score, full$leaderboard$cv_score)
  expect_equal(setdiff(names(full$leaderboard), names(partial$leaderboard)), character(0))
  expect_equal(lapply(partial$leaderboard, class), lapply(full$leaderboard, class)[names(partial$leaderboard)])
  expect_true(all(is.na(partial$leaderboard$holdout_score)))
  expect_equal(partial$elapsed_seconds, max(full$leaderboard$finished_seconds))
})

test_that("E6: error and incomplete rows that came through JSON nulls follow the ok rows unranked", {
  row <- function(i, status, score, sd = 0.1, error = NA_character_) {
    runner_round_trip(c(data.frame(candidate_index = i, model = "xgboost", kind = "search", metric = "rmse",
                                   higher_is_better = FALSE, cv_score = score, cv_sd = sd, folds = 3L,
                                   elapsed_seconds = i, finished_seconds = 10 * i, status = status, error = error,
                                   params_summary = "rounds 5", feature_set_size = 0L, rounds = 5L,
                                   stringsAsFactors = FALSE),
                        list(trial = i - 1L)))
  }
  rows <- list(row(1L, "error", NA_real_, NA_real_, "boom"), row(2L, "ok", 2.5), row(3L, "incomplete", 1.0),
               row(4L, "ok", 1.5))
  expect_null(rows[[1]]$cv_score) # The JSON round trip turned NA into NULL.
  lb <- auto_fit_partial_result(rows)$leaderboard
  expect_equal(lb$candidate_index, c(4L, 2L, 1L, 3L))
  expect_equal(lb$rank, c(1L, 2L, NA, NA))
  expect_type(lb$cv_score, "double")
  expect_type(lb$error, "character")
  expect_equal(lb$error[lb$candidate_index == 1L], "boom")
  expect_false("trial" %in% names(lb))
})

test_that("E6: no streamed rows give an empty leaderboard and no winner", {
  partial <- auto_fit_partial_result(list())
  expect_equal(nrow(partial$leaderboard), 0)
  expect_null(partial$winner_recipe)
  expect_true(partial$cancelled)
})

test_that("E6: a data frame of rows, as fromJSON returns for a JSON array, gives the same result", {
  rows <- list()
  exp_auto_fit(hooks_data(), target, x, z, models = "xgboost", cv_folds = 3, trials_per_model = 2,
               automatic_features = character(0), feature_selection = "none", time_limit = 60, seed = 2,
               progress_callback = function(row) rows[[length(rows) + 1L]] <<- row)
  json <- jsonlite::toJSON(lapply(rows, function(row) runner_round_trip(row)), auto_unbox = TRUE,
                           na = "null", null = "null", digits = NA)
  as_df <- jsonlite::fromJSON(as.character(json), simplifyVector = TRUE)
  expect_s3_class(as_df, "data.frame")
  expect_equal(auto_fit_partial_result(as_df)$leaderboard, auto_fit_partial_result(rows)$leaderboard)
})
