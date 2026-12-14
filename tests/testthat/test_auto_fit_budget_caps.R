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

test_that("the Random Forest tree cap leaves a 1.25x margin, so an accurately timed fit that fits is not cut", {
  # Phase 0 A, sequential smoke: 0.0529 s/tree, 200 trees need 10.6 s, 17.6 s were left; x2 capped it at 166.
  run <- budget_unit_run(speed = list(random_forest = list(seconds_per_tree = 0.0529)))
  expect_null(auto_fit_random_forest_tree_cap(run, list(ntree = 200), 17.6))
  expect_equal(auto_fit_random_forest_tree_cap(run, list(ntree = 200), 10),
               floor(10 / (0.0529 * AUTO_FIT_RANDOM_FOREST_CAP_SAFETY_FACTOR)))
  expect_equal(AUTO_FIT_RANDOM_FOREST_CAP_SAFETY_FACTOR, 1.25)
  expect_null(auto_fit_random_forest_tree_cap(budget_unit_run(), list(ntree = 200), 1)) # No speed yet.
})

test_that("the CatBoost cap prices a depth from the nearest measured depth: 1.5x per level deeper, 1/1.3 per level shallower", {
  expect_equal(c(AUTO_FIT_CATBOOST_DEEPER_FACTOR, AUTO_FIT_CATBOOST_SHALLOWER_FACTOR), c(1.5, 1.3))
  speed_at <- function(by_depth) budget_unit_run(speed = list(catboost = list(by_depth = by_depth)))
  # Phase 0 A cand 51: 0.004744 s/it measured at depth 7, a depth-10 fit of 1000 iterations with 23.1 s left.
  # 2^3 priced it 3.2x too slow and capped it at 608; it needed 11.8 s.
  run <- speed_at(c(`7` = 0.004744))
  expect_null(auto_fit_catboost_iteration_cap(run, list(iterations = 1000, depth = 10), 23.1))
  expect_equal(auto_fit_catboost_iteration_cap(run, list(iterations = 1000, depth = 10), 10),
               floor(10 / (0.004744 * 1.5^3)))
  # Cand 59: depth 6 priced at the depth-9 speed without a discount.
  run <- speed_at(c(`9` = 0.007771))
  expect_equal(auto_fit_catboost_iteration_cap(run, list(iterations = 1000, depth = 6), 0.7),
               floor(0.7 / (0.007771 / 1.3^3)))
  # A measured depth is used as it is, and the nearest measured depth wins.
  run <- speed_at(c(`4` = 0.001, `8` = 0.006, `10` = 0.012))
  expect_equal(auto_fit_catboost_iteration_cap(run, list(iterations = 1000, depth = 8), 3), floor(3 / 0.006))
  expect_equal(auto_fit_catboost_iteration_cap(run, list(iterations = 1000, depth = 7), 3), floor(3 / (0.006 / 1.3)))
  # Equally near: the higher of the two estimates (depth 6 from 4: 0.00225, from 8: 0.00355; depth 9
  # from 8: 0.009, from 10: 0.00923).
  expect_equal(auto_fit_catboost_iteration_cap(run, list(iterations = 1000, depth = 6), 3), floor(3 / (0.006 / 1.3^2)))
  expect_equal(auto_fit_catboost_iteration_cap(run, list(iterations = 1000, depth = 9), 3), floor(3 / (0.012 / 1.3)))
  # No params: the default depth and iteration count.
  expect_null(auto_fit_catboost_iteration_cap(speed_at(c(`6` = 0.001)), list(), 10))
  expect_null(auto_fit_catboost_iteration_cap(budget_unit_run(), list(iterations = 1000), 0.1)) # No speed yet.
})

test_that("each CatBoost fit keeps its speed under its own depth", {
  testthat::local_mocked_bindings(auto_fit_call_model = function(...) budget_fake_model_df(),
                                  .package = "exploratory")
  run <- budget_unit_run()
  auto_fit_call_within_budget(run, "catboost", list(iterations = 20, depth = 6), NULL, NULL, 1)
  auto_fit_call_within_budget(run, "catboost", list(iterations = 20, depth = 9), NULL, NULL, 1)
  auto_fit_call_within_budget(run, "catboost", list(iterations = 20), NULL, NULL, 1) # The default depth, 6, again.
  expect_setequal(names(run$speed$catboost$by_depth), c("6", "9"))
  expect_true(all(run$speed$catboost$by_depth > 0))
})

test_that("a worker sends back only the speeds it measured; the parent merges CatBoost's by depth", {
  sent <- list(catboost = list(by_depth = c(`6` = 0.002, `8` = 0.005)), random_forest = list(seconds_per_tree = 0.01))
  expect_null(auto_fit_speed_changes("catboost", sent$catboost, sent$catboost))
  expect_equal(auto_fit_speed_changes("catboost", sent$catboost, list(by_depth = c(`6` = 0.002, `8` = 0.005, `9` = 0.007))),
               list(by_depth = c(`9` = 0.007)))
  expect_equal(auto_fit_speed_changes("catboost", NULL, list(by_depth = c(`6` = 0.003))), list(by_depth = c(`6` = 0.003)))
  expect_null(auto_fit_speed_changes("random_forest", sent$random_forest, sent$random_forest))
  expect_equal(auto_fit_speed_changes("random_forest", NULL, list(seconds_per_tree = 0.02)), list(seconds_per_tree = 0.02))

  # Two workers measured different depths; neither result drops the other's.
  run <- budget_unit_run(speed = sent)
  run$feature_specs <- list()
  state <- auto_fit_dispatch_state(data.frame(kind = character(0)))
  select_outcome <- function(speed) {
    list(job = list(task = list(kind = "select", model = "catboost"), specs = list()),
         result = list(selected = list(), speed = speed))
  }
  state <- auto_fit_absorb_outcome(run, state, select_outcome(list(catboost = list(by_depth = c(`9` = 0.007)))))
  state <- auto_fit_absorb_outcome(run, state, select_outcome(list(catboost = list(by_depth = c(`4` = 0.001)))))
  expect_equal(run$speed$catboost$by_depth[c("4", "6", "8", "9")], c(`4` = 0.001, `6` = 0.002, `8` = 0.005, `9` = 0.007))
  auto_fit_absorb_outcome(run, state, select_outcome(list(random_forest = list(seconds_per_tree = 0.03))))
  expect_equal(run$speed$random_forest, list(seconds_per_tree = 0.03))
})

test_that("a fit cut short says why: time_limit for the clock, budget_cap for the iteration or tree cap", {
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(data, target_col, predictor_cols, model_name, params, ...) {
      budget_fake_model_df(if (model_name == "random_forest") params$ntree else NULL)
    },
    .package = "exploratory")
  slow <- list(catboost = list(by_depth = c(`6` = 1)), random_forest = list(seconds_per_tree = 1))
  capped <- auto_fit_call_within_budget(budget_unit_run(speed = slow), "catboost", list(iterations = 10000), NULL, NULL, 1)
  expect_equal(capped[c("timed_out", "reason")], list(timed_out = TRUE, reason = "budget_cap"))
  capped <- auto_fit_call_within_budget(budget_unit_run(speed = slow), "random_forest", list(ntree = 10000), NULL, NULL, 1)
  expect_equal(capped[c("timed_out", "reason")], list(timed_out = TRUE, reason = "budget_cap"))
  out_of_time <- budget_unit_run(time_limit = 600)
  out_of_time$started <- Sys.time() - 601
  expect_equal(auto_fit_call_within_budget(out_of_time, "xgboost", list(), NULL, NULL, 1)$reason, "time_limit")
  fitted <- auto_fit_call_within_budget(budget_unit_run(), "xgboost", list(), NULL, NULL, 1)
  expect_false(fitted$timed_out)
  expect_true(is.na(fitted$reason))
})

test_that("the time limit interrupting a fit is reason time_limit", {
  testthat::local_mocked_bindings(auto_fit_call_model = function(...) stop("reached elapsed time limit"),
                                  .package = "exploratory")
  cut <- auto_fit_call_within_budget(budget_unit_run(), "xgboost", list(), NULL, NULL, 1)
  expect_equal(cut[c("timed_out", "reason")], list(timed_out = TRUE, reason = "time_limit"))
})

#' A small exp_auto_fit run for the incomplete-reason tests: two folds, no features, one search trial.
#' @noRd
budget_small_run <- function(...) {
  set.seed(1)
  dat <- data.frame(X1 = rnorm(120), X2 = rnorm(120))
  dat$target <- dat$X1 + sin(dat$X2) + rnorm(120, sd = 0.1)
  args <- utils::modifyList(list(models = "xgboost", cv_folds = 2, trials_per_model = 1, automatic_features = character(0),
                                 feature_selection = "none", time_limit = 600, seed = 1), list(...))
  suppressWarnings(rlang::exec(exp_auto_fit, df = dat, target = rlang::sym("target"), rlang::sym("X1"), rlang::sym("X2"), !!!args))
}

test_that("the leaderboard records each incomplete candidate's reason; ok rows have none", {
  calls <- 0L
  original <- auto_fit_call_within_budget
  testthat::local_mocked_bindings(
    auto_fit_call_within_budget = function(...) {
      calls <<- calls + 1L
      if (calls == 3L) return(list(model_df = NULL, timed_out = TRUE, reason = "budget_cap")) # The search's first fold.
      original(...)
    },
    .package = "exploratory")
  lb <- budget_small_run()$leaderboard
  lb <- lb[order(lb$candidate_index), ]
  expect_equal(lb$status, c("ok", "incomplete"))
  expect_equal(lb$incomplete_reason, c(NA_character_, "budget_cap"))
})

test_that("a Stop between folds makes the candidate incomplete with reason stopped", {
  fits <- 0L
  original <- auto_fit_call_model
  testthat::local_mocked_bindings(
    auto_fit_call_model = function(...) {
      fits <<- fits + 1L
      original(...)
    },
    .package = "exploratory")
  # Stop after the search's first fold (the baseline has two): the check before its second fold sees it.
  result <- budget_small_run(cancel_callback = function() fits >= 3L)
  lb <- result$leaderboard[order(result$leaderboard$candidate_index), ]
  expect_equal(lb$status, c("ok", "incomplete"))
  expect_equal(lb$incomplete_reason, c(NA_character_, "stopped"))
  expect_equal(result$end_reason, "stopped")
})

test_that("the Time limit check counts the incomplete candidates by reason, in English and Japanese", {
  result <- budget_small_run(trials_per_model = 0)
  base <- result$leaderboard
  cut <- base[c(1, 1, 1, 1), ]
  cut$candidate_index <- 2:5
  cut$status <- "incomplete"
  cut$incomplete_reason <- c("time_limit", "budget_cap", "budget_cap", "stopped")
  result$leaderboard <- rbind(base, cut)
  message_of <- function(language) {
    checks <- tidy_auto_fit(result, type = "checks", language = language, pretty.name = FALSE)
    checks$message[checks$check == auto_fit_tr("Time limit", language)]
  }
  en <- message_of("en")
  expect_match(en, "4 candidates were cut short", fixed = TRUE)
  expect_match(en, "1 were running when the time limit was reached.", fixed = TRUE)
  expect_match(en, "2 were stopped early by the iteration or tree limit that keeps a fit within the time left.", fixed = TRUE)
  expect_match(en, "1 were running when the run was stopped.", fixed = TRUE)
  ja <- message_of("ja")
  expect_match(ja, auto_fit_tr("{n} were stopped early by the iteration or tree limit that keeps a fit within the time left.", "ja", n = "2"),
               fixed = TRUE)
  expect_false(grepl("[A-Za-z]{4}", ja)) # No English sentence left in the Japanese message.
  # An older result without the column: the count only.
  result$leaderboard$incomplete_reason <- NULL
  expect_false(grepl("time limit was reached", message_of("en"), fixed = TRUE))
})

# --- The start gate near the time limit -----------------------------------------------------------

#' A run with `left` seconds of a 600-second limit left, for the dispatchers.
#' @noRd
gate_run <- function(left, cancel_callback = NULL) {
  list(started = Sys.time() - (600 - left), time_limit = 600, cancel_callback = cancel_callback,
       progress_callback = NULL, phase_callback = NULL, feature_specs = list(), predictor_cols = "x",
       metric = list(name = "rmse", higher_is_better = FALSE), speed = new.env())
}

#' The leaderboard row a fake executor returns: ok, with the given seconds.
#' @noRd
gate_row <- function(task, seconds) {
  data.frame(candidate_index = task$candidate_index, model = task$model, kind = task$kind, status = "ok",
             cv_score = 1, elapsed_seconds = seconds, stringsAsFactors = FALSE)
}

# Baselines then two search steps of XGBoost and LightGBM: candidates 1..6, models alternating.
gate_plan <- function() auto_fit_plan(c("xgboost", "lightgbm"), 2, 1, list(), "none")
GATE_SECONDS <- c(xgboost = 30, lightgbm = 1)

test_that("one at a time: a search trial starts only when the time left covers its model's mean candidate time", {
  started <- integer(0)
  executor <- function(run, job) {
    started <<- c(started, job$task$candidate_index)
    list(row = gate_row(job$task, GATE_SECONDS[[job$task$model]]), recipe = list())
  }
  # 10 s left: the 30-s XGBoost search trials do not start, the 1-s LightGBM ones do.
  out <- auto_fit_dispatch(gate_run(10), gate_plan(), executor)
  expect_equal(started, c(1L, 2L, 4L, 6L))
  expect_equal(out$end_reason, "time_limit")
  # Enough time: everything runs, and the run ends because the trials are done.
  started <- integer(0)
  out <- auto_fit_dispatch(gate_run(500), gate_plan(), executor)
  expect_equal(started, 1:6)
  expect_null(out$end_reason)
  # Baselines are not gated (only the stop check before them applies); a model without an ok
  # candidate yet keeps the old rule.
  started <- integer(0)
  executor_error <- function(run, job) {
    started <<- c(started, job$task$candidate_index)
    row <- gate_row(job$task, 100)
    row$status <- "error"
    list(row = row, recipe = list())
  }
  auto_fit_dispatch(gate_run(0.5), gate_plan(), executor_error)
  expect_equal(started, 1:6)
})

test_that("in workers: a search trial starts only when the time left covers its model's mean candidate time", {
  pool <- new.env()
  pool$jobs <- list(NULL, NULL)
  pool$size <- 2L
  pool$draining <- FALSE
  started <- integer(0)
  testthat::local_mocked_bindings(
    auto_fit_pool_idle = function(pool) which(vapply(pool$jobs, is.null, logical(1))),
    auto_fit_pool_submit = function(pool, slot, job) {
      started <<- c(started, job$task$candidate_index)
      pool$jobs[[slot]] <- job
    },
    auto_fit_pool_collect = function(pool, wait_ms) {
      lapply(auto_fit_pool_busy(pool), function(slot) {
        job <- pool$jobs[[slot]]
        pool$jobs[slot] <- list(NULL)
        list(job = job, result = list(row = gate_row(job$task, GATE_SECONDS[[job$task$model]]), recipe = list(), speed = list()))
      })
    },
    .package = "exploratory")
  out <- auto_fit_dispatch_parallel(gate_run(10), gate_plan(), pool, NULL, function(n) NULL, NA_character_)
  expect_equal(sort(started), c(1L, 2L, 4L, 6L))
  expect_equal(out$end_reason, "time_limit")
  started <- integer(0)
  out <- auto_fit_dispatch_parallel(gate_run(500), gate_plan(), pool, NULL, function(n) NULL, NA_character_)
  expect_equal(sort(started), 1:6)
  expect_null(out$end_reason)
})

test_that("the Time limit check says the run stopped when the gate left trials unstarted and none was cut", {
  result <- budget_small_run(trials_per_model = 0)
  checks <- tidy_auto_fit(result, type = "checks", pretty.name = FALSE)
  expect_equal(checks$result[checks$check == "Time limit"], "pass")
  result$end_reason <- "time_limit"
  checks <- tidy_auto_fit(result, type = "checks", pretty.name = FALSE)
  expect_equal(checks$result[checks$check == "Time limit"], "info")
})
