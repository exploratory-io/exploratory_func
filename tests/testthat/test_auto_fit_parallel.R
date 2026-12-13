# tam#41680: the trial loop is a plan (task list) run by a dispatcher. These tests pin the
# sequential behavior to a snapshot taken from the loop before the refactor (AC1), so the
# refactor and the parallel executor that follows cannot change what a sequential run does.
#
# Refresh the snapshot only on purpose, from code whose sequential behavior is known good:
#   AUTO_FIT_UPDATE_SNAPSHOT=true Rscript -e 'testthat::test_file("tests/testthat/test_auto_fit_parallel.R")'

AUTO_FIT_SNAPSHOT_FILE <- "fixtures/auto_fit_sequential_snapshot.rds"
AUTO_FIT_SNAPSHOT_TOLERANCE <- 1e-8
# Scores differ in the last digits between platforms and R versions (BLAS, compilers, the model
# libraries' builds), and the rank follows the scores. They are compared only where the snapshot
# was recorded; everything else (candidates, kinds, settings, seeds, features) on every platform.
AUTO_FIT_SNAPSHOT_SCORE_COLUMNS <- c("cv_score", "cv_sd", "holdout_score", "rank")

#' Where a snapshot is recorded: the R platform string and R's major.minor version.
#' @noRd
parallel_snapshot_platform <- function() {
  list(platform = R.version$platform, r_version = paste(R.version$major, sub("\\..*", "", R.version$minor), sep = "."))
}

#' A scenario's snapshot without the platform-dependent score columns. The leaderboard is sorted by
#' score, so its rows are put in candidate order.
#' @noRd
parallel_snapshot_without_scores <- function(snapshot) {
  lb <- snapshot$leaderboard
  lb <- lb[order(lb$candidate_index), setdiff(names(lb), AUTO_FIT_SNAPSHOT_SCORE_COLUMNS), drop = FALSE]
  rownames(lb) <- NULL
  snapshot$leaderboard <- lb
  snapshot
}

#' Compare scenarios with the snapshot: everything on every platform, the scores only on the
#' platform (and R major.minor) recorded in the snapshot's "recorded_on" attribute.
#' @noRd
expect_parallel_snapshot <- function(actual, expected) {
  same_platform <- identical(attr(expected, "recorded_on"), parallel_snapshot_platform())
  for (scenario in names(expected)) {
    if (same_platform) {
      expect_equal(actual[[scenario]], expected[[scenario]], tolerance = AUTO_FIT_SNAPSHOT_TOLERANCE, info = scenario)
    } else {
      expect_equal(parallel_snapshot_without_scores(actual[[scenario]]),
                   parallel_snapshot_without_scores(expected[[scenario]]),
                   tolerance = AUTO_FIT_SNAPSHOT_TOLERANCE, info = scenario)
    }
  }
  invisible(same_platform)
}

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
    saveRDS(structure(actual, recorded_on = parallel_snapshot_platform()), test_path(AUTO_FIT_SNAPSHOT_FILE))
  }
  expected <- readRDS(test_path(AUTO_FIT_SNAPSHOT_FILE))
  expect_false(is.null(attr(expected, "recorded_on")), info = "the snapshot records its platform")
  expect_parallel_snapshot(actual, expected)
  # The scenarios exercise what they are named for.
  expect_identical(expected$cancel_after_6$end_reason, "stopped")
  expect_equal(nrow(expected$cancel_after_6$leaderboard), 6)
  expect_true(length(expected$selection_on$selection) == length(AUTO_FIT_MODELS))
})

test_that("auto_fit_plan lists the tasks in the order the sequential loop ran them", {
  specs <- list(list(name = "auto_a_target", kind = "target_encoding", source = "a", params = list()))
  plan <- auto_fit_plan(c("xgboost", "catboost"), 2, 10, specs, "permutation")
  # CatBoost leaves target encoding out, so it has no candidate feature and no select task.
  expect_equal(plan$kind, c("baseline", "baseline", "select", "search", "search", "search", "search"))
  expect_equal(plan$model, c("xgboost", "catboost", "xgboost", "xgboost", "catboost", "xgboost", "catboost"))
  expect_equal(plan$step, c(0L, 0L, 1L, 1L, 1L, 2L, 2L))
  expect_equal(plan$candidate_index, c(1L, 2L, NA, 3L, 4L, 5L, 6L))
  expect_equal(plan$seed, c(10, 10, 10, 12, 13, 14, 15))

  expect_false("select" %in% auto_fit_plan(c("xgboost", "catboost"), 2, 10, specs, "none")$kind)
  baselines_only <- auto_fit_plan("xgboost", 0, 1, specs, "permutation")
  expect_equal(baselines_only$kind, "baseline")
})

test_that("auto_fit_task_params: defaults for the baseline and a step-1 trial with features, drawn otherwise", {
  task <- function(step, seed = 5) list(kind = "search", model = "xgboost", step = step, candidate_index = 3L, seed = seed)
  with_features <- list(xgboost = list(list(name = "f")))
  expect_equal(auto_fit_task_params(task(0L), list(), "x"), AUTO_FIT_MODEL_DEFAULTS$xgboost)
  expect_equal(auto_fit_task_params(task(1L), with_features, "x"), AUTO_FIT_MODEL_DEFAULTS$xgboost)
  expect_equal(auto_fit_task_params(task(1L), list(xgboost = list()), "x"), auto_fit_random_params("xgboost", "x", 5))
  expect_equal(auto_fit_task_params(task(2L), with_features, "x"), auto_fit_random_params("xgboost", "x", 5))
})

test_that("phase_callback receives the plan first, with the trial budget and concurrency 1", {
  phases <- list()
  dat <- parallel_snapshot_data(60)
  exp_auto_fit(dat, target, x, z, models = "xgboost", cv_folds = 3, trials_per_model = 2,
               automatic_features = "missing_flag", feature_selection = "permutation", time_limit = 60, seed = 2,
               phase_callback = function(event) phases[[length(phases) + 1L]] <<- event)
  expect_equal(vapply(phases, function(p) p$phase, character(1)), c("plan", "feature_selection", "holdout"))
  plan <- phases[[1]]$plan
  expect_true(is.na(phases[[1]]$model))
  expect_equal(plan$models, "xgboost")
  expect_equal(plan$trials_per_model, 2)
  expect_equal(plan$cv_folds, 3)
  expect_equal(plan$n_tasks, 4) # Baseline, selection and two search trials.
  expect_equal(plan$concurrency, 1L)
})

test_that("the snapshot compares scores only on the platform it was recorded on", {
  snapshot <- list(leaderboard = data.frame(candidate_index = 1:2, model = c("xgboost", "catboost"),
                                            cv_score = c(1, 2), cv_sd = c(0.1, 0.2), rank = 1:2,
                                            holdout_score = c(0.5, NA)),
                   seeds = c(1, 2))
  other_scores <- snapshot # Scores that swap the ranking: the leaderboard rows come in the other order.
  other_scores$leaderboard <- snapshot$leaderboard[2:1, ]
  other_scores$leaderboard$cv_score <- c(0.5, 1.001)
  other_scores$leaderboard$rank <- 1:2
  rownames(other_scores$leaderboard) <- NULL
  here <- structure(list(a = snapshot), recorded_on = parallel_snapshot_platform())
  elsewhere <- structure(list(a = snapshot), recorded_on = list(platform = "elsewhere", r_version = "0.0"))

  expect_true(expect_parallel_snapshot(list(a = snapshot), here))
  expect_failure(expect_parallel_snapshot(list(a = other_scores), here))
  expect_false(expect_parallel_snapshot(list(a = other_scores), elsewhere))
  # Off the recorded platform, everything but the scores still has to match.
  other_seeds <- other_scores
  other_seeds$seeds <- c(1, 3)
  expect_failure(expect_parallel_snapshot(list(a = other_seeds), elsewhere))
})

# --- R1: thread counts (rf-threads, tam#41427, ships here) ---

test_that("exploratory_num_threads reads a positive whole number from the option, capped at the cores", {
  cores <- max(1L, as.integer(parallel::detectCores()), na.rm = TRUE)
  withr::local_options(exploratory.num.threads = NULL)
  expect_null(exploratory_num_threads())
  for (bad in list(0, -2, 1.5, NA, NA_integer_, "4", c(2, 3), Inf, TRUE)) {
    withr::local_options(exploratory.num.threads = bad)
    expect_null(exploratory_num_threads(), info = deparse(bad))
  }
  withr::local_options(exploratory.num.threads = 1)
  expect_identical(exploratory_num_threads(), 1L)
  withr::local_options(exploratory.num.threads = cores + 100)
  expect_identical(exploratory_num_threads(), cores)
})

#' Record the num.threads every ranger::ranger call receives while code runs.
#' @noRd
capture_ranger_threads <- function(code) {
  seen <- list()
  real_ranger <- ranger::ranger
  testthat::with_mocked_bindings(
    ranger = function(...) {
      args <- list(...)
      # c(), not [[<-: assigning NULL would drop the element.
      seen <<- c(seen, list(if ("num.threads" %in% names(args)) args$num.threads else "absent"))
      real_ranger(...)
    },
    .package = "ranger",
    code
  )
  seen
}

test_that("calc_feature_imp passes the option's thread count to ranger, and nothing when it is unset", {
  skip_if_not_installed("ranger")
  dat <- parallel_snapshot_data(80)
  fit <- function() calc_feature_imp(dat, target, x, z, ntree = 5, test_rate = 0.2, seed = 1)
  withr::local_options(exploratory.num.threads = 2)
  threads <- capture_ranger_threads(fit())
  expect_true(length(threads) >= 1)
  expect_true(all(vapply(threads, identical, logical(1), 2L)))

  withr::local_options(exploratory.num.threads = NULL)
  threads <- capture_ranger_threads(fit())
  expect_true(length(threads) >= 1)
  expect_true(all(vapply(threads, is.null, logical(1)))) # NULL: ranger's own default, as before.
})

test_that("calc_feature_imp gives the same model whatever the thread count", {
  skip_if_not_installed("ranger")
  dat <- parallel_snapshot_data(150)
  fit <- function(n) {
    withr::local_options(exploratory.num.threads = n)
    model_df <- calc_feature_imp(dat, target, x, z, ntree = 30, test_rate = 0.2, seed = 3)
    model_df$model[[1]]$prediction_test$predictions
  }
  expect_equal(fit(1), fit(4))
})

#' Fit one booster on small data and return list(params, predictions) of its model.
#' @noRd
fit_booster_with_threads <- function(fn, ...) {
  dat <- parallel_snapshot_data(120)
  model_df <- suppressWarnings(fn(dat, target, x, z, shop, test_rate = 0.2, seed = 4, ...))
  model <- model_df$model[[1]]
  list(params = model$params, predictions = model$prediction_test)
}

test_that("each booster takes a thread count into its training params, and the result does not change", {
  cases <- list(
    list(pkg = "catboost", fn = exp_catboost, arg = "thread_count", param = "thread_count", extra = list(iterations = 20)),
    list(pkg = "xgboost", fn = exp_xgboost, arg = "nthread", param = "nthread", extra = list(nrounds = 10)),
    list(pkg = "lightgbm", fn = exp_lightgbm, arg = "num_threads", param = "num_threads", extra = list(nrounds = 10))
  )
  for (case in cases) {
    if (!requireNamespace(case$pkg, quietly = TRUE)) next
    fit <- function(threads) {
      thread_arg <- if (is.null(threads)) list() else stats::setNames(list(threads), case$arg)
      rlang::exec(fit_booster_with_threads, case$fn, !!!c(case$extra, thread_arg))
    }
    two <- fit(2)
    expect_equal(as.numeric(two$params[[case$param]]), 2, info = case$pkg)
    unset <- fit(NULL)
    expect_null(unset$params[[case$param]], info = case$pkg) # NULL: the library's own default, as before.
    expect_equal(fit(1)$predictions, two$predictions, info = case$pkg)
    expect_equal(unset$predictions, two$predictions, info = case$pkg)
    for (bad in list(0, -1, 1.5, NA, "2")) {
      expect_error(rlang::exec(fit_booster_with_threads, case$fn, !!!c(case$extra, stats::setNames(list(bad), case$arg))),
                   paste0(case$arg, " must be NULL or a whole number >= 1."), fixed = TRUE, info = case$pkg)
    }
  }
})

#' A tiny exp_auto_fit run on the snapshot data (Random Forest unless models says otherwise).
#' @noRd
run_small_auto_fit <- function(...) {
  defaults <- list(models = "random_forest", cv_folds = 2, trials_per_model = 0, feature_selection = "none",
                   automatic_features = character(0), time_limit = 600, seed = 1)
  given <- list(...) # Not modifyList: it would drop a NULL the test passes on purpose.
  args <- c(defaults[setdiff(names(defaults), names(given))], given)
  rlang::exec(exp_auto_fit, df = parallel_snapshot_data(80), target = rlang::sym("target"),
              rlang::sym("x"), rlang::sym("z"), !!!args)
}

test_that("exp_auto_fit rejects a parallel_trials or threads that is not a whole number >= 1", {
  for (bad in list(0, -1, 1.5, NA, NA_real_, "a", c(1, 2), Inf, NULL)) {
    expect_error(run_small_auto_fit(parallel_trials = bad), "parallel_trials must be a whole number >= 1.",
                 fixed = TRUE, info = deparse(bad))
  }
  for (bad in list(0, -1, 1.5, NA, NA_real_, "2", c(1, 2), Inf)) {
    expect_error(run_small_auto_fit(threads = bad), "threads must be NULL or a whole number >= 1.",
                 fixed = TRUE, info = deparse(bad))
  }
})

test_that("exp_auto_fit records parallel_trials and the threads per trial, and still runs one task at a time", {
  phases <- list()
  result <- run_small_auto_fit(parallel_trials = 3, threads = 4,
                               phase_callback = function(event) phases[[length(phases) + 1L]] <<- event)
  expect_equal(result$settings$parallel_trials_requested, 3)
  expect_equal(result$settings$parallel_trials, 1L) # R1 has no workers yet; R3 runs them (tam#41680).
  expect_equal(result$settings$threads_per_trial, 4L)
  expect_true(is.na(result$settings$parallel_fallback_reason))
  expect_equal(phases[[1]]$plan$concurrency, 1L)

  defaults <- run_small_auto_fit()
  expect_equal(defaults$settings$parallel_trials_requested, 1)
  expect_equal(defaults$settings$parallel_trials, 1L)
  expect_true(is.na(defaults$settings$threads_per_trial))
})

#' Run exp_auto_fit with every model function wrapped so each call's thread argument and the
#' ranger thread option at call time are recorded. Returns list(result, calls).
#' @noRd
run_auto_fit_recording_threads <- function(...) {
  calls <- list()
  real_model_function <- auto_fit_model_function
  thread_args <- c("thread_count", "nthread", "num_threads")
  testthat::local_mocked_bindings(auto_fit_model_function = function(model_name) {
    real <- real_model_function(model_name)
    function(...) {
      args <- list(...)
      calls[[length(calls) + 1L]] <<- list(model = model_name, score_only = args$score_only,
                                           thread_arg = args[intersect(thread_args, names(args))],
                                           ranger_option = getOption("exploratory.num.threads"))
      real(...)
    }
  })
  result <- suppressWarnings(run_small_auto_fit(...))
  list(result = result, calls = calls)
}

test_that("threads reaches every model's search fits, but not the winner's holdout fit", {
  skip_if_not(all_auto_fit_models_available(), "needs every Auto Fit model package")
  withr::local_options(exploratory.num.threads = 7) # tam's own ranger setting, outside Auto Fit's trials.
  recorded <- run_auto_fit_recording_threads(models = AUTO_FIT_MODELS, threads = 3)
  search <- Filter(function(call) isTRUE(call$score_only), recorded$calls)
  holdout <- Filter(function(call) identical(call$score_only, FALSE), recorded$calls)
  expect_setequal(vapply(search, `[[`, character(1), "model"), AUTO_FIT_MODELS)
  expected_arg <- list(xgboost = list(nthread = 3L), lightgbm = list(num_threads = 3L),
                       catboost = list(thread_count = 3L), random_forest = stats::setNames(list(), character(0)))
  for (call in search) {
    expect_equal(call$thread_arg, expected_arg[[call$model]], info = call$model)
    if (call$model == "random_forest") expect_equal(call$ranger_option, 3L)
  }
  expect_length(holdout, 1)
  expect_length(holdout[[1]]$thread_arg, 0)
  expect_equal(holdout[[1]]$ranger_option, 7)
  expect_equal(getOption("exploratory.num.threads"), 7) # Restored after the run.
})

test_that("threads = NULL leaves every model's thread setting as it was", {
  skip_if_not(all_auto_fit_models_available(), "needs every Auto Fit model package")
  withr::local_options(exploratory.num.threads = NULL)
  recorded <- run_auto_fit_recording_threads(models = AUTO_FIT_MODELS)
  expect_true(length(recorded$calls) > 0)
  for (call in recorded$calls) {
    expect_length(call$thread_arg, 0)
    expect_null(call$ranger_option)
  }
})
