# tam#41680: the trial loop is a plan (task list) run by a dispatcher. These tests pin the
# sequential behavior to a snapshot taken from the loop before the refactor (AC1), so the
# refactor and the parallel executor that follows cannot change what a sequential run does.
#
# Refresh the snapshot only on purpose, from code whose sequential behavior is known good:
#   AUTO_FIT_UPDATE_SNAPSHOT=true Rscript -e 'testthat::test_file("tests/testthat/test_auto_fit_parallel.R")'

AUTO_FIT_SNAPSHOT_FILE <- "fixtures/auto_fit_sequential_snapshot.rds"
AUTO_FIT_SNAPSHOT_TOLERANCE <- 1e-8
# Scores differ in the last digits between platforms and R versions (BLAS, compilers, the model
# libraries' builds), and so does what is decided from them: the rank, XGBoost's early-stopping
# round count ("rounds N" in params_summary) and the features that permutation selection keeps
# (feature_set_size, each candidate's features, the selection). The Linux CI image kept 4 features
# for Random Forest where the Mac snapshot has 3, and stopped XGBoost at 219 rounds instead of 276.
# They are compared only where the snapshot was recorded; the candidates, kinds, statuses, drawn
# settings, seeds and how the run ended are compared on every platform.
AUTO_FIT_SNAPSHOT_SCORE_COLUMNS <- c("cv_score", "cv_sd", "holdout_score", "rank", "feature_set_size")
AUTO_FIT_SNAPSHOT_SCORE_PARTS <- c("features", "selection")

#' Where a snapshot is recorded: the R platform string and R's major.minor version.
#' @noRd
parallel_snapshot_platform <- function() {
  list(platform = R.version$platform, r_version = paste(R.version$major, sub("\\..*", "", R.version$minor), sep = "."))
}

#' A scenario's snapshot without the platform-dependent scores and what is decided from them. The
#' leaderboard is sorted by score, so its rows are put in candidate order.
#' @noRd
parallel_snapshot_without_scores <- function(snapshot) {
  lb <- snapshot$leaderboard
  lb <- lb[order(lb$candidate_index), setdiff(names(lb), AUTO_FIT_SNAPSHOT_SCORE_COLUMNS), drop = FALSE]
  if ("params_summary" %in% names(lb)) lb$params_summary <- sub(",? ?rounds [0-9]+", "", lb$params_summary)
  rownames(lb) <- NULL
  snapshot$leaderboard <- lb
  snapshot[setdiff(names(snapshot), AUTO_FIT_SNAPSHOT_SCORE_PARTS)]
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
  # A model's search trials wait for its select task (row 3); CatBoost's have nothing to wait for.
  expect_equal(plan$depends_on, c(NA, NA, NA, 3L, NA, 3L, NA))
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

  # What is decided from the scores (early-stopping rounds, the features selection keeps) is
  # compared only on the recorded platform too; a drawn setting is compared everywhere.
  decided <- snapshot
  decided$leaderboard$params_summary <- c("max_depth 7, eta 0.0194, rounds 276", "depth 6")
  decided$leaderboard$feature_set_size <- c(3L, 3L)
  decided$features <- list(c("a", "b", "c"), c("a", "b", "c"))
  decided$selection <- list(xgboost = c("a", "b", "c"))
  decided_here <- structure(list(a = decided), recorded_on = parallel_snapshot_platform())
  decided_elsewhere <- structure(list(a = decided), recorded_on = list(platform = "elsewhere", r_version = "0.0"))
  other_decisions <- decided
  other_decisions$leaderboard$params_summary[1] <- "max_depth 7, eta 0.0194, rounds 219"
  other_decisions$leaderboard$feature_set_size[1] <- 4L
  other_decisions$features[[1]] <- c("a", "b", "c", "d")
  other_decisions$selection$xgboost <- c("a", "b", "c", "d")
  expect_failure(expect_parallel_snapshot(list(a = other_decisions), decided_here))
  expect_false(expect_parallel_snapshot(list(a = other_decisions), decided_elsewhere))
  other_setting <- decided
  other_setting$leaderboard$params_summary[1] <- "max_depth 6, eta 0.0194, rounds 276"
  expect_failure(expect_parallel_snapshot(list(a = other_setting), decided_elsewhere))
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

test_that("exp_auto_fit records parallel_trials and the threads per trial; a plan of one task runs in this process", {
  phases <- list()
  result <- run_small_auto_fit(parallel_trials = 3, threads = 4,
                               phase_callback = function(event) phases[[length(phases) + 1L]] <<- event)
  expect_equal(result$settings$parallel_trials_requested, 3)
  expect_equal(result$settings$parallel_trials, 1L) # One baseline only: no worker for a single task.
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

# --- Worker processes (tam#41680 R3) ---------------------------------------------------------------

#' The worker processes alive under this R process: its children, without processx's supervisor and
#' without zombies.
#' @noRd
parallel_worker_children <- function() {
  children <- ps::ps_children(ps::ps_handle())
  alive <- vapply(children, function(h) {
    tryCatch(ps::ps_is_running(h) && ps::ps_status(h) != "zombie" && !grepl("supervisor", ps::ps_name(h)),
             error = function(e) FALSE)
  }, logical(1))
  vapply(children[alive], ps::ps_pid, integer(1))
}

#' Wait up to a few seconds for the given processes to be gone; returns the ones still alive.
#' @noRd
parallel_wait_gone <- function(before, seconds = 5) {
  deadline <- Sys.time() + seconds
  repeat {
    left <- setdiff(parallel_worker_children(), before)
    if (length(left) == 0 || Sys.time() > deadline) return(left)
    Sys.sleep(0.2)
  }
}

skip_without_workers <- function() {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_not_installed("ps")
}

#' A candidate's settings and score, keyed by its candidate number, for comparing two runs.
#' @noRd
parallel_candidates_of <- function(result) {
  lb <- result$leaderboard
  lb <- lb[order(lb$candidate_index), c("candidate_index", "model", "kind", "status", "folds", "cv_score", "params_summary"), drop = FALSE]
  rownames(lb) <- NULL
  list(leaderboard = lb,
       params = lapply(result$recipes, function(recipe) recipe$params),
       seeds = vapply(result$recipes, function(recipe) recipe$seed, numeric(1)),
       features = lapply(result$recipes, function(recipe) vapply(recipe$features, function(s) s$name, character(1))),
       selection = lapply(result$selection, function(s) s$kept))
}

#' Whether two candidates of the run were evaluated at the same time.
#' @noRd
parallel_any_overlap <- function(lb) {
  start <- lb$finished_seconds - lb$elapsed_seconds
  end <- lb$finished_seconds
  for (i in seq_along(start)) for (j in seq_along(start)) {
    if (i < j && start[[i]] < end[[j]] && start[[j]] < end[[i]]) return(TRUE)
  }
  FALSE
}

#' Whether a process is alive (not gone, not a zombie).
#' @noRd
parallel_pid_alive <- function(pid) {
  tryCatch({
    h <- ps::ps_handle(as.integer(pid))
    isTRUE(ps::ps_is_running(h) && ps::ps_status(h) != "zombie") # NA while the process is going away.
  }, error = function(e) FALSE)
}

test_that("busy workers die within 10 seconds of a kill -9 of the R process that started them", {
  skip_without_workers()
  package <- auto_fit_worker_package()
  pid_file <- tempfile()
  # The runner: starts two workers, makes them busy for minutes, writes their pids, then waits.
  runner <- callr::r_bg(function(path, dev, pid_file) {
    if (dev) {
      suppressMessages(pkgload::load_all(path, quiet = TRUE, export_all = FALSE, helpers = FALSE, attach_testthat = FALSE))
    } else {
      suppressMessages(library("exploratory", lib.loc = dirname(path), character.only = TRUE))
    }
    run_file <- tempfile(fileext = ".rds")
    saveRDS(list(), run_file)
    sessions <- asNamespace("exploratory")$auto_fit_start_workers(2L, run_file)
    for (s in sessions) s$call(function() Sys.sleep(600))
    writeLines(as.character(vapply(sessions, function(s) s$get_pid(), integer(1))), pid_file)
    Sys.sleep(900)
  }, args = list(package$path, package$dev, pid_file))
  workers <- integer(0)
  on.exit({
    runner$kill()
    for (pid in workers) tryCatch(ps::ps_kill(ps::ps_handle(pid)), error = function(e) NULL)
  }, add = TRUE)
  deadline <- Sys.time() + 120
  while (!file.exists(pid_file) && runner$is_alive() && Sys.time() < deadline) Sys.sleep(0.2)
  Sys.sleep(0.5) # The file is complete.
  expect_true(file.exists(pid_file), info = paste(runner$read_all_error_lines(), collapse = "\n"))
  workers <- as.integer(readLines(pid_file))
  expect_length(workers, 2)
  expect_true(all(vapply(workers, parallel_pid_alive, logical(1))))
  runner$kill() # SIGKILL: no on.exit, no finalizer runs in the runner.
  deadline <- Sys.time() + 10
  while (any(vapply(workers, parallel_pid_alive, logical(1))) && Sys.time() < deadline) Sys.sleep(0.2)
  expect_false(any(vapply(workers, parallel_pid_alive, logical(1))), info = "workers alive 10 s after the runner died")
})

test_that("a worker session is started under processx's supervisor", {
  skip_without_workers()
  run_file <- tempfile(fileext = ".rds")
  saveRDS(list(), run_file)
  sessions <- auto_fit_start_workers(1L, run_file)
  on.exit(for (s in sessions) auto_fit_kill_session(s), add = TRUE)
  expect_length(sessions, 1)
  expect_true(isTRUE(sessions[[1]]$.__enclos_env__$private$supervised))
})

test_that("AC2: two workers evaluate the same candidates with the same scores as one at a time", {
  skip_without_workers()
  skip_if_not(all_auto_fit_models_available(), "needs every Auto Fit model package")
  phases <- list()
  record <- function(event) phases[[length(phases) + 1L]] <<- event
  # The same threads per trial in both runs (1), so only the concurrency differs.
  sequential <- run_parallel_snapshot(trials_per_model = 2, parallel_trials = 1, threads = 1)
  parallel <- run_parallel_snapshot(trials_per_model = 2, parallel_trials = 2, threads = 2, phase_callback = record)
  # It really ran in two workers, not a fallback.
  expect_equal(parallel$settings$parallel_trials, 2L)
  expect_equal(parallel$settings$parallel_trials_requested, 2)
  expect_equal(parallel$settings$threads_per_trial, 1L)
  expect_true(is.na(parallel$settings$parallel_fallback_reason))
  expect_true(parallel_any_overlap(parallel$leaderboard))
  expect_equal(parallel$end_reason, "trials_done")
  # The same candidates, settings, seeds, features, selections and scores (selection on, all four models).
  expect_equal(parallel_candidates_of(parallel), parallel_candidates_of(sequential), tolerance = AUTO_FIT_SNAPSHOT_TOLERANCE)
  expect_equal(nrow(parallel$leaderboard), 3 * length(AUTO_FIT_MODELS))
  expect_equal(parallel$winner_recipe$model, sequential$winner_recipe$model)
  # The parent announces: the plan with the concurrency used, each model's selection, the holdout.
  kinds <- vapply(phases, function(p) p$phase, character(1))
  expect_equal(kinds[[1]], "plan")
  expect_equal(phases[[1]]$plan$concurrency, 2L)
  expect_equal(phases[[1]]$plan$trials_per_model, 2)
  expect_setequal(vapply(phases[kinds == "feature_selection"], function(p) p$model, character(1)), names(parallel$selection))
  expect_equal(kinds[[length(kinds)]], "holdout")
})

test_that("progress rows reach the callback from the parent, one per candidate", {
  skip_without_workers()
  rows <- list()
  result <- run_small_auto_fit(models = c("xgboost", "lightgbm"), trials_per_model = 2, parallel_trials = 2,
                               progress_callback = function(row) rows[[length(rows) + 1L]] <<- row)
  expect_equal(result$settings$parallel_trials, 2L)
  expect_setequal(vapply(rows, function(row) row$candidate_index, integer(1)), 1:6)
  expect_equal(vapply(rows, function(row) row$trial, integer(1)), vapply(rows, function(row) row$candidate_index, integer(1)) - 1L)
})

test_that("Stop kills the running workers at once; their candidates are incomplete", {
  skip_without_workers()
  before <- parallel_worker_children()
  # Every search trial hangs, so only the parent's kill can end it.
  local_mocked_bindings(auto_fit_worker_call = function(job) {
    if (identical(job$task$kind, "search")) Sys.sleep(300)
    asNamespace("exploratory")$auto_fit_worker_run(job)
  })
  baselines_back <- NULL
  started <- Sys.time()
  # Stop 2 seconds after both baselines are back, when both workers run a hanging search trial.
  result <- run_small_auto_fit(models = c("xgboost", "lightgbm"), trials_per_model = 2, parallel_trials = 2,
                               progress_callback = function(row) if (row$kind == "baseline") baselines_back <<- c(baselines_back, Sys.time()),
                               cancel_callback = function() length(baselines_back) >= 2L && Sys.time() > max(baselines_back) + 2)
  took <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  expect_lt(took, 60)
  expect_equal(result$end_reason, "stopped")
  lb <- result$leaderboard[order(result$leaderboard$candidate_index), ]
  expect_equal(lb$candidate_index, 1:4) # Two baselines, and the two search trials the workers ran.
  expect_equal(lb$status, c("ok", "ok", "incomplete", "incomplete"))
  expect_equal(lb$incomplete_reason, c(NA, NA, "stopped", "stopped"))
  expect_equal(lb$folds[3:4], c(0L, 0L))
  expect_true(all(is.na(lb$cv_score[3:4])))
  expect_equal(names(result$recipes[[3]]), names(result$recipes[[1]]))
  expect_length(parallel_wait_gone(before), 0)
})

test_that("at the time limit, a worker that does not stop itself is killed after the grace", {
  skip_without_workers()
  before <- parallel_worker_children()
  # Every trial hangs, baselines included. Hanging only the search trials made the test depend on
  # the machine's speed: on the loaded CI image, starting the workers and running the baselines
  # took the whole limit, so the start gate never started a search trial and nothing was killed.
  local_mocked_bindings(auto_fit_worker_call = function(job) {
    Sys.sleep(300)
    asNamespace("exploratory")$auto_fit_worker_run(job)
  })
  time_limit <- 15
  started <- Sys.time()
  result <- run_small_auto_fit(models = c("xgboost", "lightgbm"), trials_per_model = 2, parallel_trials = 2,
                               time_limit = time_limit)
  took <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  expect_equal(result$end_reason, "time_limit")
  # The search ends within the limit and the grace (plus the holdout refit and data preparation).
  expect_lt(max(result$leaderboard$finished_seconds), time_limit + AUTO_FIT_KILL_GRACE_SECONDS + 2)
  expect_lt(took, time_limit + AUTO_FIT_KILL_GRACE_SECONDS + 15)
  killed <- result$leaderboard
  expect_equal(killed$kind, c("baseline", "baseline")) # The two trials running at the limit, nothing else.
  expect_equal(nrow(killed), 2)
  expect_equal(killed$status, c("incomplete", "incomplete"))
  expect_equal(killed$incomplete_reason, c("time_limit", "time_limit"))
  expect_equal(killed$folds, c(0L, 0L))
  expect_true(all(is.na(killed$cv_score)))
  expect_length(parallel_wait_gone(before), 0)
})

test_that("a worker that crashes twice: its candidates are errors and the rest runs one at a time", {
  skip_without_workers()
  before <- parallel_worker_children()
  # Candidates 3 and 4 quit their worker: the first crash gets a replacement, the second ends the workers.
  local_mocked_bindings(auto_fit_worker_call = function(job) {
    if (isTRUE(job$task$candidate_index %in% c(3L, 4L))) quit(save = "no", status = 1)
    asNamespace("exploratory")$auto_fit_worker_run(job)
  })
  phases <- list()
  result <- run_small_auto_fit(models = c("xgboost", "lightgbm"), trials_per_model = 3, parallel_trials = 2,
                               phase_callback = function(event) phases[[length(phases) + 1L]] <<- event)
  expect_equal(result$settings$parallel_fallback_reason, "worker_crashed")
  expect_equal(result$settings$parallel_trials, 1L)
  lb <- result$leaderboard[order(result$leaderboard$candidate_index), ]
  expect_equal(lb$candidate_index, 1:8) # Every candidate has a row.
  expect_equal(lb$status[3:4], c("error", "error"))
  expect_equal(unique(lb$error[3:4]), AUTO_FIT_WORKER_CRASHED_MESSAGE)
  expect_true(all(lb$status[-(3:4)] == "ok"))
  expect_equal(result$end_reason, "trials_done")
  plans <- Filter(function(p) identical(p$phase, "plan"), phases)
  expect_equal(vapply(plans, function(p) p$plan$concurrency, integer(1)), c(2L, 1L))
  checks <- tidy_auto_fit(result, type = "checks", pretty.name = FALSE)
  expect_true("Ran the candidates one at a time because the parallel workers could not be used." %in% checks$message)
  expect_length(parallel_wait_gone(before), 0)
})

test_that("a worker that crashes once: its candidate is an error, a replacement carries on in parallel", {
  skip_without_workers()
  before <- parallel_worker_children()
  local_mocked_bindings(auto_fit_worker_call = function(job) {
    if (identical(job$task$candidate_index, 3L)) quit(save = "no", status = 1)
    asNamespace("exploratory")$auto_fit_worker_run(job)
  })
  result <- run_small_auto_fit(models = c("xgboost", "lightgbm"), trials_per_model = 3, parallel_trials = 2)
  expect_equal(result$settings$parallel_trials, 2L)
  expect_true(is.na(result$settings$parallel_fallback_reason))
  lb <- result$leaderboard[order(result$leaderboard$candidate_index), ]
  expect_equal(lb$candidate_index, 1:8)
  expect_equal(lb$status[[3]], "error")
  expect_equal(lb$error[[3]], AUTO_FIT_WORKER_CRASHED_MESSAGE)
  expect_true(all(lb$status[-3] == "ok"))
  expect_false("Parallel run" %in% tidy_auto_fit(result, type = "checks", pretty.name = FALSE)$check)
  expect_length(parallel_wait_gone(before), 0)
})

test_that("every tidier reads a result with a candidate number missing (a parallel run stopped early)", {
  result <- run_small_auto_fit(models = c("xgboost", "lightgbm"), trials_per_model = 1)
  # Candidate 2 was never handed out while 3 and 4 ran (its dependency was still running).
  result$leaderboard <- result$leaderboard[result$leaderboard$candidate_index != 2, ]
  result$recipes[2] <- list(NULL)
  for (language in c("en", "ja")) {
    for (type in AUTO_FIT_TIDY_TYPES) {
      expect_s3_class(tidy_auto_fit(result, type = type, language = language), "data.frame")
    }
  }
})

test_that("without callr the run goes one at a time and gives the same result", {
  local_mocked_bindings(auto_fit_callr_available = function() FALSE)
  phases <- list()
  fallback <- run_small_auto_fit(models = c("xgboost", "lightgbm"), trials_per_model = 1, parallel_trials = 2,
                                 phase_callback = function(event) phases[[length(phases) + 1L]] <<- event)
  sequential <- run_small_auto_fit(models = c("xgboost", "lightgbm"), trials_per_model = 1)
  expect_equal(fallback$settings$parallel_fallback_reason, "callr_unavailable")
  expect_equal(fallback$settings$parallel_trials, 1L)
  expect_equal(fallback$settings$parallel_trials_requested, 2)
  expect_equal(parallel_candidates_of(fallback), parallel_candidates_of(sequential))
  expect_equal(phases[[1]]$plan$concurrency, 1L)
  checks <- tidy_auto_fit(fallback, type = "checks", language = "ja", pretty.name = FALSE)
  expect_true(AUTO_FIT_JA[["Ran the candidates one at a time because the parallel workers could not be used."]] %in% checks$message)
})

test_that("workers that fail to start: the run goes one at a time", {
  skip_without_workers()
  before <- parallel_worker_children()
  local_mocked_bindings(auto_fit_worker_init = function(package_path, dev, run_file) stop("cannot start"))
  result <- run_small_auto_fit(models = c("xgboost", "lightgbm"), trials_per_model = 1, parallel_trials = 2)
  expect_equal(result$settings$parallel_fallback_reason, "worker_start_failed")
  expect_equal(result$settings$parallel_trials, 1L)
  expect_true(all(result$leaderboard$status == "ok"))
  expect_length(parallel_wait_gone(before), 0)
})

test_that("a phase_callback that throws does not fail the run, one at a time or in workers", {
  skip_without_workers()
  throwing <- function(event) stop("callback failed")
  for (n in c(1, 2)) {
    result <- run_small_auto_fit(models = c("xgboost", "lightgbm"), trials_per_model = 1, parallel_trials = n,
                                 automatic_features = "frequency_encoding", feature_selection = "permutation",
                                 phase_callback = throwing)
    expect_s3_class(result, "auto_fit_result")
    expect_equal(result$settings$parallel_trials, as.integer(n), info = n)
    expect_true(all(result$leaderboard$status == "ok"), info = n)
  }
})

test_that("the settings table shows the models tried at once only when several ran", {
  base <- run_small_auto_fit()
  settings <- tidy_auto_fit(base, type = "settings", pretty.name = FALSE)
  expect_false("Models tried at once" %in% settings$item)
  base$settings$parallel_trials <- 4L
  settings <- tidy_auto_fit(base, type = "settings", pretty.name = FALSE)
  expect_equal(settings$value[settings$item == "Models tried at once"], "4")
  ja <- tidy_auto_fit(base, type = "settings", language = "ja", pretty.name = FALSE)
  expect_true(AUTO_FIT_JA[["Models tried at once"]] %in% ja$item)
  # An older result without the field has no row and no check.
  base$settings$parallel_trials <- NULL
  base$settings$parallel_fallback_reason <- NULL
  expect_false("Models tried at once" %in% tidy_auto_fit(base, type = "settings", pretty.name = FALSE)$item)
  expect_false("Parallel run" %in% tidy_auto_fit(base, type = "checks", pretty.name = FALSE)$check)
})
