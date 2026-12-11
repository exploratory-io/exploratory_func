# Tests for tidy_auto_fit (tam#41427 R-8a, R-8b, R-9).
#
# The pretty column names below are copied from tam's
# src/js/components/analysis/AutoFitReport.fixture.json (the "columns" of each block), which the
# tam viz blocks read. Set AUTO_FIT_REPORT_FIXTURE to that file's path to also compare them with
# the file itself.

AUTO_FIT_REPORT_COLUMNS <- list(
  leaderboard = c("candidate_index", "Rank", "Model", "Feature Set", "Main Settings", "CV Score", "CV SD",
                  "Seconds per Fold", "kind", "status", "holdout_score", "error", "recipe", "params_json",
                  "fold_scores", "features_json"),
  settings = c("Item", "Value"),
  target_distribution = c("Category", "Data Type", "Rows", "Ratio"),
  target_statistics = c("Data Type", "Mean", "Median", "Standard Deviation", "Rows"),
  model_best = c("Model", "Kind", "CV Score", "CV SD", "Folds", "Baseline CV Score"),
  history = c("Elapsed Seconds", "Model", "Best CV Score", "Last Improvement", "Search End", "Setup End Seconds"),
  fold_scores = c("Candidate", "Model", "Fold", "Fold Score"),
  features = c("Feature", "Kind", "Description", "Status", "Importance Mean", "Importance SD"),
  feature_effect = c("Feature Set", "CV Score", "Improvement over Baseline", "Model"),
  winner_importance = c("Feature", "Importance", "Origin"),
  winner_params = c("Setting", "Value"),
  winner_metrics = c("Metric", "CV Mean", "CV SD", "CV Mean \u00b1 SD", "Test"),
  checks = c("Check", "Result", "Message"),
  summary_numbers = c("Key", "Label", "Value", "Value Text")
)

# What the tam leaderboard viz blocks hold: the tidier's columns plus the two their preprocessor
# derives (`Kind` from `kind`, `feature_set_size` from the numeric `Feature Set`, which it turns into
# text), in the order of its select(). The fixture's leaderboard blocks list these.
# The tam preprocessor turns the score and its SD into ONE text column ("CV Score"), the seconds into a text column
# with its unit ("Training Time per Fold"), and keeps the raw numbers as cv_score, cv_sd and seconds_per_fold.
AUTO_FIT_VIZ_LEADERBOARD_COLUMNS <- c("Rank", "Model", "Kind", "Feature Set", "CV Score", "Training Time per Fold",
                                      "Main Settings", "candidate_index", "kind", "feature_set_size", "status",
                                      "holdout_score", "error", "recipe", "params_json", "fold_scores", "features_json",
                                      "cv_score", "cv_sd", "seconds_per_fold")
AUTO_FIT_VIZ_DERIVED_COLUMNS <- c("Kind", "feature_set_size", "Training Time per Fold", "cv_score", "cv_sd", "seconds_per_fold")
AUTO_FIT_VIZ_REPLACED_COLUMNS <- c("CV SD", "Seconds per Fold") # in the tidier output, folded into the text columns

# The raw leaderboard field names (tam src/js/jobs/AutoFitLeaderboardColumns.js `field`, design 3.2).
AUTO_FIT_LEADERBOARD_RAW <- c("candidate_index", "rank", "model", "feature_set_size", "params_summary",
                              "cv_score", "cv_sd", "seconds_per_fold", "kind", "status", "holdout_score",
                              "error", "recipe", "params_json", "fold_scores", "features_json")

STRESS <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"

tidier_data <- function() {
  set.seed(42)
  n <- 150
  dat <- data.frame(a = rnorm(n), b = rnorm(n), check.names = FALSE, stringsAsFactors = FALSE)
  dat$b[sample(n, 15)] <- NA
  dat$city <- paste0("city_", sample(1:20, n, replace = TRUE))
  dat[[STRESS]] <- rnorm(n)
  dat[[STRESS]][sample(n, 12)] <- NA
  signal <- dat$a + ifelse(is.na(dat[[STRESS]]), 0, dat[[STRESS]] / 2)
  dat$y <- signal + rnorm(n, sd = 0.3)
  dat$flag <- signal + rnorm(n, sd = 0.5) > 0
  dat$cls <- factor(cut(signal + rnorm(n, sd = 0.5), 3, labels = c("low", "mid", "high")))
  dat
}

run_tidier_fit <- function(dat, target, predictors) {
  suppressWarnings(rlang::exec(
    exp_auto_fit, df = dat, target = rlang::sym(target), !!!lapply(predictors, rlang::sym),
    models = c("xgboost", "random_forest"), cv_folds = 3, trials_per_model = 1, test_rate = 0.3,
    automatic_features = c("missing_flag", "frequency_encoding"), feature_selection = "permutation",
    time_limit = 120, seed = 5
  ))
}

TIDIER_RESULTS <- local({
  dat <- tidier_data()
  numeric_dat <- dat
  numeric_dat[[STRESS]] <- NULL
  names(numeric_dat)[names(numeric_dat) == "y"] <- STRESS # The stress name as the target.
  results <- list(
    numeric = run_tidier_fit(numeric_dat, STRESS, c("a", "b", "city")),
    logical = run_tidier_fit(dat, "flag", c("a", "b", "city", STRESS)),
    multiclass = run_tidier_fit(dat, "cls", c("a", "city", STRESS))
  )
  results
})

RUN_METRIC_LABELS <- c(numeric = "RMSE", logical = "AUC", multiclass = "Accuracy")
# The same metrics as the Model Metrics table names them (winner_metrics rows).
RUN_MODEL_METRIC_LABELS <- c(numeric = "RMSE", logical = "ROC AUC", multiclass = "Accuracy Rate")

expect_report_columns <- function(x, type, ...) {
  pretty <- tidy_auto_fit(x, type = type, pretty.name = TRUE, ...)
  expect_identical(names(pretty), AUTO_FIT_REPORT_COLUMNS[[type]], info = type)
  raw <- tidy_auto_fit(x, type = type, pretty.name = FALSE, ...)
  expect_identical(names(raw), names(AUTO_FIT_TIDY_COLUMNS[[type]]), info = type)
  expect_equal(nrow(raw), nrow(pretty))
  raw
}

# Registered only when the tam fixture is given. The fixture arrives with tam PR #41457.
if (file.exists(Sys.getenv("AUTO_FIT_REPORT_FIXTURE"))) {
  test_that("the copied column names match tam's AutoFitReport.fixture.json", {
    path <- Sys.getenv("AUTO_FIT_REPORT_FIXTURE")
    fixture <- jsonlite::fromJSON(path, simplifyVector = FALSE)$blocks
    for (id in names(fixture)) {
      type <- fixture[[id]]$type
      # A leaderboard block is what the tam preprocessor makes of the tidier output (see AUTO_FIT_VIZ_LEADERBOARD_COLUMNS).
      expected <- if (type == "leaderboard") AUTO_FIT_VIZ_LEADERBOARD_COLUMNS else AUTO_FIT_REPORT_COLUMNS[[type]]
      expect_identical(unlist(fixture[[id]]$columns), expected, info = id)
    }
    # Every block type the fixture uses is a tidier type with those columns.
    types <- unique(vapply(fixture, function(block) block$type, character(1)))
    expect_true(all(types %in% AUTO_FIT_TIDY_TYPES))
    for (type in types) expect_identical(unname(AUTO_FIT_TIDY_COLUMNS[[type]]), AUTO_FIT_REPORT_COLUMNS[[type]], info = type)
  })
}

test_that("the leaderboard viz columns are the tidier's columns plus the two the tam preprocessor derives", {
  tidier <- AUTO_FIT_REPORT_COLUMNS$leaderboard
  expect_identical(sort(setdiff(AUTO_FIT_VIZ_LEADERBOARD_COLUMNS, tidier)), sort(AUTO_FIT_VIZ_DERIVED_COLUMNS))
  expect_true(all(setdiff(tidier, AUTO_FIT_VIZ_REPLACED_COLUMNS) %in% AUTO_FIT_VIZ_LEADERBOARD_COLUMNS))
})

test_that("every report type has the fixture's pretty names", {
  for (type in names(AUTO_FIT_REPORT_COLUMNS)) {
    expect_identical(unname(AUTO_FIT_TIDY_COLUMNS[[type]]), AUTO_FIT_REPORT_COLUMNS[[type]], info = type)
  }
  expect_identical(names(AUTO_FIT_TIDY_COLUMNS$leaderboard), AUTO_FIT_LEADERBOARD_RAW)
})

test_that("pretty report names are the default", {
  expect_identical(names(tidy_auto_fit(TIDIER_RESULTS$numeric)), AUTO_FIT_REPORT_COLUMNS$leaderboard)
})

test_that("leaderboard: keys, ranks and hidden JSON fields for three target types", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    lb <- expect_report_columns(x, "leaderboard")
    info <- target_type
    listed <- x$leaderboard[x$leaderboard$status != "incomplete", ]
    expect_equal(nrow(lb), nrow(listed), info = info)
    expect_true(is.integer(lb$candidate_index) && all(lb$candidate_index >= 1), info = info) # 1-based, never 0.
    expect_identical(names(lb)[[1]], "candidate_index")
    ok <- lb$status == "ok"
    expect_equal(lb$rank[ok], seq_len(sum(ok)), info = info)
    # Ranked in the metric's direction.
    expect_false(is.unsorted(if (x$metric$higher_is_better) -lb$cv_score[ok] else lb$cv_score[ok]), info = info)
    expect_equal(sum(!is.na(lb$holdout_score)), 1, info = info)
    expect_equal(lb$holdout_score[lb$rank %in% 1L], x$winner$score, info = info)
    expect_equal(lb$seconds_per_fold, listed$elapsed_seconds / listed$folds, info = info)
    for (i in seq_len(nrow(lb))) {
      params <- jsonlite::fromJSON(lb$params_json[[i]], simplifyVector = FALSE)
      expect_true(is.list(params), info = info)
      expect_true(startsWith(lb$params_json[[i]], "{"), info = info)
      folds <- jsonlite::fromJSON(lb$fold_scores[[i]])
      expect_equal(folds, x$recipes[[lb$candidate_index[[i]]]]$cv_scores, info = info)
      features <- jsonlite::fromJSON(lb$features_json[[i]], simplifyVector = FALSE)
      expect_length(features, lb$feature_set_size[[i]])
      for (f in features) expect_true(all(c("name", "kind", "source", "params") %in% names(f)), info = info)
    }
    # Search params survive unrounded (jsonlite rounds to 4 digits by default).
    search <- which(lb$kind == "search" & lb$params_json != "{}")[1]
    if (!is.na(search)) {
      params <- jsonlite::fromJSON(lb$params_json[[search]])
      original <- x$recipes[[lb$candidate_index[[search]]]]$params
      for (key in names(params)) expect_equal(params[[key]], original[[key]], tolerance = 1e-12, info = key)
    }
    testthat::local_mocked_bindings(auto_fit_recipe_fn = function() NULL)
    expect_true(all(is.na(tidy_auto_fit(x, type = "leaderboard", pretty.name = FALSE)$recipe)), info = info) # Without auto_fit_recipe_args.
    top <- tidy_auto_fit(x, type = "leaderboard", pretty.name = FALSE, top_n = 2)
    expect_equal(top$rank, 1:2, info = info)
  }
})

test_that("leaderboard: the stress-named feature and target round-trip through JSON", {
  x <- TIDIER_RESULTS$logical
  candidates <- x$selection$xgboost$candidates
  expect_true(STRESS %in% vapply(candidates, function(f) f$source, character(1)))
  parsed <- jsonlite::fromJSON(auto_fit_json_features(candidates), simplifyVector = FALSE)
  expect_identical(vapply(parsed, function(f) f$source, character(1)), vapply(candidates, function(f) f$source, character(1)))
  expect_identical(vapply(parsed, function(f) f$name, character(1)), vapply(candidates, function(f) f$name, character(1)))
  expect_identical(tidy_auto_fit(TIDIER_RESULTS$numeric, type = "settings", pretty.name = FALSE)$value[[1]], STRESS)
})

test_that("leaderboard: error rows are listed unranked, incomplete rows are not listed", {
  x <- TIDIER_RESULTS$numeric
  lb <- x$leaderboard
  lb$status[nrow(lb)] <- "error"
  lb$rank[nrow(lb)] <- NA
  lb$error[nrow(lb)] <- "boom"
  extra <- lb[1, ]
  extra$candidate_index <- max(lb$candidate_index) + 1L
  extra$status <- "incomplete"
  extra$rank <- NA
  x$leaderboard <- rbind(lb, extra)
  out <- tidy_auto_fit(x, type = "leaderboard", pretty.name = FALSE)
  expect_equal(nrow(out), nrow(lb))
  expect_true(is.na(out$rank[out$status == "error"]))
  expect_identical(out$error[out$status == "error"], "boom")
  expect_false(any(out$status == "incomplete"))
})

test_that("recipe: delegates to auto_fit_recipe_args, and stops without it", {
  x <- TIDIER_RESULTS$logical
  local({
    testthat::local_mocked_bindings(auto_fit_recipe_fn = function() NULL)
    expect_error(tidy_auto_fit(x, type = "recipe", pretty.name = FALSE), "auto_fit_recipe_args")
  })
  seen <- new.env()
  stub <- function(x, candidate) {
    seen$x <- x
    seen$candidate <- candidate
    list(`function` = "exp_xgboost", args = list(eta = 0.123456789), expected = list(holdout_score = NULL))
  }
  testthat::local_mocked_bindings(auto_fit_recipe_fn = function() stub)
  winner <- x$leaderboard$candidate_index[x$leaderboard$rank %in% 1L]
  out <- tidy_auto_fit(x, type = "recipe", pretty.name = TRUE)
  expect_identical(names(out), c("candidate_index", "recipe"))
  expect_identical(seen$candidate, winner)
  expect_s3_class(seen$x, "auto_fit_result")
  recipe <- jsonlite::fromJSON(out$recipe, simplifyVector = FALSE)
  expect_identical(recipe$`function`, "exp_xgboost")
  expect_equal(recipe$args$eta, 0.123456789)
  expect_null(recipe$expected$holdout_score)
  expect_identical(tidy_auto_fit(x, type = "recipe", candidate = 2L, pretty.name = FALSE)$candidate_index, 2L)
  # JSON text from auto_fit_recipe_args passes through as is.
  stub <- function(x, candidate) "{\"function\":\"exp_rf\"}"
  expect_identical(tidy_auto_fit(x, type = "recipe", pretty.name = FALSE)$recipe, "{\"function\":\"exp_rf\"}")
  # The leaderboard's hidden recipe column comes from the same function.
  lb <- tidy_auto_fit(x, type = "leaderboard", pretty.name = FALSE)
  expect_true(all(lb$recipe == "{\"function\":\"exp_rf\"}"))
})

test_that("auto_fit_recipe_fn finds auto_fit_recipe_args only when it exists", {
  expect_identical(is.null(auto_fit_recipe_fn()), !exists("auto_fit_recipe_args", mode = "function"))
})

test_that("model_best: the best row per model and kind, search first", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "model_best")
    ok <- x$leaderboard[x$leaderboard$status == "ok", ]
    expect_equal(nrow(out), nrow(unique(ok[, c("model", "kind")])), info = target_type)
    expect_true(all(out$kind %in% c("Search", "Baseline")))
    expect_false(is.unsorted(out$kind != "Search"))
    pick <- if (x$metric$higher_is_better) max else min
    for (i in seq_len(nrow(out))) {
      kind <- tolower(out$kind[[i]])
      expect_equal(out$cv_score[[i]], pick(ok$cv_score[ok$model == out$model[[i]] & ok$kind == kind]), info = target_type)
    }
  }
})

test_that("model_best: each Search row carries its model's own baseline score for the chart's grey line", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "model_best")
    expect_true(is.numeric(out$baseline_cv_score))
    expect_true(all(is.na(out$baseline_cv_score[out$kind == "Baseline"])), info = target_type)
    for (i in which(out$kind == "Search")) {
      expect_equal(out$baseline_cv_score[[i]], out$cv_score[out$kind == "Baseline" & out$model == out$model[[i]]], info = target_type)
    }
  }
  # A model with no ok baseline has NA, not another model's score.
  x <- TIDIER_RESULTS$numeric
  x$leaderboard$status[x$leaderboard$kind == "baseline" & x$leaderboard$model == "xgboost"] <- "error"
  out <- tidy_auto_fit(x, type = "model_best", pretty.name = FALSE)
  expect_true(all(is.na(out$baseline_cv_score[out$model == "xgboost"])))
  expect_false(anyNA(out$baseline_cv_score[out$model == "random_forest" & out$kind == "Search"]))
})

test_that("history: exactly one row is the last improvement, the latest improvement time (end rows excluded)", {
  for (target_type in names(TIDIER_RESULTS)) {
    out <- expect_report_columns(TIDIER_RESULTS[[target_type]], "history")
    expect_true(is.logical(out$last_improvement))
    expect_equal(sum(out$last_improvement), 1, info = target_type)
    expect_equal(out$elapsed_seconds[out$last_improvement], max(out$elapsed_seconds[!out$search_end]), info = target_type)
  }
  empty <- tidy_auto_fit(structure(list(leaderboard = data.frame(), metric = list(higher_is_better = FALSE)), class = c("auto_fit_result", "list")),
                         type = "history", pretty.name = FALSE)
  expect_equal(nrow(empty), 0)
  expect_true(is.logical(empty$last_improvement))
  # Ties on the latest time mark the first row only.
  x <- TIDIER_RESULTS$numeric
  x$leaderboard$finished_seconds <- 10
  expect_equal(sum(tidy_auto_fit(x, type = "history", pretty.name = FALSE)$last_improvement), 1)
})

test_that("history: best score so far per model, one row per improvement", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "history")
    expect_gt(nrow(out), 0)
    for (m in unique(out$model)) {
      s <- out$best_cv_score[out$model == m & !out$search_end]
      expect_false(is.unsorted(if (x$metric$higher_is_better) s else -s, strictly = TRUE), info = target_type)
      # The end row repeats the model's final best score (never a new best).
      s_all <- out$best_cv_score[out$model == m]
      expect_false(is.unsorted(if (x$metric$higher_is_better) s_all else -s_all), info = target_type)
      expect_lte(sum(out$search_end[out$model == m]), 1)
      expect_false(is.unsorted(out$elapsed_seconds[out$model == m]))
    }
  }
})

# A hand-made result for the history tests: only the leaderboard columns the tidier reads.
auto_fit_history_fixture <- function(rows, higher_is_better = TRUE) {
  lb <- do.call(rbind, lapply(seq_along(rows), function(i) {
    r <- rows[[i]]
    data.frame(candidate_index = i, model = r[[1]], finished_seconds = r[[2]], cv_score = r[[3]],
               status = if (length(r) > 3) r[[4]] else "ok", stringsAsFactors = FALSE)
  }))
  structure(list(leaderboard = lb, metric = list(higher_is_better = higher_is_better)),
            class = c("auto_fit_result", "list"))
}

test_that("history: each model gets an end row at its last finished trial, so the flat tail is drawn (tam#41427)", {
  # catboost improves at 3 s and 6 s, then runs flat to 60 s; xgboost improves at 10 s and again at 100 s (its last trial).
  x <- auto_fit_history_fixture(list(
    list("catboost", 3, 0.70), list("catboost", 6, 0.80), list("catboost", 30, 0.75), list("catboost", 60, 0.78),
    list("xgboost", 10, 0.60), list("xgboost", 100, 0.90)
  ))
  out <- tidy_auto_fit(x, type = "history", pretty.name = FALSE)
  cat_rows <- out[out$model == "catboost", ]
  expect_equal(cat_rows$elapsed_seconds, c(3, 6, 60))
  expect_equal(cat_rows$best_cv_score, c(0.70, 0.80, 0.80))
  expect_equal(cat_rows$search_end, c(FALSE, FALSE, TRUE))
  # No duplicate point when the last trial is itself the last improvement.
  xgb_rows <- out[out$model == "xgboost", ]
  expect_equal(xgb_rows$elapsed_seconds, c(10, 100))
  expect_false(any(xgb_rows$search_end))
  # The last improvement is still the latest improvement (xgboost 100 s), never an end row.
  expect_equal(out$elapsed_seconds[out$last_improvement], 100)
  expect_equal(sum(out$last_improvement), 1)
})

test_that("history: an end row is never the last improvement, even when it is the latest time overall", {
  x <- auto_fit_history_fixture(list(list("catboost", 3, 0.70), list("catboost", 6, 0.80), list("catboost", 60, 0.78)))
  out <- tidy_auto_fit(x, type = "history", pretty.name = FALSE)
  expect_equal(out$elapsed_seconds, c(3, 6, 60))
  expect_equal(out$elapsed_seconds[out$last_improvement], 6)
  expect_true(out$search_end[3])
})

test_that("history: end rows keep the best-so-far for a lower-is-better metric", {
  x <- auto_fit_history_fixture(list(list("xgboost", 2, 5), list("xgboost", 4, 3), list("xgboost", 9, 4), list("xgboost", 12, 3.5)),
                                higher_is_better = FALSE)
  out <- tidy_auto_fit(x, type = "history", pretty.name = FALSE)
  expect_equal(out$elapsed_seconds, c(2, 4, 12))
  expect_equal(out$best_cv_score, c(5, 3, 3))
  expect_equal(out$search_end, c(FALSE, FALSE, TRUE))
  expect_equal(out$elapsed_seconds[out$last_improvement], 4)
})

test_that("history: a failed trial after the last ok one still counts as search time; a model with no ok trial has no row", {
  x <- auto_fit_history_fixture(list(list("catboost", 3, 0.7), list("catboost", 20, NA_real_, "error"),
                                     list("lightgbm", 5, NA_real_, "error")))
  out <- tidy_auto_fit(x, type = "history", pretty.name = FALSE)
  expect_equal(out$model, c("catboost", "catboost"))
  expect_equal(out$elapsed_seconds, c(3, 20))
  expect_equal(out$search_end, c(FALSE, TRUE))
  # A trial the time limit cut (incomplete) is not search time of its model.
  x2 <- auto_fit_history_fixture(list(list("catboost", 3, 0.7), list("catboost", 20, NA_real_, "incomplete")))
  expect_equal(tidy_auto_fit(x2, type = "history", pretty.name = FALSE)$elapsed_seconds, 3)
})

test_that("fold_scores: every fold of the top 5 ranked candidates", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "fold_scores")
    ranked <- x$leaderboard[x$leaderboard$rank %in% 1:5, ]
    expect_equal(nrow(out), sum(ranked$folds), info = target_type)
    expect_true(all(out$fold %in% 1:3))
    expect_identical(out$candidate[[1]], paste(1, ranked$model[ranked$rank == 1]))
    two <- tidy_auto_fit(x, type = "fold_scores", pretty.name = FALSE, top_n = 1)
    expect_equal(nrow(two), 3)
  }
})

test_that("features: automatic features only, with status and importance", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "features")
    info <- target_type
    expect_gt(nrow(out), 0)
    expect_false(any(out$feature %in% x$settings$predictors), info = info) # No original column rows.
    expect_false("Original" %in% out$kind, info = info)
    expect_true(all(out$status %in% c("Kept", "Dropped")))
    expect_true(all(out$kind %in% AUTO_FIT_FEATURE_KIND_LABELS))
    expect_true(is.numeric(out$importance_mean) && is.numeric(out$importance_sd))
    expect_true(any(is.finite(out$importance_mean)), info = info)
    expect_setequal(out$feature[out$status == "Kept"], x$selection[[x$winner_recipe$model]]$kept)
    expect_true(all(nzchar(out$description)))
  }
  # Status comes from the winner model's selection, also when its baseline (no features) wins.
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    model_name <- x$winner_recipe$model
    selection <- x$selection[[model_name]]
    baseline <- x$leaderboard$candidate_index[x$leaderboard$model == model_name & x$leaderboard$kind == "baseline"]
    x$winner_recipe <- x$recipes[[baseline]]
    expect_length(x$winner_recipe$features, 0)
    out <- tidy_auto_fit(x, type = "features", pretty.name = FALSE)
    expect_setequal(out$feature, vapply(selection$candidates, function(f) f$name, character(1)))
    expect_setequal(out$feature[out$status == "Kept"], selection$kept)
  }
  # The stress-named predictor with missing values gets a missing flag candidate.
  out <- tidy_auto_fit(TIDIER_RESULTS$logical, type = "features", pretty.name = FALSE)
  expect_true(paste0("auto_", STRESS, "_missing") %in% out$feature)
  # A run without a candidate automatic feature has an empty table with the columns.
  x <- TIDIER_RESULTS$logical
  x$selection <- list()
  x$winner_recipe$features <- list()
  expect_equal(nrow(tidy_auto_fit(x, type = "features", pretty.name = FALSE)), 0)
})

test_that("feature_effect: per model, default settings with and without the selected features", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "feature_effect")
    expect_setequal(unique(out$model), x$settings$models)
    for (model_name in unique(out$model)) {
      m <- out[out$model == model_name, ]
      lb <- x$leaderboard[x$leaderboard$model == model_name, ]
      expect_identical(m$feature_set[[1]], "Original columns")
      expect_equal(m$cv_score[[1]], lb$cv_score[lb$kind == "baseline"], info = model_name)
      expect_equal(m$improvement_over_baseline[[1]], 0)
      if (nrow(m) == 2) {
        expect_identical(m$feature_set[[2]], "With automatic features")
        # The model's first search trial: the default settings with the selected features.
        first <- lb[lb$kind == "search", ]
        first <- first[which.min(first$candidate_index), ]
        expect_gt(first$feature_set_size, 0)
        expect_equal(m$cv_score[[2]], first$cv_score, info = model_name)
        # Positive is better in the run's direction (RMSE: lower is better, so the sign flips).
        direction <- if (x$metric$higher_is_better) 1 else -1
        expect_equal(m$improvement_over_baseline[[2]], direction * (m$cv_score[[2]] - m$cv_score[[1]]))
      }
    }
  }
  # No selected feature: the first search trial draws random settings, so only the original columns show.
  x <- TIDIER_RESULTS$numeric
  x$leaderboard$feature_set_size <- 0L
  out <- tidy_auto_fit(x, type = "feature_effect", pretty.name = FALSE)
  expect_true(all(out$feature_set == "Original columns"))
  expect_setequal(out$model, x$settings$models)
  # A failed baseline leaves its model out.
  x <- TIDIER_RESULTS$numeric
  x$leaderboard$status[x$leaderboard$model == "xgboost" & x$leaderboard$kind == "baseline"] <- "error"
  expect_false("xgboost" %in% tidy_auto_fit(x, type = "feature_effect", pretty.name = FALSE)$model)
})

test_that("winner_importance: the refit winner's permutation importance, scaled to 100", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    expect_true(is.data.frame(x$winner$importance), info = target_type)
    out <- expect_report_columns(x, "winner_importance")
    expect_gt(nrow(out), 0)
    expect_equal(max(out$importance), 100)
    expect_false(is.unsorted(-out$importance))
    expect_true(all(out$origin %in% c("Original", "Auto")))
    state <- x$winner_recipe$feature_state
    auto_cols <- unlist(lapply(state$features, feature_importance_columns))
    expect_identical(out$origin == "Auto", out$feature %in% auto_cols)
  }
})

test_that("the importance refit does not change the test score (xgboost and random forest)", {
  dat <- tidier_data()
  prepared <- auto_fit_prepare_data(dat, y, seed = 5)
  split <- list(method = "row_ids", test_row_ids = prepared$.row_id[1:40])
  metric <- list(name = "rmse", column = "root_mean_square_error")
  for (model_name in c("xgboost", "random_forest")) {
    params <- if (model_name == "xgboost") list(nrounds_fixed = 15L) else list()
    fit <- function(score_only) {
      suppressWarnings(auto_fit_call_model(prepared, "y", c("a", "b", "city", STRESS), model_name, params,
                                           NULL, split, 5, score_only = score_only))
    }
    expect_equal(auto_fit_test_evaluation(fit(FALSE), metric)$root_mean_square_error,
                 auto_fit_test_evaluation(fit(TRUE), metric)$root_mean_square_error, info = model_name)
  }
})

test_that("a failing importance refit falls back to the score-only fit", {
  dat <- tidier_data()
  prepared <- auto_fit_prepare_data(dat, y, seed = 5)
  recipe <- list(model = "xgboost", params = list(), features = NULL, seed = 5, cv_rounds = c(10, 12))
  metric <- list(name = "rmse", column = "root_mean_square_error")
  original <- auto_fit_call_model
  testthat::local_mocked_bindings(auto_fit_call_model = function(..., score_only = TRUE) {
    if (!score_only) stop("partial dependence failed")
    original(..., score_only = score_only)
  })
  out <- suppressWarnings(auto_fit_evaluate_holdout(prepared, "y", c("a", "b"), recipe, prepared$.row_id[1:40], metric))
  expect_true(is.finite(out$score))
  expect_null(out$importance)
})

test_that("winner_params: the winner's settings and rounds as text", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "winner_params")
    expect_gt(nrow(out), 0)
    expect_true(is.character(out$value))
    params <- x$winner_recipe$params
    # A round-count setting is named as the cap early stopping works under.
    shown <- sub(" (upper limit; early stopping picks the rounds)", "", out$setting, fixed = TRUE)
    if (length(params) > 0) expect_true(all(names(params) %in% shown))
    # A boosting winner's round count says how it was chosen.
    if (x$winner_recipe$model == "xgboost") {
      expect_true("rounds (median of each fold early stop)" %in% out$setting, info = target_type)
      expect_false("rounds" %in% out$setting, info = target_type)
    }
  }
})

test_that("winner_params: the rounds row names how the count was chosen", {
  x <- TIDIER_RESULTS$numeric
  x$leaderboard$rounds <- NA_integer_
  expect_false(any(grepl("^rounds", tidy_auto_fit(x, type = "winner_params", pretty.name = FALSE)$setting))) # No early stopping: no row.
  x$leaderboard$rounds[x$leaderboard$rank %in% 1L] <- 41L
  out <- tidy_auto_fit(x, type = "winner_params", pretty.name = FALSE)
  expect_identical(out$value[out$setting == "rounds (median of each fold early stop)"], "41")
})

# The metric columns of the winner's Model Metrics table (raw names), the counts left out.
model_metric_names <- function(x) {
  setdiff(names(tidy_auto_fit(x, type = "winner_model_metrics", pretty.name = FALSE)), c("data_type", "n", "n_true", "n_false"))
}

test_that("winner_metrics: every Model Metrics metric, run's metric first, CV mean and sd next to the test value", {
  run_raw <- c(numeric = "root_mean_square_error", logical = "roc_auc", multiclass = "accuracy_rate")
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "winner_metrics")
    pretty <- tidy_auto_fit(x, type = "winner_metrics", pretty.name = TRUE)
    expect_identical(pretty$Metric[[1]], RUN_MODEL_METRIC_LABELS[[target_type]], info = target_type)
    # The same metrics as the Model Metrics table beside it (PRD 12.1), the run's own first.
    expect_setequal(out$metric, model_metric_names(x))
    expect_identical(out$metric[[1]], run_raw[[target_type]], info = target_type)
    expect_false(any(out$metric %in% c("n", "n_true", "n_false", "is_test_data", "data_type")))
    # Test is the Model Metrics table's Test row; CV is each fold's same metric, so every metric has both.
    test_row <- tidy_auto_fit(x, type = "winner_model_metrics", pretty.name = FALSE)
    test_row <- test_row[test_row$data_type == "Test", , drop = FALSE]
    expect_equal(out$test, vapply(out$metric, function(m) test_row[[m]][[1]], numeric(1), USE.NAMES = FALSE), info = target_type)
    expect_equal(out$test[[1]], x$winner$score, info = target_type)
    expect_true(all(is.finite(out$cv_mean)), info = target_type)
    expect_true(all(is.finite(out$cv_sd)), info = target_type)
    # The run's metric over the folds is the leaderboard score.
    expect_equal(out$cv_mean[[1]], mean(x$winner_recipe$cv_scores), info = target_type)
    expect_equal(out$cv_sd[[1]], stats::sd(x$winner_recipe$cv_scores), info = target_type)
    # "mean \u00b1 SD" with three decimals next to the test score (PRD 12.1: "0.858 \u00b1 0.006"), thousands separated.
    three <- function(v) formatC(base::round(v, 3), format = "f", digits = 3, big.mark = ",")
    expect_identical(out$cv_mean_sd, paste0(three(out$cv_mean), " \u00b1 ", three(out$cv_sd)), info = target_type)
    # CV first, then the test score (PRD 12.1: the table puts the CV result and the test data side by side).
    expect_lt(match("cv_mean_sd", names(out)), match("test", names(out)))
    expect_true(is.character(out$cv_mean_sd))
  }
  expect_identical(auto_fit_mean_sd_text(c(0.5, 12.3456, NA, 21656.8654), c(0.04, NA, 1, 1085.5667)),
                   c("0.500 \u00b1 0.040", "12.346", NA, "21,656.865 \u00b1 1,085.567"))
})

test_that("winner_metrics: a result without the per-fold report metrics keeps the CV of the metrics it has", {
  x <- TIDIER_RESULTS$logical
  x$winner_recipe$cv_model_metrics <- NULL # A result of 17.0.18: the folds kept the default evaluation only.
  out <- tidy_auto_fit(x, type = "winner_metrics", pretty.name = FALSE)
  expect_setequal(out$metric, model_metric_names(x))
  expect_equal(out$cv_mean[[1]], mean(x$winner_recipe$cv_scores))
  expect_true(is.finite(out$cv_mean[out$metric == "f_score"]))
  expect_true(is.na(out$cv_mean[out$metric == "pr_auc"])) # Not computed per fold then.
  expect_true(is.na(out$cv_mean_sd[out$metric == "pr_auc"]))
  expect_true(all(is.finite(out$test)))
  # No evaluation at all: no rows, the same columns.
  x$winner_recipe$cv_metrics <- NULL
  x$winner$metrics <- data.frame()
  x$winner$model_metrics <- data.frame()
  expect_equal(nrow(expect_report_columns(x, "winner_metrics")), 0)
})

test_that("winner_metrics: an F1 undefined only because nothing was predicted positive is 0, as the score's", {
  x <- TIDIER_RESULTS$logical
  x$winner$model_metrics[["F1 Score"]][x$winner$model_metrics[["Data Type"]] == "Test"] <- NaN
  x$winner_recipe$cv_model_metrics[["F1 Score"]][[1]] <- NaN
  folds <- x$winner_recipe$cv_model_metrics[["F1 Score"]]
  out <- tidy_auto_fit(x, type = "winner_metrics", pretty.name = FALSE)
  expect_identical(out$test[out$metric == "f_score"], 0)
  expect_equal(out$cv_mean[out$metric == "f_score"], mean(c(0, folds[-1])))
  # A fold without any positive row keeps it undefined.
  x$winner_recipe$cv_model_metrics[["Rows (TRUE)"]][[1]] <- 0L
  out <- tidy_auto_fit(x, type = "winner_metrics", pretty.name = FALSE)
  expect_equal(out$cv_mean[out$metric == "f_score"], mean(folds[-1]))
})

test_that("cv_model_metrics: kept for the winner, and only for a candidate that could still win", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    cv <- x$winner_recipe$cv_model_metrics
    expect_equal(nrow(cv), length(x$winner_recipe$cv_scores), info = target_type)
    lb <- x$leaderboard[order(x$leaderboard$candidate_index), , drop = FALSE]
    sign <- if (x$metric$higher_is_better) 1 else -1
    for (i in seq_len(nrow(lb))) {
      has <- NROW(x$recipes[[lb$candidate_index[[i]]]]$cv_model_metrics) > 0
      earlier <- lb$cv_score[seq_len(i - 1)][lb$status[seq_len(i - 1)] == "ok"]
      could_win <- lb$status[[i]] == "ok" && (length(earlier) == 0 || sign * lb$cv_score[[i]] >= max(sign * earlier))
      expect_identical(has, could_win, info = paste(target_type, i))
    }
  }
})

test_that("target_statistics: numeric targets only, mean / median / SD / rows per data type", {
  x <- TIDIER_RESULTS$numeric # Its target is the stress name.
  out <- expect_report_columns(x, "target_statistics")
  expect_identical(out$data_type, c("Training", "Test"))
  y <- tidier_data()$y
  test <- y[x$holdout_row_ids]
  train <- y[-x$holdout_row_ids]
  expect_equal(out$mean, c(mean(train), mean(test)))
  expect_equal(out$median, c(stats::median(train), stats::median(test)))
  expect_equal(out$sd, c(stats::sd(train), stats::sd(test)))
  expect_identical(out$rows, c(length(train), length(test)))
  expect_true(is.integer(out$rows))
  for (target_type in c("logical", "multiclass")) {
    expect_equal(nrow(expect_report_columns(TIDIER_RESULTS[[target_type]], "target_statistics")), 0, info = target_type)
  }
  older <- x
  older$target_statistics <- NULL # A result of 17.0.18.
  expect_equal(nrow(expect_report_columns(older, "target_statistics")), 0)
})

# The Model Metrics table of the model analytics (tam exp_xgboost / exp_lightgbm / exp_catboost summary_table),
# per target type: rf_evaluation_training_and_test(pretty.name = TRUE, report_metrics = TRUE), Balanced Accuracy
# after PR AUC, F1 Score after Misclass. Rate, Average Precision dropped.
MODEL_METRICS_COLUMNS <- list(
  numeric = c("Data Type", "R Squared", "RMSE", "Rows", "MAE", "Mean Error"),
  logical = c("Data Type", "ROC AUC", "PR AUC", "Balanced Accuracy", "Accuracy Rate", "Misclass. Rate", "F1 Score",
              "Precision", "Recall", "Specificity", "Rows (TRUE)", "Rows (FALSE)", "Rows"),
  multiclass = c("Data Type", "Micro-Averaged F Score", "Macro-Averaged F Score", "Accuracy Rate", "Misclass. Rate", "Rows",
                 "Balanced Accuracy", "Macro ROC AUC", "Macro PR AUC")
)
MODEL_METRICS_RUN_COLUMN <- c(numeric = "RMSE", logical = "ROC AUC", multiclass = "Accuracy Rate")

test_that("winner_model_metrics: a Training row and a Test row, a column per metric, as the model analytics' Model Metrics", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- tidy_auto_fit(x, type = "winner_model_metrics")
    expect_identical(names(out), MODEL_METRICS_COLUMNS[[target_type]], info = target_type)
    expect_identical(out[["Data Type"]], c("Training", "Test"), info = target_type)
    expect_true(all(vapply(out[-1], is.numeric, logical(1))), info = target_type)
    # The Test row is the winner's holdout evaluation: the leaderboard's holdout score is its run metric.
    expect_equal(out[[MODEL_METRICS_RUN_COLUMN[[target_type]]]][[2]], x$winner$score, info = target_type)
    holdout_rows <- length(x$holdout_row_ids)
    # Rows are the rows the model could predict (a row with a missing predictor value is not counted).
    expect_true(out$Rows[[1]] > 0 && out$Rows[[1]] <= x$settings$rows_used - holdout_rows, info = target_type)
    expect_true(out$Rows[[2]] > 0 && out$Rows[[2]] <= holdout_rows, info = target_type)
    # The raw leaderboard path is unchanged: metrics is still the Test row only.
    expect_identical(nrow(x$winner$metrics), 1L)
  }
  # The evaluation leaves the multiclass Test row's macro AUCs NA; they are scored from the test prediction.
  multiclass <- tidy_auto_fit(TIDIER_RESULTS$multiclass, type = "winner_model_metrics")
  expect_false(anyNA(multiclass[, c("Macro ROC AUC", "Macro PR AUC")]))
})

# The run metrics that need the report columns: the Test row's column of the run metric is the winner's score.
MODEL_METRICS_REPORT_RUNS <- list(
  list(target_type = "numeric", target = "y", eval_metric = "mae", column = "MAE"),
  list(target_type = "logical", target = "flag", eval_metric = "aucpr", column = "PR AUC"),
  list(target_type = "logical", target = "flag", eval_metric = "balanced_accuracy", column = "Balanced Accuracy"),
  list(target_type = "multiclass", target = "cls", eval_metric = "macro_auc", column = "Macro ROC AUC")
)
MODEL_METRICS_REPORT_RESULTS <- local({
  dat <- tidier_data()
  lapply(MODEL_METRICS_REPORT_RUNS, function(run) {
    suppressWarnings(rlang::exec(
      exp_auto_fit, df = dat, target = rlang::sym(run$target), rlang::sym("a"), rlang::sym("city"),
      models = "xgboost", eval_metric = run$eval_metric, cv_folds = 3, trials_per_model = 1, test_rate = 0.3,
      automatic_features = character(0), feature_selection = "none", time_limit = 120, seed = 5
    ))
  })
})

test_that("winner_model_metrics: every run metric's Test column is the winner's score, in the new table and an older result's", {
  for (i in seq_along(MODEL_METRICS_REPORT_RUNS)) {
    run <- MODEL_METRICS_REPORT_RUNS[[i]]
    x <- MODEL_METRICS_REPORT_RESULTS[[i]]
    info <- run$eval_metric
    expect_false(is.na(x$winner$score), info = info)
    out <- tidy_auto_fit(x, type = "winner_model_metrics")
    expect_identical(names(out), MODEL_METRICS_COLUMNS[[run$target_type]], info = info)
    expect_equal(out[[run$column]][[2]], x$winner$score, info = info)
    x$winner$model_metrics <- NULL # A result made before the training rows were kept.
    old <- tidy_auto_fit(x, type = "winner_model_metrics")
    expect_equal(old[[run$column]][[1]], x$winner$score, info = info)
    expect_false(any(c("macro_auc", "auc") %in% names(old)), info = info)
    expect_identical(names(tidy_auto_fit(x, type = "winner_model_metrics", language = "ja"))[[1]], "Data Type")
    expect_true(all(names(old)[-1] %in% names(AUTO_FIT_MODEL_METRICS_JA)), info = info) # Every header has a Japanese word.
  }
})

test_that("winner_model_metrics: pretty.name = FALSE gives the raw evaluation names, with the same numbers", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    pretty <- tidy_auto_fit(x, type = "winner_model_metrics", pretty.name = TRUE)
    raw <- tidy_auto_fit(x, type = "winner_model_metrics", pretty.name = FALSE)
    expect_identical(names(raw), unname(vapply(names(pretty), function(col) AUTO_FIT_MODEL_METRICS_RAW[[col]], character(1))), info = target_type)
    expect_identical(unname(as.list(raw)), unname(as.list(pretty)), info = target_type)
  }
  expect_identical(names(tidy_auto_fit(TIDIER_RESULTS$logical, type = "winner_model_metrics", pretty.name = FALSE))[1:3],
                   c("data_type", "roc_auc", "pr_auc"))
})

test_that("winner_model_metrics: language ja words the metric columns, with the same numbers; Data Type stays for tam to translate", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    en <- tidy_auto_fit(x, type = "winner_model_metrics")
    ja <- tidy_auto_fit(x, type = "winner_model_metrics", language = "ja")
    expect_identical(en, tidy_auto_fit(x, type = "winner_model_metrics", language = "en"))
    expect_identical(unname(as.list(ja)), unname(as.list(en)), info = target_type)
    expect_identical(names(ja)[[1]], "Data Type")
    expect_true(all(names(en)[-1] %in% names(AUTO_FIT_MODEL_METRICS_JA)), info = target_type) # Every metric has a Japanese header.
    expect_identical(tidy_auto_fit(x, type = "winner_model_metrics", pretty.name = FALSE, language = "ja"),
                     tidy_auto_fit(x, type = "winner_model_metrics", pretty.name = FALSE))
  }
  expect_identical(names(tidy_auto_fit(TIDIER_RESULTS$numeric, type = "winner_model_metrics", language = "ja")),
                   c("Data Type", "R2\u4e57", "RMSE", "\u884c\u6570", "MAE", "\u5e73\u5747\u8aa4\u5dee"))
  expect_true(all(names(AUTO_FIT_MODEL_METRICS_JA) %in% names(AUTO_FIT_MODEL_METRICS_RAW)))
})

test_that("winner_model_metrics: a result without the training rows gives the Test row only", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    x$winner$model_metrics <- NULL # A result made before the training rows were kept.
    out <- tidy_auto_fit(x, type = "winner_model_metrics")
    expect_identical(nrow(out), 1L)
    expect_identical(out[["Data Type"]], "Test")
    expect_identical(names(out)[[1]], "Data Type")
    expect_true(all(vapply(out[-1], is.numeric, logical(1))))
    expect_false(any(c("is_test_data", "data_type") %in% names(out)))
    expect_equal(out[[MODEL_METRICS_RUN_COLUMN[[target_type]]]], x$winner$score, info = target_type)
    # The columns it has come in the new table's order.
    expect_identical(names(out), intersect(MODEL_METRICS_COLUMNS[[target_type]], names(out)), info = target_type)
  }
})

test_that("winner_model_metrics: no test rows, no winner evaluation: no rows, the Data Type column only", {
  x <- TIDIER_RESULTS$numeric
  x$winner <- list(score = NA_real_, metrics = data.frame(), model_metrics = data.frame())
  out <- tidy_auto_fit(x, type = "winner_model_metrics")
  expect_identical(names(out), "Data Type")
  expect_identical(nrow(out), 0L)
  x$winner <- NULL # A partial result.
  expect_identical(nrow(tidy_auto_fit(x, type = "winner_model_metrics")), 0L)
  expect_identical(names(tidy_auto_fit(x, type = "winner_model_metrics", pretty.name = FALSE)), "data_type")
  holdout <- auto_fit_evaluate_holdout(data.frame(), "y", "x", list(), numeric(0), AUTO_FIT_METRICS$rmse)
  expect_identical(nrow(holdout$model_metrics), 0L)
})

test_that("settings: the run's settings in report order", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "settings")
    expect_identical(out$item, c("Target", "Models", "Metric", "Split", "Cross validation folds",
                                 "Time limit (minutes)", "Rows used", "Candidates evaluated", "Predictors",
                                 "Training rows", "Test rows", "Rows sampled", "Trials per model",
                                 "Time used (minutes)", "Seed"))
    expect_true(is.character(out$value))
    expect_identical(out$value[[2]], "XGBoost, Random Forest") # Model names, not engine ids.
    expect_identical(tidy_auto_fit(x, type = "settings", pretty.name = FALSE, language = "ja")$value[[2]], "XGBoost, \u30e9\u30f3\u30c0\u30e0\u30d5\u30a9\u30ec\u30b9\u30c8")
    expect_identical(out$value[[3]], RUN_METRIC_LABELS[[target_type]])
    expect_identical(out$value[[4]], "random, test rate 0.3")
    expect_identical(out$value[[5]], "3")
    expect_identical(out$value[[6]], "2") # 120 seconds.
    expect_identical(out$value[[7]], "150")
    n_test <- length(x$holdout_row_ids)
    expect_identical(out$value[[9]], as.character(length(x$settings$predictors)))
    expect_identical(out$value[[10]], as.character(150 - n_test))
    expect_identical(out$value[[11]], as.character(n_test))
    expect_gt(n_test, 0)
    expect_identical(out$value[[12]], "No")
    expect_identical(out$value[[13]], "1")
    expect_match(out$value[[14]], "^[0-9]+\\.[0-9]{2}$") # Minutes with two decimals (H3).
    expect_identical(out$value[[15]], "5")
  }
  # A sampled run says how many rows of how many.
  x <- TIDIER_RESULTS$numeric
  x$sampled <- TRUE
  x$settings$rows_total <- 312400
  x$elapsed_seconds <- 90
  out <- tidy_auto_fit(x, type = "settings", pretty.name = FALSE)
  expect_identical(out$value[[12]], "Yes (150 of 312,400)")
  expect_identical(out$value[[14]], "1.50")
  # A run with no time at all still gives the decimal.
  x$elapsed_seconds <- 0
  expect_identical(tidy_auto_fit(x, type = "settings", pretty.name = FALSE)$value[[14]], "0.00")
})

test_that("target_distribution: categorical targets only, ratio within each data type", {
  numeric_out <- expect_report_columns(TIDIER_RESULTS$numeric, "target_distribution")
  expect_equal(nrow(numeric_out), 0)
  logical_out <- expect_report_columns(TIDIER_RESULTS$logical, "target_distribution")
  expect_identical(logical_out$category, c("TRUE", "FALSE", "TRUE", "FALSE"))
  expect_identical(logical_out$data_type, c("Training", "Training", "Test", "Test"))
  multi <- expect_report_columns(TIDIER_RESULTS$multiclass, "target_distribution")
  expect_identical(unique(multi$category), c("low", "mid", "high"))
  for (out in list(logical_out, multi)) {
    expect_equal(sum(out$rows), 150)
    expect_equal(sum(out$rows[out$data_type == "Test"]), length(TIDIER_RESULTS$logical$holdout_row_ids))
    expect_equal(as.numeric(tapply(out$ratio, out$data_type, sum)), c(1, 1))
  }
})

AUTO_FIT_CORE_CHECKS <- c("Overfitting", "Sampling", "Rows evaluated", "Failed candidates", "Time limit")

# The leaderboard of a run with chosen rows, for the PRD 17 checks.
checks_of <- function(x) tidy_auto_fit(x, type = "checks", pretty.name = FALSE)
check_row <- function(x, name) {
  out <- checks_of(x)
  out[out$check == name, , drop = FALSE]
}

test_that("checks: improvement over the best baseline against that baseline's CV SD (PRD 17)", {
  x <- TIDIER_RESULTS$numeric # RMSE: lower is better.
  lb <- x$leaderboard
  win <- which(lb$rank %in% 1L)
  base <- setdiff(which(lb$kind == "baseline"), win) # The winner may itself be a baseline.
  expect_gt(length(base), 0)
  # A search candidate wins by a margin well above its SD: pass.
  lb$kind[win] <- "search"
  lb$cv_score[win] <- 1; lb$cv_sd[win] <- 0.1
  lb$cv_score[base] <- 2; lb$cv_sd[base] <- 0.1
  x$leaderboard <- lb
  row <- check_row(x, "Improvement vs noise")
  expect_identical(row$result, "pass")
  # An improvement smaller than the baseline's SD: warn, naming the noise.
  lb$cv_sd[base] <- 5
  x$leaderboard <- lb
  row <- check_row(x, "Improvement vs noise")
  expect_identical(row$result, "warn")
  expect_match(row$message, "within the noise", fixed = TRUE)
  # The numbers quoted in a check message have 2 decimals (user decision 2026-12-06), not 3 and not 4 significant digits.
  lb$cv_score[win] <- 1.2345; lb$cv_sd[win] <- 9
  lb$cv_score[base] <- 1.5; lb$cv_sd[base] <- 0.4567
  x$leaderboard <- lb
  row <- check_row(x, "Improvement vs noise")
  expect_match(row$message, "(improvement 0.266, SD between folds 0.457)", fixed = TRUE)
  # The baseline won: nothing to compare.
  lb$kind[win] <- "baseline"
  x$leaderboard <- lb
  expect_identical(check_row(x, "Improvement vs noise")$result, "info")
  # Higher is better (AUC): the improvement is the CV score above the baseline.
  y <- TIDIER_RESULTS$logical
  lb <- y$leaderboard
  win <- which(lb$rank %in% 1L)
  base <- setdiff(which(lb$kind == "baseline"), win)
  expect_gt(length(base), 0)
  lb$kind[win] <- "search"
  lb$cv_score[win] <- 0.8; lb$cv_sd[win] <- 0.5 # The winner's own SD is not the noise.
  lb$cv_score[base] <- 0.7; lb$cv_sd[base] <- 0.01
  y$leaderboard <- lb
  expect_identical(check_row(y, "Improvement vs noise")$result, "pass")
  lb$cv_score[base] <- 0.795
  y$leaderboard <- lb
  expect_identical(check_row(y, "Improvement vs noise")$result, "warn")
})

test_that("checks: leak suspicion from a near perfect score or one dominant feature", {
  x <- TIDIER_RESULTS$logical # AUC.
  x$winner$score <- 0.7
  x$leaderboard$cv_score[x$leaderboard$rank %in% 1L] <- 0.7
  x$winner$importance <- data.frame(variable = c("a", "b", "city"), importance = c(40, 35, 25))
  row <- check_row(x, "Leak suspicion")
  expect_identical(row$result, "pass")
  expect_identical(row$message, "No column looks like it leaks the answer.")
  # One column with more than half of the importance.
  x$winner$importance <- data.frame(variable = c("a", "b", "city"), importance = c(70, 20, 10))
  row <- check_row(x, "Leak suspicion")
  expect_identical(row$result, "warn")
  expect_match(row$message, "'a' has 70.0% of the total importance", fixed = TRUE)
  expect_match(row$message, "Check that 'a' is not a value", fixed = TRUE)
  expect_false(grepl("`", row$message, fixed = TRUE)) # A backtick in a table cell shows as a stray mark.
  ja_row <- tidy_auto_fit(x, type = "checks", pretty.name = FALSE, language = "ja")
  ja_message <- ja_row$message[ja_row$result == "warn"][[1]]
  expect_false(grepl("`", ja_message, fixed = TRUE))
  expect_equal(lengths(regmatches(ja_message, gregexpr("\u300ca\u300d", ja_message))), 2L) # Both mentions of the column.
  # A near perfect holdout score.
  x$winner$importance <- data.frame(variable = c("a", "b", "city"), importance = c(40, 35, 25))
  x$winner$score <- 0.995
  row <- check_row(x, "Leak suspicion")
  expect_identical(row$result, "warn")
  expect_match(row$message, "close to perfect", fixed = TRUE)
  # A near perfect CV score of a metric where 0.99 means something else is no suspicion.
  z <- TIDIER_RESULTS$numeric # RMSE.
  z$winner$score <- 0.995
  z$leaderboard$cv_score[z$leaderboard$rank %in% 1L] <- 0.995
  z$winner$importance <- data.frame(variable = c("a", "b", "city"), importance = c(40, 35, 25))
  expect_identical(check_row(z, "Leak suspicion")$result, "pass")
  # A single feature has all the importance by definition: no suspicion.
  z$winner$importance <- data.frame(variable = "a", importance = 10)
  expect_identical(check_row(z, "Leak suspicion")$result, "pass")
})

test_that("checks: a date predictor with a random split is an info, other splits are not", {
  x <- TIDIER_RESULTS$numeric
  expect_equal(nrow(check_row(x, "Date column")), 0)
  x$settings$date_predictors <- "when"
  row <- check_row(x, "Date column")
  expect_identical(row$result, "info")
  expect_match(row$message, "when", fixed = TRUE)
  x$settings$test_split_type <- "stratified"
  expect_identical(check_row(x, "Date column")$result, "info")
  x$settings$test_split_type <- "ordered"
  expect_equal(nrow(check_row(x, "Date column")), 0)
})

test_that("checks: the date column advice points to the ordered split by the date column", {
  x <- TIDIER_RESULTS$numeric
  x$settings$date_predictors <- "when"
  message <- check_row(x, "Date column")$message
  expect_match(message, "use the ordered split with the date column as its order column", fixed = TRUE)
  ja <- tidy_auto_fit(x, type = "checks", pretty.name = FALSE, language = "ja")
  expect_match(ja$message[ja$check == "\u65e5\u4ed8\u5217"], "\u4e26\u3073\u9806\u306e\u5217", fixed = TRUE)
})

test_that("checks and settings: rows removed for a missing target are counted, never 'all rows' (PRD 6, 17)", {
  x <- TIDIER_RESULTS$numeric
  x$sampled <- FALSE
  x$settings$rows_total <- 1300
  x$settings$rows_used <- 150
  x$settings$rows_missing_target <- 1150
  checks <- checks_of(x)
  sampling <- checks[checks$check == "Sampling", ]
  expect_identical(sampling$result, "pass")
  expect_identical(sampling$message, "No sampling: all 150 rows with a target value were used.")
  missing <- checks[checks$check == "Missing target", ]
  expect_identical(missing$result, "info")
  expect_identical(missing$message, "1,150 rows with a missing target were removed before the run.")
  expect_identical(which(checks$check == "Missing target"), which(checks$check == "Sampling") + 1L)
  settings <- tidy_auto_fit(x, type = "settings", pretty.name = FALSE)
  expect_identical(tail(settings$item, 1), "Rows removed (missing target)")
  expect_identical(tail(settings$value, 1), "1,150")
  ja <- tidy_auto_fit(x, type = "checks", pretty.name = FALSE, language = "ja")
  expect_match(ja$message[ja$check == "\u76ee\u7684\u5909\u6570\u306e\u6b20\u640d"], "1,150", fixed = TRUE)
  # A sampled run also says how many sampled rows had no target.
  x$sampled <- TRUE
  checks <- checks_of(x)
  expect_identical(checks$result[checks$check == "Sampling"], "info")
  expect_identical(nrow(checks[checks$check == "Missing target", ]), 1L)
  # None removed, or a result made before the count existed: the old texts, no extra rows.
  for (removed in list(0, NULL)) {
    x$sampled <- FALSE
    x$settings["rows_missing_target"] <- list(removed)
    checks <- checks_of(x)
    expect_identical(checks$message[checks$check == "Sampling"], "All 150 rows were used.")
    expect_false("Missing target" %in% checks$check)
    expect_identical(nrow(tidy_auto_fit(x, type = "settings", pretty.name = FALSE)), 15L)
  }
})

test_that("exp_auto_fit counts the rows it removed for a missing target (PRD 6 step 1)", {
  dat <- tidier_data()
  dat$y[1:20] <- NA
  x <- suppressWarnings(exp_auto_fit(dat, y, a, models = "xgboost", cv_folds = 2, trials_per_model = 0,
                                     automatic_features = character(0), feature_selection = "none",
                                     time_limit = 60, seed = 1))
  checks <- checks_of(x)
  expect_identical(checks$message[checks$check == "Sampling"], "No sampling: all 130 rows with a target value were used.")
  expect_identical(checks$message[checks$check == "Missing target"], "20 rows with a missing target were removed before the run.")
})

test_that("auto_fit_date_predictors finds Date and POSIXct predictors only", {
  df <- data.frame(d = as.Date("2024-01-01") + 0:2, t = as.POSIXct("2024-01-01", tz = "UTC") + 0:2, n = 1:3,
                   s = c("a", "b", "c"), stringsAsFactors = FALSE)
  expect_identical(auto_fit_date_predictors(df, c("d", "t", "n", "s")), c("d", "t"))
  expect_identical(auto_fit_date_predictors(df, c("n", "s")), character(0))
})

test_that("checks: failed trials per model, all failed, and a model that never ran", {
  x <- TIDIER_RESULTS$numeric
  x$cancelled <- FALSE
  lb <- x$leaderboard
  expect_equal(nrow(check_row(x, "Model failures")), 0) # Nothing failed in the real run.
  # One of the xgboost trials fails.
  xgb <- which(lb$model == "xgboost")
  lb$status[xgb[[1]]] <- "error"; lb$error[xgb[[1]]] <- "boom\nsecond line"
  x$leaderboard <- lb
  row <- check_row(x, "Model failures")
  expect_equal(nrow(row), 1)
  expect_identical(row$result, "warn")
  expect_match(row$message, paste0("XGBoost: 1 of ", length(xgb), " trials failed."), fixed = TRUE)
  expect_match(row$message, "Reason: boom second line", fixed = TRUE)
  # Every trial of random forest fails.
  rf <- which(lb$model == "random_forest")
  lb$status[rf] <- "error"; lb$error[rf] <- "no luck"
  x$leaderboard <- lb
  out <- check_row(x, "Model failures")
  expect_equal(nrow(out), 2)
  expect_match(out$message[[2]], paste0("Random Forest: all trials failed (", length(rf), " of ", length(rf), ")."), fixed = TRUE)
  # A model left out because its package could not be loaded is named first.
  x$settings$unavailable_models <- "lightgbm"
  out <- check_row(x, "Model failures")
  expect_equal(nrow(out), 3)
  expect_identical(out$message[[1]], "LightGBM: the package could not be loaded, so the model was left out of the run.")
  expect_identical(out$result[[1]], "warn")
  x$settings$unavailable_models <- NULL
  # A model with no row at all: its package could not run.
  x$settings$models <- c(x$settings$models, "catboost")
  out <- check_row(x, "Model failures")
  expect_equal(nrow(out), 3)
  expect_match(out$message[[3]], "CatBoost: package unavailable or no trial ran, model not checked.", fixed = TRUE)
  expect_identical(out$result[[3]], "warn")
  # Incomplete rows are no trials.
  lb$status[xgb] <- "incomplete"
  x$leaderboard <- lb
  expect_match(check_row(x, "Model failures")$message[[1]], "XGBoost: package unavailable", fixed = TRUE)
})

test_that("checks: pass, warn or info for each check", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "checks")
    # The gap check is present only when the test score is far from the CV score (its own test below).
    expect_identical(setdiff(out$check, "Test vs CV gap"), c(AUTO_FIT_CORE_CHECKS, "Improvement vs noise", "Leak suspicion"))
    cv <- x$leaderboard$cv_score[x$leaderboard$rank %in% 1L]
    expect_identical(any(out$check == "Test vs CV gap"), abs(x$winner$score - cv) / abs(cv) > 0.1)
    expect_true(all(out$result %in% c("pass", "warn", "info")))
    expect_true(all(nzchar(out$message)))
  }
  x <- TIDIER_RESULTS$logical
  expect_identical(tidy_auto_fit(x, type = "checks", pretty.name = FALSE)$result[[2]], "pass") # Not sampled.
  # b and the stress column have NAs: a missing-flag candidate is scored on more rows than the baseline.
  x$recipes[[1]]$features <- list(list(name = "auto_b_missing", kind = "missing_flag", source = "b", params = list()))
  out <- tidy_auto_fit(x, type = "checks", pretty.name = FALSE)
  expect_identical(out$result[[3]], "warn")
  expect_match(out$message[[3]], paste(x$settings$rows_with_missing_numeric, "fewer rows"), fixed = TRUE)
  x$sampled <- TRUE
  x$settings$rows_total <- 312400
  winner_cv <- x$leaderboard$cv_score[x$leaderboard$rank %in% 1L]
  x$winner$score <- winner_cv * 0.5 # AUC: a lower test score is worse.
  x$leaderboard$status[nrow(x$leaderboard)] <- "error"
  out <- tidy_auto_fit(x, type = "checks", pretty.name = FALSE)
  expect_identical(out$result[out$check %in% AUTO_FIT_CORE_CHECKS], c("warn", "info", "warn", "warn", "pass"))
  x$winner$score <- min(1, winner_cv * 1.5) # A better test score is no warning.
  expect_identical(tidy_auto_fit(x, type = "checks", pretty.name = FALSE)$result[[1]], "pass")
  # Without a missing-flag candidate every candidate drops the same rows.
  x$recipes <- lapply(x$recipes, function(r) { r$features <- list(); r })
  expect_identical(tidy_auto_fit(x, type = "checks", pretty.name = FALSE)$result[[3]], "pass")
  expect_match(out$message[[2]], "312,400 in total", fixed = TRUE)
})

test_that("checks: Test vs CV gap warns in either direction beyond 10% and never repeats the pass text", {
  x <- TIDIER_RESULTS$logical # AUC, higher is better.
  cv <- x$leaderboard$cv_score[x$leaderboard$rank %in% 1L]
  gap_message <- "The test rows may differ from the training rows (for example a change over time). Try an order or group split."
  for (factor in c(0.8, 1.2)) { # Worse and better than the CV score.
    x$winner$score <- cv * factor
    row <- check_row(x, "Test vs CV gap")
    expect_equal(nrow(row), 1, info = factor)
    expect_identical(row$result, "warn")
    expect_identical(row$message, gap_message)
  }
  # Close scores: no gap row, and the pass text stays on the one Overfitting row.
  x$winner$score <- cv * 1.05
  out <- checks_of(x)
  expect_false("Test vs CV gap" %in% out$check)
  expect_equal(sum(out$message == "CV and test scores are close."), 1)
  # A better test score is no overfitting warning but still a gap.
  x$winner$score <- cv * 1.5
  out <- checks_of(x)
  expect_identical(out$result[out$check == "Overfitting"], "pass")
  expect_true("Test vs CV gap" %in% out$check)
  # No test score: no gap row.
  x$winner$score <- NA_real_
  expect_false("Test vs CV gap" %in% checks_of(x)$check)
})

test_that("summary_numbers: the five main numbers of the report, then how the run ended", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    out <- expect_report_columns(x, "summary_numbers")
    expect_identical(out$key, c("winner", "cv_score", "test_score", "improvement", "candidates_and_time", "end_reason"))
    expect_identical(out$value_text[[6]], "trials_done")
    expect_true(is.numeric(out$value))
    expect_true(is.character(out$label) && is.character(out$value_text))
    win <- x$leaderboard[x$leaderboard$rank %in% 1L, ]
    expect_true(is.na(out$value[[1]]))
    expect_match(out$value_text[[1]], paste0("^", AUTO_FIT_MODEL_LABELS[[win$model]], " \\((Original columns|With automatic features)\\)$"))
    expect_equal(out$value[[2]], win$cv_score, info = target_type)
    # Fixed 3 decimals (PRD 12.1: "0.858 \u00b1 0.006"), not 3 significant digits ("0.0306"), thousands separated.
    three <- function(v) formatC(base::round(v, 3), format = "f", digits = 3, big.mark = ",")
    expect_identical(out$value_text[[2]], paste0(three(win$cv_score), " \u00b1 ", three(win$cv_sd)))
    expect_match(out$value_text[[2]], "^-?[0-9,]+\\.[0-9]{3} \u00b1 [0-9,]+\\.[0-9]{3}$", info = target_type)
    expect_equal(out$value[[3]], x$winner$score, info = target_type)
    base <- x$leaderboard[x$leaderboard$kind == "baseline" & x$leaderboard$status == "ok", ]
    best_base <- (if (x$metric$higher_is_better) max else min)(base$cv_score)
    expect_equal(out$value[[4]], if (x$metric$higher_is_better) win$cv_score - best_base else best_base - win$cv_score, info = target_type)
    expect_gte(out$value[[4]], 0) # The winner is at least as good as the best baseline.
    expect_equal(out$value[[5]], sum(x$leaderboard$status != "incomplete"))
    expect_match(out$value_text[[5]], paste0("^", out$value[[5]], " candidates, [0-9]+\\.[0-9]{2} minutes$"))
  }
  # A winner on the original columns is 0 improvement over itself.
  x <- TIDIER_RESULTS$numeric
  x$leaderboard$kind[x$leaderboard$rank %in% 1L] <- "baseline"
  expect_equal(tidy_auto_fit(x, type = "summary_numbers", pretty.name = FALSE)$value[[4]], 0)
  # Higher is better: the improvement is the winner's CV score above the baseline.
  y <- TIDIER_RESULTS$logical
  lb <- y$leaderboard
  win <- which(lb$rank %in% 1L)
  lb$kind[win] <- "search"
  lb$cv_score[lb$status == "ok"] <- 0.6
  lb$cv_score[lb$kind == "baseline"] <- 0.7
  lb$cv_score[win] <- 0.9
  ok <- which(lb$status == "ok")
  lb$rank[ok[order(-lb$cv_score[ok])]] <- seq_along(ok)
  y$leaderboard <- lb
  expect_equal(tidy_auto_fit(y, type = "summary_numbers", pretty.name = FALSE)$value[[4]], 0.2)
})

test_that("summary_numbers: a run with no winner keeps the five keys with NA numbers", {
  cancelled <- TIDIER_RESULTS$numeric
  cancelled$leaderboard <- data.frame()
  cancelled$winner <- list(score = NA_real_, metrics = data.frame())
  cancelled$winner_recipe <- NULL
  cancelled$recipes <- list()
  out <- tidy_auto_fit(cancelled, type = "summary_numbers", pretty.name = FALSE)
  expect_identical(out$key, c("winner", "cv_score", "test_score", "improvement", "candidates_and_time", "end_reason"))
  expect_true(all(is.na(out$value[1:4])))
  expect_true(all(is.na(out$value_text[1:4])))
  expect_equal(out$value[[5]], 0)
  partial <- auto_fit_partial_result(list(
    list(candidate_index = 1L, model = "xgboost", kind = "baseline", metric = "rmse", higher_is_better = FALSE,
         cv_score = 1.2, cv_sd = 0.1, folds = 3L, elapsed_seconds = 3, finished_seconds = 3, status = "ok",
         error = NULL, params_summary = "", feature_set_size = 0L, rounds = 10L)))
  expect_identical(tidy_auto_fit(partial, type = "summary_numbers", pretty.name = FALSE)$key[[1]], "winner")
})

test_that("language: ja is Japanese in the text cells, with the same numbers and codes", {
  expect_error(tidy_auto_fit(TIDIER_RESULTS$numeric, type = "checks", language = "fr"))
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    for (type in c("checks", "settings", "features", "winner_params", "summary_numbers")) {
      en <- tidy_auto_fit(x, type = type, pretty.name = FALSE)
      ja <- tidy_auto_fit(x, type = type, pretty.name = FALSE, language = "ja")
      expect_identical(en, tidy_auto_fit(x, type = type, pretty.name = FALSE, language = "en"))
      expect_identical(names(ja), names(en))
      expect_identical(dim(ja), dim(en))
      expect_identical(as.data.frame(lapply(ja, class)), as.data.frame(lapply(en, class)))
      # The numeric cells and the machine-read cells are not touched.
      for (col in names(en)[vapply(en, is.numeric, logical(1))]) expect_identical(ja[[col]], en[[col]], info = paste(type, col))
    }
    en <- tidy_auto_fit(x, type = "checks", pretty.name = FALSE)
    ja <- tidy_auto_fit(x, type = "checks", pretty.name = FALSE, language = "ja")
    expect_identical(ja$result, en$result) # tam counts the "warn" rows.
    expect_false(any(ja$check %in% en$check))
    expect_false(any(ja$message %in% en$message))
    expect_true(all(vapply(ja$message, function(m) grepl("[^ -~]", m), logical(1))))
    settings_ja <- tidy_auto_fit(x, type = "settings", pretty.name = FALSE, language = "ja")
    settings_en <- tidy_auto_fit(x, type = "settings", pretty.name = FALSE)
    expect_false(any(settings_ja$item %in% settings_en$item))
    # Values that are numbers or names stay identical.
    expect_identical(settings_ja$value[c(1, 5:11, 13:15)], settings_en$value[c(1, 5:11, 13:15)])
    # The metric is a word of the UI (the property dialog shows it in Japanese): it follows the language.
    expect_identical(settings_ja$value[[3]], auto_fit_tr(settings_en$value[[3]], "ja"), info = target_type)
    expect_identical(settings_ja$value[[12]], "\u3044\u3044\u3048") # No.
    expect_match(settings_ja$value[[4]], "\u30e9\u30f3\u30c0\u30e0\u3001\u30c6\u30b9\u30c8\u5272\u5408 0.3", fixed = TRUE)
    # model_best's Kind is read by tam (Baseline / Search): language does not apply.
    expect_identical(tidy_auto_fit(x, type = "model_best", language = "ja"), tidy_auto_fit(x, type = "model_best"))
  }
})

test_that("language: ja words the metric names of winner_metrics, with the same numbers", {
  for (target_type in names(TIDIER_RESULTS)) {
    x <- TIDIER_RESULTS[[target_type]]
    en <- tidy_auto_fit(x, type = "winner_metrics", pretty.name = TRUE)
    ja <- tidy_auto_fit(x, type = "winner_metrics", pretty.name = TRUE, language = "ja")
    expect_identical(en, tidy_auto_fit(x, type = "winner_metrics", pretty.name = TRUE, language = "en"))
    expect_identical(names(ja), names(en))
    expect_identical(ja[setdiff(names(ja), "Metric")], en[setdiff(names(en), "Metric")])
    # The Japanese words of the Model Metrics table headers beside it.
    expect_identical(ja$Metric, unname(AUTO_FIT_MODEL_METRICS_JA[en$Metric]), info = target_type)
    if (target_type == "numeric") expect_identical(ja$Metric[[1]], "RMSE")
    if (target_type == "logical") expect_true("\u5747\u8861\u6b63\u89e3\u7387" %in% ja$Metric) # Balanced Accuracy
    if (target_type == "multiclass") expect_true(any(grepl("^\u30de\u30af\u30ed", ja$Metric))) # Macro F1 Score
  }
})

test_that("language: ja keeps the numbers of a message exactly as the English message formats them", {
  x <- TIDIER_RESULTS$logical
  cv <- x$leaderboard$cv_score[x$leaderboard$rank %in% 1L]
  x$winner$score <- cv * 0.5
  x$sampled <- TRUE
  x$settings$rows_total <- 312400
  en <- checks_of(x)
  ja <- tidy_auto_fit(x, type = "checks", pretty.name = FALSE, language = "ja")
  numbers <- function(text) regmatches(text, gregexpr("[0-9][0-9,.]*[0-9]|[0-9]", text))
  for (i in seq_len(nrow(en))) {
    expect_true(all(unlist(numbers(en$message[[i]])) %in% unlist(numbers(ja$message[[i]]))), info = en$check[[i]])
  }
  # The overfit message quotes the test score as the check messages format scores (AUTO_FIT_CHECK_DECIMALS).
  expect_match(ja$message[[1]], paste0("\uff08", auto_fit_number_text(cv * 0.5, AUTO_FIT_CHECK_DECIMALS), "\uff09"), fixed = TRUE)
  expect_match(ja$message[ja$check == tidy_auto_fit(x, type = "checks", language = "ja", pretty.name = FALSE)$check[[2]]], "312,400", fixed = TRUE)
})

test_that("language: ja features and winner_params", {
  x <- TIDIER_RESULTS$numeric
  ja <- tidy_auto_fit(x, type = "features", pretty.name = FALSE, language = "ja")
  en <- tidy_auto_fit(x, type = "features", pretty.name = FALSE)
  expect_gt(nrow(en), 0)
  expect_false(any(ja$kind %in% en$kind))
  expect_false(any(ja$status %in% c("Kept", "Dropped")))
  expect_true(all(ja$status %in% c("\u6b8b\u3057\u305f", "\u5916\u3057\u305f")))
  expect_identical(ja$feature, en$feature)
  expect_true(all(grepl("[^ -~]", ja$description)))
  # The source column name (here with braces and punctuation) is written as it is.
  y <- TIDIER_RESULTS$logical
  ja_logical <- tidy_auto_fit(y, type = "features", pretty.name = FALSE, language = "ja")
  expect_true(any(grepl(STRESS, ja_logical$description, fixed = TRUE)) || !any(grepl(STRESS, tidy_auto_fit(y, type = "features", pretty.name = FALSE)$description, fixed = TRUE)))
  params <- tidy_auto_fit(x, type = "winner_params", pretty.name = FALSE, language = "ja")
  expect_identical(params$value, tidy_auto_fit(x, type = "winner_params", pretty.name = FALSE)$value)
  x$leaderboard$rounds[x$leaderboard$rank %in% 1L] <- 41L
  rounds <- tidy_auto_fit(x, type = "winner_params", pretty.name = FALSE, language = "ja")
  expect_false("rounds (median of each fold early stop)" %in% rounds$setting)
  expect_true("41" %in% rounds$value)
})

test_that("language: ja summary_numbers labels and texts", {
  x <- TIDIER_RESULTS$numeric
  en <- tidy_auto_fit(x, type = "summary_numbers", pretty.name = FALSE)
  ja <- tidy_auto_fit(x, type = "summary_numbers", pretty.name = FALSE, language = "ja")
  expect_identical(ja$key, en$key)
  expect_identical(ja$value, en$value)
  expect_false(any(ja$label %in% en$label))
  expect_match(ja$value_text[[5]], "^[0-9]+\u5019\u88dc\u3001[0-9]+\\.[0-9]{2}\u5206$")
})

test_that("every type keeps its columns for a partial, empty or wrapped result", {
  partial <- auto_fit_partial_result(list(
    list(candidate_index = 1L, model = "xgboost", kind = "baseline", metric = "rmse", higher_is_better = FALSE,
         cv_score = 1.2, cv_sd = 0.1, folds = 3L, elapsed_seconds = 3, finished_seconds = 3, status = "ok",
         error = NULL, params_summary = "", feature_set_size = 0L, rounds = 10L)
  ))
  cancelled <- TIDIER_RESULTS$numeric
  cancelled$leaderboard <- data.frame()
  cancelled$winner <- list(score = NA_real_, metrics = data.frame())
  cancelled$winner_recipe <- NULL
  cancelled$recipes <- list()
  for (x in list(partial, cancelled)) {
    for (type in names(AUTO_FIT_REPORT_COLUMNS)) {
      out <- tidy_auto_fit(x, type = type, pretty.name = TRUE)
      expect_identical(names(out), AUTO_FIT_REPORT_COLUMNS[[type]], info = type)
      expect_identical(names(tidy_auto_fit(x, type = type, pretty.name = TRUE, language = "ja")), AUTO_FIT_REPORT_COLUMNS[[type]], info = type)
    }
  }
  lb <- tidy_auto_fit(partial, type = "leaderboard", pretty.name = FALSE)
  expect_equal(nrow(lb), 1)
  expect_true(is.na(lb$params_json))
  wrapped <- tibble::tibble(model = list(TIDIER_RESULTS$numeric))
  expect_identical(tidy_auto_fit(wrapped, type = "leaderboard", pretty.name = FALSE), tidy_auto_fit(TIDIER_RESULTS$numeric, type = "leaderboard", pretty.name = FALSE))
  expect_error(tidy_auto_fit(data.frame(a = 1)), "exp_auto_fit")
})

test_that("number text: fixed decimals with a thousands separator, NA for a non-finite number", {
  expect_identical(auto_fit_number_text(c(21656.8654, 0.5, 1e6, NA, Inf, -1234.5), 3),
                   c("21,656.865", "0.500", "1,000,000.000", NA, NA, "-1,234.500"))
  expect_identical(auto_fit_number_text(12000, 0), "12,000")
})

test_that("settings: a data frame name is the first row, row counts are thousands separated", {
  x <- TIDIER_RESULTS$numeric
  plain <- tidy_auto_fit(x, type = "settings", pretty.name = FALSE)
  expect_identical(plain$item[[1]], "Target") # No name passed: no row.
  named <- tidy_auto_fit(x, type = "settings", pretty.name = FALSE, data_frame = STRESS)
  expect_identical(named$item[[1]], "Data frame")
  expect_identical(named$value[[1]], STRESS)
  expect_identical(named$value[-1], plain$value)
  # The tam binding passes "" when it does not know the name: the same table as without it.
  expect_identical(tidy_auto_fit(x, type = "settings", pretty.name = FALSE, data_frame = ""), plain)
  expect_identical(tidy_auto_fit(x, type = "settings", pretty.name = FALSE, language = "ja", data_frame = "df")$item[[1]],
                   "\u30c7\u30fc\u30bf\u30d5\u30ec\u30fc\u30e0")
  x$settings$rows_used <- 12000
  x$holdout_row_ids <- seq_len(3600)
  out <- tidy_auto_fit(x, type = "settings", pretty.name = FALSE)
  expect_identical(out$value[out$item == "Rows used"], "12,000")
  expect_identical(out$value[out$item == "Training rows"], "8,400")
  expect_identical(out$value[out$item == "Test rows"], "3,600")
})

test_that("winner_params: numbers have 2 decimals, a learning rate 3, the round cap says it is a cap", {
  x <- TIDIER_RESULTS$numeric
  x$winner_recipe$params <- list(nrounds = 1000, learning_rate = 0.01947789, feature_fraction = 0.9349151, num_leaves = 110L,
                                 lambda_l2 = 0.00001234, min_gain = 0.004, bagging_fraction = 0.5, lambda_l1 = 1.987,
                                 objective = "reg", bagging = TRUE)
  x$leaderboard$rounds[x$leaderboard$rank %in% 1L] <- 194L
  out <- tidy_auto_fit(x, type = "winner_params", pretty.name = FALSE)
  value <- function(setting) out$value[out$setting == setting]
  expect_identical(value("learning_rate"), "0.019")
  expect_identical(value("feature_fraction"), "0.93")
  expect_identical(value("lambda_l1"), "1.99")
  expect_identical(value("bagging_fraction"), "0.50")
  expect_identical(value("num_leaves"), "110")
  # A small nonzero setting keeps one significant digit instead of reading as 0.00.
  expect_identical(value("lambda_l2"), "0.00001")
  expect_identical(value("min_gain"), "0.004")
  # XGBoost names its learning rate eta: 3 decimals as well.
  x$winner_recipe$params <- list(eta = 0.2164, max_depth = 6, subsample = 0.8123, eta2 = 0.2164)
  out <- tidy_auto_fit(x, type = "winner_params", pretty.name = FALSE)
  expect_identical(value("eta"), "0.216")
  expect_identical(value("subsample"), "0.81")
  expect_identical(value("eta2"), "0.22")
  expect_identical(value("max_depth"), "6")
  x$winner_recipe$params <- list(nrounds = 1000, learning_rate = 0.01947789, feature_fraction = 0.9349151, num_leaves = 110L,
                                 lambda_l2 = 0.00001234, objective = "reg", bagging = TRUE)
  out <- tidy_auto_fit(x, type = "winner_params", pretty.name = FALSE)
  expect_identical(value("objective"), "reg")
  expect_identical(value("bagging"), "TRUE")
  # The fixed round count is the median of the folds' early stops; nrounds is only the cap.
  expect_false("nrounds" %in% out$setting)
  expect_identical(value("nrounds (upper limit; early stopping picks the rounds)"), "1000")
  expect_identical(value("rounds (median of each fold early stop)"), "194")
  # Without early stopping nrounds is the count: no relabel.
  x$leaderboard$rounds <- NA_integer_
  expect_true("nrounds" %in% tidy_auto_fit(x, type = "winner_params", pretty.name = FALSE)$setting)
})

test_that("the leaderboard main settings and winner_params share one number helper", {
  expect_identical(auto_fit_param_text(0.01947789, 3), "0.0195")
  expect_identical(auto_fit_param_text(0.01947789, 4), "0.01948")
  expect_identical(auto_fit_param_text(12345, 3), "12345")
  expect_identical(auto_fit_param_text(NULL, 3), format(NULL, trim = TRUE))
  expect_identical(auto_fit_param_text("x", 3), "x")
  # winner_params writes fixed decimals; a value they would round to zero keeps one significant digit.
  expect_identical(auto_fit_param_decimals_text(4.9251, 2), "4.93")
  expect_identical(auto_fit_param_decimals_text(0.0004, 3), "0.0004")
  expect_identical(auto_fit_param_decimals_text(-0.004, 2), "-0.004")
  expect_identical(auto_fit_param_decimals_text(34, 2), "34")
  expect_identical(auto_fit_param_decimals_text(TRUE, 2), "TRUE")
})

test_that("feature_effect: the improvement is positive when the model got better, in either direction", {
  x <- TIDIER_RESULTS$numeric # RMSE: lower is better.
  lb <- x$leaderboard
  model_name <- x$settings$models[[1]]
  base <- lb$kind == "baseline" & lb$model == model_name
  first <- which(lb$kind == "search" & lb$model == model_name)[[1]]
  lb$cv_score[base] <- 10
  lb$cv_score[first] <- 8
  lb$feature_set_size[first] <- 2L
  x$leaderboard <- lb
  out <- tidy_auto_fit(x, type = "feature_effect", pretty.name = FALSE)
  expect_equal(out$improvement_over_baseline[out$model == model_name & out$feature_set == "With automatic features"], 2)
})

test_that("language: ja leak share has one decimal, the model name is Japanese, the row check is not about missing values", {
  x <- TIDIER_RESULTS$logical
  x$winner$importance <- data.frame(variable = c("a", "b", "city"), importance = c(70, 20, 10))
  ja <- tidy_auto_fit(x, type = "checks", pretty.name = FALSE, language = "ja")
  expect_match(ja$message[grepl("70.0%", ja$message, fixed = TRUE)], "70.0%", fixed = TRUE)
  expect_true("\u8a55\u4fa1\u306b\u4f7f\u3063\u305f\u884c" %in% ja$check)
  expect_false(any(grepl("\u6b20\u640d\u5024", ja$check, fixed = TRUE)))
  y <- TIDIER_RESULTS$numeric
  y$leaderboard$model[y$leaderboard$rank %in% 1L] <- "random_forest"
  ja_summary <- tidy_auto_fit(y, type = "summary_numbers", pretty.name = FALSE, language = "ja")
  expect_match(ja_summary$value_text[[1]], "^\u30e9\u30f3\u30c0\u30e0\u30d5\u30a9\u30ec\u30b9\u30c8")
  expect_match(tidy_auto_fit(y, type = "summary_numbers", pretty.name = FALSE)$value_text[[1]], "^Random Forest")
})

test_that("features: the date parts description names the parts the model makes, the hour only for a date-time", {
  set.seed(8)
  n <- 120
  dat <- data.frame(x = rnorm(n))
  dat$day <- as.Date("2022-01-01") + sample(0:700, n, replace = TRUE)
  dat$stamp <- as.POSIXct("2022-01-01", tz = "UTC") + sample(0:2000, n, replace = TRUE) * 3600
  dat$y <- dat$x + as.integer(format(dat$day, "%m")) / 6 + rnorm(n, sd = 0.2)
  x <- suppressWarnings(exp_auto_fit(dat, y, x, day, stamp, models = "xgboost", cv_folds = 2, trials_per_model = 1,
                                     automatic_features = "date_parts", feature_selection = "none",
                                     time_limit = 60, seed = 1))
  expect_identical(x$settings$datetime_predictors, "stamp")
  # A winner that fitted the features (the fitted description) and one that did not (the kind description).
  for (fitted in c(TRUE, FALSE)) {
    y <- x
    if (!fitted) y$winner_recipe$feature_state <- NULL
    for (language in c("en", "ja")) {
      out <- tidy_auto_fit(y, type = "features", pretty.name = FALSE, language = language)
      day <- out$description[out$feature == "auto_day_date_parts"]
      stamp <- out$description[out$feature == "auto_stamp_date_parts"]
      if (language == "en") {
        expect_match(day, "the date as a number, year, month, day, day of week and day of year of day", fixed = TRUE)
        expect_match(stamp, "the date as a number, year, month, day, day of week, day of year and hour of stamp", fixed = TRUE)
        expect_false(grepl("hour", day, fixed = TRUE))
      } else {
        expect_false(grepl("時$", day)) # No hour for a date.
        expect_match(stamp, "時$")
        expect_match(day, "時間（数値）", fixed = TRUE) # The date as a number.
      }
    }
  }
  # A result made before the source type was recorded keeps the hedged text.
  old <- x
  old$settings$datetime_predictors <- NULL
  old$winner_recipe$feature_state <- NULL
  out <- tidy_auto_fit(old, type = "features", pretty.name = FALSE)
  expect_match(out$description[[1]], "hour (date-time only)", fixed = TRUE)
})

test_that("settings: a time limit that is not whole minutes has two decimals, like the time used", {
  x <- TIDIER_RESULTS$numeric
  x$settings$time_limit <- 100
  expect_identical(tidy_auto_fit(x, type = "settings", pretty.name = FALSE)$value[[6]], "1.67")
  x$settings$time_limit <- 600
  expect_identical(tidy_auto_fit(x, type = "settings", pretty.name = FALSE)$value[[6]], "10")
})

test_that("a result saved by an older package (no new settings fields) still gives every type", {
  x <- TIDIER_RESULTS$logical
  for (field in c("unavailable_models", "datetime_predictors", "rows_missing_target")) x$settings[[field]] <- NULL
  for (type in setdiff(AUTO_FIT_TIDY_TYPES, "recipe")) {
    expect_error(tidy_auto_fit(x, type = type), NA, info = type)
  }
})

test_that("history: every row carries when the baselines and feature selection ended, for the chart's first segment (PRD 12.1)", {
  x <- TIDIER_RESULTS$numeric # Feature selection ran (permutation).
  out <- tidy_auto_fit(x, type = "history", pretty.name = FALSE)
  setup_end <- unique(out$setup_end)
  expect_length(setup_end, 1)
  expect_true(is.finite(setup_end))
  lb <- x$leaderboard
  # After every baseline, before the last first-search trial (selection runs just before each model's one).
  expect_gte(setup_end, max(lb$finished_seconds[lb$kind == "baseline"]))
  first_search <- lb[lb$kind == "search", ]
  first_search <- first_search[!duplicated(first_search$model), ]
  expect_lte(setup_end, max(first_search$finished_seconds))
  expect_identical(tidy_auto_fit(x, type = "history")[["Setup End Seconds"]], out$setup_end)
  # Without selection the segment is the baselines alone.
  dat <- tidier_data()
  plain <- suppressWarnings(exp_auto_fit(dat, y, a, b, models = "xgboost", cv_folds = 2, trials_per_model = 1,
                                         automatic_features = character(0), feature_selection = "none",
                                         time_limit = 60, seed = 1))
  plain_lb <- plain$leaderboard
  expect_gte(plain$setup_end_seconds, plain_lb$finished_seconds[plain_lb$kind == "baseline"])
  expect_lte(plain$setup_end_seconds, plain_lb$finished_seconds[plain_lb$kind == "search"])
  # An older result has no time: NA, with the column kept.
  old <- x
  old$setup_end_seconds <- NULL
  expect_true(all(is.na(tidy_auto_fit(old, type = "history", pretty.name = FALSE)$setup_end)))
})
