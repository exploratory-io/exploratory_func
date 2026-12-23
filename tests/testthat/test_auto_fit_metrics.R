# Every evaluation metric Auto Fit offers is computed and ranks the candidates (tam#41427 F8),
# and an undefined F1 does not hide a fold (tam#41427 binary_f1_two_models).

# A small data frame of the given target kind. The signal is weak on purpose: a boosted model
# on it predicts only some classes, as on the harness fixtures.
auto_fit_metric_data <- function(kind, n = 160) {
  set.seed(17)
  dat <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  dat$y <- switch(kind,
    regression = dat$x1 * 2 + rnorm(n),
    binary = (dat$x1 + rnorm(n, sd = 1.5)) > 1,
    multiclass = {
      z <- dat$x1 + rnorm(n, sd = 1)
      # One class carries the stress name, so a probability column named after it must resolve.
      c("low", "mid", "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表")[cut(z, c(-Inf, -0.4, 0.4, Inf), labels = FALSE)]
    })
  dat
}

# Fit one model on a fixed holdout of the data, as a fold of Auto Fit does.
auto_fit_metric_fit <- function(dat, model_name = "xgboost", test_every = 4L) {
  dat$.row_id <- seq_len(nrow(dat))
  test_ids <- dat$.row_id[dat$.row_id %% test_every == 0]
  suppressMessages(capture.output(
    model_df <- auto_fit_call_model(dat, "y", c("x1", "x2", "x3"), model_name, list(), list(),
                                    list(method = "row_ids", test_row_ids = test_ids), 1, 50000, score_only = TRUE)))
  model_df
}

# The test rows' prediction, with the target and the predicted columns.
auto_fit_metric_test_prediction <- function(model_df) {
  model_df %>% prediction(data = "test")
}

# Run exp_auto_fit with predictors given as a character vector.
auto_fit_metric_run <- function(dat, target, predictors, ...) {
  rlang::exec(exp_auto_fit, df = dat, target = rlang::sym(target),
              !!!setNames(lapply(predictors, rlang::sym), predictors), ...)
}

# One-vs-rest AUC by the rank-sum (Mann-Whitney) formula, written out here instead of calling auroc().
rank_sum_auc <- function(score, positive) {
  n_pos <- sum(positive)
  n_neg <- sum(!positive)
  (sum(rank(score)[positive]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
}

test_that("mae is the mean absolute error of the test rows (F8)", {
  dat <- auto_fit_metric_data("regression")
  model_df <- auto_fit_metric_fit(dat)
  pred <- auto_fit_metric_test_prediction(model_df)
  ev <- auto_fit_test_evaluation(model_df, auto_fit_resolve_metric(dat$y, "mae"))
  expect_equal(nrow(ev), 1)
  expect_equal(ev$mean_absolute_error, mean(abs(pred$y - pred$predicted_value)))
  # The default columns stay, and the run is not widened by the report-only extras.
  expect_true(all(c("root_mean_square_error", "r_squared") %in% names(ev)))
  expect_false("mean_error" %in% names(ev))
})

test_that("aucpr and balanced_accuracy come from the test rows, and auc keeps its column (F8)", {
  dat <- auto_fit_metric_data("binary")
  model_df <- auto_fit_metric_fit(dat)
  pred <- auto_fit_metric_test_prediction(model_df)
  actual <- pred$y
  probability <- pred$predicted_probability
  predicted_true <- probability >= 0.5

  pr <- auto_fit_test_evaluation(model_df, auto_fit_resolve_metric(dat$y, "aucpr"))
  expect_equal(pr$pr_auc, aupr(probability, actual))
  expect_true(is.finite(pr$pr_auc))

  ba <- auto_fit_test_evaluation(model_df, auto_fit_resolve_metric(dat$y, "balanced_accuracy"))
  sensitivity <- sum(predicted_true & actual) / sum(actual)
  specificity <- sum(!predicted_true & !actual) / sum(!actual)
  expect_equal(ba$balanced_accuracy, (sensitivity + specificity) / 2)

  # The run's metric is the only report-only column added; auc stays under its own name and value.
  expect_false(any(c("balanced_accuracy", "average_precision", "specificity", "roc_auc") %in% names(pr)))
  expect_false(any(c("pr_auc", "average_precision", "specificity", "roc_auc") %in% names(ba)))
  expect_equal(pr$auc, rank_sum_auc(probability, actual))
  default <- auto_fit_test_evaluation(model_df, auto_fit_resolve_metric(dat$y, "auc"))
  expect_equal(default$auc, pr$auc)
  expect_false(any(c("pr_auc", "balanced_accuracy") %in% names(default)))
})

test_that("macro_auc is the mean one-vs-rest AUC over the classes (F8)", {
  dat <- auto_fit_metric_data("multiclass")
  for (model_name in c("xgboost", "lightgbm", "catboost", "random_forest")) {
    model_df <- auto_fit_metric_fit(dat, model_name)
    pred <- auto_fit_metric_test_prediction(model_df)
    classes <- sort(unique(dat$y))
    expected <- mean(vapply(classes, function(klass) {
      rank_sum_auc(pred[[paste0("predicted_probability_", klass)]], pred$y == klass)
    }, numeric(1)))
    ev <- auto_fit_test_evaluation(model_df, auto_fit_resolve_metric(dat$y, "macro_auc"))
    expect_equal(ev$macro_auc, expected, info = model_name)
    expect_true(is.finite(ev$macro_auc), info = model_name)
    expect_true(ev$macro_auc >= 0 && ev$macro_auc <= 1, info = model_name)
    expect_true("accuracy_rate" %in% names(ev), info = model_name)
    expect_false(any(c("macro_roc_auc", "macro_pr_auc", "balanced_accuracy") %in% names(ev)), info = model_name)
  }
})

test_that("every learner gives mae, aucpr and balanced_accuracy (F8)", {
  for (model_name in c("xgboost", "lightgbm", "catboost", "random_forest")) {
    for (case in list(list("regression", "mae"), list("binary", "aucpr"), list("binary", "balanced_accuracy"))) {
      dat <- auto_fit_metric_data(case[[1]])
      metric <- auto_fit_resolve_metric(dat$y, case[[2]])
      ev <- auto_fit_test_evaluation(auto_fit_metric_fit(dat, model_name), metric)
      expect_true(is.finite(ev[[metric$column]]), info = paste(model_name, case[[2]]))
    }
  }
})

test_that("macro_auc ignores a class absent from the test rows instead of failing", {
  dat <- auto_fit_metric_data("multiclass")
  pred <- auto_fit_metric_test_prediction(auto_fit_metric_fit(dat))
  keep <- pred$y != "low" # The rows left have no "low" case, so its one-vs-rest AUC is undefined.
  expect_gt(sum(!keep), 0)
  classes <- setdiff(sort(unique(dat$y)), "low")
  expected <- mean(vapply(classes, function(klass) {
    rank_sum_auc(pred[[paste0("predicted_probability_", klass)]][keep], pred$y[keep] == klass)
  }, numeric(1)))
  expect_equal(auto_fit_macro_auc(pred[keep, , drop = FALSE]$y, pred[keep, , drop = FALSE]), expected)
})

test_that("a metric the model's evaluation cannot give fails with a clear message, not a silent NA", {
  dat <- auto_fit_metric_data("regression")
  model_df <- auto_fit_metric_fit(dat)
  metric <- auto_fit_resolve_metric(dat$y, "mae")
  metric$column <- "no_such_column"
  expect_error(auto_fit_test_evaluation(model_df, metric), "not available")
})

test_that("every metric offered for a target type runs end to end and ranks the candidates (F8)", {
  # The population comes from the product: AUTO_FIT_METRICS and the target types each lists.
  population <- do.call(rbind, lapply(names(AUTO_FIT_METRICS), function(name) {
    data.frame(metric = name, kind = AUTO_FIT_METRICS[[name]]$target_types, stringsAsFactors = FALSE)
  }))
  expect_setequal(population$metric, c("rmse", "mae", "r2", "auc", "f1", "accuracy", "aucpr", "balanced_accuracy", "macro_auc"))
  for (i in seq_len(nrow(population))) {
    kind <- population$kind[[i]]
    metric <- population$metric[[i]]
    label <- paste(kind, metric)
    dat <- auto_fit_metric_data(kind)
    result <- auto_fit_metric_run(dat, "y", c("x1", "x2", "x3"), models = "xgboost", eval_metric = metric,
                           cv_folds = 3, trials_per_model = 1, automatic_features = character(0),
                           feature_selection = "none", time_limit = 120, seed = 3)
    lb <- result$leaderboard
    expect_true(all(lb$status == "ok"), info = paste(label, paste(unique(lb$error), collapse = "; ")))
    expect_true(all(lb$metric == metric), info = label)
    expect_true(all(is.finite(lb$cv_score)), info = label)
    expect_equal(lb$rank, seq_len(nrow(lb)), info = label)
    expect_false(is.null(result$winner_recipe), info = label)
    expect_true(is.finite(result$winner$score), info = label)
    expect_true(AUTO_FIT_METRICS[[metric]]$column %in% names(result$winner$metrics), info = label)
    expect_equal(result$winner$metrics[[AUTO_FIT_METRICS[[metric]]$column]][[1]], result$winner$score, info = label)
    best <- if (result$metric$higher_is_better) max(lb$cv_score) else min(lb$cv_score)
    expect_equal(lb$cv_score[lb$rank == 1], best, info = label)
  }
})

test_that("auto is rmse, auc and macro_auc per target type", {
  resolved <- vapply(c("regression", "binary", "multiclass"), function(kind) {
    auto_fit_resolve_metric(auto_fit_metric_data(kind)$y, "auto")$name
  }, character(1))
  expect_identical(resolved, c(regression = "rmse", binary = "auc", multiclass = "macro_auc"))
})

test_that("a text target with two categories runs on the default metric with every model", {
  dat <- auto_fit_metric_data("binary")
  dat$y <- ifelse(dat$y, "yes", "no") # Text, so multiclass for Auto Fit, though it has two classes.
  result <- auto_fit_metric_run(dat, "y", c("x1", "x2", "x3"), cv_folds = 3, trials_per_model = 0,
                         automatic_features = character(0), feature_selection = "none", time_limit = 120, seed = 3)
  lb <- result$leaderboard
  expect_setequal(lb$model, AUTO_FIT_MODELS)
  expect_true(all(lb$status == "ok"), info = paste(unique(lb$error), collapse = "; "))
  expect_true(all(lb$metric == "macro_auc"))
  expect_true(all(is.finite(lb$cv_score)))
  expect_true(is.finite(result$winner$score))
})

test_that("early stopping of a multiclass target watches the log loss in every booster", {
  dat <- auto_fit_metric_data("multiclass", n = 400)
  dat$.row_id <- seq_len(nrow(dat))
  split <- list(method = "row_ids", test_row_ids = 1:80)
  params <- list(xgboost = list(nrounds = 1000, eta = 0.05), lightgbm = list(nrounds = 1000, learning_rate = 0.05),
                 catboost = list(iterations = 1000, learning_rate = 0.05))
  for (model_name in names(params)) {
    model_df <- suppressWarnings(auto_fit_call_model(dat, "y", c("x1", "x2", "x3"), model_name,
                                                     params[[model_name]], NULL, split, 1, nrow(dat)))
    log <- as.data.frame(model_df$model[[1]]$evaluation_log)
    column <- grep("^validation_.*(logloss|multiclass)", names(log), value = TRUE, ignore.case = TRUE)
    expect_length(column, 1)
    expect_false(any(grepl("error", names(log))), info = model_name)
    expect_lt(nrow(log), 1000) # Early stopping fired.
    expect_equal(auto_fit_model_rounds(model_df), which.min(log[[column]]), info = model_name)
  }
})

test_that("only a multiclass target sets the early-stopping metric, in the fits and in the recipe", {
  stopping_metric <- function(model_name, kind) {
    auto_fit_model_args(model_name, list(), NULL, NULL, 1, 100, target_type = kind)$eval_metric_multiclass
  }
  expect_identical(stopping_metric("xgboost", "multiclass"), "mlogloss")
  expect_identical(stopping_metric("lightgbm", "multiclass"), "multi_logloss")
  expect_identical(auto_fit_model_args("xgboost", list(eval_metric_multiclass = "merror"), NULL, NULL, 1, 100,
                                       target_type = "multiclass")$eval_metric_multiclass, "merror")
  expect_identical(auto_fit_model_args("lightgbm", list(eval_metric_multiclass = "multi_error"), NULL, NULL, 1, 100,
                                       target_type = "multiclass")$eval_metric_multiclass, "multi_error")
  for (model_name in c("catboost", "random_forest")) expect_null(stopping_metric(model_name, "multiclass"))
  for (kind in list("binary", "regression", NULL)) expect_null(stopping_metric("xgboost", kind))
  for (kind in c("multiclass", "binary")) {
    result <- auto_fit_metric_run(auto_fit_metric_data(kind), "y", c("x1", "x2", "x3"), models = "lightgbm", cv_folds = 3,
                           trials_per_model = 0, automatic_features = character(0), feature_selection = "none",
                           time_limit = 120, seed = 3)
    args <- jsonlite::fromJSON(auto_fit_recipe_args(result, 1), simplifyVector = FALSE)$args
    expect_identical(args$eval_metric_multiclass, if (kind == "multiclass") "multi_logloss" else NULL, info = kind)
    result$settings$target_type <- NULL # A result made before the target type was kept.
    old <- jsonlite::fromJSON(auto_fit_recipe_args(result, 1), simplifyVector = FALSE)$args
    expect_null(old$eval_metric_multiclass, info = kind)
  }
})

# ---- F1 of a fold that predicts no positive row (tam#41427 binary_f1_two_models) ----

# An evaluation row like rf_evaluation_training_and_test gives for a binary model.
fake_binary_evaluation <- function(f_score, precision, recall, n_true) {
  data.frame(auc = c(0.8, 0.7), f_score = c(0.5, f_score), accuracy_rate = c(0.9, 0.8),
             misclassification_rate = c(0.1, 0.2), precision = c(0.5, precision), recall = c(0.5, recall),
             n_true = c(10L, n_true), n_false = c(90L, 40L), n = c(100L, 40L + n_true),
             is_test_data = c(FALSE, TRUE))
}

test_that("F1 is 0, not undefined, when a fold predicts no positive row but has positive rows", {
  testthat::local_mocked_bindings(
    rf_evaluation_training_and_test = function(...) fake_binary_evaluation(NaN, NaN, 0, 6L),
    .package = "exploratory")
  ev <- auto_fit_test_evaluation(list(), auto_fit_resolve_metric(c(TRUE, FALSE), "f1"))
  expect_equal(ev$f_score, 0)
  expect_true(is.nan(ev$precision)) # Precision stays undefined: nothing was predicted positive.
})

test_that("F1 stays undefined for a fold with no positive rows at all", {
  testthat::local_mocked_bindings(
    rf_evaluation_training_and_test = function(...) fake_binary_evaluation(NaN, NaN, NaN, 0L),
    .package = "exploratory")
  ev <- auto_fit_test_evaluation(list(), auto_fit_resolve_metric(c(TRUE, FALSE), "f1"))
  expect_true(is.nan(ev$f_score))
})

# Run auto_fit_evaluate_candidate over folds whose evaluation rows are the given ones.
evaluate_candidate_over <- function(per_fold, metric) {
  fold <- 0L
  testthat::local_mocked_bindings(
    rf_evaluation_training_and_test = function(...) {
      fold <<- fold + 1L
      per_fold[[fold]]
    },
    auto_fit_fold_fit = function(data, fold_plan) list(data = data, split = list()),
    auto_fit_call_within_budget = function(...) list(timed_out = FALSE, model_df = tibble::tibble(model = list(list()))),
    auto_fit_model_rounds = function(...) NA_real_,
    .package = "exploratory", .env = parent.frame())
  run <- list(folds = as.list(seq_along(per_fold)), started = Sys.time(), time_limit = 100, cancel_callback = NULL,
              data = data.frame(), metric = metric, holdout_ids = integer(0), progress_callback = NULL)
  auto_fit_evaluate_candidate(run, "xgboost", list(), list(), 1, 1L, "baseline")
}

test_that("a fold that predicts no positive row counts as F1 0 in the candidate's mean and SD", {
  # Three folds: F1 0.4, an undefined F1 with positive rows (so 0), 0.3.
  out <- evaluate_candidate_over(list(
    fake_binary_evaluation(0.4, 0.5, 0.33, 6L), fake_binary_evaluation(NaN, NaN, 0, 6L),
    fake_binary_evaluation(0.3, 1, 0.17, 6L)), auto_fit_resolve_metric(c(TRUE, FALSE), "f1"))
  expect_equal(out$row$status, "ok")
  expect_equal(out$recipe$cv_scores, c(0.4, 0, 0.3))
  expect_equal(out$row$cv_score, mean(c(0.4, 0, 0.3)))
  expect_equal(out$row$cv_sd, stats::sd(c(0.4, 0, 0.3)))
})

test_that("the SD skips an undefined fold score just as the mean does", {
  # A fold with no positive row at all has no F1: the mean and the SD are over the other two.
  out <- evaluate_candidate_over(list(
    fake_binary_evaluation(0.4, 0.5, 0.33, 6L), fake_binary_evaluation(NaN, NaN, NaN, 0L),
    fake_binary_evaluation(0.3, 1, 0.17, 6L)), auto_fit_resolve_metric(c(TRUE, FALSE), "f1"))
  expect_equal(out$row$status, "ok")
  expect_equal(out$row$cv_score, mean(c(0.4, 0.3)))
  expect_equal(out$row$cv_sd, stats::sd(c(0.4, 0.3)))
})

test_that("an f1 run on rare positives ranks every candidate with a finite SD", {
  set.seed(9)
  n <- 200
  dat <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  dat$y <- seq_len(n) %% 17 == 0 # About 6% positives, no signal: a model predicts none at 0.5.
  result <- auto_fit_metric_run(dat, "y", c("x1", "x2"), models = "xgboost", eval_metric = "f1",
                         cv_folds = 3, trials_per_model = 1, automatic_features = character(0),
                         feature_selection = "none", time_limit = 120, seed = 2)
  lb <- result$leaderboard
  expect_true(all(lb$status == "ok"), info = paste(unique(lb$error), collapse = "; "))
  expect_true(all(is.finite(lb$cv_sd)))
  expect_true(all(lb$cv_score >= 0 & lb$cv_score <= 1))
})

test_that("the Test row of a multiclass xgboost evaluation has the Macro AUCs auto fit scores (tam#42052)", {
  set.seed(1)
  n <- 600
  x1 <- rnorm(n); x2 <- rnorm(n)
  z <- 0.8 * x1 - 0.6 * x2
  d <- tibble::tibble(cls = ifelse(z > 0.6, "B", ifelse(z < -0.8, "C", "A")), f1 = x1, f2 = x2)
  model_df <- suppressWarnings(d %>% exp_xgboost(cls, f1, f2, test_rate = 0.2, nrounds = 10))
  evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df, report_metrics = TRUE))
  test_row <- evaluation[evaluation$is_test_data %in% TRUE, ]
  test_prediction <- suppressWarnings(model_df %>% prediction(data = "test"))
  aucs <- auto_fit_macro_aucs(test_prediction$cls, test_prediction)
  expect_false(is.na(test_row$macro_roc_auc))
  expect_equal(test_row$macro_roc_auc, unname(aucs[["roc_auc"]]))
  expect_equal(test_row$macro_pr_auc, unname(aucs[["pr_auc"]]))
})

test_that("multiclass Test AUCs ignore test-only categorical rows", {
  set.seed(11)
  n <- 240
  x1 <- rnorm(n)
  x2 <- sample(c("a", "b"), n, replace = TRUE)
  x2[[1]] <- "test-only"
  y <- ifelse(x1 > 0.6, "B", ifelse(x1 < -0.6, "C", "A"))
  d <- tibble::tibble(
    y = y,
    x1 = x1,
    x2 = factor(x2, levels = c("a", "b", "test-only"))
  )

  model_df <- suppressWarnings(d %>% exp_xgboost(
    y, x1, x2, test_rate = 0.3, seed = 8, nrounds = 3
  ))
  evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df, report_metrics = TRUE))
  test_row <- evaluation[evaluation$is_test_data %in% TRUE, ]
  test_prediction <- suppressWarnings(model_df %>% prediction(data = "test"))
  probability_columns <- grep("^predicted_probability_", names(test_prediction), value = TRUE)
  valid_rows <- rowSums(!is.na(test_prediction[, probability_columns, drop = FALSE])) > 0L

  expect_gt(sum(!valid_rows), 0L)
  expect_false(is.na(test_row$macro_roc_auc))
  expect_false(is.na(test_row$macro_pr_auc))
})
