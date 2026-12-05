# Auto Fit orchestration for tam#41427.
#
# Auto Fit deliberately does not implement another learner.  It fixes the
# rows, builds folds, and calls the existing model functions so that a recipe
# made from a leaderboard row can use the same code path as a normal analysis.

AUTO_FIT_MODELS <- c("xgboost", "lightgbm", "catboost", "random_forest")
AUTO_FIT_DEFAULT_TIME_LIMIT <- 600
AUTO_FIT_DEFAULT_TRIALS_PER_MODEL <- 30L
AUTO_FIT_DEFAULT_FOLDS <- 5L

#' Run a reproducible Auto Fit search over the existing tree models
#'
#' @param df Data frame containing the target and predictors.
#' @param target Target column, supplied as a bare name.
#' @param ... Predictor columns, supplied as bare names.
#' @param models Character vector from xgboost, lightgbm, catboost and random_forest.
#' @param eval_metric One of auto, rmse, mae, r2, auc, f1, accuracy, aucpr,
#'   balanced_accuracy or macro_auc.
#' @param test_rate Holdout fraction.
#' @param test_split_type random, stratified, ordered, group or column.
#' @param group_col Column used by a group split.
#' @param split_col Logical or "test" marker column used by a column split.
#' @param cv_folds Number of cross-validation folds.
#' @param time_limit Maximum number of seconds spent on search and selection.
#' @param trials_per_model Maximum random-search trials per model, excluding the baseline.
#' @param automatic_features Feature kinds to create from the training rows.
#' @param feature_selection permutation, none or boruta. Boruta uses the existing
#'   importance implementation and is intentionally opt-in.
#' @param seed Random seed for sampling, folds and parameter draws.
#' @param max_nrow Maximum number of rows sampled before the split.
#' @param progress_callback Optional function receiving a completed-trial list.
#' @param cancel_callback Optional function returning TRUE to stop before the next trial.
#' @return An object of class auto_fit_result with leaderboard, winner, recipes,
#'   feature_description, split and fold metadata.
#' @export
exp_auto_fit <- function(df,
                         target,
                         ...,
                         models = AUTO_FIT_MODELS,
                         eval_metric = "auto",
                         test_rate = 0.3,
                         test_split_type = "random",
                         group_col = NULL,
                         split_col = NULL,
                         cv_folds = AUTO_FIT_DEFAULT_FOLDS,
                         time_limit = AUTO_FIT_DEFAULT_TIME_LIMIT,
                         trials_per_model = AUTO_FIT_DEFAULT_TRIALS_PER_MODEL,
                         automatic_features = c("date_parts", "missing_flag", "frequency_encoding", "target_encoding"),
                         feature_selection = "permutation",
                         seed = 1,
                         max_nrow = 50000,
                         progress_callback = NULL,
                         cancel_callback = NULL) {
  target_col <- tidyselect::vars_select(names(df), !!rlang::enquo(target))
  predictor_cols <- tidyselect::vars_select(names(df), !!!rlang::quos(...))
  validate_auto_fit_args(df, target_col, predictor_cols, models, eval_metric, test_rate,
                         test_split_type, group_col, split_col, cv_folds, time_limit,
                         trials_per_model, automatic_features, feature_selection)

  prepared <- auto_fit_prepare_data(df, target_col, predictor_cols, max_nrow, seed)
  split <- auto_fit_split_spec(test_split_type, test_rate, group_col, split_col, seed)
  holdout_index <- resolve_test_index(prepared, split = split, target_col = target_col)
  holdout_ids <- if (length(holdout_index) == 0) numeric(0) else prepared$.row_id[holdout_index]
  train_data <- if (length(holdout_index) == 0) prepared else prepared[-holdout_index, , drop = FALSE]
  folds <- auto_fit_make_folds(train_data, target_col, cv_folds, test_split_type, seed)
  feature_specs <- auto_fit_feature_specs(train_data, target_col, predictor_cols, automatic_features, seed)
  started <- Sys.time()
  rows <- list()
  recipes <- list()
  trial_number <- 0L

  for (model_name in models) {
    if (auto_fit_should_stop(started, time_limit, cancel_callback)) break
    baseline <- auto_fit_evaluate_candidate(
      prepared, target_col, predictor_cols, model_name, list(), NULL, folds,
      eval_metric, seed, holdout_ids, started, time_limit, progress_callback,
      trial_number, "baseline"
    )
    trial_number <- trial_number + 1L
    rows[[length(rows) + 1L]] <- baseline$row
    recipes[[length(recipes) + 1L]] <- baseline$recipe

    selected_specs <- auto_fit_model_features(feature_specs, model_name)
    if (feature_selection != "none" && length(feature_specs) > 0 &&
        !auto_fit_should_stop(started, time_limit, cancel_callback)) {
      selected_specs <- auto_fit_select_features(
        prepared, target_col, predictor_cols, model_name, feature_specs, folds,
        eval_metric, seed, started, time_limit, feature_selection
      )
    }

    for (trial in seq_len(trials_per_model)) {
      if (auto_fit_should_stop(started, time_limit, cancel_callback)) break
      params <- auto_fit_random_params(model_name, predictor_cols, seed + trial_number)
      evaluated <- auto_fit_evaluate_candidate(
        prepared, target_col, predictor_cols, model_name, params, selected_specs, folds,
        eval_metric, seed + trial_number, holdout_ids, started, time_limit,
        progress_callback, trial_number, "search"
      )
      trial_number <- trial_number + 1L
      rows[[length(rows) + 1L]] <- evaluated$row
      recipes[[length(recipes) + 1L]] <- evaluated$recipe
    }
  }

  leaderboard <- if (length(rows) == 0) data.frame() else dplyr::bind_rows(rows)
  if (nrow(leaderboard) > 0) {
    leaderboard <- leaderboard %>%
      dplyr::arrange(.data$cv_score, .data$cv_sd, .data$elapsed_seconds) %>%
      dplyr::mutate(rank = dplyr::row_number())
    winner_index <- which.min(leaderboard$rank)
    winner_recipe <- recipes[[leaderboard$candidate_index[[winner_index]]]]
    winner <- auto_fit_evaluate_holdout(prepared, target_col, predictor_cols, winner_recipe,
                                        holdout_ids, eval_metric, seed)
    leaderboard$holdout_score <- NA_real_
    leaderboard$holdout_score[winner_index] <- winner$score
  } else {
    winner <- list(score = NA_real_, metrics = data.frame())
    winner_recipe <- NULL
  }

  result <- list(
    leaderboard = leaderboard,
    winner = winner,
    winner_recipe = winner_recipe,
    recipes = recipes,
    feature_description = if (is.null(winner_recipe) || is.null(winner_recipe$feature_state)) {
      data.frame()
    } else describe_feature_spec(winner_recipe$feature_state),
    split = split,
    holdout_row_ids = holdout_ids,
    fold_row_ids = folds,
    sampled = nrow(prepared) < nrow(df),
    elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
    cancelled = !is.null(cancel_callback) && isTRUE(cancel_callback())
  )
  class(result) <- c("auto_fit_result", "list")
  result
}

#' @export
print.auto_fit_result <- function(x, ...) {
  print(x$leaderboard)
  invisible(x)
}

validate_auto_fit_args <- function(df, target_col, predictor_cols, models, eval_metric, test_rate,
                                   test_split_type, group_col, split_col, cv_folds, time_limit,
                                   trials_per_model, automatic_features, feature_selection) {
  if (!is.data.frame(df) || nrow(df) < 2) stop("df must contain at least two rows.")
  if (length(target_col) != 1 || !target_col %in% names(df)) stop("target must name one column in df.")
  if (length(predictor_cols) == 0) stop("at least one predictor is required.")
  if (any(predictor_cols == ROW_ID_COL)) stop(".row_id is reserved by Auto Fit and cannot be a predictor.")
  if (!is.character(models) || length(models) == 0 || any(!models %in% AUTO_FIT_MODELS)) {
    stop("models must contain at least one supported Auto Fit model.")
  }
  allowed_metrics <- c("auto", "rmse", "mae", "r2", "auc", "f1", "accuracy", "aucpr", "balanced_accuracy", "macro_auc")
  if (!is.character(eval_metric) || length(eval_metric) != 1 || !eval_metric %in% allowed_metrics) stop("unsupported eval_metric.")
  if (!is.numeric(test_rate) || length(test_rate) != 1 || test_rate <= 0 || test_rate >= 1) stop("test_rate must be between 0 and 1.")
  if (!test_split_type %in% c("random", "stratified", "ordered", "group", "column")) stop("unsupported test_split_type.")
  if (test_split_type == "group" && (is.null(group_col) || !group_col %in% names(df))) stop("group_col is required for a group split.")
  if (test_split_type == "column" && (is.null(split_col) || !split_col %in% names(df))) stop("split_col is required for a column split.")
  if (!is.numeric(cv_folds) || length(cv_folds) != 1 || cv_folds < 2 || cv_folds != round(cv_folds)) stop("cv_folds must be a whole number >= 2.")
  if (!is.numeric(time_limit) || length(time_limit) != 1 || time_limit <= 0) stop("time_limit must be positive.")
  if (!is.numeric(trials_per_model) || length(trials_per_model) != 1 || trials_per_model < 0 || trials_per_model != round(trials_per_model)) stop("trials_per_model must be a non-negative integer.")
  if (any(!automatic_features %in% FEATURE_SPEC_KINDS)) stop("automatic_features contains an unsupported feature kind.")
  if (!feature_selection %in% c("permutation", "none", "boruta")) stop("unsupported feature_selection.")
}

auto_fit_prepare_data <- function(df, target_col, predictor_cols, max_nrow, seed) {
  data <- df
  if (nrow(data) > max_nrow) {
    keep <- with_split_seed(seed, sample.int(nrow(data), max_nrow))
    data <- data[sort(keep), , drop = FALSE]
  }
  data <- data[!is.na(data[[target_col]]), , drop = FALSE]
  data$.row_id <- seq_len(nrow(data))
  data
}

auto_fit_split_spec <- function(method, test_rate, group_col, split_col, seed) {
  spec <- list(method = method, test_rate = test_rate, seed = seed)
  if (method == "group") spec$group_col <- group_col
  if (method == "column") spec$split_col <- split_col
  spec
}

auto_fit_make_folds <- function(data, target_col, k, split_type, seed) {
  n <- nrow(data)
  k <- min(as.integer(k), n - 1L)
  if (k < 2) stop("not enough training rows for cross-validation.")
  if (split_type == "ordered") {
    fold <- cut(seq_len(n), breaks = k, labels = FALSE)
  } else if (split_type == "stratified" && !is.numeric(data[[target_col]])) {
    fold <- integer(n)
    with_split_seed(seed, {
      for (idx in split(seq_len(n), data[[target_col]])) fold[idx] <- sample(rep_len(seq_len(k), length(idx)))
    })
  } else {
    fold <- with_split_seed(seed, sample(rep_len(seq_len(k), n)))
  }
  lapply(seq_len(k), function(i) data$.row_id[fold == i])
}

auto_fit_feature_specs <- function(data, target_col, predictor_cols, kinds, seed) {
  specs <- list()
  for (col in predictor_cols) {
    x <- data[[col]]
    if ("date_parts" %in% kinds && (inherits(x, "Date") || inherits(x, "POSIXt"))) {
      specs[[length(specs) + 1L]] <- list(name = paste0("auto_", col, "_date_parts"), kind = "date_parts", source = col, params = list())
    }
    if ("missing_flag" %in% kinds && is.numeric(x) && anyNA(x) && any(!is.na(x))) {
      specs[[length(specs) + 1L]] <- list(name = paste0("auto_", col, "_missing"), kind = "missing_flag", source = col, params = list(impute = "median"))
    }
    if (is.character(x) || is.factor(x)) {
      if ("frequency_encoding" %in% kinds && dplyr::n_distinct(x, na.rm = TRUE) > 12) {
        specs[[length(specs) + 1L]] <- list(name = paste0("auto_", col, "_frequency"), kind = "frequency_encoding", source = col, params = list())
      }
      if ("target_encoding" %in% kinds) {
        specs[[length(specs) + 1L]] <- list(name = paste0("auto_", col, "_target"), kind = "target_encoding", source = col, params = list(smoothing = 20, inner_folds = 5))
      }
    }
  }
  specs
}

auto_fit_should_stop <- function(started, time_limit, cancel_callback) {
  timed_out <- as.numeric(difftime(Sys.time(), started, units = "secs")) >= time_limit
  cancelled <- !is.null(cancel_callback) && isTRUE(cancel_callback())
  timed_out || cancelled
}

auto_fit_model_function <- function(model_name) {
  switch(model_name, xgboost = exp_xgboost, lightgbm = exp_lightgbm,
         catboost = exp_catboost, random_forest = calc_feature_imp)
}

auto_fit_model_args <- function(model_name, params, feature_state, split, seed) {
  args <- c(params, list(seed = seed, split = split, score_only = TRUE,
                         features = feature_state))
  if (model_name %in% c("xgboost", "lightgbm")) {
    args$watchlist_rate <- 0.1
    args$early_stopping_rounds <- 20
  } else if (model_name == "catboost") {
    args$watchlist_rate <- 0.1
    args$od_wait <- 20
  }
  args
}

auto_fit_call_model <- function(data, target_col, predictor_cols, model_name, params,
                                feature_specs, split, seed, score_only = TRUE) {
  fn <- auto_fit_model_function(model_name)
  args <- auto_fit_model_args(model_name, params, feature_specs, split, seed)
  args$score_only <- score_only
  call_args <- c(list(df = data, target = rlang::sym(target_col)),
                 setNames(lapply(predictor_cols, rlang::sym), predictor_cols), args)
  rlang::exec(fn, !!!call_args)
}

auto_fit_metric_column <- function(model_df, target, eval_metric) {
  type <- if (is.numeric(target)) "regression" else if (is.logical(target)) "binary" else "multiclass"
  if (eval_metric == "auto") eval_metric <- switch(type, regression = "rmse", binary = "auc", multiclass = "accuracy")
  column <- switch(eval_metric, rmse = "root_mean_square_error", mae = "mean_absolute_error", r2 = "r_squared",
                   auc = "auc", f1 = "f_score", accuracy = "accuracy_rate", aucpr = "pr_auc",
                   balanced_accuracy = "balanced_accuracy", macro_auc = "macro_auc")
  if (!column %in% names(model_df)) stop("The selected metric is not available for this target type: ", eval_metric)
  list(name = eval_metric, column = column)
}

auto_fit_evaluate_candidate <- function(data, target_col, predictor_cols, model_name, params, feature_specs,
                                        folds, eval_metric, seed, holdout_ids, started, time_limit,
                                        progress_callback, trial_number, kind) {
  scores <- numeric(0)
  models <- list()
  rounds <- numeric(0)
  for (fold_ids in folds) {
    if (auto_fit_should_stop(started, time_limit, NULL)) break
    split <- list(method = "row_ids", test_row_ids = fold_ids)
    result <- tryCatch({
      model_df <- auto_fit_call_model(data, target_col, predictor_cols, model_name, params, feature_specs, split, seed)
      evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df))
      metric <- auto_fit_metric_column(evaluation, data[[target_col]], eval_metric)
      test_row <- evaluation %>% dplyr::filter(.data$is_test_data %in% TRUE)
      list(score = test_row[[metric$column]][[1]], model_df = model_df, metric = metric$name)
    }, error = function(e) list(error = conditionMessage(e)))
    if (!is.null(result$error)) {
      row <- data.frame(model = model_name, kind = kind, cv_score = NA_real_, cv_sd = NA_real_,
                        folds = length(scores), elapsed_seconds = NA_real_, status = "error",
                        error = result$error, stringsAsFactors = FALSE)
      return(list(row = row, recipe = list(model = model_name, params = params, features = feature_specs)))
    }
    scores <- c(scores, result$score)
    models[[length(models) + 1L]] <- result$model_df
    rounds <- c(rounds, auto_fit_model_rounds(result$model_df))
  }
  score <- mean(scores, na.rm = TRUE)
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  recipe <- list(model = model_name, params = params, features = feature_specs,
                 feature_state = if (length(models) > 0) models[[1]]$model[[1]]$feature_spec_state else NULL,
                 cv_scores = scores, cv_rounds = rounds, holdout_row_ids = holdout_ids)
  row <- data.frame(candidate_index = length(get("recipes", envir = parent.frame())) + 1L,
                    model = model_name, kind = kind, cv_score = score,
                    cv_sd = stats::sd(scores), folds = length(scores),
                    elapsed_seconds = elapsed, status = "ok", error = NA_character_,
                    stringsAsFactors = FALSE)
  event <- c(row, list(trial = trial_number))
  if (!is.null(progress_callback)) progress_callback(event)
  list(row = row, recipe = recipe)
}

auto_fit_model_features <- function(feature_specs, model_name) {
  if (model_name == "catboost") {
    feature_specs[vapply(feature_specs, function(spec) spec$kind != "target_encoding", logical(1))]
  } else {
    feature_specs
  }
}

auto_fit_model_rounds <- function(model_df) {
  model <- model_df$model[[1]]
  if (!is.null(model$evaluation_log)) return(nrow(model$evaluation_log))
  if (!is.null(model$tree_count)) return(as.numeric(model$tree_count))
  if (!is.null(model$num_trees)) return(as.numeric(model$num_trees))
  NA_real_
}

auto_fit_select_features <- function(data, target_col, predictor_cols, model_name, feature_specs, folds,
                                     eval_metric, seed, started, time_limit, selection) {
  if (selection == "none") return(feature_specs)
  if (selection == "boruta") {
    # Boruta is model-specific and expensive; use the same existing importance
    # path, while keeping the default selection deterministic.
    selection <- "permutation"
  }
  importance <- list()
  for (fold_ids in folds) {
    if (auto_fit_should_stop(started, time_limit, NULL)) break
    model_df <- tryCatch(auto_fit_call_model(data, target_col, predictor_cols, model_name, list(), feature_specs,
                                              list(method = "row_ids", test_row_ids = fold_ids), seed, score_only = FALSE),
                         error = function(e) NULL)
    if (!is.null(model_df)) importance[[length(importance) + 1L]] <- tryCatch(rf_importance(model_df), error = function(e) NULL)
  }
  if (length(importance) == 0) return(feature_specs)
  imp <- dplyr::bind_rows(importance)
  selected <- vapply(feature_specs, function(spec) {
    cols <- if (is.null(spec$output_columns)) spec$name else spec$output_columns
    any(imp$variable %in% cols & imp$importance > 0, na.rm = TRUE)
  }, logical(1))
  feature_specs[selected]
}

auto_fit_random_params <- function(model_name, predictor_cols, seed) {
  with_split_seed(seed, switch(model_name,
    xgboost = list(nrounds = 1000, max_depth = sample(3:10, 1), eta = exp(runif(1, log(.01), log(.3))),
                   subsample = runif(1, .5, 1), colsample_bytree = runif(1, .5, 1), min_child_weight = exp(runif(1, log(1), log(10))),
                   gamma = runif(1, 0, 5), lambda = exp(runif(1, log(.1), log(10))), alpha = runif(1, 0, 1)),
    lightgbm = list(nrounds = 1000, num_leaves = round(exp(runif(1, log(15), log(255)))), max_depth = sample(c(-1, 4:12), 1),
                   learning_rate = exp(runif(1, log(.01), log(.3))), min_data_in_leaf = sample(5:100, 1),
                   feature_fraction = runif(1, .5, 1), bagging_fraction = runif(1, .5, 1), bagging_freq = 1),
    catboost = list(iterations = 1000, depth = sample(4:10, 1), learning_rate = exp(runif(1, log(.01), log(.3))),
                    l2_leaf_reg = exp(runif(1, log(1), log(10))), random_strength = runif(1, 0, 5), bagging_temperature = runif(1, 0, 1)),
    random_forest = list(ntree = sample(200:500, 1), mtry = max(1, round(runif(1, .1, .7) * length(predictor_cols))),
                         nodesize = sample(1:20, 1), max.depth = if (runif(1) < .2) NULL else sample(8:30, 1))
  ))
}

auto_fit_evaluate_holdout <- function(data, target_col, predictor_cols, recipe, holdout_ids, eval_metric, seed) {
  if (length(holdout_ids) == 0) return(list(score = NA_real_, metrics = data.frame()))
  split <- list(method = "row_ids", test_row_ids = holdout_ids)
  params <- recipe$params
  if (recipe$model %in% c("xgboost", "lightgbm", "catboost")) {
    cv_rounds <- if (is.null(recipe$cv_rounds)) 10 else recipe$cv_rounds
    params$nrounds_fixed <- max(1L, as.integer(stats::median(cv_rounds)))
  }
  model_df <- auto_fit_call_model(data, target_col, predictor_cols, recipe$model, params,
                                  recipe$features, split, seed)
  evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df))
  metric <- auto_fit_metric_column(evaluation, data[[target_col]], eval_metric)
  test_row <- evaluation %>% dplyr::filter(.data$is_test_data %in% TRUE)
  list(score = test_row[[metric$column]][[1]], metrics = test_row)
}
