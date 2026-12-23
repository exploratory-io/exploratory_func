# Auto Fit orchestration for tam#41427.
#
# Auto Fit deliberately does not implement another learner.  It fixes the
# rows, builds folds, and calls the existing model functions so that a recipe
# made from a leaderboard row can use the same code path as a normal analysis.

AUTO_FIT_MODELS <- c("xgboost", "lightgbm", "catboost", "random_forest")
AUTO_FIT_DEFAULT_TIME_LIMIT <- 600
AUTO_FIT_DEFAULT_TRIALS_PER_MODEL <- 30L
AUTO_FIT_DEFAULT_FOLDS <- 5L
# Frequency and target encoding are made only for categorical columns with more distinct
# values than this: the existing predictor_n, which lumps the rest into "Other" (PRD 9.2).
AUTO_FIT_ENCODING_MIN_DISTINCT <- 12L
# Patience of early stopping inside each CV fold (PRD 8.3).
AUTO_FIT_EARLY_STOPPING_ROUNDS <- 20L
# "The default settings" of each model (PRD 11.2, design C12): what a new analytics of that model sends
# from tam (CommandGeneratorBase.js: nrounds or iterations 200, eta or learning_rate 0.1; Random Forest
# sends none, so its R formals apply). The baseline, the first search trial and feature selection use
# them, so "improvement over the default settings" is measured against the analytics a user would make.
AUTO_FIT_MODEL_DEFAULTS <- list(
  xgboost = list(nrounds = 200, eta = 0.1),
  lightgbm = list(nrounds = 200, learning_rate = 0.1),
  catboost = list(iterations = 200, learning_rate = 0.1),
  random_forest = list()
)

# The single source of truth for eval_metric: the rf_evaluation_training_and_test column
# it reads, the target types it applies to (PRD 7) and which way is better (PRD 8.4).
# report = TRUE: the column only exists when the evaluation is asked for report_metrics (mae,
# pr_auc, balanced_accuracy); macro_auc is added by auto_fit_test_evaluation itself, since the
# package computes a multiclass macro AUC for no learner Auto Fit uses.
AUTO_FIT_METRICS <- list(
  rmse = list(column = "root_mean_square_error", target_types = "regression", higher_is_better = FALSE),
  mae = list(column = "mean_absolute_error", target_types = "regression", higher_is_better = FALSE, report = TRUE),
  r2 = list(column = "r_squared", target_types = "regression", higher_is_better = TRUE),
  auc = list(column = "auc", target_types = "binary", higher_is_better = TRUE),
  f1 = list(column = "f_score", target_types = "binary", higher_is_better = TRUE),
  accuracy = list(column = "accuracy_rate", target_types = c("binary", "multiclass"), higher_is_better = TRUE),
  aucpr = list(column = "pr_auc", target_types = "binary", higher_is_better = TRUE, report = TRUE),
  balanced_accuracy = list(column = "balanced_accuracy", target_types = "binary", higher_is_better = TRUE, report = TRUE),
  macro_auc = list(column = "macro_auc", target_types = "multiclass", higher_is_better = TRUE, report = TRUE)
)
# What a report_metrics evaluation adds to the default columns (renames aside): auto_fit_test_evaluation
# drops all of them but the run's own column, so every run's cv_metrics has the same columns.
AUTO_FIT_REPORT_ONLY_COLUMNS <- c("mean_absolute_error", "mean_error", "pr_auc", "average_precision",
                                  "balanced_accuracy", "specificity", "macro_roc_auc", "macro_pr_auc")
# The report_metrics evaluation names these differently from the default one; the default name is kept.
AUTO_FIT_REPORT_RENAMES <- c(roc_auc = "auc")
# Multiclass is macro AUC, not accuracy: like the binary AUC it ranks by the predicted probabilities, and
# a candidate that only predicts the largest class scores 0.5 instead of that class's share.
AUTO_FIT_DEFAULT_METRICS <- c(regression = "rmse", binary = "auc", multiclass = "macro_auc")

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
#' @param order_col Optional for an ordered split: a date, date-time or number column without NA. The
#'   holdout is the last test_rate of the rows by it, and the CV folds train on earlier rows by it. It may
#'   also be a predictor. NULL keeps the row order.
#' @param cv_folds Number of cross-validation folds.
#' @param time_limit Maximum number of seconds spent on search and selection.
#' @param trials_per_model Maximum search trials per model, excluding the baseline. The first
#'   uses the default settings with the selected features; the rest draw random settings.
#' @param automatic_features Feature kinds to create from the training rows.
#' @param feature_selection permutation or none. boruta is not supported yet and is rejected.
#' @param seed Random seed for sampling, folds and parameter draws.
#' @param max_nrow Maximum number of rows sampled before the split.
#' @param progress_callback Optional function receiving a completed-trial list.
#' @param cancel_callback Optional function returning TRUE to stop before the next fold.
#'   The candidate it cuts short is incomplete.
#' @param phase_callback Optional function receiving list(phase, model) when feature
#'   selection ("feature_selection") or the winner's holdout evaluation ("holdout") starts.
#'   Before the first trial it receives phase "plan" (model NA) with a plan element:
#'   list(models, trials_per_model, cv_folds, n_tasks, concurrency).
#' @param parallel_trials How many candidates to try at once, a whole number >= 1 (tam#41680). 1 runs
#'   them one at a time in this R process. 2 or more runs them in that many callr worker processes
#'   (callr in Suggests); when they cannot be used the run goes on one at a time and
#'   settings$parallel_fallback_reason says why. settings$parallel_trials is the number actually used.
#' @param threads NULL, or the total number of threads for the search fits, a whole number >= 1. Each
#'   trial gets threads / (candidates at once), at least 1: ranger's num.threads (through the option
#'   exploratory.num.threads), CatBoost's thread_count, XGBoost's nthread and LightGBM's num_threads.
#'   The winner's holdout fit does not get it. NULL keeps each library's own default when one
#'   candidate runs at a time, and uses every available core when several do.
#' @return An object of class auto_fit_result with end_reason ("trials_done", "time_limit" or "stopped"), leaderboard, winner, recipes,
#'   metric (name and higher_is_better), feature_description, split and fold metadata,
#'   and max_nrow and seed (the data preparation a recipe replays, see auto_fit_recipe_args).
#'   Leaderboard status is ok, error or incomplete (cut off by the time limit); only ok
#'   rows get a rank, and there is no winner when no row is ok. incomplete_reason says why an
#'   incomplete row stopped: "time_limit", "budget_cap" (the iteration or tree cap that keeps a
#'   fit within the time left) or "stopped"; NA on the other rows.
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
                         order_col = NULL,
                         cv_folds = AUTO_FIT_DEFAULT_FOLDS,
                         time_limit = AUTO_FIT_DEFAULT_TIME_LIMIT,
                         trials_per_model = AUTO_FIT_DEFAULT_TRIALS_PER_MODEL,
                         automatic_features = c("date_parts", "missing_flag", "frequency_encoding", "target_encoding"),
                         feature_selection = "permutation",
                         seed = 1,
                         max_nrow = 50000,
                         progress_callback = NULL,
                         cancel_callback = NULL,
                         phase_callback = NULL,
                         parallel_trials = 1,
                         threads = NULL) {
  target_col <- tidyselect::vars_select(names(df), !!rlang::enquo(target))
  predictor_cols <- tidyselect::vars_select(names(df), !!!rlang::quos(...))
  validate_auto_fit_args(df, target_col, predictor_cols, models, eval_metric, test_rate,
                         test_split_type, group_col, split_col, cv_folds, time_limit,
                         trials_per_model, automatic_features, feature_selection, order_col,
                         parallel_trials, threads)
  metric <- auto_fit_resolve_metric(df[[target_col]], eval_metric)
  # PRD 17: a model whose package cannot be loaded is left out of the run and named in the checks.
  unavailable_models <- models[!vapply(models, auto_fit_model_available, logical(1))]
  models <- setdiff(models, unavailable_models)
  if (length(models) == 0) {
    stop("None of the selected models can run: the package of ",
         paste(vapply(unavailable_models, function(m) AUTO_FIT_MODEL_LABELS[[m]], character(1)), collapse = ", "),
         " could not be loaded. Reinstall the package, or select another model.")
  }

  prepared <- auto_fit_prepare_data(df, !!rlang::sym(target_col), max_nrow = max_nrow, seed = seed)
  split <- auto_fit_split_spec(test_split_type, test_rate, group_col, split_col, seed, order_col)
  holdout_index <- resolve_test_index(prepared, split = split, target_col = target_col)
  holdout_ids <- if (length(holdout_index) == 0) numeric(0) else prepared$.row_id[holdout_index]
  # Every fit before the winner's holdout evaluation (CV, feature selection, the target
  # encoding and early stopping inside them) sees only these rows (AC3).
  train_data <- if (length(holdout_index) == 0) prepared else prepared[-holdout_index, , drop = FALSE]
  folds <- auto_fit_make_folds(train_data, target_col, cv_folds, split, seed)
  feature_specs <- auto_fit_feature_specs(train_data, target_col, predictor_cols, automatic_features, seed)
  started <- Sys.time()
  run <- list(data = train_data, target_col = target_col, predictor_cols = predictor_cols,
              feature_specs = feature_specs,
              max_nrow = max_nrow, folds = folds, metric = metric, holdout_ids = holdout_ids, started = started,
              time_limit = time_limit, progress_callback = progress_callback,
              cancel_callback = cancel_callback, phase_callback = phase_callback,
              speed = new.env(), # Measured fit speeds (model -> speed), for the caps in auto_fit_call_within_budget.
              threads_per_trial = NULL) # Set by auto_fit_run_plan once it knows how many candidates run at once.

  # Models take turns (PRD 11.1): step 0 is every model's baseline, then one search trial per
  # model per step, so a short time limit still reaches every model (auto_fit_plan).
  plan <- auto_fit_plan(models, trials_per_model, seed, feature_specs, feature_selection)
  announce_plan <- function(concurrency) {
    auto_fit_announce_phase(run, "plan", NA_character_,
                            plan = list(models = models, trials_per_model = trials_per_model,
                                        cv_folds = length(folds), n_tasks = nrow(plan),
                                        concurrency = concurrency))
  }
  # One at a time here, or in worker processes (R/auto_fit_parallel.R); they are closed when it returns.
  dispatched <- auto_fit_run_plan(run, plan, parallel_trials, threads, announce_plan)
  rows <- dispatched$rows
  recipes <- dispatched$recipes
  # In model order: parallel selections finish in any order.
  selection <- dispatched$selection
  if (length(selection) > 0) selection <- selection[intersect(models, names(selection))]
  setup_end_seconds <- dispatched$setup_end_seconds
  end_reason <- dispatched$end_reason

  # A fit the limit or a Stop cut short ends the run too, even when it was the last trial.
  if (is.null(end_reason) && any(vapply(rows, function(row) identical(row$status, "incomplete"), logical(1)))) {
    end_reason <- auto_fit_end_reason(cancel_callback)
  }
  if (is.null(end_reason)) end_reason <- "trials_done"
  leaderboard <- if (length(rows) == 0) data.frame() else auto_fit_rank_leaderboard(dplyr::bind_rows(rows), metric$higher_is_better)
  winner <- list(score = NA_real_, metrics = data.frame(), model_metrics = data.frame())
  winner_recipe <- NULL
  winner_index <- which(leaderboard$rank %in% 1L)
  if (length(winner_index) == 1) {
    winner_recipe <- recipes[[leaderboard$candidate_index[[winner_index]]]]
    auto_fit_announce_phase(run, "holdout", winner_recipe$model)
    # Trained on prepared minus the holdout, evaluated once on the holdout (D13).
    winner <- auto_fit_evaluate_holdout(prepared, target_col, predictor_cols, winner_recipe,
                                        holdout_ids, metric, max_nrow)
  }
  settings <- list(target = unname(target_col), target_type = auto_fit_target_type(prepared[[target_col]]), predictors = unname(predictor_cols), models = models,
                   metric = metric$name, test_rate = test_rate, test_split_type = test_split_type,
                   unavailable_models = unavailable_models,
                   group_col = group_col, split_col = split_col, order_col = order_col, cv_folds = length(folds),
                   time_limit = time_limit, trials_per_model = trials_per_model,
                   automatic_features = automatic_features, feature_selection = feature_selection,
                   seed = seed, max_nrow = max_nrow, rows_total = nrow(df), rows_used = nrow(prepared),
                   rows_missing_target = min(nrow(df), max_nrow) - nrow(prepared), # Rows left after sampling that had no target.
                   rows_with_missing_numeric = auto_fit_rows_with_missing_numeric(train_data, predictor_cols),
                   date_predictors = auto_fit_date_predictors(df, predictor_cols),
                   datetime_predictors = auto_fit_datetime_predictors(df, predictor_cols),
                   # Every fit names date parts with the short rule (R/date_part_names.R); recipes replay it.
                   date_part_names = DATE_PART_NAMES_SHORT,
                   parallel_trials = dispatched$concurrency, parallel_trials_requested = parallel_trials,
                   threads_per_trial = if (is.null(dispatched$threads_per_trial)) NA_integer_ else dispatched$threads_per_trial,
                   parallel_fallback_reason = dispatched$fallback_reason)
  if (nrow(leaderboard) > 0) {
    leaderboard$holdout_score <- NA_real_
    leaderboard$holdout_score[winner_index] <- winner$score
  }

  result <- list(
    leaderboard = leaderboard,
    winner = winner,
    winner_recipe = winner_recipe,
    recipes = recipes,
    metric = list(name = metric$name, higher_is_better = metric$higher_is_better),
    feature_description = if (is.null(winner_recipe) || is.null(winner_recipe$feature_state)) {
      data.frame()
    } else describe_feature_spec(winner_recipe$feature_state),
    split = split,
    max_nrow = max_nrow, # With seed, the auto_fit_prepare_data call a recipe replays (auto_fit_recipe_args).
    seed = seed,
    holdout_row_ids = holdout_ids,
    fold_row_ids = lapply(folds, `[[`, "test_row_ids"),
    sampled = auto_fit_is_sampled(df, max_nrow), # Rows dropped for a missing target are not sampling (tam#41427 F3).
    elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
    cancelled = !is.null(cancel_callback) && isTRUE(cancel_callback()),
    setup_end_seconds = setup_end_seconds,
    end_reason = end_reason, # "trials_done", "time_limit" or "stopped" (the user's stop signal).
    # What tidy_auto_fit reads besides the above (tam#41427 R-8).
    settings = settings,
    selection = selection,
    target_counts = auto_fit_target_counts(prepared, target_col, holdout_ids),
    target_statistics = auto_fit_target_statistics(prepared, target_col, holdout_ids)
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
                                   trials_per_model, automatic_features, feature_selection, order_col = NULL,
                                   parallel_trials = 1, threads = NULL) {
  if (!is.data.frame(df) || nrow(df) < 2) stop("df must contain at least two rows.")
  if (length(target_col) != 1 || !target_col %in% names(df)) stop("target must name one column in df.")
  if (!(is.numeric(df[[target_col]]) || is.logical(df[[target_col]]) || is.character(df[[target_col]]) || is.factor(df[[target_col]]))) {
    stop("target must be a numeric, logical, character or factor column, not a Date or datetime.")
  }
  values <- unique(df[[target_col]][!is.na(df[[target_col]])])
  if (length(values) < 2) {
    # PRD 17: refuse to run, with the reason and the fix. Every candidate would fail otherwise.
    stop("The target column ", target_col, " has ",
         if (length(values) == 0) "no value" else paste0("only one value (", format(values[[1]]), ")"),
         " in the rows where it is not missing, so there is nothing to predict. ",
         "Choose a target with at least two values, or check a filter that leaves only one.")
  }
  if (length(predictor_cols) == 0) stop("at least one predictor is required.")
  if (any(predictor_cols == ROW_ID_COL)) stop(".row_id is reserved by Auto Fit and cannot be a predictor.")
  if (!is.character(models) || length(models) == 0 || any(!models %in% AUTO_FIT_MODELS)) {
    stop("models must contain at least one supported Auto Fit model.")
  }
  if (!is.character(eval_metric) || length(eval_metric) != 1 || !eval_metric %in% c("auto", names(AUTO_FIT_METRICS))) stop("unsupported eval_metric.")
  if (!is.numeric(test_rate) || length(test_rate) != 1 || test_rate <= 0 || test_rate >= 1) stop("test_rate must be between 0 and 1.")
  if (!test_split_type %in% c("random", "stratified", "ordered", "group", "column")) stop("unsupported test_split_type.")
  if (test_split_type == "group" && (is.null(group_col) || !group_col %in% names(df))) stop("group_col is required for a group split.")
  if (test_split_type == "column" && (is.null(split_col) || !split_col %in% names(df))) stop("split_col is required for a column split.")
  if (!is.null(order_col)) {
    if (test_split_type != "ordered") stop("order_col is only for the ordered split.")
    if (!is.character(order_col) || length(order_col) != 1 || !order_col %in% names(df)) stop("order_col must name one column in df.")
    target_known <- !is.na(df[[target_col]]) # Rows without a target are removed before the split.
    check_order_values(df[[order_col]][target_known], order_col)
  }
  if (!is.numeric(cv_folds) || length(cv_folds) != 1 || cv_folds < 2 || cv_folds != base::round(cv_folds)) stop("cv_folds must be a whole number >= 2.")
  if (!is.numeric(time_limit) || length(time_limit) != 1 || time_limit <= 0) stop("time_limit must be positive.")
  if (!is.numeric(trials_per_model) || length(trials_per_model) != 1 || trials_per_model < 0 || trials_per_model != base::round(trials_per_model)) stop("trials_per_model must be a non-negative integer.")
  if (any(!automatic_features %in% FEATURE_SPEC_KINDS)) stop("automatic_features contains an unsupported feature kind.")
  if (identical(feature_selection, "boruta")) {
    stop("feature_selection = \"boruta\" is not supported by Auto Fit yet. Use \"permutation\" or \"none\".")
  }
  if (!feature_selection %in% c("permutation", "none")) stop("unsupported feature_selection.")
  if (!is_whole_count(parallel_trials)) stop("parallel_trials must be a whole number >= 1.")
  validate_thread_count(threads, "threads")
}

#' The threads each trial gets: the total split over the candidates run at once, at least 1.
#' @param threads NULL or the total thread count (exp_auto_fit's threads).
#' @param concurrency How many candidates run at once.
#' @return An integer, or NULL to leave each library's default.
#' @noRd
auto_fit_threads_per_trial <- function(threads, concurrency) {
  if (is.null(threads)) return(NULL)
  max(1L, as.integer(base::floor(threads / concurrency)))
}

#' The predictors that are Date or POSIXct columns (the date column check of tidy_auto_fit).
#' @param df The data frame passed to exp_auto_fit.
#' @param predictor_cols The predictor column names.
#' @return A character vector, empty when no predictor is a date.
#' @noRd
auto_fit_date_predictors <- function(df, predictor_cols) {
  is_date <- vapply(predictor_cols, function(col) inherits(df[[col]], c("Date", "POSIXct")), logical(1))
  unname(predictor_cols[is_date])
}

#' The predictors that are date-time (POSIXct) columns: their date parts include the hour.
#' @noRd
auto_fit_datetime_predictors <- function(df, predictor_cols) {
  is_datetime <- vapply(predictor_cols, function(col) inherits(df[[col]], "POSIXct"), logical(1))
  unname(predictor_cols[is_datetime])
}

# The package each model needs.
AUTO_FIT_MODEL_PACKAGES <- c(xgboost = "xgboost", lightgbm = "lightgbm", catboost = "catboost",
                             random_forest = "ranger")

#' Whether a model's package can be loaded (PRD 17). A function of its own, so tests can stand in for it.
#' @noRd
auto_fit_model_available <- function(model_name) {
  requireNamespace(AUTO_FIT_MODEL_PACKAGES[[model_name]], quietly = TRUE)
}

#' Regression, binary (logical, as the models treat it) or multiclass.
#' @noRd
auto_fit_target_type <- function(target) {
  if (is.numeric(target)) "regression" else if (is.logical(target)) "binary" else "multiclass"
}

#' Resolve eval_metric ("auto" included) for the target, failing when it does not apply.
#' @return list(name, column, higher_is_better).
#' @noRd
auto_fit_resolve_metric <- function(target, eval_metric) {
  type <- auto_fit_target_type(target)
  name <- if (eval_metric == "auto") AUTO_FIT_DEFAULT_METRICS[[type]] else eval_metric
  def <- AUTO_FIT_METRICS[[name]]
  if (!type %in% def$target_types) {
    allowed <- names(AUTO_FIT_METRICS)[vapply(AUTO_FIT_METRICS, function(m) type %in% m$target_types, logical(1))]
    stop("eval_metric \"", name, "\" does not apply to a ", type, " target. Use one of: ",
         paste(allowed, collapse = ", "), ".")
  }
  list(name = name, column = def$column, higher_is_better = def$higher_is_better)
}

#' Sort the leaderboard and number the ok rows (PRD 8.4): the better mean cv_score
#' first, ties to the smaller cv_sd, then the shorter training time (elapsed_seconds), then the
#' earlier candidate. The time differs between two runs of the same seed, so two candidates that
#' tie on score and SD can swap ranks between runs (the user chose the PRD rule, 2026-12-10).
#' error and incomplete rows follow in candidate order and get no rank.
#' @noRd
auto_fit_rank_leaderboard <- function(leaderboard, higher_is_better) {
  ok <- leaderboard$status == "ok"
  ranked_key <- function(x) ifelse(ok, x, 0)
  direction <- if (higher_is_better) -1 else 1
  ord <- order(!ok, ranked_key(direction * leaderboard$cv_score), ranked_key(leaderboard$cv_sd),
               ranked_key(leaderboard$elapsed_seconds), leaderboard$candidate_index)
  ranked <- leaderboard[ord, , drop = FALSE]
  rownames(ranked) <- NULL
  ranked$rank <- ifelse(ranked$status == "ok", cumsum(ranked$status == "ok"), NA_integer_)
  ranked
}

auto_fit_split_spec <- function(method, test_rate, group_col, split_col, seed, order_col = NULL) {
  spec <- list(method = method, test_rate = test_rate, seed = seed)
  if (method == "group") spec$group_col <- group_col
  if (method == "column") spec$split_col <- split_col
  if (method == "ordered" && !is.null(order_col)) spec$order_col <- order_col
  spec
}

#' The CV fold plan on the training rows (PRD 8.2). Each fold is
#' list(train_row_ids, test_row_ids). A group split keeps every group on one side of
#' each fold; an ordered split trains on the rows before each validation block, in row order or by
#' split$order_col (ties keep the row order). The
#' holdout rows are not in data, so they are never in a fold.
#' @param split The split spec from auto_fit_split_spec (method, group_col).
#' @noRd
auto_fit_make_folds <- function(data, target_col, k, split, seed) {
  n <- nrow(data)
  ids <- data$.row_id
  k <- as.integer(k)
  if (n < k) {
    # PRD 17: refuse to run, with the reason and the fix, instead of lowering the fold count silently.
    stop("There are ", n, " training rows, fewer than the ", k, " cross-validation folds. ",
         "Use fewer folds or a lower test rate, or use data with more rows.")
  }
  if (split$method == "ordered") {
    # k + 1 blocks in split order; fold i trains on blocks 1..i and validates block i + 1.
    if (n <= k) {
      stop("Ordered cross-validation with ", k, " folds needs more than ", n, " training rows. ",
           "Use fewer folds or a lower test rate, or use data with more rows.")
    }
    block <- integer(n)
    block[split_row_order(n, if (is.null(split$order_col)) NULL else data[[split$order_col]])] <-
      cut(seq_len(n), breaks = k + 1L, labels = FALSE)
    return(lapply(seq_len(k), function(i) list(train_row_ids = ids[block <= i], test_row_ids = ids[block == i + 1L])))
  }
  if (split$method == "group") {
    group <- match(data[[split$group_col]], unique(data[[split$group_col]])) # NA is a group of its own.
    n_groups <- max(group)
    if (n_groups < 2) stop("a group split needs at least 2 groups in the training rows for cross-validation.")
    k <- min(k, n_groups)
    fold <- with_split_seed(seed, sample(rep_len(seq_len(k), n_groups)))[group]
  } else if (split$method == "stratified") {
    # Each class, or for a numeric target each of the quantile bins the holdout is stratified by, is spread
    # over the folds (PRD 8.2).
    target <- data[[target_col]]
    strata <- if (is.numeric(target)) stratum_ids_for_sampling(target) else target
    fold <- integer(n)
    with_split_seed(seed, {
      for (idx in split(seq_len(n), strata)) fold[idx] <- sample(rep_len(seq_len(k), length(idx)))
    })
  } else {
    fold <- with_split_seed(seed, sample(rep_len(seq_len(k), n)))
  }
  lapply(seq_len(k), function(i) list(train_row_ids = ids[fold != i], test_row_ids = ids[fold == i]))
}

#' The data and split of one CV fit: only the fold's training and validation rows.
#' @noRd
auto_fit_fold_fit <- function(data, fold) {
  list(data = data[data$.row_id %in% c(fold$train_row_ids, fold$test_row_ids), , drop = FALSE],
       split = list(method = "row_ids", test_row_ids = fold$test_row_ids))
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
    if ((is.character(x) || is.factor(x)) && dplyr::n_distinct(x, na.rm = TRUE) > AUTO_FIT_ENCODING_MIN_DISTINCT) {
      if ("frequency_encoding" %in% kinds) {
        specs[[length(specs) + 1L]] <- list(name = paste0("auto_", col, "_frequency"), kind = "frequency_encoding", source = col, params = list())
      }
      if ("target_encoding" %in% kinds) {
        specs[[length(specs) + 1L]] <- list(name = paste0("auto_", col, "_target"), kind = "target_encoding", source = col, params = list(smoothing = 20, inner_folds = 5))
      }
    }
  }
  specs
}

#' Why the run stops now: the user's stop signal ("stopped", which wins when both hold) or the
#' time limit ("time_limit"). Called only after auto_fit_should_stop() said TRUE.
#' @noRd
auto_fit_end_reason <- function(cancel_callback) {
  if (!is.null(cancel_callback) && isTRUE(cancel_callback())) "stopped" else "time_limit"
}

# Why a leaderboard row is incomplete: it was running when the time limit was reached (or the parent
# killed its worker after the grace), the iteration or tree cap that keeps a fit within the time left
# stopped it, or it was running when the user stopped the run (tam#41680 Phase 0 A).
AUTO_FIT_INCOMPLETE_REASONS <- c("time_limit", "budget_cap", "stopped")

auto_fit_should_stop <- function(started, time_limit, cancel_callback) {
  timed_out <- as.numeric(difftime(Sys.time(), started, units = "secs")) >= time_limit
  cancelled <- !is.null(cancel_callback) && isTRUE(cancel_callback())
  timed_out || cancelled
}

#' The ordered task list of a run (tam#41680), in the order the models take turns (PRD 11.1).
#'
#' Step 0 is every model's baseline; each later step is one search trial per model. A model's
#' feature selection comes right before its step-1 search trial, unless selection is off or the
#' model has no candidate feature. Candidates are numbered in plan order; a baseline uses `seed`,
#' a search trial `seed + candidate_index - 1`. A select task has no candidate number and uses `seed`.
#' A model's search trials depend on its select task: they use the features it keeps.
#' @param models The models that run, in turn order.
#' @param trials_per_model Search steps after the baselines.
#' @param seed The run's seed.
#' @param feature_specs Every automatic feature candidate (auto_fit_feature_specs).
#' @param feature_selection "permutation" or "none".
#' @return data.frame(kind ("baseline", "select" or "search"), model, step, candidate_index, seed,
#'   depends_on (the row of the model's select task, NA when none)), one row per task.
#' @noRd
auto_fit_plan <- function(models, trials_per_model, seed, feature_specs, feature_selection) {
  kind <- character(0)
  model <- character(0)
  step_of <- integer(0)
  candidate_index <- integer(0)
  task_seed <- numeric(0)
  depends_on <- integer(0)
  select_row <- list() # Model -> the row of its select task.
  add_task <- function(task_kind, model_name, step, index, s) {
    kind <<- c(kind, task_kind)
    model <<- c(model, model_name)
    step_of <<- c(step_of, step)
    candidate_index <<- c(candidate_index, index)
    task_seed <<- c(task_seed, s)
    depends_on <<- c(depends_on, if (task_kind == "search" && !is.null(select_row[[model_name]])) select_row[[model_name]] else NA_integer_)
  }
  trial_number <- 0L
  for (step in seq(0L, trials_per_model)) {
    for (model_name in models) {
      if (step == 1L && feature_selection != "none" &&
          length(auto_fit_model_features(feature_specs, model_name)) > 0) {
        add_task("select", model_name, step, NA_integer_, seed)
        select_row[[model_name]] <- length(kind)
      }
      add_task(if (step == 0L) "baseline" else "search", model_name, step, trial_number + 1L,
               if (step == 0L) seed else seed + trial_number)
      trial_number <- trial_number + 1L
    }
  }
  data.frame(kind = kind, model = model, step = step_of, candidate_index = candidate_index, seed = task_seed,
             depends_on = depends_on, stringsAsFactors = FALSE)
}

#' The settings of a candidate task, decided when it is handed out (they can depend on selection).
#'
#' The baseline uses the default settings. The first search trial is the default settings with the
#' selected features (PRD 11.2); without a selected feature that would repeat the baseline, so it
#' draws settings like the later trials do.
#' @param task One baseline or search row of auto_fit_plan, as a list.
#' @param selected Model -> its selected feature specs.
#' @param predictor_cols The predictor column names (mtry's range).
#' @noRd
auto_fit_task_params <- function(task, selected, predictor_cols) {
  if (task$step == 0L || (task$step == 1L && length(selected[[task$model]]) > 0)) {
    return(AUTO_FIT_MODEL_DEFAULTS[[task$model]])
  }
  auto_fit_random_params(task$model, predictor_cols, task$seed)
}

#' Run one task in this R process: the executor of a run with concurrency 1.
#' @param run The run context built in exp_auto_fit.
#' @param job list(task, specs) for a select task; list(task, params, specs, best_cv_score) for a candidate.
#' @return list(selected) for a select task (the kept specs with their selection attributes);
#'   list(row, recipe) from auto_fit_evaluate_candidate for a candidate.
#' @noRd
auto_fit_inprocess_executor <- function(run, job) {
  task <- job$task
  if (task$kind == "select") {
    return(list(selected = auto_fit_select_features(run, task$model, job$specs, task$seed)))
  }
  auto_fit_evaluate_candidate(run, task$model, job$params, job$specs, task$seed,
                              task$candidate_index, task$kind, job$best_cv_score)
}

#' The empty state of a dispatch: nothing ran yet, every task of the plan is pending.
#' @param plan The task list from auto_fit_plan.
#' @return list(rows, recipes, selected, selection, setup_end_seconds, pending, not_started): rows and
#'   recipes by candidate number, selected (model -> its kept feature specs), selection (model -> what
#'   selection saw, for tidy_auto_fit), when the baselines and selections ended, the plan rows not handed
#'   out yet, and the plan rows the start gate left out (auto_fit_candidate_may_start).
#' @noRd
auto_fit_dispatch_state <- function(plan) {
  list(rows = list(), recipes = list(), selected = list(), selection = list(), setup_end_seconds = NA_real_,
       pending = seq_len(nrow(plan)), not_started = integer(0))
}

#' Seconds a candidate of a model is expected to take: the mean elapsed_seconds of its ok rows so far.
#' @param rows The leaderboard rows so far (the dispatch state's rows, with gaps).
#' @return A number, or NA when the model has no ok candidate yet.
#' @noRd
auto_fit_expected_candidate_seconds <- function(rows, model_name) {
  seconds <- unlist(lapply(rows, function(row) {
    if (!is.null(row) && identical(row$model, model_name) && identical(row$status, "ok")) row$elapsed_seconds
  }))
  if (length(seconds) == 0) NA_real_ else mean(seconds)
}

#' The start gate of both dispatchers (tam#41680 Phase 0 A): a search trial starts only when the time
#' left covers its model's expected candidate time. One started with seconds left could not finish
#' its folds and only added an incomplete row (in a parallel run, every worker freed near the limit
#' did). Baselines, select tasks and a model without an ok candidate yet keep the stop check alone.
#' @param rows The leaderboard rows so far.
#' @param task One row of the plan, as a list.
#' @param left Seconds left of the budget (auto_fit_seconds_left).
#' @noRd
auto_fit_candidate_may_start <- function(rows, task, left) {
  if (task$kind != "search") return(TRUE)
  expected <- auto_fit_expected_candidate_seconds(rows, task$model)
  is.na(expected) || left >= expected
}

#' How a dispatch ended when no stop signal ended it: by the time limit when the start gate left a
#' task out (or "stopped" when the user stopped the run meanwhile), otherwise NULL.
#' @noRd
auto_fit_gate_end_reason <- function(run, state, end_reason) {
  if (is.null(end_reason) && length(state$not_started) > 0) auto_fit_end_reason(run$cancel_callback) else end_reason
}

#' The job of a candidate task, built when it is handed out: its settings (which can depend on the
#' model's selection) and the best CV score so far. A model without a select task keeps every
#' candidate feature; that is recorded on its first search trial.
#' @param run The run context built in exp_auto_fit.
#' @param state The dispatch state (auto_fit_dispatch_state).
#' @param task One baseline or search row of the plan, as a list.
#' @return list(job, state).
#' @noRd
auto_fit_candidate_job <- function(run, state, task) {
  if (task$step == 1L && is.null(state$selection[[task$model]])) {
    # No selection for this model (selection off, or no candidate feature): it keeps every candidate.
    candidates <- auto_fit_model_features(run$feature_specs, task$model)
    state$selection[[task$model]] <- list(candidates = candidates, kept = vapply(candidates, function(s) s$name, character(1)),
                                          importance = NULL, output_columns = list())
    state$selected[[task$model]] <- candidates
  }
  job <- list(task = task, params = auto_fit_task_params(task, state$selected, run$predictor_cols),
              specs = if (task$step == 0L) NULL else state$selected[[task$model]],
              best_cv_score = auto_fit_best_cv_score(state$rows, run$metric))
  list(job = job, state = state)
}

#' Store a model's selected features and what its selection saw.
#' @param kept The specs auto_fit_select_features kept, with its fold_importance and output_columns attributes.
#' @noRd
auto_fit_store_selection <- function(run, state, model_name, kept) {
  candidates <- auto_fit_model_features(run$feature_specs, model_name)
  fold_importance <- attr(kept, "fold_importance")
  output_columns <- attr(kept, "output_columns")
  attributes(kept) <- NULL
  state$selection[[model_name]] <- list(candidates = candidates, kept = vapply(kept, function(s) s$name, character(1)),
                                        importance = fold_importance, output_columns = output_columns)
  state$selected[[model_name]] <- kept
  state
}

#' Run the plan's tasks in order through an executor until they end, the time limit passes or the
#' user stops the run (tam#41680).
#'
#' Before each task the stop signals are checked, and a search trial whose model's expected time no
#' longer fits is left out (auto_fit_candidate_may_start). A select task stores the model's selected
#' features and what selection saw; a model without one keeps all its candidate features when it
#' reaches its first search trial. Each candidate's row and recipe go to its candidate number.
#' @param run The run context built in exp_auto_fit (run$feature_specs: every feature candidate).
#' @param plan The task list from auto_fit_plan.
#' @param executor function(run, job), e.g. auto_fit_inprocess_executor.
#' @param state Where to start: the empty state, or what a parallel dispatch left when it fell back
#'   to running the rest here (auto_fit_dispatch_state).
#' @return list(rows, recipes, selection, setup_end_seconds, end_reason); end_reason is NULL when no
#'   stop signal ended the dispatch.
#' @noRd
auto_fit_dispatch <- function(run, plan, executor, state = auto_fit_dispatch_state(plan)) {
  # When the baselines and the feature selection ended (seconds from the start), for the history chart's
  # first segment (PRD 12.1). Selection runs on each model's first search turn, so it is the later of the two.
  end_reason <- NULL # How the run ended, saved in the result (auto_fit_end_reason).
  elapsed_now <- function() as.numeric(difftime(Sys.time(), run$started, units = "secs"))
  in_baselines <- is.na(state$setup_end_seconds) && all(plan$step[setdiff(seq_len(nrow(plan)), state$pending)] == 0L)
  for (i in state$pending) {
    task <- as.list(plan[i, , drop = FALSE])
    if (in_baselines && task$step > 0L) {
      state$setup_end_seconds <- elapsed_now()
      in_baselines <- FALSE
    }
    if (auto_fit_should_stop(run$started, run$time_limit, run$cancel_callback)) {
      end_reason <- auto_fit_end_reason(run$cancel_callback)
      break
    }
    if (!auto_fit_candidate_may_start(state$rows, task, auto_fit_seconds_left(run))) {
      state$not_started <- c(state$not_started, i)
      next
    }
    if (task$kind == "select") {
      candidates <- auto_fit_model_features(run$feature_specs, task$model)
      kept <- executor(run, list(task = task, specs = candidates))$selected
      state$setup_end_seconds <- elapsed_now()
      state <- auto_fit_store_selection(run, state, task$model, kept)
      next
    }
    built <- auto_fit_candidate_job(run, state, task)
    state <- built$state
    evaluated <- executor(run, built$job)
    state$rows[[task$candidate_index]] <- evaluated$row
    state$recipes[[task$candidate_index]] <- evaluated$recipe
  }
  if (in_baselines) state$setup_end_seconds <- elapsed_now()
  list(rows = state$rows, recipes = state$recipes, selection = state$selection,
       setup_end_seconds = state$setup_end_seconds, end_reason = auto_fit_gate_end_reason(run, state, end_reason))
}

auto_fit_model_function <- function(model_name) {
  switch(model_name, xgboost = exp_xgboost, lightgbm = exp_lightgbm,
         catboost = exp_catboost, random_forest = calc_feature_imp)
}

# The metric early stopping watches for a multiclass target. The formal defaults of exp_xgboost and
# exp_lightgbm are the misclassification rate, which stays flat while the predicted probabilities still
# improve, so 20 rounds of patience could end the training after a tree or two. exp_catboost's default,
# MultiClass, is already the log loss.
AUTO_FIT_MULTICLASS_STOPPING_METRICS <- c(xgboost = "mlogloss", lightgbm = "multi_logloss")

# Each booster's own thread count argument (exp_catboost, exp_xgboost, exp_lightgbm). ranger takes its
# thread count from the option exploratory.num.threads instead (exploratory_num_threads).
AUTO_FIT_THREAD_ARGS <- c(xgboost = "nthread", lightgbm = "num_threads", catboost = "thread_count")

#' The arguments of one model fit.
#' @param threads NULL, or the thread count of a search fit (run$threads_per_trial). NULL leaves the
#'   library's default. Random Forest's goes through the option instead (auto_fit_call_model).
#' @param target_type NULL, or the auto_fit_target_type of the target: only a multiclass one sets the early-stopping metric.
#' @noRd
auto_fit_model_args <- function(model_name, params, feature_state, split, seed, max_nrow, threads = NULL, target_type = NULL) {
  if (is.list(split)) split[[DATE_PART_NAMES_SPLIT_FIELD]] <- DATE_PART_NAMES_SHORT # Short date part names (tam#41427).
  # max_nrow: Auto Fit's own, which the data was already sampled to. The model's default
  # (50000) would sample the prepared rows again.
  args <- c(params, list(seed = seed, split = split, score_only = TRUE,
                         features = feature_state, max_nrow = max_nrow))
  if (model_name %in% c("xgboost", "lightgbm")) {
    args$watchlist_rate <- 0.1
    args$early_stopping_rounds <- AUTO_FIT_EARLY_STOPPING_ROUNDS
  } else if (model_name == "catboost") {
    args$watchlist_rate <- 0.1
    args$od_wait <- AUTO_FIT_EARLY_STOPPING_ROUNDS
  }
  if (identical(target_type, "multiclass") && model_name %in% names(AUTO_FIT_MULTICLASS_STOPPING_METRICS) &&
      is.null(args$eval_metric_multiclass)) {
    args$eval_metric_multiclass <- AUTO_FIT_MULTICLASS_STOPPING_METRICS[[model_name]]
  }
  if (!is.null(threads) && model_name %in% names(AUTO_FIT_THREAD_ARGS)) {
    args[[AUTO_FIT_THREAD_ARGS[[model_name]]]] <- threads
  }
  args
}

auto_fit_call_model <- function(data, target_col, predictor_cols, model_name, params,
                                feature_specs, split, seed, max_nrow, score_only = TRUE, threads = NULL) {
  fn <- auto_fit_model_function(model_name)
  args <- auto_fit_model_args(model_name, params, feature_specs, split, seed, max_nrow, threads = threads,
                              target_type = auto_fit_target_type(data[[target_col]]))
  if (!is.null(threads) && model_name == "random_forest") {
    # calc_feature_imp reads ranger's thread count from this option (exploratory_num_threads).
    old_options <- options(exploratory.num.threads = threads)
    on.exit(options(old_options), add = TRUE)
  }
  args$score_only <- score_only
  # Predictors go unnamed into `...`: a name would bind a column such as "iterations" to that formal.
  call_args <- c(list(df = data, target = rlang::sym(target_col)),
                 lapply(predictor_cols, rlang::sym), args)
  rlang::exec(fn, !!!call_args)
}

#' Seconds left of the search budget (PRD 7: time_limit counts from run$started).
#' @noRd
auto_fit_seconds_left <- function(run) {
  run$time_limit - as.numeric(difftime(Sys.time(), run$started, units = "secs"))
}

#' auto_fit_call_model, stopped when the search budget runs out during the fit (RG4, AC8).
#'
#' setTimeLimit interrupts R code and the native loops that check for interrupts: xgboost
#' and LightGBM between rounds. CatBoost's native fit never checks, so its iterations are
#' capped to what the remaining budget allows at the speed of the run's earlier CatBoost
#' fits. ranger does not safely unwind from an elapsed limit on all supported platforms,
#' so its tree count is capped using the measured speed of the baseline fit instead.
#' A fit that the limit stopped or a cap cut short is timed out, so its candidate becomes
#' incomplete. setTimeLimit replaces any elapsed limit the caller set; it is cleared on exit.
#' Only a search or baseline fit (score_only) sets the speed the caps use: a feature selection fit
#' also computes permutation importance inside the timed call, which made Random Forest look 13
#' times slower per tree and cut the next search fit (tam#41680 Phase 0 A).
#' @return list(model_df, timed_out, reason): reason is NA for a fit that finished, otherwise
#'   "time_limit" (the clock ran out) or "budget_cap" (the iteration or tree cap stopped it).
#'   Errors other than the time limit propagate.
#' @noRd
auto_fit_call_within_budget <- function(run, model_name, params, feature_specs, split, seed, score_only = TRUE) {
  cut_short <- function(reason) list(model_df = NULL, timed_out = TRUE, reason = reason)
  left <- auto_fit_seconds_left(run)
  if (left <= 0) return(cut_short("time_limit"))
  requested <- if (model_name == "random_forest") {
    if (is.null(params$ntree)) 200 else params$ntree
  } else NULL
  cap <- if (model_name == "catboost") auto_fit_catboost_iteration_cap(run, params, left) else NULL
  if (model_name == "random_forest") {
    cap <- auto_fit_random_forest_tree_cap(run, params, left)
  }
  if (model_name == "catboost" && !is.null(cap)) params$iterations <- cap
  if (model_name == "random_forest" && !is.null(cap)) params$ntree <- cap
  fit_started <- Sys.time()
  model_df <- tryCatch({
    # ranger can segfault while unwinding a native fit interrupted by setTimeLimit().
    # Its tree cap above provides the same budget guarantee without interrupting C++.
    if (model_name != "random_forest") {
      setTimeLimit(elapsed = left, transient = TRUE)
      on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
    }
    auto_fit_call_model(run$data, run$target_col, run$predictor_cols, model_name, params,
                        feature_specs, split, seed, run$max_nrow, score_only = score_only,
                        threads = run$threads_per_trial)
  }, error = function(e) {
    # The limit's message is translated, so the clock remains the primary signal.
    # Native learners can raise the elapsed-time error just before the R clock reaches
    # zero. Treat that known native timeout as a timed-out fit as well; otherwise the
    # expected budget interruption escapes as a candidate error and fails R Unit Test.
    timed_out_error <- grepl("elapsed time limit|time limit", conditionMessage(e), ignore.case = TRUE)
    if (timed_out_error || auto_fit_seconds_left(run) <= 0) NULL else stop(e)
  })
  # A model function can catch the limit's error itself and return; the clock still tells.
  if (is.null(model_df) || auto_fit_seconds_left(run) <= 0) return(cut_short("time_limit"))
  if (model_name == "catboost") {
    trained <- auto_fit_catboost_trained_iterations(model_df, params)
    seconds <- as.numeric(difftime(Sys.time(), fit_started, units = "secs"))
    if (score_only) {
      by_depth <- if (is.null(run$speed$catboost)) numeric(0) else run$speed$catboost$by_depth
      by_depth[[as.character(auto_fit_catboost_depth(params))]] <- seconds / max(1, trained)
      run$speed$catboost <- list(by_depth = by_depth)
    }
    # Training ran to the cap instead of stopping early: the budget cut it short.
    if (!is.null(cap) && trained >= cap) return(cut_short("budget_cap"))
  }
  if (model_name == "random_forest") {
    trained <- model_df$model[[1]]$num.trees
    seconds <- as.numeric(difftime(Sys.time(), fit_started, units = "secs"))
    if (score_only) run$speed$random_forest <- list(seconds_per_tree = seconds / max(1, trained))
    if (!is.null(cap) && trained >= cap && cap < requested) return(cut_short("budget_cap"))
  }
  list(model_df = model_df, timed_out = FALSE, reason = NA_character_)
}

AUTO_FIT_CATBOOST_DEFAULT_ITERATIONS <- 100 # exp_catboost's formal default, for a fit given no iterations.
AUTO_FIT_CATBOOST_DEFAULT_DEPTH <- 6 # exp_catboost's default.

auto_fit_catboost_depth <- function(params) {
  if (is.null(params$depth)) AUTO_FIT_CATBOOST_DEFAULT_DEPTH else params$depth
}

# Seconds per CatBoost iteration grow about 1.43x per depth level (tam#41680 Phase 0 A: medians at depth
# 4 to 10; individual fits 1.45 to 1.62 per level). An unmeasured depth is priced from the nearest
# measured one: 1.5x per level deeper (median-unbiased; a CatBoost fit cannot be interrupted, so the
# cap is what keeps it inside the limit), and 1/1.3 per level shallower (the real ratio was about 1.45,
# so the discount stays on the slow side). The old 2x per level priced a fit 3 levels deeper 2.3x
# too slow and cut fits that would have finished.
AUTO_FIT_CATBOOST_DEEPER_FACTOR <- 1.5
AUTO_FIT_CATBOOST_SHALLOWER_FACTOR <- 1.3

#' Seconds per iteration of a CatBoost fit at `depth`, from the run's speeds by depth, or NULL when
#' no CatBoost fit has been timed. Two measured depths equally near give the higher estimate.
#' @param speed run$speed$catboost: list(by_depth = named numeric, depth -> seconds per iteration).
#' @noRd
auto_fit_catboost_seconds_per_iteration <- function(speed, depth) {
  by_depth <- if (is.null(speed)) numeric(0) else speed$by_depth
  if (length(by_depth) == 0) return(NULL)
  gap <- depth - as.numeric(names(by_depth))
  estimates <- ifelse(gap >= 0, by_depth * AUTO_FIT_CATBOOST_DEEPER_FACTOR^gap,
                      by_depth / AUTO_FIT_CATBOOST_SHALLOWER_FACTOR^(-gap))
  max(estimates[abs(gap) == min(abs(gap))])
}

#' The iteration count that fits in `left` seconds, or NULL when the requested count fits
#' or no CatBoost fit has been timed yet.
#' @noRd
auto_fit_catboost_iteration_cap <- function(run, params, left) {
  per_iteration <- auto_fit_catboost_seconds_per_iteration(run$speed$catboost, auto_fit_catboost_depth(params))
  if (is.null(per_iteration)) return(NULL)
  requested <- if (is.null(params$iterations)) AUTO_FIT_CATBOOST_DEFAULT_ITERATIONS else params$iterations
  cap <- floor(left / per_iteration)
  if (cap >= requested) NULL else max(1L, as.integer(cap))
}

# Margin of the Random Forest tree cap over the measured seconds per tree. That speed already includes
# model setup and prediction (the whole fit over its trees); x2 cut a fit needing 10.6 s with 17.6 s
# left at an accurately measured speed (tam#41680 Phase 0 A).
AUTO_FIT_RANDOM_FOREST_CAP_SAFETY_FACTOR <- 1.25

#' The tree count that fits in `left` seconds, or NULL when no baseline speed is known
#' or the requested count fits. A safety factor leaves room for variation between fits.
#' @noRd
auto_fit_random_forest_tree_cap <- function(run, params, left) {
  speed <- run$speed$random_forest
  if (is.null(speed) || !is.finite(speed$seconds_per_tree) || speed$seconds_per_tree <= 0) {
    return(NULL)
  }
  requested <- if (is.null(params$ntree)) 200 else params$ntree
  cap <- floor(left / (speed$seconds_per_tree * AUTO_FIT_RANDOM_FOREST_CAP_SAFETY_FACTOR))
  if (cap >= requested) NULL else max(1L, as.integer(cap))
}

#' Iterations CatBoost trained: the best iteration plus the early-stopping patience, or all
#' of them when it never stopped early.
#' @noRd
auto_fit_catboost_trained_iterations <- function(model_df, params) {
  requested <- if (is.null(params$iterations)) AUTO_FIT_CATBOOST_DEFAULT_ITERATIONS else params$iterations
  best <- auto_fit_model_rounds(model_df)
  if (is.na(best)) return(requested)
  min(requested, best + AUTO_FIT_EARLY_STOPPING_ROUNDS)
}

#' The test-row evaluation of a fitted model (one row of rf_evaluation_training_and_test).
#'
#' mean_absolute_error, pr_auc and balanced_accuracy only exist when the evaluation is asked for
#' report_metrics, which also calls the AUC column roc_auc; the run's metric is taken from that
#' evaluation and the rest of the report columns are dropped, so a run of any metric has the
#' default columns plus its own. An F1 that is undefined only because no row was predicted
#' positive is 0 (see auto_fit_fill_undefined_f1).
#' @noRd
auto_fit_test_evaluation <- function(model_df, metric) {
  needs_report <- isTRUE(AUTO_FIT_METRICS[[metric$name]]$report)
  evaluation <- suppressWarnings(rf_evaluation_training_and_test(model_df, report_metrics = needs_report))
  evaluation <- evaluation %>% dplyr::filter(.data$is_test_data %in% TRUE)
  if (needs_report) {
    for (report_name in names(AUTO_FIT_REPORT_RENAMES)) {
      if (report_name %in% names(evaluation)) names(evaluation)[names(evaluation) == report_name] <- AUTO_FIT_REPORT_RENAMES[[report_name]]
    }
    if (metric$name == "macro_auc" && nrow(evaluation) > 0) {
      test_prediction <- model_df %>% prediction(data = "test")
      target <- test_prediction[[model_df$model[[1]]$orig_target_col]]
      evaluation$macro_auc <- auto_fit_macro_auc(target, test_prediction)
    }
    evaluation <- evaluation[, !names(evaluation) %in% setdiff(AUTO_FIT_REPORT_ONLY_COLUMNS, metric$column), drop = FALSE]
  }
  if (!metric$column %in% names(evaluation)) stop("The selected metric is not available for this target type: ", metric$name)
  auto_fit_fill_undefined_f1(evaluation)
}

#' The winner's Model Metrics table: the Training and the Test row of the evaluation, as the model
#' analytics (exp_xgboost, exp_lightgbm, exp_catboost) show it in their Model Metrics table
#' (tam#41427).
#'
#' The columns are those of rf_evaluation_training_and_test(pretty.name = TRUE, report_metrics = TRUE)
#' in the order of the templates' preprocessor (tam's dtree_reorder_evaluation_metrics, then the
#' Average Precision column dropped); Data Type is "Training" or "Test". The numbers are not rounded.
#' An evaluation that fails leaves the table empty, as the winner's score does not depend on it.
#' The evaluation leaves the Test row's Macro ROC AUC and Macro PR AUC NA for these models (it has
#' no per-class test probability for them), so they are scored from the test prediction, as the
#' run's macro_auc metric is (auto_fit_macro_aucs); the Test row then agrees with the winner's score.
#' @param model_df The winner refit on every non-holdout row.
#' @noRd
auto_fit_model_metrics <- function(model_df) {
  evaluation <- tryCatch(
    suppressWarnings(rf_evaluation_training_and_test(model_df, pretty.name = TRUE, report_metrics = TRUE)),
    error = function(e) NULL)
  if (is.null(evaluation) || nrow(evaluation) == 0 || !"Data Type" %in% names(evaluation)) return(data.frame())
  evaluation <- as.data.frame(evaluation, stringsAsFactors = FALSE)
  test <- evaluation[["Data Type"]] %in% "Test"
  macro_cols <- c(roc_auc = "Macro ROC AUC", pr_auc = "Macro PR AUC")
  if (any(test) && all(macro_cols %in% names(evaluation)) && anyNA(evaluation[test, macro_cols])) {
    aucs <- tryCatch({
      test_prediction <- model_df %>% prediction(data = "test")
      auto_fit_macro_aucs(test_prediction[[model_df$model[[1]]$orig_target_col]], test_prediction)
    }, error = function(e) NULL)
    if (!is.null(aucs)) {
      for (key in names(macro_cols)) {
        missing <- test & is.na(evaluation[[macro_cols[[key]]]])
        evaluation[[macro_cols[[key]]]][missing] <- aucs[[key]]
      }
    }
  }
  auto_fit_order_model_metrics(evaluation)
}

#' The Model Metrics columns in the model analytics' order: Average Precision dropped, Balanced
#' Accuracy right after PR AUC, F1 Score right after Misclass. Rate (when both exist).
#' @noRd
auto_fit_order_model_metrics <- function(evaluation) {
  cols <- setdiff(names(evaluation), "Average Precision")
  if (all(c("Balanced Accuracy", "PR AUC") %in% cols)) {
    cols <- append(cols[cols != "Balanced Accuracy"], "Balanced Accuracy", after = match("PR AUC", cols[cols != "Balanced Accuracy"]))
  }
  if (all(c("F1 Score", "Misclass. Rate") %in% cols)) {
    cols <- append(cols[cols != "F1 Score"], "F1 Score", after = match("Misclass. Rate", cols[cols != "F1 Score"]))
  }
  evaluation[, cols, drop = FALSE]
}

#' The F1 of a fold whose model predicted no positive row is 0, not undefined.
#'
#' The evaluation gives NaN (0 / 0) there, and a mean over the folds that skips the NaN fold
#' overstates the model and leaves the SD undefined. F1 stays undefined when the fold has no
#' positive row at all (recall is undefined too).
#' @noRd
#' @param f_col,n_col The F1 and positive-row-count columns: raw names, or the Model Metrics names.
auto_fit_fill_undefined_f1 <- function(evaluation, f_col = "f_score", n_col = "n_true") {
  if (!all(c(f_col, n_col) %in% names(evaluation))) return(evaluation)
  n_true <- evaluation[[n_col]]
  undefined <- is.na(evaluation[[f_col]]) & n_true %in% seq_len(max(n_true, 0L, na.rm = TRUE))
  evaluation[[f_col]][undefined] <- 0
  evaluation
}

#' Macro AUC: the mean of the one-vs-rest ROC AUC of every class, the unweighted mean the
#' Decision Tree report calls Macro ROC AUC (multiclass_auc_by_class). A class with no test
#' row, or only that class, has no AUC and is left out of the mean.
#' @param target The test rows' actual classes.
#' @param test_prediction prediction(data = "test"): one predicted_probability_<class> column per class.
#' @noRd
auto_fit_macro_auc <- function(target, test_prediction) {
  auto_fit_macro_aucs(target, test_prediction)[["roc_auc"]]
}

#' Macro ROC AUC and Macro PR AUC of the test rows: c(roc_auc, pr_auc), the unweighted means over
#' the classes of multiclass_auc_by_class (see auto_fit_macro_auc). NA when there is no per-class
#' probability.
#' @noRd
auto_fit_macro_aucs <- function(target, test_prediction) {
  none <- c(roc_auc = NA_real_, pr_auc = NA_real_)
  prefix <- "predicted_probability_"
  columns <- grep(paste0("^", prefix), names(test_prediction), value = TRUE)
  columns <- columns[columns != "predicted_probability"]
  if (length(columns) == 0) return(none)
  probabilities <- as.matrix(test_prediction[, columns, drop = FALSE])
  colnames(probabilities) <- substring(columns, nchar(prefix) + 1L)
  by_class <- multiclass_auc_by_class(target, probabilities)
  if (nrow(by_class) == 0) return(none)
  c(roc_auc = mean(by_class$roc_auc, na.rm = TRUE), pr_auc = mean(by_class$pr_auc, na.rm = TRUE))
}

#' Cross-validate one candidate on run$data (the training rows only).
#' status is "error" when a fold fails, "incomplete" when the time limit cut the folds
#' short, "ok" otherwise; elapsed_seconds is the candidate's own time.
#' @param run The run context built in exp_auto_fit.
#' @param candidate_index Position of this candidate in the recipes list.
#' @param best_cv_score The best CV score of the earlier "ok" candidates (NA when none): a candidate
#'   not worse than it could still win, so its folds also get the report's metrics.
#' @return list(row = one leaderboard row, recipe).
#' @noRd
auto_fit_evaluate_candidate <- function(run, model_name, params, feature_specs, seed, candidate_index, kind,
                                        best_cv_score = NA_real_) {
  candidate_started <- Sys.time()
  scores <- numeric(0)
  rounds <- numeric(0)
  fold_metrics <- list() # Each fold's test evaluation row (the score's evaluation).
  fold_models <- list() # Each fold's model, until the candidate's score says whether it could win.
  feature_state <- NULL
  error <- NA_character_
  incomplete_reason <- NA_character_ # Why the folds stopped early (auto_fit_candidate_result).
  for (fold_plan in run$folds) {
    if (auto_fit_should_stop(run$started, run$time_limit, run$cancel_callback)) {
      incomplete_reason <- auto_fit_end_reason(run$cancel_callback)
      break
    }
    fit <- auto_fit_fold_fit(run$data, fold_plan)
    fold <- tryCatch({
      fit_run <- run
      fit_run$data <- fit$data
      budget_fit <- auto_fit_call_within_budget(fit_run, model_name, params, feature_specs, fit$split, seed)
      if (budget_fit$timed_out) list(timed_out = TRUE, reason = budget_fit$reason) else {
        model_df <- budget_fit$model_df
        evaluation <- auto_fit_test_evaluation(model_df, run$metric)
        list(score = evaluation[[run$metric$column]][[1]], evaluation = evaluation, model_df = model_df)
      }
    }, error = function(e) list(error = conditionMessage(e)))
    if (isTRUE(fold$timed_out)) {
      incomplete_reason <- fold$reason
      break
    }
    if (!is.null(fold$error)) {
      error <- fold$error
      break
    }
    if (length(scores) == 0) feature_state <- fold$model_df$model[[1]]$feature_spec_state
    scores <- c(scores, fold$score)
    rounds <- c(rounds, auto_fit_model_rounds(fold$model_df))
    fold_metrics[[length(fold_metrics) + 1L]] <- fold$evaluation
    fold_models[[length(fold_models) + 1L]] <- fold$model_df
  }
  evaluated <- auto_fit_candidate_result(run, model_name, params, feature_specs, seed, candidate_index, kind,
                                         scores, rounds, fold_metrics, fold_models, feature_state, error,
                                         candidate_started, best_cv_score, incomplete_reason)
  if (!is.null(run$progress_callback)) run$progress_callback(c(evaluated$row, list(trial = candidate_index - 1L)))
  evaluated
}

#' A candidate's leaderboard row and recipe from the folds it finished. Also builds the row of a
#' candidate whose worker process was killed or crashed (no fold, tam#41680): incomplete without an
#' error, error with one.
#' @param scores,rounds,fold_metrics,fold_models What each finished fold gave.
#' @param feature_state The first fold's fitted feature state (NULL when no fold finished).
#' @param error The error message, or NA.
#' @param candidate_started When the candidate started, for elapsed_seconds.
#' @param incomplete_reason Why an incomplete candidate stopped (AUTO_FIT_INCOMPLETE_REASONS); NA reads
#'   as "time_limit". The row's incomplete_reason is NA unless the status is incomplete.
#' @return list(row = one leaderboard row, recipe).
#' @noRd
auto_fit_candidate_result <- function(run, model_name, params, feature_specs, seed, candidate_index, kind,
                                      scores, rounds, fold_metrics, fold_models, feature_state, error,
                                      candidate_started, best_cv_score = NA_real_, incomplete_reason = NA_character_) {
  status <- if (!is.na(error)) {
    "error"
  } else if (length(scores) < length(run$folds)) {
    "incomplete"
  } else if (!any(is.finite(scores))) {
    error <- paste0("The metric ", run$metric$name, " could not be computed in any fold.")
    "error"
  } else {
    "ok"
  }
  recipe <- list(model = model_name, params = params, features = feature_specs, feature_state = feature_state, seed = seed,
                 cv_scores = scores, cv_rounds = rounds, holdout_row_ids = run$holdout_ids,
                 cv_metrics = if (length(fold_metrics) == 0) data.frame() else as.data.frame(dplyr::bind_rows(fold_metrics)))
  cv_score <- if (status == "error" || length(scores) == 0) NA_real_ else mean(scores, na.rm = TRUE)
  row <- data.frame(candidate_index = candidate_index, model = model_name, kind = kind,
                    metric = run$metric$name, higher_is_better = run$metric$higher_is_better,
                    cv_score = cv_score,
                    cv_sd = if (status == "error") NA_real_ else stats::sd(scores, na.rm = TRUE), # The mean skips an undefined fold too.
                    folds = length(scores),
                    elapsed_seconds = as.numeric(difftime(Sys.time(), candidate_started, units = "secs")),
                    finished_seconds = as.numeric(difftime(Sys.time(), run$started, units = "secs")),
                    status = status, error = error,
                    incomplete_reason = if (status != "incomplete") NA_character_ else if (is.na(incomplete_reason)) "time_limit" else incomplete_reason,
                    stringsAsFactors = FALSE)
  row <- cbind(row, auto_fit_row_details(model_name, params, feature_specs, rounds))
  # The winner's CV mean +/- SD of every Model Metrics metric (PRD 12.1) needs each fold's full
  # evaluation. Only a candidate not worse than every earlier one can win, so only its folds pay
  # for it; the winner always qualifies. Measured after elapsed_seconds, which ranks ties.
  could_win <- status == "ok" && (is.na(best_cv_score) ||
    (if (run$metric$higher_is_better) cv_score >= best_cv_score else cv_score <= best_cv_score))
  recipe$cv_model_metrics <- if (could_win) auto_fit_fold_model_metrics(fold_models) else data.frame()
  list(row = row, recipe = recipe)
}

#' The best CV score of the "ok" leaderboard rows so far, in the metric's direction; NA when none.
#' @noRd
auto_fit_best_cv_score <- function(rows, metric) {
  scores <- vapply(rows, function(row) if (identical(row$status, "ok")) row$cv_score else NA_real_, numeric(1))
  scores <- scores[is.finite(scores)]
  if (length(scores) == 0) return(NA_real_)
  if (metric$higher_is_better) max(scores) else min(scores)
}

#' Each fold's Test row of the Model Metrics table (auto_fit_model_metrics, pretty names), one row per
#' fold; a fold whose evaluation fails gives an NA row, so the mean skips it.
#' @noRd
auto_fit_fold_model_metrics <- function(fold_models) {
  rows <- lapply(fold_models, function(model_df) {
    evaluation <- auto_fit_model_metrics(model_df)
    if (nrow(evaluation) == 0) return(data.frame(`Data Type` = "Test", check.names = FALSE, stringsAsFactors = FALSE))
    evaluation[evaluation[["Data Type"]] %in% "Test", , drop = FALSE]
  })
  if (length(rows) == 0) return(data.frame())
  out <- as.data.frame(dplyr::bind_rows(rows), stringsAsFactors = FALSE, check.names = FALSE)
  rownames(out) <- NULL
  out
}

auto_fit_model_features <- function(feature_specs, model_name) {
  if (model_name == "catboost") {
    feature_specs[vapply(feature_specs, function(spec) spec$kind != "target_encoding", logical(1))]
  } else {
    feature_specs
  }
}

#' The round count early stopping chose in one fold (PRD 8.3): the best iteration. The
#' evaluation log is no measure of it, since it runs on past the best for the patience rounds.
#' @noRd
auto_fit_model_rounds <- function(model_df) {
  model <- model_df$model[[1]]
  best <- if (inherits(model, "xgb.Booster")) {
    best_iteration <- xgboost::xgb.attr(model, "best_iteration") # 0-based.
    if (is.null(best_iteration)) NULL else as.numeric(best_iteration) + 1
  } else if (inherits(model$booster, "catboost.Model")) {
    model$booster$tree_count # use_best_model shrinks the model to its best iteration.
  } else if (!is.null(model$booster$best_iter) && model$booster$best_iter > 0) {
    model$booster$best_iter # LightGBM, 1-based; -1 without early stopping.
  }
  if (!is.null(best)) return(as.numeric(best))
  if (!is.null(model$evaluation_log)) return(nrow(model$evaluation_log))
  NA_real_
}

#' Keep the automatic features that have positive importance, fitting on run$data
#' (the training rows only) with each fold's rows held out.
#' @noRd
auto_fit_select_features <- function(run, model_name, feature_specs, seed) {
  auto_fit_announce_phase(run, "feature_selection", model_name)
  importance <- list()
  output_columns <- list() # Spec name -> the columns its fitted state made (one per class for multiclass target encoding).
  for (fold_plan in run$folds) {
    if (auto_fit_should_stop(run$started, run$time_limit, run$cancel_callback)) break
    fit <- auto_fit_fold_fit(run$data, fold_plan)
    fit_run <- run
    fit_run$data <- fit$data
    budget_fit <- tryCatch(auto_fit_call_within_budget(fit_run, model_name, AUTO_FIT_MODEL_DEFAULTS[[model_name]], feature_specs,
                                                       fit$split, seed, score_only = FALSE),
                           error = function(e) NULL)
    if (is.null(budget_fit) || isTRUE(budget_fit$timed_out)) break
    model_df <- budget_fit$model_df
    if (is.null(model_df)) next
    for (f in model_df$model[[1]]$feature_spec_state$features) output_columns[[f$name]] <- feature_importance_columns(f)
    importance[[length(importance) + 1L]] <- tryCatch(rf_importance(model_df), error = function(e) NULL)
  }
  if (length(importance) == 0) return(feature_specs)
  selected <- auto_fit_select_positive_mean_features(importance, feature_specs, output_columns)
  kept <- feature_specs[selected]
  # The features tidier shows each candidate's importance mean and sd across these folds.
  attr(kept, "fold_importance") <- importance
  attr(kept, "output_columns") <- output_columns
  kept
}

#' Select automatic features whose mean permutation importance across folds is positive.
#'
#' Importance may be represented by more than one output column (multiclass target
#' encoding), so first average those columns within each fold, then average the fold
#' values. A missing output in a fold contributes zero: it was not shown to improve
#' that fold and must not be rescued by a positive value from another fold.
#' @noRd
auto_fit_select_positive_mean_features <- function(importance, feature_specs, output_columns) {
  means <- vapply(feature_specs, function(spec) {
    cols <- if (is.null(output_columns[[spec$name]])) spec$name else output_columns[[spec$name]]
    fold_means <- vapply(importance, function(imp) {
      values <- imp$importance[imp$variable %in% cols]
      if (length(values) == 0 || all(is.na(values))) 0 else mean(values, na.rm = TRUE)
    }, numeric(1))
    mean(fold_means)
  }, numeric(1))
  means > 0
}

auto_fit_random_params <- function(model_name, predictor_cols, seed) {
  with_split_seed(seed, switch(model_name,
    xgboost = list(nrounds = 1000, max_depth = sample(3:10, 1), eta = exp(runif(1, log(.01), log(.3))),
                   subsample = runif(1, .5, 1), colsample_bytree = runif(1, .5, 1), min_child_weight = exp(runif(1, log(1), log(10))),
                   gamma = runif(1, 0, 5), lambda = exp(runif(1, log(.1), log(10))), alpha = runif(1, 0, 1)),
    lightgbm = list(nrounds = 1000, num_leaves = base::round(exp(runif(1, log(15), log(255)))), max_depth = sample(c(-1, 4:12), 1),
                   learning_rate = exp(runif(1, log(.01), log(.3))), min_data_in_leaf = sample(5:100, 1),
                   feature_fraction = runif(1, .5, 1), bagging_fraction = runif(1, .5, 1), bagging_freq = 1,
                   # Drawn last, so the settings above keep the values a seed drew before they were added.
                   lambda_l1 = runif(1, 0, 10), lambda_l2 = runif(1, 0, 10)),
    catboost = list(iterations = 1000, depth = sample(4:10, 1), learning_rate = exp(runif(1, log(.01), log(.3))),
                    l2_leaf_reg = exp(runif(1, log(1), log(10))), random_strength = runif(1, 0, 5), bagging_temperature = runif(1, 0, 1)),
    random_forest = list(ntree = sample(200:500, 1), mtry = max(1, base::round(runif(1, .1, .7) * length(predictor_cols))),
                         nodesize = sample(1:20, 1), max.depth = if (runif(1) < .2) NULL else sample(8:30, 1))
  ))
}

#' Fit the recipe on every row but the holdout with its own seed and round count, as
#' "create analytics" does, and score it on the holdout (PRD 13, D19).
#' @noRd
auto_fit_evaluate_holdout <- function(data, target_col, predictor_cols, recipe, holdout_ids, metric, max_nrow) {
  if (length(holdout_ids) == 0) return(list(score = NA_real_, metrics = data.frame(), model_metrics = data.frame()))
  split <- list(method = "row_ids", test_row_ids = holdout_ids)
  # Shared with auto_fit_recipe_args, so the recipe JSON and this fit use the same arguments.
  params <- auto_fit_holdout_params(recipe)
  # score_only = FALSE: the winner's permutation importance on its training rows comes from this
  # one fit (tidy_auto_fit "winner_importance"). The test score is the same as with TRUE. If the
  # importance or partial dependence step fails, the score-only fit still gives the run its score.
  model_df <- tryCatch(
    auto_fit_call_model(data, target_col, predictor_cols, recipe$model, params,
                        recipe$features, split, recipe$seed, max_nrow, score_only = FALSE),
    error = function(e) NULL)
  importance <- if (is.null(model_df)) NULL else tryCatch(as.data.frame(rf_importance(model_df)), error = function(e) NULL)
  if (is.null(model_df)) {
    model_df <- auto_fit_call_model(data, target_col, predictor_cols, recipe$model, params,
                                    recipe$features, split, recipe$seed, max_nrow, score_only = TRUE)
  }
  test_row <- auto_fit_test_evaluation(model_df, metric)
  list(score = test_row[[metric$column]][[1]], metrics = test_row, model_metrics = auto_fit_model_metrics(model_df),
       importance = importance)
}

#' Training rows with a missing value in a numeric predictor. The baseline drops them inside
#' each fold while a missing-flag candidate keeps them (design C8), so the checks report it.
#' @noRd
auto_fit_rows_with_missing_numeric <- function(data, predictor_cols) {
  numeric_cols <- predictor_cols[vapply(predictor_cols, function(col) is.numeric(data[[col]]), logical(1))]
  if (length(numeric_cols) == 0) return(0L)
  sum(!stats::complete.cases(data[, numeric_cols, drop = FALSE]))
}

#' Mean, median, SD and row count of a numeric target in the training rows and in the holdout,
#' for the target distribution of a numeric target (PRD 12.1; the model analytics' Target
#' Statistics table). A categorical target gets no rows (it has target_counts instead).
#' @return data.frame(data_type ("Training" or "Test"), mean, median, sd, rows).
#' @noRd
auto_fit_target_statistics <- function(prepared, target_col, holdout_ids) {
  target <- prepared[[target_col]]
  if (!is.numeric(target)) {
    return(data.frame(data_type = character(0), mean = numeric(0), median = numeric(0), sd = numeric(0),
                      rows = integer(0), stringsAsFactors = FALSE))
  }
  is_test <- prepared$.row_id %in% holdout_ids
  data_types <- if (any(is_test)) c("Training", "Test") else "Training"
  rows <- lapply(data_types, function(data_type) {
    values <- target[if (data_type == "Test") is_test else !is_test]
    data.frame(data_type = data_type, mean = mean(values), median = stats::median(values),
               sd = if (length(values) > 1) stats::sd(values) else NA_real_, rows = length(values),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Rows per target class in the training rows and in the holdout, for the target distribution
#' table. A numeric target has no classes, so it gets no rows.
#' @return data.frame(category, data_type ("Training" or "Test"), rows).
#' @noRd
auto_fit_target_counts <- function(prepared, target_col, holdout_ids) {
  empty <- data.frame(category = character(0), data_type = character(0), rows = integer(0),
                      stringsAsFactors = FALSE)
  target <- prepared[[target_col]]
  if (is.numeric(target)) return(empty)
  classes <- if (is.logical(target)) c("TRUE", "FALSE") else if (is.factor(target)) levels(target) else sort(unique(as.character(target)))
  is_test <- prepared$.row_id %in% holdout_ids
  rows <- lapply(c("Training", "Test"), function(data_type) {
    in_set <- as.character(target[if (data_type == "Test") is_test else !is_test])
    data.frame(category = classes, data_type = data_type,
               rows = vapply(classes, function(cls) sum(in_set == cls), integer(1), USE.NAMES = FALSE),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
