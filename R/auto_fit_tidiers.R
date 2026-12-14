# Report tables of an Auto Fit run (tam#41427 R-8a, R-8b, R-9).
#
# tidy_auto_fit() turns the auto_fit_result list (or a one-row model data frame wrapping it)
# into the table each viz block of the Auto Fit analytics reads. Column names and order are
# the contract in tam's src/js/components/analysis/AutoFitReport.fixture.json (pretty names)
# and src/js/jobs/AutoFitLeaderboardColumns.js (raw leaderboard field names).
#
# Every type returns its columns even when the run has no rows, no winner, or is a partial
# result from auto_fit_partial_result(). Rank and "best" follow the run's metric direction
# (x$metric$higher_is_better); the leaderboard keeps the engine's own order and rank.

AUTO_FIT_TIDY_TYPES <- c("leaderboard", "recipe", "model_best", "history", "fold_scores",
                         "features", "feature_effect", "winner_importance", "winner_params",
                         "winner_metrics", "winner_model_metrics", "settings", "target_distribution", "target_statistics",
                         "checks", "summary_numbers")
AUTO_FIT_LANGUAGES <- c("en", "ja")

# Raw name -> pretty name, in output order, per type.
AUTO_FIT_TIDY_COLUMNS <- list(
  leaderboard = c(candidate_index = "candidate_index", rank = "Rank", model = "Model",
                  feature_set_size = "Feature Set", params_summary = "Main Settings",
                  cv_score = "CV Score", cv_sd = "CV SD", seconds_per_fold = "Seconds per Fold",
                  kind = "kind", status = "status", holdout_score = "holdout_score", error = "error",
                  recipe = "recipe", params_json = "params_json", fold_scores = "fold_scores",
                  features_json = "features_json"),
  recipe = c(candidate_index = "candidate_index", recipe = "recipe"),
  model_best = c(model = "Model", kind = "Kind", cv_score = "CV Score", cv_sd = "CV SD", folds = "Folds",
                 baseline_cv_score = "Baseline CV Score"),
  history = c(elapsed_seconds = "Elapsed Seconds", model = "Model", best_cv_score = "Best CV Score",
              last_improvement = "Last Improvement", search_end = "Search End", setup_end = "Setup End Seconds"),
  fold_scores = c(candidate = "Candidate", model = "Model", fold = "Fold", fold_score = "Fold Score"),
  features = c(feature = "Feature", kind = "Kind", description = "Description", status = "Status",
               importance_mean = "Importance Mean", importance_sd = "Importance SD"),
  feature_effect = c(feature_set = "Feature Set", cv_score = "CV Score",
                     improvement_over_baseline = "Improvement over Baseline", model = "Model"),
  winner_importance = c(feature = "Feature", importance = "Importance", origin = "Origin"),
  winner_params = c(setting = "Setting", value = "Value"),
  winner_metrics = c(metric = "Metric", cv_mean = "CV Mean", cv_sd = "CV SD", cv_mean_sd = "CV Mean \u00b1 SD",
                     test = "Test"),
  settings = c(item = "Item", value = "Value"),
  target_distribution = c(category = "Category", data_type = "Data Type", rows = "Rows", ratio = "Ratio"),
  target_statistics = c(data_type = "Data Type", mean = "Mean", median = "Median", sd = "Standard Deviation",
                        rows = "Rows"),
  checks = c(check = "Check", result = "Result", message = "Message"),
  summary_numbers = c(key = "Key", label = "Label", value = "Value", value_text = "Value Text")
)

AUTO_FIT_FEATURE_KIND_LABELS <- c(original = "Original", missing_flag = "Missing Flag",
                                  frequency_encoding = "Frequency Encoding",
                                  target_encoding = "Target Encoding", date_parts = "Date Parts")

AUTO_FIT_METRIC_LABELS <- c(rmse = "RMSE", mae = "MAE", r2 = "R Squared", auc = "AUC", f1 = "F1 Score",
                            accuracy = "Accuracy", aucpr = "PR AUC", balanced_accuracy = "Balanced Accuracy",
                            macro_auc = "Macro AUC")

# The winner_model_metrics columns (the model analytics' Model Metrics table): pretty name -> raw name.
# The column set depends on the target type, so this is not an AUTO_FIT_TIDY_COLUMNS entry; a name
# that is not here keeps its own text in both forms.
AUTO_FIT_MODEL_METRICS_RAW <- c(
  "Data Type" = "data_type", "ROC AUC" = "roc_auc", "PR AUC" = "pr_auc", "F1 Score" = "f_score",
  "Balanced Accuracy" = "balanced_accuracy", "Accuracy Rate" = "accuracy_rate",
  "Misclass. Rate" = "misclassification_rate", "Precision" = "precision", "Recall" = "recall",
  "Specificity" = "specificity", "Rows (TRUE)" = "n_true", "Rows (FALSE)" = "n_false", "Rows" = "n",
  "R Squared" = "r_squared", "RMSE" = "root_mean_square_error", "MAE" = "mean_absolute_error",
  "Mean Error" = "mean_error", "Micro-Averaged F Score" = "micro_f_score",
  "Macro-Averaged F Score" = "macro_f_score", "Macro ROC AUC" = "macro_roc_auc", "Macro PR AUC" = "macro_pr_auc")
# Japanese headers of winner_model_metrics: the words tam's UILabel.ja gives the same column names
# (ANALYTICS.UI.*), so the table reads like the model analytics'. Data Type keeps its name and its
# Training / Test values: tam translates them (translateTargetColumns).
AUTO_FIT_MODEL_METRICS_JA <- c(
  "ROC AUC" = "ROC AUC", "PR AUC" = "PR AUC", "F1 Score" = "F1\u30b9\u30b3\u30a2",
  "Balanced Accuracy" = "\u5747\u8861\u6b63\u89e3\u7387", "Accuracy Rate" = "\u6b63\u89e3\u7387",
  "Misclass. Rate" = "\u8aa4\u5206\u985e\u7387", "Precision" = "\u9069\u5408\u7387 (Precision)",
  "Recall" = "\u518d\u73fe\u7387 (Recall)", "Specificity" = "\u7279\u7570\u5ea6 (Specificity)",
  "Rows (TRUE)" = "\u884c\u6570 (TRUE)", "Rows (FALSE)" = "\u884c\u6570 (FALSE)", "Rows" = "\u884c\u6570",
  "R Squared" = "R2\u4e57", "RMSE" = "RMSE", "MAE" = "MAE",
  "Mean Error" = "\u5e73\u5747\u8aa4\u5dee", "Micro-Averaged F Score" = "F\u5024 (\u30de\u30a4\u30af\u30ed\u5e73\u5747)",
  "Macro-Averaged F Score" = "\u30de\u30af\u30edF1\u30b9\u30b3\u30a2", "Macro ROC AUC" = "\u30de\u30af\u30edROC AUC",
  "Macro PR AUC" = "\u30de\u30af\u30edPR AUC")
# The winner_model_metrics column order per target type (what auto_fit_model_metrics gives), for the
# Test row of a result made before the training rows were kept.
AUTO_FIT_MODEL_METRICS_ORDER <- list(
  numeric = c("R Squared", "RMSE", "Rows", "MAE", "Mean Error"),
  logical = c("ROC AUC", "PR AUC", "Balanced Accuracy", "Accuracy Rate", "Misclass. Rate", "F1 Score",
              "Precision", "Recall", "Specificity", "Rows (TRUE)", "Rows (FALSE)", "Rows"),
  multiclass = c("Micro-Averaged F Score", "Macro-Averaged F Score", "Accuracy Rate", "Misclass. Rate", "Rows",
                 "Balanced Accuracy", "Macro ROC AUC", "Macro PR AUC"))
# Evaluation columns that are counts or flags, not metrics.
AUTO_FIT_EVALUATION_SKIP <- c("n", "n_true", "n_false", "is_test_data")

# The Item column of the settings table, in order.
AUTO_FIT_SETTINGS_ITEMS <- c("Target", "Models", "Metric", "Split", "Cross validation folds", "Time limit (minutes)",
                             "Rows used", "Candidates evaluated", "Predictors", "Training rows", "Test rows",
                             "Rows sampled", "Trials per model", "Time used (minutes)", "Seed")

# The default number of candidates fold_scores shows.
AUTO_FIT_FOLD_SCORES_TOP_N <- 5L
# CV and test scores further apart than this share of the CV score are an overfitting warning.
AUTO_FIT_OVERFIT_TOLERANCE <- 0.1
AUTO_FIT_SECONDS_PER_MINUTE <- 60
# The winner_params row of the boosting round count: how it was chosen (PRD 12.1).
AUTO_FIT_ROUNDS_SETTING <- "rounds (median of each fold early stop)"
# The round-count parameters of the boosting models. Their value is the upper limit early stopping
# works under, not the rounds the winner trains (that is the rounds row), so the table says so.
AUTO_FIT_ROUNDS_CAP_PARAMS <- c("nrounds", "iterations", "num_iterations")
AUTO_FIT_ROUNDS_CAP_SETTING <- "{name} (upper limit; early stopping picks the rounds)"
# Significant digits of a numeric setting in the winner_params table (the leaderboard summary keeps 3).
AUTO_FIT_PARAMS_TABLE_DIGITS <- 4
# Report names of the models, for the messages of the checks.
AUTO_FIT_MODEL_LABELS <- c(xgboost = "XGBoost", lightgbm = "LightGBM", catboost = "CatBoost",
                           random_forest = "Random Forest")
# Leak suspicion (PRD 17): a score of these metrics at or above AUTO_FIT_LEAK_SCORE, or one
# feature with more than AUTO_FIT_LEAK_IMPORTANCE_SHARE of the total importance.
AUTO_FIT_LEAK_METRICS <- c("auc", "macro_auc", "accuracy", "r2")
AUTO_FIT_LEAK_SCORE <- 0.99
AUTO_FIT_LEAK_IMPORTANCE_SHARE <- 0.5
# The test splits that mix dates (PRD 17 date column check).
AUTO_FIT_RANDOM_SPLITS <- c("random", "stratified")
# Decimals of a number quoted inside a check message: 3, like every score in the report (user decision
# 2026-12-06). Every number quoted this way is a score or a score difference; percentages and minutes have
# their own constants.
AUTO_FIT_CHECK_DECIMALS <- 3
AUTO_FIT_CHECK_ERROR_CHARS <- 200
# CV and test scores further apart than this share of the CV score, in either direction, say the
# test rows may differ from the training rows (PRD 17).
AUTO_FIT_GAP_TOLERANCE <- 0.1
# Decimals of the numbers in the summary_numbers text, and of the winner_metrics "mean +/- SD" text.
AUTO_FIT_SUMMARY_DECIMALS <- 3
AUTO_FIT_MEAN_SD_DECIMALS <- 3
# Decimals of a count of minutes, and of a leak share in percent (H3: 2 for numbers, 1 for a percentage).
AUTO_FIT_MINUTES_DECIMALS <- 2
AUTO_FIT_PERCENT_DECIMALS <- 1
# Plus-minus sign (ASCII source: an escape), between a mean and its SD.
AUTO_FIT_PLUS_MINUS <- "\u00b1"

#' A number as text with fixed decimals and a thousands separator ("21,656.865"); NA for a non-finite number.
#' One rule for every number cell the report writes as text (scores, row counts, check numbers).
#' @param value Numbers.
#' @param decimals Decimals shown (zero pads nothing).
#' @noRd
auto_fit_number_text <- function(value, decimals) {
  out <- rep(NA_character_, length(value))
  ok <- is.finite(value)
  out[ok] <- formatC(base::round(value[ok], decimals), format = "f", digits = decimals, big.mark = ",")
  out
}

#' A count as text with a thousands separator ("1,234"), the one format of a row or candidate count.
#' @noRd
auto_fit_count_text <- function(value) {
  auto_fit_number_text(as.numeric(value), 0)
}

#' Minutes as text: a whole number as it is ("10"), else AUTO_FIT_MINUTES_DECIMALS decimals ("1.67").
#' @noRd
auto_fit_minutes_text <- function(minutes) {
  if (is.finite(minutes) && minutes == base::round(minutes)) return(auto_fit_count_text(minutes))
  auto_fit_number_text(minutes, AUTO_FIT_MINUTES_DECIMALS)
}

#' A setting value as text: a number to `digits` significant digits without scientific notation,
#' a whole number as it is, anything else formatted as it is. One helper for the leaderboard's main
#' settings and the winner_params table.
#' @noRd
auto_fit_param_text <- function(value, digits) {
  if (is.numeric(value) && length(value) == 1 && is.finite(value)) {
    if (value == base::round(value)) return(format(value, trim = TRUE, scientific = FALSE))
    return(format(signif(value, digits), trim = TRUE, scientific = FALSE))
  }
  format(value, trim = TRUE)
}

#' The report name of a model in the report language ("Random Forest" is the katakana name in "ja").
#' @noRd
auto_fit_model_label <- function(model, language = "en") {
  label <- if (model %in% names(AUTO_FIT_MODEL_LABELS)) AUTO_FIT_MODEL_LABELS[[model]] else model
  auto_fit_tr(label, language)
}

#' Report tables of an Auto Fit run
#'
#' @param x An auto_fit_result from exp_auto_fit() or auto_fit_partial_result(), or a
#'   one-row model data frame whose model column holds one.
#' @param type One of leaderboard, recipe, model_best, history, fold_scores, features,
#'   feature_effect, winner_importance, winner_params, winner_metrics, winner_model_metrics, settings,
#'   target_distribution, target_statistics, checks, summary_numbers.
#' @param pretty.name TRUE gives the report column names ("CV Score"); FALSE the raw field
#'   names ("cv_score"). The leaderboard's hidden columns keep their raw names either way.
#' @param top_n leaderboard and fold_scores: keep the candidates ranked 1 to top_n.
#'   fold_scores shows 5 when NULL; the leaderboard shows every listed row.
#' @param candidate recipe: the candidate_index (1-based). NULL means the winner.
#' @param language "en" (default) or "ja". "ja" makes the text cells of checks (Check, Message),
#'   settings (Item, and the Value of Metric, Split and Rows sampled), winner_metrics (Metric),
#'   winner_model_metrics (the metric column names; Data Type and its Training / Test values stay English),
#'   features (Kind, Description,
#'   Status), winner_params (the rounds Setting and the none / default texts) and
#'   summary_numbers (label, value_text) Japanese. Numbers keep their format, and the codes
#'   other readers test (the checks Result, the model_best Kind) stay English.
#' @param data_frame settings: the name of the data frame the run used, shown as the first row. The run
#'   does not know it, so the caller passes it; NULL (default) adds no row.
#' @param ... Not used.
#' @return A data frame with the type's columns in the report's order.
#' @export
tidy_auto_fit <- function(x, type = "leaderboard", pretty.name = TRUE, top_n = NULL, candidate = NULL,
                          language = "en", data_frame = NULL, ...) {
  type <- match.arg(type, AUTO_FIT_TIDY_TYPES)
  language <- match.arg(language, AUTO_FIT_LANGUAGES)
  x <- auto_fit_tidy_unwrap(x)
  out <- switch(type,
    leaderboard = auto_fit_tidy_leaderboard(x, top_n),
    recipe = auto_fit_tidy_recipe(x, candidate),
    model_best = auto_fit_tidy_model_best(x),
    history = auto_fit_tidy_history(x),
    fold_scores = auto_fit_tidy_fold_scores(x, if (is.null(top_n)) AUTO_FIT_FOLD_SCORES_TOP_N else top_n),
    features = auto_fit_tidy_features(x, language),
    feature_effect = auto_fit_tidy_feature_effect(x),
    winner_importance = auto_fit_tidy_winner_importance(x),
    winner_params = auto_fit_tidy_winner_params(x, language),
    winner_metrics = auto_fit_tidy_winner_metrics(x, pretty.name, language),
    winner_model_metrics = auto_fit_tidy_winner_model_metrics(x, pretty.name, language),
    settings = auto_fit_tidy_settings(x, language, data_frame),
    target_distribution = auto_fit_tidy_target_distribution(x),
    target_statistics = auto_fit_tidy_target_statistics(x),
    checks = auto_fit_tidy_checks(x, language),
    summary_numbers = auto_fit_tidy_summary_numbers(x, language)
  )
  if (type == "winner_model_metrics") return(out) # Its columns depend on the target type.
  columns <- AUTO_FIT_TIDY_COLUMNS[[type]]
  out <- as.data.frame(out, stringsAsFactors = FALSE)[, names(columns), drop = FALSE]
  rownames(out) <- NULL
  if (pretty.name) names(out) <- unname(columns)
  out
}

#' The auto_fit_result inside x.
#' @noRd
auto_fit_tidy_unwrap <- function(x) {
  if (inherits(x, "auto_fit_result")) return(x)
  if (is.data.frame(x) && "model" %in% names(x) && nrow(x) >= 1 && inherits(x$model[[1]], "auto_fit_result")) {
    return(x$model[[1]])
  }
  stop("tidy_auto_fit needs the result of exp_auto_fit.")
}

#' An empty data frame with a type's raw columns (character unless listed as numeric or logical).
#' @noRd
auto_fit_tidy_empty <- function(type, numeric_cols = character(0), logical_cols = character(0)) {
  cols <- names(AUTO_FIT_TIDY_COLUMNS[[type]])
  out <- lapply(cols, function(col) {
    if (col %in% numeric_cols) numeric(0) else if (col %in% logical_cols) logical(0) else character(0)
  })
  names(out) <- cols
  as.data.frame(out, stringsAsFactors = FALSE)
}

#' A leaderboard column, or `default` repeated when the (partial) leaderboard lacks it.
#' @noRd
auto_fit_tidy_col <- function(leaderboard, name, default) {
  if (name %in% names(leaderboard)) leaderboard[[name]] else rep(default, nrow(leaderboard))
}

#' The leaderboard rows the report lists: every candidate but the ones the time limit cut (PRD 11.1).
#' @noRd
auto_fit_tidy_listed <- function(x) {
  lb <- x$leaderboard
  if (is.null(lb) || nrow(lb) == 0 || !"status" %in% names(lb)) return(NULL)
  lb[lb$status != "incomplete", , drop = FALSE]
}

#' The ok rows, in rank order.
#' @noRd
auto_fit_tidy_ranked <- function(x) {
  lb <- auto_fit_tidy_listed(x)
  if (is.null(lb)) return(NULL)
  lb <- lb[lb$status == "ok" & !is.na(lb$rank), , drop = FALSE]
  if (nrow(lb) == 0) return(NULL)
  lb[order(lb$rank), , drop = FALSE]
}

#' The recipe of a candidate, or NULL (a partial result keeps no recipes).
#' @noRd
auto_fit_tidy_recipe_of <- function(x, candidate_index) {
  if (is.null(x$recipes) || candidate_index > length(x$recipes)) return(NULL)
  x$recipes[[candidate_index]]
}

#' The winner's leaderboard row, or NULL.
#' @noRd
auto_fit_tidy_winner_row <- function(x) {
  ranked <- auto_fit_tidy_ranked(x)
  if (is.null(ranked) || is.null(x$winner_recipe)) return(NULL)
  ranked[1, , drop = FALSE]
}

#' TRUE when a larger score is better for this run.
#' @noRd
auto_fit_tidy_higher_is_better <- function(x) {
  isTRUE(x$metric$higher_is_better)
}

#' JSON of a named list: {} when empty, NULL values as null, numbers unrounded.
#' @noRd
auto_fit_json_object <- function(value) {
  if (length(value) == 0) return("{}")
  as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
}

#' JSON array of numbers, an array even for one value, NA as null.
#' @noRd
auto_fit_json_numbers <- function(value) {
  as.character(jsonlite::toJSON(as.numeric(value), na = "null", digits = NA))
}

#' JSON array of a candidate's automatic feature specs (empty for the original columns).
#' @noRd
auto_fit_json_features <- function(specs) {
  if (length(specs) == 0) return("[]")
  items <- lapply(specs, function(spec) {
    params <- if (length(spec$params) == 0) structure(list(), names = character(0)) else spec$params
    list(name = spec$name, kind = spec$kind, source = spec$source, params = params)
  })
  as.character(jsonlite::toJSON(items, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
}

#' auto_fit_recipe_args (R-5, a separate change), or NULL when this build does not have it yet.
#' @noRd
auto_fit_recipe_fn <- function() {
  if (exists("auto_fit_recipe_args", mode = "function")) get("auto_fit_recipe_args", mode = "function") else NULL
}

#' The recipe JSON of a candidate from auto_fit_recipe_args, or NA when that function is
#' not in this build or fails for the candidate.
#' @noRd
auto_fit_recipe_json <- function(x, candidate_index) {
  fn <- auto_fit_recipe_fn()
  if (is.null(fn)) return(NA_character_)
  tryCatch(auto_fit_recipe_as_json(fn(x, candidate_index)), error = function(e) NA_character_)
}

#' auto_fit_recipe_args may return JSON text or a list; the table holds JSON text.
#' @noRd
auto_fit_recipe_as_json <- function(recipe) {
  if (is.character(recipe) && length(recipe) == 1) return(recipe)
  as.character(jsonlite::toJSON(recipe, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
}

auto_fit_tidy_leaderboard <- function(x, top_n) {
  lb <- auto_fit_tidy_listed(x)
  if (!is.null(lb) && !is.null(top_n)) lb <- lb[!is.na(lb$rank) & lb$rank <= top_n, , drop = FALSE]
  if (is.null(lb) || nrow(lb) == 0) {
    return(auto_fit_tidy_empty("leaderboard", c("candidate_index", "rank", "feature_set_size", "cv_score",
                                                "cv_sd", "seconds_per_fold", "holdout_score")))
  }
  folds <- auto_fit_tidy_col(lb, "folds", NA_integer_)
  recipes <- lapply(lb$candidate_index, function(i) auto_fit_tidy_recipe_of(x, i))
  data.frame(
    candidate_index = as.integer(lb$candidate_index),
    rank = as.integer(lb$rank),
    model = lb$model,
    feature_set_size = as.integer(auto_fit_tidy_col(lb, "feature_set_size", NA_integer_)),
    params_summary = as.character(auto_fit_tidy_col(lb, "params_summary", NA_character_)),
    cv_score = lb$cv_score,
    cv_sd = lb$cv_sd,
    seconds_per_fold = ifelse(!is.na(folds) & folds > 0, lb$elapsed_seconds / folds, NA_real_),
    kind = lb$kind,
    status = lb$status,
    holdout_score = as.numeric(auto_fit_tidy_col(lb, "holdout_score", NA_real_)),
    error = as.character(lb$error),
    recipe = vapply(lb$candidate_index, function(i) auto_fit_recipe_json(x, i), character(1)),
    params_json = vapply(recipes, function(r) if (is.null(r)) NA_character_ else auto_fit_json_object(r$params), character(1)),
    fold_scores = vapply(recipes, function(r) if (is.null(r)) NA_character_ else auto_fit_json_numbers(r$cv_scores), character(1)),
    features_json = vapply(recipes, function(r) if (is.null(r)) NA_character_ else auto_fit_json_features(r$features), character(1)),
    stringsAsFactors = FALSE
  )
}

#' type = "recipe": delegates to auto_fit_recipe_args (R-5), which owns the recipe shape.
#' @noRd
auto_fit_tidy_recipe <- function(x, candidate) {
  fn <- auto_fit_recipe_fn()
  if (is.null(fn)) {
    stop("tidy_auto_fit(type = \"recipe\") needs auto_fit_recipe_args(), which this version of the exploratory package does not have.")
  }
  if (is.null(candidate)) {
    winner <- auto_fit_tidy_winner_row(x)
    if (is.null(winner)) stop("This Auto Fit run has no best model. Pass candidate to get a candidate's recipe.")
    candidate <- winner$candidate_index
  }
  recipe <- fn(x, candidate)
  data.frame(candidate_index = as.integer(candidate), recipe = auto_fit_recipe_as_json(recipe),
             stringsAsFactors = FALSE)
}

auto_fit_tidy_model_best <- function(x) {
  ranked <- auto_fit_tidy_ranked(x)
  if (is.null(ranked)) return(auto_fit_tidy_empty("model_best", c("cv_score", "cv_sd", "folds", "baseline_cv_score")))
  # Ranked rows are best first, so the first row of each model and kind is its best.
  ranked$kind_label <- ifelse(ranked$kind == "baseline", "Baseline", "Search")
  best <- ranked[!duplicated(ranked[, c("model", "kind_label")]), , drop = FALSE]
  best <- best[order(best$kind_label != "Search", best$rank), , drop = FALSE]
  # Each model's own baseline score, repeated on its Search row (the chart's per-model reference line).
  baseline <- best[best$kind_label == "Baseline", , drop = FALSE]
  baseline_of <- stats::setNames(baseline$cv_score, baseline$model)
  data.frame(model = best$model, kind = best$kind_label, cv_score = best$cv_score, cv_sd = best$cv_sd,
             folds = as.integer(best$folds),
             baseline_cv_score = ifelse(best$kind_label == "Search", unname(baseline_of[best$model]), NA_real_),
             stringsAsFactors = FALSE)
}

#' Best score so far per model over the run time: one row per improvement, plus one end row per model.
#'
#' The end row sits at the model's last finished trial (an ok or a failed one: both took search time; a trial the time
#' limit cut is not counted) with the best score so far and `search_end = TRUE`. It makes the flat tail visible: the step
#' line runs on to the point where the model stopped searching, and the chart can show that a longer limit would not help.
#' It is skipped when the last trial is itself the last improvement, and it is never the `last_improvement` row.
#' @noRd
auto_fit_tidy_history <- function(x) {
  listed <- auto_fit_tidy_listed(x)
  lb <- if (is.null(listed)) NULL else listed[listed$status == "ok" & is.finite(listed$cv_score), , drop = FALSE]
  if (is.null(lb) || nrow(lb) == 0) {
    return(auto_fit_tidy_empty("history", c("elapsed_seconds", "best_cv_score", "setup_end"), c("last_improvement", "search_end")))
  }
  direction <- if (auto_fit_tidy_higher_is_better(x)) -1 else 1
  rows <- lapply(unique(lb$model), function(model_name) {
    m <- lb[lb$model == model_name, , drop = FALSE]
    m <- m[order(m$finished_seconds, m$candidate_index), , drop = FALSE]
    best <- direction * cummin(direction * m$cv_score)
    improved <- c(TRUE, best[-1] != best[-length(best)])
    data.frame(elapsed_seconds = m$finished_seconds[improved], model = model_name,
               best_cv_score = best[improved], search_end = FALSE, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  # The single row of the latest improvement over every model (the first one when two tie), before the end rows exist.
  out$last_improvement <- seq_len(nrow(out)) == which.max(out$elapsed_seconds)
  ends <- lapply(unique(lb$model), function(model_name) {
    model_rows <- out[out$model == model_name, , drop = FALSE]
    trials <- listed[listed$model == model_name & listed$status %in% c("ok", "error"), , drop = FALSE]
    last_time <- max(trials$finished_seconds, na.rm = TRUE)
    if (!is.finite(last_time) || last_time <= max(model_rows$elapsed_seconds)) return(NULL)
    data.frame(elapsed_seconds = last_time, model = model_name, best_cv_score = model_rows$best_cv_score[[nrow(model_rows)]],
               search_end = TRUE, last_improvement = FALSE, stringsAsFactors = FALSE)
  })
  out <- rbind(out, do.call(rbind, ends))
  # Per model in time order, the models in the order they first appear.
  out <- out[order(match(out$model, unique(out$model)), out$elapsed_seconds, out$search_end), , drop = FALSE]
  rownames(out) <- NULL
  # The same on every row: the chart shades 0 to this time as the baselines and feature selection (PRD 12.1).
  # NA for a result without it (an older package, or a partial result).
  setup_end <- x$setup_end_seconds
  out$setup_end <- if (is.numeric(setup_end) && length(setup_end) == 1) setup_end else NA_real_
  out[, names(AUTO_FIT_TIDY_COLUMNS$history), drop = FALSE]
}

auto_fit_tidy_fold_scores <- function(x, top_n) {
  ranked <- auto_fit_tidy_ranked(x)
  if (!is.null(ranked)) ranked <- ranked[ranked$rank <= top_n, , drop = FALSE]
  rows <- if (is.null(ranked)) list() else lapply(seq_len(nrow(ranked)), function(i) {
    recipe <- auto_fit_tidy_recipe_of(x, ranked$candidate_index[[i]])
    if (is.null(recipe) || length(recipe$cv_scores) == 0) return(NULL)
    data.frame(candidate = paste(ranked$rank[[i]], ranked$model[[i]]), model = ranked$model[[i]],
               fold = seq_along(recipe$cv_scores), fold_score = recipe$cv_scores, stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(auto_fit_tidy_empty("fold_scores", c("fold", "fold_score")))
  do.call(rbind, rows)
}

#' Importance of one feature in each selection fold: the mean of its output columns.
#' @noRd
auto_fit_fold_importance <- function(fold_importance, cols) {
  vapply(fold_importance, function(imp) {
    values <- imp$importance[imp$variable %in% cols]
    if (length(values) == 0 || all(is.na(values))) NA_real_ else mean(values, na.rm = TRUE)
  }, numeric(1))
}

#' How a candidate automatic feature is built, when the winner did not fit it (a dropped one).
#' @param datetime_sources The predictors that are date-time columns (settings$datetime_predictors);
#'   NULL for a result that did not record them.
#' @noRd
auto_fit_feature_kind_description <- function(spec, language = "en", datetime_sources = NULL) {
  source <- spec$source
  switch(spec$kind,
    missing_flag = auto_fit_tr("TRUE when {source} is missing", language, source = source),
    frequency_encoding = auto_fit_tr("share of rows per value of {source}", language, source = source),
    target_encoding = auto_fit_tr("target rate or mean per value of {source}, out-of-fold on training rows", language,
                                  source = source),
    date_parts = auto_fit_tr(date_parts_description(if (is.null(datetime_sources)) NA else source %in% datetime_sources),
                             language, source = source),
    spec$kind
  )
}

auto_fit_tidy_features <- function(x, language = "en") {
  empty <- auto_fit_tidy_empty("features", c("importance_mean", "importance_sd"))
  winner <- x$winner_recipe
  if (is.null(winner) || is.null(x$settings)) return(empty)
  selection <- x$selection[[winner$model]]
  candidates <- if (is.null(selection)) winner$features else selection$candidates
  # Kept or dropped by the winner model's feature selection, also when its baseline won.
  kept_names <- if (!is.null(selection$kept)) selection$kept else vapply(winner$features, function(spec) spec$name, character(1))
  fitted <- if (is.null(winner$feature_state)) list() else winner$feature_state$features
  fitted_names <- vapply(fitted, function(f) f$name, character(1))
  described <- if (length(fitted) == 0) NULL else describe_feature_spec(winner$feature_state)
  fold_importance <- selection$importance
  winner_importance <- x$winner$importance

  importance_of <- function(cols) {
    if (length(fold_importance) > 0) {
      values <- auto_fit_fold_importance(fold_importance, cols)
      if (all(is.na(values))) return(c(NA_real_, NA_real_))
      return(c(mean(values, na.rm = TRUE), if (sum(!is.na(values)) > 1) stats::sd(values, na.rm = TRUE) else NA_real_))
    }
    # No selection ran: the winner's own importance, which has no spread.
    if (is.null(winner_importance)) return(c(NA_real_, NA_real_))
    values <- winner_importance$importance[winner_importance$variable %in% cols]
    c(if (length(values) == 0) NA_real_ else mean(values, na.rm = TRUE), NA_real_)
  }

  automatic <- lapply(candidates, function(spec) {
    at <- match(spec$name, fitted_names)
    cols <- if (!is.na(at)) feature_importance_columns(fitted[[at]])
            else if (!is.null(selection$output_columns[[spec$name]])) selection$output_columns[[spec$name]]
            # Neither the winner nor a selection fold fitted it: either naming rule (one result has one of them).
            else if (spec$kind == "date_parts") c(paste0(spec$source, DATE_PART_SHORT_SUFFIXES), legacy_date_part_columns(spec$source))
            else spec$name
    imp <- importance_of(cols)
    # The fitted description (training rows, smoothing) is the engine's English text; the Japanese
    # report shows the plain description of the kind.
    description <- if (!is.na(at) && identical(language, "en")) described$description[[at]]
                   else auto_fit_feature_kind_description(spec, language, x$settings$datetime_predictors)
    data.frame(feature = spec$name, kind = auto_fit_tr(AUTO_FIT_FEATURE_KIND_LABELS[[spec$kind]], language),
               description = description,
               status = if (spec$name %in% kept_names) auto_fit_tr("Kept", language) else auto_fit_tr("Dropped", language),
               importance_mean = imp[[1]], importance_sd = imp[[2]], stringsAsFactors = FALSE)
  })
  if (length(automatic) == 0) return(empty)
  do.call(rbind, automatic)
}

auto_fit_tidy_feature_effect <- function(x) {
  empty <- auto_fit_tidy_empty("feature_effect", c("cv_score", "improvement_over_baseline"))
  # Positive is better in the run's metric direction, as the improvement in the summary numbers.
  direction <- if (auto_fit_tidy_higher_is_better(x)) 1 else -1
  ranked <- auto_fit_tidy_ranked(x)
  if (is.null(ranked)) return(empty)
  models <- unique(c(x$settings$models, ranked$model))
  rows <- lapply(models, function(model_name) {
    same_model <- ranked[ranked$model == model_name, , drop = FALSE]
    baseline <- same_model[same_model$kind == "baseline", , drop = FALSE]
    if (nrow(baseline) == 0) return(NULL)
    base_score <- baseline$cv_score[[1]]
    out <- data.frame(feature_set = "Original columns", cv_score = base_score, improvement_over_baseline = 0,
                      model = model_name, stringsAsFactors = FALSE)
    # The model's first search trial is the default settings with the selected features; it
    # is that trial only when a feature was selected (otherwise it draws random settings).
    first_search <- x$leaderboard[x$leaderboard$model == model_name & x$leaderboard$kind == "search", , drop = FALSE]
    first_search <- first_search[order(first_search$candidate_index), , drop = FALSE][1, , drop = FALSE]
    trial <- same_model[same_model$candidate_index %in% first_search$candidate_index &
                          auto_fit_tidy_col(same_model, "feature_set_size", 0L) > 0, , drop = FALSE]
    if (nrow(trial) == 0) return(out)
    rbind(out, data.frame(feature_set = "With automatic features", cv_score = trial$cv_score[[1]],
                          improvement_over_baseline = direction * (trial$cv_score[[1]] - base_score), model = model_name,
                          stringsAsFactors = FALSE))
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(empty)
  do.call(rbind, rows)
}

auto_fit_tidy_winner_importance <- function(x) {
  imp <- x$winner$importance
  if (is.null(x$winner_recipe) || is.null(imp) || nrow(imp) == 0) {
    return(auto_fit_tidy_empty("winner_importance", "importance"))
  }
  state <- x$winner_recipe$feature_state
  auto_cols <- if (is.null(state)) character(0) else unlist(lapply(state$features, feature_importance_columns))
  imp <- imp[order(-imp$importance), , drop = FALSE]
  top <- max(imp$importance, na.rm = TRUE)
  # Scaled so the most important feature is 100, as the other models' importance charts read.
  scaled <- if (is.finite(top) && top > 0) imp$importance / top * 100 else imp$importance
  data.frame(feature = as.character(imp$variable), importance = scaled,
             origin = ifelse(imp$variable %in% auto_cols, "Auto", "Original"), stringsAsFactors = FALSE)
}

auto_fit_tidy_winner_params <- function(x, language = "en") {
  winner <- auto_fit_tidy_winner_row(x)
  if (is.null(winner)) return(auto_fit_tidy_empty("winner_params"))
  params <- x$winner_recipe$params
  text <- function(value) if (is.null(value)) auto_fit_tr("none", language) else auto_fit_param_text(value, AUTO_FIT_PARAMS_TABLE_DIGITS)
  rows <- data.frame(setting = as.character(names(params)), value = vapply(params, text, character(1), USE.NAMES = FALSE),
                     stringsAsFactors = FALSE)
  rounds <- auto_fit_tidy_col(winner, "rounds", NA_integer_)
  if (!is.na(rounds[[1]])) {
    # The fixed round count says how it was decided; the round-count setting is only the cap early stopping works under.
    is_cap <- rows$setting %in% AUTO_FIT_ROUNDS_CAP_PARAMS
    rows$setting[is_cap] <- vapply(rows$setting[is_cap], function(name) auto_fit_tr(AUTO_FIT_ROUNDS_CAP_SETTING, language, name = name), character(1))
    rows <- rbind(rows, data.frame(setting = auto_fit_tr(AUTO_FIT_ROUNDS_SETTING, language), value = format(rounds[[1]]), stringsAsFactors = FALSE))
  }
  if (nrow(rows) == 0) rows <- data.frame(setting = auto_fit_tr("settings", language), value = auto_fit_tr("default", language), stringsAsFactors = FALSE)
  rows
}

#' The winner's metrics as cross validation mean +/- SD next to the test value (PRD 12.1): one row per
#' metric of the Model Metrics table (winner_model_metrics, with its names), the run's metric first.
#' Test is that table's Test row; CV is the same metric over the folds (recipe$cv_model_metrics). A
#' result made before the folds kept every metric reads the fold scores' evaluation (cv_metrics), so a
#' metric it lacks has no CV value.
#' @noRd
auto_fit_tidy_winner_metrics <- function(x, pretty.name, language = "en") {
  empty <- auto_fit_tidy_empty("winner_metrics", c("cv_mean", "cv_sd", "test"))
  if (is.null(x$winner_recipe)) return(empty)
  test <- x$winner$model_metrics
  if (is.null(test) || nrow(test) == 0) test <- auto_fit_test_row_as_model_metrics(x$winner$metrics)
  if (!is.null(test) && nrow(test) > 0) test <- test[test[["Data Type"]] %in% "Test", , drop = FALSE]
  cv <- x$winner_recipe$cv_model_metrics
  if (is.null(cv) || nrow(cv) == 0) cv <- auto_fit_cv_metrics_as_model_metrics(x$winner_recipe$cv_metrics)
  # A fold or a holdout with positive rows but none predicted positive has an F1 of 0, as the score has.
  fill_f1 <- function(df) if (is.null(df)) df else auto_fit_fill_undefined_f1(df, "F1 Score", "Rows (TRUE)")
  test <- fill_f1(test)
  cv <- fill_f1(cv)
  source <- if (!is.null(test) && nrow(test) > 0) test else cv
  if (is.null(source) || nrow(source) == 0) return(empty)
  counts <- c("Data Type", "Rows", "Rows (TRUE)", "Rows (FALSE)")
  cols <- setdiff(names(source)[vapply(names(source), function(col) is.numeric(source[[col]]), logical(1))], counts)
  run_col <- auto_fit_model_metrics_name(AUTO_FIT_METRICS[[x$metric$name]]$column)
  cols <- c(intersect(run_col, cols), setdiff(cols, run_col)) # The run's metric first.
  value_of <- function(df, col, f) if (is.null(df) || nrow(df) == 0 || !col %in% names(df)) NA_real_ else f(df[[col]])
  cv_mean <- vapply(cols, function(col) value_of(cv, col, function(v) if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)), numeric(1), USE.NAMES = FALSE)
  cv_sd <- vapply(cols, function(col) value_of(cv, col, function(v) if (sum(!is.na(v)) > 1) stats::sd(v, na.rm = TRUE) else NA_real_), numeric(1), USE.NAMES = FALSE)
  lookup <- if (!pretty.name) AUTO_FIT_MODEL_METRICS_RAW else if (identical(language, "ja")) AUTO_FIT_MODEL_METRICS_JA else character(0)
  data.frame(metric = vapply(cols, function(col) if (col %in% names(lookup)) lookup[[col]] else col, character(1), USE.NAMES = FALSE),
             cv_mean = cv_mean,
             cv_sd = cv_sd,
             test = vapply(cols, function(col) value_of(test, col, function(v) v[[1]]), numeric(1), USE.NAMES = FALSE),
             cv_mean_sd = auto_fit_mean_sd_text(cv_mean, cv_sd),
             stringsAsFactors = FALSE)
}

#' The Model Metrics name of an evaluation column ("auc" is "ROC AUC", "macro_auc" "Macro ROC AUC").
#' @noRd
auto_fit_model_metrics_name <- function(col) {
  pretty_of <- c(stats::setNames(names(AUTO_FIT_MODEL_METRICS_RAW), AUTO_FIT_MODEL_METRICS_RAW),
                 auc = "ROC AUC", macro_auc = "Macro ROC AUC")
  if (length(col) == 1 && col %in% names(pretty_of)) pretty_of[[col]] else col
}

#' The fold scores' evaluation rows (raw names, cv_metrics of a 17.0.18 result) in Model Metrics names.
#' @noRd
auto_fit_cv_metrics_as_model_metrics <- function(cv) {
  if (is.null(cv) || nrow(cv) == 0) return(NULL)
  cv <- as.data.frame(cv, stringsAsFactors = FALSE)
  names(cv) <- vapply(names(cv), auto_fit_model_metrics_name, character(1), USE.NAMES = FALSE)
  cv
}

#' The winner's Model Metrics table, wide like the model analytics' (tam#41427): one row for Training
#' and one for Test, a column per metric. Data Type first, then the metrics in the order of
#' rf_evaluation_training_and_test(pretty.name = TRUE, report_metrics = TRUE) as the templates arrange
#' them. pretty.name = FALSE gives the raw evaluation names (data_type, roc_auc, ...). A result without
#' the training rows (made before they were kept) gives the Test row from winner$metrics; a run
#' with no test rows has no winner evaluation and gives no rows.
#' @noRd
auto_fit_tidy_winner_model_metrics <- function(x, pretty.name, language = "en") {
  out <- x$winner$model_metrics
  if (is.null(out) || nrow(out) == 0) out <- auto_fit_test_row_as_model_metrics(x$winner$metrics)
  if (is.null(out) || nrow(out) == 0) {
    out <- data.frame(`Data Type` = character(0), check.names = FALSE, stringsAsFactors = FALSE)
  }
  out <- as.data.frame(out, stringsAsFactors = FALSE)
  # pretty.name = FALSE gives the raw names; Japanese headers are pretty names.
  lookup <- if (!pretty.name) AUTO_FIT_MODEL_METRICS_RAW else if (identical(language, "ja")) AUTO_FIT_MODEL_METRICS_JA else character(0)
  new_names <- vapply(names(out), function(col) if (col %in% names(lookup)) lookup[[col]] else col, character(1), USE.NAMES = FALSE)
  names(out) <- new_names
  rownames(out) <- NULL
  out
}

#' The Test row of an older result (raw evaluation names, no training row) in the pretty names and the
#' column order of the Model Metrics table. The run's AUC is the "ROC AUC" column and a macro_auc run's
#' score the "Macro ROC AUC" column; the counts and the flag are not metrics but Rows, Rows (TRUE) and
#' Rows (FALSE) are columns of the table.
#' @noRd
auto_fit_test_row_as_model_metrics <- function(test) {
  if (is.null(test) || nrow(test) == 0) return(NULL)
  pretty_of <- c(stats::setNames(names(AUTO_FIT_MODEL_METRICS_RAW), AUTO_FIT_MODEL_METRICS_RAW),
                 auc = "ROC AUC", macro_auc = "Macro ROC AUC")
  test <- as.data.frame(test, stringsAsFactors = FALSE)[1, setdiff(names(test), "is_test_data"), drop = FALSE]
  names(test) <- vapply(names(test), function(col) if (col %in% names(pretty_of)) pretty_of[[col]] else col, character(1), USE.NAMES = FALSE)
  # The new table's column order for the target type, then any other column.
  order <- AUTO_FIT_MODEL_METRICS_ORDER[[if ("R Squared" %in% names(test)) "numeric"
                                         else if ("Micro-Averaged F Score" %in% names(test)) "multiclass" else "logical"]]
  test <- test[, c(intersect(order, names(test)), setdiff(names(test), order)), drop = FALSE]
  cbind(`Data Type` = "Test", test, stringsAsFactors = FALSE)
}

#' "mean \u00b1 SD" with three decimals and thousands separators (PRD 12.1: 0.858 \u00b1 0.006); the mean alone when the SD is missing, NA without a mean.
#' @noRd
auto_fit_mean_sd_text <- function(mean_value, sd_value) {
  as_text <- function(v) auto_fit_number_text(v, AUTO_FIT_MEAN_SD_DECIMALS)
  vapply(seq_along(mean_value), function(i) {
    if (!is.finite(mean_value[[i]])) return(NA_character_)
    if (!is.finite(sd_value[[i]])) return(as_text(mean_value[[i]]))
    paste0(as_text(mean_value[[i]]), " ", AUTO_FIT_PLUS_MINUS, " ", as_text(sd_value[[i]]))
  }, character(1))
}

#' The split as one line: "random, test rate 0.3".
#' @noRd
auto_fit_split_text <- function(s, language = "en") {
  switch(s$test_split_type,
    group = auto_fit_tr("group by {group}, test rate {rate}", language, group = s$group_col, rate = s$test_rate),
    column = auto_fit_tr("by column {column}", language, column = s$split_col),
    ordered = if (!is.null(s$order_col)) {
      auto_fit_tr("ordered by {column}, test rate {rate}", language, column = s$order_col, rate = s$test_rate)
    } else {
      auto_fit_tr("{split}, test rate {rate}", language, split = auto_fit_tr(s$test_split_type, language), rate = s$test_rate)
    },
    auto_fit_tr("{split}, test rate {rate}", language, split = auto_fit_tr(s$test_split_type, language), rate = s$test_rate)
  )
}

auto_fit_tidy_settings <- function(x, language = "en", data_frame = NULL) {
  s <- x$settings
  if (is.null(s)) return(auto_fit_tidy_empty("settings"))
  listed <- auto_fit_tidy_listed(x)
  metric_label <- if (s$metric %in% names(AUTO_FIT_METRIC_LABELS)) auto_fit_tr(AUTO_FIT_METRIC_LABELS[[s$metric]], language) else s$metric
  test_rows <- length(x$holdout_row_ids)
  # The data frame name is not known here. The rows after "Candidates evaluated" were added for
  # the PRD 12.1 table; the first eight keep their order for the report's earlier readers.
  rows_sampled <- if (isTRUE(x$sampled)) {
    auto_fit_tr("Yes ({used} of {total})", language, used = auto_fit_count_text(s$rows_used),
                total = auto_fit_count_text(s$rows_total))
  } else {
    auto_fit_tr("No", language)
  }
  count <- auto_fit_count_text
  out <- data.frame(
    item = vapply(AUTO_FIT_SETTINGS_ITEMS, auto_fit_tr, character(1), language = language, USE.NAMES = FALSE),
    value = c(s$target, paste(vapply(s$models, auto_fit_model_label, character(1), language = language, USE.NAMES = FALSE), collapse = ", "), metric_label, auto_fit_split_text(s, language),
              format(s$cv_folds), auto_fit_minutes_text(s$time_limit / AUTO_FIT_SECONDS_PER_MINUTE),
              count(s$rows_used), count(if (is.null(listed)) 0L else nrow(listed)),
              format(length(s$predictors)), count(s$rows_used - test_rows),
              count(test_rows), rows_sampled, format(s$trials_per_model),
              auto_fit_number_text(x$elapsed_seconds / AUTO_FIT_SECONDS_PER_MINUTE, AUTO_FIT_MINUTES_DECIMALS), format(s$seed)),
    stringsAsFactors = FALSE
  )
  # Rows removed for a missing target (PRD 6 step 1), at the end so the other rows keep their places.
  # A result without the count (an older package) or with none removed has no row.
  if (!is.null(s$rows_missing_target) && s$rows_missing_target > 0) {
    out <- rbind(out, data.frame(item = auto_fit_tr("Rows removed (missing target)", language),
                                 value = count(s$rows_missing_target), stringsAsFactors = FALSE))
  }
  # Several candidates at once (tam#41680); one at a time, or an older result without the field, has no row.
  if (!is.null(s$parallel_trials) && s$parallel_trials >= 2) {
    out <- rbind(out, data.frame(item = auto_fit_tr("Models tried at once", language),
                                 value = format(s$parallel_trials), stringsAsFactors = FALSE))
  }
  # An absent or empty name (a caller that does not know it) leaves the table without the row.
  if (is.null(data_frame) || length(data_frame) == 0 || is.na(data_frame[[1]]) || !nzchar(as.character(data_frame[[1]]))) return(out)
  # The data frame name comes from the caller; it is the first row (PRD 12.1).
  rbind(data.frame(item = auto_fit_tr("Data frame", language), value = as.character(data_frame)[[1]], stringsAsFactors = FALSE), out)
}

auto_fit_tidy_target_distribution <- function(x) {
  counts <- x$target_counts
  if (is.null(counts) || nrow(counts) == 0) return(auto_fit_tidy_empty("target_distribution", c("rows", "ratio")))
  totals <- stats::ave(counts$rows, counts$data_type, FUN = function(v) sum(v, na.rm = TRUE))
  data.frame(category = counts$category, data_type = counts$data_type, rows = as.integer(counts$rows),
             ratio = ifelse(totals > 0, counts$rows / totals, NA_real_), stringsAsFactors = FALSE)
}

auto_fit_tidy_target_statistics <- function(x) {
  stats <- x$target_statistics
  if (is.null(stats) || nrow(stats) == 0) return(auto_fit_tidy_empty("target_statistics", c("mean", "median", "sd", "rows")))
  data.frame(data_type = stats$data_type, mean = stats$mean, median = stats$median, sd = stats$sd,
             rows = as.integer(stats$rows), stringsAsFactors = FALSE)
}

auto_fit_tidy_checks <- function(x, language = "en") {
  tr <- function(text, ...) auto_fit_tr(text, language, ...)
  check <- function(name, result, message) data.frame(check = name, result = result, message = message, stringsAsFactors = FALSE)
  rows <- list()
  winner <- auto_fit_tidy_winner_row(x)
  holdout <- x$winner$score
  name <- tr("Overfitting")
  rows[[length(rows) + 1L]] <- if (is.null(winner)) {
    check(name, "info", tr("No candidate finished, so there is no best model to check."))
  } else if (is.null(holdout) || !is.finite(holdout)) {
    check(name, "info", tr("There are no test rows, so the CV score was not checked against a test score."))
  } else {
    # Only a test score worse than the CV score is a warning.
    worse_by <- (if (auto_fit_tidy_higher_is_better(x)) winner$cv_score - holdout else holdout - winner$cv_score) /
      max(abs(winner$cv_score), .Machine$double.eps)
    if (worse_by > AUTO_FIT_OVERFIT_TOLERANCE) {
      check(name, "warn", tr("The test score ({test}) is worse than the CV score ({cv}) by more than {pct}%.",
                             test = auto_fit_number_text(holdout, AUTO_FIT_CHECK_DECIMALS), cv = auto_fit_number_text(winner$cv_score, AUTO_FIT_CHECK_DECIMALS), pct = AUTO_FIT_OVERFIT_TOLERANCE * 100))
    } else {
      check(name, "pass", tr("CV and test scores are close."))
    }
  }
  s <- x$settings
  if (!is.null(s)) {
    name <- tr("Sampling")
    missing_target <- if (is.null(s$rows_missing_target)) 0 else s$rows_missing_target
    rows[[length(rows) + 1L]] <- if (isTRUE(x$sampled)) {
      check(name, "info", tr("Evaluated on {used} sampled rows ({total} in total).",
                             used = auto_fit_count_text(s$rows_used), total = auto_fit_count_text(s$rows_total)))
    } else if (missing_target > 0) {
      # Not "all rows": the rows without a target were removed (PRD 6 step 1); the next check counts them.
      check(name, "pass", tr("No sampling: all {used} rows with a target value were used.", used = auto_fit_count_text(s$rows_used)))
    } else {
      check(name, "pass", tr("All {used} rows were used.", used = auto_fit_count_text(s$rows_used)))
    }
    if (missing_target > 0) {
      rows[[length(rows) + 1L]] <- check(tr("Missing target"), "info",
                                         tr("{n} rows with a missing target were removed before the run.",
                                            n = auto_fit_count_text(missing_target)))
    }
    # The rows differ only when a listed candidate keeps them with a missing flag (design C8).
    missing <- s$rows_with_missing_numeric
    flagged <- any(vapply(x$recipes, function(r) any(vapply(r$features, function(f) f$kind == "missing_flag", logical(1))), logical(1)))
    name <- tr("Rows evaluated")
    rows[[length(rows) + 1L]] <- if (!is.null(missing) && missing > 0 && flagged) {
      check(name, "warn", tr("The baseline was scored on {n} fewer rows.", n = auto_fit_count_text(missing)))
    } else {
      check(name, "pass", tr("Every candidate was scored on the same rows."))
    }
  }
  lb <- x$leaderboard
  status <- if (is.null(lb) || nrow(lb) == 0 || !"status" %in% names(lb)) character(0) else lb$status
  n_error <- sum(status == "error")
  name <- tr("Failed candidates")
  rows[[length(rows) + 1L]] <- if (n_error > 0) {
    check(name, "warn", tr("{n} candidates failed and are not ranked.", n = auto_fit_count_text(n_error)))
  } else {
    check(name, "pass", tr("No candidate failed."))
  }
  n_cut <- sum(status == "incomplete")
  name <- tr("Time limit")
  # The time limit can also end a run with no candidate cut: the start gate left the rest unstarted.
  rows[[length(rows) + 1L]] <- if (isTRUE(x$cancelled) || n_cut > 0 || identical(x$end_reason, "time_limit")) {
    message <- c(tr("The run stopped before every trial ran; {n} candidates were cut short and are not listed.", n = auto_fit_count_text(n_cut)),
                 auto_fit_cut_reason_texts(lb, status, language))
    check(name, "info", paste(message, collapse = if (identical(language, "ja")) "" else " "))
  } else {
    check(name, "pass", tr("Every trial finished within the time limit."))
  }
  # Asked for workers, but the candidates ran one at a time (tam#41680 spec 2.7).
  if (!is.null(s) && !is.null(s$parallel_fallback_reason) && !is.na(s$parallel_fallback_reason) &&
      identical(as.integer(s$parallel_trials), 1L)) {
    rows[[length(rows) + 1L]] <- check(tr("Parallel run"), "info",
                                       tr("Ran the candidates one at a time because the parallel workers could not be used."))
  }
  rows <- c(rows, auto_fit_checks_spec17(x, winner, language), auto_fit_checks_model_failures(x, language))
  do.call(rbind, rows)
}

#' How many incomplete candidates stopped for each reason (tam#41680), one sentence per reason that
#' occurred; none for an older result without the incomplete_reason column.
#' @param lb The leaderboard; status its status column.
#' @noRd
auto_fit_cut_reason_texts <- function(lb, status, language = "en") {
  tr <- function(text, ...) auto_fit_tr(text, language, ...)
  reasons <- auto_fit_tidy_col(lb, "incomplete_reason", NA_character_)[status == "incomplete"]
  count <- function(reason) sum(reasons %in% reason)
  c(if (count("time_limit") > 0) tr("{n} were running when the time limit was reached.", n = auto_fit_count_text(count("time_limit"))),
    if (count("budget_cap") > 0) tr("{n} were stopped early by the iteration or tree limit that keeps a fit within the time left.",
                                    n = auto_fit_count_text(count("budget_cap"))),
    if (count("stopped") > 0) tr("{n} were running when the run was stopped.", n = auto_fit_count_text(count("stopped"))))
}

#' One check row.
#' @noRd
auto_fit_check_row <- function(name, result, message) {
  data.frame(check = name, result = result, message = message, stringsAsFactors = FALSE)
}

#' The PRD 17 checks of the winner: improvement against the noise, leak suspicion, a date
#' column with a random split, and a test score far from the CV score. Each is a check row
#' (the date and gap checks may be absent).
#' @noRd
auto_fit_checks_spec17 <- function(x, winner, language = "en") {
  rows <- list(auto_fit_check_improvement(x, winner, language), auto_fit_check_leak(x, winner, language))
  s <- x$settings
  dates <- s$date_predictors
  if (length(dates) > 0 && s$test_split_type %in% AUTO_FIT_RANDOM_SPLITS) {
    rows[[length(rows) + 1L]] <- auto_fit_check_row(
      auto_fit_tr("Date column", language), "info",
      auto_fit_tr("The date column {columns} is used with a {split} split. To predict future rows, use the ordered split with the date column as its order column: it tests on the latest rows, which gives a more realistic test score.",
                  language, columns = paste(dates, collapse = ", "), split = auto_fit_tr(s$test_split_type, language)))
  }
  gap <- auto_fit_check_gap(x, winner, language)
  if (!is.null(gap)) rows[[length(rows) + 1L]] <- gap
  rows
}

#' A warn when the winner's test score is more than AUTO_FIT_GAP_TOLERANCE of its CV score away
#' from it, in either direction (the test rows may differ from the training rows). NULL when the
#' scores are close or there is no test score: the Overfitting check already says "close".
#' @noRd
auto_fit_check_gap <- function(x, winner, language = "en") {
  holdout <- x$winner$score
  if (is.null(winner) || is.null(holdout) || !is.finite(holdout) || !is.finite(winner$cv_score)) return(NULL)
  gap <- abs(holdout - winner$cv_score) / max(abs(winner$cv_score), .Machine$double.eps)
  if (gap <= AUTO_FIT_GAP_TOLERANCE) return(NULL)
  auto_fit_check_row(auto_fit_tr("Test vs CV gap", language), "warn",
                     auto_fit_tr("The test rows may differ from the training rows (for example a change over time). Try an order or group split.", language))
}

#' Is the winner's CV improvement over the best baseline larger than that baseline's CV SD (PRD 17)?
#' @noRd
auto_fit_check_improvement <- function(x, winner, language = "en") {
  tr <- function(text, ...) auto_fit_tr(text, language, ...)
  name <- tr("Improvement vs noise")
  if (is.null(winner)) return(auto_fit_check_row(name, "info", tr("No candidate finished, so there is no improvement to compare.")))
  ranked <- auto_fit_tidy_ranked(x)
  baselines <- ranked[ranked$kind == "baseline", , drop = FALSE]
  if (nrow(baselines) == 0) return(auto_fit_check_row(name, "info", tr("No baseline finished, so the improvement could not be compared.")))
  if (winner$kind == "baseline") {
    return(auto_fit_check_row(name, "info", tr("The default settings with the original columns won, so there is no improvement to compare.")))
  }
  base_score <- baselines$cv_score[[1]] # The best baseline: ranked rows are best first.
  improvement <- if (auto_fit_tidy_higher_is_better(x)) winner$cv_score - base_score else base_score - winner$cv_score
  noise <- baselines$cv_sd[[1]] # The noise of the default settings the winner is compared with.
  if (!is.finite(improvement) || !is.finite(noise)) {
    return(auto_fit_check_row(name, "info", tr("The spread between folds is not available, so the improvement could not be compared.")))
  }
  improvement_text <- auto_fit_number_text(improvement, AUTO_FIT_CHECK_DECIMALS)
  noise_text <- auto_fit_number_text(noise, AUTO_FIT_CHECK_DECIMALS)
  if (improvement > noise) {
    auto_fit_check_row(name, "pass", tr("The improvement over the default settings is larger than the variation between folds (improvement {improvement}, SD between folds {sd})",
                                        improvement = improvement_text, sd = noise_text))
  } else {
    auto_fit_check_row(name, "warn", tr("The improvement over the default settings is within the noise of the cross validation (improvement {improvement}, SD between folds {sd})",
                                        improvement = improvement_text, sd = noise_text))
  }
}

#' Does a column look like it leaks the answer: a near perfect score, or one feature with
#' more than half of the total importance?
#' @noRd
auto_fit_check_leak <- function(x, winner, language = "en") {
  tr <- function(text, ...) auto_fit_tr(text, language, ...)
  name <- tr("Leak suspicion")
  if (is.null(winner)) return(auto_fit_check_row(name, "info", tr("No candidate finished, so there is nothing to check.")))
  scores <- c(winner$cv_score, x$winner$score)
  scores <- scores[is.finite(scores)]
  perfect <- x$metric$name %in% AUTO_FIT_LEAK_METRICS && length(scores) > 0 && max(scores) >= AUTO_FIT_LEAK_SCORE
  imp <- x$winner$importance
  top <- NULL
  share <- NA_real_
  if (is.data.frame(imp) && all(c("variable", "importance") %in% names(imp))) {
    values <- pmax(imp$importance, 0)
    ok <- is.finite(values)
    if (sum(ok) >= 2 && sum(values[ok]) > 0) {
      share <- max(values[ok]) / sum(values[ok])
      top <- as.character(imp$variable[ok][[which.max(values[ok])]])
    }
  }
  dominant <- !is.na(share) && share > AUTO_FIT_LEAK_IMPORTANCE_SHARE
  if (!perfect && !dominant) return(auto_fit_check_row(name, "pass", tr("No column looks like it leaks the answer.")))
  reasons <- c(
    if (perfect) tr("The {metric} is {score}, which is close to perfect", metric = tr(AUTO_FIT_METRIC_LABELS[[x$metric$name]]),
                    score = auto_fit_number_text(max(scores), AUTO_FIT_CHECK_DECIMALS)),
    if (dominant) tr("'{column}' has {pct}% of the total importance", column = top, pct = auto_fit_number_text(share * 100, AUTO_FIT_PERCENT_DECIMALS))
  )
  # Quoted with the language's own marks: a backtick shows as a stray mark in a table cell.
  suspect <- if (is.null(top)) tr("no column") else if (identical(language, "ja")) paste0("\u300c", top, "\u300d") else paste0("'", top, "'")
  auto_fit_check_row(name, "warn", tr("{reasons}. Check that {suspect} is not a value that is only known after the outcome.",
                                      reasons = paste(reasons, collapse = tr("; ")), suspect = suspect))
}

#' A warn per model with failed trials, or with no trial at all (the package could not load).
#' @noRd
auto_fit_checks_model_failures <- function(x, language = "en") {
  tr <- function(text, ...) auto_fit_tr(text, language, ...)
  name <- tr("Model failures")
  lb <- x$leaderboard
  has_rows <- !is.null(lb) && nrow(lb) > 0 && all(c("model", "status") %in% names(lb))
  models <- if (!is.null(x$settings$models)) x$settings$models else if (has_rows) unique(lb$model) else character(0)
  # Models left out because their package could not be loaded (PRD 17); older results have no field.
  unavailable <- lapply(x$settings$unavailable_models, function(model_name) {
    auto_fit_check_row(name, "warn", tr("{model}: the package could not be loaded, so the model was left out of the run.",
                                        model = auto_fit_model_label(model_name, language)))
  })
  rows <- lapply(models, function(model_name) {
    label <- auto_fit_model_label(model_name, language)
    trials <- if (has_rows) lb[lb$model == model_name & lb$status != "incomplete", , drop = FALSE] else NULL
    n_trials <- if (is.null(trials)) 0L else nrow(trials)
    if (n_trials == 0) {
      return(auto_fit_check_row(name, if (isTRUE(x$cancelled)) "info" else "warn",
                                tr("{model}: package unavailable or no trial ran, model not checked.", model = label)))
    }
    failed <- trials[trials$status == "error", , drop = FALSE]
    if (nrow(failed) == 0) return(NULL)
    reason <- failed$error[!is.na(failed$error)]
    reason <- if (length(reason) == 0) "" else {
      paste0(" ", tr("Reason: {reason}", reason = substr(gsub("[\r\n]+", " ", reason[[1]]), 1, AUTO_FIT_CHECK_ERROR_CHARS)))
    }
    summary_text <- if (nrow(failed) == n_trials) {
      tr("{model}: all trials failed ({n} of {total}).", model = label, n = n_trials, total = n_trials)
    } else {
      tr("{model}: {n} of {total} trials failed.", model = label, n = nrow(failed), total = n_trials)
    }
    auto_fit_check_row(name, "warn", paste0(summary_text, reason))
  })
  c(unavailable, Filter(Negate(is.null), rows))
}

#' The five main numbers of the report's summary (PRD 12.1): the winner, its CV score, its test
#' score, its improvement over the best default-settings baseline, and how many candidates were
#' evaluated in how long. One row per number, always all five keys; a number the run does not
#' have is NA in value and value_text.
#' @noRd
auto_fit_tidy_summary_numbers <- function(x, language = "en") {
  tr <- function(text, ...) auto_fit_tr(text, language, ...)
  winner <- auto_fit_tidy_winner_row(x)
  # Fixed decimals, so "0.858 +/- 0.006" (PRD 12.1), never 3 significant digits ("0.0306").
  digits <- function(v) auto_fit_number_text(v, AUTO_FIT_SUMMARY_DECIMALS)
  winner_text <- NA_character_
  cv_value <- NA_real_
  cv_text <- NA_character_
  improvement <- NA_real_
  if (!is.null(winner)) {
    model_label <- auto_fit_model_label(winner$model, language)
    with_features <- !identical(winner$kind, "baseline") && isTRUE(auto_fit_tidy_col(winner, "feature_set_size", 0L)[[1]] > 0)
    winner_text <- tr("{model} ({features})", model = model_label,
                      features = if (with_features) tr("With automatic features") else tr("Original columns"))
    cv_value <- winner$cv_score
    cv_text <- if (is.finite(winner$cv_sd)) {
      paste0(digits(winner$cv_score), " ", AUTO_FIT_PLUS_MINUS, " ", digits(winner$cv_sd))
    } else {
      digits(winner$cv_score)
    }
    ranked <- auto_fit_tidy_ranked(x)
    baselines <- ranked[ranked$kind == "baseline", , drop = FALSE]
    if (nrow(baselines) > 0) {
      # The best baseline: ranked rows are best first. Positive is better, in the run's direction.
      base_score <- baselines$cv_score[[1]]
      improvement <- if (auto_fit_tidy_higher_is_better(x)) winner$cv_score - base_score else base_score - winner$cv_score
    }
  }
  test_value <- if (is.null(winner) || is.null(x$winner$score) || !is.finite(x$winner$score)) NA_real_ else x$winner$score
  listed <- auto_fit_tidy_listed(x)
  n_candidates <- if (is.null(listed)) 0L else nrow(listed)
  minutes <- if (is.null(x$elapsed_seconds)) NA_real_ else x$elapsed_seconds / AUTO_FIT_SECONDS_PER_MINUTE
  time_text <- if (is.na(minutes)) {
    tr("{n} candidates", n = n_candidates)
  } else {
    tr("{n} candidates, {minutes} minutes", n = n_candidates, minutes = auto_fit_number_text(minutes, AUTO_FIT_MINUTES_DECIMALS))
  }
  out <- data.frame(
    key = c("winner", "cv_score", "test_score", "improvement", "candidates_and_time"),
    label = c(tr("Best model"), tr("CV score"), tr("Test score"), tr("Improvement over default settings"), tr("Candidates and time")),
    value = c(NA_real_, cv_value, test_value, improvement, as.numeric(n_candidates)),
    value_text = c(winner_text, cv_text, if (is.na(test_value)) NA_character_ else digits(test_value),
                   if (is.na(improvement)) NA_character_ else digits(improvement), time_text),
    stringsAsFactors = FALSE
  )
  # How the run ended, for tam's completion bar. The text is the code itself ("trials_done",
  # "time_limit", "stopped"), never translated. Results from an older package have none.
  if (is.character(x$end_reason) && length(x$end_reason) == 1 && !is.na(x$end_reason)) {
    out[nrow(out) + 1L, ] <- list("end_reason", tr("How the run ended"), NA_real_, x$end_reason)
  }
  out
}
