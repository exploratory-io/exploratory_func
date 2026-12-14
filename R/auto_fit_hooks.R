# What the Auto Fit background runner (tam#41427 D3) reads while a run is going on: the
# extra leaderboard row fields, the phase announcements, and a result built from the
# streamed rows when the run ended without its own result.

# The main settings shown in a leaderboard row's params_summary, per model (PRD 12.2).
AUTO_FIT_PARAMS_SUMMARY_KEYS <- list(
  xgboost = c("max_depth", "eta", "subsample"),
  lightgbm = c("num_leaves", "learning_rate", "min_data_in_leaf"),
  catboost = c("depth", "learning_rate", "l2_leaf_reg"),
  random_forest = c("ntree", "mtry", "nodesize", "max.depth")
)
AUTO_FIT_PARAMS_SUMMARY_DIGITS <- 3

# Column types of a leaderboard row, which a JSON round trip of a progress row loses.
AUTO_FIT_ROW_TYPES <- list(
  candidate_index = as.integer, model = as.character, kind = as.character, metric = as.character,
  higher_is_better = as.logical, cv_score = as.numeric, cv_sd = as.numeric, folds = as.integer,
  elapsed_seconds = as.numeric, finished_seconds = as.numeric, status = as.character,
  error = as.character, incomplete_reason = as.character, params_summary = as.character, feature_set_size = as.integer, rounds = as.integer
)

#' The leaderboard row fields that describe a candidate's settings (D3 gap E2).
#' @param model_name The candidate's model.
#' @param params The candidate's settings; empty for the defaults.
#' @param feature_specs The candidate's automatic feature specs; NULL for the original columns.
#' @param cv_rounds The round count early stopping chose in each fold; empty or NA without one.
#' @return A one-row data frame: params_summary ("max_depth 7, eta 0.0512, subsample 0.81, rounds 41"),
#'   feature_set_size (0 = original columns) and rounds (the count the recipe's holdout fit trains, or NA).
#' @noRd
auto_fit_row_details <- function(model_name, params, feature_specs, cv_rounds) {
  rounds <- if (length(cv_rounds) == 0 || all(is.na(cv_rounds))) {
    NA_integer_
  } else {
    max(1L, as.integer(stats::median(cv_rounds, na.rm = TRUE))) # As auto_fit_evaluate_holdout sets nrounds_fixed.
  }
  # A setting the candidate leaves out runs at the model function's formal default, so the cell shows
  # that value: a default-settings Random Forest would otherwise show an empty cell.
  values <- auto_fit_params_with_formals(model_name, params)
  keys <- AUTO_FIT_PARAMS_SUMMARY_KEYS[[model_name]]
  keys <- keys[vapply(keys, function(key) !is.null(values[[key]]), logical(1))]
  parts <- vapply(keys, function(key) {
    paste(key, auto_fit_param_text(values[[key]], AUTO_FIT_PARAMS_SUMMARY_DIGITS))
  }, character(1), USE.NAMES = FALSE)
  if (!is.na(rounds)) parts <- c(parts, paste("rounds", rounds))
  data.frame(params_summary = paste(parts, collapse = ", "), feature_set_size = length(feature_specs),
             rounds = rounds, stringsAsFactors = FALSE)
}

#' The candidate's settings, with each summary setting it leaves out filled in from the model function's
#' formal default (NULL formals, such as Random Forest's mtry, stay out).
#' @noRd
auto_fit_params_with_formals <- function(model_name, params) {
  defaults <- formals(auto_fit_model_function(model_name))
  for (key in setdiff(AUTO_FIT_PARAMS_SUMMARY_KEYS[[model_name]], names(params))) {
    if (key %in% names(defaults)) {
      value <- eval(defaults[[key]])
      if (!is.null(value)) params[[key]] <- value
    }
  }
  params
}

#' Tell phase_callback that a phase starts (D3 gap E3).
#' @param run The run context built in exp_auto_fit.
#' @param phase "plan", "feature_selection" or "holdout".
#' @param model_name The model the phase fits (NA for "plan").
#' @param plan For "plan" only: list(models, trials_per_model, cv_folds, n_tasks, concurrency), for the
#'   run-time estimate (tam#41680).
#' An error in the callback is dropped: an announcement must never fail the run (tam#41680 spec 2.9).
#' @noRd
auto_fit_announce_phase <- function(run, phase, model_name, plan = NULL) {
  if (is.null(run$phase_callback)) return(invisible(NULL))
  info <- list(phase = phase, model = model_name)
  if (!is.null(plan)) info$plan <- plan
  tryCatch(run$phase_callback(info), error = function(e) NULL)
  invisible(NULL)
}

#' Build an Auto Fit result from the rows a run streamed, when the run has no result of its own
#'
#' A run that was stopped hard, or whose process died, leaves only the rows its
#' progress_callback received. This ranks them with the rule exp_auto_fit uses, so the
#' caller does not repeat that rule (tam#41427 D3 gap E6).
#'
#' @param rows A list of progress rows as progress_callback received them, also after a
#'   JSON round trip that turned NA into NULL, or a data frame of them.
#' @return An auto_fit_result with the ranked leaderboard and no winner, recipes, holdout
#'   score, split or folds. partial and cancelled are TRUE.
#' @export
auto_fit_partial_result <- function(rows) {
  if (!is.data.frame(rows)) {
    rows <- dplyr::bind_rows(lapply(rows, function(row) {
      as.data.frame(lapply(row, function(value) if (is.null(value)) NA else value),
                    stringsAsFactors = FALSE, check.names = FALSE)
    }))
  }
  leaderboard <- data.frame()
  metric <- list(name = NA_character_, higher_is_better = NA)
  if (nrow(rows) > 0) {
    for (col in intersect(names(AUTO_FIT_ROW_TYPES), names(rows))) rows[[col]] <- AUTO_FIT_ROW_TYPES[[col]](rows[[col]])
    rows <- rows[, setdiff(names(rows), c("trial", "rank", "holdout_score")), drop = FALSE]
    metric <- list(name = rows$metric[[1]], higher_is_better = rows$higher_is_better[[1]])
    leaderboard <- auto_fit_rank_leaderboard(as.data.frame(rows), metric$higher_is_better)
    leaderboard$holdout_score <- NA_real_
  }
  result <- list(
    leaderboard = leaderboard,
    winner = list(score = NA_real_, metrics = data.frame()),
    winner_recipe = NULL,
    recipes = list(),
    metric = metric,
    feature_description = data.frame(),
    split = NULL,
    holdout_row_ids = numeric(0),
    fold_row_ids = list(),
    sampled = NA,
    elapsed_seconds = if (nrow(leaderboard) == 0) 0 else max(leaderboard$finished_seconds, na.rm = TRUE),
    cancelled = TRUE,
    end_reason = "stopped",
    partial = TRUE
  )
  class(result) <- c("auto_fit_result", "list")
  result
}
