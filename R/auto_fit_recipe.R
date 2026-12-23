# The recipe of an Auto Fit leaderboard row: the model call that "create analytics"
# runs to reproduce the row's holdout fit (tam#41427 PRD 13, AC4, design R-5).

# R function each Auto Fit model runs (the names of auto_fit_model_function's functions).
AUTO_FIT_MODEL_FUNCTION_NAMES <- c(xgboost = "exp_xgboost", lightgbm = "exp_lightgbm",
                                   catboost = "exp_catboost", random_forest = "calc_feature_imp")

# Args a recipe always carries even when the candidate left them at the R formal default:
# tam's command generator sends its own value for each of them otherwise (C12).
AUTO_FIT_RECIPE_DEFAULT_ARGS <- list(
  xgboost = c("nrounds", "eta"),
  lightgbm = c("nrounds", "learning_rate"),
  catboost = c("iterations", "learning_rate"),
  random_forest = character(0)
)

# Args of the engine's model call that are not part of the recipe args: split and
# features sit at the recipe's top level, and score_only only speeds up the search.
AUTO_FIT_RECIPE_NON_ARGS <- c("split", "features", "score_only")

#' The settings of a candidate's holdout fit: its search params plus, for the boosters,
#' nrounds_fixed, the median of the round counts early stopping chose in its CV folds.
#' @param recipe One element of the recipes of an exp_auto_fit result.
#' @noRd
auto_fit_holdout_params <- function(recipe) {
  params <- recipe$params
  if (recipe$model %in% c("xgboost", "lightgbm", "catboost")) {
    cv_rounds <- if (is.null(recipe$cv_rounds)) 10 else recipe$cv_rounds
    params$nrounds_fixed <- max(1L, as.integer(stats::median(cv_rounds)))
  }
  params
}

#' The recipe of one Auto Fit candidate, as a list.
#' @param x An exp_auto_fit result.
#' @param candidate A candidate_index of x's leaderboard.
#' @return list(function, args, split, features, expected); see auto_fit_recipe_args.
#' @noRd
auto_fit_recipe <- function(x, candidate) {
  if (!inherits(x, "auto_fit_result")) stop("x must be an exp_auto_fit result.")
  if (isTRUE(x$partial) || length(x$recipes) == 0 || is.null(x$split) || is.null(x$max_nrow) || is.null(x$seed)) {
    stop("This Auto Fit result has no recipes: the run did not finish.")
  }
  if (!is.numeric(candidate) || length(candidate) != 1 || is.na(candidate) ||
      candidate != base::floor(candidate) || candidate < 1 || candidate > length(x$recipes)) {
    stop("candidate must be one candidate_index between 1 and ", length(x$recipes), ".")
  }
  row <- x$leaderboard[x$leaderboard$candidate_index == candidate, , drop = FALSE]
  if (nrow(row) != 1 || row$status[[1]] != "ok") {
    stop("Candidate ", candidate, " did not finish its cross-validation (status ",
         if (nrow(row) == 1) row$status[[1]] else "unknown", "), so it has no recipe.")
  }
  recipe <- x$recipes[[candidate]]
  fn_name <- AUTO_FIT_MODEL_FUNCTION_NAMES[[recipe$model]]
  # The same args the engine's holdout fit passes (auto_fit_evaluate_holdout).
  # target_type is NULL for a result made before it was kept: its fits stopped on the models' default metric.
  args <- auto_fit_model_args(recipe$model, auto_fit_holdout_params(recipe), NULL, NULL, recipe$seed, x$max_nrow,
                              target_type = x$settings$target_type)
  args <- args[setdiff(names(args), AUTO_FIT_RECIPE_NON_ARGS)]
  defaults <- formals(get(fn_name, mode = "function"))
  for (name in setdiff(AUTO_FIT_RECIPE_DEFAULT_ARGS[[recipe$model]], names(args))) {
    args[[name]] <- eval(defaults[[name]])
  }
  is_winner <- !is.null(x$winner_recipe) && isTRUE(row$rank[[1]] == 1)
  list(
    `function` = fn_name,
    args = args,
    split = c(x$split, list(prepare = list(max_nrow = x$max_nrow, seed = x$seed)),
              # A result made before the short date part names (17.0.19 and older) replays its original names.
              if (identical(x$settings$date_part_names, DATE_PART_NAMES_SHORT)) stats::setNames(list(DATE_PART_NAMES_SHORT), DATE_PART_NAMES_SPLIT_FIELD)),
    features = if (is.null(recipe$features)) list() else recipe$features,
    expected = list(metric = x$metric$name, column = AUTO_FIT_METRICS[[x$metric$name]]$column,
                    holdout_score = if (is_winner) x$winner$score else NULL)
  )
}

#' The model call that reproduces an Auto Fit candidate
#'
#' "Create analytics" from a leaderboard row calls `function` on the data given to
#' exp_auto_fit, as it is, with the predictors, args, split (including prepare) and
#' features. The model function sees split$prepare and runs the same data preparation as
#' exp_auto_fit (auto_fit_prepare_data: seeded sampling to max_nrow, rows with an NA target
#' removed) before it resolves the split, so no separate preparation step is needed. That fit
#' trains and tests on the rows the engine's holdout fit used, with the same settings and
#' seed, so it reproduces the candidate's holdout score (tam#41427 AC4, D18).
#' The model functions that understand split$prepare are exp_xgboost, exp_lightgbm,
#' exp_catboost and calc_feature_imp; an older exploratory package rejects it as an unknown
#' split field (see auto_fit_prepare_in_model).
#'
#' @param x An exp_auto_fit result.
#' @param candidate A candidate_index of x's leaderboard (not a leaderboard row position).
#'   Only an ok candidate has a recipe.
#' @return JSON text with numbers at full precision:
#'   \itemize{
#'     \item function: exp_xgboost, exp_lightgbm, exp_catboost or calc_feature_imp.
#'     \item args: every setting of the fit: the candidate's params, seed (the seed of its
#'       holdout fit), nrounds_fixed, watchlist_rate and early_stopping_rounds (od_wait for
#'       CatBoost) for the boosters, eval_metric_multiclass (the early-stopping metric) for XGBoost
#'       and LightGBM on a multiclass target, the round count and learning rate even at their defaults,
#'       and max_nrow (Auto Fit's own), so the model does not sample the prepared rows again.
#'     \item split: method, test_rate, seed, group_col or split_col, prepare
#'       (max_nrow and seed), and date_part_names ("short") for a result whose fits named date
#'       parts like the column settings dialog. Pass it to the model whole, prepare included.
#'     \item features: the automatic feature definitions, [] for none.
#'     \item expected: metric, column (of rf_evaluation_training_and_test) and holdout_score,
#'       which is null except for the winner.
#'   }
#' @export
auto_fit_recipe_args <- function(x, candidate) {
  # 17 significant digits: digits = NA writes 15, which changes about 9 in 10 drawn settings.
  json <- jsonlite::toJSON(auto_fit_recipe(x, candidate), auto_unbox = TRUE, digits = I(17),
                           null = "null", na = "null")
  as.character(json)
}

#' Take a model's split or features argument as a list or as JSON text.
#'
#' tam sends both as JSON text (the recipe's split, prepare included, and its features).
#' An empty features array is NULL, which is how the engine passes "no features".
#' @param value NULL, a list, or one string of JSON.
#' @param arg "split" or "features", for the error messages.
#' @return NULL or a list.
#' @noRd
parse_model_spec_arg <- function(value, arg) {
  if (is.null(value) || is.list(value)) return(value)
  expected <- if (arg == "features") "a list of feature definitions" else "a list with a method field"
  if (!is.character(value) || length(value) != 1 || is.na(value)) {
    stop(arg, " must be NULL, ", expected, ", or JSON text of one.")
  }
  parsed <- tryCatch(jsonlite::fromJSON(value, simplifyVector = FALSE), error = function(e) {
    stop(arg, " is not valid JSON (it must be NULL, ", expected, ", or JSON text of one): ",
         conditionMessage(e), call. = FALSE)
  })
  if (arg == "features") {
    if (is.null(parsed) || length(parsed) == 0) return(NULL)
    if (!is.null(names(parsed))) stop("features JSON must be an array of feature definitions.")
    return(lapply(parsed, function(def) {
      if (is.list(def$params)) def$params <- lapply(def$params, json_array_to_vector)
      def
    }))
  }
  if (!is.list(parsed) || is.null(names(parsed))) stop("split JSON must be an object with a method field.")
  parsed <- parsed[!vapply(parsed, is.null, logical(1))]
  lapply(parsed, json_array_to_vector)
}

#' A JSON array of scalars, which fromJSON(simplifyVector = FALSE) leaves as a list, as a vector.
#' @noRd
json_array_to_vector <- function(value) {
  if (is.list(value) && is.null(names(value)) && length(value) > 0 &&
      all(vapply(value, function(v) is.atomic(v) && length(v) == 1, logical(1)))) {
    unlist(value)
  } else {
    value
  }
}

#' Whether this exploratory package runs split$prepare inside the model functions.
#'
#' tam calls this before it creates an analytics from a leaderboard row: when it is absent
#' (an older package) tam keeps the older flow with a separate preparation step.
#' @return TRUE.
#' @export
auto_fit_prepare_in_model <- function() TRUE
