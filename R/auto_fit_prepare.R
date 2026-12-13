#' Prepare data the way Auto Fit does before it splits it
#'
#' exp_auto_fit() calls this before it picks the holdout rows, so an analytics
#' created from a leaderboard row can run it on the same input, with the same
#' max_nrow and seed, and then call the model function with the run's split.
#' The model then trains and tests on the same rows as the engine (tam#41427 AC4).
#'
#' @param df Data frame given to exp_auto_fit.
#' @param target Target column, supplied as a bare name.
#' @param max_nrow Maximum number of rows. Larger data is sampled with the seed,
#'   keeping the input row order.
#' @param seed Seed of the sampling. The caller's random number state is restored.
#' @return df with the sampled rows, the rows with an NA target removed, and a
#'   .row_id column numbering the remaining rows from 1.
#' @export
auto_fit_prepare_data <- function(df, target, max_nrow = 50000, seed = 1) {
  target_col <- tidyselect::vars_select(names(df), !!rlang::enquo(target))
  data <- df
  if (auto_fit_is_sampled(df, max_nrow)) {
    keep <- with_split_seed(seed, sample.int(nrow(data), max_nrow))
    data <- data[sort(keep), , drop = FALSE]
  }
  data <- data[!is.na(data[[target_col]]), , drop = FALSE]
  data[[ROW_ID_COL]] <- seq_len(nrow(data))
  data
}

#' Whether auto_fit_prepare_data() draws a sample of df: only when df has more rows than max_nrow.
#' Rows removed for a missing target are not sampling.
#' @param df The data frame passed to exp_auto_fit.
#' @param max_nrow Maximum number of rows.
#' @return TRUE or FALSE.
#' @noRd
auto_fit_is_sampled <- function(df, max_nrow) {
  nrow(df) > max_nrow
}

#' Run the preparation a split asks for (split$prepare) inside a model function
#'
#' An analytics created from an Auto Fit leaderboard row passes the raw data frame and
#' the recipe's split, which carries prepare = list(max_nrow, seed). The model calls this
#' right after it parses split, so it trains and tests on the rows the engine used:
#' auto_fit_prepare_data() (seeded sampling, NA-target removal, .row_id), then the usual
#' split resolution on the prepared frame, the same order exp_auto_fit() runs (AC4, D18).
#' The model's own cleanup still runs after this, as it does in the engine's own fits. The
#' recipe's args carry Auto Fit's max_nrow, so the model's own sampling keeps every prepared
#' row, as in the engine's fits. .row_id is never a predictor (exclude_split_predictors) and never an
#' output column. Preparation belongs to training only: add_prediction() on new data does
#' not sample, as it never sees the split.
#' @param df The data frame given to the model function.
#' @param split NULL or a split list (see parse_model_spec_arg).
#' @param target_col Target column name.
#' The split's date_part_names field (the short date part names Auto Fit uses, R/date_part_names.R)
#' comes off here too, before the split is validated.
#' @return list(df, split, short_date_part_names): df is prepared and split has no prepare when
#'   split$prepare was given; both are returned unchanged otherwise. short_date_part_names is TRUE
#'   when split$date_part_names asked for the short names.
#' @noRd
apply_split_prepare <- function(df, split, target_col) {
  names_ret <- take_split_date_part_names(split)
  split <- names_ret$split
  if (!is.list(split) || is.null(split$prepare)) {
    return(list(df = df, split = split, short_date_part_names = names_ret$short))
  }
  prepare <- split$prepare
  valid_number <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x)
  if (!is.list(prepare) || !valid_number(prepare$max_nrow) || prepare$max_nrow < 1 ||
      !valid_number(prepare$seed)) {
    stop("split$prepare must be a list with max_nrow (a number of at least 1) and seed (a number).")
  }
  if (dplyr::is_grouped_df(df)) stop("split$prepare cannot be used on a grouped data frame.")
  split$prepare <- NULL
  list(df = auto_fit_prepare_data(df, !!rlang::sym(target_col), max_nrow = prepare$max_nrow, seed = prepare$seed),
       split = split, short_date_part_names = names_ret$short)
}
