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
