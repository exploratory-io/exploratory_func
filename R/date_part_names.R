# Names and values of the date parts the model preprocessing makes from a date or date-time
# predictor (preprocess_regression_data_after_sample in R/build_lm.R).
#
# Two naming rules exist. Every analytics keeps the original one (<date>_abs_time, <date>_w_,
# <date>_day_of_month, ...). Auto Fit and the analytics created from its candidates use the
# rule of the column settings dialog of the other analytics (tam Viz.FUNCTION short_suffix:
# <date>_y, <date>_m, <date>_dom, <date>_dow, ...), tam#41427. They ask for it with
# split$date_part_names = "short", which apply_split_prepare() takes off the split.

# The parts in the order the preprocessing adds them; hr only for a date-time.
DATE_PARTS <- c("abs", "dow", "dom", "doy", "m", "y", "hr")

# The original names: <date><suffix>.
DATE_PART_LEGACY_SUFFIXES <- c(abs = "_abs_time", dow = "_w_", dom = "_day_of_month", doy = "_day_of_year",
                               m = "_m_", y = "_year", hr = "_hour")

# The column settings dialog's names: <date>_<suffix>. "Absolute Time" is abs, "Day of Week" dow,
# "Day of Month" dom, "Day of Year" doy, "Month" m, "Year" y and "Hour" hr.
DATE_PART_SHORT_SUFFIXES <- c(abs = "_abs", dow = "_dow", dom = "_dom", doy = "_doy", m = "_m", y = "_y", hr = "_hr")

# The split field that asks for the short names, and its one value.
DATE_PART_NAMES_SPLIT_FIELD <- "date_part_names"
DATE_PART_NAMES_SHORT <- "short"

#' The date parts of a date or date-time vector, as the model preprocessing makes them.
#' @param x A Date or POSIXct vector.
#' @return A named list in DATE_PARTS order (hr only for POSIXct).
#' @noRd
date_part_values <- function(x) {
  parts <- list(
    abs = as.numeric(x),
    # Unordered factors: for an ordered factor lm/glm takes polynomial terms (Linear, Quadratic, ...), which
    # we do not want. Reference: https://hlplab.wordpress.com/2008/01/28/the-mysterious-l-q-and-c/
    dow = factor(lubridate::wday(x, label = TRUE), ordered = FALSE),
    # lubridate::day returns integer. mmpf::marginalPrediction (partial dependence) fails on integer data
    # with grid points that are not integer.
    dom = as.numeric(lubridate::day(x)),
    doy = lubridate::yday(x),
    m = factor(lubridate::month(x, label = TRUE), ordered = FALSE),
    y = lubridate::year(x)
  )
  if (lubridate::is.POSIXct(x)) parts$hr <- factor(lubridate::hour(x)) # Hour as a category.
  parts
}

#' The original display names of a date source's parts.
#' @param source The source column name.
#' @param parts Part ids (DATE_PARTS).
#' @noRd
legacy_date_part_columns <- function(source, parts = DATE_PARTS) {
  stats::setNames(paste0(source, DATE_PART_LEGACY_SUFFIXES[parts]), parts)
}

#' The short display names of the date parts of each date or date-time predictor.
#'
#' A name already taken (a column of the data, or a part of another source) gets _2, _3, ...
#' appended, so an existing 入社日_m column leaves the month part as 入社日_m_2.
#' @param df The data, after predictor_funs, with the original column names.
#' @param cols The predictors.
#' @return A named list: source column -> named character vector (part id -> display name). Empty
#'   when no predictor is a date or date-time.
#' @noRd
date_part_short_names <- function(df, cols) {
  taken <- colnames(df)
  out <- list()
  for (col in cols) {
    x <- df[[col]]
    if (!(lubridate::is.Date(x) || lubridate::is.POSIXct(x))) next
    parts <- DATE_PARTS[DATE_PARTS != "hr" | lubridate::is.POSIXct(x)]
    names <- paste0(col, DATE_PART_SHORT_SUFFIXES[parts])
    for (i in seq_along(names)) {
      base <- names[[i]]
      k <- 2L
      while (names[[i]] %in% taken) {
        names[[i]] <- paste0(base, "_", k)
        k <- k + 1L
      }
      taken <- c(taken, names[[i]])
    }
    out[[col]] <- stats::setNames(names, parts)
  }
  out
}

#' Display names of the parts one preprocessed date predictor makes.
#' @param orig The predictor's original name (names(name_map)[name_map == col]).
#' @param parts Part ids.
#' @param date_part_names NULL for the original names, or date_part_short_names() output.
#' @noRd
date_part_display_names <- function(orig, parts, date_part_names) {
  short <- if (length(orig) == 1) date_part_names[[orig]] else NULL
  if (is.null(short)) paste(orig, DATE_PART_LEGACY_SUFFIXES[parts], sep = "") else unname(short[parts])
}

#' Take split$date_part_names off a split.
#' @param split NULL or a split list.
#' @return list(split, short): short is TRUE when the split asked for the short names.
#' @noRd
take_split_date_part_names <- function(split) {
  if (!is.list(split) || is.null(split[[DATE_PART_NAMES_SPLIT_FIELD]])) return(list(split = split, short = FALSE))
  value <- split[[DATE_PART_NAMES_SPLIT_FIELD]]
  if (!identical(value, DATE_PART_NAMES_SHORT)) {
    stop("split$", DATE_PART_NAMES_SPLIT_FIELD, " must be \"", DATE_PART_NAMES_SHORT, "\" when it is given.")
  }
  split[[DATE_PART_NAMES_SPLIT_FIELD]] <- NULL
  list(split = split, short = TRUE)
}

#' The date part names a model function uses: the short names when its split asked for them, NULL
#' (the original names) otherwise.
#' @noRd
model_date_part_names <- function(short, df, cols) {
  if (!isTRUE(short)) return(NULL)
  date_part_short_names(df, cols)
}

#' Add the date part columns a model learned from to new data, under the model's names.
#'
#' A model fit with the short names records them (model$date_part_columns). A model with a feature
#' spec made before that (17.0.18, 17.0.19) used the original names; its date_parts features say
#' which sources. Other models get nothing: their new data is returned as it is.
#' @noRd
add_model_date_parts <- function(model, df) {
  columns <- model$date_part_columns
  if (is.null(columns) && !is.null(model$feature_spec_state)) {
    for (f in model$feature_spec_state$features) {
      if (f$kind == "date_parts" && is.null(f$learned$columns)) columns[[f$source]] <- legacy_date_part_columns(f$source)
    }
  }
  for (source in names(columns)) {
    x <- df[[source]]
    if (is.null(x)) next # select() names the missing source column for the predictor it needs.
    values <- date_part_values(x)
    names <- columns[[source]]
    for (part in intersect(names(names), names(values))) df[[names[[part]]]] <- values[[part]]
  }
  df
}
