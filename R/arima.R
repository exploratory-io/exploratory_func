#' Forecast time series data by ARIMA model
# TODO: write docs
#' @param df - Data frame
#' @param time_col - Column that has time data
#' @param value_col - Column that has value data
#' @param periods - Number of time periods (e.g. days. unit is determined by time_unit) to forecast.
#' @param time_unit - "second"/"sec", "minute"/"min", "hour", "day", "week", "month", "quarter", or "year".
#' @param include_history - Whether to include history data in forecast or not.
#' @param fun.aggregate - Function to aggregate values.
#' @param na_fill_type - Type of NA fill:
#'                       NULL - Skip NA fill. Default behavior.
#'                       "previous" - Fill with previous non-NA value.
#'                       "value" - Fill with the value of na_fill_value.
#'                       "interpolate" - Linear interpolation.
#'                       "spline" - Spline interpolation.
#' @param na_fill_value - Value to fill NA when na_fill_type is "value"
#' @param ... - extra values to be passed to prophet::prophet. listed below.
#' @export
exp_arima <- function(df, time, valueColumn,
                      periods = 10,
                      time_unit = "day",
                      fun.aggregate = sum,
                      test_mode = FALSE,
                      auto = TRUE,
                      p = 0,
                      d = 0,
                      q = 0,
                      P = 0,
                      D = 0,
                      Q = 0,
                      max.p = 5,
                      max.q = 5,
                      max.P = 2,
                      max.Q = 2,
                      max.order = 5,
                      max.d = 2,
                      max.D = 1,
                      start.p = 2,
                      start.q = 2,
                      start.P = 1,
                      start.Q = 1,
                      stationary = FALSE,
                      seasonal = TRUE,
                      seasonal_auto = TRUE,
                      seasonal_periods = NULL,
                      ic = "aic",
                      allowdrift = TRUE,
                      allowmean = TRUE,
                      lambda = NULL,
                      biasadj = FALSE,
                      unit_root_test = "kpss",
                      seasonal.test = "ocsb",
                      stepwise=FALSE,
                      parallel = FALSE,
                      num.cores = 2,
                      na_fill_type = NULL,
                      na_fill_value = 0,
                      trace = TRUE,
                      regressors = NULL,
                      funs.aggregate.regressors = NULL,
                      regressors_na_fill_type = NULL,
                      regressors_na_fill_value = 0,
                      conf_level = 0.8,
                      output = NULL,
                      holiday = NULL,
                      ...
                      ){
  validate_empty_data(df)

  time_col <- tidyselect::vars_pull(names(df), !! rlang::enquo(time))

  # Capture holiday column name (may reference a column with spaces via backtick)
  holiday_quo <- rlang::enquo(holiday)
  holiday_col <- if (!rlang::quo_is_null(holiday_quo)) {
    tryCatch(
      tidyselect::vars_pull(names(df), !!holiday_quo),
      error = function(e) stop(paste0("Holiday column '", rlang::as_label(holiday_quo), "' not found in data."))
    )
  } else {
    NULL
  }

  # if valueColumns is not set (value is NULL by default)
  # dplyr::select_var occurs Error
  value_col <- if(!missing(valueColumn)) { # is.null(valueColumn) gives error for some reason.
    tidyselect::vars_pull(names(df), !! rlang::enquo(valueColumn))
  }
  # xreg_cols <- dplyr::select_vars(names(df), !!! rlang::quos(...))

  grouped_col <- grouped_by(df)

  if (time_unit == "min") {
    time_unit <- "minute"
  }
  else if (time_unit == "sec") {
    time_unit <- "second"
  }

  # column name validation
  if(!time_col %in% colnames(df)){
    stop(paste0(time_col, " is not in column names"))
  }

  if(time_col %in% grouped_col){
    stop(paste0(time_col, " is grouped. Please ungroup it."))
  }

  if(!is.null(value_col)){
    if (!value_col %in% colnames(df)){
      stop(paste0(value_col, " is not in column names"))
    }
    if(value_col %in% grouped_col){
      stop(paste0(value_col, " is grouped. Please ungroup it."))
    }
  }

  # Warning for grouped data with potentially sparse groups in test_mode
  if (test_mode && length(grouped_col) > 0) {
    # Check approximate rows per group to warn about potential sparse data issues
    tryCatch({
      group_sizes <- df %>% dplyr::count(!!!rlang::syms(grouped_col)) %>% dplyr::pull(n)
      min_group_size <- min(group_sizes, na.rm = TRUE)
      if (min_group_size < periods + 2) {
        warning(paste0(
          "Some groups have fewer observations (", min_group_size, ") ",
          "than periods + 2 (", periods + 2, "). ",
          "These groups may fail or produce unreliable results in test_mode. ",
          "Consider reducing periods or aggregating to fewer groups."
        ))
      }
    }, error = function(e) {
      # Silently ignore errors in warning calculation - the main function will handle actual errors
    })
  }

  if (is.null(seasonal_periods)) {
    seasonal_periods <- switch(time_unit,
                               year = NULL,
                               quarter = 4,
                               month = 12,
                               week = 52,
                               day = 7,
                               hour = 24,
                               minute = NULL,
                               second = NULL)
  }

  # Compose arguments to pass to dplyr::summarise.
  summarise_args <- list() # default empty list
  regressor_output_cols <- NULL # Just declaring variable
  if (!is.null(regressors) && !is.null(funs.aggregate.regressors)) {
    summarise_args <- purrr::map2(funs.aggregate.regressors, regressors, function(func, cname) {
      quo(UQ(func)(UQ(rlang::sym(cname))))
    })

    # Output column names.
    if (!is.null(names(regressors))) {
      regressor_output_cols <- names(regressors)
    }
    else {
      regressor_output_cols <- regressors
    }

    names(summarise_args) <- regressor_output_cols
  }

  # Internal column name for the converted holiday binary indicator (0/1).
  # Use a fixed name that is unlikely to conflict with user columns.
  holiday_indicator_col <- if (!is.null(holiday_col)) ".exp_holiday_ind" else NULL
  if (!is.null(holiday_indicator_col) && holiday_indicator_col %in% colnames(df)) {
    stop("Input data must not contain a column named '.exp_holiday_ind' (reserved for internal use).")
  }

  # remove rows with NA time
  df <- df[!is.na(df[[time_col]]), ]

  do_arima_each <- function(df){
    df[[time_col]] <- if (time_unit %in% c("day", "week", "month", "quarter", "year")) {
      # Take care of issue that happened in anomaly detection here for forecast too.
      # In this case, convert (possibly) from POSIXct to Date first.
      # If we did this without converting POSIXct to Date, floor_date works, but later at complete stage,
      # data on day-light-saving days would be skipped, since the times seq.POSIXt gives and floor_date does not match.
      # We give the time column's timezone to as.Date, so that the POSIXct to Date conversion is done
      # based on that timezone.
      lubridate::floor_date(as.Date(df[[time_col]], tz = lubridate::tz(df[[time_col]])), unit = time_unit)
    } else {
      lubridate::floor_date(df[[time_col]], unit = time_unit)
    }

    # Capture current group values for error messages before dropping grouping columns (issue #33699)
    current_group_info <- ""
    if(!is.null(grouped_col) && length(grouped_col) > 0){
      tryCatch({
        group_values <- sapply(grouped_col, function(col) {
          val <- unique(df[[col]])
          if (length(val) == 1) as.character(val) else paste(as.character(val), collapse=", ")
        })
        current_group_info <- paste0(" (Group: ", paste(grouped_col, "=", group_values, collapse = ", "), ")")
      }, error = function(e) {
        # Silently ignore errors in group info extraction
      })
      # drop grouping columns
      df <- df[, !colnames(df) %in% grouped_col]
    }

    # === Holiday column → binary indicator (0/1) ===
    if (!is.null(holiday_col) && holiday_col %in% colnames(df)) {
      holiday_vals <- df[[holiday_col]]
      df[[holiday_indicator_col]] <- if (is.numeric(holiday_vals)) {
        as.numeric(holiday_vals)
      } else if (is.logical(holiday_vals)) {
        as.numeric(holiday_vals)
      } else {
        # character / factor: 1 if non-NA, 0 if NA
        as.numeric(!is.na(as.character(holiday_vals)))
      }
    }

    # === Detect which time periods have actual y data (for training vs future separation) ===
    # When regressors or holiday extend beyond the training period (via full_join), the combined
    # data has NA y for future rows. After sum(na.rm=TRUE) aggregation those become y=0, which
    # we must not train on.  Build a per-period has_y flag BEFORE aggregation.
    has_y_df <- NULL
    if (!is.null(value_col) && (!is.null(regressors) || !is.null(holiday_col))) {
      has_y_df <- df %>%
        dplyr::select(ds_tmp = !!rlang::sym(time_col), y_tmp = !!rlang::sym(value_col)) %>%
        dplyr::group_by(ds_tmp) %>%
        dplyr::summarise(has_y = any(!is.na(y_tmp)), .groups = "drop")
    }

    # Build complete summarise args = user regressors + holiday indicator
    all_summarise_args <- summarise_args
    if (!is.null(holiday_indicator_col) && holiday_indicator_col %in% colnames(df)) {
      all_summarise_args[[holiday_indicator_col]] <- rlang::quo(as.integer(any(!!rlang::sym(holiday_indicator_col) > 0, na.rm = TRUE)))
    }

    aggregated_data <- if (!is.null(value_col)){ # TODO: Make aggregation logic a common function among time series analysis functions.
      grouped_df <- df %>% dplyr::select(
        ds = time_col,
        value = value_col,
        dplyr::any_of(c(unname(regressors), holiday_indicator_col)) # unname is necessary to avoid error when regressors is named vector.
      ) %>%
        dplyr::arrange(ds) %>%
        dplyr::group_by(ds)
      if (is_na_rm_func(fun.aggregate)) {
        grouped_df %>%
          dplyr::summarise(y = fun.aggregate(value, na.rm=TRUE), !!!all_summarise_args)
      }
      else {
        grouped_df %>%
          dplyr::summarise(y = fun.aggregate(value), !!!all_summarise_args)
      }
    } else {
      grouped_df <- df %>% dplyr::select(ds=time_col, dplyr::any_of(c(unname(regressors), holiday_indicator_col))) %>%
        dplyr::arrange(ds) %>% dplyr::group_by(ds)

      # TODO: implement the method that summarize count and summarize_each are executed at the same time
      count_df <- grouped_df %>% dplyr::summarise(y = n())
      aggr_df <- grouped_df %>% dplyr::summarise(!!!all_summarise_args)
      count_df %>% dplyr::full_join(aggr_df, by=c("ds"="ds"))
    }

    # === Separate actual training rows from future regressor-only rows ===
    # Rows where y data was NA in the original df (e.g. from full_join with future regressors)
    # have has_y = FALSE and should not be trained on.
    future_extra_data <- NULL
    if (!is.null(has_y_df)) {
      aggregated_data <- aggregated_data %>%
        dplyr::left_join(has_y_df, by = c("ds" = "ds_tmp")) %>%
        dplyr::mutate(has_y = ifelse(is.na(has_y), FALSE, has_y))
      future_extra_data <- aggregated_data %>% dplyr::filter(!has_y) %>% dplyr::select(-has_y)
      aggregated_data  <- aggregated_data %>% dplyr::filter( has_y) %>% dplyr::select(-has_y)
    }

    if (!is.null(na_fill_type)) {
      # complete the date time with NA
      aggregated_data <- aggregated_data %>% complete_date("ds", time_unit = time_unit)
      # fill NAs in y with zoo
      aggregated_data <- aggregated_data %>% dplyr::mutate(y = fill_ts_na(y, ds, type = na_fill_type, val = na_fill_value))
    }

    if (test_mode) {
      # Remove end of aggregated_data as test data to make training data.

      # Fill aggregated_data$ds with missing data/time.
      # This is necessary to make forecast period correspond with test period in test mode when there is missing date/time in original aggregated_data$ds.
      # Note that this is only for the purpose of correctly determine where to start test period, and we remove those filled data once that purpose is met.
      ts <- create_ts_seq(aggregated_data$ds, min, max, time_unit)

      ts_df <- data.frame(ds=ts)
      # ts_df has to be the left-hand side to keep the row order according to time order.
      filled_aggregated_data <- dplyr::full_join(ts_df, aggregated_data, by = c("ds" = "ds"))
      
      training_data <- filled_aggregated_data
      training_data <- training_data %>% head(-periods)

      # we got correct set of training data by filling missing date/time,
      # but now, filter them out again.
      # by doing so, we affect future table, and skip prediction (interpolation)
      # for all missing date/time, which could be expensive if the training data is sparse.
      # keep the last row even if it does not have training data, to mark the end of training period, which is the start of test period.
      training_data <- training_data %>% dplyr::filter(!is.na(y) | row_number() == n())

      # Guard: if periods is too large (or data is too sparse), training_data can become empty.
      # Downstream code assumes we can fit at least one model and will otherwise throw
      # "subscript out of bounds" when accessing model objects with [[1]].
      non_na_y <- sum(!is.na(training_data$y))
      if (nrow(training_data) < 2 || non_na_y < 2) {
        stop(paste0(
          "Not enough training data to fit ARIMA in test_mode", current_group_info, ". ",
          "After reserving periods=", periods, " as test data, ",
          "training rows=", nrow(training_data), ", non-NA y rows=", non_na_y, ". ",
          "Reduce periods, set test_mode=FALSE, or check this group's data."
        ))
      }
    }
    else {
      training_data <- aggregated_data
    }

    if(length(regressors) > 0 && test_mode){
      # xreg in auto.arima must be a character vector or matrix.
      xreg <- training_data %>% dplyr::select(-ds, -y) %>% as.matrix()
      # forecast need reggression values (xreg)
      forecast_xreg <- filled_aggregated_data %>%
                         dplyr::select(-ds, -y) %>%
                         tail(periods) %>%
                         as.matrix()
    } else {
      xreg <- NULL
      forecast_xreg <- NULL
    }

    # auto.arima has no trace objects, just output to stdout/stderr
    # So, if trace value is needed, the output must be captured.
    ret <- NULL

    if (time_unit %in% c("year")) {
      training_tsibble <- tsibble::tsibble(ds = lubridate::year(training_data$ds), y = training_data$y, index=ds)
    }
    else if (time_unit %in% c("quarter")) {
      training_tsibble <- tsibble::tsibble(ds = tsibble::yearquarter(training_data$ds), y = training_data$y)
    }
    else if (time_unit %in% c("month")) {
      training_tsibble <- tsibble::tsibble(ds = tsibble::yearmonth(training_data$ds), y = training_data$y)
    }
    else {
      training_tsibble <- tsibble::tsibble(ds = training_data$ds, y = training_data$y)
    }

    if (seasonal && !is.null(seasonal_periods)) {
      # If 1 is added to the formula, e.g. y ~ 1 + PDQ(period=7), model with constant term is fitted.
      # If 0 is added to the formula, model without constant term is fitted.
      # If it is left out in the formula, inclusion of a constant term is determined by minimizing ic.
      # Here, we are leaving it out so that the both models are considered.
      if (auto && seasonal_auto) {
        formula_str <- paste0("y ~ PDQ(period=", seasonal_periods, ")")
      }
      else if (seasonal_auto) { # p, d, q are set manually. For P, D, Q, automatically search them.
        formula_str <- paste0("y ~ pdq(", p, ",", d, ",", q, ") + PDQ(period=", seasonal_periods, ")")
      }
      else if (auto) { # p, d, q are automatically searched, while P, D, Q are manually specified.
        formula_str <- paste0("y ~ PDQ(", P, ",", D, ",", Q, ", period=", seasonal_periods, ")")
      }
      else { # p, d, q, P, D, Q are all set manually.
        formula_str <- paste0("y ~ pdq(", p, ",", d, ",", q, ") + PDQ(", P, ",", D, ",", Q, ", period=", seasonal_periods, ")")
      }
    }
    else {
      if (auto) {
        formula_str <- "y ~ PDQ(0,0,0)"
      }
      else {
        formula_str <- paste0("y ~ pdq(", p, ",", d, ",", q, ") + PDQ(0,0,0)")
      }
    }
    fml <- as.formula(formula_str)

    model_df <- training_tsibble %>%
      fabletools::model(arima=fable::ARIMA(!!fml,
                                           ic = ic,
                                           stepwise=stepwise,
                                           ))
    # Guard: model fitting can return an empty mable (e.g. if training data is too short),
    # which would cause "subscript out of bounds" on model_df$arima[[1]] below.
    if (nrow(model_df) < 1 || length(model_df$arima) < 1) {
      stop("ARIMA model fitting returned an empty result. Check that training data has enough observations.")
    }
    if (class(model_df$arima[[1]]$fit) == "null_mdl") {
      # Issue #41477: identify which Repeat By group failed, the same way the test_mode
      # guard above this one already does with current_group_info -- otherwise a user
      # with several Repeat By groups has no way to tell which group's data produced
      # the null model. current_group_info is "" when there is no Repeat By grouping,
      # so this is unchanged for the (more common) non-grouped case.
      stop(paste0("Null model was selected.", current_group_info)) # Error, because it cannot produce forecast. https://github.com/tidyverts/fable/issues/304
    }
    forecasted_df <- model_df %>% fabletools::forecast(h=periods)

    # Old code with forecast::auto.arima kept for reference while moving to fable::ARIMA.
    #
    # trace_output <- capture.output({
    #   ret <- training_data %>% tidyr::nest() %>%
    #            dplyr::mutate(model = purrr::map(data, function(df) {
    #              forecast::auto.arima(training_data[, "y"],
    #                                   xreg = xreg,
    #                                   d = d,
    #                                   D = D,
    #                                   max.d = max.d,
    #                                   max.D = max.D,
    #                                   max.p = max.p,
    #                                   max.q = max.q,
    #                                   max.P = max.P,
    #                                   max.Q = max.Q,
    #                                   start.p = start.p,
    #                                   start.q = start.q,
    #                                   start.P = start.P,
    #                                   start.Q = start.Q,
    #                                   max.order = max.order,
    #                                   seasonal=seasonal,
    #                                   stepwise=stepwise,
    #                                   stationary = FALSE,
    #                                   ic = ic,
    #                                   allowdrift = allowdrift,
    #                                   allowmean = allowmean,
    #                                   lambda = lambda,
    #                                   biasadj = biasad,
    #                                   test = test,
    #                                   seasonal.test = seasonal.test,
    #                                   parallel = parallel,
    #                                   num.cores = num.cores,
    #                                   trace = trace)
    #            }))
    # })
    # trace_output <- trace_output[grepl("(^ ARIMA|^ Best model)", trace_output)]
    # conn <- textConnection(trace_output)
    # model_traces <- read.table(conn, sep=":")
    # close(conn)
    #
    # # Add model traces
    # ret <- ret %>% dplyr::mutate(model_traces = purrr::map(data, function(df){
    #   model_traces
    # }))
    # # Forecast
    # forecast_obj <- forecast::forecast(ret$model[[1]],
    #                                    xreg=forecast_xreg,
    #                                    h=periods, level=c(80))
    # forecast_df <- as_tibble(forecast_obj)

    fitted_df <- model_df %>% fitted()
    fitted_training_df <- training_data %>% dplyr::mutate(forecasted_value=fitted_df$.fitted)

    # # Extract fitted values for training data.
    # ret <- ret %>% dplyr::mutate(data = purrr::map2(data, model, function(df, m){
    #   # m$fitted is ts class and column name is "x"
    #   # So in order to extract ts values, use m$fitted[, "x"]
    #   fitted_values = if(is.null(dim(m$fitted))){
    #     # when auto.arima with xreg, m$fitted has no dim.
    #     m$fitted
    #   } else {
    #     m$fitted[, "x"]
    #   }
    #   df %>% dplyr::mutate(forecasted_value=fitted_values)
    # }))

    forecast_rows <- tibble(ds=forecasted_df$ds,
                            forecasted_value=mean(forecasted_df$y), # Note that y is a distribution object.
                            forecasted_value_low=quantile(forecasted_df$y, 1 - conf_level),
                            forecasted_value_high=quantile(forecasted_df$y, conf_level))

    if (test_mode){
      fitted_training_df$is_test_data <- FALSE
      # Safely extract y values from filled_aggregated_data.
      # Keep the resulting vector length exactly equal to `periods` to match forecast_rows.
      if ("y" %in% colnames(filled_aggregated_data) && nrow(filled_aggregated_data) > 0) {
        y_values <- filled_aggregated_data[["y"]]
        if (length(y_values) >= periods) {
          forecast_rows$y <- tail(y_values, periods)
        }
        else {
          # If we have fewer rows than periods, pad with NAs at the beginning.
          forecast_rows$y <- c(rep(NA, periods - length(y_values)), y_values)
        }
      }
      else {
        # If y column doesn't exist or data is empty, fill with NAs.
        forecast_rows$y <- rep(NA, periods)
      }
      forecast_rows$is_test_data <- TRUE 
    }

    if (is.null(value_col)) {
      value_col <- "count"
    }

    # Bind Training Data + Forecast Data
    # Revive Original column names(time_col, value_col)

    # For yearly data, ds was converted to numeric to create a valid tsibble. Cast it back to Date.
    if (time_unit %in% c("year")) {
      forecast_rows <- forecast_rows %>% dplyr::mutate(ds=as.Date(paste0(forecast_rows$ds,"-01-01")))
    }
    ret_df <- fitted_training_df %>% dplyr::bind_rows(forecast_rows)
    if (time_col != "ds") { # if time_col happens to be "ds", do not do this, since it will make the column name "ds.new"
      time_col <- avoid_conflict(colnames(ret_df), time_col)
      colnames(ret_df)[colnames(ret_df) == "ds"] <- time_col
    }
    if (value_col != "y") { # if value_col happens to be "y", do not do this, since it will make the column name "y.new".
      value_col <- avoid_conflict(colnames(ret_df), value_col)
      colnames(ret_df)[colnames(ret_df) == "y"] <- value_col
    }

    # TODO: Add regressor effect columns. Make this work again.
    # if (!is.null(regressor_output_cols)) {
    #   for (i in 1:length(regressor_output_cols)) {
    #     ret_df[[paste0(regressor_output_cols[[i]], "_effect")]] <- ret_df[[regressor_output_cols[[i]]]] * model$coef[[regressor_output_cols[[i]]]]
    #   }
    # }

    if (test_mode) {
      ret_df <- ret_df %>% dplyr::select(-is_test_data, is_test_data)
    }

    # === Append future regressor-only rows (y = NA, forecasted_value = NA) ===
    # These rows come from regressors/holiday data that extends beyond the training (+ test) period.
    # In non-test_mode: the first `periods` rows of future_extra_data coincide with the forecast
    #   period (already in forecast_rows), so we skip those and only append the remainder.
    # In test_mode: the forecast covers the held-out test period (within training range), so
    #   future_extra_data has no overlap with forecast_rows — append all of it.
    if (!is.null(future_extra_data) && nrow(future_extra_data) > 0) {
      rows_to_skip <- if (test_mode) 0L else as.integer(periods)
      remaining_future <- if (nrow(future_extra_data) > rows_to_skip) {
        future_extra_data %>% dplyr::slice((rows_to_skip + 1L):dplyr::n())
      } else {
        NULL
      }
      if (!is.null(remaining_future) && nrow(remaining_future) > 0) {
        future_rows <- remaining_future %>%
          dplyr::select(ds, dplyr::any_of(c(regressor_output_cols, holiday_indicator_col)))
        future_rows[[value_col]] <- NA_real_
        future_rows[["forecasted_value"]] <- NA_real_
        future_rows[["forecasted_value_low"]] <- NA_real_
        future_rows[["forecasted_value_high"]] <- NA_real_
        colnames(future_rows)[colnames(future_rows) == "ds"] <- time_col
        ret_df <- dplyr::bind_rows(ret_df, future_rows)
      }
    }

    attr(ret_df, "value_col") <- value_col # We need this info to read it later to evaluate it.

    class(model_df$arima[[1]]$fit) <- c("ARIMA_exploratory", class(model_df$arima[[1]]$fit))
    # Note that model column is mable, rather than model object.
    # It seems this is how fable is designed so that multiple models can be applied to a same data at once.
    # Applying tidy() etc. on a mable seems to in turn call tidy() on each model stored in mable.
    # Reference: https://github.com/tidyverts/fable/issues/91

    # === When regressors/holiday are present and output != "model", return flat data frame ===
    # Legacy callers (no regressors/holiday) always expect the nested tibble.
    # Callers that supply regressors or holiday but don't set output="model" expect a flat frame
    # so they can do e.g. ret %>% filter(!is.na(forecasted_value)) directly.
    has_regressors_or_holiday <- (!is.null(regressors) && length(regressors) > 0) || !is.null(holiday_col)
    if (has_regressors_or_holiday && (is.null(output) || output != "model")) {
      return(ret_df)
    }

    # Store forecast data as an attribute on the fit object so tidy.ARIMA_exploratory_model can return it.
    attr(model_df$arima[[1]]$fit, "forecast_data") <- ret_df

    ret <- tibble(data = list(ret_df), model = list(model_df))

    tryCatch({
      stl_ts <-ts(training_data$y, frequency=seasonal_periods)
      stl_res <- stl(stl_ts, "periodic")
      stl_df <- as.data.frame(stl_res$time.series)
      stl_df[[time_col]] <- training_data$ds

      # Detect change points
      cpt_res <- changepoint::cpt.var(training_data$y, method="PELT")
      cpt_vec <- rep(0, length(training_data$ds))
      cpt_vec[cpt_res@cpts] <- 1
      cpt_vec[length(cpt_vec)] <- 0 # Last data point sometimes is reported as a change point, but this is not useful for our purpose.
      stl_df$change_point <- cpt_vec
      stl_df$y <- training_data$y

      # Safely slice for seasonal display - handle cases where seasonal_periods might be NULL or larger than data
      if (!is.null(seasonal_periods) && seasonal_periods > 0 && nrow(stl_df) >= seasonal_periods) {
        stl_seasonal_df <- stl_df %>% dplyr::slice(1:seasonal_periods)
      } else if (nrow(stl_df) > 0) {
        # If seasonal_periods is invalid, just take the first row
        stl_seasonal_df <- stl_df %>% dplyr::slice(1)
      } else {
        stl_seasonal_df <- stl_df
      }
      ret <- ret %>% mutate(stl = list(!!stl_df), stl_seasonal = list(!!stl_seasonal_df))
    }, error = function(e) { # This can fail depending on the data.
      # At least, create stl, stl_seasonal columns to avoid error.
      ret <<- ret %>% mutate(stl = list(data.frame()), stl_seasonal = list(data.frame()))
    })

    # Add ACF.
    acf_res <- acf(training_tsibble$y, plot=FALSE)
    acf_df <- data.frame(lag = acf_res$lag, acf = acf_res$acf)
    ret <- ret %>% mutate(acf = list(!!acf_df))

    # Data after differentiations
    differences <- model_df$arima[[1]]$fit$spec$d
    if (!is.null(differences) && differences > 0) {
      diff_res <- diff(training_tsibble$y, differences = differences)
    }
    else {
      diff_res <- training_tsibble$y
    }
    seasonality_differences <- model_df$arima[[1]]$fit$spec$D
    seasonality_lag <- model_df$arima[[1]]$fit$spec$period

    if (!is.null(seasonality_differences) && seasonality_differences > 0) {
      diff_res <- diff(diff_res, differences = seasonality_differences, lag = seasonality_lag)
    }
    diff_df <- tibble::tibble(ds=training_data$ds[(length(training_data$ds)-length(diff_res)+1):length(training_data$ds)],
                              diff=diff_res,
                              diff_order=differences) # Add order of differencing.
    if (!is.null(seasonality_differences) && seasonality_differences > 0) {
      # Add order of seasonal differencing and seasonality lag.
      diff_df <- diff_df %>% dplyr::mutate(seasonal_diff_order=seasonality_differences, seasonal_diff_period=seasonality_lag)
    }

    # Run unit root test on the differentiated data.
    runTests <- function(x, test) {
      tryCatch({
        suppressWarnings(diff <- switch(test,
                                        kpss = tseries::kpss.test(x),
                                        adf = tseries::adf.test(x),
                                        pp = tseries::pp.test(x),
                                        stop("This shouldn't happen")))
        diff
      }, error = function(e) {
        # TODO: do something.
        stop(e)
      })
    }

    unit_root_test_res <- runTests(diff_res, unit_root_test)
    ret <- ret %>% mutate(unit_root_test = list(!!unit_root_test_res))

    unit_root_test_pvalue <- unit_root_test_res$p.value

    diff_df$p_value <- unit_root_test_pvalue
    colnames(diff_df)[colnames(diff_df) == "ds"] <- time_col
    colnames(diff_df)[colnames(diff_df) == "diff"] <- value_col
    ret <- ret %>% mutate(difference = list(!!diff_df))

    # Add difference ACF/PACF.
    if (length(diff_res) < 2) {
      stop("The data is too short for the required differences.")
    }
    acf_res <- acf(diff_res, plot=FALSE)
    difference_acf <- data.frame(lag = acf_res$lag, acf = acf_res$acf)
    ret <- ret %>% mutate(difference_acf = list(!!difference_acf))
    pacf_res <- pacf(diff_res, plot=FALSE)
    difference_pacf <- data.frame(lag = pacf_res$lag, acf = pacf_res$acf)
    ret <- ret %>% mutate(difference_pacf = list(!!difference_pacf))

    model_d <- model_df$arima[[1]]$fit$spec$d
    model_D <- model_df$arima[[1]]$fit$spec$D
    model_period <- model_df$arima[[1]]$fit$spec$period

    total_diffs <- model_d
    if (model_D > 0) {
      total_diffs <- total_diffs + model_D * model_period
    }

    # Add residual ACF/PACF
    residuals_df <- model_df %>% residuals()
    if (model_d > 0 || model_D > 0) {
      residuals_df <- residuals_df %>% dplyr::slice((1 + total_diffs):n()) # cut off the beginning of the residual data which is not really residual.
    }
    residual_acf <- residuals_df %>% feasts::ACF(.resid)
    residual_acf <- as.data.frame(residual_acf %>% mutate(lag = as.numeric(lag))) # as.data.frame is to avoid error from unnest() later.
    ret <- ret %>% mutate(residual_acf = list(!!residual_acf))
    residual_pacf <- residuals_df %>% feasts::PACF(.resid)
    residual_pacf <- as.data.frame(residual_pacf %>% mutate(lag = as.numeric(lag))) # as.data.frame is to avoid error from unnest() later.
    ret <- ret %>% mutate(residual_pacf = list(!!residual_pacf))

    # Add residual
    residuals_df <- as.data.frame(residuals_df) # as.data.frame is to avoid error from unnest() later.
    if (tsibble::is_yearmonth(residuals_df$ds)) { # Convert yearmonth to Date, so that the chart can plot it.
      residuals_df <- residuals_df %>% mutate(ds = as.Date(ds))
    }
    colnames(residuals_df)[colnames(residuals_df) == "ds"] <- time_col
    colnames(residuals_df)[colnames(residuals_df) == ".resid"] <- value_col
    ret <- ret %>% mutate(residuals= list(!!residuals_df))

    m <- model_df$arima[[1]]$fit$model # model of "Arima" class. Q: is this from stats package?
    residuals <- residuals(m) # residual has to be extracted from above model to get freq at the next line.
    freq <- frequency(residuals)
    degree_of_freedom <- length(m$coef) # Definition of modeldf.Arima in forecast package.
    # Logic used inside checkresiduals to automatically determine lag.
    lag <- ifelse(freq > 1, 2 * freq, 10)
    lag <- min(lag, base::round(length(residuals)/5))
    lag <- max(degree_of_freedom + 3, lag)
    residual_test <- feasts::ljung_box(residuals, lag=lag, dof=degree_of_freedom)
    residual_test <- tibble::tibble(statistic=residual_test[[1]], p.value=residual_test[[2]], lag=lag, dof=degree_of_freedom)
    # ret <- ret %>% mutate(residual_test = list(!!residual_test))
    attr(ret$model[[1]]$arima[[1]]$fit, "residual_test") <- residual_test

    # === Wrap the mable in ARIMA_exploratory_model so tidy/glance dispatch works ===
    # tidy_rowwise calls broom::tidy(x) where x is model[[1]].
    # If x is the raw fable mable, broom dispatches through fabletools/fable and returns
    # ARIMA coefficients — our custom tidy.ARIMA_exploratory_model (on the inner fit) never fires.
    # Wrapping in ARIMA_exploratory_model lets us intercept the dispatch at the top level.
    arima_exp_model <- list(
      mable = ret$model[[1]],
      forecast_data = ret$data[[1]]
    )
    # Extract regressor coefficient importance (non-AR/MA terms).
    arima_exp_model$coef_importance <- tryCatch({
      coef_tbl <- broom::tidy(ret$model[[1]])
      coef_tbl %>%
        dplyr::filter(!grepl("^(ar|ma|sar|sma|intercept|drift|constant)", .data$term, ignore.case = TRUE)) %>%
        dplyr::select(Variable = .data$term, Importance = .data$estimate)
    }, error = function(e) {
      data.frame(Variable = character(0), Importance = numeric(0), stringsAsFactors = FALSE)
    })
    class(arima_exp_model) <- "ARIMA_exploratory_model"
    ret <- ret %>% dplyr::mutate(model = list(arima_exp_model))

    if(F){ # Old code using forecast package. Will remove later.
    ret <- ret %>% dplyr::mutate(test_results = purrr::map(model, function(m) {
      # Repeat test for each lag.
      residuals <- residuals(m)
      freq <- frequency(residuals)
      degree_of_freedom <- length(m$coef) # Definition of modeldf.Arima in forecast package.
      # Logic used inside checkresiduals to automatically determine lag.
      lag <- ifelse(freq > 1, 2 * freq, 10)
      lag <- min(lag, base::round(length(residuals)/5))
      lag <- max(degree_of_freedom + 3, lag)
    
      result <- data.frame(data=I(purrr::map(as.list(1:lag), function(i){forecast::checkresiduals(m, lag = i, plot=FALSE)})))
      result <- result %>% mutate(data=purrr::map(data,function(x){
        data.frame(method=x$method,
                   data.name=x$data.name,
                   statistic = x$statistic,
                   p.value = x$p.value,
                   df = x$parameter)
      })) %>% unnest(data) %>% mutate(lag=row_number())
      result
    }))
    ret <- ret %>% dplyr::mutate(residuals = purrr::map(model, function(m) {
      result <- data.frame(residuals=as.numeric(residuals(m))) %>%
        dplyr::mutate(time = row_number())
      result
    }))
    ret <- ret %>% dplyr::mutate(acf = purrr::map(model, function(m) {
       acf_res <- acf(m$x, plot=FALSE)
       data.frame(lag = acf_res$lag, acf = acf_res$acf)
    }))
    ret <- ret %>% dplyr::mutate(difference_acf = purrr::map2(data, model, function(df, m) {
      # ACF on difference.
      differences <- (forecast::arimaorder(m))[["d"]]
      values <- df[[value_col]]
      if (!test_mode) { # Filter out NAs coming from forecasted rows
        values <- values[!is.na(values)]
      }
      if (differences > 0) {
        diff_res <- diff(values, differences=differences)
      }
      else {
        diff_res <- values
      }
      acf_res <- acf(diff_res, plot=FALSE)
      data.frame(lag = acf_res$lag, acf = acf_res$acf)
    }))
    ret <- ret %>% dplyr::mutate(residual_acf = purrr::map(model, function(m) {
       acf_res <- acf(residuals(m), plot=FALSE)
       data.frame(lag = acf_res$lag, acf = acf_res$acf)
    })) %>% dplyr::mutate(unit_root_test = purrr::map2(data, model, function(df, m) {
      differences=(forecast::arimaorder(m))[["d"]]
      values <- df[[value_col]]
      values <- values[!is.na(values)] # Remove NAs. They are appended at the end, because of binding of forecasted rows.
      if (differences > 0) {
        diff_res <- diff(values, differences=differences)
      }
      else {
        diff_res <- values 
      }
      type <- 1 # 1 menas "level". TODO: check if this is correct.
      urca_pval <- function(urca_test) {
        approx(urca_test@cval[1, ], as.numeric(sub("pct", "", 
                                                   colnames(urca_test@cval)))/100, xout = urca_test@teststat[1], 
               rule = 2)$y
      }
      kpss_wrap <- function(x, ..., use.lag = trunc(3 * sqrt(length(x))/13)) {
        urca::ur.kpss(x, ..., use.lag = use.lag)
      }

      runTests <- function(x, test) {
        tryCatch({
          suppressWarnings(diff <- switch(test, kpss = kpss_wrap(x, type = c("mu", "tau")[type]),
                                          adf = urca::ur.df(x, type = c("drift", "trend")[type]), 
                                          pp = urca::ur.pp(x, type = "Z-tau", model = c("constant", "trend")[type]),
                                          stop("This shouldn't happen")))
          diff
        }, error = function(e) {
          # TODO: do something.
          stop(e)
        })
      }

      unit_root_test_res <- runTests(diff_res, test)

      data.frame(unit_root_test_res@cval, teststat = unit_root_test_res@teststat)
    }))
    }

    ret
  }

  # Calculation is executed in each group.
  # group_modify passes each group's data to do_arima_each and row-binds the results.
  # .keep = TRUE passes group key columns to do_arima_each so it can include them in error messages.
  ret <- df %>%
    dplyr::group_modify(~do_arima_each(.x), .keep = TRUE) %>%
    dplyr::ungroup()

  if (length(grouped_col) > 0) {
    ret <- ret %>% dplyr::group_by(!!!rlang::syms(grouped_col))
  }

  ret
}

create_ts_seq <- function(ds, start_func, to_func, time_unit, start_add=0, to_add=0){
  if (time_unit == "minute") {
    time_unit_for_seq <- "min"
  }
  else if (time_unit == "second") {
    time_unit_for_seq <- "sec"
  }
  else {
    time_unit_for_seq <- time_unit
  }
  # Create periodical sequence of time to fill missing date/time
  if (time_unit %in% c("hour", "minute", "second")) { # Use seq.POSIXt for unit smaller than day.
    ts <- seq.POSIXt(as.POSIXct(start_func(ds) + start_add), as.POSIXct(to_func(ds) + to_add), by=time_unit_for_seq)
    if (!lubridate::is.POSIXct(ts)) {
      ts <- as.POSIXct(ts)
    }
  }
  else { # Use seq.Date for unit of day or larger. Using seq.POSIXct for month does not always give first day of month.
    ts <- seq.Date(as.Date(start_func(ds) + start_add), as.Date(to_func(ds) + to_add), by=time_unit_for_seq)
    if (!lubridate::is.Date(ds)) {
      ts <- as.Date(ts)
    }
  }
  ts
 }

#' tidy dispatch for ARIMA_exploratory_model wrapper objects.
#' tidy_rowwise calls broom::tidy(model_col_value), where model_col_value is now an
#' ARIMA_exploratory_model list (not the raw fable mable), so this method is properly dispatched.
#'
#' Default (no type): returns the stored forecast data frame.
#' type = "coef": returns regressor coefficient importance as Variable / Importance columns.
#' @export
tidy.ARIMA_exploratory_model <- function(x, type = NULL, pretty.name = FALSE, ...) {
  if (!is.null(type) && type == "coef") {
    coef_df <- x$coef_importance
    if (is.null(coef_df)) {
      return(data.frame(Variable = character(0), Importance = numeric(0), stringsAsFactors = FALSE))
    }
    return(coef_df)
  }
  # Default: return the stored forecast data.
  forecast_data <- x$forecast_data
  if (!is.null(forecast_data)) {
    return(forecast_data)
  }
  # Fall back: dispatch tidy on the underlying mable.
  broom::tidy(x$mable, ...)
}

#' glance dispatch for ARIMA_exploratory_model wrapper objects.
#' Forwards to the underlying fable mable so the existing glance.ARIMA_exploratory chain works.
#' @export
glance.ARIMA_exploratory_model <- function(x, pretty.name = FALSE, ...) {
  broom::glance(x$mable, pretty.name = pretty.name, ...)
}

#' @export
glance.ARIMA_exploratory <- function(x, pretty.name = FALSE, ...) { #TODO: add test
  # Note that, because of fable, x here is actually from model_df$model[1]$arima[[1]]$fit

  m <- x$model # x$model is the model object of Arima class.

  ar_terms <- m$coef %>% names() %>% .[stringr::str_detect(., "^s?ar[0-9]*")]
  ma_terms <- m$coef %>% names() %>% .[stringr::str_detect(., "^s?ma[0-9]*")]

  repeatability <- function(m, term_names){
    abs(polyroot(c(1, coef(m)[term_names])))
  }

  stationarity <- function(m, term_names){
    abs(polyroot(c(1, -coef(m)[term_names])))
  }

  ar_stationarity <- setNames(stationarity(m, ar_terms), as.list(ar_terms))
  ma_repeatability <- setNames(repeatability(m, ma_terms), as.list(ma_terms))

  # forecast::accuracy(m) seems to be returning NaNs.
  # df <- data.frame(AIC=m$aic, BIC=m$bic, AICc=m$aicc, as.list(forecast::arimaorder(m)), forecast::accuracy(m))
  # TODO: migrate out from forecast package.

  # Extract ARIMA orders (p,d,q) and Seasonal ARIMA orders (P, D, Q) from the model.
  # Reference: https://otexts.com/fpp2/seasonal-arima.html
  order <- m$arma[c(1, 6, 2, 3, 7, 4, 5)]
  names(order) <- c("p", "d", "q", "P", "D", "Q", "Frequency")
  seasonal <- (order[7] > 1 & sum(order[4:6]) > 0)
  if (!seasonal) {
    order <- order[1:3]
  }

  df <- data.frame(AIC=m$aic, BIC=m$bic, AICc=m$aicc, as.list(order))
  residual_test <-attr(x,"residual_test") 
  df$`Ljung-Box Test Statistic` <- residual_test$statistic
  df$`Ljung-Box Test P Value` <- residual_test$p.value

  if(F) { # Skipped for now. TODO: Revive it.
    if(length(ar_stationarity) > 0){
      ar_stationarity_df <- as.data.frame(as.list(ar_stationarity)) %>%
                              dplyr::rename_all(funs(stringr::str_c(., "_stationarity")))
      df <- merge(df, ar_stationarity_df)
    }

    if(length(ma_repeatability) > 0){
      ma_stationarity_df <- as.data.frame(as.list(ma_repeatability)) %>%
                               dplyr::rename_all(funs(stringr::str_c(., "_repeatability")))
      df <- merge(df, ma_stationarity_df)
    }
  }
  df
  # Version that makes use of fable:::glance.ARIMA().
  # Remove list columns ar_roots and ma_roots for now. TODO: Make use of those info too.
  # ret <- fable:::glance.ARIMA(x) %>% dplyr::select(-ar_roots, -ma_roots)
  # --- Example output ---
  # A tibble: 1 x 5
  #   sigma2 log_lik   AIC  AICc   BIC
  #    <dbl>   <dbl> <dbl> <dbl> <dbl>
  # 1 0.0293    499. -995. -995. -984.

}

#' Model agnostic function to get common time series metric and model specific glance info.
#' @export
glance_with_ts_metric <- function(df) {
  ret1 <- df %>% glance_rowwise(model)
  ret2 <- df %>% unnest_safe("data")
  value_col <- attr(df$data[[1]], "value_col")
  if ("is_test_data" %in% colnames(ret2) && any(ret2$is_test_data)) {
    ret2 <- ret2 %>% dplyr::summarize(RMSE=exploratory::rmse(!!rlang::sym(value_col), forecasted_value, is_test_data), MAE=exploratory::mae(!!rlang::sym(value_col), forecasted_value, is_test_data), `MAPE (Ratio)`=exploratory::mape(!!rlang::sym(value_col), forecasted_value, is_test_data), MASE=exploratory::mase(!!rlang::sym(value_col), forecasted_value, is_test_data), `R Squared`=r_squared(!!rlang::sym(value_col), forecasted_value, is_test_data=is_test_data), `Number of Rows for Training`=sum(!is_test_data), `Number of Rows for Test`=sum(is_test_data))
  }
  else {
    ret2 <- ret2 %>% dplyr::summarize(RMSE=exploratory::rmse(!!rlang::sym(value_col), forecasted_value, !is.na(!!rlang::sym(value_col))), MAE=exploratory::mae(!!rlang::sym(value_col), forecasted_value, !is.na(!!rlang::sym(value_col))), `MAPE (Ratio)`=exploratory::mape(!!rlang::sym(value_col), forecasted_value, !is.na(!!rlang::sym(value_col))), `R Squared`=r_squared(!!rlang::sym(value_col), forecasted_value, is_test_data=!is.na(!!rlang::sym(value_col))), `Number of Rows`=sum(!is.na(!!rlang::sym(value_col))))
  }

  group_col <- grouped_by(ret1)
  if (length(group_col) > 0) { # Remove group_by column from ret1 before bind_cols to avoid column name conflict.
    ret1 <- ret1 %>% dplyr::ungroup() %>% dplyr::select(-!!rlang::sym(group_col))
  }

  ret <- dplyr::bind_cols(ret2, ret1) # We show the model agnostic metrics first.
  if ("Number of Rows" %in% colnames(ret)) {
    ret <- ret %>% dplyr::select(-`Number of Rows`, everything(), `Number of Rows`)
  }
  if ("Number of Rows for Training" %in% colnames(ret)) {
    ret <- ret %>% dplyr::select(-`Number of Rows for Training`, everything(), `Number of Rows for Training`)
  }
  if ("Number of Rows for Test" %in% colnames(ret)) {
    ret <- ret %>% dplyr::select(-`Number of Rows for Test`, everything(), `Number of Rows for Test`)
  }
  ret
}
