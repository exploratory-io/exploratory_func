#' Prepare a CatBoost predictor frame.
#'
#' @param df Data frame containing predictor columns.
#' @param predictor_cols Predictor column names in model order.
#' @return A list with `data` and zero-based `cat_features`.
catboost_prepare_predictor_frame <- function(df, predictor_cols) {
  predictor_data <- df[, predictor_cols, drop = FALSE]
  cat_features <- integer()

  for (idx in seq_along(predictor_cols)) {
    col <- predictor_cols[[idx]]
    if (is.character(predictor_data[[col]]) || is.factor(predictor_data[[col]]) || is.logical(predictor_data[[col]])) {
      predictor_data[[col]] <- as.factor(predictor_data[[col]])
      cat_features <- c(cat_features, idx - 1L)
    }
  }

  list(
    data = predictor_data,
    cat_features = if (length(cat_features) > 0) as.integer(cat_features) else NULL
  )
}

catboost_extract_model_frame_parts <- function(df_for_model, y_name) {
  list(
    predictor_cols = setdiff(colnames(df_for_model), c(y_name, "(weights)")),
    weights = stats::model.weights(df_for_model)
  )
}

catboost_load_pool <- function(data, label = NULL, cat_features = NULL, weight = NULL) {
  args <- list(data = data)
  if (!is.null(label)) {
    args$label <- label
  }
  if (!is.null(cat_features) && !is.data.frame(data)) {
    args$cat_features <- cat_features
  }
  if (!is.null(weight)) {
    args$weight <- weight
  }
  do.call(catboost::catboost.load_pool, args)
}

catboost_resolve_loss_function <- function(classification_type,
                                           output_type_regression,
                                           output_type_binary,
                                           output_type_multiclass) {
  switch(classification_type,
    regression = {
      if (tolower(output_type_regression) == "regression") {
        "RMSE"
      } else {
        output_type_regression
      }
    },
    binary = "Logloss",
    multiclass = "MultiClass",
    multi = "MultiClass",
    "RMSE"
  )
}

catboost_resolve_eval_metric <- function(classification_type,
                                         eval_metric_regression,
                                         eval_metric_binary,
                                         eval_metric_multiclass) {
  switch(classification_type,
    regression = eval_metric_regression,
    binary = eval_metric_binary,
    multiclass = eval_metric_multiclass,
    multi = eval_metric_multiclass,
    eval_metric_regression
  )
}

#' Build CatBoost training parameters.
#'
#' @return A CatBoost params list.
catboost_build_params <- function(classification_type,
                                  iterations,
                                  od_wait,
                                  depth,
                                  learning_rate,
                                  l2_leaf_reg,
                                  border_count,
                                  rsm,
                                  boosting_type,
                                  bootstrap_type,
                                  bagging_temperature,
                                  subsample,
                                  task_type,
                                  devices,
                                  random_strength,
                                  leaf_estimation_method,
                                  leaf_estimation_iterations,
                                  score_function,
                                  output_type_regression,
                                  eval_metric_regression,
                                  output_type_binary,
                                  eval_metric_binary,
                                  output_type_multiclass,
                                  eval_metric_multiclass,
                                  seed) {
  boosting_type <- match.arg(boosting_type, c("Plain", "Ordered"))
  bootstrap_type <- match.arg(bootstrap_type, c("Bayesian", "Bernoulli", "MVS", "Poisson", "No"))
  task_type <- match.arg(task_type, c("CPU", "GPU"))
  leaf_estimation_method <- match.arg(leaf_estimation_method, c("Newton", "Gradient"))
  score_function <- match.arg(score_function, c("Cosine", "L2", "NewtonL2", "NewtonCosine"))

  warning_messages <- character()
  loss_function <- catboost_resolve_loss_function(
    classification_type,
    output_type_regression,
    output_type_binary,
    output_type_multiclass
  )
  loss_function_base <- strsplit(as.character(loss_function), ":", fixed = TRUE)[[1]][[1]]

  if (identical(task_type, "CPU") && score_function %in% c("NewtonL2", "NewtonCosine")) {
    warning_messages <- c(
      warning_messages,
      paste0(
        "`score_function = '", score_function, "'` is not supported on CPU; ",
        "coercing `score_function` to 'Cosine'."
      )
    )
    score_function <- "Cosine"
  }

  if (identical(task_type, "GPU") &&
      loss_function_base %in% c("MultiClass", "MultiClassOneVsAll") &&
      identical(boosting_type, "Ordered")) {
    warning_messages <- c(
      warning_messages,
      "`boosting_type = 'Ordered'` is not supported for MultiClass on GPU; coercing `boosting_type` to 'Plain'."
    )
    boosting_type <- "Plain"
  }

  if (identical(boosting_type, "Ordered") && rsm < 1) {
    warning_messages <- c(
      warning_messages,
      "`rsm` is ignored under `boosting_type = 'Ordered'`; forcing rsm = 1."
    )
    rsm <- 1.0
  }

  incompatible_score <- score_function %in% c("NewtonL2", "NewtonCosine") &&
    identical(leaf_estimation_method, "Gradient")
  if (incompatible_score) {
    warning_messages <- c(
      warning_messages,
      paste0(
        "`score_function = '", score_function, "'` requires ",
        "`leaf_estimation_method = 'Newton'`; coercing `score_function` to 'Cosine'."
      )
    )
    score_function <- "Cosine"
  }

  if (length(warning_messages) > 0) {
    warning(paste(warning_messages, collapse = " "), call. = FALSE)
  }

  params <- list(
    iterations = iterations,
    depth = depth,
    learning_rate = learning_rate,
    l2_leaf_reg = l2_leaf_reg,
    border_count = border_count,
    rsm = rsm,
    boosting_type = boosting_type,
    bootstrap_type = bootstrap_type,
    od_type = "Iter",
    od_wait = od_wait,
    random_seed = seed,
    task_type = task_type,
    random_strength = random_strength,
    leaf_estimation_method = leaf_estimation_method,
    score_function = score_function,
    loss_function = loss_function,
    eval_metric = catboost_resolve_eval_metric(
      classification_type,
      eval_metric_regression,
      eval_metric_binary,
      eval_metric_multiclass
    )
  )

  if (identical(bootstrap_type, "Bayesian")) {
    params$bagging_temperature <- bagging_temperature
  } else if (bootstrap_type %in% c("Bernoulli", "MVS", "Poisson")) {
    params$subsample <- subsample
  }

  if (!is.null(leaf_estimation_iterations)) {
    params$leaf_estimation_iterations <- leaf_estimation_iterations
  }
  if (identical(task_type, "GPU") && !is.null(devices) && nzchar(devices)) {
    params$devices <- devices
  }

  params
}

catboost_regression_loss_functions <- function() {
  c(
    "rmse", "mae", "mape", "poisson", "quantile", "loglinquantile",
    "tweedie", "huber", "expectile", "rmsewithuncertainty", "cox",
    "survival:aft", "regression"
  )
}

catboost_is_regression_model <- function(model) {
  if ("catboost_reg" %in% class(model)) {
    return(TRUE)
  }
  loss_function <- model$params$loss_function
  if (is.null(loss_function)) {
    return(FALSE)
  }
  loss_function <- strsplit(tolower(as.character(loss_function[[1]])), ":", fixed = TRUE)[[1]][[1]]
  loss_function %in% catboost_regression_loss_functions()
}

catboost_train_with_gpu_guard <- function(learn_pool, test_pool, params) {
  tryCatch(
    catboost::catboost.train(
      learn_pool = learn_pool,
      test_pool = test_pool,
      params = params
    ),
    error = function(e) {
      if (identical(params$task_type, "GPU") &&
          grepl("CUDA|GPU|cuda", conditionMessage(e), ignore.case = TRUE)) {
        stop("EXP_CATBOOST_GPU_UNAVAILABLE: ", conditionMessage(e), call. = FALSE)
      }
      stop(e)
    }
  )
}

catboost_set_default_param <- function(params, name, value) {
  if (is.null(params[[name]])) {
    params[[name]] <- value
  }
  params
}

catboost_update_valid_data_target <- function(valid_data, y_name, convert_fun) {
  if (is.null(valid_data)) {
    return(NULL)
  }
  update_one <- function(df) {
    if (!is.null(df[[y_name]])) {
      df[[y_name]] <- convert_fun(df[[y_name]])
    }
    df
  }
  if (is.data.frame(valid_data)) {
    return(update_one(valid_data))
  }
  if (is.list(valid_data)) {
    return(lapply(valid_data, update_one))
  }
  valid_data
}

catboost_restore_model_target <- function(model, y_name, original_y) {
  if (is.null(model$df) || nrow(model$df) == 0) {
    return(model)
  }

  restored <- NULL
  row_ids <- rownames(model$df)
  if (!is.null(names(original_y)) && !is.null(row_ids) && all(row_ids %in% names(original_y))) {
    restored <- original_y[row_ids]
  } else {
    original_y <- original_y[!is.na(original_y)]
    if (length(original_y) >= nrow(model$df)) {
      restored <- original_y[seq_len(nrow(model$df))]
    }
  }

  if (!is.null(restored) && length(restored) == nrow(model$df)) {
    names(restored) <- NULL
    model$df[[y_name]] <- restored
  }

  model
}

catboost_read_metric_file <- function(path, prefix) {
  if (is.null(path) || !file.exists(path)) {
    return(NULL)
  }
  ret <- tryCatch(
    utils::read.delim(path, check.names = FALSE, stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  if (is.null(ret) || ncol(ret) == 0) {
    return(NULL)
  }
  colnames(ret)[[1]] <- "iter"
  metric_cols <- setdiff(colnames(ret), "iter")
  # CatBoost TSV headers are uppercase (e.g. "RMSE", "AUC") but the preprocessor
  # in exp_catboost.json calls expand_lightgbm_metric_aliases() which compares
  # in lowercase. Normalise metric names to lowercase so the filter matches.
  metric_cols_lower <- tolower(metric_cols)
  colnames(ret)[colnames(ret) %in% metric_cols] <- paste0(prefix, "_", metric_cols_lower)
  ret
}

catboost_build_evaluation_log <- function(model) {
  train_dir <- model$train_dir
  if (is.null(train_dir)) {
    return(NULL)
  }

  learn_log <- catboost_read_metric_file(file.path(train_dir, "learn_error.tsv"), "train")
  test_log <- catboost_read_metric_file(
    file.path(train_dir, "test_error.tsv"),
    if (isTRUE(model$valid_data_for_log_only)) "test" else "validation"
  )

  if (is.null(learn_log) && is.null(test_log)) {
    return(NULL)
  }
  if (is.null(learn_log)) {
    return(test_log)
  }
  if (is.null(test_log)) {
    log <- learn_log
  } else {
    log <- merge(learn_log, test_log, by = "iter", all = TRUE)
  }

  # CatBoost writes the loss_function metric to learn_error.tsv and the
  # eval_metric to test_error.tsv. When no validation pool is provided
  # (test_error.tsv absent) the eval_metric column (e.g. train_auc) is
  # missing, so the learning curve preprocessor filter returns 0 rows.
  # Add a train_<eval_metric> alias pointing at train_<loss_function> so
  # the filter always finds something to plot.
  eval_metric  <- tolower(strsplit(model$params$eval_metric  %||% "", ":", fixed = TRUE)[[1]][[1]])
  loss_fn      <- tolower(strsplit(model$params$loss_function %||% "", ":", fixed = TRUE)[[1]][[1]])

  if (nzchar(eval_metric) && nzchar(loss_fn) && eval_metric != loss_fn) {
    train_loss_col <- paste0("train_", loss_fn)
    train_eval_col <- paste0("train_", eval_metric)
    if (train_loss_col %in% colnames(log) && !train_eval_col %in% colnames(log)) {
      log[[train_eval_col]] <- log[[train_loss_col]]
    }
  }

  log
}

#' Formula version of CatBoost.
#'
#' @param data Dataframe to create model.
#' @param formula Formula for model.
#' @param iterations Maximum number of training iterations.
#' @param weights Weight of data for modeling.
#' @param watchlist_rate Ratio of validation data to watch learning process.
#' @param na.action How to handle data with na.
#' @param valid_data Extra validation data to evaluate during training.
#' @param valid_data_for_log_only If TRUE, \code{valid_data} (e.g. the test set) is passed to CatBoost
#'   only to record the learning curve. Early stopping is turned off and \code{use_best_model} is FALSE,
#'   so it never decides when to stop or which iteration to keep.
#' @param params CatBoost training parameters.
#' @export
fml_catboost <- function(data,
                         formula,
                         iterations = 100,
                         weights = NULL,
                         watchlist_rate = 0,
                         na.action = na.pass,
                         valid_data = NULL,
                         valid_data_for_log_only = FALSE,
                         params = list(),
                         ...) {
  loadNamespace("catboost")

  term <- terms(formula, data = data)
  df_for_model <- tryCatch({
    do.call(model.frame, list(term, data = data, weights = substitute(weights), na.action = na.action))
  }, error = function(e) {
    if (e$message == "missing values in object") {
      stop("There are NAs in the training data. You might want to set 'na.action' parameter to 'na.pass' or impute NAs manually.")
    }
    stop(e)
  })

  if (nrow(df_for_model) == 0) {
    stop("No valid data to create catboost model after removing NA.")
  }

  y <- model.response(df_for_model)
  keep_idx <- !is.na(y)
  df_for_model <- df_for_model[keep_idx, , drop = FALSE]
  y <- y[keep_idx]

  if (nrow(df_for_model) == 0) {
    stop("No valid data to create catboost model after removing NA in target.")
  }

  y_name <- all.vars(term)[[1]]
  model_frame_parts <- catboost_extract_model_frame_parts(df_for_model, y_name)
  predictor_cols <- model_frame_parts$predictor_cols
  weight <- model_frame_parts$weights
  prepared <- catboost_prepare_predictor_frame(df_for_model, predictor_cols)

  validation_pool <- NULL
  validation_data <- NULL
  validation_weight <- NULL
  if (!is.null(valid_data)) {
    if (is.data.frame(valid_data)) {
      validation_data <- valid_data
    } else if (is.list(valid_data) && length(valid_data) > 0) {
      validation_data <- valid_data[[1]]
    }
  } else if (watchlist_rate > 0 && nrow(df_for_model) > 1) {
    # The validation slice keeps both classes (NULL: no usable slice, train without one; tam#41427 F2).
    validation_index <- watchlist_validation_index(y, watchlist_rate, size = floor(length(y) * watchlist_rate))
    if (!is.null(validation_index)) {
      validation_data <- safe_slice(df_for_model, validation_index, remove = FALSE)
      validation_weight <- if (!is.null(weight)) weight[validation_index] else NULL
      df_for_model <- safe_slice(df_for_model, validation_index, remove = TRUE)
      weight <- if (!is.null(weight)) weight[-validation_index] else NULL
      y <- df_for_model[[y_name]]
      prepared <- catboost_prepare_predictor_frame(df_for_model, predictor_cols)
    }
  }

  learn_pool <- catboost_load_pool(
    data = prepared$data,
    label = y,
    cat_features = prepared$cat_features,
    weight = weight
  )

  if (!is.null(validation_data) && nrow(validation_data) > 0) {
    validation_model_frame <- tryCatch({
      model.frame(term, data = validation_data, na.action = na.pass)
    }, error = function(e) validation_data)
    validation_y <- validation_model_frame[[y_name]]
    validation_parts <- catboost_extract_model_frame_parts(validation_model_frame, y_name)
    if (is.null(validation_weight)) {
      validation_weight <- validation_parts$weights
    }
    validation_prepared <- catboost_prepare_predictor_frame(validation_model_frame, predictor_cols)
    validation_pool <- catboost_load_pool(
      data = validation_prepared$data,
      label = validation_y,
      cat_features = validation_prepared$cat_features,
      weight = validation_weight
    )
  }

  params <- catboost_set_default_param(params, "iterations", iterations)
  if (isTRUE(valid_data_for_log_only)) {
    # The data is only for the learning curve: do not let it stop training or pick the best iteration.
    params$od_type <- NULL
    params$od_wait <- NULL
    params$use_best_model <- FALSE
  }
  if (is.null(params$train_dir)) {
    train_dir <- tempfile("catboost_train_")
    dir.create(train_dir, recursive = TRUE, showWarnings = FALSE)
    params$train_dir <- train_dir
  } else {
    train_dir <- params$train_dir
  }
  if (is.null(params$logging_level)) {
    params$logging_level <- "Silent"
  }

  booster <- catboost_train_with_gpu_guard(learn_pool, validation_pool, params)

  ret <- list(
    booster = booster,
    terms = term,
    x_names = predictor_cols,
    xlevels = .getXlevels(term, df_for_model),
    df = df_for_model,
    params = params,
    train_pool = learn_pool,
    validation_pool = validation_pool,
    valid_data_for_log_only = isTRUE(valid_data_for_log_only),
    cat_features = prepared$cat_features,
    weights = weight,
    train_dir = train_dir
  )
  class(ret) <- c("fml_catboost", "catboost_exp")
  ret$evaluation_log <- catboost_build_evaluation_log(ret)
  ret
}

#' Formula version of CatBoost (binary classification).
#' @export
catboost_binary <- function(data, formula, output_type = "probability", eval_metric = "AUC", params = list(), ...) {
  loadNamespace("catboost")

  vars <- all.vars(formula)
  y_name <- vars[[1]]
  y_vals <- data[[y_name]]
  original_y_vals <- y_vals
  names(original_y_vals) <- rownames(data)

  label_levels <- c(0, 1)
  if (is.logical(y_vals)) {
    label_levels <- c(FALSE, TRUE)
    y_vals <- as.numeric(y_vals)
  } else if (!all(y_vals[!is.na(y_vals)] %in% c(0, 1))) {
    factored <- as.factor(data[[y_name]])
    label_levels <- to_same_type(levels(factored), data[[y_name]])
    if (length(label_levels) != 2) {
      stop("target variable must have 2 unique values")
    }
    y_vals <- as.numeric(factored) - 1
  }

  data[[y_name]] <- y_vals
  convert_valid_y <- function(vals) {
    if (is.logical(vals)) {
      return(as.numeric(vals))
    }
    if (all(vals[!is.na(vals)] %in% c(0, 1))) {
      return(vals)
    }
    mapping <- c(0, 1)
    names(mapping) <- as.character(label_levels)
    as.numeric(mapping[as.character(vals)])
  }
  params <- catboost_set_default_param(params, "loss_function", "Logloss")
  params <- catboost_set_default_param(params, "eval_metric", eval_metric)

  dots <- list(...)
  if (!is.null(dots$valid_data)) {
    dots$valid_data <- catboost_update_valid_data_target(dots$valid_data, y_name, convert_valid_y)
  }

  ret <- do.call(fml_catboost, c(list(data = data, formula = formula, params = params), dots))
  class(ret) <- c("catboost_binary", "catboost_exp", setdiff(class(ret), "catboost_exp"))
  ret <- catboost_restore_model_target(ret, y_name, original_y_vals)
  ret$y_levels <- label_levels
  ret$output_type <- output_type
  ret$terms_mapping <- stats::setNames(colnames(data), colnames(data))
  ret$classification_type <- "binary"
  ret$orig_target_col <- y_name
  ret$prediction_training <- predict_catboost(ret, ret$df)
  ret
}

#' Formula version of CatBoost (multiclass classification).
#' @export
catboost_multi <- function(data, formula, output_type = "softprob", eval_metric = "MultiClass", params = list(), ...) {
  loadNamespace("catboost")

  vars <- all.vars(formula)
  y_name <- vars[[1]]
  y_vals <- data[[y_name]]
  original_y_vals <- y_vals
  names(original_y_vals) <- rownames(data)

  label_levels <- if (is.logical(y_vals)) {
    c(FALSE, TRUE)
  } else if (is.factor(y_vals)) {
    sort(unique(data[[y_name]]))
  } else {
    factored <- as.factor(data[[y_name]])
    to_same_type(levels(factored), data[[y_name]])
  }

  if (is.logical(y_vals)) {
    y_vals <- as.numeric(y_vals)
  } else if (is.factor(y_vals)) {
    mapping <- 0:(length(label_levels) - 1)
    names(mapping) <- as.character(label_levels)
    y_vals <- mapping[as.character(y_vals)]
  } else {
    factored <- as.factor(data[[y_name]])
    y_vals <- as.numeric(factored) - 1
  }

  data[[y_name]] <- y_vals
  convert_valid_y <- function(vals) {
    if (is.logical(vals)) {
      return(as.numeric(vals))
    }
    mapping <- 0:(length(label_levels) - 1)
    names(mapping) <- as.character(label_levels)
    as.numeric(mapping[as.character(vals)])
  }
  params <- catboost_set_default_param(params, "loss_function", "MultiClass")
  params <- catboost_set_default_param(params, "eval_metric", eval_metric)

  dots <- list(...)
  if (!is.null(dots$valid_data)) {
    dots$valid_data <- catboost_update_valid_data_target(dots$valid_data, y_name, convert_valid_y)
  }

  ret <- do.call(fml_catboost, c(list(data = data, formula = formula, params = params), dots))
  class(ret) <- c("catboost_multi", "catboost_exp", setdiff(class(ret), "catboost_exp"))
  ret <- catboost_restore_model_target(ret, y_name, original_y_vals)
  ret$y_levels <- label_levels
  ret$output_type <- output_type
  ret$terms_mapping <- stats::setNames(colnames(data), colnames(data))
  ret$classification_type <- "multi"
  ret$orig_target_col <- y_name
  ret$prediction_training <- predict_catboost(ret, ret$df)
  ret
}

#' Formula version of CatBoost (regression).
#' @export
catboost_reg <- function(data, formula, output_type = "regression", eval_metric = "RMSE", params = list(), ...) {
  loadNamespace("catboost")

  vars <- all.vars(formula)
  y_name <- vars[[1]]
  data[[y_name]] <- as.numeric(data[[y_name]])

  loss_function <- if (tolower(output_type) == "regression") "RMSE" else output_type
  params <- catboost_set_default_param(params, "loss_function", loss_function)
  params <- catboost_set_default_param(params, "eval_metric", eval_metric)

  dots <- list(...)
  if (!is.null(dots$valid_data)) {
    dots$valid_data <- catboost_update_valid_data_target(dots$valid_data, y_name, as.numeric)
  }

  ret <- do.call(fml_catboost, c(list(data = data, formula = formula, params = params), dots))
  class(ret) <- c("catboost_reg", "catboost_exp", setdiff(class(ret), "catboost_exp"))
  ret$output_type <- output_type
  ret$terms_mapping <- stats::setNames(colnames(data), colnames(data))
  ret$classification_type <- "regression"
  ret$orig_target_col <- y_name
  ret$prediction_training <- predict_catboost(ret, ret$df)
  ret
}

catboost_prediction_type <- function(model, type = c("prob", "class", "raw", "response")) {
  type <- match.arg(type)
  if (catboost_is_regression_model(model)) {
    return("RawFormulaVal")
  }
  switch(type,
    prob = "Probability",
    class = "Class",
    raw = "RawFormulaVal",
    response = if ("catboost_binary" %in% class(model) || "catboost_multi" %in% class(model)) "Probability" else "RawFormulaVal"
  )
}

predict_catboost <- function(model, df, type = c("prob", "class", "raw", "response")) {
  loadNamespace("catboost")

  type <- match.arg(type)
  y_name <- all.vars(model$terms)[[1]]
  if (is.null(df[[y_name]])) {
    df[[y_name]] <- rep(0, nrow(df))
  }

  model_frame <- model.frame(model$terms, data = df, na.action = na.pass, xlev = model$xlevels)
  predictor_cols <- model$x_names
  prepared <- catboost_prepare_predictor_frame(model_frame, predictor_cols)
  pool <- catboost_load_pool(
    data = prepared$data,
    cat_features = prepared$cat_features
  )

  pred <- catboost::catboost.predict(
    model = model$booster,
    pool = pool,
    prediction_type = catboost_prediction_type(model, type)
  )

  if ("catboost_binary" %in% class(model) && type %in% c("prob", "response")) {
    if (is.matrix(pred) && ncol(pred) >= 2) {
      pred <- pred[, 2]
    }
  }

  if ("catboost_multi" %in% class(model) && type %in% c("prob", "response")) {
    pred <- as.matrix(pred)
    if (!is.null(model$y_levels) && ncol(pred) == length(model$y_levels)) {
      colnames(pred) <- model$y_levels
    }
  }

  pred
}

#' @export
predict.catboost_exp <- function(object, newdata, type = c("prob", "class", "raw", "response"), ...) {
  predict_catboost(object, newdata, type = type)
}

augment_catboost_newdata <- function(x, newdata, type = c("regression", "binary", "multiclass"), binary_classification_threshold = 0.5) {
  type <- match.arg(type)
  predictor_variables <- all.vars(x$terms)[-1]
  predictor_variables_orig <- x$terms_mapping[predictor_variables]

  if (!is.null(x$predictor_funs)) {
    newdata <- newdata %>% mutate_predictors(x$orig_predictor_cols, x$predictor_funs)
  }

  original_data <- newdata
  cleaned_data <- apply_model_feature_spec(x, original_data) %>% dplyr::select(predictor_variables_orig)
  colnames(cleaned_data) <- predictor_variables

  if (!is.null(x$df)) {
    cleaned_data <- align_predictor_factor_levels(cleaned_data, x$df, predictor_variables)
  }

  if (nrow(cleaned_data) == 0) {
    return(data.frame())
  }

  if (type == "regression") {
    predicted_value_col <- avoid_conflict(colnames(original_data), "predicted_value")
    original_data[[predicted_value_col]] <- predict_catboost(x, cleaned_data, type = "response")
  } else if (type == "binary") {
    predicted_value_col <- avoid_conflict(colnames(original_data), "predicted_label")
    predicted_probability_col <- avoid_conflict(colnames(original_data), "predicted_probability")
    predraw <- identical(x$output_type, "rawscore")
    predicted_val <- predict_catboost(x, cleaned_data, type = if (predraw) "raw" else "prob")
    if (predraw) {
      prob <- boot::inv.logit(predicted_val)
      original_data[[predicted_probability_col]] <- prob
      original_data[[predicted_value_col]] <- predicted_val
    } else {
      original_data[[predicted_probability_col]] <- predicted_val
      original_data[[predicted_value_col]] <- predicted_val > binary_classification_threshold
    }
  } else {
    predicted <- predict_catboost(x, cleaned_data, type = "prob")
    colmax <- max.col(predicted)
    max_prob <- predicted[(colmax - 1) * nrow(predicted) + seq(nrow(predicted))]
    predicted_label <- x$y_levels[colmax]
    original_data <- ranger.set_multi_predicted_values(original_data, as.data.frame(predicted), predicted_label, max_prob, c())
  }

  original_data
}

#' @export
augment.catboost_reg <- function(x, data = NULL, newdata = NULL, data_type = "training", ...) {
  if (!is.null(newdata)) {
    return(augment_catboost_newdata(x, newdata, type = "regression"))
  }
  if (is.null(data) || nrow(data) == 0) {
    return(data.frame())
  }
  # Bring the target column to the last so that it is next to the predicted value
  # in the output; a no-op when the target column is absent (tam #37985).
  data <- relocate_target_col_last(data, x)
  predicted_value_col <- avoid_conflict(colnames(data), "predicted_value")
  if (data_type == "test") {
    predicted_nona <- extract_predicted(x, type = "test")
    predicted_nona <- restore_na(predicted_nona, attr(x$prediction_test, "unknown_category_rows_index"))
    predicted <- restore_na(predicted_nona, attr(x$prediction_test, "na.action"))
  } else {
    predicted <- extract_predicted(x, type = "training")
  }
  data[[predicted_value_col]] <- predicted
  data
}

#' @export
augment.catboost_binary <- function(x, data = NULL, newdata = NULL, data_type = "training", binary_classification_threshold = 0.5, ...) {
  if (!is.null(newdata)) {
    return(augment_catboost_newdata(x, newdata, type = "binary", binary_classification_threshold = binary_classification_threshold))
  }
  if (is.null(data) || nrow(data) == 0) {
    return(data.frame())
  }
  # Bring the target column to the last so that it is next to the predicted value
  # in the output; a no-op when the target column is absent (tam #37985).
  data <- relocate_target_col_last(data, x)
  predicted_value_col <- avoid_conflict(colnames(data), "predicted_label")
  predicted_probability_col <- avoid_conflict(colnames(data), "predicted_probability")
  if (data_type == "test") {
    predicted_prob_nona <- extract_predicted(x, type = "test")
    predicted_value_nona <- extract_predicted_binary_labels(x, type = "test", threshold = binary_classification_threshold)
    predicted_prob_nona <- restore_na(predicted_prob_nona, attr(x$prediction_test, "unknown_category_rows_index"))
    predicted_value_nona <- restore_na(predicted_value_nona, attr(x$prediction_test, "unknown_category_rows_index"))
    predicted_prob <- restore_na(predicted_prob_nona, attr(x$prediction_test, "na.action"))
    predicted_value <- restore_na(predicted_value_nona, attr(x$prediction_test, "na.action"))
  } else {
    predicted_prob <- extract_predicted(x, type = "training")
    predicted_value <- extract_predicted_binary_labels(x, threshold = binary_classification_threshold, type = "training")
  }
  data[[predicted_value_col]] <- predicted_value
  data[[predicted_probability_col]] <- predicted_prob
  data
}

#' @export
augment.catboost_multi <- function(x, data = NULL, newdata = NULL, data_type = "training", ...) {
  if (!is.null(newdata)) {
    return(augment_catboost_newdata(x, newdata, type = "multiclass"))
  }
  if (is.null(data) || nrow(data) == 0) {
    return(data.frame())
  }
  # Bring the target column to the last so that it is next to the predicted value
  # in the output; a no-op when the target column is absent (tam #37985).
  data <- relocate_target_col_last(data, x)
  if (data_type == "test") {
    predicted_value_nona <- extract_predicted_multiclass_labels(x, type = "test")
    predicted_value_nona <- restore_na(predicted_value_nona, attr(x$prediction_test, "unknown_category_rows_index"))
    predicted_value <- restore_na(predicted_value_nona, attr(x$prediction_test, "na.action"))

    predicted <- extract_predicted(x, type = "test")
    colmax <- max.col(predicted)
    max_prob_nona <- predicted[(colmax - 1) * nrow(predicted) + seq(nrow(predicted))]
    max_prob_nona <- restore_na(max_prob_nona, attr(x$prediction_test, "unknown_category_rows_index"))
    max_prob <- restore_na(max_prob_nona, attr(x$prediction_test, "na.action"))
    ranger.set_multi_predicted_values(
      data, as.data.frame(predicted), predicted_value, max_prob,
      attr(x$prediction_test, "na.action"), attr(x$prediction_test, "unknown_category_rows_index")
    )
  } else {
    predicted_value <- extract_predicted_multiclass_labels(x, type = "training")
    predicted <- extract_predicted(x, type = "training")
    colmax <- max.col(predicted)
    max_prob <- predicted[(colmax - 1) * nrow(predicted) + seq(nrow(predicted))]
    ranger.set_multi_predicted_values(data, as.data.frame(predicted), predicted_value, max_prob, c())
  }
}

#' @export
augment.catboost_exp <- function(x, data = NULL, newdata = NULL, ...) {
  if ("catboost_reg" %in% class(x)) {
    augment.catboost_reg(x, data, newdata, ...)
  } else if ("catboost_binary" %in% class(x)) {
    augment.catboost_binary(x, data, newdata, ...)
  } else if ("catboost_multi" %in% class(x)) {
    augment.catboost_multi(x, data, newdata, ...)
  }
}

importance_catboost <- function(model, type = "PredictionValuesChange") {
  loadNamespace("catboost")

  imp <- tryCatch({
    catboost::catboost.get_feature_importance(
      model = model$booster,
      pool = model$train_pool,
      type = type
    )
  }, error = function(e) {
    return(simpleError(e$message))
  })
  if ("error" %in% class(imp)) {
    return(imp)
  }

  ret <- tibble::tibble(
    variable = model$x_names,
    importance = as.numeric(imp),
    importance_type = type
  )
  ret <- ret %>% dplyr::arrange(-importance)
  ret
}

calc_permutation_importance_catboost_regression <- function(fit, target, vars, data) {
  if (!requireNamespace("mmpf", quietly = TRUE)) {
    return(simpleError("Package 'mmpf' is not available. Permutation importance cannot be calculated."))
  }
  importances <- purrr::map(as.list(vars), function(var) {
    mmpf::permutationImportance(
      data, var, target, fit, nperm = 1,
      predict.fun = function(object, newdata) { predict_catboost(object, newdata) },
      loss.fun = function(x, y) { sum((x - y) ^ 2, na.rm = TRUE) / length(x) }
    )
  })
  importances <- purrr::flatten_dbl(importances)
  tibble::tibble(variable = vars, importance = pmax(importances, 0), importance_type = "permutation") %>%
    dplyr::arrange(-importance)
}

calc_permutation_importance_catboost_binary <- function(fit, target, vars, data) {
  if (!requireNamespace("mmpf", quietly = TRUE)) {
    return(simpleError("Package 'mmpf' is not available. Permutation importance cannot be calculated."))
  }
  importances <- purrr::map(as.list(vars), function(var) {
    mmpf::permutationImportance(
      data, var, target, fit, nperm = 1,
      predict.fun = function(object, newdata) { predict_catboost(object, newdata) },
      loss.fun = function(x, y) { -sum(log(1 - abs(x - permutation_importance_target(y))), na.rm = TRUE) }
    )
  })
  importances <- purrr::flatten_dbl(importances)
  tibble::tibble(variable = vars, importance = pmax(importances, 0), importance_type = "permutation") %>%
    dplyr::arrange(-importance)
}

calc_permutation_importance_catboost_multiclass <- function(fit, target, vars, data) {
  if (!requireNamespace("mmpf", quietly = TRUE)) {
    return(simpleError("Package 'mmpf' is not available. Permutation importance cannot be calculated."))
  }
  importances <- purrr::map(as.list(vars), function(var) {
    mmpf::permutationImportance(
      data, var, target, fit, nperm = 1,
      predict.fun = function(object, newdata) { predict_catboost(object, newdata) },
      loss.fun = function(x, y) {
        sum(-log(x[match(permutation_importance_target(y)[row(x)], colnames(x)) == col(x)]), na.rm = TRUE)
      }
    )
  })
  importances <- purrr::flatten_dbl(importances)
  tibble::tibble(variable = vars, importance = pmax(importances, 0), importance_type = "permutation") %>%
    dplyr::arrange(-importance)
}

partial_dependence.catboost <- function(fit, vars = colnames(data),
                                        n = c(min(nrow(unique(data[, vars, drop = FALSE])), 25L), nrow(data)),
                                        classification = FALSE, interaction = FALSE, uniform = TRUE, data, ...) {
  if (!requireNamespace("mmpf", quietly = TRUE)) {
    return(NULL)
  }

  target <- all.vars(fit$terms)[[1]]
  predict.fun <- function(object, newdata) {
    predict_catboost(object, newdata)
  }

  points <- list()
  quantile_points <- list()
  for (cname in vars) {
    if (is.numeric(data[[cname]])) {
      coldata <- data[[cname]]
      minv <- min(coldata, na.rm = TRUE)
      maxv <- max(coldata, na.rm = TRUE)
      grid <- minv + (0:20) / 20 * (maxv - minv)
      quantile_grid <- stats::quantile(coldata, probs = 1:24 / 25)
      quantile_points[[cname]] <- quantile_grid
      points[[cname]] <- sort(unique(c(grid, quantile_grid)))
    } else {
      points[[cname]] <- unique(data[[cname]])
    }
  }

  args <- list(
    data = data,
    vars = vars,
    n = n,
    model = fit,
    points = points,
    predict.fun = predict.fun,
    ...
  )

  if (length(vars) > 1L & !interaction) {
    pd <- data.table::rbindlist(sapply(vars, function(x) {
      args$vars <- x
      if ("points" %in% names(args)) args$points <- args$points[x]
      mp <- do.call(mmpf::marginalPrediction, args)
      if (!classification) names(mp)[ncol(mp)] <- target
      mp
    }, simplify = FALSE), fill = TRUE)
    data.table::setcolorder(pd, c(vars, colnames(pd)[!colnames(pd) %in% vars]))
  } else {
    pd <- do.call(mmpf::marginalPrediction, args)
    if (!classification) names(pd)[ncol(pd)] <- target
  }

  attr(pd, "class") <- c("pd", "data.frame")
  attr(pd, "interaction") <- interaction == TRUE
  attr(pd, "target") <- if (!classification) target else as.character(fit$y_levels)
  attr(pd, "vars") <- vars
  attr(pd, "points") <- points
  attr(pd, "quantile_points") <- quantile_points
  pd
}

#' Build CatBoost model for Analytics View.
#' @param split Split spec for resolve_test_index() (method, test_rate, seed, group_col, split_col,
#'   test_row_ids, prepare). NULL (default) keeps the test_rate / test_split_type / seed behavior.
#'   prepare = list(max_nrow, seed) first runs Auto Fit's data preparation (auto_fit_prepare_data: seeded
#'   sampling, rows with an NA target removed) on df, then resolves the split on the prepared rows.
#' @param score_only If TRUE, skip variable importance, partial dependence (for Auto Fit CV folds).
#'   Predictions and the test score are the same as with FALSE. The model stores the flag as model$score_only.
#' @param nrounds_fixed NULL, or a whole number of at least 1. When set, train exactly this many iterations with
#'   early stopping (od_type / od_wait, use_best_model) and the watchlist hold-out turned off.
#' @param features NULL, or a feature spec (a list of feature definitions, see fit_feature_spec;
#'   no target_encoding, since CatBoost encodes categories itself). The spec is
#'   fit on the training rows only, its columns are added as predictors, and the state is stored as
#'   model$feature_spec_state so that augment / add_prediction rebuild the same columns on new data.
#' @export
exp_catboost <- function(df,
                         target,
                         ...,
                         target_fun = NULL,
                         predictor_funs = NULL,
                         max_nrow = 50000,
                         iterations = 100,
                         od_wait = 20,
                         depth = 6,
                         learning_rate = 0.03,
                         l2_leaf_reg = 3,
                         border_count = 254,
                         rsm = 1.0,
                         boosting_type = "Plain",
                         bootstrap_type = "Bayesian",
                         bagging_temperature = 1.0,
                         subsample = 0.8,
                         task_type = "CPU",
                         devices = NULL,
                         random_strength = 1,
                         leaf_estimation_method = "Newton",
                         leaf_estimation_iterations = NULL,
                         score_function = "Cosine",
                         output_type_regression = "regression",
                         eval_metric_regression = "RMSE",
                         output_type_binary = "probability",
                         eval_metric_binary = "AUC",
                         output_type_multiclass = "softprob",
                         eval_metric_multiclass = "MultiClass",
                         target_n = 20,
                         predictor_n = 12,
                         smote = FALSE,
                         smote_target_minority_perc = 40,
                         smote_max_synth_perc = 200,
                         smote_k = 5,
                         smote_keep_synthetic = TRUE,
                         importance_measure = "permutation",
                         max_pd_vars = NULL,
                         pd_sample_size = 500,
                         pd_grid_resolution = 20,
                         pd_with_bin_means = TRUE,
                         seed = 1,
                         test_rate = 0.0,
                         test_split_type = "random",
                         watchlist_rate = 0,
                         split = NULL, # Split spec for resolve_test_index(). NULL uses test_rate / test_split_type.
                         score_only = FALSE, # TRUE skips variable importance and partial dependence (Auto Fit CV folds). The test score is unchanged.
                         nrounds_fixed = NULL, # When set, train exactly this many rounds: early stopping and the watchlist are off (Auto Fit retrain).
                         features = NULL, # Feature spec, fit on the training rows only (Auto Fit). NULL adds no features.
                         thread_count = NULL # CatBoost's thread_count. NULL: CatBoost's default (every core), as before (tam#41680).
                         ) {
  validate_test_split_type(test_split_type)
  validate_score_only(score_only)
  validate_nrounds_fixed(nrounds_fixed)
  validate_thread_count(thread_count, "thread_count")
  if (!is.null(nrounds_fixed)) {
    # Train exactly nrounds_fixed iterations on every training row: no watchlist hold-out, and the
    # overfitting detector and use_best_model are turned off below.
    iterations <- as.integer(nrounds_fixed)
    watchlist_rate <- 0
  }
  loadNamespace("catboost")

  if (test_rate < 0 | 1 < test_rate) {
    stop("test_rate must be between 0 and 1")
  } else if (test_rate == 1) {
    stop("test_rate must be less than 1")
  }
  split <- parse_model_spec_arg(split, "split") # tam sends split and features as JSON text.
  prepared_input <- apply_split_prepare(df, split, tidyselect::vars_select(names(df), !!rlang::enquo(target))) # split$prepare: Auto Fit's data preparation (tam#41427).
  df <- prepared_input$df
  split <- prepared_input$split
  features <- parse_model_spec_arg(features, "features")
  split <- validate_split(split, test_rate, data = df)
  test_mode <- split_test_mode(split, test_rate)
  split_key_vals <- split_key_values(df, split)

  target_col <- tidyselect::vars_select(names(df), !!rlang::enquo(target))
  orig_selected_cols <- tidyselect::vars_select(names(df), !!!rlang::quos(...))
  excluded_ret <- exclude_split_predictors(orig_selected_cols, predictor_funs, split)
  orig_selected_cols <- excluded_ret$cols
  predictor_funs <- excluded_ret$predictor_funs

  target_funs <- NULL
  if (!is.null(target_fun)) {
    target_funs <- list(target_fun)
    names(target_funs) <- target_col
    df <- df %>% mutate_predictors(target_col, target_funs)
  }

  if (!is.null(predictor_funs)) {
    df <- df %>% mutate_predictors(orig_selected_cols, predictor_funs)
    selected_cols <- names(unlist(predictor_funs))
  } else {
    selected_cols <- orig_selected_cols
  }
  feature_sources <- capture_feature_sources(df, features, target_col, allow_target_encoding = FALSE)
  # NULL keeps the original date part names; Auto Fit's split asks for the short ones (R/date_part_names.R).
  date_part_names <- model_date_part_names(prepared_input$short_date_part_names, df, selected_cols)

  grouped_cols <- grouped_by(df)
  selected_cols <- stringr::str_sort(selected_cols)

  is_target_numeric <- is.numeric(df[[target_col]])
  is_target_logical <- is.logical(df[[target_col]])

  orig_levels <- NULL
  if (is.factor(df[[target_col]])) {
    orig_levels <- levels(df[[target_col]])
  } else if (is.logical(df[[target_col]])) {
    orig_levels <- c("TRUE", "FALSE")
  }

  clean_ret <- cleanup_df(df, target_col, selected_cols, grouped_cols, target_n, predictor_n)
  clean_df <- clean_ret$clean_df
  name_map <- clean_ret$name_map
  clean_target_col <- clean_ret$clean_target_col
  clean_cols <- clean_ret$clean_cols
  split_key <- attach_split_key(clean_df, split_key_vals)
  clean_df <- split_key$clean_df
  feature_rows <- attach_feature_rows(clean_df, feature_sources)
  clean_df <- feature_rows$clean_df
  feature_na_cols <- feature_keep_na_cols(feature_sources, name_map)
  classification_type <- get_classification_type(clean_df[[clean_target_col]])

  each_func <- function(df) {
    tryCatch({
      if (!is.null(seed)) {
        set.seed(seed)
      }

      unique_val <- unique(df[[clean_target_col]])
      sample_size <- if (smote && length(unique_val[!is.na(unique_val)]) == 2) NULL else max_nrow
      orig_predictor_classes <- capture_df_column_classes(df, clean_cols)

      numeric_pred_cols <- clean_cols[sapply(clean_cols, function(col) is.numeric(df[[col]]))]
      if (length(numeric_pred_cols) > 0) {
        inf_flags <- lapply(numeric_pred_cols, function(col) is.infinite(df[[col]]))
        rows_with_inf <- rowSums(do.call(cbind, inf_flags)) > 0
        inf_removed_rows <- sum(rows_with_inf)
      } else {
        inf_removed_rows <- 0
      }
      if (inf_removed_rows == nrow(df)) {
        stop("All rows were removed due to Inf values in predictors. Please check your data.")
      }

      # Mark a given split's test rows before the cleanup drops rows (NA / Inf predictors, sampling),
      # so the split picks the rows it picks on the data this function received.
      marked <- mark_split_test_rows(df, split, test_rate, seed, clean_target_col, split_key$key_col)
      df <- marked$df
      clean_df_ret <- cleanup_df_per_group(
        df, clean_target_col, sample_size, clean_cols, name_map, predictor_n,
        filter_numeric_na = FALSE, convert_logical = FALSE, keep_na_cols = feature_na_cols,
        date_part_names = date_part_names
      )
      if (is.null(clean_df_ret)) {
        return(NULL)
      }

      df <- clean_df_ret$df
      c_cols <- clean_df_ret$c_cols
      if (length(c_cols) == 0) {
        stop("Invalid Predictors: Only one unique value.")
      }
      name_map <- clean_df_ret$name_map
      inf_removed_message <- if (inf_removed_rows > 0) {
        paste0("Note: ", inf_removed_rows, " row(s) with Inf values in predictors were automatically removed.")
      } else {
        NULL
      }

      source_data <- df
      test_index <- marked_test_index(source_data, marked$flag_col, test_rate, test_split_type, clean_target_col)
      source_data <- drop_split_key(source_data, marked$flag_col)
      # Fit the feature spec on the training rows only, before SMOTE and training.
      feature_ret <- add_feature_columns(feature_sources, source_data, test_index, feature_rows$row_col, c_cols, name_map, seed,
                                         date_part_names = date_part_names)
      source_data <- feature_ret$source_data
      c_cols <- feature_ret$c_cols
      name_map <- feature_ret$name_map
      df <- safe_slice(source_data, test_index, remove = TRUE)

      df_test_temp <- NULL
      if (test_mode) {
        df_test_temp <- safe_slice(source_data, test_index, remove = FALSE)
      }
      df_train_original <- df

      unique_val <- unique(df[[clean_target_col]])
      smote_applied <- FALSE
      if (smote && length(unique_val[!is.na(unique_val)]) == 2) {
        df <- df %>% exp_balance(clean_target_col, target_size = max_nrow, target_minority_perc = smote_target_minority_perc, max_synth_perc = smote_max_synth_perc, k = smote_k)
        smote_applied <- "synthesized" %in% colnames(df)
        if (smote_keep_synthetic && smote_applied) {
          if (test_mode) {
            df_test_temp$synthesized <- FALSE
            source_data <- bind_rows(df, df_test_temp)
            test_index <- (nrow(df) + 1):nrow(source_data)
          } else {
            source_data <- df
          }
        } else if (smote_applied && "synthesized" %in% names(df)) {
          df <- df %>% dplyr::select(-synthesized)
        }
      }

      df_test <- NULL
      df_test_clean <- NULL
      na_row_numbers_test <- NULL
      unknown_category_rows_index <- NULL
      valid_data <- NULL
      # The test set is only for reporting (test score, learning curve). It must not
      # decide when to stop or which iteration to keep (#41425).
      valid_data_for_log_only <- FALSE
      if (test_mode) {
        df_test <- safe_slice(source_data, test_index, remove = FALSE)
        df_test_clean <- cleanup_df_for_test(df_test, df, c_cols)
        stop_if_no_test_rows(df_test_clean, df_test, df, c_cols, name_map)
        na_row_numbers_test <- attr(df_test_clean, "na_row_numbers")
        unknown_category_rows_index <- attr(df_test_clean, "unknown_category_rows_index")
        if (watchlist_rate == 0 && !is.null(df_test_clean) && nrow(df_test_clean) > 0) {
          valid_data <- list(test = df_test_clean)
          valid_data_for_log_only <- TRUE
        }
      }

      rev_name_map <- names(name_map)
      names(rev_name_map) <- name_map
      new_names <- rev_name_map[colnames(source_data)]
      colnames(source_data) <- ifelse(is.na(new_names), colnames(source_data), new_names)

      rhs <- paste0("`", c_cols, "`", collapse = " + ")
      fml <- as.formula(paste(clean_target_col, " ~ ", rhs))

      params <- catboost_build_params(
        classification_type = if (is_target_logical) "binary" else if (is_target_numeric) "regression" else "multiclass",
        iterations = iterations,
        od_wait = od_wait,
        depth = depth,
        learning_rate = learning_rate,
        l2_leaf_reg = l2_leaf_reg,
        border_count = border_count,
        rsm = rsm,
        boosting_type = boosting_type,
        bootstrap_type = bootstrap_type,
        bagging_temperature = bagging_temperature,
        subsample = subsample,
        task_type = task_type,
        devices = devices,
        random_strength = random_strength,
        leaf_estimation_method = leaf_estimation_method,
        leaf_estimation_iterations = leaf_estimation_iterations,
        score_function = score_function,
        output_type_regression = output_type_regression,
        eval_metric_regression = eval_metric_regression,
        output_type_binary = output_type_binary,
        eval_metric_binary = eval_metric_binary,
        output_type_multiclass = output_type_multiclass,
        eval_metric_multiclass = eval_metric_multiclass,
        seed = seed
      )
      if (!is.null(thread_count)) params$thread_count <- as.integer(thread_count)
      if (!is.null(nrounds_fixed)) {
        # Without these, a test set passed as valid_data would stop training early (od_type / od_wait)
        # and shrink the model to its best iteration on that set (use_best_model).
        params$od_type <- NULL
        params$od_wait <- NULL
        params$use_best_model <- FALSE
      }

      if (is_target_logical) {
        model <- catboost_binary(
          df, fml,
          iterations = iterations,
          watchlist_rate = watchlist_rate,
          output_type = output_type_binary,
          eval_metric = eval_metric_binary,
          params = params,
          valid_data = valid_data,
          valid_data_for_log_only = valid_data_for_log_only
        )
      } else if (is_target_numeric) {
        model <- catboost_reg(
          df, fml,
          iterations = iterations,
          watchlist_rate = watchlist_rate,
          output_type = output_type_regression,
          eval_metric = eval_metric_regression,
          params = params,
          valid_data = valid_data,
          valid_data_for_log_only = valid_data_for_log_only
        )
      } else {
        model <- catboost_multi(
          df, fml,
          iterations = iterations,
          watchlist_rate = watchlist_rate,
          output_type = output_type_multiclass,
          eval_metric = eval_metric_multiclass,
          params = params,
          valid_data = valid_data,
          valid_data_for_log_only = valid_data_for_log_only
        )
      }

      model$evaluation_log <- catboost_build_evaluation_log(model)
      model$prediction_training <- if (smote_applied && !smote_keep_synthetic) {
        predict_catboost(model, df_train_original)
      } else {
        predict_catboost(model, df)
      }

      if (test_mode) {
        if (is.null(df_test_clean) || nrow(df_test_clean) == 0) {
          df_test_clean <- if (!is.null(df_test) && is.data.frame(df_test)) df_test[0, , drop = FALSE] else data.frame()
        }
        prediction_test <- predict_catboost(model, df_test_clean)
        attr(prediction_test, "na.action") <- na_row_numbers_test
        attr(prediction_test, "unknown_category_rows_index") <- unknown_category_rows_index
        model$prediction_test <- prediction_test
        model$df_test <- df_test_clean
      }

      if (score_only) {
        # score_only = TRUE (Auto Fit CV folds): skip variable importance and partial dependence.
        # The predictions above are already final, so the test score matches a normal run (PRD D19).
        model$imp_df <- score_only_skipped_importance()
        model$imp_vars <- character(0)
        model$partial_dependence <- NULL
      } else {
        if (is.null(max_pd_vars)) {
          max_pd_vars <- 20
        }
        max_pd_vars <- suppressWarnings(as.integer(max_pd_vars))
        if (is.na(max_pd_vars) || max_pd_vars < 0) {
          max_pd_vars <- 0
        }

        if (length(c_cols) > 1) {
          if (importance_measure == "permutation") {
            model$imp_df <- if (is_target_logical) {
              calc_permutation_importance_catboost_binary(model, clean_target_col, c_cols, df)
            } else if (is_target_numeric) {
              calc_permutation_importance_catboost_regression(model, clean_target_col, c_cols, df)
            } else {
              calc_permutation_importance_catboost_multiclass(model, clean_target_col, c_cols, df)
            }
          } else if (importance_measure == "firm") {
            model$imp_df <- NULL
          } else {
            native_type <- switch(importance_measure,
              catboost_prediction_values_change = "PredictionValuesChange",
              catboost_loss_function_change = "LossFunctionChange",
              "PredictionValuesChange"
            )
            model$imp_df <- importance_catboost(model, native_type)
          }

          if (importance_measure == "firm") {
            imp_vars <- c_cols
          } else if ("error" %in% class(model$imp_df)) {
            imp_vars <- c_cols[seq_len(min(length(c_cols), max_pd_vars))]
          } else {
            imp_vars <- model$imp_df$variable
            imp_vars <- imp_vars[seq_len(min(length(imp_vars), max_pd_vars))]
          }
        } else {
          model$imp_df <- simpleError("Variable importance requires two or more variables.")
          imp_vars <- c_cols
        }

        imp_vars <- as.character(imp_vars)
        model$imp_vars <- imp_vars
        if (length(imp_vars) > 0) {
          model$partial_dependence <- partial_dependence.catboost(
            model, vars = imp_vars, data = df,
            n = c(pd_grid_resolution, min(nrow(df), pd_sample_size)),
            classification = !(is_target_numeric || is_target_logical)
          )
        } else {
          model$partial_dependence <- NULL
        }

        if (importance_measure == "firm") {
          if (length(c_cols) > 1) {
            if (is.null(model$partial_dependence)) {
              model$imp_df <- simpleError("Package 'mmpf' is not available. FIRM importance cannot be calculated.")
            } else {
              pdp_target_col <- attr(model$partial_dependence, "target")
              model$imp_df <- importance_firm(model$partial_dependence, pdp_target_col, imp_vars)
              imp_vars <- model$imp_df$variable
              imp_vars <- imp_vars[seq_len(min(length(imp_vars), max_pd_vars))]
              model$imp_vars <- imp_vars
              model$partial_dependence <- shrink_partial_dependence_data(model$partial_dependence, imp_vars)
            }
          } else {
            model$imp_df <- simpleError("Variable importance requires two or more variables.")
            imp_vars <- c_cols
          }
        }

        if (length(imp_vars) > 0 && pd_with_bin_means && (is_target_logical || is_target_numeric)) {
          model$partial_binning <- calc_partial_binning_data(df, clean_target_col, imp_vars)
        }
      }

      model$score_only <- score_only # Tells the tidiers that importance and partial dependence were skipped.
      model$feature_spec_state <- feature_ret$state # NULL without features. Re-applied by augment on new data.
      model$date_part_columns <- date_part_names # NULL with the original names. add_model_date_parts() makes them on new data.
      model$classification_type <- classification_type
      model$orig_levels <- orig_levels
      model$terms_mapping <- names(name_map)
      names(model$terms_mapping) <- name_map
      # tam#39340: prediction_training was made on the original training rows (df_train_original) when SMOTE was applied
      # without keeping the synthetic rows. extract_actual() reads the actual values from model$df, so it has to hold the same rows.
      model$df <- if (smote_applied && !smote_keep_synthetic) df_train_original else df
      model$formula_terms <- terms(fml)
      attr(model$formula_terms, ".Environment") <- NULL
      model$sampled_nrow <- clean_df_ret$sampled_nrow
      model$orig_target_col <- target_col
      model$call_info <- list(categorical_features = length(model$cat_features))

      if (!is.null(target_funs)) {
        model$target_funs <- target_funs
      }
      if (!is.null(predictor_funs)) {
        model$orig_predictor_cols <- orig_selected_cols
        attr(predictor_funs, "LC_TIME") <- Sys.getlocale("LC_TIME")
        attr(predictor_funs, "sysname") <- Sys.info()[["sysname"]]
        attr(predictor_funs, "lubridate.week.start") <- getOption("lubridate.week.start")
        model$predictor_funs <- predictor_funs
      }
      model$orig_predictor_classes <- orig_predictor_classes

      if (!is.null(inf_removed_message)) {
        model$inf_removed_rows <- inf_removed_rows
        model$inf_removed_message <- inf_removed_message
      }

      list(model = model, test_index = test_index, source_data = source_data)
    }, error = function(e) {
      if (length(grouped_cols) > 0) {
        class(e) <- c("catboost_exp", class(e))
        list(model = e, test_index = NULL, source_data = NULL)
      } else {
        stop(e)
      }
    })
  }

  model_and_data_col <- "model_and_data"
  ret <- do_on_each_group(clean_df, each_func, name = model_and_data_col, with_unnest = FALSE)
  if (length(grouped_cols) > 0) {
    ret <- ret %>% tidyr::nest(-grouped_cols)
  } else {
    ret <- ret %>% tidyr::nest()
  }

  ret <- ret %>% dplyr::ungroup()
  ret <- ret %>%
    dplyr::mutate(model = purrr::imap(data, function(df, idx) {
      tryCatch(df[[model_and_data_col]][[1]]$model, error = function(e) {
        stop(paste0(e$message, " (while extracting model from group ", idx, ")"), call. = FALSE)
      })
    })) %>%
    dplyr::mutate(.test_index = purrr::imap(data, function(df, idx) {
      tryCatch(df[[model_and_data_col]][[1]]$test_index, error = function(e) {
        stop(paste0(e$message, " (while extracting test_index from group ", idx, ")"), call. = FALSE)
      })
    })) %>%
    dplyr::mutate(source.data = purrr::imap(data, function(df, idx) {
      tryCatch({
        data <- df[[model_and_data_col]][[1]]$source_data
        if (length(grouped_cols) > 0 && !is.null(data)) data %>% dplyr::select(-grouped_cols) else data
      }, error = function(e) {
        stop(paste0(e$message, " (while extracting source.data from group ", idx, ")"), call. = FALSE)
      })
    })) %>%
    dplyr::select(-data)

  if (length(grouped_cols) > 0) {
    ret <- ret %>% dplyr::rowwise(grouped_cols)
  } else {
    ret <- ret %>% dplyr::rowwise()
  }

  if (purrr::every(ret$model, function(x) { "error" %in% class(x) })) {
    stop(ret$model[[1]])
  }

  ret
}

#' @export
glance.catboost_exp <- function(x, pretty.name = FALSE, report_metrics = FALSE, ...) {
  if ("error" %in% class(x)) {
    return(data.frame(Note = x$message))
  }
  if (!("catboost_reg" %in% class(x))) {
    stop("glance.catboost_exp should not be called for classification")
  }
  predicted <- extract_predicted(x)
  actual <- extract_actual(x)
  root_mean_square_error <- rmse(predicted, actual)
  rsq <- r_squared(actual, predicted)
  n <- length(actual)
  ret <- data.frame(r_squared = rsq, root_mean_square_error = root_mean_square_error, n = n)
  # Opt-in MAE / Mean Error for Analytics Report parity with glance.rpart (#37256, tam#37510).
  if (isTRUE(report_metrics)) {
    ret <- ret %>% dplyr::mutate(mean_absolute_error = mae(actual, predicted),
                                 mean_error = exploratory::mean_error(actual, predicted))
  }
  if (pretty.name) {
    map <- list(`R Squared` = as.symbol("r_squared"), `RMSE` = as.symbol("root_mean_square_error"), `Rows` = as.symbol("n"))
    ret <- ret %>% dplyr::rename(!!!map)
    if (isTRUE(report_metrics)) {
      ret <- ret %>% dplyr::rename(`MAE` = mean_absolute_error, `Mean Error` = mean_error)
    }
  }
  if (!is.null(x$inf_removed_rows) && x$inf_removed_rows > 0) {
    ret$Note <- x$inf_removed_message
  }
  ret
}

catboost_prediction_frame <- function(x, type = "training", binary_classification_threshold = 0.5) {
  actual <- extract_actual(x, type = type)
  is_test_data <- identical(type, "test")

  if ("catboost_reg" %in% class(x)) {
    return(data.frame(
      predicted_value = extract_predicted(x, type = type),
      actual_value = actual,
      is_test_data = is_test_data
    ))
  }

  if ("catboost_binary" %in% class(x)) {
    return(data.frame(
      predicted_value = extract_predicted_binary_labels(x, threshold = binary_classification_threshold, type = type),
      predicted_probability = extract_predicted(x, type = type),
      actual_value = actual,
      is_test_data = is_test_data
    ))
  }

  predicted <- extract_predicted(x, type = type)
  colmax <- max.col(predicted)
  data.frame(
    predicted_value = extract_predicted_multiclass_labels(x, type = type),
    predicted_probability = predicted[(colmax - 1) * nrow(predicted) + seq(nrow(predicted))],
    actual_value = actual,
    is_test_data = is_test_data
  )
}

catboost_prediction_training_and_test <- function(x, binary_classification_threshold = 0.5) {
  ret <- catboost_prediction_frame(x, type = "training", binary_classification_threshold = binary_classification_threshold)
  if (!is.null(x$prediction_test) && !is.null(x$df_test)) {
    ret <- dplyr::bind_rows(
      ret,
      catboost_prediction_frame(x, type = "test", binary_classification_threshold = binary_classification_threshold)
    )
  }
  ret
}

#' @export
#' @param type "importance", "evaluation", "conf_mat", "partial_dependence", "partial_binning", "evaluation_log"
tidy.catboost_exp <- function(x, type = "importance", pretty.name = FALSE, binary_classification_threshold = 0.5, report_metrics = FALSE, ...) {
  if ("error" %in% class(x) && type != "evaluation") {
    return(data.frame())
  }
  switch(type,
    importance = {
      if ("error" %in% class(x$imp_df)) {
        return(data.frame(variable = character(), importance = numeric(), importance_type = character()))
      }
      ret <- x$imp_df
      ret <- ret %>% dplyr::mutate(variable = x$terms_mapping[variable])
      ret
    },
    evaluation = {
      if ("error" %in% class(x)) {
        return(glance(x, pretty.name = pretty.name, ...))
      }
      actual <- extract_actual(x)
      if ("catboost_reg" %in% class(x) || identical(x$classification_type, "regression")) {
        ret <- glance(x, pretty.name = pretty.name, report_metrics = report_metrics, ...)
      } else if ("catboost_binary" %in% class(x) || identical(x$classification_type, "binary")) {
        predicted <- extract_predicted_binary_labels(x, threshold = binary_classification_threshold)
        predicted_probability <- extract_predicted(x)
        # Pass report_metrics for Analytics Report Summary ROC AUC / PR AUC (#37256).
        ret <- evaluate_binary_classification(actual, predicted, predicted_probability, pretty.name = pretty.name, report_metrics = report_metrics)
      } else {
        predicted <- extract_predicted_multiclass_labels(x)
        ret <- evaluate_multi_(data.frame(predicted = predicted, actual = actual), "predicted", "actual", pretty.name = pretty.name)
        if (report_metrics) {
          balanced_accuracy <- multiclass_balanced_accuracy(actual, predicted)
          auc_by_class <- multiclass_auc_by_class(actual, tryCatch(extract_predicted(x), error = function(e) NULL))
          macro_roc_auc <- if (nrow(auc_by_class) > 0) mean(auc_by_class$roc_auc, na.rm = TRUE) else NA_real_
          macro_pr_auc <- if (nrow(auc_by_class) > 0) mean(auc_by_class$pr_auc, na.rm = TRUE) else NA_real_
          extra <- if (pretty.name) {
            tibble::tibble(`Balanced Accuracy` = balanced_accuracy,
                           `Macro ROC AUC` = macro_roc_auc,
                           `Macro PR AUC` = macro_pr_auc)
          } else {
            tibble::tibble(balanced_accuracy = balanced_accuracy,
                           macro_roc_auc = macro_roc_auc,
                           macro_pr_auc = macro_pr_auc)
          }
          ret <- dplyr::bind_cols(ret, extra)
        }
      }
      if (!is.null(x$inf_removed_rows) && x$inf_removed_rows > 0) {
        ret$Note <- if ("Note" %in% colnames(ret)) paste(ret$Note, x$inf_removed_message, sep = " ") else x$inf_removed_message
      }
      ret
    },
    evaluation_by_class = ,
    summary_table_by_class = {
      if ("error" %in% class(x)) {
        return(glance(x, pretty.name = pretty.name, ...))
      }
      actual <- extract_actual(x)
      predicted <- extract_predicted_multiclass_labels(x)
      per_level <- function(level) {
        evaluate_classification(actual, predicted, level, pretty.name = pretty.name)
      }
      ret <- dplyr::bind_rows(lapply(levels(actual), per_level))
      if (report_metrics && nrow(ret) > 0) {
        ret <- dplyr::bind_cols(ret, evaluate_by_class_report_metrics(
          actual, predicted, levels(actual), tryCatch(extract_predicted(x), error = function(e) NULL), pretty.name))
      }
      ret
    },
    conf_mat = ,
    confusion_matrix = {
      actual <- extract_actual(x)
      if (x$classification_type == "binary") {
        predicted <- extract_predicted_binary_labels(x, threshold = binary_classification_threshold)
      } else {
        predicted <- extract_predicted_multiclass_labels(x)
      }
      calc_conf_mat(actual, predicted)
    },
    partial_dependence = {
      handle_partial_dependence(x)
    },
    partial_binning = {
      if (is.null(x$partial_binning)) data.frame() else x$partial_binning
    },
    prediction_training_and_test = {
      catboost_prediction_training_and_test(x, binary_classification_threshold = binary_classification_threshold)
    },
    roc = {
      if (!("catboost_binary" %in% class(x)) && !identical(x$classification_type, "binary")) {
        return(data.frame())
      }
      actual <- extract_actual(x)
      predicted_probability <- extract_predicted(x)
      do_roc_(data.frame(actual = actual, predicted_probability = predicted_probability), "predicted_probability", "actual")
    },
    summary_table = {
      tidy.catboost_exp(x, type = "evaluation", pretty.name = pretty.name, binary_classification_threshold = binary_classification_threshold, ...)
    },
    evaluation_log = {
      if (is.null(x$evaluation_log)) {
        return(data.frame())
      }
      ret <- x$evaluation_log %>% as.data.frame()
      ret <- ret %>% tidyr::pivot_longer(cols = c(-iter))
      ret <- ret %>% tidyr::separate(col = "name", into = c("type", "name"), sep = "_", extra = "merge", fill = "right")
      colnames(ret)[colnames(ret) == "iter"] <- "Iter"
      ret
    },
    {
      stop(paste0("type ", type, " is not defined"))
    }
  )
}

extract_actual.catboost_exp <- function(x, type = "training") {
  if (type == "training") {
    x$df[[all.vars(x$terms)[[1]]]]
  } else {
    x$df_test[[all.vars(x$terms)[[1]]]]
  }
}

extract_predicted.catboost_exp <- function(x, type = "training") {
  if (type == "training") x$prediction_training else x$prediction_test
}

extract_predicted.catboost_reg <- extract_predicted.catboost_exp
extract_predicted.catboost_binary <- extract_predicted.catboost_exp
extract_predicted.catboost_multi <- extract_predicted.catboost_exp

extract_predicted_binary_labels.catboost_exp <- function(x, threshold = 0.5, type = "training") {
  if (type == "training") (x$prediction_training > threshold) else (x$prediction_test > threshold)
}
extract_predicted_binary_labels.catboost_binary <- extract_predicted_binary_labels.catboost_exp

extract_predicted_multiclass_labels.catboost_exp <- function(x, type = "training") {
  pred <- if (type == "training") x$prediction_training else x$prediction_test
  x$y_levels[apply(pred, 1, which.max)]
}
extract_predicted_multiclass_labels.catboost_multi <- extract_predicted_multiclass_labels.catboost_exp

get_prediction_type.catboost_exp <- function(x) {
  if ("catboost_reg" %in% class(x)) {
    return("regression")
  }
  if (x$classification_type == "binary") "binary" else "multiclass"
}
