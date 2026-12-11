# Feature spec for Auto Fit (tam#41427, PRD sections 9 and 10).
#
# A feature spec is a list of feature definitions. fit_feature_spec() learns
# what each feature needs from the training rows only and returns a plain list
# (the state). apply_feature_spec() rebuilds the features on any data frame from
# that state. describe_feature_spec() returns the rows of the Features tab.
#
# State shape (a plain list with no environments or functions, safe for saveRDS):
#   version, target_col, target_type ("regression" / "binary" / "multiclass" /
#   NA when no target encoding), classes, seed, train_rows, features.
# Each element of features is
#   list(name, kind, source, params, output_columns, learned)
# where learned depends on kind:
#   missing_flag:       fill, n_missing
#   frequency_encoding: values, freq
#   target_encoding:    values, counts, encoding (values x classes matrix),
#                       global, inner_folds, folds, train_index, oof (rows x classes)
#   date_parts:         datetime (TRUE for a date-time source; display only, the parts are
#                       computed by the model preprocessing)

FEATURE_SPEC_KINDS <- c("missing_flag", "frequency_encoding", "target_encoding", "date_parts")

#' How date parts of a column are made (preprocess_regression_data_after_sample): the date as a number
#' (_abs_time), year, month, day, day of week and day of year, plus the hour for a date-time column.
#' @param datetime TRUE for a date-time source, FALSE for a date, NA when it is not known (a state made
#'   before it was recorded).
#' @return The English text, with a {source} placeholder.
#' @noRd
date_parts_description <- function(datetime) {
  if (isTRUE(datetime)) {
    "the date as a number, year, month, day, day of week, day of year and hour of {source}"
  } else if (identical(datetime, FALSE)) {
    "the date as a number, year, month, day, day of week and day of year of {source}"
  } else {
    "the date as a number, year, month, day, day of week, day of year and hour (date-time only) of {source}"
  }
}

#' The predictor names one learned feature shows in variable importance: its own output
#' columns, or for date_parts the columns the model preprocessing makes from its source: the
#' names add_feature_columns() recorded, or the original names for a state made before them.
#' @noRd
feature_importance_columns <- function(feature) {
  if (feature$kind != "date_parts") return(feature$output_columns)
  if (!is.null(feature$learned$columns)) unname(feature$learned$columns) else unname(legacy_date_part_columns(feature$source))
}

FEATURE_SPEC_DEFAULT_PARAMS <- list(
  missing_flag = list(impute = "median"),
  frequency_encoding = list(),
  target_encoding = list(smoothing = 20, inner_folds = 5),
  date_parts = list()
)

#' Learn a feature spec from training rows
#'
#' @param specs A list of feature definitions. Each is a list with `name`,
#'   `kind` (one of "missing_flag", "frequency_encoding", "target_encoding",
#'   "date_parts"), `source` (the column the feature is built from) and an
#'   optional `params` list.
#' @param df_train The training rows. The state depends on these rows only.
#' @param target_col The target column name. Required when any spec is a
#'   target encoding.
#' @param seed Seed for the inner folds of target encoding. The caller's random
#'   stream is left untouched.
#' @return A plain list (the state) for apply_feature_spec() and
#'   describe_feature_spec().
#' @export
fit_feature_spec <- function(specs, df_train, target_col = NULL, seed = 1) {
  if (!is.data.frame(df_train)) stop("df_train must be a data frame.")
  if (!is.list(specs) || is.data.frame(specs)) stop("specs must be a list of feature definitions.")
  specs <- lapply(specs, normalize_feature_def, df = df_train)
  uses_target <- any(vapply(specs, function(s) s$kind == "target_encoding", logical(1)))

  target_type <- NA_character_
  classes <- character(0)
  y <- NULL
  if (uses_target) {
    if (missing(target_col) || is.null(target_col) || !is.character(target_col) || length(target_col) != 1 ||
        !target_col %in% names(df_train)) {
      stop("target column ", if (missing(target_col)) "" else paste(target_col, collapse = ", "),
           " was not found in df_train; target_encoding needs it.")
    }
    target <- df_train[[target_col]]
    target_type <- feature_spec_target_type(target)
    if (target_type == "multiclass") {
      classes <- if (is.factor(target)) levels(droplevels(target)) else sort(unique(as.character(target[!is.na(target)])))
    } else if (target_type == "binary") {
      classes <- "TRUE"
    }
    if (target_type == "multiclass" && length(classes) == 0) stop("target column ", target_col, " has no values; target_encoding needs them.")
    y <- feature_spec_target_matrix(target, target_type, classes)
    if (sum(!is.na(y[, 1])) < 2) stop("target_encoding needs at least 2 training rows with a target value.")
  }

  features <- lapply(specs, function(s) {
    if (s$kind == "target_encoding" && identical(s$source, target_col)) {
      stop("source column ", s$source, " of ", s$name, " is the target column; target_encoding cannot encode the target itself.")
    }
    s$output_columns <- switch(s$kind,
      missing_flag = s$name,
      frequency_encoding = s$name,
      target_encoding = if (target_type == "multiclass") paste0(s$name, "_", classes) else s$name,
      date_parts = character(0)
    )
    s
  })
  out_cols <- unlist(lapply(features, function(f) f$output_columns))
  dup <- unique(out_cols[duplicated(out_cols)])
  if (length(dup) > 0) stop("duplicate feature column name: ", paste(dup, collapse = ", "))
  clash <- intersect(out_cols, c(names(df_train), target_col))
  if (length(clash) > 0) stop("feature column name already exists in the data: ", paste(clash, collapse = ", "))

  features <- lapply(features, function(f) {
    x <- df_train[[f$source]]
    f$learned <- switch(f$kind,
      missing_flag = list(fill = as.numeric(stats::median(x, na.rm = TRUE)), n_missing = sum(is.na(x))),
      frequency_encoding = {
        keys <- as.character(x)
        values <- unique(keys)
        list(values = values, freq = tabulate(match(keys, values), length(values)) / length(keys))
      },
      target_encoding = fit_target_encoding(as.character(x), y, f$params, seed),
      date_parts = list(datetime = inherits(x, "POSIXct")) # Display only: the hour is made for a date-time.
    )
    f
  })

  list(
    version = 1L,
    target_col = if (uses_target) target_col else NA_character_,
    target_type = target_type,
    classes = classes,
    seed = seed,
    train_rows = nrow(df_train),
    features = features
  )
}

#' Apply a learned feature spec to a data frame
#'
#' Rows are never dropped or reordered, and columns outside the spec pass
#' through. Values not seen in training get 0 (frequency) or the overall mean
#' (target encoding). New NAs in a missing_flag source are flagged and filled.
#'
#' @param state The state from fit_feature_spec().
#' @param df Any data frame with the source columns. The target column is not
#'   needed.
#' @param training TRUE only for the exact rows the state was fit on, in the
#'   same order. Target encoding then returns out-of-fold values, so a row's
#'   own target never enters its own feature.
#' @return df with the feature columns added after its own columns.
#' @export
apply_feature_spec <- function(state, df, training = FALSE) {
  if (!is.data.frame(df)) stop("df must be a data frame.")
  if (training && nrow(df) != state$train_rows) {
    stop("training = TRUE needs the training rows the spec was fit on (", state$train_rows, " rows), got ", nrow(df), ".")
  }
  out <- df
  for (f in state$features) {
    if (f$kind == "date_parts") next
    x <- df[[f$source]]
    if (is.null(x)) stop("source column ", f$source, " of feature ", f$name, " was not found in the data.")
    l <- f$learned
    if (f$kind == "missing_flag") {
      # Always double, so the column type does not depend on whether the median is whole.
      x <- as.numeric(x)
      na <- is.na(x)
      x[na] <- l$fill
      out[[f$source]] <- x
      out[[f$name]] <- na
    } else if (f$kind == "frequency_encoding") {
      i <- match(as.character(x), l$values)
      out[[f$name]] <- ifelse(is.na(i), 0, l$freq[i])
    } else {
      i <- match(as.character(x), l$values)
      if (training) {
        if (!identical(i, l$train_index)) {
          stop("training = TRUE needs the training rows the spec was fit on, in the same order; ", f$source, " differs.")
        }
        enc <- l$oof
      } else {
        enc <- l$encoding[i, , drop = FALSE]
        enc <- fill_rows(enc, is.na(i), l$global)
      }
      for (j in seq_along(f$output_columns)) out[[f$output_columns[j]]] <- unname(enc[, j])
    }
  }
  out
}

#' Describe a learned feature spec for the Features tab
#'
#' @param state The state from fit_feature_spec().
#' @return A data frame with one row per feature: name, kind, source,
#'   description (how it is built), learned (a summary of the learned state)
#'   and train_rows.
#' @export
describe_feature_spec <- function(state) {
  n <- formatC(state$train_rows, big.mark = ",", format = "d")
  rows <- lapply(state$features, function(f) {
    l <- f$learned
    src <- f$source
    text <- switch(f$kind,
      missing_flag = c(
        paste0("TRUE when ", src, " is missing; missing ", src, " is filled with the median of ", n, " training rows"),
        paste0("fill value ", format(l$fill), "; ", l$n_missing, " missing in training")
      ),
      frequency_encoding = c(
        paste0("share of rows per value of ", src, ", computed from ", n, " training rows"),
        paste0(length(l$values), " values")
      ),
      target_encoding = c(
        paste0(
          switch(state$target_type,
            regression = paste0("mean of ", state$target_col),
            binary = paste0("rate of ", state$target_col, " = TRUE"),
            multiclass = paste0("rate of each ", state$target_col, " class (", length(state$classes), " classes)")
          ),
          " per value of ", src, ", computed from ", n, " training rows, smoothed toward the overall mean (smoothing ",
          format(f$params$smoothing), "); training rows use out-of-fold values from ", l$inner_folds, " inner folds"
        ),
        paste0(length(l$values), " values; overall ",
               if (state$target_type == "multiclass") paste0("rates ", paste(state$classes, signif(l$global, 3), collapse = ", "))
               else paste0("mean ", signif(l$global, 3)))
      ),
      date_parts = c(
        paste0(sub("{source}", src, date_parts_description(if (is.null(l$datetime)) NA else l$datetime), fixed = TRUE),
               ", computed by the model's date preprocessing"),
        ""
      )
    )
    data.frame(name = f$name, kind = f$kind, source = src, description = text[1], learned = text[2],
               train_rows = as.integer(state$train_rows), stringsAsFactors = FALSE)
  })
  if (length(rows) == 0) {
    return(data.frame(name = character(0), kind = character(0), source = character(0), description = character(0),
                      learned = character(0), train_rows = integer(0), stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}

# Validate one feature definition against the training data and fill in
# default params. Returns list(name, kind, source, params).
normalize_feature_def <- function(def, df) {
  if (!is.list(def)) stop("each feature definition must be a list with name, kind, source and params.")
  is_string <- function(v) is.character(v) && length(v) == 1 && !is.na(v) && nzchar(v)
  if (!is_string(def$name)) stop("each feature definition needs a name.")
  name <- def$name
  if (!is_string(def$kind) || !def$kind %in% FEATURE_SPEC_KINDS) {
    stop("feature ", name, " has an unknown kind: ", paste(def$kind, collapse = ", "),
         ". Use one of ", paste(FEATURE_SPEC_KINDS, collapse = ", "), ".")
  }
  kind <- def$kind
  if (!is_string(def$source)) stop("feature ", name, " needs a source column.")
  source <- def$source
  if (!source %in% names(df)) stop("source column ", source, " of feature ", name, " was not found in the data.")
  x <- df[[source]]

  params <- if (is.null(def$params)) list() else as.list(def$params)
  defaults <- FEATURE_SPEC_DEFAULT_PARAMS[[kind]]
  if (kind != "date_parts") {
    unknown <- setdiff(names(params), names(defaults))
    if (length(unknown) > 0) stop("feature ", name, " has an unknown param: ", paste(unknown, collapse = ", "))
  }
  params <- utils::modifyList(defaults, params)

  if (kind == "missing_flag") {
    if (!is.numeric(x)) stop("missing_flag source column ", source, " must be numeric.")
    if (!identical(params$impute, "median")) stop("missing_flag supports only impute = \"median\".")
    if (all(is.na(x))) stop("missing_flag source column ", source, " has no values to take the median of.")
  } else if (kind == "date_parts") {
    if (!(inherits(x, "Date") || inherits(x, "POSIXt"))) stop("date_parts source column ", source, " must be a date or date-time.")
  } else {
    if (!is.atomic(x)) stop(kind, " source column ", source, " must be an atomic column.")
    if (kind == "target_encoding") {
      if (!is.numeric(params$smoothing) || length(params$smoothing) != 1 || is.na(params$smoothing) || params$smoothing < 0) {
        stop("target_encoding smoothing must be a number >= 0.")
      }
      folds <- params$inner_folds
      if (!is.numeric(folds) || length(folds) != 1 || is.na(folds) || folds < 2 || folds != base::round(folds)) {
        stop("target_encoding inner_folds must be a whole number >= 2.")
      }
      params$inner_folds <- as.integer(folds)
    }
  }
  list(name = name, kind = kind, source = source, params = params)
}

# Mirror the model functions: logical is binary (TRUE is the positive class),
# numeric is regression, anything else is multiclass.
feature_spec_target_type <- function(target) {
  if (is.logical(target)) "binary" else if (is.numeric(target)) "regression" else "multiclass"
}

# Target as a numeric matrix with one column per encoded quantity (one for
# regression and binary, one per class for multiclass). Rows without a usable
# target are NA in every column.
feature_spec_target_matrix <- function(target, target_type, classes) {
  if (target_type == "multiclass") {
    t <- as.character(target)
    y <- vapply(classes, function(cl) as.numeric(t == cl), numeric(length(t)))
    matrix(y, nrow = length(t), dimnames = list(NULL, classes))
  } else {
    v <- as.numeric(target)
    v[!is.finite(v)] <- NA
    matrix(v, ncol = 1, dimnames = list(NULL, if (target_type == "binary") "TRUE" else "mean"))
  }
}

# Learn one target encoding. Every value is smoothed toward the overall mean:
#   (sum of target for the value + smoothing * prior) / (rows with the value + smoothing).
# Out-of-fold values for the training rows use only the other folds, for both
# the per-value sums and the prior, so a row's own target never enters its own
# feature.
fit_target_encoding <- function(keys, y, params, seed) {
  n <- length(keys)
  values <- unique(keys)
  idx <- match(keys, values)
  m <- params$smoothing
  k <- min(params$inner_folds, n)
  folds <- with_feature_spec_seed(seed, sample(rep_len(seq_len(k), n)))
  valid <- !is.na(y[, 1])

  smooth <- function(rows) {
    use <- rows & valid
    sums <- matrix(0, nrow = length(values), ncol = ncol(y))
    counts <- tabulate(idx[use], length(values))
    if (any(use)) {
      s <- rowsum(y[use, , drop = FALSE], idx[use])
      sums[as.integer(rownames(s)), ] <- s
    }
    prior <- colMeans(y[use, , drop = FALSE])
    enc <- (sums + m * matrix(prior, nrow(sums), ncol(sums), byrow = TRUE)) / (counts + m)
    enc <- fill_rows(enc, counts + m == 0, prior)
    list(enc = enc, counts = counts, prior = prior, sums = sums)
  }

  full <- smooth(rep(TRUE, n))
  oof <- matrix(NA_real_, nrow = n, ncol = ncol(y))
  for (f in seq_len(k)) {
    in_fold <- folds == f
    if (any(!in_fold & valid)) {
      part <- smooth(!in_fold)
      oof[in_fold, ] <- part$enc[idx[in_fold], , drop = FALSE]
    } else {
      # Every valid target is in this fold. A full-table fallback would leak
      # each row's own target, so compute leave-one-out values for valid rows;
      # rows with missing targets can safely use the full table.
      oof[in_fold & !valid, ] <- full$enc[idx[in_fold & !valid], , drop = FALSE]
      n_valid <- sum(valid)
      valid_rows <- which(in_fold & valid)
      for (i in valid_rows) {
        group <- idx[i]
        count <- full$counts[group] - 1
        sums <- full$sums[group, ] - y[i, ]
        prior <- (full$prior * n_valid - y[i, ]) / (n_valid - 1)
        denominator <- count + m
        value <- (sums + m * prior) / denominator
        if (denominator == 0) value <- prior
        oof[i, ] <- value
      }
    }
  }
  colnames(full$enc) <- colnames(oof) <- colnames(y)
  names(full$prior) <- colnames(y)

  list(values = values, counts = full$counts, encoding = full$enc, global = full$prior,
       inner_folds = k, folds = folds, train_index = idx, oof = oof)
}

# Set the rows of mat selected by the logical vector rows to the vector value.
fill_rows <- function(mat, rows, value) {
  if (any(rows)) mat[rows, ] <- matrix(value, nrow = sum(rows), ncol = ncol(mat), byrow = TRUE)
  mat
}

# Run expr with set.seed(seed) and restore the caller's random stream after.
with_feature_spec_seed <- function(seed, expr) {
  env <- globalenv()
  had_seed <- exists(".Random.seed", envir = env, inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = env, inherits = FALSE) else NULL
  on.exit({
    if (had_seed) assign(".Random.seed", old_seed, envir = env) else if (exists(".Random.seed", envir = env, inherits = FALSE)) rm(".Random.seed", envir = env)
  })
  set.seed(seed)
  expr
}

# ---- Wiring into the model functions (tam#41427, PR 2b) ----
#
# exp_xgboost, exp_lightgbm, exp_catboost and calc_feature_imp take a `features`
# spec. The order inside each model is:
#   1. target_fun / predictor_funs. capture_feature_sources() then keeps the raw
#      source columns and target, under their own names and before any cleanup
#      lumps or renames them.
#   2. A given split marks its test rows (mark_split_test_rows), before the cleanup.
#   3. cleanup_df_per_group (NA target rows, numeric NA rows, sampling,
#      Other-lumping). attach_feature_rows() carries each row's position through
#      it, and the missing_flag sources are exempt from the NA-row drop. The test
#      rows are the marked rows that are left (marked_test_index), or, with no
#      split, the test_rate draw on the rows that are left.
#   4. add_feature_columns() fits the spec on the training rows only, applies it to
#      the training rows (out-of-fold) and the test rows, and adds the outputs as
#      extra predictors. Then SMOTE and training run as before.
# Prediction (augment) runs apply_model_feature_spec() right after mutate_predictors,
# the same place as step 1, so new data gets the same columns.

FEATURE_ROW_COL <- ".feature_spec_row"

#' Check a model's `features` argument and keep the raw source columns.
#' @param df The data after target_fun and predictor_funs, before the model cleanup.
#' @param features NULL, or a list of feature definitions (see fit_feature_spec).
#' @param target_col The target column name.
#' @param allow_target_encoding FALSE for CatBoost, which encodes categories itself.
#' @return NULL when features is NULL. Otherwise list(features, data (the source
#'   columns of every row), target (every row's target), target_col, keep_na_cols
#'   (missing_flag sources), all_cols (every column name of df)).
#' @noRd
capture_feature_sources <- function(df, features, target_col, allow_target_encoding = TRUE) {
  if (is.null(features)) {
    return(NULL)
  }
  if (!is.list(features) || is.data.frame(features)) stop("features must be NULL or a list of feature definitions.")
  df <- dplyr::ungroup(df)
  specs <- lapply(features, normalize_feature_def, df = df)
  kinds <- vapply(specs, function(s) s$kind, character(1))
  sources <- vapply(specs, function(s) s$source, character(1))
  if (!allow_target_encoding && any(kinds == "target_encoding")) {
    stop("CatBoost encodes categories itself, so features cannot include target_encoding.")
  }
  if (target_col %in% sources) stop("source column ", target_col, " of a feature is the target column.")
  names_used <- vapply(specs, function(s) s$name, character(1))
  clash <- intersect(names_used, colnames(df))
  if (length(clash) > 0) stop("feature column name already exists in the data: ", paste(clash, collapse = ", "))
  list(features = features, data = df[unique(sources)], target = df[[target_col]], target_col = target_col,
       keep_na_cols = unique(sources[kinds == "missing_flag"]), all_cols = colnames(df))
}

#' Add each row's position to clean_df, so the rows that survive the model cleanup
#' can be matched back to the raw source columns. clean_df must have the rows of
#' the data capture_feature_sources() saw, in the same order.
#' @return list(clean_df, row_col); row_col is NULL when sources is NULL.
#' @noRd
attach_feature_rows <- function(clean_df, sources) {
  if (is.null(sources)) {
    return(list(clean_df = clean_df, row_col = NULL))
  }
  row_col <- avoid_conflict(colnames(clean_df), FEATURE_ROW_COL)
  clean_df[[row_col]] <- seq_len(nrow(clean_df))
  list(clean_df = clean_df, row_col = row_col)
}

#' Cleaned names of the missing_flag sources that are predictors, for the
#' keep_na_cols argument of cleanup_df_per_group. NULL when there are none.
#' @noRd
feature_keep_na_cols <- function(sources, name_map) {
  if (is.null(sources)) {
    return(NULL)
  }
  unname(name_map[intersect(sources$keep_na_cols, names(name_map))])
}

#' Fit the spec on the training rows and add its columns as predictors.
#' @param sources From capture_feature_sources(), or NULL (then nothing changes).
#' @param source_data The cleaned rows of one group, with the row column, before the split slices it.
#' @param test_index The test rows of source_data (NULL or empty when there is no test set).
#' @param row_col The row column from attach_feature_rows().
#' @param c_cols,name_map The cleaned predictors and the original-to-cleaned name map.
#' @param seed Seed for the inner folds of target encoding.
#' @param date_part_names NULL, or the short date part names (date_part_short_names()); a date_parts
#'   feature then records its source's names as learned$columns.
#' @return list(source_data (row column dropped, feature columns added, missing_flag
#'   sources filled), c_cols, name_map, state (NULL without features)).
#' @noRd
add_feature_columns <- function(sources, source_data, test_index, row_col, c_cols, name_map, seed, date_part_names = NULL) {
  if (is.null(sources)) {
    return(list(source_data = source_data, c_cols = c_cols, name_map = name_map, state = NULL))
  }
  rows <- source_data[[row_col]]
  source_data[[row_col]] <- NULL
  is_test <- seq_along(rows) %in% test_index
  train_rows <- rows[!is_test]

  # Only training rows reach the fit: the test rows' values and targets cannot change the state.
  df_fit <- sources$data[train_rows, , drop = FALSE]
  df_fit[[sources$target_col]] <- sources$target[train_rows]
  state <- fit_feature_spec(sources$features, df_fit, sources$target_col, seed = seed)
  for (i in seq_along(state$features)) {
    f <- state$features[[i]]
    if (f$kind == "date_parts" && !is.null(date_part_names[[f$source]])) state$features[[i]]$learned$columns <- date_part_names[[f$source]]
  }
  out_cols <- feature_spec_output_columns(state)
  clash <- intersect(out_cols, sources$all_cols)
  if (length(clash) > 0) stop("feature column name already exists in the data: ", paste(clash, collapse = ", "))

  train_part <- apply_feature_spec(state, sources$data[train_rows, , drop = FALSE], training = TRUE)
  test_part <- apply_feature_spec(state, sources$data[rows[is_test], , drop = FALSE], training = FALSE)
  combine <- function(col) {
    v <- numeric(length(rows))
    v[!is_test] <- as.numeric(train_part[[col]])
    v[is_test] <- as.numeric(test_part[[col]])
    v
  }
  for (f in state$features) {
    # The filled missing_flag source replaces the cleaned predictor, when it is one.
    clean_src <- unname(name_map[f$source])
    if (f$kind == "missing_flag" && !is.na(clean_src) && clean_src %in% colnames(source_data)) {
      source_data[[clean_src]] <- combine(f$source)
    }
  }
  for (i in seq_along(out_cols)) {
    clean_col <- avoid_conflict(colnames(source_data), paste0("f", i, "_"))
    source_data[[clean_col]] <- combine(out_cols[i])
    name_map <- c(name_map, stats::setNames(clean_col, out_cols[i]))
    c_cols <- c(c_cols, clean_col)
  }
  list(source_data = source_data, c_cols = c_cols, name_map = name_map, state = state)
}

#' The feature columns a state adds, in order.
#' @noRd
feature_spec_output_columns <- function(state) {
  unlist(lapply(state$features, function(f) f$output_columns))
}

#' Apply a model's stored feature spec to new data, as augment() does before it
#' selects the predictors. Feature columns are numeric, as in training. The date parts
#' the model learned from are added first (add_model_date_parts). Returns df unchanged
#' when the model has neither.
#' @noRd
apply_model_feature_spec <- function(model, df) {
  df <- add_model_date_parts(model, df)
  state <- model$feature_spec_state
  if (is.null(state)) {
    return(df)
  }
  out <- apply_feature_spec(state, df, training = FALSE)
  for (col in feature_spec_output_columns(state)) out[[col]] <- as.numeric(out[[col]])
  out
}

#' Features tab rows of a model built with `features`
#'
#' @param model A model object from exp_xgboost, exp_lightgbm, exp_catboost or
#'   calc_feature_imp, or their model data frame (one set of rows per group).
#' @return describe_feature_spec() rows plus output_columns, a list column with
#'   the predictor names each feature adds (the names variable importance and
#'   partial dependence show). No rows when the model has no feature spec.
#' @export
get_feature_spec_description <- function(model) {
  if (is.data.frame(model)) {
    model <- dplyr::ungroup(model)
    group_cols <- setdiff(colnames(model), c("model", ".test_index", "source.data"))
    rows <- lapply(seq_len(nrow(model)), function(i) {
      d <- get_feature_spec_description(model$model[[i]])
      for (g in rev(group_cols)) d <- tibble::add_column(d, !!g := rep(model[[g]][i], nrow(d)), .before = 1)
      d
    })
    return(dplyr::bind_rows(rows))
  }
  state <- if (inherits(model, "error")) NULL else model$feature_spec_state
  d <- tibble::as_tibble(describe_feature_spec(if (is.null(state)) list(train_rows = 0L, features = list()) else state))
  d$output_columns <- if (is.null(state)) list() else lapply(state$features, feature_importance_columns)
  d
}
