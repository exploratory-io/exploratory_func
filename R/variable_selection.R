# Regression Variable Selection (tam#41632).
# Compares predictor subsets picked by Stepwise (AIC/BIC), Lasso and Elastic Net, each refit as a plain
# lm/glm, with nested cross validation on the training rows and one independent test set.
# Design: tam docs/plans/design/41632_regression_variable_selection.md (section 4 is the model data shape).

VS_CANDIDATE_IDS <- c("full", "step_aic", "step_bic", "lasso_min", "lasso_1se", "enet_min", "enet_1se")
VS_CANDIDATE_LABELS <- c(full = "Full Model", step_aic = "Stepwise (AIC)", step_bic = "Stepwise (BIC)",
                         lasso_min = "Lasso - Lambda Min", lasso_1se = "Lasso - Lambda 1-SE",
                         enet_min = "Elastic Net - Lambda Min", enet_1se = "Elastic Net - Lambda 1-SE")
VS_METHODS <- c("step_aic", "step_bic", "lasso", "enet")
VS_METHOD_LABELS <- c(step_aic = "Stepwise (AIC)", step_bic = "Stepwise (BIC)", lasso = "Lasso", enet = "Elastic Net")
VS_METHOD_CANDIDATES <- list(step_aic = "step_aic", step_bic = "step_bic", lasso = c("lasso_min", "lasso_1se"),
                             enet = c("enet_min", "enet_1se"))
VS_DIRECTIONS <- c("forward", "backward", "both")
# Backward / Both are refused above this many candidate variables (as the user specified them). A 35,000 x 50
# Backward search took 34 s, about 3.5 min with nested CV (design section 10, approved decision Q-7).
VS_BACKWARD_MAX_CANDIDATES <- 50
# Forward stops adding when the parameter count (intercept included) would exceed this share of the training rows.
VS_FORWARD_PARAM_SHARE <- 0.5
# A stepwise move must improve the criterion by more than this, as stats::step does (1e-7).
VS_STEP_TOLERANCE <- 1e-7
VS_DECIMALS <- 2
VS_OTHER_LEVEL <- "Other"
VS_ROW_ID <- ".vs_row_id"

#' Regression Variable Selection.
#' Runs the selected methods on one train/test split with nested cross validation, refits every selected set
#' as a plain lm (linear) or glm (logistic) and ranks the candidates by the outer CV error.
#' @param df Data frame.
#' @param target Target column (NSE).
#' @param ... Candidate predictor columns (NSE).
#' @param predictor_funs Derived-column definitions per candidate, as build_lm.fast takes them. An inner list()
#'   (e.g. the parts of a Date column) is one selection unit named after its source column.
#' @param regression_type "linear" or "logistic".
#' @param methods Any of "step_aic", "step_bic", "lasso", "enet".
#' @param always_include Character vector of candidate column names that every candidate keeps.
#' @param stepwise_direction "forward", "backward" or "both".
#' @param enet_alpha Elastic Net mixing ratio, 0 < alpha < 1.
#' @param cv_folds Number of outer (and inner) cross validation folds.
#' @param max_nrow Rows to sample down to. NULL disables sampling.
#' @param predictor_n Max number of categories for categorical predictors.
#' @param seed Random seed.
#' @param test_rate Ratio of test data, 0 < test_rate < 1.
#' @param test_split_type "random" or "stratified".
#' @export
exp_variable_selection <- function(df, target, ...,
                                   predictor_funs = NULL,
                                   regression_type = "linear",
                                   methods = c("step_bic", "lasso", "enet"),
                                   always_include = NULL,
                                   stepwise_direction = "forward",
                                   enet_alpha = 0.5,
                                   cv_folds = 5,
                                   max_nrow = 50000,
                                   predictor_n = 12,
                                   seed = 1,
                                   test_rate = 0.3,
                                   test_split_type = "random") {
  if (length(grouped_by(df)) > 0) {
    stop("Repeat By is not supported for Regression Variable Selection.")
  }
  target_col <- unname(tidyselect::vars_select(names(df), !! rlang::enquo(target)))
  orig_cols <- unname(tidyselect::vars_select(names(df), !!! rlang::quos(...)))

  units <- vs_units(orig_cols, predictor_funs)
  if (!is.null(predictor_funs)) {
    df <- df %>% mutate_predictors(orig_cols, predictor_funs)
  }
  units <- units[vapply(units, function(u) u$variable != target_col, logical(1))]
  methods <- unique(as.character(methods))
  always_include <- unique(as.character(always_include))
  vs_validate_args(units, regression_type, methods, always_include, stepwise_direction, enet_alpha, cv_folds,
                   predictor_n, test_rate, test_split_type)
  if (any(c("lasso", "enet") %in% methods) && !requireNamespace("glmnet", quietly = TRUE)) {
    stop("Package glmnet is required for Lasso and Elastic Net.")
  }

  member_cols <- unique(unlist(lapply(units, function(u) u$members)))
  df <- as.data.frame(df)[, c(target_col, member_cols), drop = FALSE]
  positive_class <- if (regression_type == "logistic") (if (is.logical(df[[target_col]])) "TRUE" else "1") else NA_character_
  df[[target_col]] <- vs_prepare_target(df[[target_col]], target_col, regression_type)

  # Internal names c1_, c2_, ... as build_lm.fast uses, so that formulas never see user column names.
  name_map <- paste0("c", seq_along(colnames(df)), "_")
  names(name_map) <- colnames(df)
  colnames(df) <- name_map
  df[[VS_ROW_ID]] <- seq_len(nrow(df)) # Input row number of each kept row, removed again below.
  clean_target <- unname(name_map[target_col])
  for (i in seq_along(units)) units[[i]]$members <- unname(name_map[units[[i]]$members])
  clean_members <- unname(name_map[member_cols])

  if (!is.null(seed)) set.seed(seed)
  n_original <- nrow(df)
  n_target_removed <- sum(is.na(df[[clean_target]]) | is.infinite(df[[clean_target]]))
  df <- preprocess_regression_data_before_sample(df, clean_target, clean_members)
  kept <- attr(df, "predictors")
  n_before_sample <- nrow(df)
  if (!is.null(max_nrow) && nrow(df) > max_nrow) {
    df <- df %>% sample_rows(max_nrow)
  }
  before_after <- df
  df <- preprocess_regression_data_after_sample(df, clean_target, kept, predictor_n = predictor_n, name_map = name_map,
                                                other_level = VS_OTHER_LEVEL)
  df <- as.data.frame(df)
  c_cols <- attr(df, "predictors")
  derived_names <- attr(df, "name_map")
  row_id <- df[[VS_ROW_ID]]
  df[[VS_ROW_ID]] <- NULL

  units_info <- vs_remap_units(units, kept, c_cols)
  units <- units_info$units
  dropped_fixed <- intersect(always_include, units_info$dropped_single)
  if (length(dropped_fixed) > 0) {
    stop(paste0("Always Include variable has only one value after preprocessing and cannot be estimated: ",
                paste(dropped_fixed, collapse = ", ")))
  }
  dropped_fixed <- intersect(always_include, units_info$dropped_all_na)
  if (length(dropped_fixed) > 0) {
    stop(paste0("Always Include variable has only NA values: ", paste(dropped_fixed, collapse = ", ")))
  }
  lumped <- vs_lumped_columns(units, before_after, df)

  y <- as.numeric(df[[clean_target]])
  test_index <- sample_df_index(df, rate = test_rate,
                                stratify_by = if (test_split_type == "stratified") df[[clean_target]] else NULL)
  test_ids <- sort(as.integer(test_index))
  train_ids <- setdiff(seq_len(nrow(df)), test_ids)
  vs_validate_split(y[train_ids], length(test_ids), cv_folds, regression_type)

  # Every fold id is drawn here, before any fitting, so that adding a method cannot change them.
  strata <- if (regression_type == "logistic") y[train_ids] else NULL
  fold_of_train_row <- vs_make_folds(length(train_ids), cv_folds, strata)
  inner_folds <- lapply(seq_len(cv_folds), function(k) {
    vs_make_folds(sum(fold_of_train_row != k), cv_folds, if (is.null(strata)) NULL else strata[fold_of_train_row != k])
  })
  inner_full <- vs_make_folds(length(train_ids), cv_folds, strata)

  candidate_ids <- VS_CANDIDATE_IDS[VS_CANDIDATE_IDS %in% c("full", unlist(VS_METHOD_CANDIDATES[methods]))]
  fixed <- which(vapply(units, function(u) u$variable %in% always_include, logical(1)))
  design <- vs_design(df, clean_target, units)
  ctx <- list(df = df, target = clean_target, y = y, units = units, design = design, fixed = fixed,
              regression_type = regression_type, methods = methods, direction = stepwise_direction,
              alpha = enet_alpha, n_candidates_user = length(units_info$all_sources),
              cache = new.env(parent = emptyenv()))

  fold_runs <- lapply(seq_len(cv_folds), function(k) {
    vs_run_rowset(ctx, paste0("fold", k), train_ids[fold_of_train_row != k], train_ids[fold_of_train_row == k],
                  inner_folds[[k]], candidate_ids)
  })
  final_run <- vs_run_rowset(ctx, "train", train_ids, test_ids, inner_full, candidate_ids)

  candidates <- lapply(candidate_ids, function(id) {
    vs_candidate_record(id, ctx, fold_runs, final_run, fold_of_train_row, y[train_ids], y[test_ids])
  })
  names(candidates) <- candidate_ids

  model <- list(
    meta = list(regression_type = regression_type, target = target_col, target_col = clean_target,
                positive_class = positive_class,
                candidates = vapply(units, function(u) u$variable, character(1)),
                always_include = always_include,
                settings = list(methods = methods, test_rate = test_rate, test_split_type = test_split_type,
                                cv_folds = cv_folds, stepwise_direction = stepwise_direction, enet_alpha = enet_alpha,
                                max_nrow = max_nrow, predictor_n = predictor_n),
                seed = seed),
    data_audit = list(n_original = n_original, n_target_na_removed = n_target_removed,
                      n_predictor_na_removed = n_original - n_target_removed - n_before_sample,
                      dropped_all_na = units_info$dropped_all_na, dropped_single_value = units_info$dropped_single,
                      n_before_sample = n_before_sample, n_after_sample = nrow(df), lumped_columns = lumped),
    split = list(train_ids = train_ids, test_ids = test_ids, fold_of_train_row = fold_of_train_row),
    actual = list(train_y = y[train_ids], test_y = y[test_ids]),
    units = tibble::tibble(variable = vapply(units, function(u) u$variable, character(1)),
                           members = lapply(units, function(u) u$members)),
    data = df,
    row_id = row_id,
    derived_names = derived_names,
    candidates = candidates,
    recommendation = vs_recommend(candidates)
  )
  class(model) <- c("variable_selection_exploratory", "list")
  ret <- tibble::tibble(model = list(model), .test_index = list(test_ids), source.data = list(df))
  ret %>% dplyr::rowwise()
}

# Selection units from the candidate columns: list(variable = source column, members = columns fed to the model).
vs_units <- function(orig_cols, predictor_funs) {
  if (is.null(predictor_funs)) {
    return(lapply(orig_cols, function(col) list(variable = col, members = col)))
  }
  if (length(predictor_funs) != length(orig_cols)) {
    stop("predictor_funs must have one entry per candidate variable.")
  }
  lapply(seq_along(orig_cols), function(i) {
    members <- names(unlist(predictor_funs[i]))
    if (is.null(members) || all(members == "")) members <- orig_cols[i]
    list(variable = orig_cols[i], members = members)
  })
}

vs_validate_args <- function(units, regression_type, methods, always_include, direction, enet_alpha, cv_folds,
                             predictor_n, test_rate, test_split_type) {
  if (length(units) == 0) stop("Select at least one candidate variable.")
  if (!(identical(regression_type, "linear") || identical(regression_type, "logistic"))) {
    stop("regression_type must be \"linear\" or \"logistic\".")
  }
  if (length(methods) == 0) stop("Select at least one selection method.")
  bad <- setdiff(methods, VS_METHODS)
  if (length(bad) > 0) {
    stop(paste0("Unknown selection method: ", paste(bad, collapse = ", "), ". Use ", paste(VS_METHODS, collapse = ", "), "."))
  }
  sources <- vapply(units, function(u) u$variable, character(1))
  missing <- setdiff(always_include, sources)
  if (length(missing) > 0) {
    stop(paste0("Always Include variables must be candidate variables: ", paste(missing, collapse = ", ")))
  }
  if (!(length(direction) == 1 && direction %in% VS_DIRECTIONS)) {
    stop("Stepwise direction must be \"forward\", \"backward\" or \"both\".")
  }
  if ("enet" %in% methods && !(is.numeric(enet_alpha) && length(enet_alpha) == 1 && enet_alpha > 0 && enet_alpha < 1)) {
    stop("Elastic Net alpha must be greater than 0 and less than 1.")
  }
  if (!(is.numeric(cv_folds) && length(cv_folds) == 1 && cv_folds >= 2 && cv_folds == round(cv_folds))) {
    stop("Cross Validation Folds must be an integer of 2 or more.")
  }
  if (predictor_n < 2) stop("Max # of categories for explanatory vars must be at least 2.")
  if (!(is.numeric(test_rate) && test_rate > 0 && test_rate < 1)) {
    stop("Ratio for Test Data must be greater than 0 and less than 1.")
  }
  if (!(length(test_split_type) == 1 && test_split_type %in% c("random", "stratified"))) {
    stop("Data Splitting Method must be \"random\" or \"stratified\".")
  }
}

# Linear targets must be numeric. Logistic targets must have exactly 2 values and be logical or numeric 0/1;
# they are returned as numeric 0/1 with TRUE (or 1) as the positive class.
vs_prepare_target <- function(y, target_col, regression_type) {
  if (regression_type == "linear") {
    if (!is.numeric(y)) stop(paste0("Target variable (", target_col, ") for Linear Regression must be numeric."))
    return(as.numeric(y))
  }
  values <- unique(y[!is.na(y)])
  if (length(values) != 2) {
    stop(paste0("Target variable (", target_col, ") for Logistic Regression must have 2 unique values."))
  }
  if (is.logical(y)) return(as.numeric(y))
  if (is.numeric(y) && all(values %in% c(0, 1))) return(as.numeric(y))
  stop(paste0("Target variable (", target_col, ") for Logistic Regression must be logical or numeric 0/1."))
}

# Members after preprocessing: a Date member is replaced by its derived columns, a dropped member is removed,
# and a unit with no member left is dropped.
vs_remap_units <- function(units, kept, c_cols) {
  all_sources <- vapply(units, function(u) u$variable, character(1))
  dropped_all_na <- character(0)
  dropped_single <- character(0)
  remapped <- list()
  for (u in units) {
    members <- unlist(lapply(intersect(u$members, kept), function(m) {
      if (m %in% c_cols) m else c_cols[startsWith(c_cols, paste0(m, "_"))]
    }))
    if (length(members) > 0) {
      u$members <- members
      remapped[[length(remapped) + 1]] <- u
    } else if (length(intersect(u$members, kept)) == 0) {
      dropped_all_na <- c(dropped_all_na, u$variable)
    } else {
      dropped_single <- c(dropped_single, u$variable)
    }
  }
  list(units = remapped, dropped_all_na = dropped_all_na, dropped_single = dropped_single, all_sources = all_sources)
}

# Source columns whose categories were grouped into Other (done on all rows, before the split).
vs_lumped_columns <- function(units, before, after) {
  ret <- character(0)
  for (u in units) {
    for (m in u$members) {
      if (is.factor(after[[m]]) && m %in% colnames(before) && VS_OTHER_LEVEL %in% levels(after[[m]])) {
        n_before <- length(unique(before[[m]][!is.na(before[[m]])]))
        n_after <- length(setdiff(levels(after[[m]]), "(Missing)"))
        if (n_before > n_after) ret <- c(ret, u$variable)
      }
    }
  }
  unique(ret)
}

vs_validate_split <- function(train_y, n_test, cv_folds, regression_type) {
  if (n_test == 0) stop("No test row is left. Increase the Ratio for Test Data or the number of rows.")
  if (regression_type == "logistic") {
    counts <- table(factor(train_y, levels = c(0, 1)))
    if (min(counts) < cv_folds) {
      stop(paste0("Cross Validation Folds (", cv_folds, ") is greater than the number of rows of the minority class (",
                  min(counts), ") in the training data."))
    }
  } else if (length(train_y) < 2 * cv_folds) {
    stop(paste0("Cross Validation Folds (", cv_folds, ") needs at least ", 2 * cv_folds,
                " training rows, but there are ", length(train_y), "."))
  }
}

# Fold ids 1..k for n rows. With strata, rows are shuffled within each stratum and dealt round robin,
# so that every fold has about the same share of each stratum.
vs_make_folds <- function(n, k, strata = NULL) {
  folds <- integer(n)
  order <- if (is.null(strata)) {
    sample(n)
  } else {
    unlist(lapply(sort(unique(strata)), function(s) {
      idx <- which(strata == s)
      idx[sample.int(length(idx))]
    }))
  }
  folds[order] <- rep_len(seq_len(k), n)
  folds
}

# Design matrix with treatment contrasts on all rows, and the unit of each column (0 for the intercept).
vs_design <- function(df, target, units) {
  cols <- unlist(lapply(units, function(u) u$members))
  fml <- stats::as.formula(paste0("~ ", paste0("`", cols, "`", collapse = " + ")))
  x <- stats::model.matrix(fml, data = df)
  term_unit <- rep(seq_along(units), vapply(units, function(u) length(u$members), integer(1)))
  col_unit <- c(0L, term_unit[attr(x, "assign")[-1]])
  unit_cols <- lapply(seq_along(units), function(i) which(col_unit == i))
  list(x = x, col_unit = col_unit, unit_cols = unit_cols)
}

# Runs every selection method on one training row set, then refits each candidate and predicts pred_rows.
# The outer folds and the final full-training fit both go through this one function.
vs_run_rowset <- function(ctx, key, train_rows, pred_rows, inner_foldid, candidate_ids) {
  x <- ctx$design$x[train_rows, , drop = FALSE]
  y <- ctx$y[train_rows]
  all_units <- seq_along(ctx$units)
  selections <- list(full = vs_selection(all_units))
  if ("step_aic" %in% candidate_ids) {
    selections$step_aic <- vs_safe(vs_stepwise(ctx, x, y, k = 2))
  }
  if ("step_bic" %in% candidate_ids) {
    selections$step_bic <- vs_safe(vs_stepwise(ctx, x, y, k = log(length(y))))
  }
  if ("lasso_min" %in% candidate_ids) {
    sel <- vs_safe_pair(vs_glmnet_select(ctx, x, y, alpha = 1, foldid = inner_foldid))
    selections$lasso_min <- sel$min
    selections$lasso_1se <- sel$se
  }
  if ("enet_min" %in% candidate_ids) {
    sel <- vs_safe_pair(vs_glmnet_select(ctx, x, y, alpha = ctx$alpha, foldid = inner_foldid))
    selections$enet_min <- sel$min
    selections$enet_1se <- sel$se
  }
  lapply(selections[candidate_ids], function(sel) {
    if (sel$status == "failed") return(sel)
    sel$refit <- vs_refit_cached(ctx, key, sel$units, train_rows, pred_rows)
    sel
  })
}

vs_selection <- function(units, partial = integer(0), history = NULL, termination = NA_character_, path = NULL) {
  list(status = "ok", units = sort(units), partial = sort(partial), history = history, termination = termination, path = path)
}

vs_failed <- function(code, message) {
  list(status = "failed", reason_code = code, reason = message, units = NULL, partial = integer(0))
}

vs_safe <- function(expr) {
  tryCatch(expr, error = function(e) vs_failed("selection_failed", conditionMessage(e)))
}

vs_safe_pair <- function(expr) {
  tryCatch(expr, error = function(e) {
    f <- vs_failed("selection_failed", conditionMessage(e))
    list(min = f, se = f)
  })
}

# Stepwise search over selection units on the design matrix. The criterion equals extractAIC():
# n * log(RSS / n) + k * rank for lm, deviance + k * rank for logistic glm.
vs_stepwise <- function(ctx, x, y, k) {
  n <- length(y)
  unit_cols <- ctx$design$unit_cols
  free <- setdiff(seq_along(ctx$units), ctx$fixed)
  n_params <- function(units) 1 + length(unlist(unit_cols[units]))
  crit <- function(units) {
    cols <- c(1L, unlist(unit_cols[units]))
    xs <- x[, cols, drop = FALSE]
    if (ctx$regression_type == "linear") {
      fit <- .lm.fit(xs, y)
      n * log(sum(fit$residuals^2) / n) + k * fit$rank
    } else {
      fit <- suppressWarnings(stats::glm.fit(xs, y, family = stats::binomial()))
      fit$deviance + k * fit$rank
    }
  }
  if (ctx$direction == "forward") {
    current <- ctx$fixed
  } else {
    if (ctx$n_candidates_user > VS_BACKWARD_MAX_CANDIDATES) {
      return(vs_failed("too_many_candidates", paste0("Backward and Both support up to ", VS_BACKWARD_MAX_CANDIDATES,
                                                     " candidate variables. Use Forward instead.")))
    }
    current <- seq_along(ctx$units)
    if (n_params(current) >= n) {
      return(vs_failed("not_estimable", paste0("The model with all candidate variables cannot be estimated, since it has ",
                                               n_params(current), " parameters for ", n, " training rows. Use Forward instead.")))
    }
  }
  limit <- floor(n * VS_FORWARD_PARAM_SHARE)
  label <- function(u) ctx$units[[u]]$variable
  cur_crit <- crit(current)
  history <- list(data.frame(step = 0L, operation = "initial", variable = NA_character_, n_vars = length(current),
                             criterion = cur_crit, stringsAsFactors = FALSE))
  termination <- "no_improvement"
  repeat {
    adds <- if (ctx$direction %in% c("forward", "both")) setdiff(free, current) else integer(0)
    drops <- if (ctx$direction %in% c("backward", "both")) intersect(current, free) else integer(0)
    moves <- c(lapply(drops, function(u) list(op = "drop", unit = u, units = setdiff(current, u))),
               lapply(adds, function(u) list(op = "add", unit = u, units = sort(c(current, u)))))
    if (length(moves) == 0) break
    crits <- vapply(moves, function(m) crit(m$units), numeric(1))
    allowed <- vapply(moves, function(m) ctx$direction != "forward" || n_params(m$units) <= limit, logical(1))
    improving <- crits < cur_crit - VS_STEP_TOLERANCE
    if (!any(improving & allowed)) {
      if (any(improving & !allowed)) termination <- "parameter_limit"
      break
    }
    best <- which(improving & allowed)[which.min(crits[improving & allowed])]
    current <- moves[[best]]$units
    cur_crit <- crits[best]
    history[[length(history) + 1]] <- data.frame(step = length(history), operation = moves[[best]]$op,
                                                 variable = label(moves[[best]]$unit), n_vars = length(current),
                                                 criterion = cur_crit, stringsAsFactors = FALSE)
  }
  vs_selection(current, history = do.call(rbind, history), termination = termination)
}

# Lasso / Elastic Net selection. Lambda Min and Lambda 1-SE come from one cv.glmnet call. A unit is selected
# when any of its coefficients is nonzero, and partial when only some are. Always Include units are not penalized.
vs_glmnet_select <- function(ctx, x, y, alpha, foldid) {
  free <- setdiff(seq_along(ctx$units), ctx$fixed)
  if (length(free) == 0) {
    sel <- vs_selection(ctx$fixed)
    return(list(min = sel, se = sel))
  }
  col_unit <- ctx$design$col_unit[-1]
  xg <- x[, -1, drop = FALSE]
  penalty <- ifelse(col_unit %in% ctx$fixed, 0, 1)
  if (ncol(xg) < 2) { # glmnet needs 2 or more columns. A zero column never enters the model.
    xg <- cbind(xg, 0)
    penalty <- c(penalty, 1)
  }
  family <- if (ctx$regression_type == "linear") "gaussian" else "binomial"
  measure <- if (ctx$regression_type == "linear") "mse" else "deviance"
  cv <- suppressWarnings(glmnet::cv.glmnet(xg, y, family = family, alpha = alpha, foldid = foldid,
                                           penalty.factor = penalty, type.measure = measure, standardize = TRUE))
  n_units_path <- apply(as.matrix(cv$glmnet.fit$beta) != 0, 2, function(nz) {
    length(unique(c(ctx$fixed, col_unit[nz[seq_along(col_unit)]])))
  })
  path <- list(alpha = alpha, lambda = cv$lambda, cvm = cv$cvm, cvsd = cv$cvsd, n_vars = unname(n_units_path),
               lambda_min = cv$lambda.min, lambda_1se = cv$lambda.1se, beta = cv$glmnet.fit$beta)
  pick <- function(s) {
    beta <- as.vector(stats::coef(cv, s = s))[-1][seq_along(col_unit)]
    nz_units <- col_unit[beta != 0]
    counts <- table(factor(nz_units, levels = seq_along(ctx$units)))
    sizes <- lengths(ctx$design$unit_cols)
    chosen <- which(counts > 0)
    partial <- setdiff(chosen[counts[chosen] < sizes[chosen]], ctx$fixed)
    vs_selection(union(ctx$fixed, chosen), partial = partial, path = path)
  }
  list(min = pick("lambda.min"), se = pick("lambda.1se"))
}

# Plain lm / glm on the selected units, shared between candidates with the same units and rows.
vs_refit_cached <- function(ctx, key, units, train_rows, pred_rows) {
  cache_key <- paste0(key, "|", paste(sort(units), collapse = ","))
  if (!is.null(ctx$cache[[cache_key]])) return(ctx$cache[[cache_key]])
  ret <- vs_refit(ctx, units, train_rows, pred_rows)
  assign(cache_key, ret, envir = ctx$cache)
  ret
}

vs_refit <- function(ctx, units, train_rows, pred_rows) {
  cols <- unlist(lapply(ctx$units[units], function(u) u$members))
  rhs <- if (length(cols) == 0) "1" else paste0("`", cols, "`", collapse = " + ")
  fml <- stats::as.formula(paste0("`", ctx$target, "` ~ ", rhs))
  train <- droplevels(ctx$df[train_rows, c(ctx$target, cols), drop = FALSE])
  newdata <- ctx$df[pred_rows, cols, drop = FALSE]
  warnings <- character(0)
  fit <- tryCatch(withCallingHandlers({
    if (ctx$regression_type == "linear") stats::lm(fml, data = train) else stats::glm(fml, data = train, family = stats::binomial())
  }, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) e)
  if (inherits(fit, "error")) {
    return(list(error = conditionMessage(fit), pred = rep(NA_real_, length(pred_rows))))
  }
  known <- rep(TRUE, length(pred_rows))
  for (col in cols) {
    if (is.factor(train[[col]])) known <- known & (as.character(newdata[[col]]) %in% levels(train[[col]]))
  }
  pred <- rep(NA_real_, length(pred_rows))
  if (any(known)) {
    pred[known] <- unname(suppressWarnings(stats::predict(fit, newdata[known, , drop = FALSE], type = "response")))
  }
  if (length(stats::coef(fit)) >= nrow(train)) {
    return(list(error = paste0("The refit model has ", length(stats::coef(fit)), " parameters for ", nrow(train),
                               " training rows, so it cannot be estimated."),
                pred = rep(NA_real_, length(pred_rows))))
  }
  dependency <- if (any(is.na(stats::coef(fit)))) vs_dependency_message(ctx, units, train_rows) else NULL
  list(error = NULL, pred = pred, singular = !is.null(dependency), dependency = dependency,
       separation = any(grepl("fitted probabilities numerically 0 or 1", warnings)),
       not_converged = ctx$regression_type == "logistic" && !isTRUE(fit$converged))
}

# Message naming the selected units that are linearly dependent on earlier ones, or NULL when there are none.
# Dependence inside one unit is not counted: the parts of a raw Date (preprocess_regression_data_after_sample)
# are aliased by construction, since _abs_time is a linear function of _year and _day_of_year. In both cases
# lm drops the aliased column (NA coefficient) as build_lm.fast does, and predictions still work.
vs_dependency_message <- function(ctx, units, train_rows) {
  x <- ctx$design$x[train_rows, , drop = FALSE]
  variable_of <- function(u) ctx$units[[u]]$variable
  rank_of <- function(cols) qr(x[, c(1L, cols), drop = FALSE])$rank - 1L
  prev_cols <- integer(0)
  parts <- character(0)
  for (u in units) {
    cols <- ctx$design$unit_cols[[u]]
    if (length(prev_cols) > 0 && rank_of(c(prev_cols, cols)) < rank_of(prev_cols) + rank_of(cols)) {
      # Earlier units whose columns carry the dependency: nonzero coefficients when regressing this unit on them.
      prev_x <- x[, c(1L, prev_cols), drop = FALSE]
      b <- qr.coef(qr(prev_x), x[, cols, drop = FALSE])
      b <- matrix(b, nrow = ncol(prev_x))[-1, , drop = FALSE]
      used <- !is.na(b) & abs(b) > 1e-8
      partners <- unique(ctx$design$col_unit[prev_cols][rowSums(used) > 0])
      parts <- c(parts, paste0(variable_of(u), " is a linear combination of ",
                               paste(vapply(partners, variable_of, character(1)), collapse = ", ")))
    }
    prev_cols <- c(prev_cols, cols)
  }
  if (length(parts) == 0) return(NULL)
  paste0("Linearly dependent variables (", paste(parts, collapse = "; "),
         "). The aliased coefficients are NA and the model is still evaluated.")
}

vs_rmse <- function(actual, predicted) sqrt(mean((actual - predicted)^2))

vs_log_loss <- function(actual, predicted) {
  # Clip as build_chaid.R does, so that a 0 or 1 probability does not give an infinite loss.
  p <- pmax(pmin(predicted, 1 - .Machine$double.eps), .Machine$double.eps)
  -mean(actual * log(p) + (1 - actual) * log(1 - p))
}

#' Predictive R squared, 1 - SSE / SST around the mean of the scored actual values. NA for a constant actual.
vs_r_squared <- function(actual, predicted) {
  sst <- sum((actual - mean(actual))^2)
  if (sst == 0) return(NA_real_)
  1 - sum((actual - predicted)^2) / sst
}

vs_auc <- function(actual, predicted) {
  if (length(unique(actual)) < 2) return(NA_real_)
  auroc(predicted, actual == 1)
}

vs_reason_messages <- c(
  not_converged = "The refit logistic model did not converge.",
  separation = "Complete or quasi-complete separation in the refit logistic model.",
  cv_incomplete = "Some validation fold rows could not be predicted (for example, a category not in its training rows), so CV is incomplete.",
  test_unpredictable = "Some test rows could not be predicted (for example, a category not in the training data)."
)

# One candidate record (design section 4) from the per-fold and final runs.
vs_candidate_record <- function(id, ctx, fold_runs, final_run, folds, train_y, test_y) {
  final <- final_run[[id]]
  variable_of <- function(units) vapply(ctx$units[units], function(u) u$variable, character(1))
  rec <- list(id = id, label = unname(VS_CANDIDATE_LABELS[id]), status = "ok", reason_code = NA_character_,
              reason = NA_character_, selected = character(0), partial = character(0), n_vars = NA_integer_,
              fold_selected = NULL, fold_metric = NULL, oof_pred = NULL, test_pred = NULL,
              cv_primary = NA_real_, cv_se = NA_real_, cv_secondary = NA_real_,
              test_primary = NA_real_, test_secondary = NA_real_,
              history = final$history, termination = if (is.null(final$termination)) NA_character_ else final$termination,
              path = final$path)
  rec$fold_selected <- lapply(fold_runs, function(r) {
    if (r[[id]]$status == "failed") NA_character_ else variable_of(r[[id]]$units)
  })
  if (final$status == "failed") {
    rec$status <- "failed"
    rec$reason_code <- final$reason_code
    rec$reason <- final$reason
    return(rec)
  }
  rec$selected <- variable_of(final$units)
  rec$partial <- variable_of(final$partial)
  rec$n_vars <- length(final$units)
  codes <- character(0)
  messages <- character(0)
  add_reason <- function(code, message = vs_reason_messages[[code]]) {
    codes <<- c(codes, code)
    messages <<- c(messages, message)
  }
  refit <- final$refit
  if (!is.null(refit$error)) {
    add_reason("refit_failed", refit$error)
  } else if (refit$not_converged && !refit$separation) {
    add_reason("not_converged")
  }
  if (length(codes) > 0) {
    rec$status <- "failed"
    rec$reason_code <- codes[1]
    rec$reason <- messages[1]
    return(rec)
  }

  oof <- rep(NA_real_, length(folds))
  separation <- refit$separation
  for (k in seq_along(fold_runs)) {
    r <- fold_runs[[k]][[id]]
    if (r$status != "failed" && is.null(r$refit$error)) {
      oof[folds == k] <- r$refit$pred
      separation <- separation || isTRUE(r$refit$separation)
    }
  }
  rec$oof_pred <- oof
  rec$test_pred <- refit$pred
  if (refit$singular) add_reason("singular", refit$dependency)
  if (separation) add_reason("separation")
  metric <- if (ctx$regression_type == "linear") vs_rmse else vs_log_loss
  secondary <- if (ctx$regression_type == "linear") vs_r_squared else vs_auc
  if (anyNA(oof)) {
    add_reason("cv_incomplete")
  } else {
    rec$fold_metric <- vapply(sort(unique(folds)), function(k) metric(train_y[folds == k], oof[folds == k]), numeric(1))
    rec$cv_primary <- mean(rec$fold_metric)
    rec$cv_se <- stats::sd(rec$fold_metric) / sqrt(length(rec$fold_metric))
    rec$cv_secondary <- secondary(train_y, oof)
  }
  if (anyNA(refit$pred)) {
    add_reason("test_unpredictable")
  } else {
    rec$test_primary <- metric(test_y, refit$pred)
    rec$test_secondary <- secondary(test_y, refit$pred)
  }
  if (length(codes) > 0) {
    rec$status <- "warning"
    rec$reason_code <- paste(codes, collapse = ";")
    rec$reason <- paste(messages, collapse = " ")
  }
  rec
}

# Best: lowest cv_primary among non-failed candidates with complete CV; ties go to fewer variables, then
# display order. Simpler: fewest variables within best + SD(best fold metrics) / sqrt(K); ties go to lower
# error, then display order. Unrounded values throughout.
vs_recommend <- function(candidates) {
  ok <- Filter(function(c) c$status != "failed" && !is.na(c$cv_primary), candidates)
  if (length(ok) == 0) return(list(best_id = NA_character_, simpler_id = NA_character_))
  pos <- seq_along(ok)
  cv <- vapply(ok, function(c) c$cv_primary, numeric(1))
  nv <- vapply(ok, function(c) as.numeric(c$n_vars), numeric(1))
  best <- order(cv, nv, pos)[1]
  threshold <- cv[best] + stats::sd(ok[[best]]$fold_metric) / sqrt(length(ok[[best]]$fold_metric))
  within <- which(cv <= threshold)
  simpler <- within[order(nv[within], cv[within], pos[within])[1]]
  list(best_id = ok[[best]]$id, simpler_id = ok[[simpler]]$id)
}

#' Tidy method for the Regression Variable Selection model.
#' @param x Model object from exp_variable_selection.
#' @param type "summary", "model_comparison", "complexity_error", "selection_matrix", "analysis_conditions"
#'   or "candidates".
#' @export
tidy.variable_selection_exploratory <- function(x, type = "summary", ...) {
  switch(type,
         summary = vs_tidy_summary(x),
         model_comparison = vs_tidy_model_comparison(x),
         complexity_error = vs_tidy_complexity_error(x),
         selection_matrix = vs_tidy_selection_matrix(x),
         analysis_conditions = vs_tidy_analysis_conditions(x),
         candidates = vs_tidy_candidates(x),
         stop(paste0("Unknown type: ", type)))
}

vs_label_of <- function(x, id) if (is.na(id)) NA_character_ else unname(VS_CANDIDATE_LABELS[id])

vs_list_text <- function(values) if (length(values) == 0) "None" else paste(values, collapse = ", ")

vs_tidy_summary <- function(x) {
  n_ok <- sum(vapply(x$candidates, function(c) c$status != "failed", logical(1)))
  metric <- c("Regression Type", "Target Variable")
  value <- c(if (x$meta$regression_type == "linear") "Linear Regression" else "Logistic Regression", x$meta$target)
  if (x$meta$regression_type == "logistic") {
    metric <- c(metric, "Positive Class")
    value <- c(value, x$meta$positive_class)
  }
  metric <- c(metric, "Number of Candidate Variables", "Number of Models Compared", "Successfully Evaluated",
              "Number of Observations", "Training Observations", "Test Observations")
  value <- c(value, length(x$meta$candidates), length(x$candidates),
             paste0(n_ok, " / ", length(x$candidates)),
             x$data_audit$n_after_sample, length(x$split$train_ids), length(x$split$test_ids))
  if (x$data_audit$n_after_sample < x$data_audit$n_before_sample) {
    metric <- c(metric, "Observations Before Sampling")
    value <- c(value, x$data_audit$n_before_sample)
  }
  metric <- c(metric, "Always Include", "Best Prediction Model", "Simpler Model")
  value <- c(value, vs_list_text(x$meta$always_include), vs_label_of(x, x$recommendation$best_id),
             vs_label_of(x, x$recommendation$simpler_id))
  tibble::tibble(Metric = metric, Value = as.character(value))
}

vs_metric_names <- function(x) {
  if (x$meta$regression_type == "linear") {
    c("CV RMSE", "CV R Squared", "Test RMSE", "Test R Squared")
  } else {
    c("CV Log Loss", "CV AUC", "Test Log Loss", "Test AUC")
  }
}

vs_tidy_model_comparison <- function(x) {
  cs <- x$candidates
  num <- function(f) round(vapply(cs, f, numeric(1)), VS_DECIMALS)
  ret <- tibble::tibble(candidate = vapply(cs, function(c) c$id, character(1)),
                        Model = vapply(cs, function(c) c$label, character(1)),
                        Variables = vapply(cs, function(c) as.integer(c$n_vars), integer(1)),
                        m1 = num(function(c) c$cv_primary), m2 = num(function(c) c$cv_secondary),
                        m3 = num(function(c) c$test_primary), m4 = num(function(c) c$test_secondary),
                        Status = vapply(cs, function(c) c$status, character(1)),
                        Reason = vapply(cs, function(c) c$reason, character(1)))
  colnames(ret)[4:7] <- vs_metric_names(x)
  ret$Best <- ret$candidate %in% x$recommendation$best_id
  ret$Simpler <- ret$candidate %in% x$recommendation$simpler_id
  ret
}

# Long data for the Number of Variables vs. Prediction Error scatter (CV and Test panels). Failed candidates
# and missing values are left out. Unrounded, since it is chart data.
vs_tidy_complexity_error <- function(x) {
  rows <- lapply(x$candidates, function(c) {
    tibble::tibble(candidate = c$id, Model = c$label, Variables = as.integer(c$n_vars), Data = c("CV", "Test"),
                   Error = c(c$cv_primary, c$test_primary),
                   Best = c$id %in% x$recommendation$best_id, Simpler = c$id %in% x$recommendation$simpler_id)
  })
  ret <- dplyr::bind_rows(rows)
  ret[!is.na(ret$Error), , drop = FALSE]
}

vs_tidy_selection_matrix <- function(x) {
  sel <- Filter(function(c) c$id != "full", x$candidates)
  vars <- x$units$variable
  ret <- tibble::tibble(Variable = vars)
  ok <- Filter(function(c) c$status != "failed", sel)
  for (c in sel) {
    state <- if (c$status == "failed") {
      rep("Unavailable", length(vars))
    } else {
      dplyr::case_when(vars %in% x$meta$always_include ~ "Always Include",
                       vars %in% c$partial ~ "Partially Selected",
                       vars %in% c$selected ~ "Selected",
                       TRUE ~ "Not Selected")
    }
    ret[[c$label]] <- state
  }
  fixed <- vars %in% x$meta$always_include
  count <- vapply(vars, function(v) sum(vapply(ok, function(c) v %in% c$selected, logical(1))), numeric(1))
  ret[["Model Count"]] <- ifelse(fixed, NA_real_, unname(count))
  ret[["Models Evaluated"]] <- length(ok)
  ret[["Model Count Label"]] <- ifelse(fixed, "Always Include", paste0(unname(count), "/", length(ok)))
  # Model Count descending; a fixed variable ranks as if in every model, after the variables that really are.
  ret[order(-ifelse(fixed, length(ok), count), fixed, seq_along(vars)), , drop = FALSE]
}

vs_tidy_analysis_conditions <- function(x) {
  s <- x$meta$settings
  a <- x$data_audit
  methods <- unname(VS_METHOD_LABELS[s$methods])
  metric <- c("Target Variable", "Selection Methods", "Ratio for Test Data", "Data Splitting Method",
              "Cross Validation Folds")
  value <- c(x$meta$target, paste(methods, collapse = ", "), s$test_rate,
             if (s$test_split_type == "stratified") "Stratified by Target Variable" else "Random", s$cv_folds)
  if (any(c("step_aic", "step_bic") %in% s$methods)) {
    metric <- c(metric, "Stepwise Direction")
    value <- c(value, c(forward = "Forward", backward = "Backward", both = "Both")[[s$stepwise_direction]])
  }
  if ("enet" %in% s$methods) {
    metric <- c(metric, "Elastic Net Alpha")
    value <- c(value, s$enet_alpha)
  }
  metric <- c(metric, "Sample Data", "Max # of Categories for Predictor Vars", "Random Seed",
              "Rows Removed for NA/Inf in Target", "Rows Removed for NA/Inf in Predictors", "Columns Removed (All NA)",
              "Columns Removed (Only One Value)", "Rows Before Sampling", "Rows After Sampling",
              "Columns with Categories Grouped into Other", "Order of Processing")
  value <- c(value, if (is.null(s$max_nrow)) "Off" else s$max_nrow, s$predictor_n,
             if (is.null(x$meta$seed)) "None" else x$meta$seed,
             a$n_target_na_removed, a$n_predictor_na_removed, vs_list_text(a$dropped_all_na),
             vs_list_text(a$dropped_single_value), a$n_before_sample, a$n_after_sample, vs_list_text(a$lumped_columns),
             paste("NA/Inf rows are removed for all candidate variables together, then data is sampled, then categories",
                   "are grouped into Other using all rows, before the training/test split and the CV folds."))
  tibble::tibble(Metric = metric, Value = as.character(value))
}

# Long form (candidate, variable, state) of every selected variable, so that an agent can pass a candidate's
# variable list to a new regression analytics.
vs_tidy_candidates <- function(x) {
  rows <- lapply(x$candidates, function(c) {
    if (length(c$selected) == 0) return(NULL)
    state <- dplyr::case_when(c$selected %in% x$meta$always_include ~ "always_include",
                              c$selected %in% c$partial ~ "partial",
                              TRUE ~ "selected")
    tibble::tibble(candidate = c$id, Model = c$label, variable = c$selected, state = state, status = c$status)
  })
  ret <- dplyr::bind_rows(rows)
  if (nrow(ret) == 0) {
    ret <- tibble::tibble(candidate = character(0), Model = character(0), variable = character(0),
                          state = character(0), status = character(0))
  }
  ret
}
