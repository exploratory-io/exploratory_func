# Regression Variable Selection (tam#41632).
# Compares predictor subsets picked by Stepwise (AIC/BIC), Lasso and Elastic Net, each refit as a plain
# lm/glm, with nested cross validation on the training rows and one independent test set.
# Design: tam docs/plans/design/41632_regression_variable_selection.md (section 4 is the model data shape).

VS_CANDIDATE_IDS <- c("full", "step_aic", "step_bic", "lasso_min", "lasso_1se", "enet_min", "enet_1se")
VS_CANDIDATE_LABELS <- c(full = "Full Model", step_aic = "Stepwise (AIC)", step_bic = "Stepwise (BIC)",
                         lasso_min = "Lasso - Lambda Min", lasso_1se = "Lasso - Lambda 1-SE",
                         enet_min = "Elastic Net - Lambda Min", enet_1se = "Elastic Net - Lambda 1-SE")
VS_METHODS <- c("step_aic", "step_bic", "lasso", "enet")
VS_CANDIDATE_SHORT_LABELS <- c(full = "Full", step_aic = "Step AIC", step_bic = "Step BIC", lasso_min = "Lasso Min",
                               lasso_1se = "Lasso 1-SE", enet_min = "EN Min", enet_1se = "EN 1-SE")
VS_CANDIDATE_FAMILIES <- c(full = "Full", step_aic = "Stepwise", step_bic = "Stepwise", lasso_min = "Lasso",
                           lasso_1se = "Lasso", enet_min = "Elastic Net", enet_1se = "Elastic Net")
VS_METHOD_LABELS <- c(step_aic = "Stepwise (AIC)", step_bic = "Stepwise (BIC)", lasso = "Lasso", enet = "Elastic Net")
# Candidate status codes, most severe first. The record keeps the most severe one; status_detail lists every reason.
VS_STATUS_LABELS <- c(failed = "Failed", cv_incomplete = "CV Incomplete", test_unavailable = "Test Unavailable",
                      warning = "Warning", ok = "OK")
# Display text of each selection state of the Variable Selection Matrix (tam#41636 section 5.1).
VS_STATE_LABELS <- c(selected = "Selected", not_selected = "Not Selected", partial = "Partially Selected",
                     fixed = "Fixed", unavailable = "Unavailable")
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
VS_OTHER_LEVEL <- "Other"
VS_ROW_ID <- ".vs_row_id"

#' Regression Variable Selection.
#' Runs the selected methods on one train/test split with nested cross validation, refits every selected set
#' as a plain lm (linear) or glm (logistic) and ranks the candidates by the outer CV error.
#' @param df Data frame.
#' @param target Target column (NSE).
#' @param ... Candidate predictor columns (NSE).
#' @param predictor_funs Derived-column definitions per candidate, as build_lm.fast takes them. An inner list()
#'   (e.g. the parts of a Date column) is one variable named after its source column; Stepwise adds and removes
#'   each of its parts as its own term.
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
  if (length(units) == 0) stop("No candidate variable is left after preprocessing.")
  # An Always Include variable removed by preprocessing is reported and the run continues (tam#41636 section 8.2).
  always_include_requested <- always_include
  always_include_dropped <- intersect(always_include, c(units_info$dropped_all_na, units_info$dropped_single))
  always_include <- setdiff(always_include, always_include_dropped)
  lumped <- vs_lumped_columns(units, before_after, df)
  # A Date column expands into several member columns; every other variable has exactly one.
  for (i in seq_along(units)) units[[i]]$date_unit <- length(units[[i]]$members) > 1
  member_label <- stats::setNames(names(derived_names), unname(derived_names))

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
  design <- vs_design(df, clean_target, units, train_ids)
  ctx <- list(df = df, target = clean_target, y = y, units = units, design = design, fixed = fixed,
              regression_type = regression_type, methods = methods, direction = stepwise_direction,
              alpha = enet_alpha, n_candidates_user = length(units_info$all_sources),
              member_label = member_label, cache = new.env(parent = emptyenv()))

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
                candidates_requested = units_info$all_sources,
                always_include = always_include,
                always_include_requested = always_include_requested,
                always_include_dropped = always_include_dropped,
                settings = list(methods = methods, test_rate = test_rate, test_split_type = test_split_type,
                                cv_folds = cv_folds, stepwise_direction = stepwise_direction, enet_alpha = enet_alpha,
                                max_nrow = max_nrow, predictor_n = predictor_n),
                seed = seed),
    data_audit = list(n_original = n_original, n_target_na_removed = n_target_removed,
                      n_predictor_na_removed = n_original - n_target_removed - n_before_sample,
                      dropped_all_na = units_info$dropped_all_na, dropped_single_value = units_info$dropped_single,
                      n_before_sample = n_before_sample, n_after_sample = nrow(df),
                      sampled = nrow(df) < n_before_sample, lumped_columns = lumped,
                      expanded_dates = vapply(Filter(function(u) u$date_unit, units), function(u) u$variable, character(1))),
    split = list(train_ids = train_ids, test_ids = test_ids, fold_of_train_row = fold_of_train_row,
                 inner_full = inner_full),
    actual = list(train_y = y[train_ids], test_y = y[test_ids]),
    units = tibble::tibble(variable = vapply(units, function(u) u$variable, character(1)),
                           members = lapply(units, function(u) u$members),
                           date_unit = vapply(units, function(u) u$date_unit, logical(1))),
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
  if (!(is.numeric(cv_folds) && length(cv_folds) == 1 && cv_folds >= 2 && cv_folds == base::round(cv_folds))) {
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

# Design matrix with treatment contrasts. The categorical levels (and so the reference level) are those of the
# training rows, the same levels the refits and vs_training_terms see; a row with a level the training rows lack
# gets NA, and is never used because only training rows enter a fit. Every member column is one term (a factor member is one
# term with all its dummy columns). Returns the unit, the member and the category level (NA for a numeric member)
# of each design column (unit and member 0 for the intercept), the design columns of each unit and of each member,
# and the unit of each member.
vs_design <- function(df, target, units, train_ids) {
  cols <- unlist(lapply(units, function(u) u$members))
  col_levels <- lapply(cols, function(col) {
    v <- df[[col]][train_ids]
    vs_member_levels(if (is.factor(v)) droplevels(v) else v)
  })
  for (j in seq_along(cols)) {
    if (is.null(col_levels[[j]])) next
    v <- df[[cols[j]]]
    df[[cols[j]]] <- factor(as.character(v), levels = col_levels[[j]], ordered = is.ordered(v))
  }
  fml <- stats::as.formula(paste0("~ ", paste0("`", cols, "`", collapse = " + ")))
  x <- stats::model.matrix(fml, data = stats::model.frame(fml, data = df, na.action = stats::na.pass))
  member_unit <- rep(seq_along(units), vapply(units, function(u) length(u$members), integer(1)))
  col_member <- attr(x, "assign")
  col_unit <- c(0L, member_unit[col_member[-1]])
  unit_cols <- lapply(seq_along(units), function(i) which(col_unit == i))
  member_cols <- lapply(seq_along(cols), function(j) which(col_member == j))
  col_level <- rep(NA_character_, ncol(x))
  for (j in seq_along(cols)) {
    levels <- col_levels[[j]]
    if (!is.null(levels)) col_level[member_cols[[j]]] <- levels[-1][seq_along(member_cols[[j]])]
  }
  list(x = x, col_unit = col_unit, unit_cols = unit_cols, members = cols, member_unit = member_unit,
       member_cols = member_cols, col_member = col_member, col_level = col_level)
}

# Levels model.matrix expands a categorical column into (the first one is the treatment-contrast reference),
# or NULL for a numeric column.
vs_member_levels <- function(v) {
  if (is.factor(v)) return(levels(v))
  if (is.character(v) || is.logical(v)) return(levels(factor(v)))
  NULL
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

# A successful selection. units and partial index ctx$units. term_total / term_selected give, per unit, the number
# of terms and of selected terms (member columns for Stepwise, coefficients for Lasso / Elastic Net); NULL means
# every unit counts as one fully selected term. terms holds the selected member columns (Stepwise only).
vs_selection <- function(units, partial = integer(0), history = NULL, termination = NA_character_, path = NULL,
                         term_total = NULL, term_selected = NULL, terms = NULL) {
  list(status = "ok", units = sort(units), partial = sort(partial), history = history, termination = termination,
       path = path, term_total = term_total, term_selected = term_selected, terms = terms)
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

# Stepwise search over terms on the design matrix (tam#41636 section 2.4). A term is one member column, so each
# Date-derived part is added or removed on its own and a categorical column moves as one term. Always Include
# terms are always in. The criterion equals extractAIC(): n * log(RSS / n) + k * rank for lm,
# deviance + k * rank for logistic glm.
vs_stepwise <- function(ctx, x, y, k) {
  n <- length(y)
  term_cols <- ctx$design$member_cols
  term_unit <- ctx$design$member_unit
  all_terms <- seq_along(term_cols)
  fixed_terms <- all_terms[term_unit %in% ctx$fixed]
  free <- setdiff(all_terms, fixed_terms)
  n_params <- function(terms) 1 + length(unlist(term_cols[terms]))
  n_vars <- function(terms) length(unique(term_unit[terms]))
  crit <- function(terms) {
    cols <- c(1L, unlist(term_cols[terms]))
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
    current <- fixed_terms
  } else {
    if (ctx$n_candidates_user > VS_BACKWARD_MAX_CANDIDATES) {
      return(vs_failed("too_many_candidates", paste0("Backward and Both support up to ", VS_BACKWARD_MAX_CANDIDATES,
                                                     " candidate variables. Try the Forward direction.")))
    }
    current <- all_terms
    if (n_params(current) >= n) {
      return(vs_failed("not_estimable", "The initial full model could not be fitted. Try the Forward direction."))
    }
  }
  limit <- floor(n * VS_FORWARD_PARAM_SHARE)
  term_label <- function(t) {
    member <- ctx$design$members[t]
    if (!is.null(ctx$member_label) && member %in% names(ctx$member_label)) unname(ctx$member_label[member]) else member
  }
  cur_crit <- crit(current)
  history <- list(data.frame(step = 0L, operation = "initial", term = NA_character_, variable = NA_character_,
                             n_vars = n_vars(current), criterion = cur_crit, stringsAsFactors = FALSE))
  termination <- "no_improvement"
  repeat {
    adds <- if (ctx$direction %in% c("forward", "both")) setdiff(free, current) else integer(0)
    removes <- if (ctx$direction %in% c("backward", "both")) intersect(current, free) else integer(0)
    moves <- c(lapply(removes, function(t) list(op = "remove", term = t, terms = setdiff(current, t))),
               lapply(adds, function(t) list(op = "add", term = t, terms = sort(c(current, t)))))
    if (length(moves) == 0) break
    crits <- vapply(moves, function(m) crit(m$terms), numeric(1))
    allowed <- vapply(moves, function(m) ctx$direction != "forward" || n_params(m$terms) <= limit, logical(1))
    improving <- crits < cur_crit - VS_STEP_TOLERANCE
    if (!any(improving & allowed)) {
      if (any(improving & !allowed)) termination <- "parameter_limit"
      break
    }
    best <- which(improving & allowed)[which.min(crits[improving & allowed])]
    current <- moves[[best]]$terms
    cur_crit <- crits[best]
    history[[length(history) + 1]] <- data.frame(step = length(history), operation = moves[[best]]$op,
                                                 term = term_label(moves[[best]]$term),
                                                 variable = ctx$units[[term_unit[moves[[best]]$term]]]$variable,
                                                 n_vars = n_vars(current), criterion = cur_crit,
                                                 stringsAsFactors = FALSE)
  }
  n_units <- length(ctx$units)
  term_total <- tabulate(term_unit, nbins = n_units)
  term_selected <- tabulate(term_unit[current], nbins = n_units)
  units <- which(term_selected > 0)
  vs_selection(units, partial = units[term_selected[units] < term_total[units]], history = do.call(rbind, history),
               termination = termination, term_total = term_total, term_selected = term_selected,
               terms = ctx$design$members[sort(current)])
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
  # The path of the fit, without the padding column. The internal CV error is matched by lambda value, so that a
  # lambda the CV did not evaluate keeps NA (tam#41636 section 6.5: no interpolation).
  beta <- as.matrix(cv$glmnet.fit$beta)[seq_along(col_unit), , drop = FALSE]
  lambda <- cv$glmnet.fit$lambda
  n_units_path <- apply(beta != 0, 2, function(nz) length(unique(c(ctx$fixed, col_unit[nz]))))
  # Matched within a relative tolerance, so that a last-bit difference never turns an evaluated lambda into NA.
  cv_pos <- vapply(lambda, function(l) {
    i <- which.min(abs(cv$lambda - l))
    if (length(i) == 1 && abs(cv$lambda[i] - l) <= 1e-8 * abs(l)) i else NA_integer_
  }, integer(1))
  path <- list(alpha = alpha, lambda = lambda, cvm = cv$cvm[cv_pos], cvsd = cv$cvsd[cv_pos],
               n_vars = as.integer(unname(n_units_path)), lambda_min = cv$lambda.min, lambda_1se = cv$lambda.1se,
               beta = unname(beta), col_member = ctx$design$members[ctx$design$col_member[-1]],
               col_level = ctx$design$col_level[-1], col_fixed = col_unit %in% ctx$fixed)
  pick <- function(s) {
    beta <- as.vector(stats::coef(cv, s = s))[-1][seq_along(col_unit)]
    nz_units <- col_unit[beta != 0]
    counts <- table(factor(nz_units, levels = seq_along(ctx$units)))
    sizes <- lengths(ctx$design$unit_cols)
    chosen <- which(counts > 0)
    partial <- setdiff(chosen[counts[chosen] < sizes[chosen]], ctx$fixed)
    selected_counts <- as.integer(counts)
    selected_counts[ctx$fixed] <- sizes[ctx$fixed]
    vs_selection(union(ctx$fixed, chosen), partial = partial, path = path, term_total = as.integer(sizes),
                 term_selected = selected_counts)
  }
  list(min = pick("lambda.min"), se = pick("lambda.1se"))
}

# Plain lm / glm on the selected units, shared between candidates with the same units and rows.
vs_refit_cached <- function(ctx, key, units, train_rows, pred_rows) {
  cache_key <- paste0(key, "|", paste(sort(units), collapse = ","))
  if (!is.null(ctx$cache[[cache_key]])) return(ctx$cache[[cache_key]])
  ret <- vs_refit(ctx, units, train_rows, pred_rows, keep_coefs = key == "train")
  assign(cache_key, ret, envir = ctx$cache)
  ret
}

# keep_coefs: keep the coefficient table (only the full-training refit's is reported).
vs_refit <- function(ctx, units, train_rows, pred_rows, keep_coefs = FALSE) {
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
  # tam#41636 section 4.3: an NA coefficient means the refit is rank deficient (Failed on the full training rows,
  # CV Incomplete in an outer fold). The one exception is dependence entirely inside one Date column's derived
  # parts, e.g. the raw Date parts where _abs_time is linear in _year and _day_of_year: a ranked Warning.
  # The NA coefficients are read from the fitted model's own matrix, which has the training rows' factor levels.
  coefs <- stats::coef(fit)
  rank_deficient <- FALSE
  date_aliased <- FALSE
  dependency <- NULL
  if (anyNA(coefs)) {
    na_members <- unique(cols[attr(stats::model.matrix(fit), "assign")[is.na(coefs)]])
    na_units <- unique(ctx$design$member_unit[match(na_members, ctx$design$members)])
    dependency <- vs_dependency_message(ctx, units, train_rows)
    if (!is.null(dependency) || !all(vapply(ctx$units[na_units], function(u) u$date_unit, logical(1)))) {
      rank_deficient <- TRUE
      if (is.null(dependency)) {
        dependency <- paste0("NA coefficient: ", paste(vapply(ctx$units[na_units], function(u) u$variable, character(1)),
                                                       collapse = ", "))
      }
      pred <- rep(NA_real_, length(pred_rows))
    } else {
      date_aliased <- TRUE
    }
  }
  list(error = NULL, pred = pred, rank_deficient = rank_deficient, date_aliased = date_aliased, dependency = dependency,
       separation = any(grepl("fitted probabilities numerically 0 or 1", warnings)),
       not_converged = ctx$regression_type == "logistic" && !isTRUE(fit$converged),
       coefs = if (keep_coefs) vs_coef_table(fit, cols) else NULL)
}

# Coefficients of a refit lm / glm without the intercept: member column, category level (NA for a numeric member)
# and estimate (NA where the fit could not estimate it). Mapped by the model matrix's assign, not by name.
vs_coef_table <- function(fit, cols) {
  coefs <- stats::coef(fit)
  assign <- attr(stats::model.matrix(fit), "assign")
  keep <- assign > 0
  member <- cols[assign[keep]]
  level <- rep(NA_character_, length(member))
  for (col in unique(member)) {
    levels <- fit$xlevels[[col]]
    if (!is.null(levels)) level[member == col] <- levels[-1][seq_len(sum(member == col))]
  }
  data.frame(member = member, level = level, estimate = unname(coefs[keep]), stringsAsFactors = FALSE)
}

# Text naming the selected units that are linearly dependent on earlier ones ("b is a linear combination of a"),
# or NULL when there are none. Dependence inside one unit is not counted here: the parts of a raw Date
# (preprocess_regression_data_after_sample) are aliased by construction.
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
  paste(parts, collapse = "; ")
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

# Status Detail messages (tam#41636 section 4.3; the spec copy where it gives one).
vs_reason_messages <- c(
  rank_deficient = "A standard regression model could not be fitted reliably due to rank deficiency.",
  not_converged = "The refit logistic model did not converge.",
  separation = "Complete separation was detected. Predictions are evaluated, but coefficient estimates may be unstable.",
  date_terms_aliased = "Some terms derived from the same date column are linearly dependent, so their coefficients are NA. Predictions are evaluated.",
  cv_incomplete = "At least one validation fold could not be evaluated. This candidate is excluded from the recommendation.",
  test_unavailable = "Some test rows could not be predicted (for example, a category not in the training data), so the test metrics are not available.",
  r2_undefined = "R Squared is undefined because the observed target values are constant."
)
# Status of each non-failed reason code; the most severe one wins (VS_STATUS_LABELS order).
VS_REASON_STATUS <- c(separation = "warning", date_terms_aliased = "warning", r2_undefined = "warning",
                      cv_incomplete = "cv_incomplete", test_unavailable = "test_unavailable")

# One candidate record (design section 4) from the per-fold and final runs.
vs_candidate_record <- function(id, ctx, fold_runs, final_run, folds, train_y, test_y) {
  final <- final_run[[id]]
  variable_of <- function(units) vapply(ctx$units[units], function(u) u$variable, character(1))
  n_folds <- length(fold_runs)
  rec <- list(id = id, label = unname(VS_CANDIDATE_LABELS[id]), status = "ok", reason_code = NA_character_,
              reason = NA_character_, dependency = NA_character_, selected = character(0), partial = character(0),
              selected_terms = NULL, n_encoded_terms = NULL, n_selected_terms = NULL, n_vars = NA_integer_,
              fold_selected = NULL, fold_metric = NULL, oof_pred = NULL, test_pred = NULL,
              cv_primary = NA_real_, cv_se = NA_real_, cv_secondary = NA_real_,
              test_primary = NA_real_, test_secondary = NA_real_,
              n_cv_folds_completed = 0L, n_cv_folds_expected = n_folds,
              history = final$history, termination = if (is.null(final$termination)) NA_character_ else final$termination,
              path = final$path, selection_status = final$status,
              selection_reason_code = if (final$status == "failed") final$reason_code else NA_character_,
              selection_reason = if (final$status == "failed") final$reason else NA_character_,
              coefficients = NULL)
  rec$fold_selected <- lapply(fold_runs, function(r) {
    if (r[[id]]$status == "failed") NA_character_ else variable_of(r[[id]]$units)
  })
  fail <- function(code, message) {
    rec$status <- "failed"
    rec$reason_code <- code
    rec$reason <- message
    rec
  }
  if (final$status == "failed") return(fail(final$reason_code, final$reason))
  refit <- final$refit
  if (!is.null(refit$error)) return(fail("refit_failed", refit$error))
  if (refit$not_converged && !refit$separation) return(fail("not_converged", vs_reason_messages[["not_converged"]]))
  if (refit$rank_deficient) {
    rec <- fail("rank_deficient", vs_reason_messages[["rank_deficient"]])
    rec$dependency <- refit$dependency
    return(rec)
  }

  rec$coefficients <- refit$coefs
  rec$selected <- variable_of(final$units)
  rec$partial <- variable_of(final$partial)
  rec$selected_terms <- final$terms
  n_units <- length(ctx$units)
  all_vars <- vapply(ctx$units, function(u) u$variable, character(1))
  # Full Model has no term counts of its own: every member column of a selected unit counts as a selected term.
  members <- tabulate(ctx$design$member_unit, nbins = n_units)
  total <- if (is.null(final$term_total)) members else as.integer(final$term_total)
  chosen <- if (is.null(final$term_selected)) members * (seq_len(n_units) %in% final$units) else as.integer(final$term_selected)
  rec$n_encoded_terms <- stats::setNames(total, all_vars)
  rec$n_selected_terms <- stats::setNames(chosen, all_vars)
  rec$n_vars <- length(final$units)

  codes <- character(0)
  oof <- rep(NA_real_, length(folds))
  separation <- refit$separation
  date_aliased <- refit$date_aliased
  for (k in seq_along(fold_runs)) {
    r <- fold_runs[[k]][[id]]
    if (r$status != "failed" && is.null(r$refit$error)) {
      oof[folds == k] <- r$refit$pred
      separation <- separation || isTRUE(r$refit$separation)
      date_aliased <- date_aliased || isTRUE(r$refit$date_aliased)
    }
  }
  rec$n_cv_folds_completed <- sum(vapply(seq_along(fold_runs), function(k) !anyNA(oof[folds == k]), logical(1)))
  rec$oof_pred <- oof
  rec$test_pred <- refit$pred
  if (date_aliased) codes <- c(codes, "date_terms_aliased")
  if (separation) codes <- c(codes, "separation")
  metric <- if (ctx$regression_type == "linear") vs_rmse else vs_log_loss
  secondary <- if (ctx$regression_type == "linear") vs_r_squared else vs_auc
  r2_undefined <- FALSE
  if (anyNA(oof)) {
    codes <- c(codes, "cv_incomplete")
  } else {
    rec$fold_metric <- vapply(sort(unique(folds)), function(k) metric(train_y[folds == k], oof[folds == k]), numeric(1))
    rec$cv_primary <- mean(rec$fold_metric)
    rec$cv_se <- stats::sd(rec$fold_metric) / sqrt(length(rec$fold_metric))
    rec$cv_secondary <- secondary(train_y, oof)
    r2_undefined <- ctx$regression_type == "linear" && is.na(rec$cv_secondary)
  }
  if (anyNA(refit$pred)) {
    codes <- c(codes, "test_unavailable")
  } else {
    rec$test_primary <- metric(test_y, refit$pred)
    rec$test_secondary <- secondary(test_y, refit$pred)
    r2_undefined <- r2_undefined || (ctx$regression_type == "linear" && is.na(rec$test_secondary))
  }
  if (r2_undefined) codes <- c(codes, "r2_undefined")
  if (length(codes) > 0) {
    statuses <- unname(VS_REASON_STATUS[codes])
    rec$status <- names(VS_STATUS_LABELS)[min(match(statuses, names(VS_STATUS_LABELS)))]
    rec$reason_code <- paste(codes, collapse = ";")
    rec$reason <- paste(unname(vs_reason_messages[codes]), collapse = " ")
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
#' @param type "summary", "model_comparison", "complexity_error", "selection_matrix", "analysis_conditions",
#'   "candidates", or the P0b types (tam#41636 sections 6 and 7) "step_history", "selection_process",
#'   "regularization_path", "lambda_metrics", "lambda_table", "refit_coefficients" and "coefficient_table".
#' @export
tidy.variable_selection_exploratory <- function(x, type = "summary", ...) {
  switch(type,
         summary = vs_tidy_summary(x),
         model_comparison = vs_tidy_model_comparison(x),
         complexity_error = vs_tidy_complexity_error(x),
         selection_matrix = vs_tidy_selection_matrix(x),
         analysis_conditions = vs_tidy_analysis_conditions(x),
         candidates = vs_tidy_candidates(x),
         step_history = vs_tidy_step_history(x),
         selection_process = vs_tidy_selection_process(x),
         regularization_path = vs_tidy_regularization_path(x),
         lambda_metrics = vs_tidy_lambda_metrics(x),
         lambda_table = vs_tidy_lambda_table(x),
         refit_coefficients = vs_tidy_refit_coefficients(x),
         coefficient_table = vs_tidy_coefficient_table(x),
         stop(paste0("Unknown type: ", type)))
}

vs_label_of <- function(x, id) if (is.na(id)) NA_character_ else unname(VS_CANDIDATE_LABELS[id])

vs_list_text <- function(values) if (length(values) == 0) "None" else paste(values, collapse = ", ")

# Number of candidates whose outer CV primary metric was fully evaluated (the ones the ranking can use).
vs_n_evaluated <- function(x) {
  sum(vapply(x$candidates, function(c) c$status != "failed" && !is.na(c$cv_primary), logical(1)))
}

vs_recommendation_text <- function(best, simpler) {
  dplyr::case_when(best & simpler ~ "Best Prediction, Simpler", best ~ "Best Prediction", simpler ~ "Simpler",
                   TRUE ~ NA_character_)
}

vs_tidy_summary <- function(x) {
  n_requested <- length(x$meta$candidates_requested)
  n_eligible <- length(x$meta$candidates)
  n_attempted <- length(x$candidates)
  n_evaluated <- vs_n_evaluated(x)
  metric <- c("Regression Type", "Target Variable")
  value <- c(if (x$meta$regression_type == "linear") "Linear Regression" else "Logistic Regression", x$meta$target)
  if (x$meta$regression_type == "logistic") {
    metric <- c(metric, "Positive Class")
    value <- c(value, x$meta$positive_class)
  }
  metric <- c(metric, "Number of Candidate Variables")
  value <- c(value, n_requested)
  if (n_eligible < n_requested) {
    metric <- c(metric, "Eligible Candidate Variables")
    value <- c(value, n_eligible)
  }
  metric <- c(metric, "Number of Models Compared", "Number of Observations", "Training Observations",
              "Test Observations", "Always Include", "Best Prediction Model", "Simpler Model")
  value <- c(value,
             if (n_evaluated == n_attempted) n_attempted else
               paste0(n_evaluated, " successfully evaluated / ", n_attempted, " attempted"),
             x$data_audit$n_after_sample, length(x$split$train_ids), length(x$split$test_ids),
             vs_list_text(x$meta$always_include), vs_label_of(x, x$recommendation$best_id),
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

# One row per candidate in display order. Metrics are unrounded: display rounding is the viz layer's
# (tam#41636 section 1.2), so sorting and the recommendation agree with what R ranked.
vs_tidy_model_comparison <- function(x) {
  cs <- unname(x$candidates)
  num <- function(f) vapply(cs, f, numeric(1))
  chr <- function(f) vapply(cs, f, character(1))
  ids <- chr(function(c) c$id)
  best <- ids %in% x$recommendation$best_id
  simpler <- ids %in% x$recommendation$simpler_id
  status <- chr(function(c) c$status)
  n_vars <- vapply(cs, function(c) as.integer(c$n_vars), integer(1))
  cannot <- dplyr::case_when(status == "failed" ~ "failed", n_vars == 0 ~ "no_variables", TRUE ~ NA_character_)
  ret <- tibble::tibble(candidate = ids, Model = chr(function(c) c$label), family = unname(VS_CANDIDATE_FAMILIES[ids]),
                        Variables = n_vars,
                        m1 = num(function(c) c$cv_primary), m2 = num(function(c) c$cv_secondary),
                        m3 = num(function(c) c$test_primary), m4 = num(function(c) c$test_secondary),
                        Recommendation = vs_recommendation_text(best, simpler),
                        status_code = status, Status = unname(VS_STATUS_LABELS[status]),
                        `Status Detail` = chr(function(c) c$reason), status_detail_code = chr(function(c) c$reason_code),
                        dependency = chr(function(c) c$dependency),
                        Best = best, Simpler = simpler, cv_se = num(function(c) c$cv_se),
                        n_cv_folds_completed = vapply(cs, function(c) as.integer(c$n_cv_folds_completed), integer(1)),
                        n_cv_folds_expected = vapply(cs, function(c) as.integer(c$n_cv_folds_expected), integer(1)),
                        can_create_model = is.na(cannot), cannot_create_reason = cannot)
  colnames(ret)[5:8] <- vs_metric_names(x)
  ret
}

# Long data for the Model Complexity vs. Prediction Error scatter (CV and Test panels). Failed candidates
# and missing values are left out. Unrounded, since it is chart data.
vs_tidy_complexity_error <- function(x) {
  rows <- lapply(x$candidates, function(c) {
    best <- c$id %in% x$recommendation$best_id
    simpler <- c$id %in% x$recommendation$simpler_id
    tibble::tibble(candidate = c$id, Model = c$label, short_label = unname(VS_CANDIDATE_SHORT_LABELS[c$id]),
                   family = unname(VS_CANDIDATE_FAMILIES[c$id]), Variables = as.integer(c$n_vars),
                   evaluation = c("cv", "test"), Data = c("Cross Validation (Fold Mean)", "Test Data"),
                   Error = c(c$cv_primary, c$test_primary), cv_se = c(c$cv_se, NA_real_),
                   status_code = c$status, Status = unname(VS_STATUS_LABELS[c$status]),
                   Best = best, Simpler = simpler, Recommendation = vs_recommendation_text(best, simpler))
  })
  ret <- dplyr::bind_rows(rows)
  ret[ret$status_code != "failed" & !is.na(ret$Error), , drop = FALSE]
}

# Selection state of every requested variable for every candidate (tam#41636 section 2.4), in the order the
# variables were requested. Variables removed by preprocessing are unavailable for every candidate.
vs_variable_states <- function(x, candidates) {
  vars <- x$meta$candidates_requested
  dropped_all_na <- x$data_audit$dropped_all_na
  dropped_single <- x$data_audit$dropped_single_value
  removed <- vars %in% c(dropped_all_na, dropped_single)
  fixed <- vars %in% x$meta$always_include
  lapply(candidates, function(c) {
    eligible <- !removed & c$status != "failed"
    n_total <- n_sel <- rep(NA_integer_, length(vars))
    if (c$status != "failed") {
      n_total[eligible] <- unname(c$n_encoded_terms[vars[eligible]])
      n_sel[eligible] <- unname(c$n_selected_terms[vars[eligible]])
    }
    state <- dplyr::case_when(!eligible ~ "unavailable", fixed ~ "fixed", vars %in% c$partial ~ "partial",
                              vars %in% c$selected ~ "selected", TRUE ~ "not_selected")
    tibble::tibble(variable = vars, original_order = seq_along(vars), selection_state = state,
                   included_in_refit = ifelse(state == "unavailable", NA, state != "not_selected"),
                   n_encoded_terms = n_total, n_selected_terms = n_sel)
  })
}

# Wide Variable Selection Matrix (tam#41636 section 5.1): one row per requested variable, one display column per
# selection candidate (Full Model excluded), Selected In / Valid Candidates, and per candidate the hidden columns
# <id>_state, <id>_terms_selected and <id>_terms_total.
vs_tidy_selection_matrix <- function(x) {
  sel <- Filter(function(c) c$id != "full", x$candidates)
  states <- vs_variable_states(x, sel)
  vars <- x$meta$candidates_requested
  removed_reason <- dplyr::case_when(vars %in% x$data_audit$dropped_all_na ~ "no_valid_values",
                                     vars %in% x$data_audit$dropped_single_value ~ "single_value",
                                     TRUE ~ NA_character_)
  fixed <- vars %in% x$meta$always_include & is.na(removed_reason)
  ret <- tibble::tibble(Variable = vars)
  for (i in seq_along(sel)) {
    st <- states[[i]]
    text <- unname(VS_STATE_LABELS[st$selection_state])
    partial <- st$selection_state == "partial"
    text[partial] <- paste0(text[partial], " (", st$n_selected_terms[partial], "/", st$n_encoded_terms[partial], ")")
    ret[[sel[[i]]$label]] <- text
  }
  valid <- if (length(sel) == 0) rep(0L, length(vars)) else
    as.integer(Reduce(`+`, lapply(states, function(st) st$selection_state != "unavailable")))
  selected_in <- if (length(sel) == 0) rep(0, length(vars)) else
    Reduce(`+`, lapply(states, function(st) as.numeric(st$selection_state %in% c("selected", "partial"))))
  ret[["Selected In"]] <- ifelse(fixed | valid == 0, NA_real_, selected_in)
  ret[["Valid Candidates"]] <- valid
  for (i in seq_along(sel)) {
    st <- states[[i]]
    ret[[paste0(sel[[i]]$id, "_state")]] <- st$selection_state
    ret[[paste0(sel[[i]]$id, "_terms_selected")]] <- st$n_selected_terms
    ret[[paste0(sel[[i]]$id, "_terms_total")]] <- st$n_encoded_terms
  }
  ret$unavailable_reason <- removed_reason
  ret$original_order <- seq_along(vars)
  # Selected In descending (ties in the original order), then fixed rows, then rows with no valid result.
  group <- ifelse(!is.na(removed_reason) | (valid == 0 & !fixed), 3L, ifelse(fixed, 2L, 1L))
  ret[order(group, -ifelse(group == 1L, selected_in, 0), seq_along(vars)), , drop = FALSE]
}

vs_tidy_analysis_conditions <- function(x) {
  s <- x$meta$settings
  a <- x$data_audit
  methods <- unname(VS_METHOD_LABELS[s$methods])
  metric <- c("Target Variable", "Selection Methods", "Ratio for Test Data", "Data Splitting Method",
              "Cross Validation Folds")
  value <- c(x$meta$target, paste(methods, collapse = ", "), sprintf("%.2f", s$test_rate),
             if (s$test_split_type == "stratified") "Stratified by Target Variable" else "Random", s$cv_folds)
  if (any(c("step_aic", "step_bic") %in% s$methods)) {
    metric <- c(metric, "Stepwise Direction")
    value <- c(value, c(forward = "Forward", backward = "Backward", both = "Both")[[s$stepwise_direction]])
  }
  if ("enet" %in% s$methods) {
    metric <- c(metric, "Elastic Net Alpha")
    value <- c(value, sprintf("%.2f", s$enet_alpha))
  }
  metric <- c(metric, "Sample Data")
  value <- c(value, if (is.null(s$max_nrow)) "Off" else "On")
  if (!is.null(s$max_nrow)) {
    metric <- c(metric, "Maximum Number of Sampled Rows")
    value <- c(value, format(s$max_nrow, scientific = FALSE))
  }
  metric <- c(metric, "Max # of Categories for Predictor Vars", "Random Seed",
              "Original Observations", "Rows Excluded Due to Missing or Infinite Target Values",
              "Predictor Columns with No Valid Values", "Rows Excluded Due to Missing or Infinite Predictor Values",
              "Observations Before Sampling", "Observations After Sampling", "Predictor Columns Grouped into Others",
              "Expanded Date Predictors", "Predictor Columns with Only One Unique Value", "Observations Used",
              "Training Observations", "Test Observations")
  value <- c(value, s$predictor_n, if (is.null(x$meta$seed)) "None" else x$meta$seed,
             a$n_original, a$n_target_na_removed, vs_list_text(a$dropped_all_na), a$n_predictor_na_removed,
             a$n_before_sample, if (isTRUE(a$sampled)) a$n_after_sample else "No sampling",
             vs_list_text(a$lumped_columns), vs_list_text(a$expanded_dates), vs_list_text(a$dropped_single_value),
             a$n_after_sample, length(x$split$train_ids), length(x$split$test_ids))
  if (length(x$meta$always_include_dropped) > 0) {
    metric <- c(metric, "Always Include Variables Removed")
    value <- c(value, vs_list_text(x$meta$always_include_dropped))
  }
  metric <- c(metric, "Order of Processing")
  value <- c(value, paste("NA/Inf rows are removed for all candidate variables together, then data is sampled, then categories",
                          "are grouped into Other using all rows, before the training/test split and the CV folds."))
  tibble::tibble(Metric = metric, Value = as.character(value))
}

# Long form (candidate x requested variable) of the selection states of every candidate, Full Model included, so
# that an agent can pass a candidate's variables (included_in_refit) to a new regression analytics.
vs_tidy_candidates <- function(x) {
  states <- vs_variable_states(x, x$candidates)
  rows <- lapply(seq_along(x$candidates), function(i) {
    c <- x$candidates[[i]]
    st <- states[[i]]
    tibble::tibble(candidate = c$id, Model = c$label, variable = st$variable, original_order = st$original_order,
                   selection_state = st$selection_state, included_in_refit = st$included_in_refit,
                   n_encoded_terms = st$n_encoded_terms, n_selected_terms = st$n_selected_terms,
                   status_code = c$status)
  })
  dplyr::bind_rows(rows)
}

# ---- P0b: Selection Process and Coefficients tabs (tam#41636 sections 2.5, 2.6, 6 and 7) ----

VS_TERMINATION_LABELS <- c(no_improvement = "No further improvement", parameter_limit = "Parameter limit reached",
                           initial_fit_failed = "Failed to fit initial model", other_failure = "Other failure")
VS_COEF_STATE_LABELS <- c(estimated = "Estimated", not_selected = "Not Selected", unavailable = "Unavailable")
# The Coefficient Path chart draws this many terms, ranked by |standardized coefficient| at Lambda Min.
VS_COEF_PATH_MAX_TERMS <- 20
# Lambda is formatted in exponent notation below this value (tam#41636 section 6.5 Viz 4: 0.0312, 1.23e-04).
VS_LAMBDA_EXPONENT_BELOW <- 1e-3
VS_GLMNET_CANDIDATE <- c(lasso = "lasso_min", enet = "enet_min")
VS_GLMNET_FAMILY <- c(lasso = "Lasso", enet = "Elastic Net")

# Methods that were run, in the Selection Process order (Stepwise AIC, Stepwise BIC, Lasso, Elastic Net).
vs_methods_run <- function(x) VS_METHODS[VS_METHODS %in% x$meta$settings$methods]

# Lambda as text with 3 significant digits, in exponent notation below VS_LAMBDA_EXPONENT_BELOW, so that a small
# lambda never shows as 0.00 (tam#41636 section 6.5). sprintf, not format(), so that options(scipen) has no effect.
vs_format_lambda <- function(lambda) {
  small <- lambda < VS_LAMBDA_EXPONENT_BELOW
  ret <- ifelse(small, sprintf("%.2e", lambda), sprintf("%.3g", lambda))
  # "%.3g" switches to exponent notation from 1000 (1.5e+04 at 15000, 1e+03 at 1000); a large lambda is shown as a whole number.
  big <- !small & !is.na(lambda) & grepl("e+", ret, fixed = TRUE)
  ret[big] <- sprintf("%.0f", signif(lambda[big], 3))
  ret
}

vs_empty_step_history <- function() {
  tibble::tibble(candidate = character(0), Model = character(0), direction = character(0), step_index = integer(0),
                 operation = character(0), term_label = character(0), variable_name = character(0),
                 n_selected = integer(0), criterion_name = character(0), criterion_value = numeric(0),
                 criterion_delta = numeric(0), is_final = logical(0))
}

# Accepted Stepwise moves on the full training rows, one block per Stepwise candidate in display order, steps
# ascending (tam#41636 section 2.5 step_history). criterion_value is the engine's criterion, which is extractAIC():
# n * log(RSS / n) + k * rank for lm, deviance + k * rank for logistic glm. A failed search has no rows.
vs_tidy_step_history <- function(x) {
  rows <- lapply(intersect(c("step_aic", "step_bic"), names(x$candidates)), function(id) {
    h <- x$candidates[[id]]$history
    if (is.null(h) || nrow(h) == 0) return(NULL)
    tibble::tibble(candidate = id, Model = unname(VS_CANDIDATE_LABELS[id]), direction = x$meta$settings$stepwise_direction,
                   step_index = as.integer(h$step), operation = h$operation, term_label = h$term,
                   variable_name = h$variable, n_selected = as.integer(h$n_vars),
                   criterion_name = if (id == "step_aic") "AIC" else "BIC", criterion_value = h$criterion,
                   criterion_delta = c(NA_real_, diff(h$criterion)), is_final = seq_len(nrow(h)) == nrow(h))
  })
  dplyr::bind_rows(c(list(vs_empty_step_history()), rows))
}

# Column of the Lambda Min (or 1-SE) on the path: the CV picks a lambda of the fit's own grid.
vs_lambda_pos <- function(path, lambda) which.min(abs(path$lambda - lambda))

# One row per selection method that was run: whether the selection on the full training rows succeeded, why
# Stepwise stopped, and the Lasso / Elastic Net lambdas and path size the report text needs.
vs_tidy_selection_process <- function(x) {
  rows <- lapply(vs_methods_run(x), function(method) {
    stepwise <- method %in% c("step_aic", "step_bic")
    rec <- x$candidates[[if (stepwise) method else VS_GLMNET_CANDIDATE[[method]]]]
    ok <- rec$selection_status != "failed"
    reason_code <- rec$selection_reason_code
    reason <- rec$selection_reason
    termination <- NA_character_
    if (stepwise) {
      termination <- if (ok) rec$termination else if (identical(reason_code, "not_estimable")) "initial_fit_failed" else "other_failure"
    }
    path <- rec$path
    if (!stepwise && ok && is.null(path)) {
      reason_code <- "no_free_variables"
      reason <- "Every candidate variable is in Always Include, so no coefficient is regularized."
    }
    n_terms <- if (is.null(path)) NA_integer_ else nrow(path$beta)
    tibble::tibble(method = method, Method = unname(VS_METHOD_LABELS[method]), status = if (ok) "ok" else "failed",
                   reason_code = reason_code, reason = reason, termination_code = termination,
                   Termination = if (is.na(termination)) NA_character_ else unname(VS_TERMINATION_LABELS[termination]),
                   direction = if (stepwise) x$meta$settings$stepwise_direction else NA_character_,
                   alpha = if (stepwise) NA_real_ else if (method == "lasso") 1 else x$meta$settings$enet_alpha,
                   n_steps = if (stepwise && ok && !is.null(rec$history)) nrow(rec$history) - 1L else NA_integer_,
                   lambda_min = if (is.null(path)) NA_real_ else path$lambda_min,
                   lambda_1se = if (is.null(path)) NA_real_ else path$lambda_1se,
                   log_lambda_min = if (is.null(path)) NA_real_ else log(path$lambda_min),
                   log_lambda_1se = if (is.null(path)) NA_real_ else log(path$lambda_1se),
                   n_path_terms = n_terms, n_path_terms_shown = as.integer(min(n_terms, VS_COEF_PATH_MAX_TERMS)),
                   coef_path_truncated = n_terms > VS_COEF_PATH_MAX_TERMS)
  })
  dplyr::bind_rows(rows)
}

# Labels of coefficient terms given by member column and category level (NA for a numeric member):
# variable_name / variable_id (position among the requested candidate variables), term_id (unique display name,
# "variable: level" for a category level), term_label (the level for a plain category, otherwise term_id) and
# is_fixed. A Date part is named by its derived column name, as the Stepwise history names it.
vs_term_labels <- function(x, member, level) {
  member_var <- rep(x$units$variable, lengths(x$units$members))
  member_date <- rep(x$units$date_unit, lengths(x$units$members))
  pos <- match(member, unlist(x$units$members))
  variable <- member_var[pos]
  date_unit <- member_date[pos]
  derived <- names(x$derived_names)[match(member, x$derived_names)]
  base <- ifelse(date_unit, dplyr::coalesce(derived, member), variable)
  term_id <- ifelse(is.na(level), base, paste0(base, ": ", level))
  tibble::tibble(variable_id = match(variable, x$meta$candidates_requested), variable_name = variable,
                 term_id = term_id, term_label = ifelse(!is.na(level) & !date_unit, level, term_id),
                 level_label = level, is_fixed = variable %in% x$meta$always_include)
}

# Factor converting an original-scale coefficient to the standardized one, as the standardized coefficient of
# build_lm (estimate * SD(x) / SD(y)) over the full training rows. A category level keeps its 0/1 indicator
# unscaled (a comparison with the reference level, in SD(y) units), and a logistic target is not scaled. NA where
# an SD is 0 or undefined.
vs_std_scales <- function(x, member, level) {
  train <- x$data[x$split$train_ids, , drop = FALSE]
  sd_y <- if (x$meta$regression_type == "linear") stats::sd(x$actual$train_y) else 1
  members <- unique(member[is.na(level)])
  sd_member <- stats::setNames(vapply(members, function(m) stats::sd(train[[m]]), numeric(1)), members)
  sd_x <- ifelse(is.na(level), unname(sd_member[member]), 1)
  ret <- sd_x / sd_y
  ret[is.na(ret) | sd_x == 0 | sd_y == 0] <- NA_real_
  ret
}

vs_empty_lambda_metrics <- function() {
  tibble::tibble(method = character(0), family = character(0), alpha = numeric(0), lambda = numeric(0),
                 log_lambda = numeric(0), internal_cv_mean = numeric(0), internal_cv_se = numeric(0),
                 internal_cv_low = numeric(0), internal_cv_high = numeric(0), n_selected_variables = integer(0),
                 is_lambda_min = logical(0), is_lambda_1se = logical(0), log_lambda_min = numeric(0),
                 log_lambda_1se = numeric(0), cv_1se_threshold = numeric(0))
}

vs_empty_regularization_path <- function() {
  tibble::tibble(method = character(0), family = character(0), alpha = numeric(0), lambda = numeric(0),
                 log_lambda = numeric(0), term_index = integer(0), term_id = character(0), term_label = character(0),
                 variable_id = integer(0), variable_name = character(0), level_label = character(0),
                 standardized_coef = numeric(0), raw_coef = numeric(0), is_fixed = logical(0), path_rank = integer(0),
                 is_shown = logical(0), log_lambda_min = numeric(0), log_lambda_1se = numeric(0))
}

# The Lasso / Elastic Net path on the full training rows of each glmnet method that produced one.
vs_glmnet_paths <- function(x) {
  methods <- intersect(vs_methods_run(x), c("lasso", "enet"))
  paths <- lapply(methods, function(m) x$candidates[[VS_GLMNET_CANDIDATE[[m]]]]$path)
  names(paths) <- methods
  Filter(Negate(is.null), paths)
}

# Internal CV error and selected variable count per lambda (tam#41636 section 2.5 lambda_metrics), log(lambda)
# ascending. The count is over every coefficient of the path, in original variables, fixed ones included.
vs_tidy_lambda_metrics <- function(x) {
  paths <- vs_glmnet_paths(x)
  rows <- lapply(names(paths), function(method) {
    p <- paths[[method]]
    o <- order(p$lambda)
    i_min <- vs_lambda_pos(p, p$lambda_min)
    tibble::tibble(method = method, family = unname(VS_GLMNET_FAMILY[method]), alpha = p$alpha, lambda = p$lambda[o],
                   log_lambda = log(p$lambda[o]), internal_cv_mean = p$cvm[o], internal_cv_se = p$cvsd[o],
                   internal_cv_low = p$cvm[o] - p$cvsd[o], internal_cv_high = p$cvm[o] + p$cvsd[o],
                   n_selected_variables = p$n_vars[o], is_lambda_min = o == i_min,
                   is_lambda_1se = o == vs_lambda_pos(p, p$lambda_1se), log_lambda_min = log(p$lambda_min),
                   log_lambda_1se = log(p$lambda_1se), cv_1se_threshold = p$cvm[i_min] + p$cvsd[i_min])
  })
  dplyr::bind_rows(c(list(vs_empty_lambda_metrics()), rows))
}

# The full regularization path, term x lambda, without the intercept (tam#41636 section 2.5 regularization_path).
# path_rank orders the terms by |standardized coefficient| at Lambda Min (ties: original column, then term order);
# is_shown marks the top VS_COEF_PATH_MAX_TERMS the chart draws. Rows: method, path_rank, log(lambda) ascending.
vs_tidy_regularization_path <- function(x) {
  paths <- vs_glmnet_paths(x)
  rows <- lapply(names(paths), function(method) {
    p <- paths[[method]]
    labels <- vs_term_labels(x, p$col_member, p$col_level)
    scale <- vs_std_scales(x, p$col_member, p$col_level)
    std <- p$beta * scale
    at_min <- std[, vs_lambda_pos(p, p$lambda_min)]
    by_rank <- order(-abs(at_min), seq_along(at_min))
    rank <- integer(length(at_min))
    rank[by_rank] <- seq_along(by_rank)
    o <- order(p$lambda)
    n_lambda <- length(o)
    term <- rep(by_rank, each = n_lambda)
    lam <- rep(o, times = length(by_rank))
    tibble::tibble(method = method, family = unname(VS_GLMNET_FAMILY[method]), alpha = p$alpha,
                   lambda = p$lambda[lam], log_lambda = log(p$lambda[lam]), term_index = term,
                   term_id = labels$term_id[term], term_label = labels$term_label[term],
                   variable_id = labels$variable_id[term], variable_name = labels$variable_name[term],
                   level_label = labels$level_label[term], standardized_coef = std[cbind(term, lam)],
                   raw_coef = p$beta[cbind(term, lam)], is_fixed = p$col_fixed[term], path_rank = rank[term],
                   is_shown = rank[term] <= VS_COEF_PATH_MAX_TERMS, log_lambda_min = log(p$lambda_min),
                   log_lambda_1se = log(p$lambda_1se))
  })
  dplyr::bind_rows(c(list(vs_empty_regularization_path()), rows))
}

# Lambda Comparison table (tam#41636 section 6.5 Viz 4): Lambda Min and Lambda 1-SE of each glmnet method, both
# rows even when they are the same lambda. Display columns first; the error column is named by regression type.
vs_tidy_lambda_table <- function(x) {
  paths <- vs_glmnet_paths(x)
  error_name <- if (x$meta$regression_type == "linear") "Internal CV MSE" else "Internal CV Deviance"
  rows <- lapply(names(paths), function(method) {
    p <- paths[[method]]
    i <- c(vs_lambda_pos(p, p$lambda_min), vs_lambda_pos(p, p$lambda_1se))
    tibble::tibble(Rule = c("Lambda Min", "Lambda 1-SE"), Lambda = vs_format_lambda(p$lambda[i]),
                   `log(Lambda)` = log(p$lambda[i]), `Selected Variables` = p$n_vars[i], error = p$cvm[i],
                   `Internal CV Standard Error` = p$cvsd[i], method = method,
                   family = unname(VS_GLMNET_FAMILY[method]), rule_code = c("min", "1se"),
                   candidate = paste0(method, c("_min", "_1se")))
  })
  ret <- dplyr::bind_rows(c(list(tibble::tibble(Rule = character(0), Lambda = character(0), `log(Lambda)` = numeric(0),
                                                `Selected Variables` = integer(0), error = numeric(0),
                                                `Internal CV Standard Error` = numeric(0), method = character(0),
                                                family = character(0), rule_code = character(0),
                                                candidate = character(0))), rows))
  colnames(ret)[colnames(ret) == "error"] <- error_name
  ret
}

# Coefficient terms of the full training rows: every member column of every variable in order, one term for a
# numeric member and one per non-reference level of a category, with the levels the refits see (droplevels).
vs_training_terms <- function(x) {
  train <- x$data[x$split$train_ids, , drop = FALSE]
  rows <- lapply(unlist(x$units$members), function(m) {
    v <- train[[m]]
    if (is.factor(v)) v <- droplevels(v)
    levels <- vs_member_levels(v)
    if (is.null(levels)) return(tibble::tibble(member = m, level = NA_character_, reference_level = NA_character_))
    tibble::tibble(member = rep(m, length(levels) - 1), level = levels[-1], reference_level = rep(levels[1], length(levels) - 1))
  })
  dplyr::bind_rows(c(list(tibble::tibble(member = character(0), level = character(0), reference_level = character(0))), rows))
}

# Refit coefficients of every candidate x every term (tam#41636 section 2.6 refit_coefficients). Not Selected and
# Unavailable terms have NA values; a failed candidate is Unavailable throughout. reason_code says why a value is
# NA: candidate_failed, na_coefficient, non_finite, or odds_ratio_non_finite (the coefficient is estimated but its
# exponent overflows). Rows: terms by the largest
# |standardized coefficient| over the candidates (ties and all-NA terms in term order), candidates in display
# order within a term (coef_rank, display_order).
vs_tidy_refit_coefficients <- function(x) {
  terms <- vs_training_terms(x)
  labels <- vs_term_labels(x, terms$member, terms$level)
  scale <- vs_std_scales(x, terms$member, terms$level)
  key <- function(member, level) paste0(member, "\001", dplyr::coalesce(level, ""))
  term_key <- key(terms$member, terms$level)
  logistic <- x$meta$regression_type == "logistic"
  cands <- unname(x$candidates)
  blocks <- lapply(seq_along(cands), function(k) {
    cand <- cands[[k]]
    raw <- rep(NA_real_, nrow(terms))
    reason <- rep(NA_character_, nrow(terms))
    if (cand$status == "failed") {
      state <- rep("unavailable", nrow(terms))
      reason[] <- "candidate_failed"
    } else {
      selected <- labels$variable_name %in% cand$selected
      est <- cand$coefficients$estimate[match(term_key, key(cand$coefficients$member, cand$coefficients$level))]
      state <- ifelse(selected, "estimated", "not_selected")
      reason[selected & is.na(est)] <- "na_coefficient"
      reason[selected & !is.na(est) & !is.finite(est)] <- "non_finite"
      state[!is.na(reason)] <- "unavailable"
      raw[state == "estimated"] <- est[state == "estimated"]
    }
    odds <- if (logistic) exp(raw) else rep(NA_real_, nrow(terms))
    reason[state == "estimated" & logistic & !is.finite(odds)] <- "odds_ratio_non_finite"
    odds[!is.finite(odds)] <- NA_real_
    tibble::tibble(candidate = cand$id, Model = cand$label, family = unname(VS_CANDIDATE_FAMILIES[cand$id]), display_order = k,
                   variable_id = labels$variable_id, variable_name = labels$variable_name,
                   term_index = seq_len(nrow(terms)), term_id = labels$term_id, term_label = labels$term_label,
                   level_label = labels$level_label, reference_level = terms$reference_level,
                   standardized_coef = raw * scale, raw_coef = raw, odds_ratio = odds, coefficient_state = state,
                   reason_code = reason, is_fixed = labels$is_fixed)
  })
  ret <- dplyr::bind_rows(blocks)
  if (nrow(terms) == 0 || nrow(ret) == 0) {
    ret <- tibble::tibble(candidate = character(0), Model = character(0), family = character(0),
                          display_order = integer(0), variable_id = integer(0), variable_name = character(0),
                          term_index = integer(0), term_id = character(0), term_label = character(0),
                          level_label = character(0), reference_level = character(0), standardized_coef = numeric(0),
                          raw_coef = numeric(0), odds_ratio = numeric(0), coefficient_state = character(0),
                          reason_code = character(0), is_fixed = logical(0))
  }
  by_term <- split(abs(ret$standardized_coef), factor(ret$term_index, levels = seq_len(nrow(terms))))
  max_abs <- vapply(by_term, function(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE), numeric(1))
  by_rank <- order(-max_abs, seq_len(nrow(terms)))
  rank <- integer(nrow(terms))
  rank[by_rank] <- seq_along(by_rank)
  ret$coef_rank <- rank[ret$term_index]
  ret <- ret[order(ret$coef_rank, ret$display_order), , drop = FALSE]
  ret[, c("candidate", "Model", "family", "display_order", "variable_id", "variable_name", "term_index", "term_id",
          "term_label", "level_label", "reference_level", "coef_rank", "standardized_coef", "raw_coef", "odds_ratio",
          "coefficient_state", "reason_code", "is_fixed")]
}

# Coefficient detail table (tam#41636 section 7.1 Viz 2): display columns in the spec order, Odds Ratio for
# logistic regression only, then the code columns. Same rows and order as refit_coefficients.
vs_tidy_coefficient_table <- function(x) {
  rc <- vs_tidy_refit_coefficients(x)
  ret <- tibble::tibble(Variable = rc$variable_name, `Term / Level` = rc$term_label, `Reference Level` = rc$reference_level,
                        Model = rc$Model, `Standardized Coefficient` = rc$standardized_coef, Coefficient = rc$raw_coef,
                        `Odds Ratio` = rc$odds_ratio, Status = unname(VS_COEF_STATE_LABELS[rc$coefficient_state]),
                        candidate = rc$candidate, term_id = rc$term_id, coefficient_state = rc$coefficient_state,
                        reason_code = rc$reason_code, is_fixed = rc$is_fixed, coef_rank = rc$coef_rank)
  if (x$meta$regression_type != "logistic") ret$`Odds Ratio` <- NULL
  ret
}
