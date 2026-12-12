# how to run this test:
# devtools::test(filter="variable_selection")
# Spec: tam docs/plans/design/41632_regression_variable_selection.md and
# docs/plans/specs/41632_harness_spec_draft.json (specStatement ids in the test names).

context("exp_variable_selection (tam#41632)")

skip_if_not_installed("glmnet")

vs_linear_data <- function(n = 240, seed = 7) {
  set.seed(seed)
  d <- tibble::tibble(uid = as.numeric(seq_len(n)), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n),
                      n1 = rnorm(n), n2 = rnorm(n), n3 = rnorm(n),
                      grp = sample(c("a", "b", "c", "d"), n, replace = TRUE))
  d$y <- 3 * d$x1 + 2 * d$x2 + 1.5 * (d$grp == "b") + rnorm(n)
  d
}

vs_logistic_data <- function(n = 300, seed = 11) {
  set.seed(seed)
  d <- tibble::tibble(x1 = rnorm(n), x2 = rnorm(n), n1 = rnorm(n), n2 = rnorm(n),
                      grp = sample(c("a", "b", "c"), n, replace = TRUE))
  d$churn <- runif(n) < plogis(-0.5 + 2 * d$x1 - 1.5 * d$x2 + 0.8 * (d$grp == "c"))
  d
}

vs_model <- function(res) res$model[[1]]
vs_cand <- function(m, id) m$candidates[[id]]
vs_ids <- function(m) unname(vapply(m$candidates, function(c) c$id, character(1)))
vs_ok <- function(m) Filter(function(c) c$status != "failed", m$candidates)

# Members (columns of m$data) of a set of original variable names.
vs_members <- function(m, vars) {
  unlist(m$units$members[match(vars, m$units$variable)], use.names = FALSE)
}

# Plain lm/glm on the stored data. No engine helper is used.
vs_plain_refit_predict <- function(m, vars, train_rows, pred_rows) {
  target <- m$meta$target_col
  cols <- vs_members(m, vars)
  rhs <- if (length(cols) == 0) "1" else paste0("`", cols, "`", collapse = " + ")
  fml <- stats::as.formula(paste0("`", target, "` ~ ", rhs))
  train <- m$data[train_rows, , drop = FALSE]
  fit <- if (m$meta$regression_type == "linear") {
    stats::lm(fml, data = train)
  } else {
    suppressWarnings(stats::glm(fml, data = train, family = stats::binomial()))
  }
  unname(suppressWarnings(stats::predict(fit, m$data[pred_rows, , drop = FALSE], type = "response")))
}

vs_rmse <- function(a, p) sqrt(mean((a - p)^2))
vs_logloss <- function(a, p) {
  p <- pmin(pmax(p, .Machine$double.eps), 1 - .Machine$double.eps)
  -mean(a * log(p) + (1 - a) * log(1 - p))
}

lin_df <- vs_linear_data()
lin_df$n1[c(5, 9)] <- NA # NA in a noise column nobody should select.
lin_res <- exp_variable_selection(lin_df, y, x1, x2, x3, n1, n2, n3, grp, always_include = "x3")
lin <- vs_model(lin_res)

log_df <- vs_logistic_data()
log_res <- exp_variable_selection(log_df, churn, x1, x2, n1, n2, grp, regression_type = "logistic",
                                  methods = c("step_aic", "step_bic", "lasso", "enet"))
logm <- vs_model(log_res)

test_that("returns a one-row model data frame usable with tidy_rowwise", {
  expect_equal(nrow(lin_res), 1)
  expect_true("variable_selection_exploratory" %in% class(lin))
  for (type in c("summary", "model_comparison", "selection_matrix", "analysis_conditions", "candidates", "complexity_error")) {
    out <- lin_res %>% tidy_rowwise(model, type = type)
    expect_true(nrow(out) > 0, info = type)
  }
})

test_that("CAND-1: default methods give 6 candidates; all methods give 7", {
  expect_equal(vs_ids(lin), c("full", "step_bic", "lasso_min", "lasso_1se", "enet_min", "enet_1se"))
  expect_equal(vs_ids(logm), c("full", "step_aic", "step_bic", "lasso_min", "lasso_1se", "enet_min", "enet_1se"))
})

test_that("CAND-2: always-include is in every final and per-fold set of every non-failed candidate", {
  for (c in vs_ok(lin)) {
    expect_true("x3" %in% c$selected, info = c$id)
    for (k in seq_along(c$fold_selected)) {
      expect_true("x3" %in% c$fold_selected[[k]], info = paste(c$id, k))
    }
  }
})

test_that("CAND-3: selected holds original names; a category column appears once", {
  full <- vs_cand(lin, "full")
  expect_setequal(full$selected, c("x1", "x2", "x3", "n1", "n2", "n3", "grp"))
  expect_equal(full$n_vars, 7)
  for (c in vs_ok(lin)) {
    expect_true(all(c$selected %in% c("x1", "x2", "x3", "n1", "n2", "n3", "grp")), info = c$id)
    expect_equal(anyDuplicated(c$selected), 0)
    expect_true(all(c$partial %in% c$selected))
  }
  # The strong signals are picked by every selection method.
  for (id in c("step_bic", "lasso_min", "enet_min")) {
    expect_true(all(c("x1", "x2", "grp") %in% vs_cand(lin, id)$selected), info = id)
  }
})

test_that("CAND-4: Forward starts from the always-include set (intercept-only without it)", {
  h <- vs_cand(lin, "step_bic")$history
  expect_equal(h$n_vars[h$step == 0], 1)
  h2 <- vs_cand(logm, "step_bic")$history
  expect_equal(h2$n_vars[h2$step == 0], 0)
  expect_equal(h2$operation[h2$step == 0], "initial")
  expect_equal(vs_cand(logm, "step_bic")$termination, "no_improvement")
})

test_that("stepwise matches stats::step on single-column units, for every fold and the final fit", {
  d <- vs_linear_data(n = 160, seed = 3)
  d$grp <- NULL
  for (direction in c("forward", "backward", "both")) {
    for (type in c("linear", "logistic")) {
      if (type == "logistic") {
        d$t <- d$y > 0
        res <- exp_variable_selection(d, t, x1, x2, x3, n1, n2, n3, regression_type = "logistic",
                                      methods = c("step_aic", "step_bic"), stepwise_direction = direction)
      } else {
        res <- exp_variable_selection(d, y, x1, x2, x3, n1, n2, n3,
                                      methods = c("step_aic", "step_bic"), stepwise_direction = direction)
      }
      m <- vs_model(res)
      target <- m$meta$target_col
      all_cols <- vs_members(m, m$units$variable)
      upper <- stats::as.formula(paste0("~ ", paste0("`", all_cols, "`", collapse = " + ")))
      run_step <- function(rows, k) {
        train <- m$data[rows, , drop = FALSE]
        start_rhs <- if (direction == "forward") "1" else paste0("`", all_cols, "`", collapse = " + ")
        fml <- stats::as.formula(paste0("`", target, "` ~ ", start_rhs))
        fit <- if (type == "linear") stats::lm(fml, data = train) else
          suppressWarnings(stats::glm(fml, data = train, family = stats::binomial()))
        s <- suppressWarnings(stats::step(fit, scope = list(lower = ~ 1, upper = upper), direction = direction, k = k, trace = 0))
        labels <- gsub("`", "", attr(stats::terms(s), "term.labels"))
        m$units$variable[match(labels, m$units$members)]
      }
      rowsets <- c(lapply(seq_len(m$meta$settings$cv_folds), function(k) m$split$train_ids[m$split$fold_of_train_row != k]),
                   list(m$split$train_ids))
      for (id in c("step_aic", "step_bic")) {
        c <- vs_cand(m, id)
        sets <- c(c$fold_selected, list(c$selected))
        for (i in seq_along(rowsets)) {
          n <- length(rowsets[[i]])
          expected <- run_step(rowsets[[i]], if (id == "step_aic") 2 else log(n))
          expect_setequal(sets[[i]], expected)
        }
      }
    }
  }
})

test_that("CAND-5: more parameters than rows: Backward/Both fail with Forward advice, others still reported", {
  set.seed(5)
  n <- 50
  x <- as.data.frame(replicate(60, rnorm(n)))
  names(x) <- sprintf("v%02d", 1:60)
  x$y <- 2 * x$v01 + 1.5 * x$v02 + rnorm(n)
  for (direction in c("backward", "both")) {
    res <- exp_variable_selection(x, y, dplyr::starts_with("v"), stepwise_direction = direction, test_rate = 0.2)
    m <- vs_model(res)
    expect_equal(vs_cand(m, "step_bic")$status, "failed")
    expect_match(vs_cand(m, "step_bic")$reason, "Forward")
    expect_equal(vs_cand(m, "full")$status, "failed")
    expect_true(vs_cand(m, "lasso_min")$status != "failed")
  }
})

test_that("CAND-5: Backward/Both fail above 50 candidate variables with advice to use Forward", {
  set.seed(6)
  x <- as.data.frame(replicate(51, rnorm(300)))
  names(x) <- sprintf("v%02d", 1:51)
  x$y <- x$v01 + rnorm(300)
  res <- exp_variable_selection(x, y, dplyr::starts_with("v"), methods = "step_bic", stepwise_direction = "backward")
  c <- vs_cand(vs_model(res), "step_bic")
  expect_equal(c$status, "failed")
  expect_match(c$reason, "50")
  expect_match(c$reason, "Forward")
  expect_equal(vs_cand(vs_model(res), "full")$status, "ok")
})

test_that("CAND-5: Forward stops at half the training rows with reason parameter_limit", {
  set.seed(8)
  n <- 80
  x <- as.data.frame(replicate(45, rnorm(n)))
  names(x) <- sprintf("v%02d", 1:45)
  x$y <- rowSums(x[, 1:40]) + rnorm(n, sd = 0.01)
  res <- exp_variable_selection(x, y, dplyr::starts_with("v"), methods = c("step_aic", "lasso"), test_rate = 0.25)
  m <- vs_model(res)
  c <- vs_cand(m, "step_aic")
  expect_equal(c$termination, "parameter_limit")
  n_train <- length(m$split$train_ids)
  expect_true(1 + c$n_vars <= floor(n_train / 2))
  expect_true(vs_cand(m, "lasso_min")$status != "failed")
})

test_that("SPLIT-1: one split and one fold vector, shared by every candidate; test rows never in a fold", {
  s <- lin$split
  expect_length(intersect(s$train_ids, s$test_ids), 0)
  expect_setequal(c(s$train_ids, s$test_ids), seq_len(nrow(lin$data)))
  expect_length(s$fold_of_train_row, length(s$train_ids))
  expect_setequal(unique(s$fold_of_train_row), 1:5)
  for (c in vs_ok(lin)) {
    expect_length(c$oof_pred, length(s$train_ids))
    expect_length(c$test_pred, length(s$test_ids))
  }
  # Logistic outer folds are stratified by the target.
  y <- logm$actual$train_y
  share <- tapply(y, logm$split$fold_of_train_row, mean)
  expect_true(max(share) - min(share) < 0.05)
})

test_that("SPLIT-2: a row with NA in any numeric candidate is absent for every candidate", {
  expect_equal(nrow(lin$data), nrow(lin_df) - 2)
  expect_equal(length(lin$row_id), nrow(lin$data))
  expect_false(any(c(5, 9) %in% lin$row_id))
  expect_equal(lin$data[[vs_members(lin, "x1")]], lin_df$x1[lin$row_id])
  expect_equal(lin$data_audit$n_predictor_na_removed, 2)
  expect_false("n1" %in% vs_cand(lin, "step_bic")$selected)
})

test_that("MET-1: cv_primary is the mean of per-fold RMSE / Log Loss from oof_pred and folds", {
  for (m in list(lin, logm)) {
    f <- m$split$fold_of_train_row
    a <- m$actual$train_y
    metric <- if (m$meta$regression_type == "linear") vs_rmse else vs_logloss
    for (c in vs_ok(m)) {
      if (is.na(c$cv_primary)) next
      per_fold <- vapply(sort(unique(f)), function(k) metric(a[f == k], c$oof_pred[f == k]), numeric(1))
      expect_equal(c$fold_metric, per_fold, info = c$id)
      expect_equal(c$cv_primary, mean(per_fold), info = c$id)
      expect_equal(c$cv_se, sd(per_fold) / sqrt(length(per_fold)), info = c$id)
      expect_equal(c$test_primary, metric(m$actual$test_y, c$test_pred), info = c$id)
    }
  }
})

test_that("MET-2: R2 is 1 - SSE/SST with the mean of the scored data; negative allowed; NA for constant actual", {
  for (c in vs_ok(lin)) {
    a <- lin$actual$test_y
    expect_equal(c$test_secondary, 1 - sum((a - c$test_pred)^2) / sum((a - mean(a))^2))
    tr <- lin$actual$train_y
    expect_equal(c$cv_secondary, 1 - sum((tr - c$oof_pred)^2) / sum((tr - mean(tr))^2))
  }
  set.seed(2)
  noise <- as.data.frame(replicate(25, rnorm(60)))
  noise$y <- rnorm(60)
  m <- vs_model(exp_variable_selection(noise, y, dplyr::starts_with("V"), methods = "step_aic"))
  expect_true(vs_cand(m, "full")$cv_secondary < 0)
  expect_true(is.na(exploratory:::vs_r_squared(c(2, 2, 2), c(1, 2, 3))))
  # AUC is computed from the OOF predictions.
  c <- vs_cand(logm, "full")
  expect_equal(c$cv_secondary, auroc(c$oof_pred, logm$actual$train_y == 1))
})

# Independent recomputation of the recommendation rules from the candidate records.
vs_expected_recommendation <- function(m) {
  cs <- m$candidates
  ok <- Filter(function(c) c$status != "failed" && !is.na(c$cv_primary), cs)
  if (length(ok) == 0) return(list(best = NA_character_, simpler = NA_character_))
  pos <- match(vapply(ok, function(c) c$id, ""), vs_ids(m))
  cv <- vapply(ok, function(c) c$cv_primary, 0)
  nv <- vapply(ok, function(c) c$n_vars, 0)
  b <- order(cv, nv, pos)[1]
  thr <- cv[b] + sd(ok[[b]]$fold_metric) / sqrt(length(ok[[b]]$fold_metric))
  within <- which(cv <= thr)
  s <- within[order(nv[within], cv[within], pos[within])[1]]
  list(best = ok[[b]]$id, simpler = ok[[s]]$id)
}

test_that("REC-1 / REC-2: best and simpler follow the rules on unrounded values", {
  for (m in list(lin, logm)) {
    e <- vs_expected_recommendation(m)
    expect_equal(m$recommendation$best_id, e$best)
    expect_equal(m$recommendation$simpler_id, e$simpler)
  }
})

test_that("REC-1: ties go to fewer variables, then display order; all failing gives NA", {
  rec <- function(id, cv, nv, folds = c(1, 1.2, 0.8), status = "ok") {
    list(id = id, status = status, cv_primary = cv, n_vars = nv, fold_metric = folds)
  }
  rank <- exploratory:::vs_recommend
  r <- rank(list(rec("full", 1, 5), rec("step_bic", 1, 3), rec("lasso_min", 1, 3)))
  expect_equal(r$best_id, "step_bic")
  r <- rank(list(rec("full", 1, 5, status = "failed"), rec("step_bic", NA, 3), rec("lasso_min", 2, 3)))
  expect_equal(r$best_id, "lasso_min")
  # SE of best = sd(c(1, 1.2, 0.8)) / sqrt(3) = 0.115. Simpler: fewest variables within 1.115, ties to lower error.
  r <- rank(list(rec("full", 1, 7), rec("step_bic", 1.1, 2), rec("lasso_min", 1.05, 2), rec("lasso_1se", 1.2, 1)))
  expect_equal(r$best_id, "full")
  expect_equal(r$simpler_id, "lasso_min")
  r <- rank(list(rec("full", 1, 7), rec("step_bic", 1.05, 2), rec("lasso_min", 1.05, 2)))
  expect_equal(r$simpler_id, "step_bic")
  r <- rank(list(rec("full", NA, 5, status = "failed"), rec("step_bic", NA, 3, status = "failed")))
  expect_true(is.na(r$best_id))
  expect_true(is.na(r$simpler_id))
})

test_that("identical sets from every method (all always-include): separate rows, exact CV tie, shared predictions", {
  d <- vs_linear_data()
  res <- exp_variable_selection(d, y, x1, x2, always_include = c("x1", "x2"))
  m <- vs_model(res)
  expect_equal(vs_ids(m), c("full", "step_bic", "lasso_min", "lasso_1se", "enet_min", "enet_1se"))
  for (c in m$candidates) {
    expect_equal(c$status, "ok")
    expect_setequal(c$selected, c("x1", "x2"))
    expect_identical(c$oof_pred, vs_cand(m, "full")$oof_pred)
    expect_identical(c$cv_primary, vs_cand(m, "full")$cv_primary)
  }
  expect_equal(m$recommendation$best_id, "full")
  expect_equal(m$recommendation$simpler_id, "full")
  cmp <- res %>% tidy_rowwise(model, type = "model_comparison")
  expect_equal(nrow(cmp), 6)
})

test_that("all candidates failing: recommendation is NA and the summary still renders", {
  set.seed(9)
  x <- as.data.frame(replicate(40, rnorm(40)))
  names(x) <- sprintf("v%02d", 1:40)
  x$y <- rnorm(40)
  res <- exp_variable_selection(x, y, dplyr::starts_with("v"), methods = "step_bic", stepwise_direction = "backward")
  m <- vs_model(res)
  expect_true(all(vapply(m$candidates, function(c) c$status, "") == "failed"))
  expect_true(is.na(m$recommendation$best_id))
  expect_equal(vs_cand(m, "step_bic")$reason_code, "not_estimable")
  expect_match(vs_cand(m, "step_bic")$reason, "Forward")
  s <- res %>% tidy_rowwise(model, type = "summary")
  expect_true("Best Prediction Model" %in% s$Metric)
  expect_true(is.na(s$Value[s$Metric == "Best Prediction Model"]))
  expect_equal(s$Value[s$Metric == "Number of Models Compared"], "0 successfully evaluated / 2 attempted")
  sm <- res %>% tidy_rowwise(model, type = "selection_matrix")
  expect_true(all(sm[["Stepwise (BIC)"]] == "Unavailable"))
  expect_true(all(sm$step_bic_state == "unavailable"))
  expect_true(all(sm[["Valid Candidates"]] == 0))
  expect_true(all(is.na(sm[["Selected In"]])))
})

test_that("intercept-only: a selection with no variable is evaluated as 0 variables", {
  set.seed(12)
  x <- as.data.frame(replicate(8, rnorm(150)))
  x$y <- rnorm(150)
  m <- vs_model(exp_variable_selection(x, y, dplyr::starts_with("V"), methods = "step_bic"))
  c <- vs_cand(m, "step_bic")
  expect_equal(c$status, "ok")
  expect_equal(c$n_vars, 0)
  expect_equal(c$test_pred, rep(mean(m$actual$train_y), length(m$split$test_ids)))
})

test_that("REC-3: permuting the test target changes no best, simpler or selected set", {
  d <- vs_linear_data()
  res1 <- exp_variable_selection(d, y, x1, x2, x3, n1, n2, n3, grp)
  m1 <- vs_model(res1)
  rows <- m1$row_id[m1$split$test_ids]
  expect_equal(m1$data[[vs_members(m1, "x1")]], d$x1[m1$row_id])
  d2 <- d
  set.seed(100)
  d2$y[rows] <- d2$y[rows][sample(length(rows))]
  m2 <- vs_model(exp_variable_selection(d2, y, x1, x2, x3, n1, n2, n3, grp))
  expect_equal(m2$recommendation, m1$recommendation)
  for (id in vs_ids(m1)) {
    expect_equal(vs_cand(m2, id)$selected, vs_cand(m1, id)$selected)
    expect_equal(vs_cand(m2, id)$cv_primary, vs_cand(m1, id)$cv_primary)
  }
})

test_that("COUNT-1: Selected In counts non-failed selection candidates incl. partial, excl. full; fixed rows last", {
  sm <- lin_res %>% tidy_rowwise(model, type = "selection_matrix")
  sel <- Filter(function(c) c$id != "full" && c$status != "failed", lin$candidates)
  for (v in c("x1", "x2", "n1", "n2", "n3", "grp")) {
    row <- sm[sm$Variable == v, ]
    expect_equal(row[["Selected In"]], sum(vapply(sel, function(c) v %in% c$selected, TRUE)), info = v)
    expect_equal(row[["Valid Candidates"]], length(sel))
  }
  expect_true(is.numeric(sm[["Selected In"]]))
  expect_true(is.numeric(sm[["Valid Candidates"]]))
  x3 <- sm[sm$Variable == "x3", ]
  expect_true(is.na(x3[["Selected In"]]))
  expect_equal(x3[["Valid Candidates"]], length(sel))
  expect_true(all(x3[, c("Stepwise (BIC)", "Lasso - Lambda Min")] == "Fixed"))
  expect_true(all(x3[, c("step_bic_state", "lasso_min_state")] == "fixed"))
  expect_false("Full Model" %in% colnames(sm))
  expect_false(any(c("Model Count", "Models Evaluated", "Model Count Label") %in% colnames(sm)))
  expect_equal(sm$Variable[1:3], c("x1", "x2", "grp"))
  # Non-fixed rows by Selected In descending (ties in the original column order), then fixed rows.
  expect_equal(sm$Variable[nrow(sm)], "x3")
  counts <- sm[["Selected In"]][sm$Variable != "x3"]
  expect_equal(counts, sort(counts, decreasing = TRUE))
  # States agree with the candidate records.
  for (c in sel) {
    for (v in setdiff(lin$units$variable, "x3")) {
      expected <- if (v %in% c$partial) "partial" else if (v %in% c$selected) "selected" else "not_selected"
      expect_equal(sm[[paste0(c$id, "_state")]][sm$Variable == v], expected, info = paste(c$id, v))
    }
  }
})

test_that("REPRO-1: same data, parameters and seed give identical split, selections and metrics", {
  again <- vs_model(exp_variable_selection(lin_df, y, x1, x2, x3, n1, n2, n3, grp, always_include = "x3"))
  expect_identical(again$split, lin$split)
  expect_identical(again$candidates, lin$candidates)
  expect_identical(again$recommendation, lin$recommendation)
})

test_that("selection is redone in each outer fold", {
  d <- vs_linear_data(n = 200, seed = 21)
  d$y <- 0.25 * d$x1 + 0.2 * d$x3 + rnorm(200)
  m <- vs_model(exp_variable_selection(d, y, x1, x2, x3, n1, n2, n3, grp, methods = c("step_aic", "lasso")))
  differs <- vapply(vs_ok(m), function(c) {
    length(unique(lapply(c$fold_selected, sort))) > 1
  }, TRUE)
  expect_true(any(differs))
})

test_that("REFIT-1: plain lm/glm on stored sets reproduces oof_pred and test_pred", {
  for (m in list(lin, logm)) {
    s <- m$split
    for (c in vs_ok(m)) {
      for (k in seq_along(c$fold_selected)) {
        held <- s$fold_of_train_row == k
        p <- vs_plain_refit_predict(m, c$fold_selected[[k]], s$train_ids[!held], s$train_ids[held])
        expect_equal(c$oof_pred[held], p, tolerance = 1e-8, info = paste(c$id, k))
      }
      p <- vs_plain_refit_predict(m, c$selected, s$train_ids, s$test_ids)
      expect_equal(c$test_pred, p, tolerance = 1e-8, info = c$id)
    }
  }
})

test_that("partial selection: glmnet keeping only some levels marks the category partial", {
  set.seed(31)
  n <- 400
  d <- tibble::tibble(x1 = rnorm(n), grp = sample(letters[1:6], n, replace = TRUE))
  d$y <- d$x1 + 2.5 * (d$grp == "f") + rnorm(n)
  m <- vs_model(exp_variable_selection(d, y, x1, grp, methods = "lasso"))
  c <- vs_cand(m, "lasso_1se")
  expect_true("grp" %in% c$selected)
  expect_true("grp" %in% c$partial)
  sm <- tidy(m, type = "selection_matrix")
  row <- sm[sm$Variable == "grp", ]
  expect_equal(row$lasso_1se_state, "partial")
  # 6 levels give 5 treatment-coded coefficients; the count is the nonzero ones.
  expect_equal(row$lasso_1se_terms_total, 5)
  expect_true(row$lasso_1se_terms_selected >= 1 && row$lasso_1se_terms_selected < 5)
  expect_equal(row[["Lasso - Lambda 1-SE"]],
               paste0("Partially Selected (", row$lasso_1se_terms_selected, "/5)"))
  # A categorical variable is one term for Stepwise, so it is never partial there.
  m2 <- vs_model(exp_variable_selection(d, y, x1, grp, methods = c("step_aic", "step_bic")))
  for (id in c("step_aic", "step_bic")) expect_length(vs_cand(m2, id)$partial, 0)
})

test_that("Date predictor is one variable: raw Date and predictor_funs list()", {
  set.seed(41)
  n <- 300
  d <- tibble::tibble(x1 = rnorm(n), order_date = as.Date("2024-01-01") + sample(0:729, n, replace = TRUE))
  d$y <- 1.5 * d$x1 + 2 * (as.integer(format(d$order_date, "%m")) == 12) + rnorm(n)
  m <- vs_model(exp_variable_selection(d, y, x1, order_date))
  expect_setequal(m$units$variable, c("x1", "order_date"))
  expect_true(length(m$units$members[[match("order_date", m$units$variable)]]) > 1)
  for (c in vs_ok(m)) {
    expect_true(all(c$selected %in% c("x1", "order_date")), info = c$id)
  }
  # The raw Date parts are aliased among themselves (_abs_time is linear in _year and _day_of_year).
  # Dependence inside one Date column is the exception to the rank-deficiency rule: a ranked Warning.
  full <- vs_cand(m, "full")
  expect_equal(full$status, "warning")
  expect_match(full$reason_code, "date_terms_aliased")
  expect_true("order_date" %in% full$selected)
  expect_false(is.na(full$cv_primary))
  expect_false(is.na(full$test_primary))
  expect_equal(m$recommendation$best_id, vs_expected_recommendation(m)$best)
  expect_true(any(m$units$date_unit))

  res2 <- exp_variable_selection(d, y, x1, order_date,
                                 predictor_funs = list(x1 = "none", list(order_date_y = "year", order_date_m = "monname", order_date_dow = "wday")))
  m2 <- vs_model(res2)
  expect_setequal(m2$units$variable, c("x1", "order_date"))
  expect_equal(length(m2$units$members[[match("order_date", m2$units$variable)]]), 3)
  expect_equal(vs_cand(m2, "full")$n_vars, 2)
  for (c in vs_ok(m2)) {
    expect_true(all(c$selected %in% c("x1", "order_date")), info = c$id)
  }
  expect_equal(vs_cand(m2, "full")$status, "ok")
  cand <- res2 %>% tidy_rowwise(model, type = "candidates")
  expect_true(all(cand$variable %in% c("x1", "order_date")))
})

test_that("stress column name works as target and as predictor", {
  d <- vs_linear_data()
  d[[SPLIT_STRESS_COL]] <- d$x1
  d$x1 <- NULL
  res <- exp_variable_selection(d, y, !!rlang::sym(SPLIT_STRESS_COL), x2, n1, grp, always_include = SPLIT_STRESS_COL)
  m <- vs_model(res)
  for (c in vs_ok(m)) expect_true(SPLIT_STRESS_COL %in% c$selected)
  sm <- res %>% tidy_rowwise(model, type = "selection_matrix")
  expect_true(SPLIT_STRESS_COL %in% sm$Variable)

  d2 <- vs_linear_data()
  d2[[SPLIT_STRESS_COL]] <- d2$y
  d2$y <- NULL
  res2 <- exp_variable_selection(d2, !!rlang::sym(SPLIT_STRESS_COL), x1, x2, n1, grp)
  s <- res2 %>% tidy_rowwise(model, type = "summary")
  expect_equal(s$Value[s$Metric == "Target Variable"], SPLIT_STRESS_COL)
  expect_true(vs_cand(vs_model(res2), "step_bic")$status == "ok")
})

test_that("G-20: a duplicated column makes the refit rank deficient: Failed, NA metrics, out of the ranking", {
  d <- vs_linear_data()
  d$x1_in_cents <- d$x1 * 100
  res <- exp_variable_selection(d, y, x1, x2, x1_in_cents, n1)
  m <- vs_model(res)
  full <- vs_cand(m, "full")
  expect_equal(full$status, "failed")
  expect_equal(full$reason_code, "rank_deficient")
  expect_equal(full$reason, "A standard regression model could not be fitted reliably due to rank deficiency.")
  expect_match(full$dependency, "x1_in_cents")
  expect_match(full$dependency, "of x1$")
  expect_true(is.na(full$cv_primary))
  expect_true(is.na(full$test_primary))
  expect_true(m$recommendation$best_id != "full")
  expect_equal(vs_cand(m, "step_bic")$status, "ok")
  cmp <- res %>% tidy_rowwise(model, type = "model_comparison")
  expect_equal(cmp$status_code[cmp$candidate == "full"], "failed")
  expect_equal(cmp$Status[cmp$candidate == "full"], "Failed")
  expect_true(is.na(cmp[["CV RMSE"]][cmp$candidate == "full"]))
  expect_false(cmp$can_create_model[cmp$candidate == "full"])
  expect_equal(cmp$cannot_create_reason[cmp$candidate == "full"], "failed")
  ce <- res %>% tidy_rowwise(model, type = "complexity_error")
  expect_false("full" %in% ce$candidate)
})

test_that("G-20: a dependency across two different variables is Failed", {
  d <- vs_linear_data()
  d$x12 <- d$x1 + 2 * d$x2
  m <- vs_model(exp_variable_selection(d, y, x1, x2, x12, n1, methods = "lasso"))
  full <- vs_cand(m, "full")
  expect_equal(full$status, "failed")
  expect_equal(full$reason_code, "rank_deficient")
  expect_match(full$dependency, "x12")
  expect_true(is.na(full$cv_primary))
})

test_that("G-20: a rank-deficient refit in one outer fold only makes CV incomplete", {
  d <- vs_linear_data()
  d$spike <- 0
  m0 <- vs_model(exp_variable_selection(d, y, x1, x2, spike, methods = "lasso", always_include = "spike"))
  # spike is nonzero only on the validation rows of fold 1, so it is constant in that fold's training rows.
  fold1_rows <- m0$row_id[m0$split$train_ids[m0$split$fold_of_train_row == 1]]
  d$spike[fold1_rows] <- rnorm(length(fold1_rows))
  m <- vs_model(exp_variable_selection(d, y, x1, x2, spike, methods = "lasso", always_include = "spike"))
  expect_identical(m$split, m0$split)
  full <- vs_cand(m, "full")
  expect_equal(full$status, "cv_incomplete")
  expect_match(full$reason_code, "cv_incomplete")
  expect_equal(full$reason,
               "At least one validation fold could not be evaluated. This candidate is excluded from the recommendation.")
  expect_true(is.na(full$cv_primary))
  expect_false(is.na(full$test_primary))
  expect_equal(full$n_cv_folds_completed, 4)
  expect_equal(full$n_cv_folds_expected, 5)
  expect_true(is.na(m$recommendation$best_id) || m$recommendation$best_id != "full")
})

test_that("a candidate with at least as many parameters as training rows fails", {
  set.seed(3)
  n <- 30
  d <- as.data.frame(matrix(rnorm(n * 40), n))
  d$y <- d$V1 + rnorm(n)
  m <- vs_model(exp_variable_selection(d, y, dplyr::starts_with("V"), test_rate = 0.2))
  full <- vs_cand(m, "full")
  expect_equal(full$status, "failed")
  expect_true(is.na(full$cv_primary))
  expect_true(m$recommendation$best_id != "full")
})

test_that("complete separation is evaluated with a warning and stays in the ranking", {
  set.seed(51)
  n <- 300
  d <- tibble::tibble(v1 = rnorm(n), v2 = rnorm(n), x_sep = rnorm(n))
  d$t <- d$x_sep > 0
  res <- exp_variable_selection(d, t, v1, v2, x_sep, regression_type = "logistic")
  m <- vs_model(res)
  full <- vs_cand(m, "full")
  expect_equal(full$status, "warning")
  expect_match(full$reason_code, "separation")
  expect_false(is.na(full$cv_primary))
  e <- vs_expected_recommendation(m)
  expect_equal(m$recommendation$best_id, e$best)
})

test_that("an unseen category level in a validation fold makes CV incomplete and excludes the candidate", {
  d <- vs_linear_data()
  d$rare <- "common"
  d$rare[1] <- "once"
  d$rare[2:120] <- "other"
  m <- vs_model(exp_variable_selection(d, y, x1, x2, rare, methods = "step_bic", always_include = "rare"))
  where_train <- 1 %in% m$row_id[m$split$train_ids]
  full <- vs_cand(m, "full")
  if (where_train) {
    expect_equal(full$status, "cv_incomplete")
    expect_match(full$reason_code, "cv_incomplete")
    expect_true(is.na(full$cv_primary))
    expect_true(is.na(m$recommendation$best_id))
  } else {
    expect_equal(full$status, "test_unavailable")
    expect_match(full$reason_code, "test_unavailable")
    expect_true(is.na(full$test_primary))
    expect_false(is.na(full$cv_primary))
    expect_equal(m$recommendation$best_id, vs_expected_recommendation(m)$best)
  }
})

test_that("G-24: model_comparison keeps unrounded metrics; display rounding is the viz layer's", {
  cmp <- lin_res %>% tidy_rowwise(model, type = "model_comparison")
  expect_equal(colnames(cmp),
               c("candidate", "Model", "family", "Variables", "CV RMSE", "CV R Squared", "Test RMSE", "Test R Squared",
                 "Recommendation", "status_code", "Status", "Status Detail", "status_detail_code", "dependency",
                 "Best", "Simpler", "cv_se", "n_cv_folds_completed", "n_cv_folds_expected", "can_create_model",
                 "cannot_create_reason"))
  for (c in lin$candidates) {
    row <- cmp[cmp$candidate == c$id, ]
    expect_identical(row[["CV RMSE"]], c$cv_primary)
    expect_identical(row[["Test R Squared"]], c$test_secondary)
    expect_identical(row$cv_se, c$cv_se)
  }
  expect_false(isTRUE(all.equal(cmp[["CV RMSE"]][1], round(cmp[["CV RMSE"]][1], 2))))
  expect_equal(cmp$family, c("Full", "Stepwise", "Lasso", "Lasso", "Elastic Net", "Elastic Net"))
  expect_true(all(cmp$status_code == "ok"))
  expect_true(all(cmp$Status == "OK"))
  expect_true(all(is.na(cmp[["Status Detail"]])))
  expect_true(all(cmp$can_create_model))
  expect_equal(sum(cmp$Best), 1)
  rec <- cmp$Recommendation[!is.na(cmp$Recommendation)]
  expect_true(all(rec %in% c("Best Prediction", "Simpler", "Best Prediction, Simpler")))
  expect_equal(cmp$Recommendation[cmp$Best & !cmp$Simpler], rep("Best Prediction", sum(cmp$Best & !cmp$Simpler)))
  lc <- log_res %>% tidy_rowwise(model, type = "model_comparison")
  expect_true(all(c("CV Log Loss", "CV AUC", "Test Log Loss", "Test AUC") %in% colnames(lc)))
  s <- log_res %>% tidy_rowwise(model, type = "summary")
  expect_equal(s$Value[s$Metric == "Positive Class"], "TRUE")
})

test_that("analysis_conditions lists settings, then data preparation in processing order", {
  ac <- lin_res %>% tidy_rowwise(model, type = "analysis_conditions")
  expect_equal(ac$Metric,
               c("Target Variable", "Selection Methods", "Ratio for Test Data", "Data Splitting Method",
                 "Cross Validation Folds", "Stepwise Direction", "Elastic Net Alpha", "Sample Data",
                 "Maximum Number of Sampled Rows", "Max # of Categories for Predictor Vars", "Random Seed",
                 "Original Observations", "Rows Excluded Due to Missing or Infinite Target Values",
                 "Predictor Columns with No Valid Values", "Rows Excluded Due to Missing or Infinite Predictor Values",
                 "Observations Before Sampling", "Observations After Sampling", "Predictor Columns Grouped into Others",
                 "Expanded Date Predictors", "Predictor Columns with Only One Unique Value", "Observations Used",
                 "Training Observations", "Test Observations", "Order of Processing"))
  v <- function(name) ac$Value[ac$Metric == name]
  expect_equal(v("Ratio for Test Data"), "0.30")
  expect_equal(v("Elastic Net Alpha"), "0.50")
  expect_equal(v("Sample Data"), "On")
  expect_equal(v("Maximum Number of Sampled Rows"), "50000")
  expect_equal(v("Original Observations"), "240")
  expect_equal(v("Rows Excluded Due to Missing or Infinite Predictor Values"), "2")
  expect_equal(v("Observations After Sampling"), "No sampling")
  expect_equal(v("Observations Used"), "238")
  expect_equal(v("Predictor Columns with No Valid Values"), "None")
  expect_match(v("Order of Processing"), "before")
  ac2 <- exp_variable_selection(lin_df, y, x1, x2, n1, max_nrow = NULL, methods = "lasso") %>%
    tidy_rowwise(model, type = "analysis_conditions")
  expect_equal(ac2$Value[ac2$Metric == "Sample Data"], "Off")
  expect_false("Maximum Number of Sampled Rows" %in% ac2$Metric)
  expect_false(any(c("Stepwise Direction", "Elastic Net Alpha") %in% ac2$Metric))
})

test_that("G-51: candidates tidy is the long variable x candidate form with state codes", {
  cand <- lin_res %>% tidy_rowwise(model, type = "candidates")
  expect_equal(colnames(cand), c("candidate", "Model", "variable", "original_order", "selection_state",
                                 "included_in_refit", "n_encoded_terms", "n_selected_terms", "status_code"))
  expect_equal(nrow(cand), length(lin$candidates) * nrow(lin$units))
  bic <- cand[cand$candidate == "step_bic", ]
  expect_setequal(bic$variable[bic$included_in_refit], vs_cand(lin, "step_bic")$selected)
  expect_equal(bic$selection_state[bic$variable == "x3"], "fixed")
  expect_true(all(cand$selection_state %in% c("selected", "not_selected", "partial", "fixed", "unavailable")))
  full <- cand[cand$candidate == "full", ]
  expect_true(all(full$included_in_refit))
})

test_that("input validation errors before fitting", {
  d <- vs_linear_data()
  expect_error(exp_variable_selection(d, y, x1, x2, methods = character(0)), "selection method")
  expect_error(exp_variable_selection(d, y, x1, x2, always_include = "x3"), "x3")
  expect_error(exp_variable_selection(d, grp, x1, x2), "numeric")
  d$t3 <- sample(c(0, 1, 2), nrow(d), replace = TRUE)
  expect_error(exp_variable_selection(d, t3, x1, x2, regression_type = "logistic"), "2 unique values")
  expect_error(exp_variable_selection(d, grp, x1, x2, regression_type = "logistic"), "unique values|logical")
  d$rare_t <- c(rep(TRUE, 4), rep(FALSE, nrow(d) - 4))
  expect_error(exp_variable_selection(d, rare_t, x1, x2, regression_type = "logistic", test_rate = 0.1),
               "Cross Validation Folds")
  expect_error(exp_variable_selection(d, y, x1, x2, stepwise_direction = "sideways"), "direction")
  expect_error(exp_variable_selection(d, y, x1, x2, enet_alpha = 1), "alpha")
  expect_error(exp_variable_selection(dplyr::group_by(d, grp), y, x1, x2), "Repeat By")
})

test_that("sampling keeps row_id mapped to input rows; stratified split; numeric 0/1 logistic target", {
  d <- vs_linear_data(n = 300)
  m <- vs_model(exp_variable_selection(d, y, x1, x2, grp, max_nrow = 200, methods = "step_bic"))
  expect_equal(nrow(m$data), 200)
  expect_equal(m$data_audit$n_before_sample, 300)
  expect_equal(m$data[[vs_members(m, "x1")]], d$x1[m$row_id])
  expect_equal(m$actual$train_y, d$y[m$row_id[m$split$train_ids]])

  ld <- vs_logistic_data()
  ld$churn01 <- as.numeric(ld$churn)
  res <- exp_variable_selection(ld, churn01, x1, x2, grp, regression_type = "logistic", test_split_type = "stratified",
                                methods = "step_bic")
  m <- vs_model(res)
  share_test <- mean(m$actual$test_y)
  share_train <- mean(m$actual$train_y)
  expect_true(abs(share_test - share_train) < 0.03)
  s <- res %>% tidy_rowwise(model, type = "summary")
  expect_equal(s$Value[s$Metric == "Positive Class"], "1")
})

# A Date column sent the way the UI sends it (one predictor_funs list() of derived parts), plus a category.
vs_date_data <- function(n = 400, seed = 61) {
  set.seed(seed)
  d <- tibble::tibble(x1 = rnorm(n), n1 = rnorm(n),
                      grp = sample(c("a", "b", "c"), n, replace = TRUE),
                      order_date = as.Date("2023-01-01") + sample(0:1094, n, replace = TRUE))
  d$y <- 1.5 * d$x1 + 2 * (as.integer(format(d$order_date, "%Y")) - 2024) + rnorm(n)
  d
}
vs_date_funs <- list(x1 = "none", n1 = "none", grp = "none",
                     list(order_date_y = "year", order_date_m = "monname", order_date_dow = "wday"))

test_that("G-36: Stepwise adds and removes each Date-derived term on its own, matching stats::step on the terms", {
  d <- vs_date_data()
  for (direction in c("forward", "backward", "both")) {
    res <- exp_variable_selection(d, y, x1, n1, grp, order_date, predictor_funs = vs_date_funs,
                                  methods = c("step_aic", "step_bic"), stepwise_direction = direction)
    m <- vs_model(res)
    target <- m$meta$target_col
    all_cols <- unlist(m$units$members)
    unit_of <- rep(m$units$variable, lengths(m$units$members))
    upper <- stats::as.formula(paste0("~ ", paste0("`", all_cols, "`", collapse = " + ")))
    run_step <- function(rows, k) {
      train <- m$data[rows, , drop = FALSE]
      start_rhs <- if (direction == "forward") "1" else paste0("`", all_cols, "`", collapse = " + ")
      fit <- stats::lm(stats::as.formula(paste0("`", target, "` ~ ", start_rhs)), data = train)
      s <- stats::step(fit, scope = list(lower = ~ 1, upper = upper), direction = direction, k = k, trace = 0)
      gsub("`", "", attr(stats::terms(s), "term.labels"))
    }
    rowsets <- c(lapply(seq_len(5), function(k) m$split$train_ids[m$split$fold_of_train_row != k]),
                 list(m$split$train_ids))
    for (id in c("step_aic", "step_bic")) {
      c <- vs_cand(m, id)
      sets <- c(c$fold_selected, list(c$selected))
      for (i in seq_along(rowsets)) {
        terms <- run_step(rowsets[[i]], if (id == "step_aic") 2 else log(length(rowsets[[i]])))
        expect_setequal(sets[[i]], unique(unit_of[match(terms, all_cols)]))
        if (i == length(rowsets)) expect_setequal(c$selected_terms, terms)
      }
    }
  }
})

test_that("G-36: a Date with only some terms selected is partial, counts one variable and refits the whole column", {
  d <- vs_date_data()
  res <- exp_variable_selection(d, y, x1, n1, grp, order_date, predictor_funs = vs_date_funs, methods = "step_bic")
  m <- vs_model(res)
  c <- vs_cand(m, "step_bic")
  date_terms <- m$units$members[[match("order_date", m$units$variable)]]
  # The signal is in the year only: BIC keeps the year term and leaves out month and weekday.
  expect_equal(c$selected_terms[c$selected_terms %in% date_terms], date_terms[1])
  expect_true("order_date" %in% c$selected)
  expect_true("order_date" %in% c$partial)
  expect_equal(c$n_vars, length(c$selected))
  expect_equal(unname(c$n_encoded_terms["order_date"]), 3)
  expect_equal(unname(c$n_selected_terms["order_date"]), 1)
  # The refit uses every derived part of the date, not only the selected term.
  p <- vs_plain_refit_predict(m, c$selected, m$split$train_ids, m$split$test_ids)
  expect_equal(c$test_pred, p, tolerance = 1e-8)
  # History rows are term moves labeled with the term and its original column.
  h <- c$history
  expect_true(all(c("term", "variable") %in% colnames(h)))
  expect_true(all(h$operation %in% c("initial", "add", "remove")))
  expect_equal(h$variable[h$term == "order_date_y" & h$operation == "add"], "order_date")
  sm <- res %>% tidy_rowwise(model, type = "selection_matrix")
  row <- sm[sm$Variable == "order_date", ]
  expect_equal(row$step_bic_state, "partial")
  expect_equal(row[["Stepwise (BIC)"]], "Partially Selected (1/3)")
  expect_equal(row[["Selected In"]], 1)
  cand <- res %>% tidy_rowwise(model, type = "candidates")
  crow <- cand[cand$candidate == "step_bic" & cand$variable == "order_date", ]
  expect_equal(crow$n_encoded_terms, 3)
  expect_equal(crow$n_selected_terms, 1)
  expect_true(crow$included_in_refit)
})

test_that("G-36: an Always Include Date keeps all its terms and is never moved", {
  d <- vs_date_data()
  m <- vs_model(exp_variable_selection(d, y, x1, n1, grp, order_date, predictor_funs = vs_date_funs,
                                       methods = "step_aic", stepwise_direction = "both", always_include = "order_date"))
  c <- vs_cand(m, "step_aic")
  date_terms <- m$units$members[[match("order_date", m$units$variable)]]
  expect_true(all(date_terms %in% c$selected_terms))
  expect_false("order_date" %in% c$partial)
  expect_false(any(c$history$variable[c$history$operation != "initial"] == "order_date", na.rm = TRUE))
})

test_that("G-1..G-5: summary rows", {
  s <- lin_res %>% tidy_rowwise(model, type = "summary")
  expect_equal(s$Metric, c("Regression Type", "Target Variable", "Number of Candidate Variables",
                           "Number of Models Compared", "Number of Observations", "Training Observations",
                           "Test Observations", "Always Include", "Best Prediction Model", "Simpler Model"))
  v <- function(name) s$Value[s$Metric == name]
  expect_equal(v("Number of Candidate Variables"), "7")
  expect_equal(v("Number of Models Compared"), "6")
  expect_equal(v("Always Include"), "x3")
  # A column removed by preprocessing still counts as requested; Eligible appears only then.
  d <- vs_linear_data(n = 300)
  d$const <- 1
  m <- exp_variable_selection(d, y, x1, x2, const, max_nrow = 200, methods = "step_bic")
  s2 <- m %>% tidy_rowwise(model, type = "summary")
  expect_equal(s2$Value[s2$Metric == "Number of Candidate Variables"], "3")
  expect_equal(s2$Value[s2$Metric == "Eligible Candidate Variables"], "2")
  expect_equal(match("Eligible Candidate Variables", s2$Metric), match("Number of Candidate Variables", s2$Metric) + 1)
  # Sampling is reported in Analysis Conditions only.
  expect_false("Observations Before Sampling" %in% s2$Metric)
  expect_equal(s2$Value[s2$Metric == "Number of Observations"], "200")
  ac <- m %>% tidy_rowwise(model, type = "analysis_conditions")
  expect_equal(ac$Value[ac$Metric == "Observations Before Sampling"], "300")
  expect_equal(ac$Value[ac$Metric == "Observations After Sampling"], "200")
  expect_equal(ac$Value[ac$Metric == "Predictor Columns with Only One Unique Value"], "const")
  # A candidate whose CV is incomplete is not "successfully evaluated" (G-4).
  d3 <- vs_linear_data()
  d3$rare <- "common"
  d3$rare[1] <- "once"
  m3 <- exp_variable_selection(d3, y, x1, x2, rare, methods = "step_bic", always_include = "rare")
  cs <- vs_model(m3)$candidates
  n_ok <- sum(vapply(cs, function(c) c$status != "failed" && !is.na(c$cv_primary), TRUE))
  s3 <- m3 %>% tidy_rowwise(model, type = "summary")
  expected <- if (n_ok == length(cs)) as.character(n_ok) else
    paste0(n_ok, " successfully evaluated / ", length(cs), " attempted")
  expect_equal(s3$Value[s3$Metric == "Number of Models Compared"], expected)
})

test_that("G-44: an Always Include variable removed by preprocessing warns and the run continues", {
  d <- vs_linear_data()
  d$const <- 1
  res <- exp_variable_selection(d, y, x1, x2, const, always_include = c("const", "x2"), methods = "step_bic")
  m <- vs_model(res)
  expect_equal(m$meta$always_include, "x2")
  expect_equal(m$meta$always_include_dropped, "const")
  for (c in vs_ok(m)) expect_true("x2" %in% c$selected)
  ac <- res %>% tidy_rowwise(model, type = "analysis_conditions")
  expect_equal(ac$Value[ac$Metric == "Always Include Variables Removed"], "const")
  s <- res %>% tidy_rowwise(model, type = "summary")
  expect_equal(s$Value[s$Metric == "Always Include"], "x2")
  # G-30: the removed column is an Unavailable row, placed last.
  sm <- res %>% tidy_rowwise(model, type = "selection_matrix")
  expect_equal(sm$Variable[nrow(sm)], "const")
  last <- sm[nrow(sm), ]
  expect_equal(last[["Stepwise (BIC)"]], "Unavailable")
  expect_equal(last$step_bic_state, "unavailable")
  expect_equal(last$unavailable_reason, "single_value")
  expect_true(is.na(last[["Selected In"]]))
  expect_equal(last[["Valid Candidates"]], 0)
  expect_equal(sm$Variable[nrow(sm) - 1], "x2")
})

test_that("G-11 / G-12 / G-14: complexity_error long form with evaluation codes, family and CV SE", {
  ce <- lin_res %>% tidy_rowwise(model, type = "complexity_error")
  expect_equal(colnames(ce), c("candidate", "Model", "short_label", "family", "Variables", "evaluation", "Data", "Error",
                               "cv_se", "status_code", "Status", "Best", "Simpler", "Recommendation"))
  expect_setequal(unique(ce$evaluation), c("cv", "test"))
  expect_equal(unique(ce$Data[ce$evaluation == "cv"]), "Cross Validation (Fold Mean)")
  expect_equal(unique(ce$Data[ce$evaluation == "test"]), "Test Data")
  expect_true(all(is.na(ce$cv_se[ce$evaluation == "test"])))
  for (c in vs_ok(lin)) {
    expect_identical(ce$Error[ce$candidate == c$id & ce$evaluation == "cv"], c$cv_primary)
    expect_identical(ce$cv_se[ce$candidate == c$id & ce$evaluation == "cv"], c$cv_se)
  }
  expect_equal(unique(ce$short_label[ce$candidate == "enet_min"]), "EN Min")
  expect_equal(unique(ce$family[ce$candidate == "full"]), "Full")
})

test_that("G-48: an intercept-only candidate cannot create a model", {
  set.seed(12)
  x <- as.data.frame(replicate(8, rnorm(150)))
  x$y <- rnorm(150)
  cmp <- exp_variable_selection(x, y, dplyr::starts_with("V"), methods = "step_bic") %>%
    tidy_rowwise(model, type = "model_comparison")
  row <- cmp[cmp$candidate == "step_bic", ]
  expect_equal(row$Variables, 0L)
  expect_false(row$can_create_model)
  expect_equal(row$cannot_create_reason, "no_variables")
  expect_true(cmp$can_create_model[cmp$candidate == "full"])
  expect_true(is.na(cmp$cannot_create_reason[cmp$candidate == "full"]))
})
