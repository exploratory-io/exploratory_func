# how to run this test:
# devtools::test(filter="variable_selection_process")
# P0b data of Regression Variable Selection (tam#41636 spec sections 2.5, 2.6, 6 and 7): the Selection Process tab
# (Stepwise history, Lasso / Elastic Net path, internal CV, lambda table) and the Coefficients tab (refit coefficients).
# Expected values are computed here with plain lm / glm / glmnet calls on the stored data, not with the engine.

context("exp_variable_selection P0b tidy types (tam#41636)")

skip_if_not_installed("glmnet")

p_linear_data <- function(n = 240, seed = 7) {
  set.seed(seed)
  d <- tibble::tibble(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), n1 = rnorm(n), n2 = rnorm(n),
                      grp = sample(c("a", "b", "c", "d"), n, replace = TRUE))
  d$y <- 3 * d$x1 + 2 * d$x2 + 1.5 * (d$grp == "b") + rnorm(n)
  d
}

p_logistic_data <- function(n = 300, seed = 11) {
  set.seed(seed)
  d <- tibble::tibble(x1 = rnorm(n), x2 = rnorm(n), n1 = rnorm(n), n2 = rnorm(n),
                      grp = sample(c("a", "b", "c"), n, replace = TRUE))
  d$churn <- runif(n) < plogis(-0.5 + 2 * d$x1 - 1.5 * d$x2 + 0.8 * (d$grp == "c"))
  d
}

p_model <- function(res) res$model[[1]]
p_cand <- function(m, id) m$candidates[[id]]
p_members <- function(m, vars) unlist(m$units$members[match(vars, m$units$variable)], use.names = FALSE)
p_train <- function(m) m$data[m$split$train_ids, , drop = FALSE]

# Independent internal CV: the same cv.glmnet call the PRD defines (section 4.3) on the stored data and folds.
p_cv_glmnet <- function(m, alpha) {
  members <- p_members(m, m$units$variable)
  fml <- stats::as.formula(paste0("~ ", paste0("`", members, "`", collapse = " + ")))
  x <- stats::model.matrix(fml, data = m$data)[m$split$train_ids, -1, drop = FALSE]
  fixed_members <- p_members(m, m$meta$always_include)
  assign <- attr(stats::model.matrix(fml, data = m$data), "assign")[-1]
  penalty <- ifelse(members[assign] %in% fixed_members, 0, 1)
  y <- m$actual$train_y
  linear <- m$meta$regression_type == "linear"
  glmnet::cv.glmnet(x, y, family = if (linear) "gaussian" else "binomial", alpha = alpha,
                    foldid = m$split$inner_full, penalty.factor = penalty,
                    type.measure = if (linear) "mse" else "deviance", standardize = TRUE)
}

p_types <- function(df) vapply(df, function(col) class(col)[1], character(1))

STEP_HISTORY_COLS <- c(candidate = "character", Model = "character", direction = "character", step_index = "integer",
                       operation = "character", term_label = "character", variable_name = "character",
                       n_selected = "integer", criterion_name = "character", criterion_value = "numeric",
                       criterion_delta = "numeric", is_final = "logical")
SELECTION_PROCESS_COLS <- c(method = "character", Method = "character", status = "character",
                            reason_code = "character", reason = "character", termination_code = "character",
                            Termination = "character", direction = "character", alpha = "numeric",
                            n_steps = "integer", lambda_min = "numeric", lambda_1se = "numeric",
                            log_lambda_min = "numeric", log_lambda_1se = "numeric", n_path_terms = "integer",
                            n_path_terms_shown = "integer", coef_path_truncated = "logical")
LAMBDA_METRICS_COLS <- c(method = "character", family = "character", alpha = "numeric", lambda = "numeric",
                         log_lambda = "numeric", internal_cv_mean = "numeric", internal_cv_se = "numeric",
                         internal_cv_low = "numeric", internal_cv_high = "numeric", n_selected_variables = "integer",
                         is_lambda_min = "logical", is_lambda_1se = "logical", log_lambda_min = "numeric",
                         log_lambda_1se = "numeric", cv_1se_threshold = "numeric")
PATH_COLS <- c(method = "character", family = "character", alpha = "numeric", lambda = "numeric",
               log_lambda = "numeric", term_index = "integer", term_id = "character", term_label = "character",
               variable_id = "integer", variable_name = "character", level_label = "character",
               standardized_coef = "numeric", raw_coef = "numeric", is_fixed = "logical", path_rank = "integer",
               is_shown = "logical", log_lambda_min = "numeric", log_lambda_1se = "numeric")
REFIT_COLS <- c(candidate = "character", Model = "character", family = "character", display_order = "integer",
                variable_id = "integer", variable_name = "character", term_index = "integer", term_id = "character",
                term_label = "character", level_label = "character", reference_level = "character",
                coef_rank = "integer", standardized_coef = "numeric", raw_coef = "numeric", odds_ratio = "numeric",
                coefficient_state = "character", reason_code = "character", is_fixed = "logical")

lin_df <- p_linear_data()
lin_res <- exp_variable_selection(lin_df, y, x1, x2, x3, n1, n2, grp, always_include = "x3",
                                  methods = c("step_aic", "step_bic", "lasso", "enet"))
lin <- p_model(lin_res)

log_res <- exp_variable_selection(p_logistic_data(), churn, x1, x2, n1, n2, grp, regression_type = "logistic",
                                  methods = c("step_bic", "lasso", "enet"))
logm <- p_model(log_res)

test_that("every new type comes through tidy_rowwise; unknown types still error", {
  for (type in c("step_history", "selection_process", "regularization_path", "lambda_metrics", "lambda_table",
                 "refit_coefficients", "coefficient_table")) {
    out <- lin_res %>% tidy_rowwise(model, type = type)
    expect_true(nrow(out) > 0, info = type)
  }
  expect_error(tidy(lin, type = "no_such_type"), "Unknown type")
})

test_that("step_history: columns, types, order, and criteria equal extractAIC of plain lm on the training rows", {
  h <- lin_res %>% tidy_rowwise(model, type = "step_history")
  expect_equal(p_types(h), STEP_HISTORY_COLS)
  expect_equal(unique(h$candidate), c("step_aic", "step_bic"))
  train <- p_train(lin)
  n <- nrow(train)
  target <- lin$meta$target_col
  for (id in c("step_aic", "step_bic")) {
    s <- h[h$candidate == id, ]
    expect_equal(s$step_index, seq_len(nrow(s)) - 1L)
    expect_equal(s$operation[1], "initial")
    expect_true(is.na(s$term_label[1]) && is.na(s$variable_name[1]))
    expect_equal(s$n_selected[1], 1L) # Forward starts from the Always Include variable x3.
    expect_equal(s$criterion_name, rep(if (id == "step_aic") "AIC" else "BIC", nrow(s)))
    expect_equal(s$Model[1], if (id == "step_aic") "Stepwise (AIC)" else "Stepwise (BIC)")
    expect_equal(s$direction, rep("forward", nrow(s)))
    expect_equal(s$is_final, seq_len(nrow(s)) == nrow(s))
    expect_true(is.na(s$criterion_delta[1]))
    expect_equal(s$criterion_delta[-1], diff(s$criterion_value))
    k <- if (id == "step_aic") 2 else log(n)
    vars <- "x3"
    for (i in seq_len(nrow(s))) {
      if (s$operation[i] == "add") vars <- c(vars, s$variable_name[i])
      if (s$operation[i] == "remove") vars <- setdiff(vars, s$variable_name[i])
      expect_equal(s$n_selected[i], length(vars))
      fml <- stats::as.formula(paste0("`", target, "` ~ ", paste0("`", p_members(lin, vars), "`", collapse = " + ")))
      expect_equal(s$criterion_value[i], stats::extractAIC(stats::lm(fml, data = train), k = k)[2], tolerance = 1e-8)
    }
    expect_setequal(vars, p_cand(lin, id)$selected)
    # Plain names: the term of a single-column variable is the variable itself.
    expect_equal(s$term_label[-1], s$variable_name[-1])
  }
})

test_that("step_history (logistic): criterion is the deviance plus k * rank of a plain glm", {
  h <- log_res %>% tidy_rowwise(model, type = "step_history")
  expect_equal(unique(h$candidate), "step_bic")
  train <- p_train(logm)
  target <- logm$meta$target_col
  vars <- character(0)
  for (i in seq_len(nrow(h))) {
    if (h$operation[i] == "add") vars <- c(vars, h$variable_name[i])
    rhs <- if (length(vars) == 0) "1" else paste0("`", p_members(logm, vars), "`", collapse = " + ")
    fit <- suppressWarnings(stats::glm(stats::as.formula(paste0("`", target, "` ~ ", rhs)), data = train,
                                       family = stats::binomial()))
    expect_equal(h$criterion_value[i], stats::BIC(fit), tolerance = 1e-8)
  }
})

test_that("step_history: an intercept-only Forward run is one initial row with 0 variables", {
  set.seed(12)
  x <- as.data.frame(replicate(6, rnorm(150)))
  x$y <- rnorm(150)
  res <- exp_variable_selection(x, y, dplyr::starts_with("V"), methods = "step_bic")
  h <- res %>% tidy_rowwise(model, type = "step_history")
  expect_equal(nrow(h), 1)
  expect_equal(h$step_index, 0L)
  expect_equal(h$n_selected, 0L)
  expect_true(h$is_final)
  p <- res %>% tidy_rowwise(model, type = "selection_process")
  expect_equal(p_types(p), SELECTION_PROCESS_COLS)
  expect_equal(p$termination_code, "no_improvement")
  expect_equal(p$Termination, "No further improvement")
  expect_equal(p$n_steps, 0L)
})

test_that("selection_process: one row per executed method in display order with the termination reason", {
  p <- lin_res %>% tidy_rowwise(model, type = "selection_process")
  expect_equal(p_types(p), SELECTION_PROCESS_COLS)
  expect_equal(p$method, c("step_aic", "step_bic", "lasso", "enet"))
  expect_equal(p$Method, c("Stepwise (AIC)", "Stepwise (BIC)", "Lasso", "Elastic Net"))
  expect_equal(p$status, rep("ok", 4))
  h <- lin_res %>% tidy_rowwise(model, type = "step_history")
  for (id in c("step_aic", "step_bic")) {
    expect_equal(p$n_steps[p$method == id], sum(h$candidate == id) - 1L)
    expect_equal(p$termination_code[p$method == id], p_cand(lin, id)$termination)
  }
  expect_true(all(is.na(p$termination_code[3:4])))
  expect_equal(p$alpha, c(NA, NA, 1, 0.5))
  expect_equal(p$direction, c("forward", "forward", NA, NA))
  cv <- p_cv_glmnet(lin, 1)
  expect_equal(p$lambda_min[3], cv$lambda.min)
  expect_equal(p$lambda_1se[3], cv$lambda.1se)
  expect_equal(p$log_lambda_min[3], log(cv$lambda.min))
  expect_equal(p$n_path_terms[3], 8L) # x1 x2 x3 n1 n2 and 3 dummy columns of grp
  expect_equal(p$n_path_terms_shown[3], 8L)
  expect_false(p$coef_path_truncated[3])
})

test_that("selection_process: Parameter limit, Failed to fit initial model and Other failure", {
  set.seed(8)
  n <- 80
  x <- as.data.frame(replicate(45, rnorm(n)))
  names(x) <- sprintf("v%02d", 1:45)
  x$y <- rowSums(x[, 1:40]) + rnorm(n, sd = 0.01)
  p <- exp_variable_selection(x, y, dplyr::starts_with("v"), methods = "step_aic", test_rate = 0.25) %>%
    tidy_rowwise(model, type = "selection_process")
  expect_equal(p$termination_code, "parameter_limit")
  expect_equal(p$Termination, "Parameter limit reached")

  set.seed(5)
  x <- as.data.frame(replicate(45, rnorm(40)))
  names(x) <- sprintf("v%02d", 1:45)
  x$y <- 2 * x$v01 + rnorm(40)
  res <- exp_variable_selection(x, y, dplyr::starts_with("v"), methods = c("step_bic", "lasso"),
                                stepwise_direction = "backward", test_rate = 0.2)
  p <- res %>% tidy_rowwise(model, type = "selection_process")
  expect_equal(p$status, c("failed", "ok"))
  expect_equal(p$termination_code[1], "initial_fit_failed")
  expect_equal(p$Termination[1], "Failed to fit initial model")
  expect_match(p$reason[1], "Forward")
  expect_equal(nrow(res %>% tidy_rowwise(model, type = "step_history")), 0)
  # 45 terms in the path: the chart keeps the top 20.
  expect_equal(p$n_path_terms[2], 45L)
  expect_equal(p$n_path_terms_shown[2], 20L)
  expect_true(p$coef_path_truncated[2])

  set.seed(6)
  x <- as.data.frame(replicate(51, rnorm(300)))
  names(x) <- sprintf("v%02d", 1:51)
  x$y <- x$v01 + rnorm(300)
  p <- exp_variable_selection(x, y, dplyr::starts_with("v"), methods = "step_bic", stepwise_direction = "both") %>%
    tidy_rowwise(model, type = "selection_process")
  expect_equal(p$status, "failed")
  expect_equal(p$termination_code, "other_failure")
  expect_equal(p$Termination, "Other failure")
  expect_match(p$reason, "50")
})

test_that("lambda_metrics: equals an independent cv.glmnet on the stored folds (linear MSE and logistic deviance)", {
  for (case in list(list(res = lin_res, m = lin), list(res = log_res, m = logm))) {
    lm_ <- case$res %>% tidy_rowwise(model, type = "lambda_metrics")
    expect_equal(p_types(lm_), LAMBDA_METRICS_COLS)
    expect_equal(unique(lm_$method), c("lasso", "enet"))
    expect_equal(unique(lm_$family), c("Lasso", "Elastic Net"))
    for (method in c("lasso", "enet")) {
      alpha <- if (method == "lasso") 1 else 0.5
      cv <- p_cv_glmnet(case$m, alpha)
      s <- lm_[lm_$method == method, ]
      expect_equal(s$alpha, rep(alpha, nrow(s)))
      ord <- order(cv$lambda)
      expect_equal(s$lambda, cv$lambda[ord])
      expect_equal(s$log_lambda, log(cv$lambda[ord]))
      expect_true(all(diff(s$log_lambda) > 0))
      expect_equal(s$internal_cv_mean, cv$cvm[ord])
      expect_equal(s$internal_cv_se, cv$cvsd[ord])
      expect_equal(s$internal_cv_low, cv$cvm[ord] - cv$cvsd[ord])
      expect_equal(s$internal_cv_high, cv$cvm[ord] + cv$cvsd[ord])
      expect_equal(s$lambda[s$is_lambda_min], cv$lambda.min)
      expect_equal(s$lambda[s$is_lambda_1se], cv$lambda.1se)
      expect_equal(unique(s$log_lambda_min), log(cv$lambda.min))
      expect_equal(unique(s$log_lambda_1se), log(cv$lambda.1se))
      i_min <- which(cv$lambda == cv$lambda.min)
      expect_equal(unique(s$cv_1se_threshold), cv$cvm[i_min] + cv$cvsd[i_min])
      # Variables per lambda from every coefficient (not only the charted ones): a unit counts once, fixed always.
      beta <- as.matrix(cv$glmnet.fit$beta)
      members <- p_members(case$m, case$m$units$variable)
      fml <- stats::as.formula(paste0("~ ", paste0("`", members, "`", collapse = " + ")))
      member_var <- rep(case$m$units$variable, lengths(case$m$units$members))
      col_var <- member_var[attr(stats::model.matrix(fml, data = case$m$data), "assign")[-1]]
      n_vars <- apply(beta != 0, 2, function(nz) length(unique(c(case$m$meta$always_include, col_var[nz]))))
      expect_equal(s$n_selected_variables, unname(n_vars)[ord])
    }
  }
})

test_that("lambda_table: two rules per method, display columns by regression type, counts match the candidates", {
  t <- lin_res %>% tidy_rowwise(model, type = "lambda_table")
  expect_equal(colnames(t), c("Rule", "Lambda", "log(Lambda)", "Selected Variables", "Internal CV MSE",
                              "Internal CV Standard Error", "method", "family", "rule_code", "candidate"))
  expect_equal(unname(p_types(t)), c("character", "character", "numeric", "integer", "numeric", "numeric",
                                     "character", "character", "character", "character"))
  expect_equal(t$candidate, c("lasso_min", "lasso_1se", "enet_min", "enet_1se"))
  expect_equal(t$Rule, rep(c("Lambda Min", "Lambda 1-SE"), 2))
  expect_equal(t$rule_code, rep(c("min", "1se"), 2))
  cv <- p_cv_glmnet(lin, 1)
  expect_equal(t[["log(Lambda)"]][1:2], log(c(cv$lambda.min, cv$lambda.1se)))
  expect_equal(t[["Internal CV MSE"]][1], cv$cvm[cv$lambda == cv$lambda.min])
  expect_equal(t[["Internal CV Standard Error"]][2], cv$cvsd[cv$lambda == cv$lambda.1se])
  expect_equal(t$Lambda[1:2], exploratory:::vs_format_lambda(c(cv$lambda.min, cv$lambda.1se)))
  cmp <- lin_res %>% tidy_rowwise(model, type = "model_comparison")
  for (id in t$candidate) {
    expect_equal(t[["Selected Variables"]][t$candidate == id], cmp$Variables[cmp$candidate == id])
  }
  tl <- log_res %>% tidy_rowwise(model, type = "lambda_table")
  expect_equal(colnames(tl), c("Rule", "Lambda", "log(Lambda)", "Selected Variables", "Internal CV Deviance",
                               "Internal CV Standard Error", "method", "family", "rule_code", "candidate"))
  expect_equal(unname(p_types(tl)), unname(p_types(t)))
})

test_that("vs_format_lambda: 3 significant digits, exponent below 0.001 (spec examples 0.0312 and 1.23e-04)", {
  expect_equal(exploratory:::vs_format_lambda(c(0.0312, 1.23e-04, 0.08214, 2.345, 0.001, 0.000999)),
               c("0.0312", "1.23e-04", "0.0821", "2.35", "0.001", "9.99e-04"))
})

test_that("Lambda Min equal to Lambda 1-SE with a 0-variable path: both rules are still listed", {
  set.seed(21)
  x <- as.data.frame(replicate(5, rnorm(200)))
  x$y <- rnorm(200)
  res <- exp_variable_selection(x, y, dplyr::starts_with("V"), methods = "lasso")
  m <- p_model(res)
  cv <- p_cv_glmnet(m, 1)
  expect_equal(cv$lambda.min, cv$lambda.1se) # the noise target keeps the largest lambda
  t <- res %>% tidy_rowwise(model, type = "lambda_table")
  expect_equal(nrow(t), 2)
  expect_equal(t$Lambda[1], t$Lambda[2])
  expect_equal(t[["Selected Variables"]], c(0L, 0L))
  lmx <- res %>% tidy_rowwise(model, type = "lambda_metrics")
  expect_equal(which(lmx$is_lambda_min), which(lmx$is_lambda_1se))
  # The 0-variable Lasso candidates refit an intercept-only model: every term is Not Selected with NA values.
  rc <- res %>% tidy_rowwise(model, type = "refit_coefficients")
  for (id in c("lasso_min", "lasso_1se")) {
    s <- rc[rc$candidate == id, ]
    expect_true(all(s$coefficient_state == "not_selected"), info = id)
    expect_true(all(is.na(s$raw_coef) & is.na(s$standardized_coef) & is.na(s$reason_code)), info = id)
  }
})

test_that("regularization_path: standardized path from the glmnet betas, top 20 by |coef| at Lambda Min", {
  rp <- lin_res %>% tidy_rowwise(model, type = "regularization_path")
  expect_equal(p_types(rp), PATH_COLS)
  cv <- p_cv_glmnet(lin, 1)
  beta <- as.matrix(cv$glmnet.fit$beta)
  train <- p_train(lin)
  sd_y <- stats::sd(lin$actual$train_y)
  s <- rp[rp$method == "lasso", ]
  expect_equal(nrow(s), length(cv$lambda) * nrow(beta))
  # A numeric term: coefficient * SD(x) / SD(y) on the training rows.
  x1 <- s[s$variable_name == "x1", ]
  x1 <- x1[order(-x1$lambda), ]
  col_x1 <- p_members(lin, "x1")
  expect_equal(x1$raw_coef, unname(beta[col_x1, ]))
  expect_equal(x1$standardized_coef, unname(beta[col_x1, ]) * stats::sd(train[[col_x1]]) / sd_y)
  expect_equal(unique(x1$term_label), "x1")
  expect_true(all(is.na(x1$level_label)))
  # A category level: coefficient / SD(y), labelled with its level.
  grp <- s[s$variable_name == "grp", ]
  expect_setequal(unique(grp$level_label), setdiff(levels(lin$data[[p_members(lin, "grp")]]),
                                                    levels(lin$data[[p_members(lin, "grp")]])[1]))
  g1 <- grp[grp$level_label == grp$level_label[1], ]
  g1 <- g1[order(-g1$lambda), ]
  expect_equal(g1$standardized_coef, unname(beta[paste0(p_members(lin, "grp"), g1$level_label[1]), ]) / sd_y)
  expect_equal(unique(g1$term_label), g1$level_label[1])
  expect_equal(unique(g1$term_id), paste0("grp: ", g1$level_label[1]))
  # Fixed variable flag and the Lambda Min / 1-SE reference columns.
  expect_true(all(s$is_fixed[s$variable_name == "x3"]))
  expect_false(any(s$is_fixed[s$variable_name != "x3"]))
  expect_equal(unique(s$log_lambda_min), log(cv$lambda.min))
  # Ranks by |standardized coefficient| at Lambda Min; 8 terms, so every term is shown.
  at_min <- s[s$lambda == cv$lambda.min, ]
  expect_equal(at_min$path_rank[order(-abs(at_min$standardized_coef), at_min$term_index)], seq_len(8))
  expect_true(all(s$is_shown))
  # Rows: method, rank, then lambda ascending.
  expect_equal(order(s$path_rank, s$log_lambda), seq_len(nrow(s)))
})

test_that("regularization_path: more than 20 terms keeps the full path and flags the top 20; ties by column order", {
  set.seed(31)
  n <- 300
  x <- as.data.frame(replicate(26, rnorm(n)))
  names(x) <- sprintf("v%02d", 1:26)
  x$y <- 2 * x$v26 + x$v25 + rnorm(n)
  res <- exp_variable_selection(x, y, dplyr::starts_with("v"), methods = "lasso")
  rp <- res %>% tidy_rowwise(model, type = "regularization_path")
  m <- p_model(res)
  cv <- p_cv_glmnet(m, 1)
  expect_equal(length(unique(rp$term_id)), 26)
  expect_equal(length(unique(rp$term_id[rp$is_shown])), 20)
  at_min <- rp[rp$lambda == cv$lambda.min, ]
  expected <- order(-abs(at_min$standardized_coef), at_min$variable_id)
  expect_equal(at_min$variable_name[expected][1:20], at_min$variable_name[at_min$is_shown][order(at_min$path_rank[at_min$is_shown])])
  # Zero coefficients at Lambda Min tie; the earlier column wins.
  zero <- at_min[at_min$standardized_coef == 0, ]
  expect_true(nrow(zero) > 1)
  expect_true(all(diff(zero$path_rank[order(zero$variable_id)]) > 0))
  # The variable count still comes from all 26 terms.
  lmx <- res %>% tidy_rowwise(model, type = "lambda_metrics")
  beta <- as.matrix(cv$glmnet.fit$beta)
  expect_equal(lmx$n_selected_variables, unname(colSums(beta != 0))[order(cv$lambda)])
})

test_that("refit_coefficients (linear): Full Model equals plain lm on the training rows; unselected terms are NA", {
  rc <- lin_res %>% tidy_rowwise(model, type = "refit_coefficients")
  expect_equal(p_types(rc), REFIT_COLS)
  ids <- unname(vapply(lin$candidates, function(c) c$id, ""))
  terms <- unique(rc$term_id)
  expect_equal(nrow(rc), length(ids) * length(terms))
  train <- p_train(lin)
  target <- lin$meta$target_col
  members <- p_members(lin, lin$units$variable)
  fit <- stats::lm(stats::as.formula(paste0("`", target, "` ~ ", paste0("`", members, "`", collapse = " + "))), data = train)
  sd_y <- stats::sd(lin$actual$train_y)
  full <- rc[rc$candidate == "full", ]
  expect_equal(full$coefficient_state, rep("estimated", nrow(full)))
  x1 <- full[full$variable_name == "x1", ]
  expect_equal(x1$raw_coef, unname(stats::coef(fit)[p_members(lin, "x1")]))
  expect_equal(x1$standardized_coef, x1$raw_coef * stats::sd(train[[p_members(lin, "x1")]]) / sd_y)
  grp_col <- p_members(lin, "grp")
  lv <- levels(droplevels(train[[grp_col]]))
  g <- full[full$variable_name == "grp", ]
  g <- g[order(g$term_index), ]
  expect_equal(g$level_label, lv[-1])
  expect_equal(g$term_label, lv[-1])
  expect_equal(unique(g$reference_level), lv[1])
  expect_equal(g$raw_coef, unname(stats::coef(fit)[paste0(grp_col, lv[-1])]))
  expect_equal(g$standardized_coef, g$raw_coef / sd_y)
  expect_true(all(is.na(full$reference_level[full$variable_name != "grp"])))
  expect_true(all(is.na(rc$odds_ratio)))
  # Candidates in display order inside each term; terms by max |standardized coefficient| over candidates.
  expect_equal(rc$display_order[rc$term_id == terms[1]], seq_along(ids))
  expect_equal(rc$candidate[rc$term_id == terms[1]], ids)
  max_abs <- vapply(terms, function(t) max(abs(rc$standardized_coef[rc$term_id == t]), na.rm = TRUE), 0)
  expect_true(all(diff(max_abs) <= 0))
  expect_equal(unique(rc$coef_rank), seq_along(terms))
  # A selection candidate's estimated terms are its own lm; the rest are Not Selected with NA values.
  for (id in setdiff(ids, "full")) {
    c <- p_cand(lin, id)
    s <- rc[rc$candidate == id, ]
    expect_equal(s$coefficient_state == "estimated", s$variable_name %in% c$selected, info = id)
    ns <- s[s$coefficient_state == "not_selected", ]
    expect_true(all(is.na(ns$raw_coef) & is.na(ns$standardized_coef)), info = id)
    f <- stats::lm(stats::as.formula(paste0("`", target, "` ~ ", paste0("`", p_members(lin, c$selected), "`", collapse = " + "))),
                   data = train)
    est <- s[s$variable_name %in% setdiff(c$selected, "grp"), ]
    expect_equal(est$raw_coef, unname(stats::coef(f)[p_members(lin, est$variable_name)]), info = id)
  }
  expect_true(all(rc$is_fixed == (rc$variable_name == "x3")))
})

test_that("refit_coefficients (logistic): log-odds scaled by SD(x) only; odds ratio is exp(coefficient)", {
  rc <- log_res %>% tidy_rowwise(model, type = "refit_coefficients")
  train <- p_train(logm)
  target <- logm$meta$target_col
  members <- p_members(logm, logm$units$variable)
  fit <- suppressWarnings(stats::glm(stats::as.formula(paste0("`", target, "` ~ ", paste0("`", members, "`", collapse = " + "))),
                                     data = train, family = stats::binomial()))
  full <- rc[rc$candidate == "full", ]
  x2 <- full[full$variable_name == "x2", ]
  expect_equal(x2$raw_coef, unname(stats::coef(fit)[p_members(logm, "x2")]))
  expect_equal(x2$standardized_coef, x2$raw_coef * stats::sd(train[[p_members(logm, "x2")]]))
  expect_equal(full$odds_ratio, exp(full$raw_coef))
  g <- full[full$variable_name == "grp", ]
  expect_equal(g$standardized_coef, g$raw_coef)
  ct <- log_res %>% tidy_rowwise(model, type = "coefficient_table")
  expect_equal(colnames(ct)[1:8], c("Variable", "Term / Level", "Reference Level", "Model", "Standardized Coefficient",
                                    "Coefficient", "Odds Ratio", "Status"))
  ns <- ct[ct$coefficient_state == "not_selected", ]
  expect_true(all(is.na(ns[["Odds Ratio"]])))
})

test_that("coefficient_table: long display table in the pivot order with status labels; no Odds Ratio for linear", {
  ct <- lin_res %>% tidy_rowwise(model, type = "coefficient_table")
  expect_equal(p_types(ct), c(Variable = "character", `Term / Level` = "character", `Reference Level` = "character",
                              Model = "character", `Standardized Coefficient` = "numeric", Coefficient = "numeric",
                              Status = "character", candidate = "character", term_id = "character",
                              coefficient_state = "character", reason_code = "character", is_fixed = "logical",
                              coef_rank = "integer"))
  rc <- lin_res %>% tidy_rowwise(model, type = "refit_coefficients")
  expect_equal(ct$term_id, rc$term_id)
  expect_equal(ct$candidate, rc$candidate)
  expect_equal(ct[["Standardized Coefficient"]], rc$standardized_coef)
  expect_equal(ct$Status, unname(c(estimated = "Estimated", not_selected = "Not Selected",
                                   unavailable = "Unavailable")[rc$coefficient_state]))
})

test_that("refit_coefficients: a failed candidate is Unavailable; a date-aliased NA coefficient is Unavailable alone", {
  d <- p_linear_data()
  d$x1_copy <- d$x1
  res <- exp_variable_selection(d, y, x1, x2, x1_copy, methods = "step_bic")
  rc <- res %>% tidy_rowwise(model, type = "refit_coefficients")
  full <- rc[rc$candidate == "full", ]
  expect_equal(p_cand(p_model(res), "full")$status, "failed")
  expect_true(all(full$coefficient_state == "unavailable"))
  expect_true(all(full$reason_code == "candidate_failed"))
  expect_true(all(is.na(full$raw_coef) & is.na(full$standardized_coef)))
  # A failed candidate's terms are never charted, so their max |coef| does not lift a term.
  expect_true(all(rc$coefficient_state[rc$candidate == "step_bic"] != "unavailable"))

  set.seed(41)
  n <- 300
  dd <- tibble::tibble(x1 = rnorm(n), order_date = as.Date("2024-01-01") + sample(0:729, n, replace = TRUE))
  dd$y <- 1.5 * dd$x1 + 2 * (as.integer(format(dd$order_date, "%m")) == 12) + rnorm(n)
  res <- exp_variable_selection(dd, y, x1, order_date, methods = "step_bic")
  m <- p_model(res)
  expect_true(grepl("date_terms_aliased", p_cand(m, "full")$reason_code))
  rc <- res %>% tidy_rowwise(model, type = "refit_coefficients")
  full <- rc[rc$candidate == "full", ]
  na_terms <- full[full$coefficient_state == "unavailable", ]
  expect_true(nrow(na_terms) >= 1)
  expect_true(all(na_terms$reason_code == "na_coefficient"))
  expect_true(all(na_terms$variable_name == "order_date"))
  expect_equal(full$coefficient_state[full$variable_name == "x1"], "estimated")
  # Each derived part is its own term labelled with its derived name; the variable is the Date column.
  expect_true(length(unique(full$term_label[full$variable_name == "order_date"])) > 1)
})

test_that("empty outputs keep the full typed column set: no Stepwise, no glmnet, every variable fixed", {
  res <- exp_variable_selection(p_linear_data(), y, x1, x2, n1, methods = "step_bic")
  for (type in c("regularization_path", "lambda_metrics", "lambda_table")) {
    out <- res %>% tidy_rowwise(model, type = type)
    expect_equal(nrow(out), 0, info = type)
  }
  expect_equal(p_types(res %>% tidy_rowwise(model, type = "lambda_metrics")), LAMBDA_METRICS_COLS)
  expect_equal(p_types(res %>% tidy_rowwise(model, type = "regularization_path")), PATH_COLS)
  res2 <- exp_variable_selection(p_linear_data(), y, x1, x2, n1, methods = "lasso")
  expect_equal(p_types(res2 %>% tidy_rowwise(model, type = "step_history")), STEP_HISTORY_COLS)
  expect_equal(nrow(res2 %>% tidy_rowwise(model, type = "step_history")), 0)

  res3 <- exp_variable_selection(p_linear_data(), y, x1, x2, always_include = c("x1", "x2"), methods = c("lasso", "step_bic"))
  p <- res3 %>% tidy_rowwise(model, type = "selection_process")
  expect_equal(p$method, c("step_bic", "lasso"))
  expect_equal(p$status, c("ok", "ok"))
  expect_equal(p$reason_code[2], "no_free_variables")
  expect_true(is.na(p$lambda_min[2]))
  expect_equal(nrow(res3 %>% tidy_rowwise(model, type = "lambda_table")), 0)
  h <- res3 %>% tidy_rowwise(model, type = "step_history")
  expect_equal(h$n_selected, 2L)
  rc <- res3 %>% tidy_rowwise(model, type = "refit_coefficients")
  expect_true(all(rc$is_fixed))
  expect_true(all(rc$coefficient_state == "estimated"))
})

test_that("stress, multibyte and Date names flow through history, path and coefficient labels", {
  stress <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
  set.seed(51)
  n <- 260
  d <- tibble::tibble(a = rnorm(n), b = rnorm(n), cat = sample(c("東京", "大阪", "名古屋"), n, replace = TRUE))
  d$y <- 2 * d$a + 1.5 * (d$cat == "大阪") + rnorm(n)
  names(d) <- c(stress, "価格への満足度", "地域", "売上")
  res <- exp_variable_selection(d, `売上`, dplyr::everything(), methods = c("step_bic", "lasso"))
  h <- res %>% tidy_rowwise(model, type = "step_history")
  expect_true(stress %in% h$variable_name)
  expect_true(stress %in% h$term_label)
  rp <- res %>% tidy_rowwise(model, type = "regularization_path")
  expect_setequal(unique(rp$variable_name), c(stress, "価格への満足度", "地域"))
  expect_true(all(rp$level_label[rp$variable_name == "地域"] %in% c("東京", "大阪", "名古屋")))
  expect_true(all(startsWith(rp$term_id[rp$variable_name == "地域"], "地域: ")))
  rc <- res %>% tidy_rowwise(model, type = "refit_coefficients")
  expect_equal(unique(rc$term_label[rc$variable_name == stress]), stress)
  expect_equal(rc$variable_id[match(c(stress, "価格への満足度", "地域"), rc$variable_name)], 1:3)
  ct <- res %>% tidy_rowwise(model, type = "coefficient_table")
  expect_true(stress %in% ct$Variable)

  # Date parts from predictor_funs: history shows the derived term and the source column.
  set.seed(61)
  dd <- tibble::tibble(x1 = rnorm(400), `契約日` = as.Date("2023-01-01") + sample(0:1094, 400, replace = TRUE))
  dd$y <- 1.5 * dd$x1 + 2 * (as.integer(format(dd[["契約日"]], "%Y")) - 2024) + rnorm(400)
  res <- exp_variable_selection(dd, y, x1, `契約日`, methods = "step_bic",
                                predictor_funs = list(x1 = "none", list(`契約日_y` = "year", `契約日_m` = "monname")))
  h <- res %>% tidy_rowwise(model, type = "step_history")
  date_rows <- h[h$variable_name %in% "契約日", ]
  expect_true(nrow(date_rows) >= 1)
  expect_true(all(date_rows$term_label != "契約日"))
})

test_that("step_history: Backward and Both remove rows reproduce extractAIC; the remove path is exercised", {
  d <- p_linear_data(n = 200, seed = 3)
  d$grp <- NULL
  for (direction in c("backward", "both")) {
    res <- exp_variable_selection(d, y, x1, x2, x3, n1, n2, methods = c("step_aic", "step_bic"),
                                  stepwise_direction = direction)
    m <- p_model(res)
    h <- res %>% tidy_rowwise(model, type = "step_history")
    train <- p_train(m)
    for (id in c("step_aic", "step_bic")) {
      s <- h[h$candidate == id, ]
      expect_equal(s$direction, rep(direction, nrow(s)))
      expect_equal(s$n_selected[1], 5L)
      expect_true(any(s$operation == "remove"), info = paste(direction, id))
      vars <- m$units$variable
      k <- if (id == "step_aic") 2 else log(nrow(train))
      for (i in seq_len(nrow(s))) {
        if (s$operation[i] == "add") vars <- c(vars, s$variable_name[i])
        if (s$operation[i] == "remove") vars <- setdiff(vars, s$variable_name[i])
        rhs <- if (length(vars) == 0) "1" else paste0("`", p_members(m, vars), "`", collapse = " + ")
        fit <- stats::lm(stats::as.formula(paste0("`", m$meta$target_col, "` ~ ", rhs)), data = train)
        expect_equal(s$criterion_value[i], stats::extractAIC(fit, k = k)[2], tolerance = 1e-8)
        expect_equal(s$n_selected[i], length(vars))
      }
      expect_setequal(vars, p_cand(m, id)$selected)
    }
  }
})

test_that("every candidate failing: all seven types render; coefficients Unavailable, terms in column order", {
  d <- p_linear_data()
  d$x1_copy <- d$x1
  res <- exp_variable_selection(d, y, x1, x1_copy, always_include = c("x1", "x1_copy"),
                                methods = c("step_bic", "lasso", "enet"))
  m <- p_model(res)
  expect_true(all(vapply(m$candidates, function(c) c$status, "") == "failed"))
  for (type in c("step_history", "selection_process", "regularization_path", "lambda_metrics", "lambda_table",
                 "refit_coefficients", "coefficient_table")) {
    expect_error(res %>% tidy_rowwise(model, type = type), NA, info = type)
  }
  rc <- res %>% tidy_rowwise(model, type = "refit_coefficients")
  expect_equal(p_types(rc), REFIT_COLS)
  expect_true(all(rc$coefficient_state == "unavailable" & rc$reason_code == "candidate_failed"))
  expect_equal(rc$coef_rank, rc$term_index)
})

test_that("a single design column (glmnet padding) gives a 1-term path", {
  set.seed(71)
  d <- tibble::tibble(x1 = rnorm(150))
  d$y <- 2 * d$x1 + rnorm(150)
  res <- exp_variable_selection(d, y, x1, methods = "lasso")
  p <- res %>% tidy_rowwise(model, type = "selection_process")
  expect_equal(p$n_path_terms, 1L)
  rp <- res %>% tidy_rowwise(model, type = "regularization_path")
  expect_equal(unique(rp$term_id), "x1")
  # glmnet itself needs 2 columns, so the engine pads a zero column; it never reaches the outputs.
  expect_equal(nrow(rp), length(p_cand(p_model(res), "lasso_min")$path$lambda))
  expect_true(nrow(rp) > 1)
  expect_equal(nrow(p_cand(p_model(res), "lasso_min")$path$beta), 1L)
})

test_that("a failed glmnet selection is a failed section with its reason and no path rows", {
  testthat::local_mocked_bindings(vs_glmnet_select = function(...) stop("glmnet did not converge"))
  res <- exp_variable_selection(p_linear_data(), y, x1, x2, n1, methods = c("step_bic", "lasso"))
  p <- res %>% tidy_rowwise(model, type = "selection_process")
  expect_equal(p$status, c("ok", "failed"))
  expect_equal(p$reason_code[2], "selection_failed")
  expect_match(p$reason[2], "glmnet did not converge")
  expect_true(is.na(p$termination_code[2]))
  expect_equal(nrow(res %>% tidy_rowwise(model, type = "lambda_metrics")), 0)
  expect_equal(nrow(res %>% tidy_rowwise(model, type = "lambda_table")), 0)
  rc <- res %>% tidy_rowwise(model, type = "refit_coefficients")
  expect_true(all(rc$coefficient_state[rc$candidate == "lasso_min"] == "unavailable"))
})

test_that("vs_format_lambda: a large lambda is a whole number, not exponent notation", {
  expect_equal(exploratory:::vs_format_lambda(c(1000, 15000, 123456, 999)), c("1000", "15000", "123000", "999"))
})

test_that("vs_design: reference level and levels are those of the training rows (same as vs_training_terms)", {
  df <- data.frame(y = c(1, 2, 3, 4, 5, 6, 7, 8), g = c("a", "b", "c", "b", "c", "b", "c", "a"),
                   stringsAsFactors = FALSE)
  train_ids <- c(2, 3, 4, 5, 6, 7) # "a" appears only in the test rows 1 and 8
  units <- list(list(variable = "g", members = "g"))
  d <- exploratory:::vs_design(df, "y", units, train_ids)
  expect_equal(d$col_level, c(NA, "c"))
  expect_equal(colnames(d$x), c("(Intercept)", "gc"))
  expect_equal(unname(d$x[train_ids, "gc"]), as.numeric(df$g[train_ids] == "c"))
})
