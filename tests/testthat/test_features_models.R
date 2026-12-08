# `features` argument of exp_xgboost, exp_lightgbm, exp_catboost and calc_feature_imp
# (tam #41427, PR 2b). The spec is fit on the training rows only, stored on the model,
# and re-applied by augment / add_prediction. Fixtures come from helper-split.R.
context("features argument of the model functions")

#' split_test_data() plus columns for the feature tests.
#' city: 15 values, for frequency and target encoding.
#' x3: numeric with no NA, so a missing_flag on it is all FALSE in training.
#' cls: a 3-class target.
feature_test_data <- function() {
  d <- split_test_data()
  set.seed(5)
  d$city <- paste0("c", sample(1:15, nrow(d), TRUE))
  d$x3 <- round(runif(nrow(d), 0, 100))
  d$cls <- c("p", "q", "r")[(seq_len(nrow(d)) %% 3) + 1]
  d
}

# add_prediction() fingerprints of each model with features = NULL, captured on
# fix/issue-41427-features at ef55d32eed, before the features argument existed.
# exp_lightgbm bin was recaptured at e4536e7e53 (still before the features argument):
# the #41425 fix makes LightGBM predict with all rounds instead of the test-set best
# iteration, which is 1 of 3 for this binary target. The old value, 548.423581334,
# was that 1-tree model.
# Captured on macOS arm64; tree engines are not bit-stable across platforms, so
# the literal comparison runs only there.
FEATURE_NULL_BASELINE <- list(
  exp_xgboost = c(reg = -211.986623794, bin = 570.858504072),
  exp_lightgbm = c(reg = -138.818952843, bin = 547.415720922),
  exp_catboost = c(reg = -128.96916528, bin = 903.827002966),
  calc_feature_imp = c(reg = -150.372817368, bin = 595.540151515)
)

prediction_fingerprint <- function(x) sum(as.numeric(x) * seq_along(x), na.rm = TRUE)
on_baseline_platform <- function() Sys.info()[["sysname"]] == "Darwin" && R.version$arch == "aarch64"

#' Define the features contract tests for one model function.
#' @param label Model name, also the key of FEATURE_NULL_BASELINE.
#' @param fit function(df, target, ..., <model args>) that calls the model with a tiny number of rounds.
#' @param target_encoding FALSE for CatBoost, which rejects target_encoding.
run_feature_contract_tests <- function(label, fit, target_encoding = TRUE) {
  d <- feature_test_data()
  mf_x1 <- list(name = "x1_is_na", kind = "missing_flag", source = "x1")
  mf_x3 <- list(name = "x3_is_na", kind = "missing_flag", source = "x3")
  freq <- list(name = "city_freq", kind = "frequency_encoding", source = "city")
  te <- list(name = "city_te", kind = "target_encoding", source = "city")
  enc <- if (target_encoding) list(freq, te) else list(freq)
  test_uids <- c(1, 5, 8, 20, 33, 47, 59)
  row_split <- list(method = "row_ids", test_row_ids = d$.row_id[test_uids])
  state_of <- function(m) m$model[[1]]$feature_spec_state

  test_that(paste(label, "features = NULL predicts exactly as before the argument existed"), {
    base <- FEATURE_NULL_BASELINE[[label]]
    m <- fit(d, y, uid, x1, x2, test_rate = 0.3, seed = 7, features = NULL)
    expect_null(state_of(m))
    expect_equal(nrow(m$source.data[[1]]), nrow(d) - 3)
    expect_equal(split_test_fingerprint(m), SPLIT_BASELINE$random)
    if (on_baseline_platform()) {
      expect_equal(prediction_fingerprint(add_prediction(d, m)$predicted_value), base[["reg"]], tolerance = 1e-6)
    }
    m <- fit(d, flag, uid, x1, x2, test_rate = 0.3, seed = 7)
    if (on_baseline_platform()) {
      expect_equal(prediction_fingerprint(add_prediction(d, m)$predicted_probability), base[["bin"]], tolerance = 1e-6)
    }
    expect_null(state_of(m))
    expect_equal(nrow(get_feature_spec_description(m)), 0)
  })

  test_that(paste(label, "the feature state ignores the holdout rows (PRD AC3)"), {
    for (target in c("y", "flag", "cls")) {
      fit_t <- function(data) fit(data, !!rlang::sym(target), uid, x1, x2, seed = 7, split = row_split, features = enc)
      d_test_changed <- d
      d_test_changed[[target]][test_uids] <- rev(d_test_changed[[target]][test_uids])
      d_test_changed$city[test_uids] <- "c_only_in_test"
      s <- state_of(fit_t(d))
      expect_equal(s$train_rows, nrow(d) - length(test_uids) - 3, info = target) # 3 rows have NA x1.
      expect_identical(state_of(fit_t(d_test_changed)), s, info = target)
      # Negative control: the same change on training rows does change the state.
      train_uids <- c(2, 4, 6, 7, 9, 10, 11)
      d_train_changed <- d
      d_train_changed[[target]][train_uids] <- rev(d_train_changed[[target]][train_uids])
      d_train_changed$city[train_uids] <- "c_only_in_train"
      expect_false(identical(state_of(fit_t(d_train_changed)), s), info = target)
    }
  })

  test_that(paste(label, "add_prediction re-applies the state: holdout predictions match the training-time test predictions (PRD AC5)"), {
    # uid 3 has NA in x1, so the missing_flag fill of a holdout predictor is part of the comparison.
    na_uids <- sort(c(test_uids, 3))
    na_split <- list(method = "row_ids", test_row_ids = d$.row_id[na_uids])
    m <- fit(d, y, uid, x1, x2, seed = 7, split = na_split, features = c(enc, list(mf_x1, mf_x3)))
    expect_equal(split_test_fingerprint(m), paste(na_uids, collapse = " "))
    expected <- prediction(m, data = "test")
    expect_equal(unname(add_prediction(d[na_uids, ], m)$predicted_value), unname(expected$predicted_value[order(expected$uid)]),
                 tolerance = 1e-8)

    # Multiclass: one target-encoding column per class, and the *_multi augment path.
    m <- fit(d, cls, uid, x1, x2, seed = 7, split = na_split, features = c(enc, list(mf_x1)))
    if (target_encoding) expect_equal(state_of(m)$features[[2]]$output_columns, paste0("city_te_", c("p", "q", "r")))
    p <- add_prediction(d[na_uids, ], m)
    expect_false(any(is.na(p$predicted_label)))
    expected <- prediction(m, data = "test")
    expect_equal(as.character(p$predicted_label), as.character(expected$predicted_label[order(expected$uid)]))
  })

  test_that(paste(label, "add_prediction handles unseen categories and new NAs with the learned fallbacks (PRD AC5)"), {
    m <- fit(d, y, uid, x1, x2, seed = 7, split = row_split, features = c(enc, list(mf_x1, mf_x3)))
    s <- state_of(m)
    new <- d[1:6, ]
    new$city <- c("never_seen", NA, "c1", "never_seen", "c2", NA)
    new$x3[c(1, 4)] <- NA # x3 had no NA in training, so its flag was all FALSE there.
    new$x1[2] <- NA
    p <- add_prediction(new, m)
    expect_equal(nrow(p), 6)
    expect_false(any(is.na(p$predicted_value)))
    expect_equal(p$x3, new$x3) # The user's columns come back untouched.
    manual <- apply_feature_spec(s, new)
    expect_equal(manual$city_freq[c(1, 2, 4, 6)], c(0, 0, 0, 0))
    x3_fill <- Filter(function(f) f$name == "x3_is_na", s$features)[[1]]$learned$fill
    expect_equal(manual$x3[c(1, 4)], rep(x3_fill, 2))
    expect_equal(manual$x3_is_na, c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE))
    # Unseen rows predict exactly like rows whose features were filled in by hand.
    filled <- new
    filled$city[c(1, 2, 4, 6)] <- "never_seen"
    expect_equal(add_prediction(filled, m)$predicted_value, p$predicted_value, tolerance = 1e-8)
  })

  test_that(paste(label, "features keep the same test rows, with and without features (PRD AC2)"), {
    m0 <- fit(d, y, uid, x1, x2, seed = 7, split = row_split)
    m1 <- fit(d, y, uid, x1, x2, seed = 7, split = row_split, features = enc)
    expect_equal(split_test_fingerprint(m1), split_test_fingerprint(m0))
    expect_equal(sort(split_train_uids(m1)), sort(split_train_uids(m0)))
    m0 <- fit(d, y, uid, x1, x2, test_rate = 0.3, seed = 7)
    m1 <- fit(d, y, uid, x1, x2, test_rate = 0.3, seed = 7, features = enc)
    expect_equal(split_test_fingerprint(m1), SPLIT_BASELINE$random)
    expect_equal(split_test_fingerprint(m1), split_test_fingerprint(m0))
  })

  test_that(paste(label, "missing_flag keeps the NA rows the cleanup would drop (PRD 8.1)"), {
    m0 <- fit(d, y, uid, x1, x2, seed = 7)
    m1 <- fit(d, y, uid, x1, x2, seed = 7, features = list(mf_x1))
    expect_equal(nrow(m0$source.data[[1]]), nrow(d) - 3)
    sd <- m1$source.data[[1]]
    expect_equal(nrow(sd), nrow(d))
    expect_false(any(is.na(sd$x1)))
    expect_equal(sort(sd$uid[sd$x1_is_na == 1]), c(3, 17, 40))
    expect_equal(state_of(m1)$train_rows, nrow(d))
    # With a row_ids split, the extra rows are training rows and the test rows stay the same.
    m2 <- fit(d, y, uid, x1, x2, seed = 7, split = row_split, features = list(mf_x1))
    expect_equal(split_test_fingerprint(m2), paste(test_uids, collapse = " "))
    expect_true(all(c(3, 17, 40) %in% split_train_uids(m2)))
  })

  test_that(paste(label, "variable importance and the Features tab name the feature columns"), {
    m <- fit(d, y, uid, x1, x2, seed = 7, test_rate = 0.3, features = c(enc, list(mf_x1)))
    imp <- m %>% tidy_rowwise(model, type = "importance")
    expect_true(all(c("city_freq", "x1_is_na") %in% imp$variable))
    desc <- get_feature_spec_description(m)
    expect_equal(desc$name, vapply(c(enc, list(mf_x1)), function(f) f$name, ""))
    expect_equal(desc$output_columns[[1]], "city_freq")
    expect_equal(get_feature_spec_description(m$model[[1]])$name, desc$name)
  })

  test_that(paste(label, "a model saved with saveRDS predicts the same after readRDS"), {
    m <- fit(d, y, uid, x1, x2, seed = 7, split = row_split, features = c(enc, list(mf_x1)))
    path <- tempfile(fileext = ".rds")
    on.exit(unlink(path))
    saveRDS(m, path)
    expect_equal(add_prediction(d, readRDS(path))$predicted_value, add_prediction(d, m)$predicted_value)
  })

  test_that(paste(label, "a stress-test column name works as a source and in the feature name"), {
    d2 <- d
    d2[[SPLIT_STRESS_COL]][1:6] <- NA
    num_col <- paste0(SPLIT_STRESS_COL, " num")
    d2[[num_col]] <- d2$x3
    d2[[num_col]][c(2, 9)] <- NA
    feats <- list(list(name = paste0(SPLIT_STRESS_COL, "_freq"), kind = "frequency_encoding", source = SPLIT_STRESS_COL),
                  list(name = paste0(num_col, "_is_na"), kind = "missing_flag", source = num_col))
    if (target_encoding) {
      feats <- c(feats, list(list(name = paste0(SPLIT_STRESS_COL, "_te"), kind = "target_encoding", source = SPLIT_STRESS_COL)))
    }
    m <- fit(d2, y, uid, x2, !!rlang::sym(num_col), seed = 7, split = row_split, features = feats)
    sd <- m$source.data[[1]]
    expect_equal(nrow(sd), nrow(d2))
    expect_true(all(vapply(feats, function(f) f$name, "") %in% colnames(sd)))
    p <- add_prediction(d2, m)
    expect_false(any(is.na(p$predicted_value)))
  })

  test_that(paste(label, "features compose with predictor_funs, score_only, SMOTE and Repeat By"), {
    funs <- list(uid = "none", x1 = "none", x2 = "none")
    m <- fit(d, y, uid, x1, x2, predictor_funs = funs, seed = 7, split = row_split, features = c(enc, list(mf_x1)))
    expect_false(any(is.na(add_prediction(d, m)$predicted_value)))

    m_full <- fit(d, y, uid, x1, x2, seed = 7, split = row_split, features = enc)
    m_score <- fit(d, y, uid, x1, x2, seed = 7, split = row_split, features = enc, score_only = TRUE)
    expect_equal(prediction(m_score, data = "test")$predicted_value, prediction(m_full, data = "test")$predicted_value)
    expect_identical(state_of(m_score), state_of(m_full))

    m <- fit(d, flag, uid, x1, x2, seed = 7, test_rate = 0.3, smote = TRUE, features = c(enc, list(mf_x1)))
    expect_false(is.null(state_of(m)))
    expect_false(any(is.na(add_prediction(d, m)$predicted_probability)))

    m <- fit(dplyr::group_by(d, x2), y, uid, x1, seed = 7, split = row_split, features = c(enc, list(mf_x1)))
    expect_equal(nrow(m), 3)
    for (i in seq_len(nrow(m))) {
      expect_equal(m$model[[i]]$feature_spec_state$train_rows,
                   sum(d$x2 == m$x2[i]) - length(intersect(which(d$x2 == m$x2[i]), test_uids)), info = m$x2[i])
    }
    expect_equal(nrow(get_feature_spec_description(m)), 3 * (length(enc) + 1))
  })
}

run_feature_contract_tests("exp_xgboost", function(df, ...) exp_xgboost(df, ..., nrounds = 3))
run_feature_contract_tests("exp_lightgbm", function(df, ...) {
  testthat::skip_if_not_installed("lightgbm")
  exp_lightgbm(df, ..., nrounds = 3)
})
run_feature_contract_tests("exp_catboost", function(df, ...) {
  testthat::skip_if_not_installed("catboost")
  exp_catboost(df, ..., iterations = 3)
}, target_encoding = FALSE)
run_feature_contract_tests("calc_feature_imp", function(df, ...) calc_feature_imp(df, ..., ntree = 5))

test_that("exp_catboost rejects target_encoding, since CatBoost encodes categories itself (PRD 9.2)", {
  testthat::skip_if_not_installed("catboost")
  d <- feature_test_data()
  expect_error(exp_catboost(d, y, uid, x1, iterations = 3,
                            features = list(list(name = "city_te", kind = "target_encoding", source = "city"))),
               "CatBoost encodes categories itself")
})

test_that("features is checked before any model is built", {
  d <- feature_test_data()
  expect_error(exp_xgboost(d, y, uid, x1, features = "city"), "list of feature definitions")
  expect_error(exp_xgboost(d, y, uid, x1, features = list(list(name = "y_freq", kind = "frequency_encoding", source = "y"))),
               "target column")
  expect_error(exp_xgboost(d, y, uid, x1, features = list(list(name = "x2", kind = "frequency_encoding", source = "city"))),
               "already exists")
})
