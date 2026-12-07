# Shared fixtures for the `split` argument tests of exp_xgboost, exp_lightgbm,
# exp_catboost and calc_feature_imp (tam #41427, PR 1a).

# The PRD's stress-test column name (workflow rule 7).
SPLIT_STRESS_COL <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"

#' Build the 60-row fixture the split tests share.
#' uid is a unique numeric predictor used to fingerprint rows in source.data.
#' x1 has NA in rows 3, 17 and 40, so those rows are dropped by the model cleanup.
#' .row_id is a shuffled id, so a match by position would pick different rows.
split_test_data <- function() {
  set.seed(42)
  n <- 60
  d <- tibble::tibble(uid = as.numeric(1:n), x1 = rnorm(n), x2 = sample(c("a", "b", "c"), n, TRUE), y = rnorm(n))
  d$x1[c(3, 17, 40)] <- NA
  d$flag <- d$y > quantile(d$y, 0.75)
  set.seed(99)
  d$.row_id <- sample(1001:1060)
  d[[SPLIT_STRESS_COL]] <- paste0("g", rep(1:12, each = 5))
  d
}

#' Sorted uid values of the test rows of a model data frame, as one string.
split_test_fingerprint <- function(m) {
  sd <- m$source.data[[1]]
  paste(sort(sd$uid[m$.test_index[[1]]]), collapse = " ")
}

#' uid values of the training (non-test) rows of a model data frame.
split_train_uids <- function(m) {
  sd <- m$source.data[[1]]
  ti <- m$.test_index[[1]]
  if (length(ti) == 0) sd$uid else sd$uid[-ti]
}

# Test rows each model picked with split = NULL BEFORE the split argument existed
# (captured on fix/issue-41427 at e70f5d2f3b with the call in run_split_contract_tests).
# Rows 3, 17 and 40 are NA-dropped, so 57 rows remain and floor(57 * 0.3) = 17 are test rows.
SPLIT_BASELINE <- list(
  random = "2 4 9 13 16 21 22 24 26 28 30 33 42 43 45 52 53",
  ordered = "44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60",
  stratified = "2 10 12 15 20 26 30 33 35 41 42 44 50 53 55 57 60",
  random_maxnrow50 = "4 10 13 14 23 28 29 33 37 42 46 48 49 56 57",
  smote = "2 4 9 13 16 21 22 24 26 28 30 33 42 43 45 52 53"
)

#' Define the split contract tests for one model function.
#' @param label Model name used in test descriptions.
#' @param fit function(df, target, ..., <model args>) that calls the model with a tiny number of rounds.
run_split_contract_tests <- function(label, fit) {
  d <- split_test_data()

  test_that(paste(label, "split = NULL keeps the test rows picked before the split argument existed"), {
    for (tst in c("random", "ordered", "stratified")) {
      m <- fit(d, y, uid, x1, x2, test_rate = 0.3, test_split_type = tst, seed = 7)
      expect_equal(split_test_fingerprint(m), SPLIT_BASELINE[[tst]], info = tst)
    }
    m <- fit(d, y, uid, x1, x2, test_rate = 0.3, test_split_type = "random", seed = 7, max_nrow = 50)
    expect_equal(split_test_fingerprint(m), SPLIT_BASELINE$random_maxnrow50)
    m <- fit(d, flag, uid, x1, x2, test_rate = 0.3, test_split_type = "random", seed = 7,
             smote = TRUE, smote_keep_synthetic = TRUE)
    expect_equal(split_test_fingerprint(m), SPLIT_BASELINE$smote)
  })

  # Test ids avoid the NA-dropped rows 3, 17, 40, so every predictor set keeps them.
  test_uids <- c(1, 5, 8, 20, 33, 47, 59)
  test_ids <- d$.row_id[test_uids]
  row_split <- list(method = "row_ids", test_row_ids = test_ids)

  test_that(paste(label, "row_ids split picks the same test rows whatever the predictors (PRD AC2)"), {
    m1 <- fit(d, y, uid, x1, x2, seed = 7, split = row_split)
    m2 <- fit(d, y, uid, x2, seed = 7, split = row_split)
    expect_equal(split_test_fingerprint(m1), paste(test_uids, collapse = " "))
    expect_equal(split_test_fingerprint(m2), paste(test_uids, collapse = " "))
  })

  test_that(paste(label, "row_ids split never puts a holdout row in the training data (PRD AC3)"), {
    m <- fit(d, y, uid, x1, x2, seed = 7, split = row_split)
    train_uids <- split_train_uids(m)
    expect_length(intersect(train_uids, test_uids), 0)
    # Every surviving non-test row is a training row.
    expect_equal(sort(train_uids), setdiff(d$uid, c(test_uids, 3, 17, 40)))
  })

  test_that(paste(label, "row_ids split skips an id whose row the model cleanup dropped"), {
    # Row 3 has NA in x1, so the cleanup drops it; its id is still a valid id of the input.
    split <- list(method = "row_ids", test_row_ids = c(test_ids, d$.row_id[3]))
    m <- fit(d, y, uid, x1, x2, seed = 7, split = split)
    expect_equal(split_test_fingerprint(m), paste(test_uids, collapse = " "))
  })

  test_that(paste(label, "row_ids split works per group of a grouped (Repeat By) data frame"), {
    m <- fit(dplyr::group_by(d, x2), y, uid, x1, seed = 7, split = row_split)
    for (i in seq_len(nrow(m))) {
      sd <- m$source.data[[i]]
      expected <- sort(intersect(d$uid[d$x2 == m$x2[i]], test_uids))
      expect_equal(sort(sd$uid[m$.test_index[[i]]]), expected, info = as.character(m$x2[i]))
    }
  })

  test_that(paste(label, "row_ids split errors on an id that is not in the data"), {
    expect_error(fit(d, y, uid, x1, x2, seed = 7, split = list(method = "row_ids", test_row_ids = c(test_ids, 99999))),
                 "not found")
  })

  test_that(paste(label, ".row_id never becomes a predictor, even when selected"), {
    m <- fit(d, y, uid, x1, x2, .row_id, seed = 7, split = row_split)
    # source.data keeps every predictor, so a .row_id predictor would show up here.
    expect_false(".row_id" %in% colnames(m$source.data[[1]]))
  })

  test_that(paste(label, ".row_id is dropped from predictor_funs too, and the row_ids split still applies"), {
    funs <- list(uid = "none", x1 = "none", x2 = "none", .row_id = "none")
    m <- fit(d, y, uid, x1, x2, .row_id, predictor_funs = funs, seed = 7, split = row_split)
    expect_equal(split_test_fingerprint(m), paste(test_uids, collapse = " "))
    expect_false(".row_id" %in% colnames(m$source.data[[1]]))
    expect_false(".row_id" %in% m$model[[1]]$orig_predictor_cols)
    expect_false(".row_id" %in% names(m$model[[1]]$predictor_funs))
  })

  test_that(paste(label, "group split uses the raw values of a group column that is also a lumped predictor"), {
    # 12 groups, predictor_n = 2: the predictor keeps 2 levels and lumps the rest into "Other",
    # but the split must still hold out whole raw groups.
    d2 <- d
    d2$gchr <- paste0("g", rep(1:12, each = 5))
    split <- list(method = "group", group_col = "gchr", test_rate = 0.3, seed = 3)
    m <- fit(d2, y, uid, x1, gchr, predictor_n = 2, seed = 7, split = split)
    sd <- m$source.data[[1]]
    ti <- m$.test_index[[1]]
    expect_true("Other" %in% as.character(sd$gchr))
    test_groups <- unique(d2$gchr[sd$uid[ti]])
    train_groups <- unique(d2$gchr[sd$uid[-ti]])
    expect_true(length(test_groups) > 1)
    expect_length(intersect(test_groups, train_groups), 0)
  })

  test_that(paste(label, "group split keeps each group on one side (stress-test column name)"), {
    split <- list(method = "group", group_col = SPLIT_STRESS_COL, test_rate = 0.3, seed = 3)
    m <- fit(d, y, uid, x1, x2, seed = 7, split = split)
    test_groups <- unique(d[[SPLIT_STRESS_COL]][m$source.data[[1]]$uid[m$.test_index[[1]]]])
    train_groups <- unique(d[[SPLIT_STRESS_COL]][split_train_uids(m)])
    expect_true(length(test_groups) > 0)
    expect_length(intersect(test_groups, train_groups), 0)
    expect_false(SPLIT_STRESS_COL %in% colnames(m$source.data[[1]]))
  })

  test_that(paste(label, "group split works when the group column is also a predictor"), {
    # Numeric, so the test rows' unseen group values do not turn into unknown categories.
    d2 <- d
    d2$gnum <- rep(1:12, each = 5)
    split <- list(method = "group", group_col = "gnum", test_rate = 0.3, seed = 3)
    m <- fit(d2, y, uid, x1, x2, gnum, seed = 7, split = split)
    sd <- m$source.data[[1]]
    ti <- m$.test_index[[1]]
    expect_length(intersect(unique(sd$gnum[ti]), unique(sd$gnum[-ti])), 0)
    expect_true("gnum" %in% colnames(sd))
  })

  test_that(paste(label, "column split uses the marked rows"), {
    d2 <- d
    d2$is_test <- d2$uid %in% test_uids
    m <- fit(d2, y, uid, x1, x2, seed = 7, split = list(method = "column", split_col = "is_test"))
    expect_equal(split_test_fingerprint(m), paste(test_uids, collapse = " "))
    expect_false("is_test" %in% colnames(m$source.data[[1]]))
  })

  test_that(paste(label, "column split rejects the split column as a predictor"), {
    d2 <- d
    d2$is_test <- d2$uid %in% test_uids
    expect_error(fit(d2, y, uid, x1, x2, is_test, seed = 7, split = list(method = "column", split_col = "is_test")),
                 "split column `is_test` .* cannot also be a predictor")
  })

  test_that(paste(label, "a test set whose every category is unseen in training gives a clear error"), {
    # The group column is a categorical predictor, so every test row has a level the training rows lack.
    split <- list(method = "group", group_col = SPLIT_STRESS_COL, test_rate = 0.3, seed = 3)
    err <- expect_error(fit(d, y, uid, x1, !!rlang::sym(SPLIT_STRESS_COL), seed = 7, split = split),
                        "No test rows are left")
    expect_match(conditionMessage(err), paste0("`", SPLIT_STRESS_COL, "`"), fixed = TRUE)
  })
}
