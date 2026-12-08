# `nrounds_fixed` argument of exp_xgboost, exp_lightgbm and exp_catboost (tam #41427, PR 1b).
# "Create analytics" retrains an Auto Fit winner with the round count it recorded, so nrounds_fixed = N
# must train exactly N rounds whatever the early stopping arguments say (PRD §8.3, §13).
context("nrounds_fixed argument")

# Pure-noise target: early stopping fires after a couple of rounds, so a run that ignored
# nrounds_fixed would stop well below N.
nrounds_fixed_data <- function() {
  set.seed(11)
  n <- 300
  d <- tibble::tibble(x1 = rnorm(n), x2 = rnorm(n), x3 = sample(c("a", "b", "c"), n, TRUE))
  d$y <- rnorm(n)
  d$flag <- runif(n) > 0.5
  d
}

NROUNDS_FIXED_N <- 37

# Each entry: fit(df, ..., nrounds_fixed) with aggressive early stopping, and rounds(model) read from the booster.
nrounds_fixed_models <- list(
  exp_xgboost = list(
    fit = function(df, ..., watchlist_rate = 0.2) {
      exp_xgboost(df, ..., nrounds = 200, watchlist_rate = watchlist_rate, early_stopping_rounds = 2)
    },
    rounds = function(model) xgboost::xgb.get.num.boosted.rounds(exploratory:::.restore_xgb_handle(model))
  ),
  exp_lightgbm = list(
    fit = function(df, ..., watchlist_rate = 0.2) {
      exp_lightgbm(df, ..., nrounds = 200, watchlist_rate = watchlist_rate, early_stopping_rounds = 2)
    },
    rounds = function(model) model$booster$current_iter()
  ),
  exp_catboost = list(
    fit = function(df, ..., watchlist_rate = 0.2) {
      exp_catboost(df, ..., iterations = 200, watchlist_rate = watchlist_rate, od_wait = 2)
    },
    rounds = function(model) model$booster$tree_count
  )
)

for (label in names(nrounds_fixed_models)) {
  fit <- nrounds_fixed_models[[label]]$fit
  rounds <- nrounds_fixed_models[[label]]$rounds
  d <- nrounds_fixed_data()

  test_that(paste(label, "early stopping fires without nrounds_fixed (control)"), {
    m <- fit(d, y, x1, x2, x3, test_rate = 0.3, seed = 7)
    expect_lt(rounds(m$model[[1]]), NROUNDS_FIXED_N)
  })

  for (wr in c(0, 0.2)) {
    test_that(paste(label, "nrounds_fixed trains exactly that many rounds despite early stopping, watchlist_rate =", wr), {
      for (target in c("y", "flag")) {
        m <- fit(d, !!rlang::sym(target), x1, x2, x3, test_rate = 0.3, seed = 7, watchlist_rate = wr,
                 nrounds_fixed = NROUNDS_FIXED_N)
        model <- m$model[[1]]
        expect_equal(rounds(model), NROUNDS_FIXED_N, info = target)
        expect_equal(nrow(model$evaluation_log), NROUNDS_FIXED_N, info = target)
      }
    })
  }

  test_that(paste(label, "nrounds_fixed trains on every training row (no watchlist hold-out)"), {
    m1 <- fit(d, y, x1, x2, x3, test_rate = 0.3, seed = 7, watchlist_rate = 0.2, nrounds_fixed = 5)
    m2 <- fit(d, y, x1, x2, x3, test_rate = 0.3, seed = 7, watchlist_rate = 0, nrounds_fixed = 5)
    expect_equal(m1$model[[1]]$prediction_test, m2$model[[1]]$prediction_test)
  })

  test_that(paste(label, "nrounds_fixed must be one whole number of at least 1"), {
    for (bad in list("10", 1.5, 0, -3, NA_real_, c(5, 6), Inf)) {
      expect_error(fit(d, y, x1, x2, nrounds_fixed = bad), "nrounds_fixed", info = deparse(bad))
    }
  })

  test_that(paste(label, "nrounds_fixed accepts an integer"), {
    m <- fit(d, y, x1, x2, seed = 7, nrounds_fixed = 4L)
    expect_equal(rounds(m$model[[1]]), 4)
  })
}
