# tam#41427: the saved result says HOW the run ended, so a reopened project can tell a Stop
# from the time limit from a run that used all its trials (end_reason: "trials_done",
# "time_limit", "stopped"), and tidy_auto_fit exposes it in summary_numbers.

end_reason_data <- function() {
  set.seed(321)
  data.frame(target = rnorm(60), x = rnorm(60), z = rnorm(60))
}

run_end_reason <- function(...) {
  args <- list(models = "xgboost", test_rate = 0.2, cv_folds = 3, trials_per_model = 1,
               automatic_features = character(0), feature_selection = "none", time_limit = 60, seed = 11)
  args <- utils::modifyList(args, list(...))
  rlang::exec(exp_auto_fit, df = end_reason_data(), target = rlang::sym("target"),
              rlang::sym("x"), rlang::sym("z"), !!!args)
}

test_that("end_reason is trials_done when every trial ran inside the limit", {
  result <- run_end_reason()
  expect_identical(result$end_reason, "trials_done")
  expect_false(result$cancelled)
})

test_that("end_reason is time_limit when the limit stops the run before the trials end", {
  result <- run_end_reason(time_limit = 1e-6)
  expect_identical(result$end_reason, "time_limit")
})

test_that("end_reason is stopped when the user's stop signal ends the run, after some candidates", {
  calls <- 0L
  result <- run_end_reason(trials_per_model = 3, cancel_callback = function() {
    calls <<- calls + 1L
    calls > 2L
  })
  expect_identical(result$end_reason, "stopped")
  expect_gt(nrow(result$leaderboard), 0)
  expect_lt(nrow(result$leaderboard), 4)
})

test_that("a stop before anything ran is stopped, and the stop wins over an elapsed limit", {
  expect_identical(run_end_reason(cancel_callback = function() TRUE)$end_reason, "stopped")
  expect_identical(run_end_reason(time_limit = 1e-6, cancel_callback = function() TRUE)$end_reason, "stopped")
})

test_that("a partial result (the job was killed or stopped before it finished) is stopped", {
  expect_identical(auto_fit_partial_result(list())$end_reason, "stopped")
})

test_that("summary_numbers carries the end_reason row last, with the code as its text", {
  for (reason in c("trials_done", "time_limit", "stopped")) {
    x <- run_end_reason()
    x$end_reason <- reason
    out <- tidy_auto_fit(x, type = "summary_numbers", pretty.name = FALSE)
    expect_identical(out$key, c("winner", "cv_score", "test_score", "improvement", "candidates_and_time", "end_reason"))
    expect_identical(out$value_text[[6]], reason)
    expect_true(is.na(out$value[[6]]))
    ja <- tidy_auto_fit(x, type = "summary_numbers", pretty.name = FALSE, language = "ja")
    expect_identical(ja$value_text[[6]], reason) # The code is not translated: tam reads it.
  }
})

test_that("a result from an older package (no end_reason) gets no end_reason row", {
  x <- run_end_reason()
  x$end_reason <- NULL
  out <- tidy_auto_fit(x, type = "summary_numbers", pretty.name = FALSE)
  expect_identical(out$key, c("winner", "cv_score", "test_score", "improvement", "candidates_and_time"))
})
