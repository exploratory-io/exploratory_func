# how to run this test:
# devtools::test(filter="repeated_measures_anova")

context("Repeated Measures ANOVA test")

test_that("exp_anova with repeated measures", {
  df <- afex::obk.long %>% tidyr::pivot_wider(names_from="hour",values_from = "value")
  # 2-way mixed repeated-measures ANOVA case
  model_df <- df %>% exp_anova("value", list("treatment", Measurements=c("1","2","3","4","5")), with_repeated_measures = TRUE)
  res <- model_df %>% tidy_rowwise(model, type="between")
  expect_equal(res$`F Value`, c(409.021729, 5.578327, NA), tolerance=1e-4)
  expect_equal(colnames(res),c("Variable","Sum of Squares","SS Ratio","DF","Mean Square","F Value","P Value","Eta Squared","Partial Eta Squared","Cohen's F","Omega Squared"))
  res <- model_df %>% tidy_rowwise(model, type="within")
  expect_equal(colnames(res),c("Variable","Correction","Sum of Squares","SS Ratio","DF","Mean Square","F Value","Epsilon","P Value","Eta Squared","Partial Eta Squared","Cohen's F","Omega Squared"))
  res <- model_df %>% tidy_rowwise(model, type="pairs")
  expect_equal(colnames(res),c("Group 1","Group 2","Difference","Conf Low","Conf High","Standard Error","DF","t Value","P Value","Method"))
  res <- model_df %>% tidy_rowwise(model, type="pairs_per_variable")
  expect_equal(colnames(res),c("Variable","Group 1","Group 2","Difference","Conf Low","Conf High","Standard Error","DF","t Value","P Value","Method"))
  res <- model_df %>% tidy_rowwise(model, type="emmeans", pairs_adjust="tukey")
  res <- model_df %>% tidy_rowwise(model, type="prob_dist")
  res <- model_df %>% tidy_rowwise(model, type="levene")
  res <- model_df %>% tidy_rowwise(model, type="sphericity")
  expect_equal(colnames(res),c("Variable","W Value","P Value","Method","Result"))
  res <- model_df %>% tidy_rowwise(model, type="shapiro")
  expect_equal(colnames(res),c("W Value","P Value","Method","Rows","Result"))
  res <- model_df %>% tidy_rowwise(model, type="levene", levene_test_center="mean")
  expect_equal(colnames(res),c("F Value","P Value","DF","Residual DF","Method","Result"))
  res <- model_df %>% tidy_rowwise(model, type="data")
  res <- model_df %>% tidy_rowwise(model, type="data_summary")
  # 1-way repeated-measures ANOVA case
  model_df <- df %>% exp_anova("value", list(Measurements=c("1","2","3","4","5")), with_repeated_measures = TRUE)
  res <- model_df %>% tidy_rowwise(model, type="between")
  expect_equal(colnames(res),c("Variable","Sum of Squares","SS Ratio","DF","Mean Square","F Value","P Value","Eta Squared","Partial Eta Squared","Cohen's F","Omega Squared"))
  res <- model_df %>% tidy_rowwise(model, type="within")
  expect_equal(colnames(res),c("Variable","Correction","Sum of Squares","SS Ratio","DF","Mean Square","F Value","Epsilon","P Value","Eta Squared","Partial Eta Squared","Cohen's F","Omega Squared"))
  res <- model_df %>% tidy_rowwise(model, type="pairs")
  res <- model_df %>% tidy_rowwise(model, type="emmeans", pairs_adjust="tukey")
  res <- model_df %>% tidy_rowwise(model, type="prob_dist")
  res <- model_df %>% tidy_rowwise(model, type="levene")
  res <- model_df %>% tidy_rowwise(model, type="sphericity")
  res <- model_df %>% tidy_rowwise(model, type="shapiro")
  res <- model_df %>% tidy_rowwise(model, type="levene", levene_test_center="mean")
  res <- model_df %>% tidy_rowwise(model, type="data")
  res <- model_df %>% tidy_rowwise(model, type="data_summary")
})

test_that("exp_anova with repeated measures does not use the subjects with missing data (tam#42083)", {
  set.seed(2)
  df <- tibble::tibble(g = rep(c("x", "y"), 12), t1 = rnorm(24, 10), t2 = rnorm(24, 11), t3 = rnorm(24, 13))
  complete <- df[-c(3, 8, 12), ]
  df$t2[c(3, 8)] <- NA
  df$g[12] <- NA
  df$t1[c(3, 12)] <- 100 # Noticeable if they are used.
  df$t3[8] <- 100
  times <- c("t1", "t2", "t3")
  run <- function(df, var2, type) {
    # c() is to make exp_anova take the value of the variable rather than its name.
    as.data.frame(df %>% exp_anova("value", c(var2), with_repeated_measures = TRUE, with_interaction = TRUE) %>% tidy_rowwise(model, type = type))
  }
  for (type in c("between", "within", "emmeans", "pairs", "levene", "shapiro", "data_summary", "data")) {
    expect_equal(run(df, list("g", time = times), type), run(complete, list("g", time = times), type), info = type)
    expect_equal(run(df[-12, ], list(time = times), type), run(complete, list(time = times), type), info = type)
  }
  long <- complete %>% dplyr::mutate(id = factor(dplyr::row_number())) %>% tidyr::pivot_longer(dplyr::all_of(times), names_to = "time")
  ss <- summary(aov(value ~ time + Error(id / time), data = long))[["Error: id:time"]][[1]]$`Sum Sq`[1]
  ret <- run(df[-12, ], list(time = times), "within")
  expect_equal(ret$`Sum of Squares`[1], ss, tolerance = 1e-8)
  expect_equal(ret$`Eta Squared`[1], ss / sum((long$value - mean(long$value))^2), tolerance = 1e-8)
})
