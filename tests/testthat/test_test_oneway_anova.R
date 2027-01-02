# Test One-way ANOVA.
context("Test One-way ANOVA")



test_that("Test output between aov and oneway.test with equal variance", {
  # This test is to check if the output of aov and oneway.test with equal variance are the same.
  # This is to make sure that the output of exp_anova is correct.

  # Create sample data
  set.seed(123)  # For reproducibility
  data <- data.frame(
      group = factor(rep(c("A", "B", "C"), each = 10)),
      value = c(
          rnorm(10, mean = 10, sd = 2),  # Group A
          rnorm(10, mean = 12, sd = 2),  # Group B
          rnorm(10, mean = 15, sd = 2)   # Group C
      )
  )

  # Run both tests
  aov_result <- aov(value ~ group, data = data)
  aov_summary <- summary(aov_result)[[1]]
  aov_f_value <- unname(aov_summary$`F value`[1])  # Remove names attribute
  aov_p_value <- unname(aov_summary$`Pr(>F)`[1])   # Remove names attribute

  oneway_result <- oneway.test(value ~ group, data = data, var.equal = TRUE)
  oneway_f_value <- as.numeric(oneway_result$statistic)
  oneway_p_value <- oneway_result$p.value

  # Check if the F value and p value are the same.
  expect_equal(aov_f_value, oneway_f_value)
  expect_equal(aov_p_value, oneway_p_value)
})

test_that("Test One-way ANOVA", {
  # Set seed for reproducibility
  set.seed(123)

  # Create base data frame
  n <- 1000  # Total number of rows

  # Create group variable with 2 categories and scattered NAs
  groups <- sample(c("Group A", "Group B", NA), n, replace = TRUE, prob = c(0.4, 0.4, 0.2))

  # Create numeric values with scattered NAs
  values <- rnorm(n, mean = 10, sd = 2)  # Generate random normal values
  na_positions_values <- sample(1:n, 100)  # Select 100 random positions for NA (keeping 10% NA rate)
  values[na_positions_values] <- NA

  # Create facet variable with 2 categories and scattered NAs
  facets <- sample(c("Facet 1", "Facet 2", NA), n, replace = TRUE, prob = c(0.4, 0.4, 0.2))

  # Combine into data frame
  test_df <- data.frame(
    group = groups,
    value = values,
    facet = facets
  )

  #
  # var.equal=FALSE
  #

  # Model creation
  ret <- test_df %>% dplyr::mutate(`group` = forcats::fct_lump(factor(`group`), n=20, other_level = "Others", ties.method ="first")) %>%
    exp_anova(`value`, `group`)

  # Post-hoc test
  ret.pairs <- ret %>% tidy_rowwise(model, type="pairs", pairs_adjust="tukey")
  expect_equal(colnames(ret.pairs), 
              c("Group 1", "Group 2", "Difference", "Conf Low", "Conf High", 
                "Standard Error", "DF", "t Value", "P Value", "Method"))
  expect_equal(ret.pairs$Difference, 0.235, tolerance = 0.001)
  expect_equal(ret.pairs$`P Value`, 0.115, tolerance = 0.001)
  expect_equal(ret.pairs$DF, 720)

  ret.pairs <- ret %>% tidy_rowwise(model, type="pairs", pairs_adjust="bonferroni")
  expect_equal(colnames(ret.pairs), 
              c("Group 1", "Group 2", "Difference", "Conf Low", "Conf High", 
                "Standard Error", "DF", "t Value", "P Value", "Method"))
  expect_equal(ret.pairs$Difference, 0.235, tolerance = 0.001)
  expect_equal(ret.pairs$`P Value`, 0.115, tolerance = 0.001)
  expect_equal(ret.pairs$DF, 720)

  ret.model <- ret %>% tidy_rowwise(model, type="model")
  expect_equal(colnames(ret.model),
              c("Type of Variance", "Sum of Squares", "SS Ratio", "DF", "Mean Square", 
                "F Value", "P Value", "Power", "Type 2 Error", "Rows", 
                "Eta Squared", "Partial Eta Squared", "Cohen's F", "Omega Squared"))
  expect_equal(ret.model$`F Value`[1], 2.50, tolerance = 0.01)
  expect_equal(ret.model$`P Value`[1], 0.114, tolerance = 0.001)
  expect_equal(ret.model$Power[1], 0.347, tolerance = 0.001)


  ret.shapiro <- ret %>% tidy_rowwise(model, type="shapiro", shapiro_seed=)
  expect_equal(colnames(ret.shapiro),
              c("W Value", "P Value", "Method", "Rows", "Result"))
  expect_equal(unname(ret.shapiro$`W Value`), 0.997, tolerance = 0.001)
  expect_equal(unname(ret.shapiro$`P Value`), 0.137, tolerance = 0.001)
  expect_equal(ret.shapiro$Rows, 722) # Rows with NA category are not included.
  expect_equal(ret.shapiro$Result, "Normality assumption is valid.")

  ret.prob_dist <- ret %>% tidy_rowwise(model, type="prob_dist")
  expect_true("p.value" %in% colnames(ret.prob_dist))
  expect_equal(nrow(ret.prob_dist), 1002)
  expect_equal(ncol(ret.prob_dist), 7)

  # With group_by
  ret <- test_df %>% 
    dplyr::mutate(`facet` = forcats::fct_lump(factor(`facet`), n=20, other_level = "Others", ties.method ="first")) %>%
    dplyr::mutate(`group` = forcats::fct_lump(factor(`group`), n=20, other_level = "Others", ties.method ="first")) %>%
    group_by(`facet`) %>%
    exp_anova(`value`, `group`)

  # Post-hoc test
  ret.pairs <- ret %>% tidy_rowwise(model, type="pairs", pairs_adjust="tukey")
  expect_equal(colnames(ret.pairs), 
              c("facet", "Group 1", "Group 2", "Difference", "Conf Low", "Conf High", 
                "Standard Error", "DF", "t Value", "P Value", "Method"))
  expect_equal(nrow(ret.pairs), 3)  # One for each facet level
  expect_equal(ret.pairs$Difference, c(0.243, 0.268, 0.125), tolerance = 0.001)
  expect_equal(ret.pairs$`P Value`, c(0.328, 0.255, 0.686), tolerance = 0.001)
  expect_equal(ret.pairs$DF, c(275, 282, 159))

  ret.pairs <- ret %>% tidy_rowwise(model, type="pairs", pairs_adjust="bonferroni")
  expect_equal(colnames(ret.pairs), 
              c("facet", "Group 1", "Group 2", "Difference", "Conf Low", "Conf High", 
                "Standard Error", "DF", "t Value", "P Value", "Method"))
  expect_equal(nrow(ret.pairs), 3)  # One for each facet level
  expect_equal(ret.pairs$Difference, c(0.243, 0.268, 0.125), tolerance = 0.001)
  expect_equal(ret.pairs$`P Value`, c(0.326, 0.252, 0.684), tolerance = 0.005)
  expect_equal(ret.pairs$DF, c(275, 282, 159))

  ret.model <- ret %>% tidy_rowwise(model, type="model")
  expect_equal(colnames(ret.model),
              c("facet", "Type of Variance", "Sum of Squares", "SS Ratio", "DF", "Mean Square", 
                "F Value", "P Value", "Power", "Type 2 Error", "Rows", 
                "Eta Squared", "Partial Eta Squared", "Cohen's F", "Omega Squared"))
  expect_equal(nrow(ret.model), 9)  # 3 rows for each facet level
  expect_equal(ret.model$`F Value`[c(1,4,7)], c(0.966, 1.31, 0.166), tolerance = 0.01)
  expect_equal(ret.model$Power[c(1,4,7)], c(0.1641, 0.1988, 0.0691), tolerance = 0.001)


  ret.shapiro <- ret %>% tidy_rowwise(model, type="shapiro", shapiro_seed=)
  expect_equal(colnames(ret.shapiro),
              c("facet", "W Value", "P Value", "Method", "Rows", "Result"))
  expect_equal(nrow(ret.shapiro), 3)
  expect_equal(unname(ret.shapiro$`W Value`), c(0.992, 0.994, 0.995), tolerance = 0.001)
  expect_equal(unname(ret.shapiro$`P Value`), c(0.161, 0.292, 0.833), tolerance = 0.001)
  expect_equal(ret.shapiro$Result, rep("Normality assumption is valid.", 3))

  ret.prob_dist <- ret %>% tidy_rowwise(model, type="prob_dist")
  expect_true("p.value" %in% colnames(ret.prob_dist))
  expect_equal(nrow(ret.prob_dist), 3006)  # 1002 rows for each facet level
  expect_equal(ncol(ret.prob_dist), 8)  # Including facet column

  #
  # var.equal=TRUE
  #

  # Model creation
  ret <- test_df %>% dplyr::mutate(`group` = forcats::fct_lump(factor(`group`), n=20, other_level = "Others", ties.method ="first")) %>%
  exp_anova(`value`, `group`, var.equal=TRUE)

  # Post-hoc test with var.equal=TRUE
  ret.pairs <- ret %>% tidy_rowwise(model, type="pairs", pairs_adjust="tukey")
  expect_equal(colnames(ret.pairs), 
              c("Group 1", "Group 2", "Difference", "Conf Low", "Conf High", 
                "Standard Error", "DF", "t Value", "P Value", "Method"))
  expect_equal(ret.pairs$Difference, 0.235, tolerance = 0.001)
  expect_equal(ret.pairs$`P Value`, 0.114, tolerance = 0.001)
  expect_equal(ret.pairs$DF, 720)

  ret.pairs <- ret %>% tidy_rowwise(model, type="pairs", pairs_adjust="bonferroni")
  expect_equal(colnames(ret.pairs), 
              c("Group 1", "Group 2", "Difference", "Conf Low", "Conf High", 
                "Standard Error", "DF", "t Value", "P Value", "Method"))
  expect_equal(ret.pairs$Difference, 0.235, tolerance = 0.001)
  expect_equal(ret.pairs$`P Value`, 0.114, tolerance = 0.001)
  expect_equal(ret.pairs$DF, 720)

  ret.model <- ret %>% tidy_rowwise(model, type="model")
  expect_equal(colnames(ret.model),
              c("Type of Variance", "Sum of Squares", "SS Ratio", "DF", "Mean Square", 
                "F Value", "P Value", "Power", "Type 2 Error", "Rows", 
                "Eta Squared", "Partial Eta Squared", "Cohen's F", "Omega Squared"))
  expect_equal(ret.model$`F Value`[1], 2.50, tolerance = 0.01)
  expect_equal(ret.model$`P Value`[1], 0.114, tolerance = 0.001)
  expect_equal(ret.model$Power[1], 0.347, tolerance = 0.001)


  ret.shapiro <- ret %>% tidy_rowwise(model, type="shapiro", shapiro_seed=)
  expect_equal(colnames(ret.shapiro),
              c("W Value", "P Value", "Method", "Rows", "Result"))
  expect_equal(unname(ret.shapiro$`W Value`), 0.997, tolerance = 0.001)
  expect_equal(unname(ret.shapiro$`P Value`), 0.167, tolerance = 0.001)
  expect_equal(ret.shapiro$Rows, 722) # Rows with NA category are not included.
  expect_equal(ret.shapiro$Result, "Normality assumption is valid.")

  ret.prob_dist <- ret %>% tidy_rowwise(model, type="prob_dist")
  expect_true("p.value" %in% colnames(ret.prob_dist))
  expect_equal(nrow(ret.prob_dist), 1002)
  expect_equal(ncol(ret.prob_dist), 7)

  # With group_by
  ret <- test_df %>% 
    dplyr::mutate(`facet` = forcats::fct_lump(factor(`facet`), n=20, other_level = "Others", ties.method ="first")) %>%
    dplyr::mutate(`group` = forcats::fct_lump(factor(`group`), n=20, other_level = "Others", ties.method ="first")) %>%
    group_by(`facet`) %>%
    exp_anova(`value`, `group`, var.equal=TRUE)

  # Post-hoc test
  ret.pairs <- ret %>% tidy_rowwise(model, type="pairs", pairs_adjust="tukey")
  expect_equal(colnames(ret.pairs), 
              c("facet", "Group 1", "Group 2", "Difference", "Conf Low", "Conf High", 
                "Standard Error", "DF", "t Value", "P Value", "Method"))
  expect_equal(nrow(ret.pairs), 3)  # One for each facet level
  expect_equal(ret.pairs$Difference, c(0.243, 0.268, 0.125), tolerance = 0.001)
  expect_equal(ret.pairs$`P Value`, c(0.326, 0.252, 0.684), tolerance = 0.005)
  expect_equal(ret.pairs$DF, c(275, 282, 159))

  ret.pairs <- ret %>% tidy_rowwise(model, type="pairs", pairs_adjust="bonferroni")
  expect_equal(colnames(ret.pairs), 
              c("facet", "Group 1", "Group 2", "Difference", "Conf Low", "Conf High", 
                "Standard Error", "DF", "t Value", "P Value", "Method"))
  expect_equal(nrow(ret.pairs), 3)  # One for each facet level
  expect_equal(ret.pairs$Difference, c(0.243, 0.268, 0.125), tolerance = 0.001)
  expect_equal(ret.pairs$`P Value`, c(0.326, 0.252, 0.684), tolerance = 0.005)
  expect_equal(ret.pairs$DF, c(275, 282, 159))

  ret.model <- ret %>% tidy_rowwise(model, type="model")
  expect_equal(colnames(ret.model),
              c("facet", "Type of Variance", "Sum of Squares", "SS Ratio", "DF", "Mean Square", 
                "F Value", "P Value", "Power", "Type 2 Error", "Rows", 
                "Eta Squared", "Partial Eta Squared", "Cohen's F", "Omega Squared"))
  expect_equal(nrow(ret.model), 9)  # 3 rows for each facet level
  expect_equal(ret.model$`F Value`[c(1,4,7)], c(0.969, 1.32, 0.166), tolerance = 0.01)
  expect_equal(ret.model$Power[c(1,4,7)], c(0.1641, 0.1988, 0.0691), tolerance = 0.001)

  ret.shapiro <- ret %>% tidy_rowwise(model, type="shapiro", shapiro_seed=)
  expect_equal(colnames(ret.shapiro),
              c("facet", "W Value", "P Value", "Method", "Rows", "Result"))
  expect_equal(nrow(ret.shapiro), 3)
  expect_equal(unname(ret.shapiro$`W Value`), c(0.993, 0.994, 0.995), tolerance = 0.001)
  expect_equal(unname(ret.shapiro$`P Value`), c(0.200, 0.259, 0.898), tolerance = 0.001)
  expect_equal(ret.shapiro$Result, rep("Normality assumption is valid.", 3))

  ret.prob_dist <- ret %>% tidy_rowwise(model, type="prob_dist")
  expect_true("p.value" %in% colnames(ret.prob_dist))
  expect_equal(nrow(ret.prob_dist), 3006)  # 1002 rows for each facet level
  expect_equal(ncol(ret.prob_dist), 8)  # Including facet column
})

test_that("One-way ANOVA with equal variances when a level loses all its rows to target NAs (tam#39339)", {
  set.seed(1)
  data <- data.frame(y = rnorm(60), g = rep(c("A", "B", "C"), 20))
  data$y[data$g == "C"] <- NA # All the values of the target for level C are NA.

  ret <- data %>% exp_anova(y, g, var.equal = TRUE)
  ret.model <- ret %>% tidy_rowwise(model, type = "model")

  aov_summary <- summary(aov(y ~ g, data = data[!is.na(data$y), ]))[[1]]
  expect_equal(ret.model$`Type of Variance`, c("g", "(Residuals)", "(Total)"))
  # Group row and residuals row. Compare with aov, which does not count the empty level.
  expect_equal(ret.model$DF[1:2], aov_summary$Df, tolerance = 1e-8)
  expect_equal(ret.model$DF[3], 39)
  expect_equal(ret.model$`Sum of Squares`[1:2], aov_summary$`Sum Sq`, tolerance = 1e-8)
  expect_equal(ret.model$`Sum of Squares`[3], sum(aov_summary$`Sum Sq`), tolerance = 1e-8)
  expect_equal(ret.model$`Mean Square`[1:2], aov_summary$`Mean Sq`, tolerance = 1e-8)
  expect_equal(ret.model$`F Value`[1], aov_summary$`F value`[1], tolerance = 1e-8)
  expect_equal(ret.model$`P Value`[1], aov_summary$`Pr(>F)`[1], tolerance = 1e-8)

  # Post-hoc test works with the remaining levels, and the empty level is absent.
  ret.pairs <- ret %>% tidy_rowwise(model, type = "pairs")
  expect_equal(nrow(ret.pairs), 1)
  expect_equal(c(ret.pairs$`Group 1`, ret.pairs$`Group 2`), c("A", "B"))
})

test_that("One-way ANOVA with equal variances when a level loses all its rows to outlier removal (tam#39339)", {
  set.seed(2)
  data <- data.frame(y = c(rnorm(20), rnorm(20, mean = 1), c(1000, 1001, 1002, 1000, 1001, 1002)),
                     g = c(rep("A", 20), rep("B", 20), rep("C", 6)))
  data$y[1:3] <- NA
  ret <- data %>% exp_anova(y, g, var.equal = TRUE, outlier_filter_type = "iqr", outlier_filter_threshold = 1.5)
  ret.model <- ret %>% tidy_rowwise(model, type = "model")
  model_df <- ret$model[[1]]
  analyzed <- model_df$lm.model$model # Rows actually analyzed. Columns are renamed internally: 1st is the target, 2nd is the group.
  expect_equal(nrow(analyzed), 37)
  expect_equal(nlevels(factor(analyzed[[2]])), 2) # Level C is gone by the outlier removal.
  aov_summary <- summary(aov(analyzed[[1]] ~ factor(analyzed[[2]])))[[1]]
  expect_equal(ret.model$DF[1:2], aov_summary$Df, tolerance = 1e-8)
  expect_equal(ret.model$`Sum of Squares`[1:2], aov_summary$`Sum Sq`, tolerance = 1e-8)
  expect_equal(ret.model$`Mean Square`[1:2], aov_summary$`Mean Sq`, tolerance = 1e-8)
})

test_that("One-way ANOVA with equal variances and all levels present is unchanged by tam#39339 fix", {
  set.seed(1)
  data <- data.frame(y = rnorm(60), g = rep(c("A", "B", "C"), 20))
  ret.model <- data %>% exp_anova(y, g, var.equal = TRUE) %>% tidy_rowwise(model, type = "model")
  aov_summary <- summary(aov(y ~ g, data = data))[[1]]
  expect_equal(ret.model$DF[1:2], aov_summary$Df, tolerance = 1e-8)
  expect_equal(ret.model$`Sum of Squares`[1:2], aov_summary$`Sum Sq`, tolerance = 1e-8)
  expect_equal(ret.model$`Mean Square`[1:2], aov_summary$`Mean Sq`, tolerance = 1e-8)
})

test_that("One-way ANOVA with unequal variances is not affected by an empty level (tam#39339)", {
  set.seed(1)
  data <- data.frame(y = rnorm(60), g = rep(c("A", "B", "C"), 20))
  data$y[data$g == "C"] <- NA
  ret.model <- data %>% exp_anova(y, g, var.equal = FALSE) %>% tidy_rowwise(model, type = "model")
  ow <- oneway.test(y ~ g, data = data[!is.na(data$y), ], var.equal = FALSE)
  expect_equal(ret.model$`F Value`[1], unname(ow$statistic), tolerance = 1e-8)
  expect_equal(ret.model$`P Value`[1], ow$p.value, tolerance = 1e-8)
  expect_equal(ret.model$DF[1], 1)
  expect_equal(ret.model$DF[2], unname(ow$parameter[2]), tolerance = 1e-8)
  expect_false(any(is.na(ret.model$`Sum of Squares`[1:3])))
})

test_that("One-way ANOVA with unequal variances reports unweighted sum of squares and effect sizes (tam#42083)", {
  set.seed(3)
  # Unbalanced groups with different variances.
  data <- data.frame(y = c(rnorm(8, 5, 1), rnorm(20, 7, 4), rnorm(35, 6, 2)), g = rep(c("a", "b", "c"), c(8, 20, 35)))

  check <- function(data) {
    ret <- data %>% exp_anova(y, g, var.equal = FALSE) %>% tidy_rowwise(model, type = "model")
    aov_summary <- summary(aov(y ~ g, data = data))[[1]]
    ss <- aov_summary$`Sum Sq`
    ms_error <- aov_summary$`Mean Sq`[2]
    expect_equal(ret$`Sum of Squares`, c(ss, sum(ss)), tolerance = 1e-8)
    expect_equal(ret$`SS Ratio`, c(ss, sum(ss)) / sum(ss), tolerance = 1e-8)
    expect_equal(ret$`Mean Square`[1], aov_summary$`Mean Sq`[1], tolerance = 1e-8)
    expect_equal(ret$`Eta Squared`[1], ss[1] / sum(ss), tolerance = 1e-8)
    expect_equal(ret$`Partial Eta Squared`[1], ss[1] / sum(ss), tolerance = 1e-8)
    expect_equal(ret$`Cohen's F`[1], sqrt(ss[1] / ss[2]), tolerance = 1e-8)
    expect_equal(ret$`Omega Squared`[1], (ss[1] - aov_summary$Df[1] * ms_error) / (sum(ss) + ms_error), tolerance = 1e-8)
    # The test itself stays Welch's.
    ow <- oneway.test(y ~ g, data = data, var.equal = FALSE)
    expect_equal(ret$`F Value`[1], unname(ow$statistic), tolerance = 1e-8)
    expect_equal(ret$DF[1:2], unname(ow$parameter), tolerance = 1e-8)
    expect_equal(ret$`P Value`[1], ow$p.value, tolerance = 1e-8)
  }
  check(data)
  check(data %>% dplyr::mutate(y = y / 100)) # Effect sizes do not depend on the unit.
  check(data %>% dplyr::filter(g != "c")) # 2 groups.
})

test_that("One-way ANOVA does not use the rows whose category is NA (tam#42083)", {
  data <- datasets::ToothGrowth %>% dplyr::mutate(dose = as.character(dose), supp = as.character(supp))
  # c() is to make exp_anova take the value of the variable rather than its name.
  expect_same_as_complete <- function(data, category, ...) {
    complete <- data[!is.na(data[[category]]), ]
    for (type in c("model", "emmeans", "pairs", "levene", "shapiro", "data_summary", "data")) {
      actual <- data %>% exp_anova("len", c(category), ...) %>% tidy_rowwise(model, type = type)
      expected <- complete %>% exp_anova("len", c(category), ...) %>% tidy_rowwise(model, type = type)
      expect_equal(as.data.frame(actual), as.data.frame(expected), info = type)
    }
  }
  for (var.equal in c(TRUE, FALSE)) {
    for (rows in list(c(1, 5, 22, 30, 41, 60), 7)) { # 6 rows, and only 1 row with NA category.
      na_data <- data
      na_data$dose[rows] <- NA
      na_data$supp[rows] <- NA
      na_data$len[rows] <- 200 # Far from the other rows, so that it is noticeable if they are used.
      expect_same_as_complete(na_data, "dose", var.equal = var.equal)
      expect_same_as_complete(na_data, "supp", var.equal = var.equal) # 2 groups.
      expect_same_as_complete(na_data, "dose", var.equal = var.equal, power = 0.8)

      ret <- na_data %>% exp_anova(len, dose, var.equal = var.equal) %>% tidy_rowwise(model, type = "model")
      ss <- summary(aov(len ~ dose, data = na_data))[[1]]$`Sum Sq`
      expect_equal(ret$`Sum of Squares`, c(ss, sum(ss)), tolerance = 1e-8)
      expect_equal(ret$`Eta Squared`[1], ss[1] / sum(ss), tolerance = 1e-8)
      expect_equal(ret$Rows[1], 60 - length(rows))
    }
  }
})

test_that("2-way ANOVA and ANCOVA do not use the rows with NA in a category or a covariate (tam#42083)", {
  set.seed(1)
  data <- datasets::ToothGrowth %>% dplyr::mutate(dose = as.character(dose), supp = as.character(supp),
                                                  cov1 = rnorm(60), cov2 = rnorm(60) + len / 10)
  rows <- c(1, 5, 22, 30, 41, 60)
  expect_same_as_complete <- function(na_cols, var2, covariates = NULL, with_interaction = FALSE) {
    na_data <- data
    for (i in seq_along(na_cols)) { # Different rows for each column.
      na_data[[na_cols[i]]][rows + i - 1 - (rows == 60) * (i - 1) * 2] <- NA
    }
    complete <- na_data[stats::complete.cases(na_data), ]
    na_data$len[!stats::complete.cases(na_data)] <- 200 # Noticeable if they are used.
    run <- function(df, type) {
      as.data.frame(df %>% exp_anova("len", c(var2), covariates = covariates, with_interaction = with_interaction) %>%
                      tidy_rowwise(model, type = type))
    }
    for (type in c("model", "emmeans", "pairs", "levene", "shapiro", "data_summary", "data")) {
      expect_equal(run(na_data, type), run(complete, type), info = paste(c(na_cols, type), collapse = " "))
    }
    ret <- run(na_data, "model")
    fml <- as.formula(paste("len ~", paste(c(var2, covariates), collapse = if (with_interaction) "*" else "+")))
    contrasts <- stats::setNames(rep(list("contr.helmert"), length(var2)), var2)
    ss3 <- car::Anova(lm(fml, data = complete, contrasts = contrasts), type = "III")$`Sum Sq`[-1]
    total <- sum((complete$len - mean(complete$len))^2)
    expect_equal(ret$`Sum of Squares`, c(ss3, total), tolerance = 1e-8)
    expect_equal(head(ret$`Eta Squared`, -2), head(ss3, -1) / total, tolerance = 1e-8)
  }
  expect_same_as_complete("dose", c("dose", "supp"))
  expect_same_as_complete(c("dose", "supp"), c("dose", "supp"), with_interaction = TRUE)
  expect_same_as_complete("dose", "dose", covariates = "cov1")
  expect_same_as_complete("cov1", "dose", covariates = "cov1", with_interaction = TRUE)
  expect_same_as_complete(c("dose", "cov1", "cov2"), "dose", covariates = c("cov1", "cov2"))
})
