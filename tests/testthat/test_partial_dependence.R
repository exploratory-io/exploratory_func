
context("Test partial dependence")

aq_data <- airquality %>%
  readr::type_convert() %>%
  exploratory::clean_data_frame() %>%
  mutate(Ozone_category = format_cut_output(exp_cut(Ozone, breaks = 10, lower.range = NA, upper.range = NA, include.outside.range = TRUE, dig.lab = 10), decimal.digits = 0), .after = ifelse("Ozone" %in% names(.), "Ozone", last_col()))
aq_data <- aq_data %>% mutate(Ozone_char = as.character(Ozone_category))
aq_data <- aq_data %>% mutate(Temp_Over_80 = Temp > 80)

cancer_data <- survival::cancer %>%
  readr::type_convert() %>%
  exploratory::clean_data_frame() %>%
  mutate(Start_Date = as.Date("2020-01-01")) %>%
  mutate(End_Date = Start_Date + lubridate::days(time)) %>%
  mutate(status = str_logical(status-1)) %>%
  mutate(sex_category = factor(case_when(sex == 1 ~ "Male" , TRUE ~ "Female"), levels=c("Female","Male"))) %>%
  mutate(sex_char = as.character(sex_category))

test_that("Test partial dependence by character predictor with random forest", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data %>% calc_feature_imp(`Temp`, `Ozone_char`, target_fun = "none", predictor_funs = list(`Ozone_char`="none"), smote = FALSE, importance_measure = "permutation", pd_with_bin_means = TRUE, test_split_type = "random", test_rate = 0.1)
  res <- model_df %>% rf_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  expect_equal(sort(predicted_df$y_value, decreasing = TRUE), predicted_df$y_value)
})

test_that("Test partial dependence by factor predictor with random forest", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data %>% calc_feature_imp(`Temp`, `Ozone_category`, target_fun = "none", predictor_funs = list(`Ozone_char`="none"), smote = FALSE, importance_measure = "permutation", pd_with_bin_means = TRUE, test_split_type = "random", test_rate = 0.1)
  res <- model_df %>% rf_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  # To verify it is sorted according to the original factor level, check the first level comes first and the last level comes last.
  expect_true(predicted_df$x_value[1] == "1 - 18")
  expect_true(predicted_df$x_value[length(predicted_df$x_value)] == "(Missing)")
})

test_that("Test partial dependence by character predictor with xgboost", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data %>% exp_xgboost(`Temp`, `Ozone_char`, target_fun = "none", predictor_funs = list(`Ozone_char`="none"), smote = FALSE, importance_measure = "permutation", pd_with_bin_means = TRUE, test_split_type = "random", test_rate = 0.1)
  res <- model_df %>% rf_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  expect_equal(sort(predicted_df$y_value, decreasing = TRUE), predicted_df$y_value)
})

test_that("Test partial dependence by factor predictor with xgboost", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data %>% exp_xgboost(`Temp`, `Ozone_category`, target_fun = "none", predictor_funs = list(`Ozone_char`="none"), smote = FALSE, importance_measure = "permutation", pd_with_bin_means = TRUE, test_split_type = "random", test_rate = 0.1)
  res <- model_df %>% rf_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  # To verify it is sorted according to the original factor level, check the first level comes first and the last level comes last.
  expect_true(predicted_df$x_value[1] == "1 - 18")
  expect_true(predicted_df$x_value[length(predicted_df$x_value)] == "(Missing)")
})

test_that("Test partial dependence by character predictor with rpart", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data %>% exp_rpart(`Temp`, `Ozone_char`, target_fun = "none", predictor_funs = list(`Ozone_char`="none"), smote = FALSE, importance_measure = "permutation", pd_with_bin_means = TRUE, test_split_type = "random", test_rate = 0.1)
  res <- model_df %>% rf_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  expect_equal(sort(predicted_df$y_value, decreasing = TRUE), predicted_df$y_value)
})

test_that("Test partial dependence by factor predictor with rpart", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data %>% exp_rpart(`Temp`, `Ozone_category`, target_fun = "none", predictor_funs = list(`Ozone_char`="none"), smote = FALSE, importance_measure = "permutation", pd_with_bin_means = TRUE, test_split_type = "random", test_rate = 0.1)
  res <- model_df %>% rf_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  # To verify it is sorted according to the original factor level, check the first level comes first and the last level comes last.
  expect_true(predicted_df$x_value[1] == "1 - 18")
  expect_true(predicted_df$x_value[length(predicted_df$x_value)] == "(Missing)")
})

test_that("Test partial dependence by character predictor with linear regression", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data %>% build_lm.fast(`Temp`, `Ozone_char`, target_fun = "none", predictor_funs = list(`Ozone_char`="none"), model_type = "lm", importance_measure = "permutation", test_split_type = "random", test_rate = 0.1)
  res <- model_df %>% lm_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  expect_equal(sort(predicted_df$y_value, decreasing = TRUE), predicted_df$y_value)
})

test_that("Test partial dependence by factor predictor with linear regression", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data %>% build_lm.fast(`Temp`, `Ozone_category`, target_fun = "none", predictor_funs = list(`Ozone_char`="none"), model_type = "lm", importance_measure = "permutation", test_split_type = "random", test_rate = 0.1)
  res <- model_df %>% lm_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  # To verify it is sorted according to the original factor level, check the first level comes first and the last level comes last.
  expect_true(predicted_df$x_value[1] == "1 - 18")
  expect_true(predicted_df$x_value[length(predicted_df$x_value)] == "(Missing)")
})

test_that("Test partial dependence by character predictor with logistic regression", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data %>% build_lm.fast(`Temp_Over_80`, `Ozone_char`, target_fun = "none", predictor_funs = list(`Ozone_char`="none"), model_type = "glm", importance_measure = "permutation", test_split_type = "random", test_rate = 0.1, smote=TRUE)
  res <- model_df %>% lm_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  expect_equal(sort(predicted_df$y_value, decreasing = TRUE), predicted_df$y_value)
})

test_that("Test partial dependence by factor predictor with logistic regression", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data %>% build_lm.fast(`Temp_Over_80`, `Ozone_category`, target_fun = "none", predictor_funs = list(`Ozone_char`="none"), model_type = "glm", importance_measure = "permutation", test_split_type = "random", test_rate = 0.1, smote=TRUE)
  res <- model_df %>% lm_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  # To verify it is sorted according to the original factor level, check the first level comes first and the last level comes last.
  expect_true(predicted_df$x_value[1] == "1 - 18")
  expect_true(predicted_df$x_value[length(predicted_df$x_value)] == "(Missing)")
})

test_that("Test partial dependence by character predictor with Cox regression", {
  skip_if_not_installed("mmpf")
  model_df <- cancer_data %>% build_coxph.fast(NULL, `status`, `age`, `sex_char`, predictor_funs = list(`age`="none", `sex`="none"), start_time = `Start_Date`, end_time = `End_Date`, time_unit = "day", test_split_type = "random")
  res <- model_df %>% tidy_rowwise(model, type='partial_dependence')
  predicted_df <- res %>% filter(type=="Prediction")
  expect_true(predicted_df$value[1] == "Male")
})

test_that("Test partial dependence by factor predictor with Cox regression", {
  skip_if_not_installed("mmpf")
  model_df <- cancer_data %>% build_coxph.fast(NULL, `status`, `age`, `sex_category`, predictor_funs = list(`age`="none", `sex`="none"), start_time = `Start_Date`, end_time = `End_Date`, time_unit = "day", test_split_type = "random")
  res <- model_df %>% tidy_rowwise(model, type='partial_dependence')
  predicted_df <- res %>% filter(type=="Prediction")
  expect_true(predicted_df$value[1] == "Female")
})

test_that("Test partial dependence by character predictor with survival forest", {
  skip_if_not_installed("mmpf")
  model_df <- cancer_data %>% exp_survival_forest(NULL, `status`, `age`, `sex_char`, predictor_funs = list(`age`="none", `sex`="none"), start_time = `Start_Date`, end_time = `End_Date`, time_unit = "day", test_split_type = "random")
  res <- model_df %>% tidy_rowwise(model, type='partial_dependence')
  predicted_df <- res %>% filter(type=="Prediction")
  expect_true(predicted_df$value[1] == "Male")
})

test_that("Test partial dependence by factor predictor with survival forest", {
  skip_if_not_installed("mmpf")
  model_df <- cancer_data %>% exp_survival_forest(NULL, `status`, `age`, `sex_category`, predictor_funs = list(`age`="none", `sex`="none"), start_time = `Start_Date`, end_time = `End_Date`, time_unit = "day", test_split_type = "random")
  res <- model_df %>% tidy_rowwise(model, type='partial_dependence')
  predicted_df <- res %>% filter(type=="Prediction")
  expect_true(predicted_df$value[1] == "Female")
})

# tam#41983: a predictor that arrives as a one-column numeric matrix -- e.g. a custom R
# step that assigned base::scale(col) straight into a column without unwrapping it
# (scale() always returns a matrix, even for a single-vector input) -- used to survive
# all the way into mmpf::marginalPrediction() and crash with:
#   "Assertion on 'points' failed: May only contain the following types: {matrix},
#    but element 1 has type 'numeric'."
# preprocess_regression_data_before_sample() must flatten such a column to a plain
# vector before anything else (filtering, modeling, partial dependence) touches it.
aq_data_matrix_col <- aq_data %>% mutate(Temp_scaled = scale(Temp))

test_that("preprocess_regression_data_before_sample flattens a one-column matrix predictor", {
  expect_true(!is.null(dim(aq_data_matrix_col$Temp_scaled))) # sanity check: scale() really made it a matrix.

  out <- expect_silent(
    preprocess_regression_data_before_sample(aq_data_matrix_col, "Ozone", c("Temp_scaled", "Wind"))
  )
  expect_null(dim(out$Temp_scaled))
  expect_true(is.numeric(out$Temp_scaled))
})

test_that("preprocess_regression_data_before_sample flattens a one-column matrix target", {
  out <- expect_silent(
    preprocess_regression_data_before_sample(aq_data_matrix_col, "Temp_scaled", c("Wind"))
  )
  expect_null(dim(out$Temp_scaled))
})

test_that("Test partial dependence does not crash on a one-column matrix predictor (linear regression)", {
  skip_if_not_installed("mmpf")
  model_df <- aq_data_matrix_col %>%
    build_lm.fast(`Ozone`, `Temp_scaled`, `Wind`, target_fun = "none", predictor_funs = list(`Temp_scaled`="none", `Wind`="none"), model_type = "lm", importance_measure = "firm", test_split_type = "random", test_rate = 0.1)
  res <- model_df %>% lm_partial_dependence()
  predicted_df <- res %>% filter(y_name=="Predicted")
  expect_gt(nrow(predicted_df), 0)
})

