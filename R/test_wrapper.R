
# Generates data for t distribution probability density with critical section and statistic
# to depict a result of a t-test.
generate_ttest_density_data <- function(t, p.value, df, sig_level = 0.05, alternative = "two.sided") {
  l <- max(5, abs(t)*1.1) # limit of x for the data we generate here.

  x <- seq(from=-l,to=l,by=l/500 )
  ret <- tibble::tibble(x=x, y=dt(x, df=df))

  ret2 <- tibble::tibble(x=t, y=dt(x, df=df), statistic=TRUE, p.value=p.value[1])
  ret <- bind_rows(ret, ret2)

  if (alternative == "two.sided") {
    tt <- qt(1-sig_level/2, df=df) # Threshold t for critical section.
    ret <- ret %>% mutate(critical=(x>=tt|x<=-tt))
  }
  else if (alternative == "greater") {
    tt <- qt(1-sig_level, df=df) # Threshold t for critical section.
    ret <- ret %>% mutate(critical=(x>=tt))
  }
  else { # alternative == "less"
    tt <- qt(sig_level, df=df) # Threshold t for critical section.
    ret <- ret %>% mutate(critical=(x<=tt))
  }
  ret <- ret %>% mutate(df=df)
  ret
}

# Generates data for t distribution probability density to depict the power analysis.
generate_ttest_density_data_for_power <- function(d, n1, n2, t, df, sig_level = 0.05, alternative = "two.sided", paired = TRUE) {
  if (!paired) {
    ncp <- d * (1/sqrt(1/n1 + 1/n2))
  }
  else {
    ncp <- d * sqrt(n1) # Paired case. Assuming n1 == n2.
  }

  # Cover 3.5 sd of the both distributions.
  if (alternative == "less") {
    start <- -ncp-3.5
    end <- 3.5
  }
  else {
    start <- -3.5
    end <- ncp+3.5
  }
  # Keep the critical t value on the chart even for a huge effect (a tiny sample).
  if (is.finite(t)) {
    start <- min(start, -abs(t) - 1)
    end <- max(end, abs(t) + 1)
  }
  x <- seq(from=start,to=end,by=(end-start)/500 )
  ret <- tibble::tibble(x=x, y=dt(x, df=df), ncp=0, type="Null")

  if (alternative == "two.sided") {
    tt <- qt(1-sig_level/2, df=df) # Threshold t for critical section.
    ret <- ret %>% mutate(critical=(x>=tt|x<=-tt))
    ret2 <- tibble::tibble(x=x, y=dt(x, df=df, ncp=ncp), ncp=ncp, type="Alternative")
    ret2 <- ret2 %>% mutate(critical=(x<=tt))
  }
  else if (alternative == "greater") {
    tt <- qt(1-sig_level, df=df) # Threshold t for critical section.
    ret <- ret %>% mutate(critical=(x>=tt))
    ret2 <- tibble::tibble(x=x, y=dt(x, df=df, ncp=ncp), ncp=ncp,type="Alternative")
    ret2 <- ret2 %>% mutate(critical=(x<=tt))
  }
  else { # alternative == "less"
    tt <- qt(sig_level, df=df) # Threshold t for critical section.
    ret <- ret %>% mutate(critical=(x<=tt))
    ret2 <- tibble::tibble(x=x, y=dt(x, df=df, ncp=-ncp), ncp=-ncp, type="Alternative")
    ret2 <- ret2 %>% mutate(critical=(x>=tt))
  }
  ret <- ret %>% mutate(df=df)

  ret3 <- tibble::tibble(x=t, y=dt(x, df=df), type="Null", statistic=TRUE)
  ret <- bind_rows(ret, ret2, ret3)
  ret <- ret %>% dplyr::mutate(type=factor(type, levels=c("Null", "Alternative")))
  ret
}

# Generates data for chi-square distribution probability density with critical section and statistic
# to depict a result of a chi-square test.
generate_chisq_density_data <- function(stat, p.value, df, sig_level = 0.05) {
  tx <- qchisq(1-sig_level, df=df) # The chisq value that corresponds to the significance level.
  l <- max(df*3, stat*1.1, tx*1.1) # Making sure stat and tx are in the displayed range.

  x <- seq(from=0, to=l, by=l/1000 )
  ret <- tibble::tibble(x=x, y=dchisq(x, df=df))

  ret2 <- tibble::tibble(x=stat, y=dchisq(x, df=df), statistic=TRUE, p.value=p.value[1])
  ret <- bind_rows(ret, ret2)

  ret <- ret %>% mutate(critical=x>=tx)
  ret <- ret %>% mutate(df=df)
  ret
}

# Generates data for probability density chart for chi-square test.
# df - Degree of freedom
# w - Cohen's w
# N - Sample size
# crit - Critical chi-square value, for the vertical reference line.
generate_chisq_density_data_for_power <- function(df, w, N, crit) {
  # Plot up to 95 percentile.
  ncp <- N*w^2
  # In the chart data, cover 0 to 95 percentile of the non-centeral chi-square distribution.
  l <- qchisq(0.95, df=df, ncp=ncp)
  x <- seq(from=0, to=l, by=l/1000 )

  ret <- tibble::tibble(x=x,
                        y=dchisq(x, df=df),
                        type="Null"
  )
  # Prepare and bind one-row data for the vertical reference line for the critical value.
  ret0 <- tibble::tibble(x=crit, y=dchisq(crit, df=df), type="Null", statistic=TRUE)
  ret <- ret %>% dplyr::bind_rows(ret0)
  ret <- ret %>% dplyr::mutate(critical=(x>=crit), df=1, ncp=0)
  ret2 <- tibble::tibble(x=x,
                        y=dchisq(x, df=df, ncp=N*w^2),
                        type="Alternative"
  )
  ret2 <- ret2 %>% dplyr::mutate(critical=(x<=crit), df=1, ncp=ncp)
  ret <- ret %>% dplyr::bind_rows(ret2)
  ret <- ret %>% dplyr::mutate(type=factor(type, levels=c("Null", "Alternative")))
  ret
}

# Generates data for F distribution probability density with critical section and statistic
# to depict a result of a F test like one-way ANOVA.
generate_ftest_density_data <- function(stat, p.value, df1, df2, sig_level = 0.05) {
  tx <- qf(1-sig_level, df1=df1, df2=df2) # The chisq value that corresponds to the significance level.
  l <- max(df1/df2*3, stat*1.1, tx*1.1) # Making sure stat and tx are in the displayed range.

  x <- seq(from=0,to=l,by=l/1000 )
  ret <- tibble::tibble(x=x, y=df(x, df1=df1, df2=df2))
  ret2 <- tibble::tibble(x=stat, y=df(x, df1=df1, df2=df2), statistic=TRUE, p.value=p.value[1])
  ret <- bind_rows(ret, ret2)
  ret <- ret %>% mutate(critical=x>=tx)
  ret <- ret %>% mutate(df1=df1, df2=df2)
  ret
}

# Generated data of a normal distribution with critical section and statistic for visualization.
# We currently use it for non-exact Wilcoxon test.
generate_norm_density_data <- function(z, p.value, mu, sigma, sig_level = 0.05, alternative = "two.sided") {
  r <- max(5*sigma, abs(z-mu)*1.1) # radius of x for the data we generate here.

  x <- seq(from=mu-r,to=mu+r,by=r/250)
  ret <- tibble::tibble(x=x, y=dnorm(x, mean=mu, sd=sigma))

  ret2 <- tibble::tibble(x=z, y=dnorm(z, mean=mu, sd=sigma), statistic=TRUE, p.value=p.value[1])
  ret <- bind_rows(ret, ret2)

  if (alternative == "two.sided") {
    tz_greater <- qnorm(1-sig_level/2, mean=mu, sd=sigma) # Threshold z for critical section.
    tz_less <- qnorm(sig_level/2, mean=mu, sd=sigma) # Threshold z for critical section.
    ret <- ret %>% mutate(critical=(x>=tz_greater|x<=tz_less))
  }
  else if (alternative == "greater") {
    tz <- qnorm(1-sig_level, mean=mu, sd=sigma) # Threshold z for critical section.
    ret <- ret %>% mutate(critical=(x>=tz))
  }
  else { # alternative == "less"
    tz <- qnorm(sig_level, mean=mu, sd=sigma) # Threshold z for critical section.
    ret <- ret %>% mutate(critical=(x<=tz))
  }
  ret <- ret %>% mutate(mean=mu, sd=sigma)
  ret
}

# Generates data for probability density chart for exact Wilcoxon test.
generate_wilcox_density_data <- function(stat, p.value, n1, n2, sig_level = 0.05, alternative = "two.sided") {
  from <- min(stat, qwilcox(sig_level/4, m=n1, n=n2)) # Start of the x axis range.
  to <- max(stat, qwilcox(1-sig_level/4, m=n1, n=n2)) # End of the x axis range.
  # Give some space around the data range.
  l <- to - from
  from <- from - l/10
  to <- to + l/10
  x <- seq(from=floor(from),to=ceiling(to)) # x has to be integer.

  ret <- tibble::tibble(x=x, y=dwilcox(x, m=n1, n=n2))

  # We need to take the mean of the density at the two closest integer values since non-integer density values are zero.
  ret2 <- tibble::tibble(x=stat, y=mean(dwilcox(c(floor(stat), ceiling(stat)), m=n1, n=n2)), statistic=TRUE, p.value=p.value[1])
  ret <- bind_rows(ret, ret2)

  if (alternative == "two.sided") {
    tx_greater <- qwilcox(1-sig_level/2, m=n1, n=n2) # Threshold x for critical section.
    tx_less <- qwilcox(sig_level/2, m=n1, n=n2) # Threshold x for critical section.
    ret <- ret %>% mutate(critical=(x>=tx_greater|x<=tx_less))
  }
  else if (alternative == "greater") {
    tx <- qwilcox(1-sig_level, m=n1, n=n2) # Threshold x for critical section.
    ret <- ret %>% mutate(critical=(x>=tx))
  }
  else { # alternative == "less"
    tx <- qwilcox(sig_level, m=n1, n=n2) # Threshold x for critical section.
    ret <- ret %>% mutate(critical=(x<=tx))
  }
  ret <- ret %>% mutate(n1=n1, n2=n2)
  ret
}

# Generates data for probability density chart for exact sign rank test.
generate_signrank_density_data <- function(stat, p.value, n, sig_level = 0.05, alternative = "two.sided") {
  from <- min(stat, qsignrank(sig_level/4, n=n)) # Start of the x axis range.
  to <- max(stat, qsignrank(1-sig_level/4, n=n)) # End of the x axis range.
  # Give some space around the data range.
  l <- to - from
  from <- from - l/10
  to <- to + l/10
  x <- seq(from=floor(from),to=ceiling(to)) # x has to be integer.
  
  ret <- tibble::tibble(x=x, y=dsignrank(x, n=n))

  # We need to take the mean of the density at the two closest integer values since non-integer density values are zero.
  ret2 <- tibble::tibble(x=stat, y=mean(dsignrank(c(floor(stat), ceiling(stat)), n=n)), statistic=TRUE, p.value=p.value[1])
  ret <- bind_rows(ret, ret2)

  if (alternative == "two.sided") {
    tx_greater <- qsignrank(1-sig_level/2, n=n) # Threshold x for critical section.
    tx_less <- qsignrank(sig_level/2, n=n) # Threshold x for critical section.
    ret <- ret %>% mutate(critical=(x>=tx_greater|x<=tx_less))
  }
  else if (alternative == "greater") {
    tx <- qsignrank(1-sig_level, n=n) # Threshold x for critical section.
    ret <- ret %>% mutate(critical=(x>=tx))
  }
  else { # alternative == "less"
    tx <- qsignrank(sig_level, n=n) # Threshold x for critical section.
    ret <- ret %>% mutate(critical=(x<=tx))
  }
  ret <- ret %>% mutate(n=n)

  # Smooth it out for visualization with LOESS. (dsignrank is not smooth unlike dwilcox.)
  span_value <- 0.5  # Larger span values result in more smoothing
  loess_model <- loess(y ~ x, data = ret, span = span_value)
  ret$y <- predict(loess_model)
  ret
}

# Raises the standard error for an explanatory variable whose number of
# unique values is not exactly 2, naming the ACTUAL count found. tam#39839:
# the un-parameterized message ("...needs to have 2 unique values.") never
# told the user whether they had too few (1, filter less) or too many (3+,
# filter more / use a multi-group test instead), nor what R actually saw.
# Kept as a shared helper (instead of 9 hand-copied sprintf() calls across
# exp_ttest/exp_ttest_aggregated/exp_wilcox/exp_two_sample_prop_test) so the
# wording -- and the exact prefix tam's RErrorMessage.js regex-matches on --
# never drifts between call sites.
stop_explanatory_variable_needs_2_unique_values <- function(n_distinct_count) {
  stop(sprintf("The explanatory variable needs to have 2 unique values, but it has %d.", n_distinct_count))
}

#' wrapper for t.test, which compares means
#' @export
do_t.test <- function(df, ...){
  exploratory::exp_ttest(df, ...) %>% exploratory::tidy_rowwise(model, type="model")
}

#' wrapper for var.test, which compares variances
#' @export
do_var.test <- function(df, value, key, ...){
  value_col <- col_name(substitute(value))
  key_col <- col_name(substitute(key))
  fml <- as.formula(paste(paste("`", value_col, "`", sep=""), paste("`", key_col, "`", sep=""), sep="~"))

  grouped_col <- grouped_by(df)

  model_col <- avoid_conflict(grouped_col, "model")

  # this is executed on each group
  do_var.test_each <- function(df, ...){
    model <- tryCatch({
      var.test(data=df, fml, ...)
    }, error = function(e){
      if(e$message == "grouping factor must have exactly 2 levels"){
        stop("Group Column has to have 2 unique values")
      }
      stop(e$message)
    })
    ret <- broom::tidy(model)

    ret[["method"]] <- as.character(ret[["method"]])
    ret[["alternative"]] <- as.character(ret[["alternative"]])

    # "two.sided" should be "two sided" because "two.sided" is confused as a url by Exploratory Desktop
    # this can be "greater" or "lower" but they are okay.
    ret[["alternative"]] <- ifelse(ret[["alternative"]] == "two.sided", "two sided", ret[["alternative"]])

    # change column names
    col_names <- avoid_conflict(grouped_col, vapply(colnames(ret), function(name){
      switch (name,
              estimate = "variance_ratio",
              num.df = "numerator_degrees_of_freedom",
              den.df = "denominator_degrees_of_freedom",
              statistic = "f.value",
              name
      )
    }, FUN.VALUE = ""))

    colnames(ret) <- col_names
    ret
  }

  df %>%
    dplyr::group_modify(function(.x, .y, ...) do_var.test_each(df = .x, ...), .keep = TRUE) %>%
    dplyr::ungroup()
}

#' Non standard evaluation version of do_chisq.test_
#' @export
do_chisq.test <- function(df, ...,
                          correct = TRUE,
                          p = NULL,
                          rescale.p = TRUE,
                          simulate.p.value = FALSE,
                          B = 2000){
  # Comment out below since we switch to use exp_chis and make this do_chisq.test as a wrapper function.
  #select_dots <- lazyeval::lazy_dots(...)
  #cols <- evaluate_select(df, select_dots, excluded = grouped_by(df))
  # p should be able to be NSE column name or numeric vector
  # , so evaluated lazily
  #lazy_p <- lazyeval::lazy(p)
  #p <- lazyeval::lazy_eval(lazy_p, data = df)

  #do_chisq.test_(df,
  #               selected_cols = cols,
  #               correct = correct,
  #               p = p,
  #               rescale.p = rescale.p,
  #               simulate.p.value = simulate.p.value,
  #               B = B)
  exp_chisq(df, ...) %>% exploratory::glance_rowwise(model)
}

#' chisq.test wrapper
#' @param df Data frame to be tested.
#' @param selected_cols Names of columns of categories.
#' @param correct Whether continuity correction will be applied for 2 by 2 tables.
#' @param p This works when one column is selected. A column to be considered as probability to be tested.
#' If NULL, it's considered as uniform distribution.
#' @param rescale.p If TRUE, p is rescaled to sum to 1. If FALSE and p doesn't sum to 1, it causes an error.
#' @param simulate.p.value Whether p value should be calculated by Monte Carlo simulation.
#' @param B This works only when simulate.p.value is TRUE. The number of replicates for Monte Carlo test.
#' @export
do_chisq.test_ <- function(df,
                           selected_cols = c(),
                           correct = TRUE,
                           p = NULL,
                           rescale.p = TRUE,
                           simulate.p.value = FALSE,
                           B = 2000){

  chisq.test_each <- function(df, ...) {
    x <- df[, selected_cols] %>% as.matrix()
    if (is.null(p)){
      # default of p from chisq.test
      p <- rep(1/length(x), length(x))
    }
    chisq.test(x = x,
               correct = correct,
               p = p,
               rescale.p = rescale.p,
               simulate.p.value = simulate.p.value,
               B = B) %>%
      broom::glance()
  }

  # Calculation is executed in each group.
  # Storing the result in this tmp_col and
  # unnesting the result.
  # If the original data frame is grouped by "tmp",
  # overwriting it should be avoided,
  # so avoid_conflict is used here.
  df %>%
    dplyr::group_modify(~chisq.test_each(.x), .keep = TRUE) %>%
    dplyr::ungroup()
}

#' Chi-Square test wrapper for Analytics View
#' @param test_sig_level - Significance level for the t-test ifself.
#' @param sig.level - Significance level for power analysis.
#' @export
exp_chisq <- function(df, var1, var2, value = NULL, func1 = NULL, func2 = NULL, fun.aggregate = sum, correct = FALSE,
                      test_sig_level = 0.05, sig.level = 0.05, w = NULL, power = NULL, beta = NULL, ...) {
  if (!is.null(power) && !is.null(beta) && (power + beta != 1.0)) {
    stop("Specify only one of Power or Type 2 Error, or they must add up to 1.0.")
  }
  if (is.null(power) && !is.null(beta)) {
    power <- 1.0 - beta
  }
  # We are turning off Yates's correction by default because...
  # 1. It seems that it is commonly discussed that it is overly conservative and not necessary.
  #    https://en.wikipedia.org/wiki/Yates%27s_correction_for_continuity
  #    https://aue.repo.nii.ac.jp/?action=repository_uri&item_id=785&file_id=15&file_no=1
  # 2. With Yates's correction residuals do not add up to chi-square value, which makes contributions not adding up to 100%.
  var1_col <- tidyselect::vars_select(names(df), !! rlang::enquo(var1))
  var2_col <- tidyselect::vars_select(names(df), !! rlang::enquo(var2))
  value_col <- tidyselect::vars_select(names(df), !! rlang::enquo(value))
  grouped_cols <- grouped_by(df)

  if (!is.null(func1)) {
    if (lubridate::is.Date(df[[var1_col]]) || lubridate::is.POSIXct(df[[var1_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(var1_col) := extract_from_date(!!rlang::sym(var1_col), type=!!func1))
    }
    else if (is.numeric(df[[var1_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(var1_col) := extract_from_numeric(!!rlang::sym(var1_col), type=!!func1))
    }
  }
  if (!is.null(func2)) {
    if (lubridate::is.Date(df[[var2_col]]) || lubridate::is.POSIXct(df[[var2_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := extract_from_date(!!rlang::sym(var2_col), type=!!func2))
    }
    else if (is.numeric(df[[var2_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := extract_from_numeric(!!rlang::sym(var2_col), type=!!func2))
    }
  }
  
  # Check each category column has multiple classes. 
  # Currently, we filter out NA categories later. So, counting non-NA categories only.
  if (n_distinct(df[[var1_col]], na.rm=TRUE) < 2) {
    stop(paste0("The explanatory variable needs to have 2 or more unique values."))
  }
  if (n_distinct(df[[var2_col]], na.rm=TRUE) < 2) {
    stop(paste0("The target variable needs to have 2 or more unique values."))
  }

  var1_levels <- NULL
  var2_levels <- NULL
  # preserve class of var1 and var2 so that we can cast them back to original class later.
  var1_class <- class(df[[var1_col]])
  var2_class <- class(df[[var2_col]])
  if (is.factor(df[[var1_col]])) {
    var1_levels <- levels(df[[var1_col]])
  }
  if (is.factor(df[[var2_col]])) {
    var2_levels <- levels(df[[var2_col]])
  }

  formula = as.formula(paste0('`', var1_col, '`~`', var2_col, '`'))

  chisq.test_each <- function(df) {
    tryCatch({
      # If there is only one class of category in this class, skip it.
      # This is effectively for multiple group case, since for single group case, it is already checked before this loop.
      if (n_distinct(df[[var1_col]], na.rm=TRUE) < 2) {
        stop(paste0("The explanatory variable needs to have 2 or more unique values."))
      }
      if (n_distinct(df[[var2_col]], na.rm=TRUE) < 2) {
        stop(paste0("The target variable needs to have 2 or more unique values."))
      }
      # TODO: For now, we are filtering out NA categories, but we should include them and display them cleanly.
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(var1_col)) & !is.na(!!rlang::sym(var2_col)))
      df <- df %>% dplyr::group_by(!!rlang::sym(var1_col), !!rlang::sym(var2_col))
      if (is.null(value_col) || length(value_col) == 0) { # It seems that if value_col is not specified value_col can be named character(0), which can be detected by length(value_col)=0.
        df <- df %>% dplyr::summarize(.temp_value_col=n())
      }
      else {
        #TODO: handle name conflict with .temp_value_col and group cols.
        if (identical(sum, fun.aggregate)) {
          df <- df %>% dplyr::summarize(.temp_value_col=fun.aggregate(!!rlang::sym(value_col), na.rm=TRUE))
        }
        else {
          # Possible fun.aggregate are, length, n_distinct, false_count (count for TRUE is done by sum),
          # na_count, non_na_count. They can/should be run without na.rm=TRUE.
          df <- df %>% dplyr::summarize(.temp_value_col=fun.aggregate(!!rlang::sym(value_col)))
        }
      }
      # TODO: spread creates column named "<NA>". For consistency on UI, we want "(NA)".
      # Note that this issue is currently avoided by filtering out rows with NA categories in the first place. 
      df <- df %>% dplyr::ungroup() %>% tidyr::spread(key = !!rlang::sym(var2_col), value = .temp_value_col, fill=0)
      # na_leves is set to "(NA)" for consistency on UI.
      # Note that this issue is currently avoided by filtering out rows with NA categories in the first place. 
      df <- df %>% dplyr::mutate(!!rlang::sym(var1_col):=forcats::fct_na_value_to_level(as.factor(!!rlang::sym(var1_col)), level = "(NA)"))

      df <- df %>% tibble::column_to_rownames(var=var1_col)
      x <- df %>% as.matrix()
      model <- chisq.test(x = x, correct = correct, ...)
      # Calculate Cohen's w from actual data.
      cohens_w <- calculate_cohens_w(model$statistic, sum(x))
      if (is.null(w)) {
        # If w is not specified, use the one calculated from data.
        cohens_w_to_detect <- cohens_w
      }
      else {
        cohens_w_to_detect <- w
      }
      # add variable name info to the model
      model$var1 <- var1_col
      model$var2 <- var2_col
      model$var1_class <- var1_class
      model$var2_class <- var2_class
      model$var1_levels <- var1_levels
      model$var2_levels <- var2_levels
      model$test_sig_level <- test_sig_level
      model$sig.level <- sig.level
      model$cohens_w <- cohens_w
      model$cohens_w_to_detect <- cohens_w_to_detect
      model$power <- power
      class(model) <- c("chisq_exploratory", class(model))
      model
    }, error = function(e){
      if (length(grouped_cols) > 0) {
        # In repeat-by case, we report group-specific error in the Summary table,
        # so that analysis on other groups can go on.
        class(e) <- c("chisq_exploratory", class(e))
        e
      } else {
        stop(e)
      }
    })
  }
  do_on_each_group(df, chisq.test_each, name = "model", with_unnest = FALSE)
}

#' @export
exp_chisq_ab_aggregated <- function(df, a_b_identifier, conversion_rate, count, correct = FALSE, sig.level = 0.05) {
  a_b_identifier_col <- col_name(substitute(a_b_identifier))
  conversion_rate_col <- col_name(substitute(conversion_rate))
  count_col <- col_name(substitute(count))
  # Keep only necessary columns before pivot_longer to avoid unnecessary copies.
  df <- df %>% dplyr::select(!!rlang::sym(a_b_identifier_col), !!rlang::sym(conversion_rate_col), !!rlang::sym(count_col))
  df <- df %>% dplyr::mutate(`TRUE`=(!!rlang::sym(count_col))*(!!rlang::sym(conversion_rate_col)), `FALSE`=(!!rlang::sym(count_col))*((1-!!rlang::sym(conversion_rate_col)))) %>% dplyr::select(-!!rlang::sym(count_col), -!!rlang::sym(conversion_rate_col))
  df <- df %>% tidyr::pivot_longer(c(`TRUE`,`FALSE`), names_to="converted", values_to="n")
  res <- exp_chisq(df, !!rlang::sym(a_b_identifier_col), converted, value = n, func1 = NULL, func2 = NULL, fun.aggregate = sum, correct = FALSE,
                      test_sig_level = sig.level, sig.level = sig.level, w = NULL, power = NULL, beta = NULL)
  res
}

#' @export
tidy.chisq_exploratory <- function(x, type = "observed") {
  if ("error" %in% class(x)) {
    ret <- tibble::tibble()
    return(ret)
  }

  if (type == "observed") {
    ret <- as.data.frame(x$observed)
    ret <- ret %>% tibble::rownames_to_column(var = x$var1)
  }
  else if (type == "residuals") {
    obs_df <- as.data.frame(x$observed)
    obs_df <- obs_df %>% tibble::rownames_to_column(var = x$var1)
    obs_df <- obs_df %>% tidyr::gather(!!rlang::sym(x$var2), "observed", -!!rlang::sym(x$var1))

    expected_df <- as.data.frame(x$expected)
    expected_df <- expected_df %>% tibble::rownames_to_column(var = x$var1)
    expected_df <- expected_df %>% tidyr::gather(!!rlang::sym(x$var2), "expected", -!!rlang::sym(x$var1))

    resid_df <- as.data.frame(x$residuals)
    resid_df <- resid_df %>% tibble::rownames_to_column(var = x$var1)
    resid_df <- resid_df %>% tidyr::gather(!!rlang::sym(x$var2), "residual", -!!rlang::sym(x$var1))

    # Keep the cell statistic and multiplicity correction aligned with the
    # Correspondence Analysis report.
    adjusted_resid_df <- as.data.frame(x$stdres)
    adjusted_resid_df <- adjusted_resid_df %>% tibble::rownames_to_column(var = x$var1)
    adjusted_resid_df <- adjusted_resid_df %>% tidyr::gather(!!rlang::sym(x$var2), "adjusted_standardized_residual", -!!rlang::sym(x$var1))

    resid_raw_df <- as.data.frame(x$observed - x$expected) # x$residual is standardized, but here, take raw difference between observed and expected. 
    resid_raw_df <- resid_raw_df %>% tibble::rownames_to_column(var = x$var1)
    resid_raw_df <- resid_raw_df %>% tidyr::gather(!!rlang::sym(x$var2), "residual_raw", -!!rlang::sym(x$var1))

    resid_ratio_df <- as.data.frame((x$observed - x$expected)/x$expected) # x$residual is standardized, but here, take raw difference between observed and expected. 
    resid_ratio_df <- resid_ratio_df %>% tibble::rownames_to_column(var = x$var1)
    resid_ratio_df <- resid_ratio_df %>% tidyr::gather(!!rlang::sym(x$var2), "residual_ratio", -!!rlang::sym(x$var1))

    ret <- obs_df %>% left_join(expected_df, by=c(x$var1, x$var2)) # join expected column 
    ret <- ret %>% left_join(resid_df, by=c(x$var1, x$var2)) # join expected column
    ret <- ret %>% left_join(adjusted_resid_df, by=c(x$var1, x$var2))
    ret <- ret %>% left_join(resid_raw_df, by=c(x$var1, x$var2)) # join residual_raw column
    ret <- ret %>% left_join(resid_ratio_df, by=c(x$var1, x$var2)) # join residual_ratio column
    if (is.nan(x$statistic) || x$statistic <= 0) {
      ret <- ret %>% mutate(contrib = 0) # avoid division by 0
    }
    else {
      ret <- ret %>% mutate(contrib = 100*residual^2/(!!(x$statistic))) # add percent contribution too.
    }
    ret <- ret %>%
      mutate(
        adjusted_p_value = 2 * stats::pnorm(abs(adjusted_standardized_residual), lower.tail = FALSE),
        adjusted_p_value = stats::p.adjust(adjusted_p_value, method = "holm")
      )

    if (!is.null(x$var1_levels)) {
      ret[[x$var1]] <- factor(ret[[x$var1]], levels=x$var1_levels)
    }
    if (!is.null(x$var2_levels)) {
      ret[[x$var2]] <- factor(ret[[x$var2]], levels=x$var2_levels)
    }
    # if original class of var1, var2 was logical, return them as logical.
    if ("logical" %in% x$var1_class) {
      ret[[x$var1]] <- as.logical(ret[[x$var1]])
    }
    else if ("integer" %in% x$var1_class) {
      ret[[x$var1]] <- as.integer(ret[[x$var1]])
    }
    else if ("numeric" %in% x$var1_class) {
      ret[[x$var1]] <- as.numeric(ret[[x$var1]])
    }

    if ("logical" %in% x$var2_class) {
      ret[[x$var2]] <- as.logical(ret[[x$var2]])
    }
    else if ("integer" %in% x$var2_class) {
      ret[[x$var2]] <- as.integer(ret[[x$var2]])
    }
    else if ("numeric" %in% x$var2_class) {
      ret[[x$var2]] <- as.numeric(ret[[x$var2]])
    }
  }
  else { # type == "prob_dist"
    ret <- generate_chisq_density_data(x$statistic, p.value=x$p.value, x$parameter, sig_level=x$test_sig_level)
    ret
  }
  ret
}

#' @export
glance.chisq_exploratory <- function(x) {
  if ("error" %in% class(x)) {
    ret <- tibble::tibble(Note = x$message)
    return(ret)
  }
  # ret <- x %>% broom:::glance.htest() # for some reason this does not work. just do it like following.
  ret <- data.frame(statistic=x$statistic, parameter=x$parameter, p.value=x$p.value)
  N <- sum(x$observed) # Total number of observations (rows).
  k <- ncol(x$observed)
  r <- nrow(x$observed)
  phi <- sqrt(x$statistic/N) 
  V <- sqrt(x$statistic/N/min(k-1, r-1)) # Cramer's V - https://en.wikipedia.org/wiki/Cram%C3%A9r%27s_V
  note <- NULL
  if (is.null(x$power)) {
    # If power is not specified in the arguments, estimate current power.
    # x$parameter is degree of freedom.
    if (!is.na(x$cohens_w_to_detect)) { # It is possible that x$cohens_w_to_detect is NA. Avoid calling pwr.chisq.test not to hit an error.
      # pwr functions returns value for the missing arg, which in this case is power.
      tryCatch({ # pwr function can return error from equation resolver. Catch it rather than stopping the whole thing.
        power_res <- pwr::pwr.chisq.test(df = x$parameter, N = N, w = x$cohens_w_to_detect, sig.level = x$sig.level)
        power_val <- power_res$power
      }, error = function(e) {
        note <<- e$message
        power_val <<- NA_real_
      })
    }
    else {
      note <- "Could not calculate Cohhen's w." 
      power_val <- NA_real_
    }
    ret <- ret %>% dplyr::mutate(phi=!!phi, v=!!V, w=!!(x$cohens_w), power=!!power_val, beta=1.0-!!power_val, n=!!N)
    ret <- ret %>% dplyr::select(statistic, p.value, parameter, everything()) # Reorder to unify order with t-test.
    ret <- ret %>% dplyr::rename(`Chi-Square`=statistic,
                                 `P Value`=p.value,
                                 `DF`=parameter,
                                 `Phi`=phi,
                                 `Cramer's V`=v,
                                 `Cohen's W`=w,
                                 `Power`=power,
                                 `Type 2 Error`=beta,
                                 `Rows`=n)
  }
  else {
    # If required power is specified in the arguments, estimate required sample size. 
    # pwr functions returns value for the missing arg, which in this case is sample size (N). 
    tryCatch({ # pwr function can return error from equation resolver. Catch it rather than stopping the whole thing.
      power_res <- pwr::pwr.chisq.test(df = x$parameter, w = x$cohens_w_to_detect, sig.level = x$sig.level, power = x$power)
      required_sample_size <- power_res$N
    }, error = function(e) {
      note <<- e$message
      required_sample_size <<- NA_real_
    })
    ret <- ret %>% dplyr::mutate(phi=!!phi, v=!!V, w=!!(x$cohens_w), power=!!(x$power), beta=1.0-!!(x$power), n=!!N, required_n=!!required_sample_size)
    ret <- ret %>% dplyr::select(statistic, p.value, parameter, everything()) # Reorder to unify order with t-test.
    ret <- ret %>% dplyr::rename(`Chi-Square`=statistic,
                                 `P Value`=p.value,
                                 `DF`=parameter,
                                 `Phi`=phi,
                                 `Cramer's V`=v,
                                 `Cohen's W`=w,
                                 `Target Power`=power,
                                 `Target Type 2 Error`=beta,
                                 `Current Sample Size`=n,
                                 `Required Sample Size`=required_n)
  }
  if (!is.null(note)) { # Add Note column, if there was an error from pwr function.
    ret <- ret %>% dplyr::mutate(Note=!!note)
  }
  ret
}

# Calculate standard error of difference between means for Welch's t-test.
calculate_welch_stderr <- function(N1, N2, s1, s2) {
  ret <- sqrt(s1^2/N1 + s2^2/N2)
  ret
}

# Calculate confidence interval of difference between means for Welch's t-test.
calculate_welch_confint <- function(N1, N2, X1, X2, s1, s2, conf.level, alternative = "two.sided") {
  alpha <- 1-conf.level
  dof <- calculate_welch_dof(N1, N2, s1, s2)
  if (alternative == "two.sided") {
    q <- qt(1-alpha/2, dof)
    ci <- c(-q, q)
  } else if (alternative == "greater") {
    q <- qt(alpha, dof)
    ci <- c(q, Inf)
  } else {
    q <- qt(1-alpha, dof)
    ci <- c(-Inf, q)
  }
  stderr <- calculate_welch_stderr(N1, N2, s1, s2)
  res <- X1 - X2 + stderr*ci
  res
}

# Calculate t statistic for Welch's t-test.
# mu (the hypothesized difference between the two population means, default
# 0) was previously accepted by t.test.aggregated() and stored in the result
# for display (null.value), but never actually subtracted here -- the
# statistic/p-value/CI always tested against a null of "difference = 0"
# regardless of what mu was set to. tam#38168.
calculate_welch_t <- function(N1, N2, X1, X2, s1, s2, mu = 0) {
  ret <- (X1 - X2 - mu)/sqrt(s1^2/N1 + s2^2/N2)
  ret
}

# Calculate degree of freedom for Welch's t-test.
calculate_welch_dof <- function(N1, N2, s1, s2) {
  ret <- (s1^2/N1 + s2^2/N2)^2/((s1^4/((N1^2)*(N1-1))) + (s2^4/((N2^2)*(N2-1))))
  ret
}

# Calculate p value for Welch's t-test.
calculate_welch_p <- function(N1, N2, X1, X2, s1, s2, alternative = "two.sided", mu = 0) {
  t <- calculate_welch_t(N1, N2, X1, X2, s1, s2, mu = mu)
  dof <- calculate_welch_dof(N1, N2, s1, s2)
  p <- pt(t,dof)
  if (alternative == "two.sided") {
    if (p < 0.5) {
      res <- 2*p
    } else {
      res <- 2*(1-p)
    }
  } else if (alternative == "greater") {
    res <- 1-p
  } else {
    res <- p
  }
  res
}

# Calculate pooled standard error for Student's t-test.
calculate_pooled_stderr <- function(N1, N2, s1, s2) {
  res <- sqrt(((N1-1)*s1^2 + (N2-1)*s2^2)/(N1 + N2 - 2))
  res
}

# Calculate confidence interval of difference between means for Student's t-test.
calculate_student_confint <- function(N1, N2, X1, X2, s1, s2, conf.level, alternative = "two.sided") {
  alpha <- 1-conf.level
  dof <- calculate_student_dof(N1, N2)
  if (alternative == "two.sided") {
    q <- qt(1-alpha/2, dof)
    ci <- c(-q, q)
  } else if (alternative == "greater") {
    q <- qt(alpha, dof)
    ci <- c(q, Inf)
  } else {
    q <- qt(1-alpha, dof)
    ci <- c(-Inf, q)
  }
  stderr <- calculate_pooled_stderr(N1, N2, s1, s2)*sqrt(1/N1 + 1/N2)
  res <- X1 - X2 + stderr*ci
  res
}

# Calculate t statistic for Student's t-test. See calculate_welch_t's
# comment on mu -- same defect, same fix. tam#38168.
calculate_student_t <- function(N1, N2, X1, X2, s1, s2, mu = 0) {
  ret <- (X1 - X2 - mu)/(calculate_pooled_stderr(N1, N2, s1, s2)*sqrt(1/N1 + 1/N2))
  ret
}

# Calculate degree of freedom for Student's t-test.
calculate_student_dof <- function(N1, N2) {
  ret <- N1 + N2 - 2
  ret
}

# Calculate p value for Student's t-test.
calculate_student_p <- function(N1, N2, X1, X2, s1, s2, alternative = "two.sided", mu = 0) {
  t <- calculate_student_t(N1, N2, X1, X2, s1, s2, mu = mu)
  dof <- calculate_student_dof(N1, N2)
  p <- pt(t,dof)
  if (alternative == "two.sided") {
    if (p < 0.5) {
      res <- 2*p
    } else {
      res <- 2*(1-p)
    }
  } else if (alternative == "greater") {
    res <- 1-p
  } else {
    res <- p
  }
  res
}

# A function that gives the same output as stats::t.test, but takes aggregated data as the input.
# N1, N2 - Sample sizes
# X1, X2 - Means
# s1, s2 - Standard Deviations
t.test.aggregated <- function(N1, N2, X1, X2, s1, s2, conf.level=0.95, mu=0, alternative = "two.sided", paired = FALSE, var.equal = FALSE) {
  # Zero variance in BOTH groups makes the standard error (and so the t
  # statistic/p-value) undefined -- Welch's method previously crashed deep
  # inside pt()/the dof calculation with a raw, uninterpretable "missing
  # value where TRUE/FALSE needed"; Student's method silently "succeeded"
  # with t = +/-Inf (or NaN if the means also happen to be equal) instead of
  # erroring at all. Reject up front with a message naming the actual cause.
  # tam#38168.
  if (isTRUE(s1 == 0) && isTRUE(s2 == 0)) {
    stop("Both groups have a standard deviation of 0 -- the t-test is undefined when there is no variation in either group.")
  }
  if (!var.equal) {
    method="Welch Two Sample t-test"
    statistic <- calculate_welch_t(N1, N2, X1, X2, s1, s2, mu = mu)
    parameter <- calculate_welch_dof(N1, N2, s1, s2)
    p.value <- calculate_welch_p(N1, N2, X1, X2, s1, s2, alternative = alternative, mu = mu)
    conf.int <- calculate_welch_confint(N1, N2, X1, X2, s1, s2, conf.level, alternative = alternative)
    estimate <- c(X1, X2)
    stderr <- calculate_welch_stderr(N1, N2, s1, s2)
  }
  else {
    method="Two Sample t-test"
    statistic <- calculate_student_t(N1, N2, X1, X2, s1, s2, mu = mu)
    parameter <- calculate_student_dof(N1, N2)
    p.value <- calculate_student_p(N1, N2, X1, X2, s1, s2, alternative = alternative, mu = mu)
    conf.int <- calculate_student_confint(N1, N2, X1, X2, s1, s2, conf.level, alternative = alternative)
    estimate <- c(X1, X2)
    stderr <- calculate_pooled_stderr(N1, N2, s1, s2)*sqrt(1/N1 + 1/N2)
  }
  null.value <- mu
  names(statistic) <- "t"
  names(parameter) <- "df"
  names(mu) <- "difference in means"
  attr(conf.int, "conf.level") <- conf.level
  res <- list(
    statistic=statistic,
    parameter=parameter,
    p.value=p.value,
    conf.int=conf.int,
    estimate=estimate,
    stderr=stderr,
    null.value=null.value,
    method=method,
    alternative=alternative
  )
  class(res) <- c('ttest_exploratory', 'htest')
  res
}

#' t-test wrapper for Analytics View. Almost the same as exp_ttest, but takes already aggregated data.
#' @export
#' @param category - Column of the categories.
#' @param n - Column of the sample sizes.
#' @param category_mean - Column of the means of the caterories.
#' @param category_sd - Column of the standard deviations of the caterories.
#' @param conf.level - Level of confidence for confidence interval. Passed to t.test as part of ...
#' @param test_sig_level - Significance level for the t-test ifself.
#' @param sig.level - Significance level for power analysis.
#' @param d - Cohen's d to detect in power analysis.
#' @param common_sd - Used for calculation of Cohen's d.
#' @param diff_to_detect - Used for calculation of Cohen's d.
exp_ttest_aggregated <- function(df, category, n, category_mean, category_sd, test_sig_level = 0.05,
                                 sig.level = 0.05, d = NULL, common_sd = NULL, diff_to_detect = NULL, power = NULL, beta = NULL,
                                 ...) {
  if (!is.null(power) && !is.null(beta) && (power + beta != 1.0)) {
    stop("Specify only one of Power or Type 2 Error, or they must add up to 1.0.")
  }
  if (is.null(power) && !is.null(beta)) {
    power <- 1.0 - beta
  }
  var2_col <- col_name(substitute(category))
  n_col <- col_name(substitute(n))
  mean_col <- col_name(substitute(category_mean))
  sd_col <- col_name(substitute(category_sd))
  grouped_cols <- grouped_by(df)

  # For logical explanatory variable, make it a factor and adjust label order so that
  # the calculated difference is TRUE case - FALSE case, which intuitively makes better sense.
  if (is.logical(df[[var2_col]])) {
    df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := factor(!!rlang::sym(var2_col), levels=c("TRUE", "FALSE")))
    df <- df %>% dplyr::arrange(!!rlang::sym(var2_col))
  }

  n_distinct_res <- n_distinct(df[[var2_col]]) # save n_distinct result to avoid repeating the relatively expensive call.
  if (n_distinct_res != 2) {
    if (n_distinct_res == 3 && any(is.na(df[[var2_col]]))) { # automatically filter NA to make number of category 2, if it is the 3rd category.
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(var2_col)))
    }
    else {
      stop_explanatory_variable_needs_2_unique_values(n_distinct_res)
    }
  }

  ttest_each <- function(df) {
    tryCatch({
      if (nrow(df) != 2) {
        stop("Number of rows of the aggregated input data must be 2.")
      }
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(n_col)) & !is.na(!!rlang::sym(mean_col)) & !is.na(!!rlang::sym(sd_col))) # Remove NA from the target column.
      if (nrow(df) != 2) {
        stop("There is NA in the aggregated input data.")
      }

      # Re-check regardless of grouping -- see tam#38168 / the identical fix
      # in exp_ttest/exp_wilcox for why gating this on grouped_cols alone is
      # wrong (a hand-copied sibling of the same bug).
      n_distinct_res_each <- n_distinct(df[[var2_col]])
      if (n_distinct_res_each != 2) {
        stop_explanatory_variable_needs_2_unique_values(n_distinct_res_each)
      }
      # It seems that each group has to have at least 2 rows to avoid "not enough 'x' observations" error.
      # Check it here, rather than handling it later.
      min_n <- min(df[[n_col]], na.rm=TRUE)
      if (min_n <= 1) {
        e <- simpleError("Not enough data.")
        class(e) <- c("ttest_exploratory", class(e))
        e$v1 <- df[[var2_col]][1]
        e$n1 <- df[[n_col]][1]
        e$v2 <- df[[var2_col]][2]
        e$n2 <- df[[n_col]][2]
        return(e)
      }
      # Calculate Cohen's d from data.
      cohens_d <- calculate_cohens_d_aggregated(df[[n_col]][1], df[[n_col]][2], df[[mean_col]][1], df[[mean_col]][2], df[[sd_col]][1], df[[sd_col]][2])
      # Get size of Cohen's d to detect for power analysis.
      # If neither d nor diff_to_detect is specified, use the one calculated from data.
      if (is.null(d)) {
        if (is.null(diff_to_detect)) {
          # If neither d nor diff_to_detect is specified, calculate Cohen's d from data.
          cohens_d_to_detect <- cohens_d
        }
        else { # diff_to_detect is specified.
          if (is.null(common_sd)) {
            # If common SD is not specified, estimate from data, and use it to calculate Cohen's d
            cohens_d_to_detect <- diff_to_detect/calculate_common_sd_aggregated(df[[n_col]][1], df[[n_col]][2], df[[sd_col]][1], df[[sd_col]][2])
          }
          else {
            cohens_d_to_detect <- diff_to_detect/common_sd
          }
        }
      }
      else {
        cohens_d_to_detect <- d
      }

      model <- t.test.aggregated(df[[n_col]][1], df[[n_col]][2], df[[mean_col]][1], df[[mean_col]][2], df[[sd_col]][1], df[[sd_col]][2], ...)
      class(model) <- c("ttest_exploratory", class(model))
      model$var2 <- var2_col
      model$data <- df
      model$test_sig_level <- test_sig_level
      model$sig.level <- sig.level
      model$cohens_d <- cohens_d # model$d seems to be already used for something.
      model$cohens_d_to_detect <- cohens_d_to_detect
      model$power <- power
      model$v1 <- df[[var2_col]][1]
      model$v2 <- df[[var2_col]][2]
      model$n1 <- df[[n_col]][1]
      model$n2 <- df[[n_col]][2]
      model$base.level <- df[[var2_col]][2] # The 2nd row is always the base in case of aggregated.
      model$s1 <- df[[sd_col]][1]
      model$s2 <- df[[sd_col]][2]
      model$m1 <- df[[mean_col]][1]
      model$m2 <- df[[mean_col]][2]
      model$data_type <- "aggregated"
      model
    }, error = function(e){
      if(length(grouped_cols) > 0) {
        # In repeat-by case, we report group-specific error in the Summary table,
        # so that analysis on other groups can go on.
        class(e) <- c("ttest_exploratory", class(e))
        e
      } else {
        stop(e)
      }
    })
  }
  do_on_each_group(df, ttest_each, name = "model", with_unnest = FALSE)
}

#' Align the two category vectors for a paired test.
#'
#' When a pairing key is supplied, observations are matched by key instead of
#' by their current row order. The first category's order is retained so the
#' existing direction/base-level behavior is unchanged.
paired_test_vectors <- function(df, var1_col, var2_col, pairing_key_col = NULL, test_name) {
  category_levels <- levels(df[[var2_col]])
  before_index <- df[[var2_col]] == category_levels[1]
  after_index <- df[[var2_col]] == category_levels[2]
  var1_before <- df[[var1_col]][before_index]
  var1_after <- df[[var1_col]][after_index]

  if (is.null(pairing_key_col)) {
    if (length(var1_before) != length(var1_after)) {
      stop(paste0("Paired ", test_name, " requires equal number of observations in both groups"))
    }
    return(list(before = var1_before, after = var1_after))
  }

  if (!pairing_key_col %in% colnames(df)) {
    stop(paste0("Pairing key column `", pairing_key_col, "` was not found"))
  }

  pairing_values <- df[[pairing_key_col]]
  if (anyNA(pairing_values)) {
    stop(paste0("Paired ", test_name, " requires non-missing pairing keys"))
  }

  key_before <- pairing_values[before_index]
  key_after <- pairing_values[after_index]
  if (anyDuplicated(key_before) || anyDuplicated(key_after)) {
    stop(paste0("Paired ", test_name, " requires each pairing key to occur once in each group"))
  }

  after_match <- match(key_before, key_after)
  if (length(var1_before) != length(var1_after) || anyNA(after_match)) {
    stop(paste0("Paired ", test_name, " requires each pairing key to occur in both groups"))
  }

  list(before = var1_before, after = var1_after[after_match])
}

#' t-test wrapper for Analytics View
#' @export
#' @param conf.level - Level of confidence for confidence interval. Passed to t.test as part of ...
#' @param test_sig_level - Significance level for the t-test ifself.
#' @param sig.level - Significance level for power analysis.
#' @param d - Cohen's d to detect in power analysis.
#' @param common_sd - Used for calculation of Cohen's d.
#' @param diff_to_detect - Used for calculation of Cohen's d.
#' @param pairing_key - Optional column used to align paired observations.
exp_ttest <- function(df, var1, var2, func2 = NULL, test_sig_level = 0.05,
                      sig.level = 0.05, d = NULL, common_sd = NULL, diff_to_detect = NULL, power = NULL, beta = NULL,
                      outlier_filter_type = NULL, outlier_filter_threshold = NULL, paired = FALSE,
                      ..., pairing_key = NULL) {
  if (!is.null(power) && !is.null(beta) && (power + beta != 1.0)) {
    stop("Specify only one of Power or Type 2 Error, or they must add up to 1.0.")
  }
  if (is.null(power) && !is.null(beta)) {
    power <- 1.0 - beta
  }
  var1_col <- col_name(substitute(var1))
  var2_col <- col_name(substitute(var2))
  pairing_key_col <- col_name(substitute(pairing_key))
  grouped_cols <- grouped_by(df)

  # Apply func2 to var2.
  if (!is.null(func2)) {
    if (lubridate::is.Date(df[[var2_col]]) || lubridate::is.POSIXct(df[[var2_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := extract_from_date(!!rlang::sym(var2_col), type=!!func2))
    }
    else if (is.numeric(df[[var2_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := extract_from_numeric(!!rlang::sym(var2_col), type=!!func2))
    }
  }

  # For logical explanatory variable, make it a factor and adjust label order so that
  # the calculated difference is TRUE case - FALSE case, which intuitively makes better sense.
  var2_logical <- is.logical(df[[var2_col]])
  if (var2_logical) {
    df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := factor(!!rlang::sym(var2_col), levels=c("TRUE", "FALSE")))
  }
  
  n_distinct_res <- n_distinct(df[[var2_col]]) # save n_distinct result to avoid repeating the relatively expensive call.
  if (n_distinct_res != 2) {
    if (n_distinct_res == 3 && any(is.na(df[[var2_col]]))) { # automatically filter NA to make number of category 2, if it is the 3rd category.
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(var2_col)))
    }
    else {
      stop_explanatory_variable_needs_2_unique_values(n_distinct_res)
    }
  }
  # Use a different syntax for paired in R4.4.
  # https://bugs.r-project.org/show_bug.cgi?id=14359
  if (paired) {
    # For the paired t-test, we actually use the 2-vector interface
    # instead of the formula interface. See ttest_each for details. 
    # Please keep the follwing for the reference.
    formula = as.formula(paste0('Pair(`', var1_col, '`, `', var2_col, '`) ~ 1'))
  } else {
    formula = as.formula(paste0('`', var1_col, '`~`', var2_col, '`'))
  }

  ttest_each <- function(df) {
    tryCatch({
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(var1_col))) # Remove NA from the target column.
      if (nrow(df) == 0) {
        stop("There is no data left after removing NA.")
      }
      # A character valueColumn bypassing the UI's numeric-only gate (e.g. an
      # upstream column re-typed after this step was configured) previously
      # reached t.test()'s formula interface with no error -- silently
      # producing a fully-NA "successful" Summary row instead of a friendly
      # rejection. tam#38168.
      if (!is.numeric(df[[var1_col]])) {
        stop("The Value column must be numeric.")
      }
      if (!is.null(outlier_filter_type)) {
        is_outlier <- function(x) {
          res <- detect_outlier(x, type=outlier_filter_type, threshold=outlier_filter_threshold) %in% c("Lower", "Upper")
          res
        }
        df$.is.outlier <- FALSE #TODO: handle possibility of name conflict.
        df$.is.outlier <- df$.is.outlier | is_outlier(df[[var1_col]])
        df <- df %>% dplyr::filter(!.is.outlier)
        df$.is.outlier <- NULL
      }

      # Re-check regardless of grouping -- see tam#38168. The top-level check
      # (before this each_func runs) can pass even when outlier removal
      # empties one explanatory-variable group entirely; ungrouped and
      # grouped runs both filter outliers the same way and need the same
      # guard, or the ungrouped path falls through to
      # calculate_cohens_d()'s raw "subscript out of bounds".
      n_distinct_res_each <- n_distinct(df[[var2_col]])
      if (n_distinct_res_each != 2) {
        stop_explanatory_variable_needs_2_unique_values(n_distinct_res_each)
      }
      # It seems that each group has to have at least 2 rows to avoid "not enough 'x' observations" error.
      # Check it here, rather than handling it later.
      count_df <- df %>% group_by(!!rlang::sym(var2_col)) %>% summarize(n=n())
      min_n <- min(count_df$n, na.rm=TRUE)
      if (min_n <= 1) {
        e <- simpleError("Not enough data.")
        class(e) <- c("ttest_exploratory", class(e))
        e$v1 <- count_df[[1]][1] 
        e$n1 <- count_df$n[1]
        e$v2 <- count_df[[1]][2] 
        e$n2 <- count_df$n[2]
        return(e)
      }
      # Calculate Cohen's d from data.
      cohens_d <- calculate_cohens_d(df[[var1_col]], df[[var2_col]])
      # Get size of Cohen's d to detect for power analysis.
      # If neither d nor diff_to_detect is specified, use the one calculated from data.
      if (is.null(d)) {
        if (is.null(diff_to_detect)) {
          # If neither d nor diff_to_detect is specified, calculate Cohen's d from data.
          cohens_d_to_detect <- cohens_d
        }
        else { # diff_to_detect is specified.
          if (is.null(common_sd)) {
            # If common SD is not specified, estimate from data, and use it to calculate Cohen's d
            cohens_d_to_detect <- diff_to_detect/calculate_common_sd(df[[var1_col]], df[[var2_col]])
          }
          else {
            cohens_d_to_detect <- diff_to_detect/common_sd
          }
        }
      }
      else {
        cohens_d_to_detect <- d
      }

      # Adjust the factor levels since t.test consideres the 2nd level to be the base, which is not what we want.
      # We keep the original df as is, since we want to keep the original factor order for display purpose.
      if (var2_logical) {
        df_test <- df
      }
      else if (is.numeric(df[[var2_col]])) {
        # If numeric, we want the smaller number to be the base, e.g. in case of 0, 1, 0 should be the base.
        df_test <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := forcats::fct_rev(as.factor(!!rlang::sym(var2_col))))
      }
      else if (is.factor(df[[var2_col]])) {
        # For factor, drop unused levels and revert the factor levels since we want the first actually used level to be the base, just like linear regression.
        df_test <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := forcats::fct_rev(forcats::fct_drop(!!rlang::sym(var2_col))))
      }
      else {
        # For character and others, majority should become the base.
        df_test <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := forcats::fct_rev(forcats::fct_infreq(as.factor(!!rlang::sym(var2_col)))))
      }
      base.level <- levels(df_test[[var2_col]])[2]

      if (paired) {
        # Split the target value column (var1_col) into two vectores 
        # by the category of the explanatory variable (var2_col).
        
        # First, we should check that the var2_col has only two categories.
        n_distinct_res_paired <- n_distinct(df[[var2_col]])
        if (n_distinct_res_paired != 2) {
          stop_explanatory_variable_needs_2_unique_values(n_distinct_res_paired)
        }

        paired_vectors <- paired_test_vectors(
          df_test,
          var1_col,
          var2_col,
          pairing_key_col,
          "t-test"
        )
        var1_before <- paired_vectors$before
        var1_after <- paired_vectors$after

        # Call t.test with the two vectors.
        model <- t.test(var1_before, var1_after, paired = TRUE, ...)
      } else {
        model <- t.test(formula, data = df_test, ...)
      }

      class(model) <- c("ttest_exploratory", class(model))
      model$var1 <- var1_col
      model$var2 <- var2_col
      model$data <- df
      model$test_sig_level <- test_sig_level
      model$sig.level <- sig.level
      model$cohens_d <- cohens_d # model$d seems to be already used for something.
      model$cohens_d_to_detect <- cohens_d_to_detect
      model$power <- power
      model$v1 <- count_df[[1]][1] 
      model$n1 <- count_df$n[1]
      model$v2 <- count_df[[1]][2] 
      model$n2 <- count_df$n[2]
      model$base.level <- base.level
      model$data_type <- "raw"
      model
    }, error = function(e){
      if(length(grouped_cols) > 0) {
        # In repeat-by case, we report group-specific error in the Summary table,
        # so that analysis on other groups can go on.
        class(e) <- c("ttest_exploratory", class(e))
        e
      } else {
        stop(e)
      }
    })
  }
  do_on_each_group(df, ttest_each, name = "model", with_unnest = FALSE)
}

#' @export
glance.ttest_exploratory <- function(x) {
  if ("error" %in% class(x)) {
    ret <- tibble::tibble(Note = x$message)
    return(ret)
  }
  ret <- broom:::glance.htest(x) # for t-test. the returned content is same as tidy.
  ret
}

#' @export
tidy.ttest_exploratory <- function(x, type="model", conf_level=0.95) {
  if (type == "model") {
    if ("error" %in% class(x)) {
      if (!is.null(x$v1) && !is.null(x$v2) && !is.null(x$n1) && !is.null(x$n2)) {
        ret <- tibble::tibble(`Rows`=x$n1+x$n2, n1=x$n1, n2=x$n2, Note = x$message)
        ret <- ret %>% dplyr::rename(!!rlang::sym(paste0("Rows (", x$v1, ")")):=n1)
        ret <- ret %>% dplyr::rename(!!rlang::sym(paste0("Rows (", x$v2, ")")):=n2)
      }
      else {
        ret <- tibble::tibble(Note = x$message)
      }
      return(ret)
    }

    note <- NULL
    ret <- broom:::tidy.htest(x)
    if (is.null(ret$estimate)) { # estimate is empty when var.equal = TRUE.
                                 # Looks like an issue from broom. Working it around.
      ret <- ret %>% dplyr::mutate(estimate = estimate1 - estimate2)
    }

    # Aggregated t-tests already calculate the standard error directly. Using
    # estimate / statistic only works when the null difference is zero; with a
    # nonzero mu, t = (estimate - mu) / stderr. Keep the old fallback for raw
    # t-tests, whose htest object does not carry the precomputed stderr.
    if (!is.null(x$stderr)) {
      ret <- ret %>% dplyr::mutate(stderr = !!x$stderr)
    } else {
      null_value <- if (is.null(x$null.value)) 0 else unname(x$null.value)[1]
      ret <- ret %>% dplyr::mutate(stderr = (estimate - !!null_value) / statistic)
    }

    # Get sample sizes for the 2 groups (n1, n2).
    n1 <- x$n1 # number of 1st class
    n2 <- x$n2 # number of 2nd class
    v1 <- x$v1 # value for 1st class
    v2 <- x$v2 # value for 2nd class
    # t.test seems to consider the 2nd category based on alphabetical/numerical/factor sort as the base category.
    # Since group_by/summarize also sorts the group based on alphabetical/numerical/factor order, we can assume that the v2 is the base category.
    ret <- ret %>% dplyr::mutate(base.level = !!x$base.level)
    if (is.null(x$power)) {
      # If power is not specified in the arguments, estimate current power.
      # TODO: pwr functions does not seem to have argument for equal variance. Is it ok? 
      tryCatch({ # pwr function can return error from equation resolver. Catch it rather than stopping the whole thing.
        if (x$method == "Paired t-test") {
          # If paired, we should be able to assume n1 == n2.
          power_res <- pwr::pwr.t.test(n = n1, d = x$cohens_d_to_detect, sig.level = x$sig.level, type = "two.sample", alternative = x$alternative)
        }
        else {
          power_res <- pwr::pwr.t2n.test(n1 = n1, n2= n2, d = x$cohens_d_to_detect, sig.level = x$sig.level, alternative = x$alternative)
        }
        power_val <- power_res$power
      }, error = function(e) {
        note <- e$message
        power_val <<- NA_real_
      })

      ret <- ret %>% dplyr::select(estimate, stderr, statistic, p.value, parameter, conf.low, conf.high, base.level) %>%
        dplyr::mutate(d=!!(x$cohens_d), power=!!power_val, beta=1.0-!!power_val) %>%
        dplyr::rename(`t Value`=statistic,
                      `P Value`=p.value,
                      `DF`=parameter,
                      Difference=estimate,
                      `Std Error`=stderr,
                      `Conf High`=conf.high,
                      `Conf Low`=conf.low,
                      `Base Level`=base.level,
                      `Cohen's D`=d,
                      `Power`=power,
                      `Type 2 Error`=beta)
    }
    else {
      # If required power is specified in the arguments, estimate required sample size. 
      # TODO: pwr functions does not seem to have argument for equal variance. Is it ok? 
      tryCatch({ # pwr function can return error from equation resolver. Catch it rather than stopping the whole thing.
        power_res <- pwr::pwr.t.test(d = x$cohens_d_to_detect, sig.level = x$sig.level, power = x$power, alternative = x$alternative)
        required_sample_size <- power_res$n
      }, error = function(e) {
        note <<- e$message
        required_sample_size <<- NA_real_
      })
      ret <- ret %>% dplyr::select(statistic, p.value, parameter, estimate, conf.low, conf.high, base.level) %>%
        dplyr::mutate(d=!!(x$cohens_d), power=!!(x$power), beta=1.0-!!(x$power)) %>%
        dplyr::mutate(current_sample_size=min(!!n1,!!n2), required_sample_size=required_sample_size) %>%
        dplyr::rename(`t Value`=statistic,
                      `P Value`=p.value,
                      `DF`=parameter,
                      Difference=estimate,
                      `Conf High`=conf.high,
                      `Conf Low`=conf.low,
                      `Base Level`=base.level,
                      `Cohen's D`=d,
                      `Target Power`=power,
                      `Target Type 2 Error`=beta,
                      `Current Sample Size (Each Group)`=current_sample_size,
                      `Required Sample Size (Each Group)`=required_sample_size)
    }
    ret <- ret %>% dplyr::mutate(`Rows`=!!(n1+n2))
    ret <- ret %>% dplyr::mutate(!!rlang::sym(paste0("Rows (", v1, ")")):=!!n1)
    ret <- ret %>% dplyr::mutate(!!rlang::sym(paste0("Rows (", v2, ")")):=!!n2)
    if (!is.null(note)) { # Add Note column, if there was an error from pwr function.
      ret <- ret %>% dplyr::mutate(Note=!!note)
    }
  }
  else if (type == "data_summary") { #TODO consolidate with code in tidy.anova_exploratory
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    conf_threshold = 1 - (1 - conf_level)/2
    if (x$data_type == "raw") {
      ret <- x$data %>% dplyr::group_by(!!rlang::sym(x$var2)) %>%
        dplyr::summarize(`Rows`=length(!!rlang::sym(x$var1)),
                         Mean=mean(!!rlang::sym(x$var1), na.rm=TRUE),
                         `Std Deviation`=sd(!!rlang::sym(x$var1), na.rm=TRUE),
                         # std error definition: https://www.rdocumentation.org/packages/plotrix/versions/3.7/topics/std.error
                         `Std Error of Mean`=sd(!!rlang::sym(x$var1), na.rm=TRUE)/sqrt(sum(!is.na(!!rlang::sym(x$var1)))),
                         # Note: Use qt (t distribution) instead of qnorm (normal distribution) here.
                         # For more detail take a look at 10.5.1 A slight mistake in the formula of "Learning Statistics with R" 
                         `Conf High` = Mean + `Std Error of Mean` * qt(p=!!conf_threshold, df=`Rows`-1),
                         `Conf Low` = Mean - `Std Error of Mean` * qt(p=!!conf_threshold, df=`Rows`-1),
                         `Minimum`=min(!!rlang::sym(x$var1), na.rm=TRUE),
                         `Maximum`=max(!!rlang::sym(x$var1), na.rm=TRUE)) %>%
        dplyr::select(!!rlang::sym(x$var2),
                      `Rows`,
                      Mean,
                      `Conf Low`,
                      `Conf High`,
                      `Std Error of Mean`,
                      `Std Deviation`,
                      `Minimum`,
                      `Maximum`)
    }
    else { # x$data_type == "aggregated"
      stderr <- c(x$s1/sqrt(x$n1), x$s2/sqrt(x$n2))
      ci_radius <- stderr * qt(p=conf_threshold, df=c(x$n1, x$n2)-1)
      ret <- tibble::tibble(
                      group_ = c(x$v1, x$v2),
                      `Rows` = c(x$n1, x$n2),
                      Mean = c(x$m1, x$m2),
                      `Conf Low` = c(x$m1, x$m2) - ci_radius,
                      `Conf High` = c(x$m1, x$m2) + ci_radius,
                      `Std Error of Mean` = stderr,
                      `Std Deviation` = c(x$s1, x$s2)
      )
      ret <- ret %>% dplyr::rename(!!rlang::sym(x$var2):=group_)
    }
  }
  else if (type == "prob_dist") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    ret <- generate_ttest_density_data(x$statistic, p.value=x$p.value, x$parameter, sig_level=x$test_sig_level, alternative=x$alternative)
    ret
  }
  else if (type == "prob_dist_diff") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    # Data for the probability distribution (line) chart on the DIFFERENCE scale. This is
    # the sampling distribution of the difference of means under H0 "no difference", i.e.
    # the t-value distribution relocated/rescaled onto the difference axis via
    # difference = null difference + t * stderr. We reuse the t-value generator
    # and remap its x column so the shading semantics (critical region, sig.level
    # based) stay identical to the t-value tab. The marked statistic point lands
    # at the observed difference and the curve peaks at the hypothesized
    # difference.
    # estimate is c(mean of group1, mean of group2) for an unpaired test, or a single
    # value (mean of the differences) for a paired test.
    est <- unname(x$estimate)
    difference <- if (length(est) >= 2) est[1] - est[2] else est[1]
    null_value <- if (is.null(x$null.value)) 0 else unname(x$null.value)[1]
    t_stat <- unname(x$statistic)
    se_val <- if (!is.null(x$stderr)) {
      unname(x$stderr)[1]
    } else if (!is.na(t_stat) && t_stat != 0) {
      abs((difference - null_value) / t_stat)
    } else {
      NA_real_
    }
    if (is.na(se_val) || se_val == 0) {
      ret <- tibble::tibble(x = numeric(0), y = numeric(0)) # degenerate input -> chart no-ops
    } else {
      ret <- generate_ttest_density_data(t = t_stat, p.value = x$p.value, df = unname(x$parameter),
                                         sig_level = x$test_sig_level, alternative = x$alternative) %>%
        dplyr::mutate(x = null_value + x * se_val)
    }
    ret
  }
  else { # type == "data"
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    ret <- x$data
  }
  ret
}

# Mean of the reference normal distribution (non-exact cases) for Wilcoxon test.
wilcox_norm_dist_mean <- function(alternative, paired, statistic, n1, n2) {
  if (!paired) {
    if (alternative == "two.sided") {
      if (statistic - n1*n2/2 >= 0) {
        correction <- 0.5
      }
      else {
        correction <- -0.5
      }
    }
    else if (alternative == "greater") {
      correction <- 0.5
    }
    else if (alternative == "less") {
      correction <- -0.5
    }
    else {
      stop("Invalid alternative value.")
    }
    return(correction + n1*n2/2) 
  }
  else {
    if (alternative == "two.sided") {
      if (statistic - n1*(n1 + 1)/4 >= 0) {
        correction <- 0.5
      }
      else {
        correction <- -0.5
      }
    }
    else if (alternative == "greater") {
      correction <- 0.5
    }
    else if (alternative == "less") {
      correction <- -0.5
    }
    else {
      stop("Invalid alternative value.")
    }
    return(correction + n1*(n1 + 1)/4) 
  }
}

# Standard deviation of the reference normal distribution (non-exact cases) for Wilcoxon test.
wilcox_norm_dist_sd <- function(alternative, paired, statistic, n1, n2, tie_counts) {
  if (!paired) {
    sqrt(n1*n2/12*(n1 + n2 + 1 - sum(tie_counts^3 - tie_counts)/((n1 + n2)*(n1 + n2 -1))))
  }
  else {
    sqrt(n1*(n1 + 1)*(2*n1 + 1)/6 - sum(tie_counts^3 - tie_counts)/12)/2
  }
}

#' Wrapper for Wilcoxon rank sum test and signed-rank test for Analytics View
#' @export
#' @param conf.int - Whether to calculate estimate and confidence interval. Default FALSE. Passed to wilcox.test as part of ...
#' @param conf.level - Level of confidence for confidence interval. Passed to wilcox.test as part of ...
#' @param pairing_key - Optional column used to align paired observations.
exp_wilcox <- function(df, var1, var2, func2 = NULL, test_sig_level = 0.05, paired = FALSE, ..., pairing_key = NULL) {
  var1_col <- col_name(substitute(var1))
  var2_col <- col_name(substitute(var2))
  pairing_key_col <- col_name(substitute(pairing_key))
  grouped_cols <- grouped_by(df)

  if (!is.null(func2)) {
    if (lubridate::is.Date(df[[var2_col]]) || lubridate::is.POSIXct(df[[var2_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := extract_from_date(!!rlang::sym(var2_col), type=!!func2))
    }
    else if (is.numeric(df[[var2_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := extract_from_numeric(!!rlang::sym(var2_col), type=!!func2))
    }
  }

  # For logical explanatory variable, make it a factor and adjust label order so that
  # the calculated difference is TRUE case - FALSE case, which intuitively makes better sense.
  var2_logical <- is.logical(df[[var2_col]])
  if (var2_logical) {
    df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := factor(!!rlang::sym(var2_col), levels=c("TRUE", "FALSE")))
  }
  
  n_distinct_res <- n_distinct(df[[var2_col]]) # save n_distinct result to avoid repeating the relatively expensive call.
  if (n_distinct_res != 2) {
    if (n_distinct_res == 3 && any(is.na(df[[var2_col]]))) { # automatically filter NA to make number of category 2, if it is the 3rd category.
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(var2_col)))
    }
    else {
      stop_explanatory_variable_needs_2_unique_values(n_distinct_res)
    }
  }

  # For the paired Wilcoxon test, we actually use the 2-vector interface
  # instead of the formula interface. See each_func for details.
  # Please keep the following for the reference.
  # https://bugs.r-project.org/show_bug.cgi?id=14359
  if (paired) {
    formula = as.formula(paste0('Pair(`', var1_col, '`, `', var2_col, '`) ~ 1'))
  } else {
    formula = as.formula(paste0('`', var1_col, '`~`', var2_col, '`'))
  }

  each_func <- function(df) {
    tryCatch({
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(var1_col))) # Remove NA from the target column.
      if (nrow(df) == 0) {
        stop("There is no data left after removing NA.")
      }
      # Re-check regardless of grouping -- see tam#38168 (same fix applied to
      # exp_ttest for this hand-copied block). The top-level check (before
      # this each_func runs) can pass even when the target-column NA rows
      # removed just above coincide entirely with one explanatory-variable
      # group.
      n_distinct_res_each <- n_distinct(df[[var2_col]])
      if (n_distinct_res_each != 2) {
        stop_explanatory_variable_needs_2_unique_values(n_distinct_res_each)
      }
      # Adjust the factor levels since t.test consideres the 2nd level to be the base, which is not what we want.
      # We keep the original df as is, since we want to keep the original factor order for display purpose.
      if (var2_logical) {
        df_test <- df
      }
      else if (is.numeric(df[[var2_col]])) {
        # If numeric, we want the smaller number to be the base, e.g. in case of 0, 1, 0 should be the base.
        df_test <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := forcats::fct_rev(as.factor(!!rlang::sym(var2_col))))
      }
      else if (is.factor(df[[var2_col]])) {
        # For factor, drop unused levels and revert the factor levels since we want the first actually used level to be the base, just like linear regression.
        df_test <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := forcats::fct_rev(forcats::fct_drop(!!rlang::sym(var2_col))))
      }
      else {
        # For character and others, majority should become the base.
        df_test <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := forcats::fct_rev(forcats::fct_infreq(as.factor(!!rlang::sym(var2_col)))))
      }
      base.level <- levels(df_test[[var2_col]])[2]
      if (paired) {
        paired_vectors <- paired_test_vectors(
          df_test,
          var1_col,
          var2_col,
          pairing_key_col,
          "Wilcoxon test"
        )
        var1_before <- paired_vectors$before
        var1_after <- paired_vectors$after

        # Call wilcox.test with the two vectors.
        model <- wilcox.test(var1_before, var1_after, paired = TRUE, ...)
      } else {
        model <- wilcox.test(formula, data = df_test, ...)
      }
      count_df <- df %>% group_by(!!rlang::sym(var2_col)) %>% dplyr::summarize(n=n())
      class(model) <- c("wilcox_exploratory", class(model))
      model$var1 <- var1_col
      model$var2 <- var2_col
      model$paired <- paired
      model$n1 <- count_df$n[1]
      model$n2 <- count_df$n[2]
      model$test_sig_level <- test_sig_level
      model$base.level <- base.level
      model$data <- df
      model
    }, error = function(e){
      if(length(grouped_cols) > 0) {
        # In repeat-by case, we report group-specific error in the Summary table,
        # so that analysis on other groups can go on.
        class(e) <- c("wilcox_exploratory", class(e))
        e
      } else {
        stop(e)
      }
    })
  }
  do_on_each_group(df, each_func, name = "model", with_unnest = FALSE)
}

#' @export
tidy.wilcox_exploratory <- function(x, type="model", conf_level=0.95) {
  if (type == "model") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble(Note = x$message)
      return(ret)
    }

    note <- NULL
    ret <- broom:::tidy.htest(x)
    if (!is.null(x$estimate)) { # Result is with estimate and confidence interval
      ret <- ret %>% dplyr::select(statistic, p.value, estimate, conf.low, conf.high, method)
    }
    else {
      ret <- ret %>% dplyr::select(statistic, p.value, method)
    }

    # Get sample sizes for the 2 groups (n1, n2).
    data_summary <- x$data %>% dplyr::group_by(!!rlang::sym(x$var2)) %>%
      dplyr::summarize(n_rows=length(!!rlang::sym(x$var1)))
    n1 <- data_summary$n_rows[[1]] # number of 1st class
    n2 <- data_summary$n_rows[[2]] # number of 2nd class
    v1 <- data_summary[[x$var2]][[1]] # value for 1st class
    v2 <- data_summary[[x$var2]][[2]] # value for 2nd class

    # Switch the name of statistic based on the type of performed test.
    if (stringr::str_detect(ret$method[[1]], "signed rank")) {
      ret <- ret %>% dplyr::rename(`W Value`=statistic)
    }
    else if (stringr::str_detect(ret$method[[1]], "rank sum")) { # Intentionally matching with just "rank sum" to match "Wilcoxon rank sum exact test" too.
      ret <- ret %>% dplyr::rename(`U Value`=statistic)
    }

    if (!is.null(x$estimate)) { # Result is with estimate and confidence interval
      # wilcox.test, just like t.test, seems to consider the 2nd category based on alphabetical/numerical/factor sort as the base category.
      # Since group_by/summarize also sorts the group based on alphabetical/numerical/factor order, we can assume that the v2 is the base category.
      ret <- ret %>% dplyr::mutate(base.level = !!x$base.level)
      ret <- ret %>% dplyr::relocate(base.level, .after = conf.high)
      ret <- ret %>% dplyr::rename(`P Value`=p.value,
                     Difference=estimate,
                     `Conf High`=conf.high,
                     `Conf Low`=conf.low,
                     `Base Level`=base.level,
                     `Method`=method)
    }
    else {
      ret <- ret %>% dplyr::mutate(base.level = !!x$base.level)
      ret <- ret %>% dplyr::relocate(base.level, .after = p.value)
      ret <- ret %>% dplyr::rename(`P Value`=p.value,
                     `Base Level`=base.level,
                     `Method`=method)
    }

    ret <- ret %>% dplyr::mutate(`Rows`=!!(n1+n2))
    ret <- ret %>% dplyr::mutate(!!rlang::sym(paste0("Rows (", v1, ")")):=!!n1)
    ret <- ret %>% dplyr::mutate(!!rlang::sym(paste0("Rows (", v2, ")")):=!!n2)
    if (!is.null(note)) { # Code to add Note column if there was an error. Not used for this particular function yet.
      ret <- ret %>% dplyr::mutate(Note=!!note)
    }
  }
  else if (type == "data_summary") { #TODO consolidate with code in tidy.anova_exploratory
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    conf_threshold = 1 - (1 - conf_level)/2
    ret <- x$data %>% dplyr::group_by(!!rlang::sym(x$var2)) %>%
      dplyr::summarize(`Rows`=length(!!rlang::sym(x$var1)),
                       Mean=mean(!!rlang::sym(x$var1), na.rm=TRUE),
                       `Std Deviation`=sd(!!rlang::sym(x$var1), na.rm=TRUE),
                       # std error definition: https://www.rdocumentation.org/packages/plotrix/versions/3.7/topics/std.error
                       `Std Error of Mean`=sd(!!rlang::sym(x$var1), na.rm=TRUE)/sqrt(sum(!is.na(!!rlang::sym(x$var1)))),
                       # Note: Use qt (t distribution) instead of qnorm (normal distribution) here.
                       # For more detail take a look at 10.5.1 A slight mistake in the formula of "Learning Statistics with R" 
                       `Conf High` = Mean + `Std Error of Mean` * qt(p=conf_threshold, df=`Rows`-1),
                       `Conf Low` = Mean - `Std Error of Mean` * qt(p=conf_threshold, df=`Rows`-1),
                       `Minimum`=min(!!rlang::sym(x$var1), na.rm=TRUE),
                       `Maximum`=max(!!rlang::sym(x$var1), na.rm=TRUE)) %>%
      dplyr::select(!!rlang::sym(x$var2),
                    `Rows`,
                    Mean,
                    `Conf Low`,
                    `Conf High`,
                    `Std Error of Mean`,
                    `Std Deviation`,
                    `Minimum`,
                    `Maximum`)
  }
  else if (type == "prob_dist") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    tie_counts <- table(x$data[[x$var1]])
    if (x$n1 < 50 && x$n2 < 50 && max(tie_counts) <= 1) { # Use exact method as wilcox.test does.
      if (x$paired) {
        ret <- generate_signrank_density_data(x$statistic, p.value=x$p.value, x$n1, sig_level=x$test_sig_level, alternative=x$alternative)
      }
      else {
        ret <- generate_wilcox_density_data(x$statistic, p.value=x$p.value, x$n1, x$n2, sig_level=x$test_sig_level, alternative=x$alternative)
      }
    }
    else {
      mu <- wilcox_norm_dist_mean(x$alternative, x$paired, x$statistic, x$n1, x$n2)
      sigma <- wilcox_norm_dist_sd(x$alternative, x$paired, x$statistic, x$n1, x$n2, tie_counts)
      ret <- generate_norm_density_data(x$statistic, p.value=x$p.value, mu, sigma, sig_level=x$test_sig_level, alternative=x$alternative)
    }
    ret
  }
  else { # type == "data"
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    ret <- x$data
  }
  ret
}


# Function to perform the transformation
# column_list: e.g. list("col1", new_col=c("col2", "col3", "col4"))
gather_repeated_measures <- function(df, column_list, value_col_name) {
  new_col_name <- names(column_list)[1]
  cols_to_gather <- column_list[[1]]
  
  if (length(column_list) > 1) {
    cols_to_keep <- column_list[[1]]
    cols_to_gather <- column_list[[2]]
    new_col_name <- names(column_list[2])
  }
  
  # filter out rows that have NA in the columns to gather
  df <- df %>% filter(if_all(all_of(cols_to_gather), ~ !is.na(.)))

  df_transformed <- df %>%
    dplyr::select(if (length(column_list) > 1) all_of(cols_to_keep), all_of(cols_to_gather)) %>%
    tidyr::pivot_longer(
      cols = all_of(cols_to_gather),
      names_to = new_col_name,
      values_to = value_col_name
    )
  
  return(df_transformed)
}

# Returns the column names in the long-format data returned by gather_repeated_measures is applied.
get_gather_repeated_measures_colnames <- function(column_list) {
  if (length(column_list) > 1) { # This means 2-way repeated-measures ANOVA.
    cols_to_keep <- column_list[[1]]
    new_col_name <- names(column_list[2])
  } else { # This means 1-way repeated-measures ANOVA.
    cols_to_keep <- NULL
    new_col_name <- names(column_list[1])
  }
  
  resulting_colnames <- c(cols_to_keep, new_col_name)
  return(resulting_colnames)
}


#' ANOVA wrapper for Analytics View
#' @export
#' @param var1 - The column for dependent variable
#' @param var2 - The column for the categorical independent variable(s).
#'               If it is a single column, it can be specified with unquoted column name.
#'               If there are 2 columns (2-way ANOVA case), it is a character vector with 2 elements of character.
#' @param test_sig_level - Significance level for the t-test ifself.
#' @param sig.level - Significance level for power analysis.
#' @param f - Effect size.
#' @param power - Power.
#' @param beta - Type 2 error.
#' @param outlier_filter_type - Type of outlier filter.
#' @param outlier_filter_threshold - Threshold for outlier filter.
#' @param with_interaction - Whether to include interaction term.
#' @param with_repeated_measures - Whether to include repeated measures.
#' @param var.equal - Whether to assume equal variances. 
#'                   If you set it to FALSE, it will run Welch's ANOVA.
#'                   Applicable only to one-way ANOVA. Default is FALSE.
exp_anova <- function(df, var1, var2, covariates = NULL, func2 = NULL, covariate_funs = NULL, test_sig_level = 0.05,
                      sig.level = 0.05, f = NULL, power = NULL, beta = NULL,
                      outlier_filter_type = NULL, outlier_filter_threshold = NULL,
                      with_interaction = FALSE, with_repeated_measures = FALSE,
                      var.equal = FALSE, ...) {
  if (!is.null(power) && !is.null(beta) && (power + beta != 1.0)) {
    stop("Specify only one of Power or Type 2 Error, or they must add up to 1.0.")
  }
  if (is.null(power) && !is.null(beta)) {
    power <- 1.0 - beta
  }
  var1_ <- substitute(var1)
  if (class(var1_) == "name") { # To be able to handle wide-data too, we need to handle both unquoted existing column name, and quoted new column name.
    var1_col <- col_name(var1_)
  }
  else {
    var1_col <- var1
  }
  var2_ <- substitute(var2)
  if (class(var2_) == "name") { # For backward compatibility with pre-6.13 when we only had one-way ANOVA.
    var2_col <- col_name(var2_)
  }
  else {
    var2_col <- var2
  }
  # If var2_col is a list, convert it to a character vector.
  if (is.list(var2_col)) {
    df <- gather_repeated_measures(df, var2_col, var1_col)
    var2_col <- get_gather_repeated_measures_colnames(var2_col)
  }

  grouped_cols <- grouped_by(df)

  # Note that applying preprocessing function is taken care of by the analytics view framework now, and this code applying func2
  # is not currently used.
  if (!is.null(func2)) {
    for (i in 1:length(func2)) {
      if (lubridate::is.Date(df[[var2_col[i]]]) || lubridate::is.POSIXct(df[[var2_col[i]]])) {
        df <- df %>% dplyr::mutate(!!rlang::sym(var2_col[i]) := extract_from_date(!!rlang::sym(var2_col[i]), type=!!func2[i]))
      }
      else if (is.numeric(df[[var2_col[i]]])) {
        df <- df %>% dplyr::mutate(!!rlang::sym(var2_col[i]) := extract_from_numeric(!!rlang::sym(var2_col[i]), type=!!func2[i]))
      }
    }
  }
  
  for (i in 1:length(var2_col)) {
    if (n_distinct(df[[var2_col[i]]]) < 2) {
      stop(paste0("The explanatory variable needs to have 2 or more unique values."))
    }
  }

  # If explanatory variable(s) are numeric, logical, character, or Date/POSIXct, convert
  # them into factor. Previously only numeric was handled: a logical
  # categoryColumn crashed model fitting with an opaque array-dims error
  # (`dims [product N] do not match...`), and a Date/POSIXct categoryColumn
  # (e.g. after a client-side "Round: Year" conversion, which keeps the
  # column Date-classed) crashed with "contrasts apply only to factors".
  # tam#38168.
  for (i in 1:length(var2_col)) {
    col_i <- df[[var2_col[[i]]]]
    if (is.numeric(col_i) || is.logical(col_i) || is.character(col_i) ||
        lubridate::is.Date(col_i) || lubridate::is.POSIXct(col_i)) {
      df[[var2_col[[i]]]] <- factor(col_i)
    }
  }

  # Apply preprocessing functions to the covariates.
  if (!is.null(covariates) && !is.null(covariate_funs)) {
    df <- df %>% mutate_predictors(covariates, covariate_funs)
    # Expand the set of modified column names after the mutate_predictors call.
    covariates <- names(unlist(covariate_funs))
  }

  # For ANCOVA or one-way ANOVA, parepare common var2 order to display un-adjusted/adjusted means everywhere.
  if (!is.null(covariates) || length(var2_col) == 1) {
    common_var2_order <- (df %>% ungroup() %>% group_by(!!rlang::sym(var2_col)) %>% summarize(mean=mean(!!rlang::sym(var1_col), na.rm=TRUE)) %>% arrange(desc(mean)))[[var2_col]]
  }

  anova_each <- function(df) {
    tryCatch({
      # Keep only the relevant columns.
      df <- df %>% dplyr::select(c(var1_col, var2_col, covariates))

      # Replace column names with names like c1_, c2_...
      clean_df <- df
      names(clean_df) <- paste0("c",1:length(colnames(clean_df)), "_")
      # Forward mapping of column names.
      name_map <- colnames(clean_df)
      names(name_map) <- colnames(df)
      # Reverse mapping of variable names.
      terms_mapping <- names(name_map)
      names(terms_mapping) <- name_map
      var1_col <- name_map[var1_col]
      var2_col <- name_map[var2_col]
      names(var2_col) <- NULL
      if (!is.null(covariates)) {
        covariates <- name_map[covariates]
      }
      df <- clean_df
      if (with_repeated_measures) {
        # For repeated measures ANOVA, add a column for the subject ID.
        # If 2-way, this is a mixed-design repeated-measures model. Treat only the 2nd variable as a repeated measure.
        # This have to be done after the column name mapping so that subject_id is not mapped.
        df <- df %>% group_by(!!rlang::sym(var2_col[length(var2_col)])) %>% mutate(subject_id = row_number()) %>% ungroup()
      }
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(var1_col))) # Remove NA from the target column.
      if (nrow(df) == 0) {
        stop("There is no data left after removing NA.")
      }

      if (is.null(covariates)) { # 2-way/1-way ANOVA case
        if (with_interaction) {
          collapse_str <- "`*`"
        }
        else {
          collapse_str <- "`+`"
        }
        if (with_repeated_measures) {
          # If 2-way, mixed-design repeated-measures model. Treat only the 2nd variable as a repeated measure.
          formula <- as.formula(paste0('`', var1_col, '`~`', paste(var2_col, collapse=collapse_str), '` + Error(subject_id / (`', var2_col[length(var2_col)], '`))'))
        }
        else {
          formula <- as.formula(paste0('`', var1_col, '`~`', paste(var2_col, collapse=collapse_str), '`'))
        }
      }
      else { # ANCOVA case
        if (!with_interaction) {
          formula <- as.formula(paste0('`', var1_col, '`~`', var2_col, '`+`', paste(covariates, collapse="`+`"), '`'))
        }
        else {
          # Include all covariates and their interactions with the explanatory variable.
          # `group * (cov1 + cov2)` expands to `group + cov1 + cov2 + group:cov1 + group:cov2`.
          formula <- as.formula(paste0('`', var1_col, '`~`', var2_col, '`*(`',
                                       paste(covariates, collapse = "`+`"), '`)'))
        }
      }

      # For ANCOVA/2-way ANOVA case. Prepare contrasts setting to match SPSS.
      # http://www.statscanbefun.com/rblog/2015/8/27/ensuring-r-generates-the-same-anova-f-values-as-spss
      if (!is.null(covariates) || length(var2_col) > 1) {
        contrasts_list <- as.list(rep("contr.helmert", length(var2_col)))
        names(contrasts_list) <- var2_col
      }
      else {
        contrasts_list <- list()
      }

      if (!is.null(outlier_filter_type)) { #TODO: duplicated code with exp_ttest.
        is_outlier <- function(x) {
          res <- detect_outlier(x, type=outlier_filter_type, threshold=outlier_filter_threshold) %in% c("Lower", "Upper")
          res
        }
        df$.is.outlier <- FALSE #TODO: handle possibility of name conflict.
        df$.is.outlier <- df$.is.outlier | is_outlier(df[[var1_col]])
        df <- df %>% dplyr::filter(!.is.outlier)
        df$.is.outlier <- NULL
      }

      if (!with_repeated_measures) {
        # oneway.test() and lm() do not use the rows with NA in a category or a covariate. Remove them so that the sum
        # of squares, effect sizes, number of rows and power are from the same rows as the test. (tam#42083)
        df <- df %>% tidyr::drop_na(dplyr::all_of(unname(c(var2_col, covariates))))
      }

      # Re-check regardless of grouping -- see tam#38168 (same fix applied to
      # exp_ttest for this hand-copied block, "TODO: duplicated code with
      # exp_ttest" above). The top-level check can pass even when outlier
      # removal just above empties one explanatory-variable group entirely.
      # Group with NA and another category does not seem to work well with aov. Eliminating such case too. TODO: We could replace NA with an explicit level.
      for (i in 1:length(var2_col)) {
        n_distinct_res_each <- n_distinct(df[[var2_col[i]]], na.rm=TRUE)
        if (n_distinct_res_each < 2) {
          stop(paste0("The explanatory variable needs to have 2 or more unique values."))
        }
      }
      # It seems that the 2nd row of broom:::tidy.aov(x) is missed, if no group has more than 1 row. Check it here, rather than handling it later.
      # Checking max_n alone only catches the all-groups-degenerate case;
      # one lone group with n=1 among otherwise-normal groups (max_n > 1)
      # passed this guard and fell through to oneway.test()'s own raw,
      # unfriendly error instead of getting the same graceful degradation
      # as the all-tiny case. This requirement applies to the one-way
      # oneway.test() path; lm()-based two-way ANOVA and ANCOVA can be
      # estimable with an unbalanced design containing a singleton cell.
      # tam#38168.
      if (is.null(covariates) && length(var2_col) == 1 && !with_repeated_measures) {
        # tam#39339: The factor levels were fixed before the NA / outlier filtering above, so a level can have no
        # rows left here. nlevels() and tapply() below (var.equal = TRUE) would count it, giving wrong DF and NA SS / MS.
        # Drop such levels. Two-way ANOVA has the same exposure, but it is not handled here.
        if (is.factor(df[[var2_col]])) {
          df[[var2_col]] <- droplevels(df[[var2_col]])
        }
        count_df <- df %>% group_by(!!!rlang::syms(as.character(var2_col))) %>% summarize(n=n()) %>% ungroup() %>% summarize(min_n=min(n),tot_n=sum(n))
        if (count_df$min_n <= 1) {
          e <- simpleError("Every group needs to have 2 or more rows.")
          class(e) <- c("anova_exploratory", class(e))
          e$n <- count_df$tot_n
          return(e)
        }
      }
      if (with_repeated_measures) {
        model <- afex::aov_car(formula, data = df, type = "III")
        # aov_car() does not use the subjects with missing data. Same as the above, remove their rows. (tam#42083)
        df <- df %>% dplyr::filter(subject_id %in% model$data$long$subject_id)
      }
      else if (!is.null(covariates) || length(var2_col) > 1) {
        # For ANCOVA/2-way ANOVA, use lm() rather than aov(), since we need F statistic and P value as a lm in our summary later.
        model <- lm(formula, data = df, contrasts = contrasts_list, ...)
        # Calculate type 3 some of square and attach to the model.
        tryCatch({
          ss3 <- broom::tidy(car::Anova(model, type="III"))
        }, error = function(e) { # This can fail depending on the data.
          # car::Anova(x, type="III") fails with "there are aliased coefficients
          # in the model" for more than one root cause -- 2-way ANOVA with
          # interaction and an empty cell (a combination of categories with no
          # rows), but ALSO ANCOVA with a constant or collinear covariate, which
          # can happen with with_interaction=FALSE too. The gate previously only
          # fired for the interaction case, so the constant/collinear-covariate
          # case fell through to this raw car::Anova message instead of a
          # friendly one. tam#38168.
          if (any(stringr::str_detect(e$message, "there are aliased coefficients in the model"))) {
            alias_message <- 'The model could not be fit. Likely causes: a covariate with no variation (constant), a covariate collinear with another covariate or with the group variable, or (with interaction enabled) a combination of categories with no rows. Try removing or adjusting the covariate(s), or disabling interaction.'
            # Grouped analyses surface errors as a per-group Note. Keep that
            # established behavior instead of sending the EXP-ANA translation
            # code down a path that deliberately rethrows grouped errors.
            if (length(grouped_cols) > 0) {
              stop(alias_message)
            }
            stop(paste0('EXP-ANA-9 :: [] :: ', alias_message))
          }
          else {
            stop(e)
          }
        })
        model$ss3 <- ss3
      }
      else {
        # One-way ANOVA case.
        # Use oneway.test() for one-way ANOVA.
        model <- oneway.test(formula, data = df, var.equal = var.equal)
        # Create a lm object for post-hoc test.
        model$lm.model <- lm(formula, data = df)
        # Remember the var.equal argument.
        model$var.equal <- var.equal

        # Calculate metrics 
        if (var.equal) {
          # Equal variance caase (standard ANOVA)

          # Calculate residuals.
          group_means <- tapply(df[[var1_col]], df[[var2_col]], mean)
          model$residuals <- df[[var1_col]] - group_means[df[[var2_col]]]

          n_groups <- nlevels(df[[var2_col]])
          n_total <- nrow(df)
          
          # Degrees of freedom
          df_groups <- n_groups - 1
          df_residuals <- n_total - n_groups
          
          # Calculate sums of squares
          grand_mean <- mean(df[[var1_col]])
          ss_total <- sum((df[[var1_col]] - grand_mean)^2)
          
          group_means <- tapply(df[[var1_col]], df[[var2_col]], mean)
          ss_groups <- sum(tapply(df[[var1_col]], df[[var2_col]], length) * 
                          (group_means - grand_mean)^2)
          
          ss_residuals <- ss_total - ss_groups
          
          # Mean squares
          ms_groups <- ss_groups / df_groups
          ms_residuals <- ss_residuals / df_residuals

        }
        else {
          # Unequal variance case (Welch's ANOVA)

          # Calculate standardized residuals.
          group_vars <- tapply(df[[var1_col]], df[[var2_col]], var)
          group_means <- tapply(df[[var1_col]], df[[var2_col]], mean)
          model$residuals <- (df[[var1_col]] - group_means[df[[var2_col]]]) / sqrt(group_vars[df[[var2_col]]])

          df_groups <- model$parameter[1]
          df_residuals <- model$parameter[2]
          # Group statistics
          group_stats <- aggregate(df[[var1_col]], 
                                by = list(df[[var2_col]]), 
                                FUN = function(x) c(mean = mean(x), 
                                                  var = var(x), 
                                                  n = length(x)))
          
          # Use the unweighted sum of squares. The inverse-variance weights of Welch's method are
          # only for the F value, and make this unitless, unlike ss_residuals. (tam#42083)
          grand_mean <- mean(df[[var1_col]])
          ss_groups <- sum(group_stats$x[,"n"] * (group_stats$x[,"mean"] - grand_mean)^2)
          ss_residuals <- sum((group_stats$x[,"n"] - 1) * group_stats$x[,"var"])
          
          ms_groups <- ss_groups / df_groups
          ms_residuals <- ss_residuals / df_residuals
        }

        # Create output data frame matching broom::tidy output format.
        model.tidy <- data.frame(
            term = c(var2_col, "Residuals"),
            df = c(df_groups, df_residuals),
            sumsq = c(ss_groups, ss_residuals),
            meansq = c(ms_groups, ms_residuals),
            statistic = c(model$statistic, NA),
            p.value = c(model$p.value, NA)
        )
        
        # Set row names to NULL to match broom::tidy output
        rownames(model.tidy) <- NULL
        # Save the broom::tidy like output for later use.
        model$model.tidy <- model.tidy

      }
      # calculate Cohen's f from actual data #TODO: Support 2-way case. Also, is this valid for ANCOVA?
      if (length(var2_col) == 1) {
        model$cohens_f <- calculate_cohens_f(df[[var1_col]], df[[var2_col]])
      }
      if (is.null(f)) {
        model$cohens_f_to_detect <- model$cohens_f
      }
      else {
        model$cohens_f_to_detect <- f
      }
      class(model) <- c("anova_exploratory", class(model))
      model$var1 <- var1_col
      model$var2 <- var2_col
      if (!is.null(covariates)) {
        model$covariates <- covariates
      }
      if (!is.null(covariates) || length(var2_col) == 1) {
        model$common_var2_order <- as.character(common_var2_order) # as.character is to strip names.
      }
      model$terms_mapping <- terms_mapping
      model$dataframe <- df # model$data is used in afex_aov class. Using model$dataframe to avoid conflict.
      model$test_sig_level <- test_sig_level
      model$sig.level <- sig.level
      model$power <- power
      model$with_interaction <- with_interaction
      model$with_repeated_measures <- with_repeated_measures 
      model
    }, error = function(e){
      if(length(grouped_cols) > 0 && !any(stringr::str_detect(e$message, 'EXP-ANA'))) {
        # In repeat-by case, we report group-specific error in the Summary table,
        # so that analysis on other groups can go on.
        # Also, since translation mechanism for EXP-ANA-xxx message is not there on the route with Note column,
        # fail over to just throwing error for those errors.
        class(e) <- c("anova_exploratory", class(e))
        e
      } else {
        stop(e)
      }
    })
  }
  do_on_each_group(df, anova_each, name = "model", with_unnest = FALSE)
}

#' @export
glance.anova_exploratory <- function(x) {
  if ("error" %in% class(x)) {
    ret <- tibble::tibble(Note = x$message)
    return(ret)
  }
  ret <- broom:::tidy.aov(x) %>% slice(1:1) # there is no glance.aov. take first row of tidy.aov.
  # Term value from tidy.aov() can be garbled on Windows with multibyte column name. Overwrite with not-garled value.
  if (!is.null(ret$term) && length(ret$term) > 0 && !is.null(x$xlevels) && length(x$xlevels) > 0) {
    ret$term[[1]] <- names(x$xlevels)[[1]]
  }
  ret
}

# Returns a data frame for pairwise contrast. This is a common utility function for "pairs" and "pairs_per_variable" type of the tidier.
get_pairwise_contrast_df <- function(x, formula, pairs_adjust) {
  if (is.null(x$lm.model)) {
    emm_fit <- emmeans::emmeans(x, formula)
  } else {
    # If lm.model is provided, it is One-way ANOVA. 
    # Use the lm model for post-hoc test.
    if (x$var.equal) {
      emm_fit <- emmeans::emmeans(x$lm.model, formula)
    } else {
      # For unequal variances case, use sandwich::vcovHC() 
      # to get heteroscedasticity-consistent standard errors.
      emm_fit <- emmeans::emmeans(x$lm.model, formula, vcov = sandwich::vcovHC)
    }
  }

  if (length(levels(emm_fit)) >=2 && length(levels(emm_fit)$c3_) >= 2) { # 2-way ANOVA (repeated measures or regular)
    c2_levels <- levels(emm_fit)$c2_
    c3_levels <- levels(emm_fit)$c3_
    # Map the levels to numbers, so that we can stably parse the output contrast column.
    levels(emm_fit)$c2_ <- 1:length(levels(emm_fit)$c2_)
    levels(emm_fit)$c3_ <- 1:length(levels(emm_fit)$c3_)
    pw_comp <- emmeans::contrast(emm_fit, "pairwise", adjust=pairs_adjust, enhance.levels=FALSE)
    ret <- tibble::as.tibble(pw_comp)
    # Get confidence interval.
    emm_ci <- confint(pw_comp, level=0.95)
    # Bind confint to the base table immediately before arrange().
    ret <- ret %>% dplyr::mutate(conf.low=!!emm_ci$lower.CL, conf.high=!!emm_ci$upper.CL)
    ret <- ret %>% dplyr::relocate(conf.low, conf.high, .after=estimate)

    ret <- ret %>% tidyr::separate(contrast, into = c("pair1", "pair2"), sep = " - ", extra = "merge")
    ret <- ret %>% tidyr::separate(pair1, into = c("pair1_1", "pair1_2"), sep = " ", extra = "merge")
    ret <- ret %>% tidyr::separate(pair2, into = c("pair2_1", "pair2_2"), sep = " ", extra = "merge")
    ret <- ret %>% mutate(pair1_1=factor(c2_levels[as.integer(pair1_1)], levels=c2_levels))
    ret <- ret %>% mutate(pair1_2=factor(c3_levels[as.integer(pair1_2)], levels=c3_levels))
    ret <- ret %>% mutate(pair2_1=factor(c2_levels[as.integer(pair2_1)], levels=c2_levels))
    ret <- ret %>% mutate(pair2_2=factor(c3_levels[as.integer(pair2_2)], levels=c3_levels))
    ret <- ret %>% arrange(pair1_1, pair1_2, pair2_1, pair2_2)
    # Concat pair1_1 and pair1_2 with ":" and name it as "Group 1".
    # Concat pair2_1 and pair2_2 with ":" and name it as "Group 2".
    ret <- ret %>% dplyr::mutate(`Group 1`=stringr::str_c(pair1_1, " : ", pair1_2))
    ret <- ret %>% dplyr::mutate(`Group 2`=stringr::str_c(pair2_1, " : ", pair2_2)) 
    ret <- ret %>% dplyr::select(-pair1_1, -pair1_2, -pair2_1, -pair2_2)
    ret <- ret %>% dplyr::select(`Group 1`, `Group 2`, everything())

  }
  else { # Only 1 variable. Either c2_ or c3_.
    if (!is.null(levels(emm_fit)$c2_)) {# c2_ case
      var_levels <- levels(emm_fit)$c2_
      levels(emm_fit)$c2_ <- 1:length(levels(emm_fit)$c2_)
    }
    else { # c3_ case
      var_levels <- levels(emm_fit)$c3_
      levels(emm_fit)$c3_ <- 1:length(levels(emm_fit)$c3_)
    }
    pw_comp <- emmeans::contrast(emm_fit, "pairwise", adjust=pairs_adjust, enhance.levels=FALSE)
    ret <- tibble::as.tibble(pw_comp)
    # Get confidence interval.
    emm_ci <- confint(pw_comp, level=0.95)
    # Bind confint to the base table immediately before arrange().
    ret <- ret %>% dplyr::mutate(conf.low=!!emm_ci$lower.CL, conf.high=!!emm_ci$upper.CL)
    ret <- ret %>% dplyr::relocate(conf.low, conf.high, .after=estimate)

    ret <- ret %>% tidyr::separate(contrast, into = c("var1", "var2"), sep = " - ", extra = "merge")
    if (length(levels(emm_fit)) >=2) { # This means ANCOVA case. Strip the covariate value after the independent variable. e.g. "2 1.97101449275362"
      ret <- ret %>% mutate(var1=stringr::str_remove(var1, " .*"))
      ret <- ret %>% mutate(var2=stringr::str_remove(var2, " .*"))
    }
    ret <- ret %>% mutate(var1=var_levels[as.integer(var1)])
    ret <- ret %>% mutate(var2=var_levels[as.integer(var2)])
    ret <- ret %>% arrange(var1, var2)
  }


  # Map the column names back to the original.
  orig_terms <- x$terms_mapping[colnames(ret)]
  orig_terms[is.na(orig_terms)] <- colnames(ret)[is.na(orig_terms)] # Fill the column names that did not have a matching mapping.
  colnames(ret) <- orig_terms
  # Example output:
  # A tibble: 1 × 7
  # contrast    `w t` estimate    SE    df t.ratio p.value
  # <fct>       <dbl>    <dbl> <dbl> <dbl>   <dbl>   <dbl>
  # c2_0 - c2_1  1.12     1.38  1.38    28    1.00   0.325
  ret <- ret %>% dplyr::rename(any_of(c(
                                        `Pair 1 Var 1`="pair1_1",
                                        `Pair 1 Var 2`="pair1_2",
                                        `Pair 2 Var 1`="pair2_1",
                                        `Pair 2 Var 2`="pair2_2",
                                        `Group 1`="var1",
                                        `Group 2`="var2",
                                        `Conf High`="conf.high",
                                        `Conf Low`="conf.low",
                                        `Standard Error`="SE",
                                        `DF`="df",
                                        `t Value`="t.ratio",
                                        `P Value`="p.value")))
  if (!is.null(x$covariates)) { # ANCOVA case
    ret <- ret %>% dplyr::rename(any_of(c(`Adjusted Difference`="estimate")))
  } else { # 2-way ANOVA case. For 2-way ANOVA, there is no adjustment here.
    ret <- ret %>% dplyr::rename(any_of(c(`Difference`="estimate")))
  }

  # The version that uses multcomp. It had an issue with column names with spaces.
  # ret <- eval(parse(text=paste0('multcomp::glht(x, linfct = multcomp::mcp(`', x$var2, '`="Tukey"))')))
  # ret <- broom::tidy(ret)
  # Output example:
  # A tibble: 1 × 7
  # term  contrast null.value estimate std.error statistic adj.p.value
  # <chr> <chr>         <dbl>    <dbl>     <dbl>     <dbl>       <dbl>
  # am    1 - 0             0  -0.0236      1.55   -0.0153       0.988

  method <- switch(pairs_adjust,
    "none" = "Pairwise T-Test with No Adjustment",
    "tukey" = "Tukey's HSD Test",
    "bonferroni" = "Pairwise T-Test with Bonferroni Correction",
    "sheffe" = "Sheffe's Method",
    "sidak" = "Pairwise T-Test with Sidak Correction",
    "dunnett" = "Dunnett's Test",
    "holm" = "Pairwise T-Test with Holm Correction",
    "hochberg" = "Pairwise T-Test with Hochberg Correction"
  )
  ret <- ret %>% dplyr::mutate(`Method`=!!method)
  ret
}

#' @export
tidy.anova_exploratory <- function(x, type="model", conf_level=0.95, pairs_adjust="none", levene_test_center="median", shapiro_seed=1, sort_factor_levels=FALSE) {
  if (type == "covariate_coefficients") {
    # exp_ancova() with no covariates degrades to a one-way ANOVA, so there is
    # no covariate to report (tam#39478). Same columns as the ANCOVA V2 type.
    return(ancova_v2_covariate_coefficients_empty())
  }
  if (type %in% c("model", "between", "within")) {
    if ("error" %in% class(x)) {
      if (is.null(x$message) || x$message == "") {
        # It seems there are some cases where x$message is an empty string. Get the error message with as.character().
        message <- as.character(x)
      }
      else {
        message <- x$message
      }
      # x$n can match something like x$nxyz. Check if it is numeric to make sure it is the number of rows we set.
      if (!is.null(x$n) && is.numeric(x$n)) {
        ret <- tibble::tibble(`Rows`=x$n, Note = message)
      }
      else {
        ret <- tibble::tibble(Note = message)
      }
      return(ret)
    }
    note <- NULL
    # Power analysis is for one-way ANOVA case only.
    one_way_anova_without_repeated_measures <- is.null(x$covariates) && (length(x$var2) == 1) && !x$with_repeated_measures
    if (one_way_anova_without_repeated_measures) { # one-way ANOVA case
      # broom::tidy doesn't support oneway.test model.
      # Use the broom::tidy like output saved in x$model.tidy.
      ret <- x$model.tidy
    } else if (x$with_repeated_measures) { # For repeated measures ANOVA, we need to extract results from Anova.mlm object from car package.
      x_summary <- summary(x$Anova)
      x_matrix <- matrix(as.numeric(x_summary$univariate.tests), ncol=ncol(x_summary$univariate.tests))
      colnames(x_matrix) <- colnames(x_summary$univariate.tests)
      ret <- as.data.frame(x_matrix)
      ret$term <- rownames(x_summary$univariate.tests)
      # Add info on p-value adjustment for departure from sphericity.
      ret2 <- as.data.frame(x_summary$pval.adjustments)
      ret2$term <- rownames(ret2)
      ret <- ret %>% dplyr::rename(p.value='Pr(>F)')
      total <- sum((x$dataframe[[x$var1]]-mean(x$dataframe[[x$var1]]))^2, na.rm=TRUE) # SS with subtracting mean.
      ret <- ret %>% dplyr::mutate(`Eta Squared`=`Sum Sq`/!!total)
      ret <- ret %>% dplyr::mutate(`Partial Eta Squared`=`Sum Sq`/(`Sum Sq`+`Error SS`))
      # Remove pointless negative eta squared.
      ret <- ret %>% dplyr::mutate(`Cohen's F`=ifelse(`Eta Squared`<1, sqrt(`Eta Squared`/(1-`Eta Squared`)), NA_real_))
      ret <- ret %>% dplyr::mutate(`Omega Squared`=(`Sum Sq`-`num Df`*(`Error SS`/`den Df`))/(total+(`Error SS`/`den Df`)))
      ret_err <- ret %>% dplyr::select(term, `Sum Sq`="Error SS", df="den Df")
      ret <- ret %>% select(-`Error SS`, -`den Df`, df="num Df")
      ret_gg <- ret2 %>% dplyr::select(term, eps="GG eps", p.value="Pr(>F[GG])") %>% dplyr::mutate(correction="Greenhouse-Geisser")
      ret_hf <- ret2 %>% dplyr::select(term, eps="HF eps", p.value="Pr(>F[HF])") %>% dplyr::mutate(correction="Huynh-Feldt")
      ret_gg <- ret_gg %>% dplyr::mutate(`Type of Variance`="Between Subjects")
      ret_hf <- ret_hf %>% dplyr::mutate(`Type of Variance`="Between Subjects")
      ret <- ret %>% dplyr::mutate(`Type of Variance`="Between Subjects")
      ret_err <- ret_err %>% dplyr::mutate(`Type of Variance`="Within Subjects")
      ret <- dplyr::bind_rows(ret, ret_err)
      # Rename to make Total/Corrected Total row addition code consistent with other cases.
      ret <- ret %>% dplyr::rename(sumsq=`Sum Sq`)

      if (any(!is.na(ret_gg$eps))) ret <- dplyr::bind_rows(ret, ret_gg)
      if (any(!is.na(ret_hf$eps))) ret <- dplyr::bind_rows(ret, ret_hf)
    } else { # ANCOVA/2-way ANOVA case
      ret <- x$ss3
    }
    if (one_way_anova_without_repeated_measures) {
      # Get number of groups (k) , and the minimum sample size among those groups (min_n_rows).
      data_summary <- x$dataframe %>% dplyr::group_by(!!rlang::sym(x$var2)) %>%
        dplyr::summarize(n_rows=length(!!rlang::sym(x$var1))) %>%
        dplyr::summarize(min_n_rows=min(n_rows), tot_n_rows=sum(n_rows), k=n())
      k <- data_summary$k
      # Using minimum group sample size as the sample size for power calculation.
      # Reference: https://www.theanalysisfactor.com/when-unequal-sample-sizes-are-and-are-not-a-problem-in-anova/
      min_n_rows <- data_summary$min_n_rows
      tot_n_rows <- data_summary$tot_n_rows
    }

    if (x$with_repeated_measures) {
      # Map ANOVA table rows to SPSS style with the following rules.
      if (length(x$var2) == 1) { # one-way case
        # Within Subjects,c2_ => Within Subjects,Error(c2_)
        ret <- ret %>% mutate(term=ifelse(`Type of Variance`=="Within Subjects"&term=="c2_","Error(c2_)",term))
        # Within Subjects,(Intercept) => Between Subjects,(Error)
        ret <- ret %>% mutate(term = ifelse(`Type of Variance` == "Within Subjects" & term == "(Intercept)", "(Error)", term), `Type of Variance` = ifelse(`Type of Variance` == "Within Subjects" & term == "(Error)", "Between Subjects", `Type of Variance`))
        # Between Subjects,c2_ => Within Subjects,c2_
        ret <- ret %>% mutate(`Type of Variance` = ifelse(`Type of Variance` == "Between Subjects" & term == "c2_", "Within Subjects", `Type of Variance`))
      }
      else { # 2-way case
        # Within Subjects,c2_:c3_ => remove
        # Within Subjects,c3_ => remove
        ret <- ret %>% filter(!(`Type of Variance`=="Within Subjects" & term=="c2_:c3_" | `Type of Variance`=="Within Subjects" & term=="c2_"))
        # Within Subjects,c3_ => Within Subjects,Error(c3_)
        ret <- ret %>% mutate(term=ifelse(`Type of Variance`=="Within Subjects"&term=="c3_","Error(c3_)",term))
        # Within Subjects,(Intercept) => Between Subjects,(Error)
        ret <- ret %>% mutate(term = ifelse(`Type of Variance` == "Within Subjects" & term == "(Intercept)", "(Error)", term), `Type of Variance` = ifelse(`Type of Variance` == "Within Subjects" & term == "(Error)", "Between Subjects", `Type of Variance`))
        # Between Subjects,c3_ => Within Subjects,c3_
        ret <- ret %>% mutate(`Type of Variance` = ifelse(`Type of Variance` == "Between Subjects" & term == "c3_", "Within Subjects", `Type of Variance`))
        # Between Subjects,c2_:c3_ => Within Subjects,c2_:c3_
        ret <- ret %>% mutate(`Type of Variance` = ifelse(`Type of Variance` == "Between Subjects" & term == "c2_:c3_", "Within Subjects", `Type of Variance`))
      }
      # Sort by the type of variance and the order of appearance of the terms.
      ret <- ret %>% arrange(`Type of Variance`, match(term, unique(term)))

      # Map the variable names in the term column back to the original.
      terms_mapping <- x$terms_mapping
      # Add mapping for interaction term and error term.
      terms_mapping <- c(terms_mapping,c(`c2_:c3_`=paste0(terms_mapping["c2_"], " * ", terms_mapping["c3_"])))
      terms_mapping <- c(terms_mapping,c(`Error(c3_)`=paste0("Error(", terms_mapping["c3_"], ")")))
      terms_mapping <- c(terms_mapping,c(`Error(c2_)`=paste0("Error(", terms_mapping["c2_"], ")")))
      orig_term <- terms_mapping[ret$term]
      orig_term[is.na(orig_term)] <- ret$term[is.na(orig_term)] # Fill the element that did not have a matching mapping. (Should be "Residual")
      ret$term <- orig_term
      ret <- ret %>% dplyr::mutate(`Mean Square`=sumsq/df)
      ret <- ret %>% dplyr::mutate(ssr=sumsq/!!total)

      # Relocate term column to the first column.
      ret <- ret %>% dplyr::relocate(`Type of Variance`, term, .before = 1)
      ret <- ret %>% dplyr::relocate(`Mean Square`, .after=df)
      ret <- ret %>% dplyr::relocate(ssr, .after=sumsq)
      if (!is.null(ret$correction)) {
        ret <- ret %>% dplyr::relocate(eps, .before = p.value)
        ret <- ret %>% dplyr::relocate(correction, .after = term)
        ret <- ret %>% dplyr::rename(`Correction`="correction",
                                     `Epsilon`="eps"
        )
      }
      ret <- ret %>% dplyr::rename(`Variable`="term", `P Value`="p.value",
                                   `Sum of Squares`="sumsq",
                                   `SS Ratio`="ssr",
                                   `DF` = "df",
                                   `F Value` = "F value"
      )
      if (type == "between") {
        ret <- ret %>% dplyr::filter(`Type of Variance` == "Between Subjects") %>% dplyr::select(-`Type of Variance`)
      }
      else if (type == "within") {
        ret <- ret %>% dplyr::filter(`Type of Variance` == "Within Subjects") %>% dplyr::select(-`Type of Variance`)
      }
      # Because of the filtering above, it is possible that the Correction/Epsilon column is all NA. If so, remove it.
      if (!is.null(ret$Correction) && all(is.na(ret$Correction))) {
        ret <- ret %>% dplyr::select(-`Correction`, -`Epsilon`)
      }
      ret
    }
    else if (is.null(x$power)) {
      ret <- ret %>% dplyr::select(any_of(c("term", "sumsq", "df", "meansq", "statistic", "p.value")))
      if (one_way_anova_without_repeated_measures) { # Power analysis is only for ANOVA case
        # If power is not specified in the arguments, estimate current power.
        tryCatch({ # pwr function can return error from equation resolver. Catch it rather than stopping the whole thing.
          power_res <- pwr::pwr.anova.test(k = k, n= min_n_rows, f = x$cohens_f_to_detect, sig.level = x$sig.level)
          power_val <- power_res$power
        }, error = function(e) {
          note <<- e$message
          power_val <<- NA_real_
        })
        ret <- ret %>% dplyr::mutate(power=c(!!power_val, rep(NA, n()-1)), beta=c(1.0-!!power_val, rep(NA, n()-1)), n=c(!!tot_n_rows, rep(NA, n()-1)))
      }
      # Map the variable names in the term column back to the original.
      terms_mapping <- x$terms_mapping
      # Add mapping for interaction term(s). For ANCOVA with multiple covariates and
      # with_interaction=TRUE, add a mapping for every covariate interaction (c2_:c3_,
      # c2_:c4_, ...). For 2-way ANOVA the loop runs once and produces c2_:c3_.
      {
        n_covariates <- if (!is.null(x$covariates)) length(x$covariates) else 1L
        for (i in seq_len(n_covariates)) {
          cov_key <- paste0("c", i + 2L, "_")
          int_key <- paste0("c2_:", cov_key)
          terms_mapping[int_key] <- paste0(terms_mapping["c2_"], " * ", terms_mapping[cov_key])
        }
      }
      orig_term <- terms_mapping[ret$term]
      orig_term[is.na(orig_term)] <- ret$term[is.na(orig_term)] # Fill the element that did not have a matching mapping. (Should be "Residual")
      ret$term <- orig_term
      if (one_way_anova_without_repeated_measures) { # One-way ANOVA case
        total <- sum(ret$sumsq)
        total_df <- sum(ret$df)
        error_sumsq <- (ret %>% filter(term=="Residuals"))$sumsq
        # Not the Mean Square in the table, which is based on Welch's DF when equal variances are not assumed. (tam#42083)
        error_meansq <- error_sumsq / (tot_n_rows - k)
        ret <- ret %>% dplyr::mutate(`Eta Squared`=sumsq/!!total)
        ret <- ret %>% dplyr::mutate(`Partial Eta Squared`=sumsq/(sumsq+error_sumsq))
        ret <- ret %>% dplyr::mutate(`Cohen's F`=ifelse(`Eta Squared`<1, sqrt(`Eta Squared`/(1-`Eta Squared`)), NA_real_))
        ret <- ret %>% dplyr::mutate(`Omega Squared`=(sumsq-df*error_meansq)/(total+error_meansq))
        # Set NA to the above effect sizes if the term is "Residuals" or "(Corrected Model)".
        ret <- ret %>% dplyr::mutate(`Eta Squared`=ifelse(term %in% c("Residuals"), NA_real_, `Eta Squared`))
        ret <- ret %>% dplyr::mutate(`Partial Eta Squared`=ifelse(term %in% c("Residuals"), NA_real_, `Partial Eta Squared`))
        ret <- ret %>% dplyr::mutate(`Cohen's F`=ifelse(term %in% c("Residuals"), NA_real_, `Cohen's F`))
        ret <- ret %>% dplyr::mutate(`Omega Squared`=ifelse(term %in% c("Residuals"), NA_real_, `Omega Squared`))

        ret <- ret %>% dplyr::add_row(sumsq = total, df = total_df)
        ret <- ret %>% dplyr::mutate(ssr = sumsq/total)
        ret <- ret %>% dplyr::relocate(ssr, .after = sumsq)
        # x$terms_mapping[[2]] is the column name of the explanatory variable.
        ret <- ret %>% dplyr::mutate(term = c(x$terms_mapping[[2]], "(Residuals)", "(Total)"))
        ret <- ret %>% dplyr::rename(`Type of Variance`="term")
      }
      else { # ANCOVA/2-way ANOVA case
        total <- sum((x$dataframe[[x$var1]]-mean(x$dataframe[[x$var1]]))^2, na.rm=TRUE) # SS with subtracting mean.
        # total <- sum((broom:::tidy.aov(x))$sumsq) # Total SS could be calculated from summing up the type 1 SS, but tidy.aov does not work on x which is generated with lm() rather than aov().
        total0 <- sum(x$dataframe[[x$var1]]^2, na.rm=TRUE) # SS without subtracting mean.
        total_df <- sum(ret$df)
        lm_summary <- broom:::glance.lm(x)
        error_sumsq <- (ret %>% filter(term=="Residuals"))$sumsq
        model_sumsq <- total - error_sumsq
        # Exclude "(Corrected Model)" row for now.
        # ret <- ret %>% dplyr::add_row(term="(Corrected Model)", sumsq = model_sumsq,
        #                               statistic = lm_summary$statistic,
        #                               p.value = lm_summary$p.value,
        #                               df = lm_summary$df, .before = 1)
        ret <- ret %>% dplyr::mutate(meansq = sumsq/df)
        error_meansq <- (ret %>% filter(term=="Residuals"))$meansq
        ret <- ret %>% dplyr::relocate(meansq, .after = df)

        ret <- ret %>% dplyr::mutate(`Eta Squared`=sumsq/!!total)
        ret <- ret %>% dplyr::mutate(`Partial Eta Squared`=sumsq/(sumsq+error_sumsq))
        # Remove pointless negative eta squared.
        ret <- ret %>% dplyr::mutate(`Cohen's F`=ifelse(`Eta Squared`<1, sqrt(`Eta Squared`/(1-`Eta Squared`)), NA_real_))
        ret <- ret %>% dplyr::mutate(`Omega Squared`=(sumsq-df*error_meansq)/(total+error_meansq))
        # Set NA to the above effect sizes if the term is "Residuals" or "(Corrected Model)".
        ret <- ret %>% dplyr::mutate(`Eta Squared`=ifelse(term %in% c("Residuals", "(Corrected Model)"), NA_real_, `Eta Squared`))
        ret <- ret %>% dplyr::mutate(`Partial Eta Squared`=ifelse(term %in% c("Residuals", "(Corrected Model)"), NA_real_, `Partial Eta Squared`))
        ret <- ret %>% dplyr::mutate(`Cohen's F`=ifelse(term %in% c("Residuals", "(Corrected Model)"), NA_real_, `Cohen's F`))
        ret <- ret %>% dplyr::mutate(`Omega Squared`=ifelse(term %in% c("Residuals", "(Corrected Model)"), NA_real_, `Omega Squared`))
        ret <- ret %>% dplyr::add_row(term="(Total)", sumsq = total, df = total_df-1)
        ret <- ret %>% dplyr::mutate(term = if_else(term=="Residuals", "(Residuals)", term))
        ret <- ret %>% dplyr::mutate(ssr = sumsq/!!total)
        ret <- ret %>% dplyr::relocate(ssr, .after = sumsq)
        # Remove "(Intercept)" from the result.
        ret <- ret %>% dplyr::filter(term!="(Intercept)")
        ret <- ret %>% dplyr::rename(`Variable`="term")
      }
      ret <- ret %>% dplyr::rename(any_of(c(`F Value`="statistic",
                                            `P Value`="p.value",
                                            `Sum of Squares`="sumsq",
                                            `DF`="df",
                                            `Mean Square`="meansq",
                                            `SS Ratio`="ssr",
                                            `Effect Size (Cohen's f)`="f",
                                            `Power`="power",
                                            `Type 2 Error`="beta",
                                            `Rows`="n")))
    }
    else { # Since we do not support power analysis for ANCOVA or 2-way ANOVA, this is only for one-way ANOVA case.
      # If required power is specified in the arguments, estimate required sample size. 
      tryCatch({ # pwr function can return error from equation resolver. Catch it rather than stopping the whole thing.
        power_res <- pwr::pwr.anova.test(k = k, f = x$cohens_f_to_detect, sig.level = x$sig.level, power = x$power)
        required_sample_size <- power_res$n
      }, error = function(e) {
        note <<- e$message
        required_sample_size <<- NA_real_
      })
      ret <- ret %>% dplyr::select(term, sumsq, df, meansq, statistic, p.value) %>%
        dplyr::mutate(f=c(!!(x$cohens_f), NA), power=c(!!(x$power), NA), beta=c(1.0-!!(x$power), NA)) %>%
        dplyr::mutate(current_sample_size=c(!!min_n_rows, NA), required_sample_size=c(!!required_sample_size, NA), n=c(!!tot_n_rows, NA))
      ret <- ret %>% dplyr::add_row(sumsq = sum(ret$sumsq), df = sum(ret$df))
      ret <- ret %>% dplyr::mutate(ssr = sumsq/sumsq[3])
      ret <- ret %>% dplyr::relocate(ssr, .after = sumsq)
      # x$terms_mapping[[2]] is the column name of the explanatory variable.
      ret <- ret %>% dplyr::mutate(term = c(x$terms_mapping[[2]], "(Residuals)", "(Total)"))
      ret <- ret %>% dplyr::rename(`Type of Variance`=term,
                                   `F Value`=statistic,
                                   `P Value`=p.value,
                                   `DF`=df,
                                   `Sum of Squares`=sumsq,
                                   `SS Ratio`=ssr,
                                   `Mean Square`=meansq,
                                   `Effect Size (Cohen's f)`=f,
                                   `Target Power`=power,
                                   `Target Type 2 Error`=beta,
                                   `Current Sample Size (Each Group)`=current_sample_size,
                                   `Required Sample Size (Each Group)`=required_sample_size,
                                   `Rows`=n)
    }
    if (!is.null(note)) { # Add Note column, if there was an error from pwr function.
      ret <- ret %>% dplyr::mutate(Note=!!note)
    }
  }
  else if (type == "multivariate") {
    mvt <- summary(x$Anova)$multivariate.tests
    ret <- NULL
    for (var_name in names(mvt)) {
      var_mvt <- mvt[[var_name]]
      eigs <- Re(eigen(qr.coef(qr(var_mvt$SSPE), var_mvt$SSPH), symmetric = FALSE)$values)
      car_ns <- getNamespace("car")
      # Iterate over results from different test methods.
      for (func_name in c("Pillai", "Wilks", "HL", "Roy")) {
        var_mvt_res <- get(func_name, envir=car_ns)(eigs, var_mvt$df, var_mvt$df.residual)
        names(var_mvt_res) <- c("test stat", "approx F", "num Df", "den Df")
        var_mvt_res_df <- as.data.frame(as.list(var_mvt_res))
        var_mvt_res_df <- var_mvt_res_df %>% dplyr::mutate(term=var_name, method=func_name)
        if (is.null(ret)) {
          ret <- var_mvt_res_df
        }
        else {
          ret <- dplyr::bind_rows(ret, var_mvt_res_df)
        }
      }
    }
    ret <- ret %>% mutate(p.value=pf(approx.F, num.Df, den.Df, lower.tail = FALSE))
    # Map the variable names in the term column back to the original.
    terms_mapping <- x$terms_mapping
    # Add mapping for interaction term
    terms_mapping <- c(terms_mapping,c(`c2_:c3_`=paste0(terms_mapping["c2_"], " * ", terms_mapping["c3_"])))
    orig_term <- terms_mapping[ret$term]
    orig_term[is.na(orig_term)] <- ret$term[is.na(orig_term)] # Fill the element that did not have a matching mapping. (Should be "Residual")
    ret$term <- orig_term
    ret <- ret %>% dplyr::relocate(term, method, .before = 1)
    ret <- ret %>% dplyr::rename(`Variable`="term", `Method`="method", `Test Statistic`="test.stat", `Approximate F Value`="approx.F", `Hypothesis DF`="num.Df", `Error DF`="den.Df", `P Value`="p.value")
  }
  else if (type == "sphericity") {
    summary_x <- summary(x$Anova)
    s_matrix <- as.matrix(summary_x$sphericity.tests)
    class(s_matrix) <- "matrix" # Necessary to make it work with as.data.frame.
    ret <- as.data.frame(s_matrix)
    ret ["term"] <- rownames(ret)
    # Map the variable names in the term column back to the original.
    terms_mapping <- x$terms_mapping
    # Add mapping for interaction term
    terms_mapping <- c(terms_mapping,c(`c2_:c3_`=paste0(terms_mapping["c2_"], " * ", terms_mapping["c3_"])))
    orig_term <- terms_mapping[ret$term]
    orig_term[is.na(orig_term)] <- ret$term[is.na(orig_term)] # Fill the element that did not have a matching mapping. (Should be "Residual")
    ret$term <- orig_term
    # Relocate term column to the first column.
    ret <- ret %>% dplyr::relocate(term, .before = 1)
    ret <- ret %>% dplyr::rename(`Variable`="term", `W Value`="Test statistic", `P Value`="p-value")
    ret <- ret %>% dplyr::mutate(`Method`="Mauchly's Sphericity Test")
    ret <- ret %>% dplyr::mutate(`Result`=ifelse(`P Value` < x$test_sig_level, "Assumption is not valid.", "Assumption is valid."))
  }
  else if (type == "emmeans") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    if (!is.null(x$covariates)) { # ANCOVA case
      if (!x$with_interaction) {
        formula <- as.formula(paste0('~`', x$var2, '`|`', paste(x$covariates, collapse='`+`'), '`'))
      } else {
        # Include every covariate main effect and every group:covariate interaction in the by-clause,
        # mirroring the single-covariate pattern. All terms are backtick-quoted so non-ASCII
        # column names (e.g. `bu syo`, `kinzoku nen`) parse correctly.
        cov_main <- paste0('`', paste(x$covariates, collapse = '`+`'), '`')
        cov_interactions <- paste(paste0('`', x$var2, '`:`', x$covariates, '`'), collapse = '+')
        formula <- as.formula(paste0('~`', x$var2, '`|', cov_main, '+', cov_interactions))
      }
    } else { # 2-way ANOVA case. The separator (*, :, or +) should not matter.
      formula <- as.formula(paste0('~`', paste(x$var2, collapse='`*`'), '`'))
    }
    # x$lm.model is set only for 1-way ANOVA (oneway.test() stores its result as htest,
    # which emmeans cannot dispatch recover_data for). For 2-way ANOVA and ANCOVA, the
    # model itself is an lm object and x$lm.model is NULL. So this check reliably
    # identifies the 1-way ANOVA case without affecting other branches.
    if (!is.null(x$lm.model)) {
      if (isTRUE(x$var.equal)) {
        ret <- emmeans::emmeans(x$lm.model, formula)
      } else {
        ret <- emmeans::emmeans(x$lm.model, formula, vcov = sandwich::vcovHC)
      }
    } else {
      # emmeans works for afex_aov (2-way ANOVA) and lm (ANCOVA).
      ret <- emmeans::emmeans(x, formula)
    }
    ret <- tibble::as.tibble(ret)
    if (!is.null(x$covariates)) { # ANCOVA case
      conf_threshold = 1 - (1 - conf_level)/2

      # For ANCOVA, join regular mean. [[1]] is necessary to remove name from x$var2.
      # x$dataframe only had var1's own NAs removed (see model$dataframe <-
      # df above); lm()'s own fit -- which the adjusted (emmean/DF) columns
      # this gets joined to come from -- additionally drops any row with an
      # NA covariate via its default na.action. Restrict to the same
      # complete-case rows here so unadjusted Rows/Mean/... describe the
      # SAME row set as the adjusted columns instead of silently diverging
      # whenever a covariate has NAs. tam#38168.
      complete_rows <- stats::complete.cases(x$dataframe[, c(x$var1, x$covariates), drop = FALSE])
      mean_df <- x$dataframe[complete_rows, , drop = FALSE] %>%
        dplyr::group_by(!!rlang::sym(x$var2)) %>%
        dplyr::summarize(`Rows`=length(!!rlang::sym(x$var1)),
          Mean=mean(!!rlang::sym(x$var1), na.rm=TRUE),
          `Std Deviation`=sd(!!rlang::sym(x$var1), na.rm=TRUE),
          # std error definition: https://www.rdocumentation.org/packages/plotrix/versions/3.7/topics/std.error
          `Std Error`=sd(!!rlang::sym(x$var1), na.rm=TRUE)/sqrt(sum(!is.na(!!rlang::sym(x$var1)))),
          # Note: Use qt (t distribution) instead of qnorm (normal distribution) here.
          # For more detail take a look at 10.5.1 A slight mistake in the formula of "Learning Statistics with R" 
          `Conf Low` = Mean - `Std Error` * qt(p=!!conf_threshold, df=`Rows`-1),
          `Conf High` = Mean + `Std Error` * qt(p=!!conf_threshold, df=`Rows`-1),
          `Minimum`=min(!!rlang::sym(x$var1), na.rm=TRUE),
          `Maximum`=max(!!rlang::sym(x$var1), na.rm=TRUE))

      ret <- ret %>% dplyr::rename(any_of(c(`Mean (Adj)`="emmean",
                                            `Std Error (Adj)`="SE",
                                            `DF`="df",
                                            `Conf Low (Adj)`="lower.CL",
                                            `Conf High (Adj)`="upper.CL",
                                            `Mean`="mean")))

      ret <- ret %>% 
        dplyr::left_join(mean_df, by = x$var2[[1]]) %>%
        dplyr::relocate(any_of(c("Mean (Adj)", 
                                 "Std Error (Adj)",
                                 "Conf Low (Adj)", 
                                 "Conf High (Adj)",
                                 "DF")), .after=`Conf High`)

    }
    # Set the common order to display means and emmeans.
    if (sort_factor_levels && !is.null(x$common_var2_order)) {
      # as.character() is needed to avoid error when the var2 column is logical.
      ret <- ret %>% dplyr::mutate(!!rlang::sym(x$var2[[1]]):=forcats::fct_relevel(as.character(!!rlang::sym(x$var2[[1]])), x$common_var2_order))
    }
    # Map the column names back to the original.
    orig_terms <- x$terms_mapping[colnames(ret)]
    orig_terms[is.na(orig_terms)] <- colnames(ret)[is.na(orig_terms)] # Fill the column names that did not have a matching mapping.
    colnames(ret) <- orig_terms
    # Output example:
    # A tibble: 2 × 7
    # am       wt emmean    SE    df lower.CL upper.CL
    # <fct> <dbl>  <dbl> <dbl> <dbl>    <dbl>    <dbl>
    # 0      3.22   20.1 0.833    29     18.4     21.8
    # 1      3.22   20.1 1.07     29     17.9     22.3
    ret <- ret %>% dplyr::rename(any_of(c(`Adjusted Mean`="emmean",
                                          `Standard Error`="SE",
                                          `DF`="df",
                                          `Conf Low`="lower.CL",
                                          `Conf High`="upper.CL",
                                          `Mean`="mean")))
  }
  else if (type == "pairs") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    if (!is.null(x$covariates)) { # ANCOVA case
      if (!x$with_interaction) {
        formula <- as.formula(paste0('~`', x$var2, '`|`', paste(x$covariates, collapse='`+`'), '`'))
      } else {
        # Include every covariate main effect and every group:covariate interaction in the by-clause,
        # mirroring the single-covariate pattern. All terms are backtick-quoted so non-ASCII
        # column names (e.g. `bu syo`, `kinzoku nen`) parse correctly.
        cov_main <- paste0('`', paste(x$covariates, collapse = '`+`'), '`')
        cov_interactions <- paste(paste0('`', x$var2, '`:`', x$covariates, '`'), collapse = '+')
        formula <- as.formula(paste0('~`', x$var2, '`|', cov_main, '+', cov_interactions))
      }
    } else { # 1-way/2-way ANOVA case. The separator (*, :, or +) should not matter.
      formula <- as.formula(paste0('~`', paste(x$var2, collapse='`*`'), '`'))
    }
    ret <- get_pairwise_contrast_df(x, formula, pairs_adjust)
  }
  else if (type == "pairs_per_variable") { # For only 2-way ANOVA
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    formula1 <- as.formula(paste0('~`', x$var2[1], '`'))
    formula2 <- as.formula(paste0('~`', x$var2[2], '`'))
    # Cast "Group 1" and "Group 2" columns to character to match the data type for bind_rows.
    ret <- get_pairwise_contrast_df(x, formula1, pairs_adjust) %>% 
      dplyr::mutate(`Variable`=(x$terms_mapping[x$var2[1]]), `Group 1`=as.character(`Group 1`), `Group 2`=as.character(`Group 2`)) %>% 
      dplyr::select(`Variable`, everything())
    ret2 <- get_pairwise_contrast_df(x, formula2, pairs_adjust) %>% 
      dplyr::mutate(`Variable`=(x$terms_mapping[x$var2[2]]), `Group 1`=as.character(`Group 1`), `Group 2`=as.character(`Group 2`)) %>% 
      dplyr::select(`Variable`, everything())
    ret <- ret %>% dplyr::bind_rows(ret2)
  }
  else if (type == "levene") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    # Levene's test of equality of error variances
    if (levene_test_center == "mean") {
      levene_test_center_fun <- mean
    }
    else {
      levene_test_center_fun <- median
    }

    if (!is.null(x$covariates)) { # ANCOVA case
      # x$model[[x$var2]] is the data used to build the model.
      ret <- broom::tidy(car::leveneTest(x$residuals, x$model[[x$var2]], center=levene_test_center_fun))
    }
    else { # 2-way or 1-way ANOVA case
      formula <- as.formula(paste0('`', x$var1, '`~`', paste(x$var2, collapse='`*`'), '`'))
      ret <- broom::tidy(car::leveneTest(formula, data=x$dataframe, center=levene_test_center_fun))
    }
    # Example output:
    # A tibble: 1 × 4
    # statistic p.value    df df.residual
    #  <dbl>   <dbl> <int>       <int>
    # 0.0607   0.807     1          30
    ret <- ret %>% dplyr::rename(any_of(c(`F Value`="statistic",
                                          `P Value`="p.value",
                                          `DF`="df",
                                          `Residual DF`="df.residual")))
    if (levene_test_center == "mean") {
      ret <- ret %>% dplyr::mutate(`Method`="Levene's Test")
    }
    else { # Levene's test with median as the center is called Brown-Forsythe test. https://search.r-project.org/CRAN/refmans/misty/html/test.levene.html
      ret <- ret %>% dplyr::mutate(`Method`="Brown-Forsythe Test")
    }
    ret <- ret %>% dplyr::mutate(`Result`=ifelse(`P Value` < x$test_sig_level, "Homogeneity assumption is not valid.", "Homogeneity assumption is valid."))
  }
  else if (type == "shapiro") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    # Shapiro-Wilk test for residual normality
    if (x$with_repeated_measures) { # For afex::aov_car return, x$residuals is not available.
      resid <- residuals(x)
    }
    else {
      resid <- x$residuals
    }
    if (length(resid) > 5000) {
      if (!is.null(shapiro_seed)) {
        set.seed(shapiro_seed)
      }
      resid <- sample(resid, 5000)
    }
    ret <- broom::tidy(shapiro.test(resid))
    ret$n = length(resid) # Add sample size info
    # Example output:
    # A tibble: 1 × 4
    # statistic p.value method                          n
    # <dbl>     <dbl>   <chr>                       <int>
    # 0.933     0.0483  Shapiro-Wilk normality test    32
    ret <- ret %>% dplyr::rename(any_of(c(`W Value`="statistic",
                                          `P Value`="p.value",
                                          `Method`="method",
                                          `Rows`="n")))
    ret <- ret %>% dplyr::mutate(`Method`="Shapiro-Wilk Normality Test") # Just making it in Title Case.
    ret <- ret %>% dplyr::mutate(`Result`=ifelse(`P Value` < x$test_sig_level, "Normality assumption is not valid.", "Normality assumption is valid."))

  }
  else if (type == "data_summary") { #TODO consolidate with code in tidy.ttest_exploratory
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    conf_threshold = 1 - (1 - conf_level)/2
    ret <- x$dataframe %>%
      dplyr::group_by(!!!rlang::syms(as.character(x$var2))) %>%
      dplyr::summarize(`Rows`=length(!!rlang::sym(x$var1)),
                       Mean=mean(!!rlang::sym(x$var1), na.rm=TRUE),
                       `Std Deviation`=sd(!!rlang::sym(x$var1), na.rm=TRUE),
                       # std error definition: https://www.rdocumentation.org/packages/plotrix/versions/3.7/topics/std.error
                       `Std Error`=sd(!!rlang::sym(x$var1), na.rm=TRUE)/sqrt(sum(!is.na(!!rlang::sym(x$var1)))),
                       # Note: Use qt (t distribution) instead of qnorm (normal distribution) here.
                       # For more detail take a look at 10.5.1 A slight mistake in the formula of "Learning Statistics with R" 
                       `Conf High` = Mean + `Std Error` * qt(p=!!conf_threshold, df=`Rows`-1),
                       `Conf Low` = Mean - `Std Error` * qt(p=!!conf_threshold, df=`Rows`-1),
                       `Minimum`=min(!!rlang::sym(x$var1), na.rm=TRUE),
                       `Maximum`=max(!!rlang::sym(x$var1), na.rm=TRUE)) %>%
      dplyr::select(!!!rlang::syms(as.character(x$var2)),
                    `Rows`,
                    Mean,
                    `Std Error`,
                    `Conf Low`,
                    `Conf High`,
                    `Std Deviation`,
                    `Minimum`,
                    `Maximum`)
    # Map the column names back to the original.
    orig_terms <- x$terms_mapping[colnames(ret)]
    orig_terms[is.na(orig_terms)] <- colnames(ret)[is.na(orig_terms)] # Fill the column names that did not have a matching mapping.
    colnames(ret) <- orig_terms
  }
  else if (type == "prob_dist") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    if (x$with_repeated_measures) { # Repeated measures ANOVA case - x is afex_aov class.
      # Get summary for P-Value.
      x_summary <- summary(x$Anova)
      x_matrix <- matrix(as.numeric(x_summary$univariate.tests), ncol=ncol(x_summary$univariate.tests))
      colnames(x_matrix) <- colnames(x_summary$univariate.tests)
      ret0 <- as.data.frame(x_matrix)
      ret <- generate_ftest_density_data(x$anova_table$F[1], p.value=ret0$p.value, df1=x$anova_table$`num Df`[1], df2=x$anova_table$`den Df`[1], sig_level=x$test_sig_level)
    } else if (!is.null(x$covariates) || length(x$var2) > 1) { # ANCOVA or 2-way ANOVA case
      ret0 <- x$ss3
      # filter rows to extract the degree of freedoms (df1, df2) for the F-test.
      # df1 is from the categorical independent variable row, and df2 is from the residuals row.
      ret0 <- ret0 %>% filter(term %in% c(x$var2[1],"Residuals"))
      ret <- generate_ftest_density_data(ret0$statistic[[1]], p.value=ret0$p.value, df1=ret0$df[[1]], df2=ret0$df[[2]], sig_level=x$test_sig_level)
    } else { # one-way ANOVA case
      # broom::tidy() doesn't support oneway.test model.
      # Pass the metrics to generate_ftest_density_data directly.
      ret <- generate_ftest_density_data(
        x$statistic, 
        p.value=x$p.value, 
        df1=x$parameter[1], 
        df2=x$parameter[2], 
        sig_level=x$test_sig_level
      )
    }
    ret
  }
  else { # type == "data"
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    ret <- x$dataframe
    if (x$with_repeated_measures) {
      # Remove the subject_id column.
      ret <- ret %>% dplyr::select(-subject_id)
    }
    if (sort_factor_levels && !is.null(x$common_var2_order)) { # ANCOVA/one-way ANOVA and for the Means error bar.
      # Set the common order to display means and emmeans.
      # as.character() is needed to avoid error when the var2 column is logical.
      ret <- ret %>% dplyr::mutate(!!rlang::sym(x$var2[[1]]):=forcats::fct_relevel(as.character(!!rlang::sym(x$var2[[1]])), x$common_var2_order))
    }
    # Map the column names back to the original.
    orig_terms <- x$terms_mapping[colnames(ret)]
    orig_terms[is.na(orig_terms)] <- colnames(ret)[is.na(orig_terms)] # Fill the column names that did not have a matching mapping.
    colnames(ret) <- orig_terms
  }
  ret
}

#' Kruskal-Wallis wrapper for Analytics View
#' @param test_sig_level - Significance level for the t-test ifself.
#' @export
exp_kruskal <- function(df, var1, var2, func2 = NULL, test_sig_level = 0.05, pairs_adjust = "none", ...) {
  var1_col <- col_name(substitute(var1))
  var2_col <- col_name(substitute(var2))
  grouped_cols <- grouped_by(df)

  if (!is.null(func2)) {
    if (lubridate::is.Date(df[[var2_col]]) || lubridate::is.POSIXct(df[[var2_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := extract_from_date(!!rlang::sym(var2_col), type=!!func2))
    }
    else if (is.numeric(df[[var2_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := extract_from_numeric(!!rlang::sym(var2_col), type=!!func2))
    }
  }
  
  if (n_distinct(df[[var2_col]]) < 2) {
    stop(paste0("The explanatory variable needs to have 2 or more unique values."))
  }

  # kruskal.test()'s own formula interface tolerates a Date/POSIXct/numeric
  # var2_col (it coerces internally), but dunn.test::dunn.test() -- a
  # separate package, called below for the pairwise post-hoc table -- does
  # not: it explicitly rejects anything that is not a factor, character, or
  # integer vector. A Date categoryColumn (e.g. after a client-side
  # "Round: Year" conversion, which keeps the Date class) crashed dunn.test
  # with "g must be a factor, character vector, or integer vector." even
  # though the kruskal.test model fit fine. Convert once here so both calls
  # see the same, dunn.test-safe representation. tam#38168.
  if (is.numeric(df[[var2_col]]) || is.logical(df[[var2_col]]) ||
      lubridate::is.Date(df[[var2_col]]) || lubridate::is.POSIXct(df[[var2_col]])) {
    df <- df %>% dplyr::mutate(!!rlang::sym(var2_col) := factor(!!rlang::sym(var2_col)))
  }

  formula = as.formula(paste0('`', var1_col, '`~`', var2_col, '`'))

  each_func <- function(df) {
    tryCatch({
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(var1_col))) # Remove NA from the target column.
      if (nrow(df) == 0) {
        stop("There is no data left after removing NA.")
      }
      # Re-check regardless of grouping -- see tam#38168 (same fix applied to
      # exp_ttest for this hand-copied block). The top-level check can pass
      # even when the target-column NA rows removed just above coincide
      # entirely with one explanatory-variable group.
      if (n_distinct(df[[var2_col]]) < 2) {
        stop(paste0("The explanatory variable needs to have 2 or more unique values."))
      }
      model <- kruskal.test(formula, data = df, ...)

      df.dunn <- df
      # dunn.test pre-processing.
      # Escape " - " string in the variable since dunn.test concatenates
      # the variable names with " - ".
      preprocessed <- is.character(df.dunn[[var2_col]]) || is.factor(df.dunn[[var2_col]])
      if (preprocessed) {
        # Character groups would coerce the Dunn rank matrix to text.
        df.dunn[[var2_col]] <- factor(stringr::str_replace_all(df.dunn[[var2_col]], " - ", "__SeP__"))
      }

      # Run dunn.test.
      # altp = TRUE is for two-sided P values, which can be compared with the significance level as they are.
      # By default, dunn.test returns one-sided ones, which are to be compared with the half of it.
      # dunn.test 1.4.1 fails with 2 groups and can return wrong P values with 3 or more groups
      # for holm and hochberg. Use p.adjust for them instead. (tam#42375)
      use_p_adjust <- pairs_adjust %in% c("holm", "hochberg")
      res.dunn <- dunn.test::dunn.test(df.dunn[[var1_col]],df.dunn[[var2_col]], method=if (use_p_adjust) "none" else pairs_adjust, alpha=test_sig_level, altp=TRUE)
      if (use_p_adjust) {
        res.dunn$altP.adjusted <- p.adjust(res.dunn$altP, method=pairs_adjust)
      }

      # Separate comparisons values like "Cat 1 - Cat 2" into "Cat 1" and "Cat 2".
      res.dunn <- tibble::as.tibble(res.dunn) %>%
        tidyr::separate(comparisons, into = c("Group 1", "Group 2"), sep = " - ", extra = "merge")

      # dunn.test post-processing.
      # Restore " - " string in the variable.
      if (preprocessed) {
        res.dunn <- res.dunn %>%
          dplyr::mutate(`Group 1` = stringr::str_replace_all(`Group 1`, "__SeP__", " - "),
                        `Group 2` = stringr::str_replace_all(`Group 2`, "__SeP__", " - "))
      }

      model$dunn.test <- res.dunn
      model$pairs_adjust <- pairs_adjust
      N <- nrow(df)
      epsilon_squared <- calculate_epsilon_squared(model, N)
      class(model) <- c("kruskal_exploratory", class(model))
      model$var1 <- var1_col
      model$var2 <- var2_col
      model$data <- df
      model$epsilon_squared <- epsilon_squared
      model$test_sig_level <- test_sig_level
      # Calculate effect size: eta2[H] = (H - k + 1)/(n - k)
      # H: Value obtained in the Kruskal-Wallis test 
      # k: Number of groups 
      # n: Total number of observation
      K <- n_distinct(df[[var2_col]])
      H <- model$statistic
      model$effsize <- (H - K + 1)/(N - K)
      model
    }, error = function(e){
      if(length(grouped_cols) > 0) {
        # In repeat-by case, we report group-specific error in the Summary table,
        # so that analysis on other groups can go on.
        class(e) <- c("kruskal_exploratory", class(e))
        e
      } else {
        stop(e)
      }
    })
  }
  do_on_each_group(df, each_func, name = "model", with_unnest = FALSE)
}

tidy.kruskal_exploratory <- function(x, type="model", conf_level=0.95) {
  if (type == "model") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble(Note = x$message)
      return(ret)
    }
    tot_n_rows <- nrow(x$data)
    note <- NULL
    ret <- broom:::tidy.htest(x)
    ret <- ret %>% dplyr::select(statistic, p.value) # Removed method since it is always "Kruskal-Wallis rank sum test" here.
    ret <- ret %>% dplyr::mutate(df=!!x$parameter, effsize=!!x$effsize, epsilon_squared=!!x$epsilon_squared, n=!!tot_n_rows)
    ret <- ret %>% dplyr::rename(`H Value` = statistic,
                                 `P Value`=p.value,
                                 `DF`=df,
                                 `Epsilon Squared`=epsilon_squared,
                                 `Eta Squared`=effsize,
                                 `Rows`=n)
    if (!is.null(note)) { # Add Note column, if there was an error from pwr function.
      ret <- ret %>% dplyr::mutate(Note=!!note)
    }
  }
  else if (type == "pairs") {
    ret <- tibble::as_tibble(x$dunn.test)
    # P and P.adjusted are for the models saved before we started using altp = TRUE.
    ret <- ret %>% dplyr::select(-any_of(c("chi2", "altP", "P")))
    ret <- ret %>% dplyr::select(`Group 1`, `Group 2`, everything())
    ret <- ret %>% dplyr::rename(any_of(c(`Z Value`="Z",
                                          `P Value`="altP.adjusted",
                                          `P Value`="P.adjusted")))
    method <- switch(x$pairs_adjust,
      "none" = "Dunn's Test with No Adjustment",
      "bonferroni" = "Dunn's Test with Bonferroni Correction",
      "sidak" = "Dunn's Test with Sidak Correction",
      "holm" = "Dunn's Test with Holm Correction",
      "hochberg" = "Dunn's Test with Hochberg Correction"
    )
    ret <- ret %>% dplyr::mutate(`Method`=!!method)
  }
  else if (type == "data_summary") { #TODO consolidate with code in tidy.ttest_exploratory
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    conf_threshold = 1 - (1 - conf_level)/2
    ret <- x$data %>% dplyr::group_by(!!rlang::sym(x$var2)) %>%
      dplyr::summarize(`Rows`=length(!!rlang::sym(x$var1)),
                       Mean=mean(!!rlang::sym(x$var1), na.rm=TRUE),
                       `Std Deviation`=sd(!!rlang::sym(x$var1), na.rm=TRUE),
                       # std error definition: https://www.rdocumentation.org/packages/plotrix/versions/3.7/topics/std.error
                       `Std Error of Mean`=sd(!!rlang::sym(x$var1), na.rm=TRUE)/sqrt(sum(!is.na(!!rlang::sym(x$var1)))),
                       # Note: Use qt (t distribution) instead of qnorm (normal distribution) here.
                       # For more detail take a look at 10.5.1 A slight mistake in the formula of "Learning Statistics with R" 
                       `Conf High` = Mean + `Std Error of Mean` * qt(p=!!conf_threshold, df=`Rows`-1),
                       `Conf Low` = Mean - `Std Error of Mean` * qt(p=!!conf_threshold, df=`Rows`-1),
                       `Minimum`=min(!!rlang::sym(x$var1), na.rm=TRUE),
                       `Maximum`=max(!!rlang::sym(x$var1), na.rm=TRUE)) %>%
      dplyr::select(!!rlang::sym(x$var2),
                    `Rows`,
                    Mean,
                    `Conf Low`,
                    `Conf High`,
                    `Std Error of Mean`,
                    `Std Deviation`,
                    `Minimum`,
                    `Maximum`)
  }
  else if (type == "prob_dist") {
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    ret <- generate_chisq_density_data(x$statistic, p.value=x$p.value, x$parameter, sig_level=x$test_sig_level)
    ret
  }
  else { # type == "data"
    if ("error" %in% class(x)) {
      ret <- tibble::tibble()
      return(ret)
    }
    ret <- x$data
  }
  ret
}

# qqline function that does not draw line and instead return intercept and slope
qqline_data <- function (y, datax = FALSE, distribution = qnorm, probs = c(0.25, 0.75), qtype = 7, ...) 
{
  stopifnot(length(probs) == 2, is.function(distribution))
  y <- quantile(y, probs, names = FALSE, type = qtype, na.rm = TRUE)
  x <- distribution(probs)
  if (datax) {
    slope <- diff(x)/diff(y)
    int <- x[1L] - slope * y[1L]
  }
  else {
    slope <- diff(y)/diff(x)
    int <- y[1L] - slope * x[1L]
  }
  
  list(int, slope) # intercept and slope
}


#' @param n_sample - Downsample to this size before shapiro test. Note that this is not applied for qq data. 
#' @param n_sample_qq - Downsample qq-plot data down to this number.
#'                   This is to make sure qq-line part of the data would not be sampled out in qq scatter plot.
#'                   Default 4500 is to make room for qqline rows. (default sample size by scatter plot data query is 5000)
#' @export
exp_normality<- function(df, ...,
                         n_sample = 50,
                         n_sample_qq = 4500,
                         seed = 1
                         ) {
  if (!is.null(seed)) {
    set.seed(seed)
  }
  selected_cols <- tidyselect::vars_select(names(df), !!! rlang::quos(...))
  
  shapiro_each <- function(df) {
    df.qq <- data.frame()
    df.qqline <- data.frame()
    df.model <- data.frame()
    for (col in selected_cols) {
      # Isolate failures per column -- previously any error anywhere in this
      # loop body (a naturally-tiny column, an n_sample below shapiro.test's
      # own lower bound, etc.) propagated out and killed every OTHER,
      # otherwise-fine column in the same command with no per-column
      # signal. tam#38168.
      col_result <- tryCatch({
        # `return()` inside a tryCatch() expression exits the ENCLOSING
        # FUNCTION (shapiro_each), not just this block -- an early return()
        # here would abort the whole for loop, not just skip to the next
        # column. Wrapping the body in an immediately-invoked function
        # makes return() exit only this per-column IIFE. tam#38168.
        (function() {
        # Remove NA BEFORE sampling, not after. Previously sample() drew
        # from the raw (NA-containing) column, so the exact same command
        # with the exact same n_sample crashed or succeeded purely
        # depending on the random seed -- whether the draw happened to
        # include enough non-NA values. Filtering first makes the draw
        # deterministic given a fixed seed. tam#38168.
        vals <- df[[col]]
        vals <- vals[!is.na(vals)]

        if (n_distinct(vals) <= 1) {
          # Only 1 distinct (non-NA) value, or no data at all -- Shapiro-Wilk
          # needs variation to test. Previously silently dropped the column
          # from the Summary table with no explanation (the "TODO: show what
          # happened" this comment used to name); now records a Note row
          # instead. tam#38168.
          return(list(qq = NULL, qqline = NULL,
                      model = data.frame(col = col, statistic = NA_real_, p.value = NA_real_,
                                         sample_size = length(vals),
                                         Note = "Not enough distinct values to test for normality.")))
        }

        # set plot.it to FALSE to disable plotting (avoid launching another window)
        res <- stats::qqnorm(vals, plot.it=FALSE)
        qq_df <- data.frame(x=res$x, y=res$y, col=col)

        # bind reference line data too.
        ref_res <- qqline_data(vals)
        min_x <- min(res$x, na.rm=TRUE)
        max_x <- max(res$x, na.rm=TRUE)
        ref_min_y <- ref_res[[1]] + ref_res[[2]] * min_x
        ref_max_y <- ref_res[[1]] + ref_res[[2]] * max_x
        qqline_df <- data.frame(x=c(min_x, max_x), refline_y=c(ref_min_y,ref_max_y), col=col)

        n_sample_local <- n_sample
        if (n_sample_local > 5000) {
          n_sample_local <- 5000 # shapiro.test takes only up to max of 5000 samples.
        }
        if (n_sample_local < 3) {
          # shapiro.test() requires n between 3 and 5000; the UI's own
          # "Sample Data" field only enforced a min of 1, so n_sample=1/2
          # (both UI-legal) previously crashed the whole analysis instead of
          # being clamped the same way the upper bound already is. tam#38168.
          n_sample_local <- 3
        }

        if (length(vals) > n_sample_local) {
          col_to_test <- sample(vals, n_sample_local) # vals is already NA-free, so this draw is deterministic given a fixed seed.
          # If sampled, check if the sample has only 1 unique value again, to avoid error.
          if (n_distinct(col_to_test) <= 1) {
            return(list(qq = qq_df, qqline = qqline_df,
                        model = data.frame(col = col, statistic = NA_real_, p.value = NA_real_,
                                           sample_size = length(col_to_test),
                                           Note = "The random sample drawn for testing had only 1 distinct value.")))
          }
          sample_size <- n_sample_local
        }
        else {
          col_to_test <- vals
          sample_size <- length(col_to_test)
        }
        model_res <- shapiro.test(col_to_test) %>% tidy() %>%
          dplyr::mutate(col=!!col, sample_size=!!sample_size) %>%
          dplyr::select(col, everything())
        list(qq = qq_df, qqline = qqline_df, model = model_res)
        })()
      }, error = function(e) {
        list(qq = NULL, qqline = NULL,
             model = data.frame(col = col, statistic = NA_real_, p.value = NA_real_,
                                sample_size = NA_integer_, Note = conditionMessage(e)))
      })
      if (!is.null(col_result$qq)) df.qq <- dplyr::bind_rows(df.qq, col_result$qq)
      if (!is.null(col_result$qqline)) df.qqline <- dplyr::bind_rows(df.qqline, col_result$qqline)
      df.model <- dplyr::bind_rows(df.model, col_result$model)
    }

    model <- list()
    model$qq <- df.qq
    model$sampled_qq <- sample_rows(df.qq, n_sample_qq)
    model$qqline <- df.qqline
    model$model_summary <- df.model
    class(model) <- c("shapiro_exploratory", class(model))
    model
  }

  do_on_each_group(df, shapiro_each, name = "model", with_unnest = FALSE)
}

#' @export
tidy.shapiro_exploratory <- function(x, type = "model", signif_level=0.05) {
  if (type == "qq" || type == "histogram") {
    if (type == "qq") {
      sampled_qq_df <- x$sampled_qq
    }
    else {
      sampled_qq_df <- x$qq
    }

    # table with TRUE/FALSE result on normality of each column.
    normal_df <- x$model_summary %>%
      dplyr::mutate(normal = p.value > !!signif_level) %>%
      dplyr::select(col, normal)

    ret <- dplyr::bind_rows(sampled_qq_df, x$qqline)
    # join normality result so that we can show histogram with colors based on it.
    ret <- ret %>% dplyr::left_join(normal_df, by="col")
    ret
  }
  else {
    ret <- x$model_summary
    ret <- ret %>% dplyr::mutate(normal=ifelse(p.value > !!signif_level, "Normality assumption is valid.", "Normality assumption is not valid."))
    # `method` only exists on rows where shapiro.test() actually ran --
    # per-column error/skip rows (see shapiro_each's tam#38168 fix) never
    # have it. If EVERY selected column errors or is skipped, `method`
    # doesn't exist in model_summary at all, and a bare `-method` throws
    # "Can't subset columns that don't exist" -- the same
    # constantColumnAloneCrashesDefect this fix addresses, just reached one
    # step further downstream by fixing the loop above.
    ret <- ret %>% dplyr::select(-dplyr::any_of("method"))
    ret <- ret %>% dplyr::rename(`Column`=col, `W Value`=statistic, `P Value`=p.value, `Result`=normal, `Sample Size`=sample_size)
    ret
  }
}

#' dummy - Data frame. Since it is just ignored, it is named dummy here.
#' @export
exp_chisq_power <- function(dummy, rows=2, cols=2, w=0.1, sig.level=0.05, beta=0.2, n_start=10, n_end=1000, n_step=10) {
  power <- 1.0 - beta
  n = seq(n_start, n_end, by=n_step)

  chisq_power_each <- function(dummy) {
    df = (rows-1)*(cols-1) # Degree of freedom

    # Sample size vs power calculation
    n_to_power_res <- pwr::pwr.chisq.test(df=df, N=n, w=w, sig.level=sig.level)
    n_to_power <- tibble::tibble(n=n, power = n_to_power_res$power)

    # Required sample size calculation
    required_n <- (pwr::pwr.chisq.test(df=df, N=NULL, w=w, sig.level=sig.level, power=power))$N

    crit <- qchisq(1-sig.level, df=df) # The chisq value that corresponds to the significance level.
    density <- generate_chisq_density_data_for_power(df=df, w=w, N=required_n, crit)

    model <- list(n_to_power=n_to_power,
                  df=df,
                  w=w,
                  sig.level=sig.level,
                  beta=beta,
                  power=power,
                  required_n=required_n,
                  density=density)
    class(model) <- c("chisq_power_exploratory")
    model
  }
  do_on_each_group(dummy, chisq_power_each, name = "model", with_unnest = FALSE)
}

#' Chi-Square test power analysis function specialized for AB test. Rows and cols are fixed to 2, and Cohen's w is calculated from the conversion rate difference to detect, etc.
#' @export
exp_chisq_power_for_ab_test <- function(dummy, a_ratio=0.5, conversion_rate=0.1, diff=0.01, sig.level=0.05, beta=0.2, n_start=10, n_end=50000, n_step=10) {
  w <- calculate_cohens_w_for_ab_test(a_ratio, conversion_rate, diff)
  res <- exp_chisq_power(dummy, rows=2, cols=2, w=w, sig.level=sig.level, beta=beta, n_start=n_start, n_end=n_end, n_step=n_step)
  res
}

#' @export
tidy.chisq_power_exploratory <- function(x, type="summary") {
  if (type == "summary") {
    ret <- tibble::tibble(sig.level=x$sig.level, beta=x$beta, power=x$power, w=x$w, df=x$df, n=x$required_n)
    ret <- ret %>% dplyr::rename(any_of(c(`Type 1 Error`="sig.level",
                                          `Type 2 Error`="beta",
                                          `Power`="power",
                                          `Cohen's W`="w",
                                          `DF`="df",
                                          `Required Sample Size`="n")))
  }
  else if (type == "n_to_power") {
    ret <- x$n_to_power
  }
  else if (type == "density") {
    ret <- x$density
  }
  ret
}

# Upper limit of the sample size (per group 1) searched by the power analysis functions.
POWER_ANALYSIS_MAX_N <- 1e7

# Validates an argument that must be a single non-missing number. Returns the value.
power_required_number <- function(x, label) {
  if (is.null(x) || length(x) != 1 || !is.numeric(x) || is.na(x)) {
    stop(paste0(label, " is required."))
  }
  x
}

# Validates the arguments shared by the Two Sample t Test and Two Sample Proportion Test power analyses.
validate_power_common_args <- function(power, sig.level, a_ratio) {
  power <- power_required_number(power, "Desired Power")
  sig.level <- power_required_number(sig.level, "Significance Level")
  a_ratio <- power_required_number(a_ratio, "Group Size Ratio")
  if (power <= 0 || power >= 1) {
    stop("Desired Power must be between 0 and 1.")
  }
  if (sig.level <= 0 || sig.level >= 1) {
    stop("Significance Level must be between 0 and 1.")
  }
  if (a_ratio <= 0 || a_ratio >= 1) {
    stop("Group Size Ratio must be greater than 0 and less than 1.")
  }
}

# Adjusts n_start/n_end so that the smaller group always has at least 2 observations, and returns the total sample sizes to plot.
power_analysis_n_sequence <- function(a_ratio, n_start, n_end, n_step) {
  n_start <- power_required_number(n_start, "Start of the sample size range")
  n_end <- power_required_number(n_end, "End of the sample size range")
  n_step <- power_required_number(n_step, "Step of the sample size range")
  if (n_step <= 0) {
    stop("Step of the sample size range must be greater than 0.")
  }
  # Whole numbers only: with a_ratio = 0.15 the lower bound 2/0.15 is 13.33.
  n_start <- ceiling(max(n_start, 2/min(a_ratio, 1-a_ratio)))
  n_end <- max(n_end, n_start)
  seq(n_start, n_end, by=n_step)
}

# Degrees of freedom of the two sample t test.
# var_equal = TRUE  - Student's t test (pooled variance).
# var_equal = FALSE - Welch-Satterthwaite approximation, assuming the expected SD is the same in both groups.
calculate_ttest_power_df <- function(n1, n2, var_equal = TRUE) {
  if (var_equal) {
    n1 + n2 - 2
  }
  else {
    (1/n1 + 1/n2)^2 / ((1/n1)^2/(n1 - 1) + (1/n2)^2/(n2 - 1))
  }
}

# Power of the two sample t test, based on the noncentral t distribution.
# Vectorized over n1 and n2. Group sizes are not rounded here. Power is 0 where either group has fewer than 2 observations.
# effect_size - Absolute Cohen's d. The direction is handled by the alternative hypothesis.
# alternative - "two.sided", "greater" or "less"
calculate_ttest_power <- function(n1, n2, effect_size, sig.level = 0.05, alternative = "two.sided", var_equal = TRUE) {
  valid <- n1 >= 2 & n2 >= 2
  n1v <- ifelse(valid, n1, 2)
  n2v <- ifelse(valid, n2, 2)
  ncp <- effect_size / sqrt(1/n1v + 1/n2v)
  df <- calculate_ttest_power_df(n1v, n2v, var_equal)
  if (alternative == "greater") {
    t_crit <- qt(1 - sig.level, df = df)
    ret <- 1 - pt(t_crit, df = df, ncp = ncp)
  }
  else if (alternative == "less") {
    t_crit <- qt(sig.level, df = df)
    ret <- pt(t_crit, df = df, ncp = -ncp)
  }
  else { # "two.sided"
    t_crit <- qt(1 - sig.level/2, df = df)
    ret <- (1 - pt(t_crit, df = df, ncp = ncp)) + pt(-t_crit, df = df, ncp = ncp)
  }
  ifelse(valid, ret, 0)
}

# Size of the other group for a group size ratio. The ratio comes from a slider step (0.7 -> 0.3 / 0.7), so
# n1 * ratio can land a hair above an exact integer (180.00000000000003) and ceiling() would add a subject.
power_other_group_size <- function(n_group1, ratio) {
  ceiling(base::round(n_group1 * ratio, 8))
}

# Required sample size of the two sample t test. Group 1 size is searched with uniroot on the noncentral t power,
# group 2 size is power_other_group_size(n_group1, allocation_ratio).
# The root of the (step-shaped) power function is then polished to the smallest integer group 1 size that reaches the target power.
calculate_ttest_required_n <- function(effect_size, power, sig.level, alternative, allocation_ratio, var_equal, max_n = POWER_ANALYSIS_MAX_N) {
  power_for_n1 <- function(n_group1) {
    n_group1 <- ceiling(n_group1)
    calculate_ttest_power(n_group1, power_other_group_size(n_group1, allocation_ratio), effect_size, sig.level, alternative, var_equal)
  }
  objective <- function(n_group1) power_for_n1(n_group1) - power

  lower_n <- 2
  upper_n <- 4
  if (objective(lower_n) >= 0) {
    n_group1 <- lower_n
  }
  else {
    # Expand upper bound until target power is reached
    while (objective(upper_n) < 0 && upper_n < max_n) {
      upper_n <- upper_n * 2
    }
    if (objective(upper_n) < 0) {
      stop("Could not reach the target power within the sample size limit. Try a larger difference to detect, a smaller standard deviation, or a lower desired power.")
    }
    n_group1 <- ceiling(uniroot(objective, lower = lower_n, upper = upper_n)$root)
    # uniroot's tolerance can leave the root on either side of the integer step. Make it the smallest n that reaches the target.
    while (n_group1 > lower_n && power_for_n1(n_group1 - 1) >= power) {
      n_group1 <- n_group1 - 1
    }
    while (power_for_n1(n_group1) < power) {
      n_group1 <- n_group1 + 1
    }
  }
  n_group2 <- power_other_group_size(n_group1, allocation_ratio)
  list(n_group1 = n_group1,
       n_group2 = n_group2,
       achieved_power = power_for_n1(n_group1),
       df = calculate_ttest_power_df(n_group1, n_group2, var_equal))
}

#' Two Sample t Test power analysis.
#'
#' Estimates the sample size required to detect a difference in group means.
#' @param dummy Data frame. Since it is just ignored, it is named dummy here.
#' @param a_ratio Share of Group 1 in the total sample size (Group Size Ratio). Between 0 and 1 exclusive. Group 2 / Group 1 = (1 - a_ratio) / a_ratio.
#' @param diff_to_detect Minimum difference in group means to detect (Min. Detectable Difference). Its sign is ignored; the direction is given by alternative.
#' @param common_sd Expected standard deviation of the target variable (Expected Std. Deviation).
#' @param sig.level Significance level.
#' @param power Desired power.
#' @param alternative "two.sided", "greater" (Group 2 is greater than Group 1) or "less".
#' @param var_equal TRUE for equal variance (Student), FALSE for unequal variance (Welch).
#' @param n_start,n_end,n_step Range of the total sample size for the sample size vs power data.
#' @export
exp_ttest_power <- function(dummy, a_ratio=0.5, diff_to_detect, common_sd, sig.level=0.05, power=0.8, alternative="two.sided", var_equal=TRUE, n_start=10, n_end=1000, n_step=10) {
  if (missing(diff_to_detect)) diff_to_detect <- NULL
  if (missing(common_sd)) common_sd <- NULL
  diff_to_detect <- power_required_number(diff_to_detect, "Min. Detectable Difference")
  common_sd <- power_required_number(common_sd, "Expected Std. Deviation")
  validate_power_common_args(power, sig.level, a_ratio)
  alternative <- match.arg(alternative, c("two.sided", "greater", "less"))
  if (common_sd <= 0) {
    stop("Expected Std. Deviation must be greater than 0.")
  }
  if (diff_to_detect == 0) {
    stop("Min. Detectable Difference must not be 0.")
  }

  beta <- base::round(1.0 - power, 10)
  cohens_d <- diff_to_detect / common_sd
  # Absolute effect size. Direction is handled by the alternative hypothesis.
  effect_size <- abs(cohens_d)
  allocation_ratio <- (1 - a_ratio) / a_ratio
  n <- power_analysis_n_sequence(a_ratio, n_start, n_end, n_step)

  ttest_power_each <- function(dummy) {
    # Sample size vs power calculation
    n_to_power <- tibble::tibble(n=n, power=calculate_ttest_power(a_ratio*n, (1-a_ratio)*n, effect_size, sig.level, alternative, var_equal))

    # Required sample size calculation
    req <- calculate_ttest_required_n(effect_size, power, sig.level, alternative, allocation_ratio, var_equal)

    if (alternative == "greater") {
      crit <- qt(1-sig.level, df=req$df) # The t statistic that corresponds to the significance level.
    }
    else if (alternative == "less") {
      crit <- qt(sig.level, df=req$df)
    }
    else { # "two.sided" case
      crit <- qt(1-sig.level/2, df=req$df)
    }
    density <- generate_ttest_density_data_for_power(d=effect_size, n1=req$n_group1, n2=req$n_group2, t=crit, df=req$df, sig_level = sig.level, alternative = alternative, paired = FALSE)

    model <- list(n_to_power=n_to_power,
                  df=req$df,
                  d=cohens_d,
                  diff_to_detect=diff_to_detect,
                  common_sd=common_sd,
                  sig.level=sig.level,
                  beta=beta,
                  power=power,
                  achieved_power=req$achieved_power,
                  alternative=alternative,
                  a_ratio=a_ratio,
                  allocation_ratio=allocation_ratio,
                  var_equal=var_equal,
                  required_n_group1=req$n_group1,
                  required_n_group2=req$n_group2,
                  required_n=req$n_group1 + req$n_group2,
                  density=density)
    class(model) <- c("ttest_power_exploratory")
    model
  }
  do_on_each_group(dummy, ttest_power_each, name = "model", with_unnest = FALSE)
}

#' @export
tidy.ttest_power_exploratory <- function(x, type="summary") {
  if (type == "summary") {
    ret <- tibble::tibble(diff_to_detect=x$diff_to_detect, common_sd=x$common_sd, d=x$d,
                          sig.level=x$sig.level, beta=x$beta, power=x$power, achieved_power=x$achieved_power, df=x$df,
                          n1=x$required_n_group1, n2=x$required_n_group2, n=x$required_n)
    ret <- ret %>% dplyr::rename(any_of(c(`Min. Detectable Difference`="diff_to_detect",
                                          `Expected Std. Deviation`="common_sd",
                                          `Cohen's D`="d",
                                          `Type 1 Error`="sig.level",
                                          `Type 2 Error`="beta",
                                          `Power`="power",
                                          `Achieved Power`="achieved_power",
                                          `DF`="df",
                                          `Required Sample Size (Group 1)`="n1",
                                          `Required Sample Size (Group 2)`="n2",
                                          `Required Sample Size`="n")))
  }
  else if (type == "n_to_power") {
    ret <- x$n_to_power
  }
  else if (type == "density") {
    ret <- x$density
  }
  ret
}

# Power of the two sample proportion test (normal approximation) for given proportions and group sizes.
# Vectorized over n1 and n2. Group 1 is the baseline group, p2 is the proportion of group 2.
calculate_two_prop_power <- function(p1, p2, n1, n2, sig.level = 0.05, alternative = c("two.sided", "greater", "less")) {
  alternative <- match.arg(alternative)
  diff <- p2 - p1

  # Pooled proportion under H0
  p_pool <- (n1 * p1 + n2 * p2) / (n1 + n2)
  se_null <- sqrt(p_pool * (1 - p_pool) * (1 / n1 + 1 / n2))
  se_alt <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)

  if (alternative == "two.sided") {
    z_alpha <- qnorm(1 - sig.level / 2)
    upper_cutoff <- z_alpha * se_null
    lower_cutoff <- -z_alpha * se_null
    ret <- pnorm(lower_cutoff, mean = diff, sd = se_alt) + (1 - pnorm(upper_cutoff, mean = diff, sd = se_alt))
  }
  else if (alternative == "greater") {
    z_alpha <- qnorm(1 - sig.level)
    cutoff <- z_alpha * se_null
    ret <- 1 - pnorm(cutoff, mean = diff, sd = se_alt)
  }
  else { # "less"
    z_alpha <- qnorm(1 - sig.level)
    cutoff <- -z_alpha * se_null
    ret <- pnorm(cutoff, mean = diff, sd = se_alt)
  }
  ret
}

# Required sample size of the two sample proportion test. Group 1 is the baseline group, n2 = ceiling(n1 * ratio).
calculate_two_prop_required_n <- function(p1, p2, power, sig.level, alternative, ratio) {
  diff_abs <- abs(p2 - p1)
  z_alpha <- if (alternative == "two.sided") qnorm(1 - sig.level / 2) else qnorm(1 - sig.level)
  z_power <- qnorm(power)

  # Weighted pooled proportion under H0. This accounts for unequal group allocation.
  p_pool <- (p1 + ratio * p2) / (1 + ratio)
  se_null_component <- sqrt(p_pool * (1 - p_pool) * (1 + 1 / ratio))
  se_alt_component <- sqrt(p1 * (1 - p1) + (p2 * (1 - p2)) / ratio)

  n_baseline_raw <- ((z_alpha * se_null_component + z_power * se_alt_component)^2) / diff_abs^2
  if (!is.finite(n_baseline_raw) || n_baseline_raw > POWER_ANALYSIS_MAX_N) {
    stop("Could not reach the target power within the sample size limit. Try a larger difference or a lower Desired Power.")
  }
  n_baseline <- ceiling(n_baseline_raw)
  n_comparison <- power_other_group_size(n_baseline, ratio)
  achieved_power <- calculate_two_prop_power(p1, p2, n_baseline, n_comparison, sig.level, alternative)
  list(n_group1=n_baseline, n_group2=n_comparison, achieved_power=achieved_power)
}

# Generates data for the probability density chart of the two sample proportion power analysis.
# The x axis is the z statistic. The null distribution is N(0, 1); the alternative one is centered at diff / se_null.
generate_two_prop_density_data_for_power <- function(p1, p2, n1, n2, sig.level = 0.05, alternative = "two.sided") {
  diff <- p2 - p1
  p_pool <- (n1 * p1 + n2 * p2) / (n1 + n2)
  se_null <- sqrt(p_pool * (1 - p_pool) * (1 / n1 + 1 / n2))
  se_alt <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
  ncp <- diff / se_null      # Center of the alternative distribution on the z scale.
  alt_sd <- se_alt / se_null # Its standard deviation on the z scale.

  z_crit <- if (alternative == "two.sided") qnorm(1 - sig.level / 2) else qnorm(1 - sig.level)
  # Cover 3.5 sd of both distributions.
  # The critical value must stay on the chart even for a huge effect (a tiny sample).
  start <- min(-3.5, ncp - 3.5 * alt_sd, -z_crit - 1)
  end <- max(3.5, ncp + 3.5 * alt_sd, z_crit + 1)
  x <- seq(from=start, to=end, by=(end-start)/500)

  ret <- tibble::tibble(x=x, y=dnorm(x), ncp=0, type="Null")
  ret2 <- tibble::tibble(x=x, y=dnorm(x, mean=ncp, sd=alt_sd), ncp=ncp, type="Alternative")
  if (alternative == "two.sided") {
    ret <- ret %>% dplyr::mutate(critical=(x>=z_crit | x<=-z_crit))
    ret2 <- ret2 %>% dplyr::mutate(critical=(x<z_crit & x>-z_crit))
    stat_x <- z_crit
  }
  else if (alternative == "greater") {
    ret <- ret %>% dplyr::mutate(critical=(x>=z_crit))
    ret2 <- ret2 %>% dplyr::mutate(critical=(x<z_crit))
    stat_x <- z_crit
  }
  else { # "less"
    ret <- ret %>% dplyr::mutate(critical=(x<=-z_crit))
    ret2 <- ret2 %>% dplyr::mutate(critical=(x>-z_crit))
    stat_x <- -z_crit
  }
  ret <- ret %>% dplyr::mutate(df=NA_real_)
  ret3 <- tibble::tibble(x=stat_x, y=dnorm(stat_x), type="Null", statistic=TRUE)
  ret <- dplyr::bind_rows(ret, ret2, ret3)
  ret <- ret %>% dplyr::mutate(type=factor(type, levels=c("Null", "Alternative")))
  ret
}

#' Two Sample Proportion Test power analysis.
#'
#' Estimates the sample size required to detect a difference between the proportions of two groups.
#' Group 1 is the baseline group. The proportion of Group 2 is baseline_prop + diff_to_detect.
#' @param dummy Data frame. Since it is just ignored, it is named dummy here.
#' @param baseline_prop Proportion of the baseline group (Group 1), between 0 and 1 exclusive.
#' @param diff_to_detect Minimum difference to detect, in proportion points (0.05 means 5 percentage points).
#' @param sig.level Significance level.
#' @param power Desired power.
#' @param alternative "two.sided", "greater" (Group 2 is greater than Group 1) or "less".
#' @param a_ratio Share of Group 1 in the total sample size (Group Size Ratio). Group 2 / Group 1 = (1 - a_ratio) / a_ratio.
#' @param n_start,n_end,n_step Range of the total sample size for the sample size vs power data.
#' @export
exp_two_prop_power <- function(dummy, baseline_prop, diff_to_detect, sig.level=0.05, power=0.8, alternative="two.sided", a_ratio=0.5, n_start=10, n_end=1000, n_step=10) {
  if (missing(baseline_prop)) baseline_prop <- NULL
  if (missing(diff_to_detect)) diff_to_detect <- NULL
  baseline_prop <- power_required_number(baseline_prop, "Baseline Proportion")
  diff_to_detect <- power_required_number(diff_to_detect, "Min. Detectable Difference")
  validate_power_common_args(power, sig.level, a_ratio)
  alternative <- match.arg(alternative, c("two.sided", "greater", "less"))
  if (baseline_prop <= 0 || baseline_prop >= 1) {
    stop("Baseline Proportion must be between 0 and 1.")
  }
  if (diff_to_detect == 0) {
    stop("Min. Detectable Difference must not be 0.")
  }
  comparison_prop <- baseline_prop + diff_to_detect
  if (comparison_prop <= 0 || comparison_prop >= 1) {
    stop("The calculated comparison proportion must be between 0 and 1. Check Baseline Proportion and Min. Detectable Difference.")
  }
  if (alternative == "greater" && comparison_prop <= baseline_prop) {
    stop("For the alternative hypothesis 'Group 2 is greater than Group 1', Min. Detectable Difference must be greater than 0.")
  }
  if (alternative == "less" && comparison_prop >= baseline_prop) {
    stop("For the alternative hypothesis 'Group 2 is less than Group 1', Min. Detectable Difference must be less than 0.")
  }

  beta <- base::round(1.0 - power, 10)
  allocation_ratio <- (1 - a_ratio) / a_ratio
  n <- power_analysis_n_sequence(a_ratio, n_start, n_end, n_step)

  two_prop_power_each <- function(dummy) {
    # Sample size vs power calculation
    n_to_power <- tibble::tibble(n=n, power=calculate_two_prop_power(baseline_prop, comparison_prop, a_ratio*n, (1-a_ratio)*n, sig.level, alternative))

    # Required sample size calculation
    req <- calculate_two_prop_required_n(baseline_prop, comparison_prop, power, sig.level, alternative, allocation_ratio)

    density <- generate_two_prop_density_data_for_power(baseline_prop, comparison_prop, req$n_group1, req$n_group2, sig.level, alternative)

    model <- list(n_to_power=n_to_power,
                  baseline_prop=baseline_prop,
                  comparison_prop=comparison_prop,
                  diff_to_detect=diff_to_detect,
                  sig.level=sig.level,
                  beta=beta,
                  power=power,
                  achieved_power=req$achieved_power,
                  alternative=alternative,
                  a_ratio=a_ratio,
                  allocation_ratio=allocation_ratio,
                  required_n_group1=req$n_group1,
                  required_n_group2=req$n_group2,
                  required_n=req$n_group1 + req$n_group2,
                  density=density)
    class(model) <- c("two_prop_power_exploratory")
    model
  }
  do_on_each_group(dummy, two_prop_power_each, name = "model", with_unnest = FALSE)
}

#' @export
tidy.two_prop_power_exploratory <- function(x, type="summary") {
  if (type == "summary") {
    ret <- tibble::tibble(baseline_prop=x$baseline_prop, comparison_prop=x$comparison_prop, diff_to_detect=x$diff_to_detect,
                          sig.level=x$sig.level, beta=x$beta, power=x$power, achieved_power=x$achieved_power,
                          n1=x$required_n_group1, n2=x$required_n_group2, n=x$required_n)
    ret <- ret %>% dplyr::rename(any_of(c(`Baseline Proportion`="baseline_prop",
                                          `Comparison Proportion`="comparison_prop",
                                          `Min. Detectable Difference`="diff_to_detect",
                                          `Type 1 Error`="sig.level",
                                          `Type 2 Error`="beta",
                                          `Power`="power",
                                          `Achieved Power`="achieved_power",
                                          `Required Sample Size (Group 1)`="n1",
                                          `Required Sample Size (Group 2)`="n2",
                                          `Required Sample Size`="n")))
  }
  else if (type == "n_to_power") {
    ret <- x$n_to_power
  }
  else if (type == "density") {
    ret <- x$density
  }
  ret
}

#' Two-sample (two independent groups) proportion test (prop.test / fisher.test).
#'
#' Tests whether the proportions of successes in two independent groups are equal.
#' Uses \code{prop.test} (approximate) or \code{fisher.test} (exact) depending on the method argument.
#' The Auto method selects Fisher's Exact Test when any expected cell count in the 2x2 table is < 5,
#' otherwise uses the approximate test.
#'
#' @param df A data frame.
#' @param var A logical column representing the binary outcome (success = TRUE).
#' @param explanatory A column with exactly two unique values identifying the two groups.
#' @param func2 Optional function to transform the explanatory column (date/numeric).
#' @param alternative Direction of the test: "two.sided", "greater" (group A > group B), or "less".
#' @param method Test method: "auto", "exact" (Fisher's), or "approximate" (prop.test).
#' @param sig.level Significance level (default 0.05).
#' @param conf.level Confidence level for the interval. Defaults to 1 - sig.level.
#' @param ... Additional arguments (ignored).
#' @return A data frame with a list-column "model" of class two_sample_prop_test_exploratory.
#' @export
exp_two_sample_prop_test <- function(df, var, explanatory, func2 = NULL,
                                     alternative = "two.sided", method = "auto",
                                     sig.level = 0.05, conf.level = 1 - sig.level, ...) {
  var_col <- col_name(substitute(var))
  exp_col <- col_name(substitute(explanatory))
  grouped_cols <- grouped_by(df)
  method <- match.arg(method, c("auto", "exact", "approximate"))

  # func2 transform on explanatory (date/numeric)
  if (!is.null(func2)) {
    if (lubridate::is.Date(df[[exp_col]]) || lubridate::is.POSIXct(df[[exp_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(exp_col) := extract_from_date(!!rlang::sym(exp_col), type = !!func2))
    } else if (is.numeric(df[[exp_col]])) {
      df <- df %>% dplyr::mutate(!!rlang::sym(exp_col) := extract_from_numeric(!!rlang::sym(exp_col), type = !!func2))
    }
  }

  # Group ordering: logical explanatory -> factor with stable levels
  if (is.logical(df[[exp_col]])) {
    df <- df %>% dplyr::mutate(!!rlang::sym(exp_col) := factor(!!rlang::sym(exp_col), levels = c("TRUE", "FALSE")))
  }

  # Validate exactly 2 unique values, auto-filtering NA as a 3rd category
  n_distinct_res <- n_distinct(df[[exp_col]])
  if (n_distinct_res != 2) {
    if (n_distinct_res == 3 && any(is.na(df[[exp_col]]))) {
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(exp_col)))
    } else {
      stop_explanatory_variable_needs_2_unique_values(n_distinct_res)
    }
  }

  two_sample_prop_test_each <- function(df) {
    tryCatch({
      df <- df %>% dplyr::filter(!is.na(!!rlang::sym(var_col)))
      if (nrow(df) == 0) stop("There is no data left after removing NA.")
      # Re-check after target-NA removal, not just when grouped (Repeat By).
      # The top-level check above runs on the whole (pre-filter) data frame,
      # so it can pass even when the target column's NAs coincide entirely
      # with one explanatory-variable group -- ungrouped and grouped runs
      # both filter var_col the same way, and both need the same guard, or
      # the ungrouped path falls through to a raw "missing value where
      # TRUE/FALSE needed" once the collapsed group's lv[2] resolves to NA.
      # tam#38168.
      n_distinct_res_each <- n_distinct(df[[exp_col]])
      if (n_distinct_res_each != 2) {
        stop_explanatory_variable_needs_2_unique_values(n_distinct_res_each)
      }

      vec <- as.logical(df[[var_col]])
      grp <- df[[exp_col]]
      lv  <- if (is.factor(grp)) levels(forcats::fct_drop(grp)) else sort(unique(as.character(grp)))
      gA <- lv[1]; gB <- lv[2]
      isA <- as.character(grp) == gA; isB <- as.character(grp) == gB
      xA <- sum(vec[isA], na.rm = TRUE); nA <- sum(isA)
      xB <- sum(vec[isB], na.rm = TRUE); nB <- sum(isB)
      if (nA < 1 || nB < 1) stop("Not enough data in one of the groups.")
      pA <- xA / nA; pB <- xB / nB

      tbl <- matrix(c(xA, nA - xA, xB, nB - xB), nrow = 2, byrow = TRUE)
      expected <- outer(rowSums(tbl), colSums(tbl)) / sum(tbl)
      small_expected <- any(expected < 5)

      use_exact <- switch(method, "exact" = TRUE, "approximate" = FALSE, small_expected)
      # conf.level defaults to 1 - sig.level (backward compatible) but can be
      # set independently from the significance level via the UI.
      conf_level <- conf.level

      if (use_exact) {
        res <- fisher.test(tbl, alternative = alternative, conf.level = conf_level)
        method_used <- "Fisher's Exact Test"
        odds_ratio <- unname(res$estimate); or_low <- res$conf.int[1]; or_high <- res$conf.int[2]
        diff_low <- NA_real_; diff_high <- NA_real_
      } else {
        res <- prop.test(x = c(xA, xB), n = c(nA, nB), alternative = alternative,
                        correct = FALSE, conf.level = conf_level)
        method_used <- "Approximate Test (Normal)"
        diff_low <- res$conf.int[1]; diff_high <- res$conf.int[2]
        odds_ratio <- NA_real_; or_low <- NA_real_; or_high <- NA_real_
      }

      ciA <- if (use_exact) binom.test(xA, nA, conf.level = conf_level)$conf.int else prop.test(xA, nA, correct = FALSE, conf.level = conf_level)$conf.int
      ciB <- if (use_exact) binom.test(xB, nB, conf.level = conf_level)$conf.int else prop.test(xB, nB, correct = FALSE, conf.level = conf_level)$conf.int

      cohens_h <- pwr::ES.h(pA, pB)
      power <- tryCatch(
        (pwr::pwr.2p2n.test(h = cohens_h, n1 = nA, n2 = nB, sig.level = sig.level, alternative = alternative))$power,
        error = function(e) NA_real_)

      # Standardized two-sample z statistic using the pooled proportion. This
      # matches prop.test's chi-square (X-squared = z^2) and is the value marked
      # on the probability distribution chart. Fisher's exact test has no z of
      # its own, so we derive z the same (pooled) way for every method to keep
      # the summary and the chart consistent.
      p_pool <- (xA + xB) / (nA + nB)
      se_pooled <- sqrt(p_pool * (1 - p_pool) * (1 / nA + 1 / nB))
      z <- if (!is.na(se_pooled) && se_pooled > 0) (pA - pB) / se_pooled else 0

      model <- list(
        htest = res, gA = gA, gB = gB,
        xA = xA, nA = nA, pA = pA, ciA = ciA,
        xB = xB, nB = nB, pB = pB, ciB = ciB,
        difference = pA - pB, diff_low = diff_low, diff_high = diff_high,
        odds_ratio = odds_ratio, or_low = or_low, or_high = or_high,
        z = z, se = se_pooled, p_value = res$p.value, method_used = method_used, alternative = alternative,
        cohens_h = cohens_h, power = power, sig.level = sig.level, conf_level = conf_level,
        var_col = var_col, exp_col = exp_col)
      class(model) <- c("two_sample_prop_test_exploratory", class(model))
      model$data <- df
      model
    }, error = function(e) {
      if (length(grouped_cols) > 0) { class(e) <- c("two_sample_prop_test_exploratory", class(e)); e }
      else stop(e)
    })
  }

  do_on_each_group(df, two_sample_prop_test_each, name = "model", with_unnest = FALSE)
}

#' @export
tidy.two_sample_prop_test_exploratory <- function(x, type = "model") {
  if ("error" %in% class(x)) {
    return(tibble::tibble(Note = x$message))
  }
  if (type == "model") {
    direction <- switch(x$alternative,
      "two.sided" = "Different between the two groups",
      "greater"   = "Group A is greater than Group B",
      "less"      = "Group A is less than Group B")
    result_label <- if (!is.na(x$p_value) && x$p_value < x$sig.level)
      "Statistically significant." else "Not statistically significant."
    tibble::tibble(
      `Group A`                  = x$gA,
      `Successes A`              = x$xA,
      `Total A`                  = x$nA,
      `Proportion A`             = x$pA,
      `Group B`                  = x$gB,
      `Successes B`              = x$xB,
      `Total B`                  = x$nB,
      `Proportion B`             = x$pB,
      `Difference`               = x$difference,
      `Difference Conf Low`      = x$diff_low,
      `Difference Conf High`     = x$diff_high,
      `Odds Ratio`               = x$odds_ratio,
      `Odds Ratio Conf Low`      = x$or_low,
      `Odds Ratio Conf High`     = x$or_high,
      `Std Error`                = x$se,
      `Z Value`                  = x$z,
      `P Value`                  = x$p_value,
      `Cohen's h`                = x$cohens_h,
      `Power`                    = x$power,
      `Test Direction`           = direction,
      `Method`                   = x$method_used,
      `Result`                   = result_label
    )
  } else if (type == "prob_dist") {
    # Data for the probability distribution (line) chart. Regardless of the
    # method actually used (approximate normal or Fisher's exact), we always
    # display the standard normal distribution and mark the standardized two
    # sample z statistic (x$z, the same value shown in the summary table) on it.
    generate_norm_density_data(x$z, p.value = x$p_value, mu = 0, sigma = 1,
                               sig_level = x$sig.level, alternative = x$alternative)
  } else if (type == "prob_dist_diff") {
    # Data for the probability distribution (line) chart on the DIFFERENCE scale.
    # This is the sampling distribution of the proportion difference (pA - pB)
    # under H0 "no difference": a normal distribution centered at 0 with standard
    # deviation equal to the pooled standard error. We mark the observed
    # difference (x$difference, the same value shown in the summary table) on it.
    # The shaded critical region matches the Z value chart (sig.level based), so
    # both probability distribution charts read the same way.
    if (is.na(x$se) || x$se <= 0) {
      tibble::tibble(x = numeric(0), y = numeric(0))
    } else {
      generate_norm_density_data(x$difference, p.value = x$p_value, mu = 0, sigma = x$se,
                                 sig_level = x$sig.level, alternative = x$alternative)
    }
  } else if (type == "data_summary") {
    seA <- sqrt(x$pA * (1 - x$pA) / x$nA)
    seB <- sqrt(x$pB * (1 - x$pB) / x$nB)
    tibble::tibble(
      `Group`      = c(x$gA, x$gB),
      `Rows`       = c(x$nA, x$nB),
      `Proportion` = c(x$pA, x$pB),
      `Conf Low`   = c(x$ciA[1], x$ciB[1]),
      `Conf High`  = c(x$ciA[2], x$ciB[2]),
      `Std Error`  = c(seA, seB)
    )
  } else if (type == "data") {
    x$data
  } else {
    # Deliberately an error, not a fallback (tam#38607). This used to be a catch-all `else`
    # returning x$data, so a caller asking for a type this method does not implement was
    # handed the model's RAW INPUT with no way to tell. That exact shape shipped in
    # tidy.cor_exploratory and rendered a whole input data frame as an analytics report's
    # summary table. Guarded by test_tidy_type_dispatch.R.
    stop(paste0("Unsupported tidy type for a two-sample proportion test model: ", type))
  }
}

#' @export
glance.two_sample_prop_test_exploratory <- function(x) {
  if ("error" %in% class(x)) return(tibble::tibble(Note = x$message))
  broom:::glance.htest(x$htest)
}

#' One-sample proportion test (binom.test / prop.test).
#'
#' Tests whether an observed proportion differs from a known benchmark proportion.
#' Uses \code{binom.test} (exact) when n*p < 5 or n*(1-p) < 5 (auto mode),
#' otherwise uses \code{prop.test(correct = FALSE)} (approximate).
#'
#' @param df A data frame.
#' @param var A logical column (success = TRUE).
#' @param p Benchmark proportion (between 0 and 1). Default 0.5.
#' @param alternative Direction: "two.sided", "greater", or "less".
#' @param method Test method: "auto", "exact" (binom.test), or "approximate" (prop.test).
#' @param sig.level Significance level. Default 0.05.
#' @param conf.level Confidence level for the interval. Defaults to 1 - sig.level.
#' @param ... Additional arguments (ignored).
#' @return A data frame with a list-column "model" of class one_sample_prop_test_exploratory.
#' @export
exp_one_sample_prop_test <- function(df, var, p = 0.5, alternative = "two.sided",
                                     method = "auto", sig.level = 0.05,
                                     conf.level = 1 - sig.level, ...) {
  var_col <- col_name(substitute(var))
  grouped_cols <- grouped_by(df)
  method <- match.arg(method, c("auto", "exact", "approximate"))

  one_sample_prop_test_each <- function(df) {
    tryCatch({
      vec <- df[[var_col]]
      x <- sum(vec, na.rm = TRUE)
      n <- sum(!is.na(vec))
      if (n == 0) stop("There is no valid (non-NA) data in the selected column.")

      use_exact <- switch(method,
        "exact" = TRUE,
        "approximate" = FALSE,
        (n * p < 5 || n * (1 - p) < 5))
      # conf.level defaults to 1 - sig.level (backward compatible) but can be
      # set independently from the significance level via the UI.
      conf_level <- conf.level

      if (use_exact) {
        res <- binom.test(x = x, n = n, p = p, alternative = alternative,
                          conf.level = conf_level)
        # stats::binom.test() returns a bare logical (not numeric) p.value
        # when the benchmark p is exactly 0 or 1 -- TRUE if x matches the
        # degenerate hypothesis exactly (all mass at x=0 or x=n, p.value
        # should read 1), FALSE otherwise (any other count contradicts a
        # 0%/100% hypothesis outright, p.value should read 0). Both
        # coercions are the mathematically correct p-value at this
        # boundary, not just a defensive cast; downstream code (the
        # `< sig.level` comparison, jsonlite serialization) expects a
        # double. tam#38168.
        res$p.value <- as.numeric(res$p.value)
        method_used <- "Exact Binomial Test"
      } else {
        res <- prop.test(x = x, n = n, p = p, alternative = alternative,
                        conf.level = conf_level, correct = FALSE)
        method_used <- "Approximate Test (Normal)"
      }

      observed_prop <- x / n
      cohens_h <- pwr::ES.h(observed_prop, p)
      power <- tryCatch(
        (pwr::pwr.p.test(h = cohens_h, n = n, sig.level = sig.level,
                        alternative = alternative))$power,
        error = function(e) NA_real_)

      # Standardized test statistic z = (phat - p0) / sqrt(p0 * (1 - p0) / n).
      # This is the value marked on the probability distribution chart. The
      # exact (binomial) test has no z of its own, so we derive z the same way
      # for every method to keep the summary and the chart consistent.
      se <- sqrt(p * (1 - p) / n)
      z <- if (!is.na(se) && se > 0) (observed_prop - p) / se else 0

      model <- list(htest = res, x = x, n = n, p = p, observed_prop = observed_prop,
                    success_value = "TRUE", alternative = alternative,
                    method_used = method_used, conf_level = conf_level, z = z, se = se,
                    cohens_h = cohens_h, power = power, var_col = var_col,
                    sig.level = sig.level)
      class(model) <- c("one_sample_prop_test_exploratory", class(model))
      # Keep the original (per-group) data so that tidy(type = "data") can
      # return it for the data-level charts (Error Bar Plot, Data Distribution),
      # mirroring how exp_ttest stores model$data for its "Means" chart.
      model$data <- df
      model
    }, error = function(e) {
      if (length(grouped_cols) > 0) {
        class(e) <- c("one_sample_prop_test_exploratory", class(e))
        e
      } else {
        stop(e)
      }
    })
  }

  do_on_each_group(df, one_sample_prop_test_each, name = "model", with_unnest = FALSE)
}

#' @export
tidy.one_sample_prop_test_exploratory <- function(x, type = "model") {
  if ("error" %in% class(x)) {
    return(tibble::tibble(Note = x$message))
  }
  if (type == "model") {
    diff <- x$observed_prop - x$p
    direction <- switch(x$alternative,
      "two.sided" = "Different from benchmark",
      "greater"   = "Greater than benchmark",
      "less"      = "Less than benchmark")
    result_label <- if (!is.na(x$htest$p.value) && x$htest$p.value < x$sig.level)
      "Statistically significant." else "Not statistically significant."
    tibble::tibble(
      `Success Value`        = x$success_value,
      `Number of Successes`  = x$x,
      `Total Observations`   = x$n,
      `Observed Proportion`  = x$observed_prop,
      `Benchmark Proportion` = x$p,
      `Difference`           = diff,
      `Conf Low`             = x$htest$conf.int[1],
      `Conf High`            = x$htest$conf.int[2],
      `Diff Conf Low`        = x$htest$conf.int[1] - x$p,
      `Diff Conf High`       = x$htest$conf.int[2] - x$p,
      `Std Error`            = x$se,
      `Z Value`              = x$z,
      `P Value`              = x$htest$p.value,
      `Cohen's h`            = x$cohens_h,
      `Power`                = x$power,
      `Test Direction`       = direction,
      `Method`               = x$method_used,
      `Result`               = result_label
    )
  } else if (type == "prob_dist") {
    # Data for the probability distribution (line) chart. Regardless of the
    # method actually used (exact binomial or normal approximation), we always
    # display the standard normal distribution and mark the standardized test
    # statistic (x$z, the same value shown in the summary table) on it.
    generate_norm_density_data(x$z, p.value = x$htest$p.value, mu = 0, sigma = 1,
                               sig_level = x$sig.level, alternative = x$alternative)
  } else if (type == "prob_dist_prop") {
    # Data for the probability distribution (line) chart on the PROPORTION scale.
    # This is the sampling distribution of the sample proportion under H0
    # "the proportion equals the benchmark": a normal distribution centered at the
    # benchmark proportion (x$p) with standard deviation equal to the standard error
    # sqrt(p0 * (1 - p0) / n). We mark the observed proportion (x$observed_prop, the
    # same value shown in the summary table) on it. The shaded critical region matches
    # the Z value chart (sig.level based), so both probability distribution charts read
    # the same way.
    if (is.na(x$se) || x$se <= 0) {
      tibble::tibble(x = numeric(0), y = numeric(0)) # degenerate input -> chart no-ops
    } else {
      generate_norm_density_data(x$observed_prop, p.value = x$htest$p.value, mu = x$p, sigma = x$se,
                                 sig_level = x$sig.level, alternative = x$alternative) %>%
        dplyr::filter(x >= 0 & x <= 1)
    }
  } else if (type == "data_summary") {
    tibble::tibble(
      `Rows`       = x$n,
      `Proportion` = x$observed_prop,
      `Conf Low`   = x$htest$conf.int[1],
      `Conf High`  = x$htest$conf.int[2],
      `Std Error`  = sqrt(x$observed_prop * (1 - x$observed_prop) / x$n)
    )
  } else if (type == "data") {
    # Return the original data so that the data-level charts (Error Bar Plot,
    # Data Distribution) can map to the target column. The chart templates
    # reference the original column name (___TARGET_COLUMN_NAME___), so the
    # raw data frame must contain that column. The exact-test CI is still
    # available via type = "model" (used by the Summary table).
    x$data
  } else {
    # Deliberately an error, not a fallback (tam#38607). This used to be a catch-all `else`
    # returning x$data, so a caller asking for a type this method does not implement was
    # handed the model's RAW INPUT with no way to tell. That exact shape shipped in
    # tidy.cor_exploratory and rendered a whole input data frame as an analytics report's
    # summary table. Guarded by test_tidy_type_dispatch.R.
    stop(paste0("Unsupported tidy type for a one-sample proportion test model: ", type))
  }
}

#' @export
glance.one_sample_prop_test_exploratory <- function(x) {
  if ("error" %in% class(x)) return(tibble::tibble(Note = x$message))
  broom:::glance.htest(x$htest)
}

#' One-sample t-test.
#'
#' Tests whether a sample mean differs from a hypothesized mean (mu).
#' @param df A data frame.
#' @param var A numeric column.
#' @param mu Hypothesized mean. Default 0.
#' @param alternative "two.sided", "greater", or "less".
#' @param sig.level Significance level. Default 0.05.
#' @param conf.level Confidence level. Defaults to 1 - sig.level.
#' @param ... Additional arguments (ignored).
#' @export
exp_one_sample_t_test <- function(df, var, mu = 0, alternative = "two.sided",
                                  sig.level = 0.05, conf.level = 1 - sig.level, ...) {
  var_col <- col_name(substitute(var))
  grouped_cols <- grouped_by(df)

  t_test_each <- function(df) {
    tryCatch({
      vec <- df[[var_col]]
      # A character or logical column that bypasses the UI's numeric-only
      # gate (e.g. an upstream column re-typed after this step was
      # configured) previously passed silently: mean()/sd() on character
      # data return NA with only a base-R warning (no visible error), and
      # on logical data silently coerce TRUE/FALSE to 1/0 and compute a
      # meaningless-but-plausible-looking mean. tam#38168.
      if (!is.numeric(vec)) {
        stop("The selected column must be numeric.")
      }
      # is.finite() excludes NA, NaN, Inf, and -Inf in one pass -- Inf
      # previously survived this filter and silently propagated to
      # Mean=Inf / every other stat NaN, while the Result column still
      # printed a confident "Not statistically significant." tam#38168.
      vec <- vec[is.finite(vec)]
      n <- length(vec)
      if (n < 2) stop("There are not enough valid (non-NA) values in the selected column.")

      res <- t.test(vec, mu = mu, alternative = alternative, conf.level = conf.level)

      observed_mean <- mean(vec)
      sample_sd     <- sd(vec)
      stderr        <- sample_sd / sqrt(n)
      cohens_d      <- if (!is.na(sample_sd) && sample_sd > 0) (observed_mean - mu) / sample_sd else NA_real_
      power <- tryCatch(
        (pwr::pwr.t.test(n = n, d = cohens_d, sig.level = sig.level,
                         type = "one.sample", alternative = alternative))$power,
        error = function(e) NA_real_)

      model <- list(htest = res, mu = mu, n = n, observed_mean = observed_mean,
                    sample_sd = sample_sd, stderr = stderr, cohens_d = cohens_d,
                    power = power, var_col = var_col, alternative = alternative,
                    sig.level = sig.level, conf_level = conf.level)
      class(model) <- c("one_sample_t_test_exploratory", class(model))
      model$data <- df
      model
    }, error = function(e) {
      if (length(grouped_cols) > 0) { class(e) <- c("one_sample_t_test_exploratory", class(e)); e }
      else stop(e)
    })
  }
  do_on_each_group(df, t_test_each, name = "model", with_unnest = FALSE)
}

#' @export
tidy.one_sample_t_test_exploratory <- function(x, type = "model", conf_level = 0.95) {
  if ("error" %in% class(x)) return(tibble::tibble(Note = x$message))
  if (type == "model") {
    diff <- x$observed_mean - x$mu
    direction <- switch(x$alternative,
      "two.sided" = "Different from benchmark",
      "greater"   = "Greater than benchmark",
      "less"      = "Less than benchmark")
    result_label <- if (!is.na(x$htest$p.value) && x$htest$p.value < x$sig.level)
      "Statistically significant." else "Not statistically significant."
    tibble::tibble(
      `Number of Rows`    = x$n,
      `Mean`              = x$observed_mean,
      `Std Deviation`     = x$sample_sd,
      `Std Error`         = x$stderr,
      `Hypothesized Mean` = x$mu,
      `Difference`        = diff,
      `t Value`           = unname(x$htest$statistic),
      `DF`                = unname(x$htest$parameter),
      `P Value`           = x$htest$p.value,
      `Conf Low`          = x$htest$conf.int[1],
      `Conf High`         = x$htest$conf.int[2],
      `Diff Conf Low`     = x$htest$conf.int[1] - x$mu,
      `Diff Conf High`    = x$htest$conf.int[2] - x$mu,
      `Cohen's d`         = x$cohens_d,
      `Power`             = x$power,
      `Test Direction`    = direction,
      `Result`            = result_label
    )
  } else if (type == "data_summary") {
    conf_threshold <- 1 - (1 - conf_level) / 2
    vec <- x$data[[x$var_col]]
    # Keep this summary consistent with the model, which excludes Inf and
    # -Inf along with NA/NaN before fitting.
    vec <- vec[is.finite(vec)]
    n <- length(vec)
    mean_val <- mean(vec)
    sd_val <- sd(vec)
    se_val <- sd_val / sqrt(n)
    tibble::tibble(
      `Rows`              = n,
      `Mean`              = mean_val,
      `Conf Low`          = mean_val - se_val * qt(p = conf_threshold, df = n - 1),
      `Conf High`         = mean_val + se_val * qt(p = conf_threshold, df = n - 1),
      `Std Error of Mean` = se_val,
      `Std Deviation`     = sd_val,
      `Minimum`           = min(vec),
      `Maximum`           = max(vec)
    )
  } else if (type == "prob_dist") {
    generate_ttest_density_data(t = unname(x$htest$statistic), p.value = x$htest$p.value,
                                df = unname(x$htest$parameter), sig_level = x$sig.level,
                                alternative = x$alternative)
  } else if (type == "prob_dist_mean") {
    # Data for the probability distribution (line) chart on the MEAN scale. This is the
    # sampling distribution of the sample mean under H0, i.e. the t-value distribution
    # relocated/rescaled onto the mean axis via mean = mu0 + t * stderr. We reuse the
    # t-value generator and remap its x column so the shading semantics (critical region,
    # sig.level based) stay identical to the t-value tab. The marked statistic point lands
    # at mu0 + t*stderr = observed_mean, and the curve peaks at the hypothesized mean.
    # Capture mu/stderr into locals before mutate: the model object is also named x, which
    # would collide with the data-frame column x inside dplyr.
    mu_val <- x$mu
    se_val <- x$stderr
    if (is.na(se_val) || se_val <= 0) {
      tibble::tibble(x = numeric(0), y = numeric(0)) # degenerate input -> chart no-ops
    } else {
      generate_ttest_density_data(t = unname(x$htest$statistic), p.value = x$htest$p.value,
                                  df = unname(x$htest$parameter), sig_level = x$sig.level,
                                  alternative = x$alternative) %>%
        dplyr::mutate(x = mu_val + x * se_val)
    }
  } else if (type == "data") {
    x$data
  } else {
    # Deliberately an error, not a fallback (tam#38607). This used to be a catch-all `else`
    # returning x$data, so a caller asking for a type this method does not implement was
    # handed the model's RAW INPUT with no way to tell. That exact shape shipped in
    # tidy.cor_exploratory and rendered a whole input data frame as an analytics report's
    # summary table. Guarded by test_tidy_type_dispatch.R.
    stop(paste0("Unsupported tidy type for a one-sample t-test model: ", type))
  }
}

#' @export
glance.one_sample_t_test_exploratory <- function(x) {
  if ("error" %in% class(x)) return(tibble::tibble(Note = x$message))
  broom:::glance.htest(x$htest)
}
