# how to run this test:
# devtools::test(filter="conjoint")
context("Conjoint Analysis (tam#25321)")

testthat::skip_if_not_installed("survival")

STRESS_NAME <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~ 表"
PRICES <- c(980, 1180, 1480, 1780, 1980, 2480, 2980)
STORAGES <- c("100GB", "500GB", "1TB")
STORAGE_UTILITY <- c(`100GB` = 0, `500GB` = 0.6, `1TB` = 1)
TABLES <- c("data_check", "warnings", "attributes", "importance", "partworths", "price", "wtp", "simulation", "coefficients", "summary")

# The alternative with the largest utility + Gumbel noise is chosen, which is exactly the conditional logit model.
choose <- function(df) {
  df %>%
    dplyr::mutate(utility = utility - log(-log(runif(dplyr::n())))) %>%
    dplyr::group_by(id, task) %>%
    dplyr::mutate(choice = as.integer(utility == max(utility))) %>%
    dplyr::ungroup() %>%
    dplyr::select(-utility)
}

make_conjoint_data <- function(n_respondents = 300, n_tasks = 8, seed = 1, price_beta = -0.002) {
  set.seed(seed)
  expand.grid(alt = 1:3, task = seq_len(n_tasks), id = seq_len(n_respondents)) %>%
    dplyr::mutate(
      price = sample(PRICES, dplyr::n(), TRUE),
      storage = factor(sample(STORAGES, dplyr::n(), TRUE), levels = STORAGES),
      ai = sample(c("No", "Yes"), dplyr::n(), TRUE),
      utility = price_beta * price + STORAGE_UTILITY[as.character(storage)] + 0.8 * (ai == "Yes")
    ) %>%
    choose()
}

# 3 products plus a "none" row whose attributes are missing. Its planted utility is -2.
make_no_choice_data <- function(seed = 2) {
  products <- make_conjoint_data(seed = seed) %>%
    dplyr::mutate(alt = as.character(alt),
                  utility = -0.002 * price + STORAGE_UTILITY[as.character(storage)] + 0.8 * (ai == "Yes"))
  none <- products %>%
    dplyr::distinct(id, task) %>%
    dplyr::mutate(alt = "none", utility = -2)
  choose(dplyr::bind_rows(products, none))
}

fit_conjoint <- function(df, ...) {
  exp_conjoint(df, price, storage, ai, respondent = id, task = task, alternative = alt, choice = choice, price = price, ...)
}
report <- function(model_df, type) dplyr::ungroup(tidy_rowwise(model_df, model, type = type))
effects_settings <- function(...) list(storage = list(coding = "effects", ...), ai = list(coding = "effects"))
plans <- data.frame(product = c("Basic", "Pro", "Premium"), price = c(980, 1480, 1980),
                    storage = STORAGES, ai = c("No", "Yes", "Yes"))

test_that("exp_conjoint recovers planted coefficients and matches survival::clogit", {
  df <- make_conjoint_data()
  model_df <- fit_conjoint(df)
  coefficients <- report(model_df, "coefficients")
  expect_equal(coefficients$Term, c("price", "storage: 500GB", "storage: 1TB", "ai: Yes"))
  expect_equal(coefficients$Coefficient[[1]], -0.002, tolerance = 0.1)
  expect_true(all(abs(coefficients$Coefficient[-1] - c(0.6, 1, 0.8)) < 0.15))

  # clogit() finds strata() only when survival is attached.
  strata <- survival::strata
  cluster <- survival::cluster
  coxph <- survival::coxph
  Surv <- survival::Surv
  df$set <- paste(df$id, df$task)
  oracle <- survival::clogit(choice ~ price + storage + ai + strata(set) + cluster(id), data = df, method = "breslow")
  expect_equal(coefficients$Coefficient, unname(coef(oracle)), tolerance = 1e-6)
  expect_equal(coefficients[["Std Error"]], unname(sqrt(diag(vcov(oracle)))), tolerance = 1e-6)

  summary <- report(model_df, "summary")
  expect_equal(summary[["Number of Rows"]], 7200)
  expect_equal(summary[["Number of Choice Sets"]], 2400)
  expect_equal(summary[["Log Likelihood"]], oracle$loglik[[2]], tolerance = 1e-8)
  expect_equal(summary[["McFadden R Squared"]], 1 - oracle$loglik[[2]] / oracle$loglik[[1]], tolerance = 1e-8)
  expect_equal(summary$AIC, 2 * 4 - 2 * oracle$loglik[[2]], tolerance = 1e-8)

  not_clustered <- report(fit_conjoint(df, cluster_se = FALSE), "coefficients")
  oracle <- survival::clogit(choice ~ price + storage + ai + strata(set), data = df, method = "breslow")
  expect_equal(not_clustered[["Std Error"]], unname(sqrt(diag(vcov(oracle)))), tolerance = 1e-6)
})

test_that("data check, importance, part-worth, price and WTP tables follow from the coefficients", {
  model_df <- fit_conjoint(make_conjoint_data())
  beta <- report(model_df, "coefficients")$Coefficient

  data_check <- report(model_df, "data_check")
  expect_equal(data_check$Metric, c("Respondents", "Choice Sets", "Alternatives", "Average Alternatives per Choice Set",
                                    "Choice Sets with a Selection (%)", "Rows with Missing Values", "Excluded Choice Sets"))
  expect_equal(data_check$Value, c(300, 2400, 7200, 3, 100, 0, 0))
  expect_equal(nrow(report(model_df, "warnings")), 0)

  importance <- report(model_df, "importance")
  ranges <- c(price = abs(beta[[1]]) * 2000, storage = max(0, beta[2:3]) - min(0, beta[2:3]), ai = abs(beta[[4]]))
  expect_equal(as.character(importance$Attribute), names(sort(ranges, decreasing = TRUE)))
  expect_equal(importance[["Utility Range"]], unname(sort(ranges, decreasing = TRUE)))
  expect_equal(sum(importance$Importance), 100)

  partworths <- report(model_df, "partworths")
  expect_equal(as.character(partworths$Level), c("100GB", "500GB", "1TB", "No", "Yes"))
  expect_equal(partworths$Utility, c(0, beta[2:3], 0, beta[[4]]))
  expect_true(all(partworths[["Conf Low"]] <= partworths$Utility & partworths$Utility <= partworths[["Conf High"]]))

  price <- report(model_df, "price")
  expect_equal(price[["Price Coefficient"]], beta[[1]])
  expect_equal(price[["Price Step"]], 100) # The price range is 2000, and 100 is the largest step <= 400.
  expect_equal(price[["Utility Change"]], beta[[1]] * 100)

  wtp <- report(model_df, "wtp")
  expect_equal(as.character(wtp$Attribute), c("storage", "storage", "storage", "ai", "ai"))
  expect_equal(wtp$WTP, c(0, beta[2:3], 0, beta[[4]]) / -beta[[1]])
})

test_that("dummy and effects coding describe the same model", {
  for (with_no_choice in c(FALSE, TRUE)) {
    df <- if (with_no_choice) make_no_choice_data() else make_conjoint_data()
    fit <- function(settings) {
      fit_conjoint(df, attribute_settings = settings, products = plans, sim_include_no_choice = with_no_choice,
                   no_choice_value = if (with_no_choice) "none")
    }
    dummy <- fit(NULL)
    effects <- fit(effects_settings())
    expect_equal(report(effects, "summary"), report(dummy, "summary"), tolerance = 1e-6)
    expect_equal(report(effects, "importance"), report(dummy, "importance"), tolerance = 1e-6)
    expect_equal(report(effects, "wtp")$WTP, report(dummy, "wtp")$WTP, tolerance = 1e-6)
    expect_equal(report(effects, "simulation")[["Choice Probability"]],
                 report(dummy, "simulation")[["Choice Probability"]], tolerance = 1e-6)
    sums <- tapply(report(effects, "partworths")$Utility, report(effects, "partworths")$Attribute, sum)
    expect_equal(as.numeric(sums[c("storage", "ai")]), c(0, 0), tolerance = 1e-8)
  }
})

test_that("effects coding gives every level, including the baseline, a standard error", {
  df <- make_conjoint_data()
  first <- report(fit_conjoint(df, attribute_settings = effects_settings(baseline = "100GB")), "partworths")
  last <- report(fit_conjoint(df, attribute_settings = effects_settings(baseline = "1TB")), "partworths")
  expect_equal(first, last, tolerance = 1e-6)
  expect_true(all(first[["Conf High"]] > first[["Conf Low"]]))
})

test_that("the baseline setting changes the reference level", {
  model_df <- fit_conjoint(make_conjoint_data(), attribute_settings = list(storage = list(baseline = "1TB")))
  storage <- report(model_df, "partworths")[1:3, ]
  expect_equal(as.character(storage$Level), STORAGES)
  expect_equal(storage$Utility[[3]], 0)
  expect_true(all(storage$Utility[1:2] < 0))

  unknown <- fit_conjoint(make_conjoint_data(), attribute_settings = list(storage = list(baseline = "9TB")))
  expect_match(report(unknown, "warnings")$Message, "baseline level of attribute \"storage\"", fixed = TRUE)
  expect_equal(report(unknown, "partworths")$Utility[[1]], 0)
})

test_that("sorting by Level keeps the order of every attribute when 2 attributes share a level name", {
  df <- make_conjoint_data(60) %>%
    dplyr::mutate(ai = ifelse(ai == "Yes", "Unlimited", "100GB"),
                  storage = factor(dplyr::recode(as.character(storage), `100GB` = "50GB", `500GB` = "100GB"), levels = c("50GB", "100GB", "1TB")),
                  plan = factor(ifelse(alt == 1, "Free", "50GB"), levels = c("Free", "50GB")))
  partworths <- report(fit_conjoint(df, attribute_settings = list()), "partworths")
  with_plan <- exp_conjoint(df, storage, ai, plan, respondent = id, task = task, alternative = alt, choice = choice) %>% report("partworths")
  for (table in list(partworths, with_plan)) {
    expect_equal(dplyr::arrange(table, Attribute, Level), table)
  }
  expect_equal(as.character(with_plan$Level), c("50GB", "100GB", "1TB", "100GB", "Unlimited", "Free", "50GB"))
  # 2 attributes with opposite orders cannot both be kept. The first one is.
  expect_equal(conjoint_level_order(list(c("a", "b"), c("b", "a"))), c("a", "b"))
})

test_that("the no-choice alternative gets its own utility", {
  model_df <- fit_conjoint(make_no_choice_data(), no_choice_value = "none", products = plans, sim_include_no_choice = TRUE)
  coefficients <- report(model_df, "coefficients")
  expect_equal(tail(coefficients$Term, 1), "No Choice")
  expect_equal(tail(coefficients$Coefficient, 1), -2, tolerance = 0.15)
  expect_equal(coefficients$Coefficient[[1]], -0.002, tolerance = 0.1)
  expect_equal(nrow(report(model_df, "warnings")), 0) # The missing attributes of no-choice rows are not a problem.
  expect_equal(report(model_df, "price")[["Price Step"]], 100) # Not widened by the 0 of the no-choice rows.
  expect_false("No Choice" %in% report(model_df, "importance")$Attribute)

  simulation <- report(model_df, "simulation")
  expect_equal(as.character(simulation$Product), c("Basic", "Pro", "Premium", "No Choice"))
  expect_equal(simulation$Utility[[4]], tail(coefficients$Coefficient, 1))
  expect_true(is.na(simulation$price[[4]]))
  expect_equal(sum(simulation[["Choice Probability"]]), 100)

  # Attribute values recorded on the no-choice rows must not change the model.
  filled <- make_no_choice_data()
  is_none <- filled$alt == "none"
  filled$price[is_none] <- 99999
  filled$storage[is_none] <- "1TB"
  filled$ai[is_none] <- "Maybe"
  expect_equal(report(fit_conjoint(filled, no_choice_value = "none"), "coefficients"), coefficients)
})

test_that("invalid choice sets are excluded and reported", {
  df <- make_conjoint_data()
  clean <- dplyr::filter(df, !(id == 1 & task <= 4))
  broken <- df
  at <- function(t) which(broken$id == 1 & broken$task == t)
  broken$choice[at(1)] <- 0
  broken$choice[at(2)] <- 1
  broken$price[at(3)] <- ifelse(broken$choice[at(3)] == 1, NA, broken$price[at(3)])
  broken <- broken[-at(4)[broken$choice[at(4)] == 0], ] # Only the selected alternative is left.
  model_df <- fit_conjoint(broken)
  expect_equal(report(model_df, "coefficients"), report(fit_conjoint(clean), "coefficients"))
  messages <- report(model_df, "warnings")$Message
  expect_equal(length(messages), 5)
  for (text in c("1 rows have missing values", "multiple selected alternatives", "have no selected alternative",
                 "fewer than 2 alternatives", "the selected alternative has missing values")) {
    expect_equal(sum(grepl(text, messages, fixed = TRUE)), 1, info = text)
  }
  data_check <- tibble::deframe(report(model_df, "data_check"))
  expect_equal(data_check[["Excluded Choice Sets"]], 4)
  expect_equal(data_check[["Rows with Missing Values"]], 1)
  expect_equal(data_check[["Choice Sets with a Selection (%)"]], 100 * 2399 / 2400)

  df$choice <- 0
  expect_error(fit_conjoint(df), "There is no valid choice task")
})

test_that("a missing non-chosen row only removes that row", {
  df <- make_conjoint_data()
  row <- which(df$choice == 0)[[1]]
  missing <- df
  missing$ai[row] <- NA
  expect_equal(report(fit_conjoint(missing), "coefficients"), report(fit_conjoint(df[-row, ]), "coefficients"))
})

test_that("respondents under the minimum number of choice sets are excluded", {
  df <- make_conjoint_data() %>% dplyr::filter(id > 10 | task <= 2)
  model_df <- fit_conjoint(df, min_choice_sets = 3)
  expect_equal(report(model_df, "summary")[["Number of Choice Sets"]], 290 * 8)
  expect_match(report(model_df, "warnings")$Message, "10 respondents have fewer choice tasks", fixed = TRUE)
})

test_that("weights change the fit in the same way as repeating respondents", {
  df <- make_conjoint_data(100) %>% dplyr::mutate(w = ifelse(id <= 30, 3, 1))
  weighted <- fit_conjoint(df, weight = w)
  heavy <- dplyr::filter(df, id <= 30)
  repeated <- fit_conjoint(dplyr::bind_rows(df, dplyr::mutate(heavy, id = id + 1000), dplyr::mutate(heavy, id = id + 2000)))
  expect_equal(report(weighted, "coefficients")$Coefficient, report(repeated, "coefficients")$Coefficient, tolerance = 1e-6)
  expect_equal(report(weighted, "summary")[["Log Likelihood"]], report(repeated, "summary")[["Log Likelihood"]], tolerance = 1e-8)
  expect_equal(report(weighted, "summary")[["McFadden R Squared"]], report(repeated, "summary")[["McFadden R Squared"]], tolerance = 1e-8)
  expect_gt(max(abs(report(weighted, "coefficients")$Coefficient[-1] - report(fit_conjoint(df), "coefficients")$Coefficient[-1])), 0.01)
})

test_that("a categorical price has part-worths but no price sensitivity or WTP", {
  df <- make_conjoint_data() %>% dplyr::mutate(price = price * 100) # as.character(1e5) is "1e+05".
  df$price[df$price == 118000] <- 100000
  products <- transform(plans, price = c("98000", "100000", "298000"))
  model_df <- fit_conjoint(df, attribute_settings = list(price = list(type = "categorical", baseline = "100000")), products = products)
  expect_equal(nrow(report(model_df, "price")), 0)
  expect_equal(nrow(report(model_df, "wtp")), 0)
  prices <- dplyr::filter(report(model_df, "partworths"), Attribute == "price")
  expect_equal(as.character(prices$Level), c("98000", "100000", "148000", "178000", "198000", "248000", "298000"))
  expect_equal(prices$Utility[[2]], 0)
  expect_equal(sum(report(model_df, "simulation")[["Choice Probability"]]), 100)
})

test_that("a numeric attribute other than price gets a WTP per unit", {
  set.seed(5)
  df <- make_conjoint_data() %>%
    dplyr::mutate(size = sample(1:10, dplyr::n(), TRUE), utility = -0.002 * price + 0.2 * size) %>%
    choose()
  model_df <- exp_conjoint(df, price, size, respondent = id, task = task, alternative = alt, choice = choice, price = price)
  wtp <- report(model_df, "wtp")
  expect_equal(as.character(wtp$Level), "Per 1 Unit")
  expect_equal(wtp$WTP, 100, tolerance = 0.15)
  expect_equal(nrow(report(model_df, "partworths")), 0)
})

test_that("simulation probabilities are the softmax of plan utilities", {
  model_df <- fit_conjoint(make_conjoint_data(), products = plans)
  beta <- report(model_df, "coefficients")$Coefficient
  simulation <- report(model_df, "simulation")
  expect_equal(names(simulation), c("Product", "price", "storage", "ai", "Utility", "Choice Probability"))
  utility <- c(980 * beta[[1]], 1480 * beta[[1]] + beta[[2]] + beta[[4]], 1980 * beta[[1]] + beta[[3]] + beta[[4]])
  expect_equal(simulation$Utility, utility)
  expect_equal(simulation[["Choice Probability"]], 100 * exp(utility) / sum(exp(utility)))
  expect_equal(report(fit_conjoint(make_conjoint_data(), products = as.list(plans)), "simulation"), simulation)

  no_plan <- report(fit_conjoint(make_conjoint_data()), "simulation")
  expect_equal(nrow(no_plan), 0)
  expect_equal(lapply(no_plan, class), lapply(simulation, class))

  unknown <- fit_conjoint(make_conjoint_data(), products = transform(plans, storage = c("100GB", "500GB", "9TB")))
  expect_true(all(is.na(report(unknown, "simulation")[["Choice Probability"]])))
  expect_match(report(unknown, "warnings")$Message, "attribute \"storage\" that is not in the data", fixed = TRUE)
  expect_error(fit_conjoint(make_conjoint_data(), products = plans, sim_include_no_choice = TRUE), "No Choice alternative value")
})

test_that("warnings are raised for attributes that cannot be estimated, complete separation and a positive price", {
  df <- make_conjoint_data()
  constant <- dplyr::mutate(df, support = "Email", copy = ai)
  model_df <- exp_conjoint(constant, price, support, respondent = id, task = task, alternative = alt, choice = choice)
  expect_match(report(model_df, "warnings")$Message, "Attribute \"support\" does not vary", fixed = TRUE)
  expect_equal(as.character(report(model_df, "importance")$Attribute), "price")

  within_task <- df %>% dplyr::group_by(id, task) %>% dplyr::mutate(ai = dplyr::first(ai)) %>% dplyr::ungroup()
  expect_match(report(fit_conjoint(within_task), "warnings")$Message, "Attribute \"ai\" does not vary", fixed = TRUE)

  aliased <- exp_conjoint(constant, ai, copy, respondent = id, task = task, alternative = alt, choice = choice)
  expect_match(report(aliased, "warnings")$Message, "not independent", fixed = TRUE)
  expect_equal(sum(is.na(report(aliased, "coefficients")$Coefficient)), 1)

  separated <- df %>% dplyr::group_by(id, task) %>% dplyr::mutate(choice = as.integer(dplyr::row_number(price) == 1)) %>% dplyr::ungroup()
  separated <- fit_conjoint(separated, products = plans)
  expect_true(any(grepl("complete separation", report(separated, "warnings")$Message)))
  # The importance, the utilities and what follows from them are not results of a model that did not converge.
  converged <- fit_conjoint(df, products = plans)
  for (type in c("importance", "partworths", "price", "wtp", "simulation")) {
    expect_equal(nrow(report(separated, type)), 0, info = type)
    expect_gt(nrow(report(converged, type)), 0)
    expect_equal(names(report(separated, type)), names(report(converged, type)), info = type)
  }
  expect_equal(nrow(report(separated, "summary")), 1)
  expect_false(anyNA(report(separated, "coefficients")$Coefficient))
  expect_true(all(is.na(report(separated, "coefficients")[c("Std Error", "z Value", "P Value", "Conf Low", "Conf High")])))

  # The sign of an unreliable price coefficient is not a finding.
  highest_price <- df %>% dplyr::group_by(id, task) %>% dplyr::mutate(choice = as.integer(dplyr::row_number(-price) == 1)) %>% dplyr::ungroup()
  highest_price <- fit_conjoint(highest_price)
  expect_gt(report(highest_price, "coefficients")$Coefficient[1], 0)
  expect_match(report(highest_price, "warnings")$Message, "complete separation", fixed = TRUE)

  never_chosen <- dplyr::mutate(df, storage = as.character(storage))
  never_chosen$storage[which(df$choice == 0)[1:30]] <- "Never"
  expect_true(any(grepl("complete separation", report(fit_conjoint(never_chosen), "warnings")$Message)))

  positive <- fit_conjoint(make_conjoint_data(price_beta = 0.002))
  expect_match(report(positive, "warnings")$Message, "price coefficient is positive", fixed = TRUE)
  expect_match(report(positive, "warnings")$Message, "willingness to pay is not shown", fixed = TRUE)
  expect_equal(nrow(report(positive, "wtp")), 0)
  expect_equal(nrow(report(positive, "price")), 1)
})

test_that("with Repeat By, a segment that did not converge hides its own results only", {
  good <- dplyr::mutate(make_conjoint_data(), segment = "A")
  bad <- dplyr::mutate(good, segment = "B") %>% dplyr::group_by(id, task) %>%
    dplyr::mutate(choice = as.integer(dplyr::row_number(price) == 1)) %>% dplyr::ungroup()
  model_df <- fit_conjoint(dplyr::group_by(dplyr::bind_rows(good, bad), segment))
  for (type in c("importance", "partworths", "price", "wtp")) {
    expect_equal(unique(as.character(report(model_df, type)$segment)), "A", info = type)
  }
  expect_equal(as.character(report(model_df, "summary")$segment), c("A", "B"))
  expect_equal(unique(as.character(report(model_df, "coefficients")$segment)), c("A", "B"))
  expect_equal(as.character(report(model_df, "warnings")$segment), "B")
})

test_that("a price coefficient of 0 gives no WTP and says why", {
  # Both prices are chosen equally often.
  df <- expand.grid(alt = 1:2, task = 1:4, id = 1:20) %>%
    dplyr::mutate(price = alt * 100, choice = as.integer((task %% 2 == 0) == (alt == 1)))
  model_df <- exp_conjoint(df, price, respondent = id, task = task, alternative = alt, choice = choice, price = price)
  expect_equal(report(model_df, "price")[["Price Coefficient"]], 0)
  expect_equal(nrow(report(model_df, "wtp")), 0)
  expect_match(report(model_df, "warnings")$Message, "price coefficient is 0", fixed = TRUE)
})

test_that("the error names every attribute when none of them varies", {
  df <- dplyr::mutate(make_conjoint_data(20), support = "Email", plan = "Free")
  fit <- function(...) exp_conjoint(df, ..., respondent = id, task = task, alternative = alt, choice = choice)
  expect_error(fit(support), "No attribute varies between alternatives, so the model cannot be estimated. Attribute: \"support\"", fixed = TRUE)
  expect_error(fit(support, plan), "Attribute: \"support\", \"plan\"", fixed = TRUE)
})

test_that("the attributes table gives the type, coding and baseline that were used", {
  df <- dplyr::mutate(make_conjoint_data(60), support = "Email")
  model_df <- exp_conjoint(df, price, storage, ai, support, respondent = id, task = task, alternative = alt, choice = choice, price = price,
                           attribute_settings = list(storage = list(coding = "effects", baseline = "9TB"), ai = list(baseline = "Yes")))
  expect_equal(report(model_df, "attributes"), tibble::tibble(
    Attribute = c("price", "storage", "ai"), Type = c("numeric", "categorical", "categorical"),
    Coding = c(NA, "effects", "dummy"), Baseline = c(NA, "100GB", "Yes")))
})

test_that("Repeat By fits each segment, and a segment that cannot be fitted does not stop the others", {
  df <- dplyr::bind_rows(
    make_conjoint_data(100, seed = 11) %>% dplyr::mutate(segment = "B"),
    make_conjoint_data(10, seed = 12) %>% dplyr::mutate(segment = "C"),
    make_conjoint_data(5, seed = 13) %>% dplyr::mutate(segment = "A", choice = 0)
  )
  model_df <- fit_conjoint(dplyr::group_by(df, segment), products = plans)
  single <- fit_conjoint(dplyr::filter(df, segment == "B"), products = plans)
  for (type in setdiff(TABLES, "warnings")) {
    table <- tidy_rowwise(model_df, model, type = type)
    expect_equal(dplyr::group_vars(table), "segment")
    expect_equal(unique(table$segment), c("B", "C"), info = type)
    expect_equal(as.data.frame(report(model_df, type) %>% dplyr::filter(segment == "B") %>% dplyr::select(-segment)),
                 as.data.frame(report(single, type)), info = type)
  }
  messages <- report(model_df, "warnings")
  expect_equal(messages$segment, c("A", "C"))
  expect_match(messages$Message[[1]], "This segment could not be analyzed. There is no valid choice task", fixed = TRUE)
  expect_match(messages$Message[[2]], "small number of choice tasks", fixed = TRUE)
  expect_error(fit_conjoint(dplyr::group_by(dplyr::filter(df, segment == "A"), segment)), "no valid choice task")
})

test_that("any column can have a complex name", {
  df <- make_conjoint_data(60)
  plain <- fit_conjoint(df, products = plans, weight = NULL)
  roles <- c("id", "task", "alt", "choice", "price", "storage", "ai", "segment")
  stress <- stats::setNames(paste0(STRESS_NAME, roles), roles)
  renamed <- dplyr::mutate(df, segment = "x")
  names(renamed) <- unname(stress[names(renamed)])
  products <- stats::setNames(as.list(plans), c("product", stress[["price"]], stress[["storage"]], stress[["ai"]]))
  settings <- stats::setNames(list(list(type = "categorical", coding = "dummy", baseline = "100GB")), stress[["storage"]])
  model_df <- eval(rlang::expr(exp_conjoint(
    dplyr::group_by(renamed, !!rlang::sym(stress[["segment"]])),
    !!rlang::sym(stress[["price"]]), !!rlang::sym(stress[["storage"]]), !!rlang::sym(stress[["ai"]]),
    respondent = !!rlang::sym(stress[["id"]]), task = !!rlang::sym(stress[["task"]]),
    alternative = !!rlang::sym(stress[["alt"]]), choice = !!rlang::sym(stress[["choice"]]),
    price = !!rlang::sym(stress[["price"]]), attribute_settings = settings, products = products)))
  expect_equal(report(model_df, "coefficients")$Coefficient, report(plain, "coefficients")$Coefficient)
  expect_equal(as.character(report(model_df, "importance")$Attribute),
               unname(stress[as.character(report(plain, "importance")$Attribute)]))
  expect_equal(names(report(model_df, "simulation"))[3:5], unname(stress[c("price", "storage", "ai")]))
  expect_equal(report(model_df, "simulation")[["Choice Probability"]], report(plain, "simulation")[["Choice Probability"]])
  for (type in TABLES) expect_error(tidy_rowwise(model_df, model, type = type), NA)
})

test_that("choice values of other types work and column names can be strings", {
  df <- make_conjoint_data(60)
  expected <- report(fit_conjoint(df), "coefficients")
  expect_equal(report(fit_conjoint(dplyr::mutate(df, choice = choice == 1)), "coefficients"), expected)
  expect_equal(report(fit_conjoint(dplyr::mutate(df, choice = ifelse(choice == 1, "はい", "いいえ")), choice_value = "はい"), "coefficients"), expected)
  by_string <- exp_conjoint(df, "price", "storage", "ai", respondent = "id", task = "task", alternative = "alt", choice = "choice", price = "price")
  expect_equal(report(by_string, "coefficients"), expected)
  # The price column is an attribute even when it is not in the attribute columns.
  by_price <- exp_conjoint(df, storage, ai, respondent = id, task = task, alternative = alt, choice = choice, price = price)
  expect_equal(report(by_price, "price"), report(fit_conjoint(df), "price"))
})

test_that("missing settings and unknown table types give clear errors", {
  df <- make_conjoint_data(30)
  expect_error(exp_conjoint(df, ai, task = task, alternative = alt, choice = choice), "Respondent ID column is required")
  expect_error(exp_conjoint(df, respondent = id, task = task, alternative = alt, choice = choice), "At least 1 attribute")
  expect_error(exp_conjoint(df, id, respondent = id, task = task, alternative = alt, choice = choice), "must be different")
  expect_error(fit_conjoint(dplyr::group_by(df, ai)), "Repeat-By column")
  expect_error(fit_conjoint(df, attribute_settings = list(ai = list(type = "numeric"))), "values that are not numbers")
  expect_error(tidy_rowwise(fit_conjoint(df), model, type = "nothing"))
  expect_error(fit_conjoint(df, attribute_settings = list(price = list(type = "numeric", coding = "-"))), NA)
  without_ai <- fit_conjoint(df, attribute_settings = list(ai = list(use = FALSE)))
  expect_false("ai" %in% report(without_ai, "importance")$Attribute)
})
