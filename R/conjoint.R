# Choice-based Conjoint Analysis for the Analytics View (tam#25321).
#
# exp_conjoint() fits one aggregate conditional logit per Repeat By group. The desktop reads each
# report section through tidy_rowwise(model, type = "...").
#
# The design matrix is built here instead of by a formula, for two reasons:
#   - user column names never reach a formula, so any column name works;
#   - a no-choice row must be 0 in every attribute column, which no factor level gives under
#     effects coding.

CONJOINT_MIN_SEGMENT_CHOICE_SETS <- 100
CONJOINT_NO_CHOICE_LABEL <- "No Choice"
CONJOINT_PER_UNIT_LABEL <- "Per 1 Unit"

#' Choice-based Conjoint Analysis with an aggregate conditional logit model.
#'
#' Each row is one alternative shown to one respondent in one choice task. A choice set is a
#' respondent and task combination. Rows with a missing value are removed first. Then only the
#' choice sets that have 2 or more rows and exactly 1 chosen row are used.
#'
#' @param df Data frame in long format.
#' @param ... Attribute columns.
#' @param respondent Respondent ID column.
#' @param task Choice task ID column.
#' @param alternative Alternative ID column.
#' @param choice Column that tells whether the alternative was chosen.
#' @param choice_value Value of the choice column that means "chosen". A logical choice column
#'   uses TRUE unless this is FALSE or 0.
#' @param attribute_settings Named list keyed by attribute column. Each element is a list of
#'   \code{use} (FALSE removes the attribute), \code{type} ("numeric" or "categorical"),
#'   \code{coding} ("dummy" or "effects"), and \code{baseline} (a level).
#' @param price Price column. It is added to the attributes if it is not in \code{...}.
#' @param weight Optional respondent weight column.
#' @param cluster_se Whether to use standard errors clustered by respondent.
#' @param no_choice_value Value of the alternative column that means "none of these".
#' @param min_choice_sets Respondents with fewer valid choice sets than this are excluded.
#' @param products Optional data frame or list of columns to simulate: \code{product} and one
#'   column per attribute.
#' @param sim_include_no_choice Whether the simulation includes the no-choice alternative.
#' @param conf_level Confidence level.
#' @param seed Not used. The estimation has no random step.
#' @export
exp_conjoint <- function(df, ...,
                         respondent,
                         task,
                         alternative,
                         choice,
                         choice_value = "1",
                         attribute_settings = NULL,
                         price = NULL,
                         weight = NULL,
                         cluster_se = TRUE,
                         no_choice_value = NULL,
                         min_choice_sets = 1,
                         products = NULL,
                         sim_include_no_choice = FALSE,
                         conf_level = 0.95,
                         seed = 1) {
  pick <- function(quo) {
    if (rlang::quo_is_missing(quo)) return(NULL)
    col <- unname(tidyselect::vars_select(names(df), !!quo))
    if (length(col) == 0) NULL else col[[1]]
  }
  roles <- list(
    respondent = pick(rlang::enquo(respondent)),
    task = pick(rlang::enquo(task)),
    alternative = pick(rlang::enquo(alternative)),
    choice = pick(rlang::enquo(choice)),
    weight = pick(rlang::enquo(weight))
  )
  if (is.null(roles$respondent)) stop("Respondent ID column is required.")
  if (is.null(roles$task)) stop("Choice Task ID column is required.")
  if (is.null(roles$alternative)) stop("Alternative ID column is required.")
  if (is.null(roles$choice)) stop("Choice column is required.")

  price_col <- pick(rlang::enquo(price))
  is_used <- function(col) !isFALSE(as.logical(attribute_settings[[col]]$use))
  attribute_cols <- unname(tidyselect::vars_select(names(df), !!!rlang::quos(...)))
  attribute_cols <- Filter(is_used, union(attribute_cols, price_col))
  if (length(attribute_cols) == 0) stop("At least 1 attribute column is required.")
  if (!is.null(price_col) && !price_col %in% attribute_cols) price_col <- NULL

  grouped_cols <- grouped_by(df)
  if (any(c(attribute_cols, unlist(roles)) %in% grouped_cols)) {
    stop("Repeat-By column cannot be used as a variable column.")
  }
  if (any(attribute_cols %in% unlist(roles))) {
    stop("An attribute column must be different from the respondent, task, alternative, choice, and weight columns.")
  }
  no_choice_value <- conjoint_blank_to_null(no_choice_value)
  if (isTRUE(sim_include_no_choice) && length(products) > 0 && is.null(no_choice_value)) {
    stop("Including No Choice in the simulation requires a No Choice alternative value.")
  }

  settings <- lapply(stats::setNames(attribute_cols, attribute_cols), function(col) {
    given <- attribute_settings[[col]]
    default_type <- if (is.numeric(df[[col]])) "numeric" else "categorical"
    type <- match.arg(tolower(c(conjoint_blank_to_null(given$type), default_type)[[1]]), c("numeric", "categorical"))
    # Coding has no meaning for a numeric attribute, so whatever the settings table holds there is ignored.
    coding <- if (type == "numeric") "dummy" else tolower(c(conjoint_blank_to_null(given$coding), "dummy")[[1]])
    list(name = col,
         type = type,
         coding = match.arg(coding, c("dummy", "effects")),
         baseline = conjoint_blank_to_null(given$baseline))
  })

  each_func <- function(group_df) {
    tryCatch({
      conjoint_fit_group(dplyr::ungroup(group_df), settings, roles,
                         price_col = price_col, choice_value = choice_value, cluster_se = cluster_se,
                         no_choice_value = no_choice_value, min_choice_sets = min_choice_sets,
                         products = products, sim_include_no_choice = isTRUE(sim_include_no_choice),
                         conf_level = conf_level, is_segment = length(grouped_cols) > 0)
    }, error = function(e) {
      if (length(grouped_cols) == 0) stop(e)
      # One segment that cannot be estimated must not remove the other segments from the report.
      list(error = conditionMessage(e))
    })
  }
  ret <- do_on_each_group(df, each_func, name = "model", with_unnest = FALSE)

  model_col <- names(ret)[[ncol(ret)]]
  models <- ret[[model_col]]
  failed <- vapply(models, function(m) !is.null(m$error), logical(1))
  if (length(models) > 0 && all(failed)) stop(models[[1]]$error)
  if (any(failed)) {
    empty_tables <- lapply(models[[which(!failed)[[1]]]]$tables, function(table) table[0, ])
    models[failed] <- lapply(models[failed], function(m) {
      m$tables <- empty_tables
      m$tables$warnings <- tibble::tibble(Message = paste0("This segment could not be analyzed. ", m$error))
      structure(m, class = c("conjoint_exploratory", "list"))
    })
    ret[[model_col]] <- models
  }
  ret
}

#' Return one report table of a Conjoint Analysis model.
#' @param x Model created by exp_conjoint().
#' @param type One of "data_check", "warnings", "attributes", "importance", "partworths", "price", "wtp",
#'   "simulation", "coefficients", "summary". A table with no content has 0 rows.
#' @export
tidy.conjoint_exploratory <- function(x, type = "summary", ...) {
  if (!type %in% names(x$tables)) {
    stop(paste0("Unknown Conjoint Analysis table type: ", type))
  }
  x$tables[[type]]
}

conjoint_blank_to_null <- function(x) {
  if (length(x) == 0 || is.na(x[[1]]) || identical(as.character(x[[1]]), "")) NULL else x[[1]]
}

# as.character() writes 100000 as "1e+05", which is not the price level the user sees.
conjoint_label <- function(x) {
  if (!is.numeric(x)) return(as.character(x))
  label <- formatC(as.numeric(x), format = "fg", digits = 15, width = 1)
  label[!is.finite(x)] <- NA_character_
  label
}

conjoint_to_number <- function(x) {
  x <- suppressWarnings(as.numeric(as.character(x)))
  x[!is.finite(x)] <- NA_real_
  x
}

# Settings arrive as text ("1", "TRUE", "980"). Write them the way conjoint_label() writes the column.
conjoint_label_like <- function(value, column) {
  if (is.numeric(column)) return(conjoint_label(conjoint_to_number(value)))
  if (is.logical(column)) {
    value <- as.character(value)
    parsed <- as.logical(value)
    return(as.character(ifelse(is.na(parsed), as.logical(conjoint_to_number(value)), parsed)))
  }
  as.character(value)
}

conjoint_levels <- function(x) {
  if (is.factor(x)) return(levels(x)[levels(x) %in% as.character(x)])
  # Sort before labeling, so that numbers are in numeric order. "radix" gives the same order on every OS.
  conjoint_label(sort(unique(x), method = "radix"))
}

# The desktop sorts the part-worth table by Attribute and Level, so 1 list of levels has to fit every attribute.
# Take a level only when no attribute has another level before it. When 2 attributes disagree, the first one wins.
conjoint_level_order <- function(levels_by_attribute) {
  ordered <- character()
  remaining <- Filter(length, levels_by_attribute)
  while (length(remaining) > 0) {
    first <- vapply(remaining, function(levels) levels[[1]], character(1))
    later <- unlist(lapply(remaining, function(levels) levels[-1]))
    ready <- setdiff(first, later)
    level <- if (length(ready) > 0) ready[[1]] else first[[1]]
    ordered <- c(ordered, level)
    remaining <- Filter(length, lapply(remaining, setdiff, level))
  }
  ordered
}

# Complete one attribute's settings with what the used rows tell. `contrast` has one row per level and
# one column per coefficient, so both codings go through the same matrix.
conjoint_define_attribute <- function(setting, values) {
  if (setting$type == "numeric") {
    setting$range <- range(conjoint_to_number(values))
    setting$varies <- diff(setting$range) > 0
    setting$terms <- NA_character_
    return(setting)
  }
  setting$levels <- conjoint_levels(values)
  setting$varies <- length(setting$levels) > 1
  chosen <- if (is.null(setting$baseline)) NULL else conjoint_label_like(setting$baseline, values)
  setting$baseline_missing <- !is.null(chosen) && !chosen %in% setting$levels
  setting$baseline <- if (is.null(chosen) || setting$baseline_missing) setting$levels[[1]] else chosen
  is_baseline <- setting$levels == setting$baseline
  setting$terms <- setting$levels[!is_baseline]
  setting$contrast <- diag(length(setting$levels))[, !is_baseline, drop = FALSE]
  if (setting$coding == "effects") setting$contrast[is_baseline, ] <- -1
  setting
}

# Design columns of one attribute. A value the model does not know gives a row of NA.
conjoint_encode <- function(attribute, values, column) {
  if (attribute$type == "numeric") return(matrix(conjoint_to_number(values), ncol = 1))
  attribute$contrast[match(conjoint_label_like(values, column), attribute$levels), , drop = FALSE]
}

# Estimate and standard error of each row of `design`. NA when it needs a coefficient that could not be estimated.
conjoint_linear <- function(design, beta, vcov) {
  estimable <- !is.na(beta)
  used <- design[, estimable, drop = FALSE]
  estimate <- as.numeric(used %*% beta[estimable])
  std_error <- sqrt(pmax(rowSums((used %*% vcov[estimable, estimable, drop = FALSE]) * used), 0))
  unknown <- rowSums(design[, !estimable, drop = FALSE] != 0) > 0 | is.na(estimate)
  estimate[unknown] <- NA_real_
  std_error[unknown] <- NA_real_
  list(estimate = estimate, std_error = std_error)
}

# Remove unusable rows and choice sets.
conjoint_prepare_rows <- function(df, settings, roles, choice_value, no_choice_value, min_choice_sets) {
  messages <- character()
  alternative <- conjoint_label(df[[roles$alternative]])
  no_choice <- if (is.null(no_choice_value)) {
    rep(FALSE, nrow(df))
  } else {
    alternative %in% conjoint_label_like(no_choice_value, df[[roles$alternative]])
  }
  choice <- df[[roles$choice]]
  chosen_label <- if (is.logical(choice)) {
    label <- conjoint_label_like(choice_value, choice)
    if (is.na(label)) "TRUE" else label
  } else {
    conjoint_label_like(choice_value, choice)
  }
  chosen <- !is.na(choice) & conjoint_label(choice) %in% chosen_label

  has_id <- !is.na(df[[roles$respondent]]) & !is.na(df[[roles$task]])
  missing <- !has_id
  for (setting in settings) {
    values <- df[[setting$name]]
    empty <- is.na(values)
    if (setting$type == "numeric") {
      number <- conjoint_to_number(values)
      if (any(is.na(number) & !empty & !no_choice & !(values %in% c(Inf, -Inf, "")))) {
        stop(paste0("Attribute \"", setting$name, "\" has values that are not numbers. Set its type to Categorical."))
      }
      empty <- is.na(number)
    }
    missing <- missing | (empty & !no_choice)
  }
  weight <- rep(1, nrow(df))
  if (!is.null(roles$weight)) {
    weight <- conjoint_to_number(df[[roles$weight]])
    if (any(weight < 0, na.rm = TRUE)) stop("Weight column must not have negative values.")
    missing <- missing | is.na(weight)
  }

  # pasting the 2 IDs could give 2 choice sets the same ID.
  ids <- data.frame(respondent = df[[roles$respondent]], task = df[[roles$task]])
  set <- dplyr::group_indices(dplyr::group_by(ids, respondent, task))
  n_sets <- max(set, 0)
  count_by_set <- function(rows) tabulate(set[rows], n_sets)

  shown <- count_by_set(has_id)
  picked <- count_by_set(has_id & chosen)
  rows_left <- count_by_set(!missing)
  picked_left <- count_by_set(!missing & chosen)
  weight_by_set <- rep(NA_real_, n_sets)
  weight_by_set[set[!missing & chosen]] <- weight[!missing & chosen]

  multiple <- picked_left > 1
  none <- shown > 0 & picked == 0
  too_few <- shown > 0 & !multiple & !none & rows_left < 2
  lost_choice <- shown > 0 & !multiple & !none & !too_few & picked_left == 0
  valid <- rows_left >= 2 & picked_left == 1
  zero_weight <- valid & weight_by_set %in% 0
  valid <- valid & !zero_weight

  if (sum(missing) > 0) {
    messages <- c(messages, paste0(sum(missing), " rows have missing values and were excluded."))
  }
  if (any(multiple)) {
    messages <- c(messages, "Some choice tasks have multiple selected alternatives. In choice-based conjoint, only 1 alternative is normally selected in each choice task. These choice tasks were excluded.")
  }
  if (any(none)) {
    messages <- c(messages, "Some choice tasks have no selected alternative. These choice tasks were excluded.")
  }
  if (any(too_few)) {
    messages <- c(messages, "Some choice tasks have fewer than 2 alternatives. These choice tasks were excluded.")
  }
  if (any(lost_choice)) {
    messages <- c(messages, "In some choice tasks, the selected alternative has missing values. These choice tasks were excluded.")
  }
  if (any(zero_weight)) {
    messages <- c(messages, "Some choice tasks have a weight of 0. These choice tasks were excluded.")
  }

  first_row <- match(seq_len(n_sets), set)
  set_respondent <- match(ids$respondent, unique(ids$respondent))[first_row]
  if (any(valid)) {
    enough <- tabulate(set_respondent[valid], max(set_respondent))[set_respondent] >= min_choice_sets
    n_removed <- length(unique(set_respondent[valid & !enough]))
    if (n_removed > 0) {
      messages <- c(messages, paste0(n_removed, " respondents have fewer choice tasks than the minimum and were excluded."))
    }
    valid <- valid & enough
  }
  if (!any(valid)) {
    stop("There is no valid choice task. Each choice task needs 2 or more alternatives and exactly 1 selected alternative.")
  }

  keep <- !missing & valid[set]
  if (any(weight[keep] != weight_by_set[set[keep]])) {
    messages <- c(messages, "The weight is not the same within some choice tasks. The weight of the selected alternative was used.")
  }
  list(
    data = df[keep, , drop = FALSE],
    set = set[keep],
    respondent = ids$respondent[keep],
    chosen = as.integer(chosen[keep]),
    no_choice = no_choice[keep],
    weight = weight_by_set[set[keep]],
    messages = messages,
    data_check = tibble::tibble(
      Metric = c("Respondents", "Choice Sets", "Alternatives", "Average Alternatives per Choice Set",
                 "Choice Sets with a Selection (%)", "Rows with Missing Values", "Excluded Choice Sets"),
      Value = as.numeric(c(length(unique(ids$respondent[has_id])), sum(shown > 0), sum(has_id),
                           sum(has_id) / sum(shown > 0), 100 * sum(picked > 0) / sum(shown > 0),
                           sum(missing), sum(shown > 0) - sum(valid)))
    )
  )
}

# Every choice set has exactly 1 chosen row, so the Breslow partial likelihood is the exact conditional
# likelihood. This is what survival::clogit() does inside, but clogit() cannot find strata() unless the
# survival package is attached.
conjoint_estimate <- function(design, rows, cluster_se) {
  messages <- character()
  converged <- TRUE
  strata <- survival::strata
  chosen <- rows$chosen
  set <- rows$set
  respondent <- match(rows$respondent, unique(rows$respondent))
  weight <- rows$weight
  time <- rep(1, length(chosen))
  formula <- survival::Surv(time, chosen) ~ design + strata(set)

  # With 1 respondent, the clustered variance is 0 for every coefficient.
  robust <- isTRUE(cluster_se) && max(respondent) > 1
  if (isTRUE(cluster_se) && !robust) {
    messages <- c(messages, "Standard errors are not adjusted by respondent because there is only 1 respondent.")
  }
  fit <- withCallingHandlers({
    if (robust) {
      survival::coxph(formula, weights = weight, cluster = respondent, robust = TRUE, ties = "breslow")
    } else {
      survival::coxph(formula, weights = weight, robust = FALSE, ties = "breslow")
    }
  }, warning = function(w) {
    # The likelihood is concave, so an infinite coefficient is the usual reason for both warnings.
    if (grepl("infinite|did not converge", conditionMessage(w))) {
      converged <<- FALSE
      messages <<- c(messages, "The model did not converge. Some attribute values may almost completely determine the choice (complete separation), so the coefficients may be extremely large and unreliable.")
      invokeRestart("muffleWarning")
    }
  })
  beta <- unname(stats::coef(fit))
  if (anyNA(beta)) {
    messages <- c(messages, "Some effects could not be estimated because the attributes are not independent of each other. They are shown as blank.")
  }

  # coxph() also puts the weight inside the denominator, which shifts its log likelihood by a constant.
  is_estimated <- !is.na(beta)
  utility <- as.numeric(design[, is_estimated, drop = FALSE] %*% beta[is_estimated])
  is_chosen <- chosen == 1
  relative <- exp(utility - utility[is_chosen][match(set, set[is_chosen])])
  set_weight <- weight[is_chosen][order(set[is_chosen])]
  log_likelihood <- -sum(set_weight * log(rowsum(relative, set)[, 1]))
  null_log_likelihood <- -sum(set_weight * log(rowsum(rep(1, length(set)), set)[, 1]))
  vcov <- unname(as.matrix(stats::vcov(fit)))
  # The variance of an infinite coefficient is an artifact of the iteration at which the fit stopped.
  if (!converged) vcov[] <- NA_real_
  list(beta = beta, vcov = vcov, converged = converged, log_likelihood = log_likelihood,
       null_log_likelihood = null_log_likelihood, messages = unique(messages))
}

conjoint_fit_group <- function(df, settings, roles, price_col, choice_value, cluster_se, no_choice_value,
                               min_choice_sets, products, sim_include_no_choice, conf_level, is_segment) {
  rows <- conjoint_prepare_rows(df, settings, roles, choice_value, no_choice_value, min_choice_sets)
  messages <- rows$messages
  first_in_set <- match(rows$set, rows$set)
  varies_in_set <- function(x) any(x != x[first_in_set, , drop = FALSE])

  # Levels and ranges come from the product rows only. The 0 of a no-choice row is not a price.
  is_product <- !rows$no_choice
  if (!any(is_product)) stop("All alternatives are No Choice. Check the No Choice alternative value.")
  attributes <- list()
  blocks <- list()
  for (setting in settings) {
    values <- rows$data[[setting$name]]
    attribute <- conjoint_define_attribute(setting, values[is_product])
    if (isTRUE(attribute$baseline_missing)) {
      messages <- c(messages, paste0("The baseline level of attribute \"", setting$name, "\" is not in the data. \"",
                                     attribute$baseline, "\" was used instead."))
    }
    if (attribute$varies) {
      block <- conjoint_encode(attribute, values, values)
      block[rows$no_choice, ] <- 0
    }
    if (!attribute$varies || !varies_in_set(block)) {
      messages <- c(messages, paste0("Attribute \"", setting$name, "\" does not vary between alternatives, so its effect on the choice cannot be estimated."))
      next
    }
    attributes[[setting$name]] <- attribute
    blocks[[setting$name]] <- block
  }
  if (length(attributes) == 0) {
    stop(paste0("No attribute varies between alternatives, so the model cannot be estimated. Attribute: ",
                paste0("\"", names(settings), "\"", collapse = ", ")))
  }

  has_no_choice <- any(rows$no_choice)
  if (!is.null(no_choice_value) && !has_no_choice) {
    messages <- c(messages, "The No Choice alternative is not in the data, so its utility was not estimated.")
  }
  design <- do.call(cbind, c(unname(blocks), if (has_no_choice) list(matrix(as.numeric(rows$no_choice), ncol = 1))))
  fit <- conjoint_estimate(design, rows, cluster_se)
  messages <- c(messages, fit$messages)

  # The design column numbers that belong to each attribute.
  widths <- vapply(blocks, ncol, integer(1))
  column_index <- split(seq_len(sum(widths)), rep(seq_along(widths), widths))
  names(column_index) <- names(widths)
  # Utility contributed by each row of `block`, which has the columns of one attribute.
  attribute_utility <- function(name, block) {
    full <- matrix(0, nrow(block), ncol(design))
    full[, column_index[[name]]] <- block
    conjoint_linear(full, fit$beta, fit$vcov)
  }
  z_critical <- stats::qnorm(1 - (1 - conf_level) / 2)

  terms <- lapply(attributes, function(attribute) {
    tibble::tibble(
      Term = if (attribute$type == "numeric") attribute$name else paste0(attribute$name, ": ", attribute$terms),
      Attribute = attribute$name,
      Level = attribute$terms
    )
  })
  if (has_no_choice) {
    terms <- c(terms, list(tibble::tibble(Term = CONJOINT_NO_CHOICE_LABEL, Attribute = CONJOINT_NO_CHOICE_LABEL,
                                          Level = NA_character_)))
  }
  std_error <- ifelse(is.na(fit$beta), NA_real_, sqrt(diag(fit$vcov)))
  coefficients <- dplyr::bind_rows(terms)
  coefficients[["Coefficient"]] <- fit$beta
  coefficients[["Std Error"]] <- std_error
  coefficients[["z Value"]] <- fit$beta / std_error
  coefficients[["P Value"]] <- 2 * stats::pnorm(-abs(fit$beta / std_error))
  coefficients[["Conf Low"]] <- fit$beta - z_critical * std_error
  coefficients[["Conf High"]] <- fit$beta + z_critical * std_error

  # Attribute and Level are factors, because the desktop sorts text columns alphabetically.
  attribute_factor <- function(x) factor(x, levels = names(attributes))
  categorical <- Filter(function(attribute) attribute$type == "categorical", attributes)
  partworths <- lapply(categorical, function(attribute) {
    utility <- attribute_utility(attribute$name, attribute$contrast)
    tibble::tibble(
      Attribute = attribute$name,
      Level = attribute$levels,
      Utility = utility$estimate,
      `Conf Low` = utility$estimate - z_critical * utility$std_error,
      `Conf High` = utility$estimate + z_critical * utility$std_error
    )
  })
  utility_range <- vapply(attributes, function(attribute) {
    if (attribute$type == "numeric") {
      abs(fit$beta[column_index[[attribute$name]]]) * diff(attribute$range)
    } else {
      diff(range(partworths[[attribute$name]]$Utility))
    }
  }, numeric(1))
  importance <- tibble::tibble(
    Attribute = names(attributes),
    `Utility Range` = unname(utility_range),
    Importance = unname(100 * utility_range / sum(utility_range, na.rm = TRUE))
  )
  importance <- importance[order(-importance$Importance), ]
  importance$Attribute <- factor(importance$Attribute, levels = importance$Attribute)

  partworths <- dplyr::bind_rows(c(list(tibble::tibble(
    Attribute = character(), Level = character(), Utility = numeric(),
    `Conf Low` = numeric(), `Conf High` = numeric())), unname(partworths)))
  partworths$Attribute <- attribute_factor(partworths$Attribute)
  partworths$Level <- factor(partworths$Level,
                             levels = conjoint_level_order(lapply(unname(categorical), function(attribute) attribute$levels)))

  has_price <- !is.null(price_col) && isTRUE(attributes[[price_col]]$type == "numeric")
  price_index <- if (has_price) column_index[[price_col]] else NA_integer_
  price_coefficient <- fit$beta[price_index]
  has_price <- has_price && !is.na(price_coefficient)
  price_step <- if (has_price) {
    steps <- 10^(0:15)
    max(1, steps[steps <= diff(attributes[[price_col]]$range) / 5])
  } else {
    NA_real_
  }
  price <- tibble::tibble(
    `Price Coefficient` = price_coefficient,
    `Price Step` = price_step,
    `Utility Change` = price_coefficient * price_step,
    `Std Error` = std_error[price_index],
    `Conf Low` = coefficients[["Conf Low"]][price_index],
    `Conf High` = coefficients[["Conf High"]][price_index],
    `P Value` = coefficients[["P Value"]][price_index]
  )
  if (!has_price) price <- price[0, ]
  # The sign says nothing when the coefficients are not reliable.
  if (has_price && fit$converged && price_coefficient > 0) {
    messages <- c(messages, "The price coefficient is positive, which means that higher prices are chosen more often. The willingness to pay is not shown because it would not be meaningful.")
  } else if (has_price && fit$converged && price_coefficient == 0) {
    messages <- c(messages, "The price coefficient is 0, which means that the price does not influence the choice. The willingness to pay is not shown because it cannot be calculated.")
  }

  wtp <- lapply(attributes[setdiff(names(attributes), price_col)], function(attribute) {
    if (attribute$type == "numeric") {
      utility <- fit$beta[column_index[[attribute$name]]]
      return(tibble::tibble(Attribute = attribute$name, Level = CONJOINT_PER_UNIT_LABEL, Utility = utility,
                            WTP = utility / -price_coefficient))
    }
    utility <- attribute_utility(attribute$name, attribute$contrast)$estimate
    from_baseline <- utility - utility[attribute$levels == attribute$baseline]
    tibble::tibble(Attribute = attribute$name, Level = attribute$levels, Utility = utility,
                   WTP = from_baseline / -price_coefficient)
  })
  wtp <- dplyr::bind_rows(c(list(tibble::tibble(
    Attribute = character(), Level = character(), Utility = numeric(), WTP = numeric())), unname(wtp)))
  wtp$Attribute <- attribute_factor(wtp$Attribute)
  wtp$Level <- factor(wtp$Level, levels = unique(wtp$Level))
  if (!has_price || price_coefficient >= 0) wtp <- wtp[0, ]

  simulation <- conjoint_simulate(products, settings, attributes, rows$data, column_index, fit,
                                  no_choice_utility = if (has_no_choice) fit$beta[[ncol(design)]] else NULL,
                                  include_no_choice = sim_include_no_choice)
  if (fit$converged) {
    messages <- c(messages, simulation$messages)
  } else {
    # Everything below is computed from the coefficients, which are not reliable. The coefficients and the fit statistics stay
    # as diagnostics.
    importance <- importance[0, ]
    partworths <- partworths[0, ]
    price <- price[0, ]
    wtp <- wtp[0, ]
    simulation$table <- simulation$table[0, ]
  }

  n_sets <- length(unique(rows$set))
  if (is_segment && n_sets < CONJOINT_MIN_SEGMENT_CHOICE_SETS) {
    messages <- c(messages, "This segment has a small number of choice tasks, so the estimates may be unstable.")
  }
  summary <- tibble::tibble(
    `Number of Rows` = nrow(rows$data),
    `Number of Choice Sets` = n_sets,
    `Log Likelihood` = fit$log_likelihood,
    AIC = 2 * sum(!is.na(fit$beta)) - 2 * fit$log_likelihood,
    `McFadden R Squared` = 1 - fit$log_likelihood / fit$null_log_likelihood
  )

  attribute_table <- dplyr::bind_rows(lapply(unname(attributes), function(attribute) {
    is_categorical <- attribute$type == "categorical"
    tibble::tibble(Attribute = attribute$name, Type = attribute$type,
                   Coding = if (is_categorical) attribute$coding else NA_character_,
                   Baseline = if (is_categorical) attribute$baseline else NA_character_)
  }))

  structure(list(
    attributes = attributes,
    beta = fit$beta,
    vcov = fit$vcov,
    tables = list(data_check = rows$data_check, warnings = tibble::tibble(Message = messages),
                  attributes = attribute_table, importance = importance, partworths = partworths, price = price, wtp = wtp,
                  simulation = simulation$table, coefficients = coefficients, summary = summary)
  ), class = c("conjoint_exploratory", "list"))
}

# Choice probability of each plan when all the plans are offered together.
conjoint_simulate <- function(products, settings, attributes, data, column_index, fit,
                              no_choice_utility, include_no_choice) {
  messages <- character()
  products <- as.list(products)
  # An attribute can also be called "product". The first one is the plan name.
  name_at <- match("product", names(products))
  plan_names <- if (is.na(name_at)) NULL else as.character(products[[name_at]])
  if (!is.na(name_at)) products <- products[-name_at]
  n_plans <- max(length(plan_names), lengths(products), 0)
  if (is.null(plan_names)) plan_names <- sprintf("Plan %d", seq_len(n_plans))

  utility <- rep(0, n_plans)
  shown <- list()
  for (setting in settings) {
    column <- data[[setting$name]]
    values <- products[[setting$name]]
    if (length(values) == 0) values <- rep(NA, n_plans)
    values <- if (is.factor(values)) as.character(values) else unlist(values)
    if (length(values) != n_plans || length(plan_names) != n_plans) {
      stop("Each column of the simulation products must have the same number of values.")
    }
    if (setting$type == "numeric") {
      shown[[setting$name]] <- conjoint_to_number(values)
    } else {
      label <- conjoint_label_like(values, column)
      shown[[setting$name]] <- dplyr::coalesce(label, as.character(values))
    }
    attribute <- attributes[[setting$name]]
    if (is.null(attribute)) next
    block <- conjoint_encode(attribute, values, column)
    index <- column_index[[setting$name]]
    utility <- utility + conjoint_linear(block, fit$beta[index], fit$vcov[index, index, drop = FALSE])$estimate
    if (anyNA(block)) {
      messages <- c(messages, paste0("The simulation could not be calculated because some plans have a value of attribute \"",
                                     setting$name, "\" that is not in the data."))
    }
  }

  if (include_no_choice && n_plans > 0) {
    if (is.null(no_choice_utility)) {
      messages <- c(messages, "The simulation does not include No Choice because its utility was not estimated.")
    } else {
      plan_names <- c(plan_names, CONJOINT_NO_CHOICE_LABEL)
      utility <- c(utility, no_choice_utility)
      shown <- lapply(shown, function(x) c(x, NA))
    }
  }
  # Subtract the maximum first, so that exp() cannot overflow.
  odds <- if (n_plans > 0) exp(utility - max(utility)) else numeric()
  columns <- c(list(factor(plan_names, levels = unique(plan_names))), unname(shown),
               list(utility, 100 * odds / sum(odds)))
  # An attribute can have the same name as a result column. Only the attribute is renamed.
  result_names <- c("Product", "Utility", "Choice Probability")
  attribute_names <- make.unique(c(result_names, names(shown)), sep = "_")[-(1:3)]
  names(columns) <- c("Product", attribute_names, "Utility", "Choice Probability")
  list(table = tibble::as_tibble(columns), messages = messages)
}
