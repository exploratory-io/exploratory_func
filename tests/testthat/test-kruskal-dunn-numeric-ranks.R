test_that("Dunn pairwise comparisons use numeric ranks", {
  data <- tibble::tibble(group = rep(c("A", "B", "C"), each = 10), value = 1:30)
  # The three groups have mean ranks 5.5, 15.5 and 25.5, with no ties.
  z <- c(-10, -20, -10) / sqrt(30 * 31 / 12 * (1 / 10 + 1 / 10))
  p <- 2 * stats::pnorm(-abs(z))
  expected_p <- list(
    none = p,
    bonferroni = stats::p.adjust(p, method = "bonferroni"),
    holm = p * c(2, 3, 2) # The largest P value must not be smaller than the 2nd one.
  )

  for (method in names(expected_p)) {
    fit <- exp_kruskal(data, value, group, pairs_adjust = method)
    pairs <- tidy_rowwise(fit, model, type = "pairs")
    expect_identical(pairs$`Group 1`, c("A", "A", "B"))
    expect_identical(pairs$`Group 2`, c("B", "C", "C"))
    expect_equal(pairs$`Z Value`, z)
    expect_equal(pairs$`P Value`, expected_p[[method]])
  }
})

test_that("Dunn comparisons retain the pair order and range labels for a factor", {
  labels <- c("-14 - -5", "-4 - 5", "6 - 15")
  data <- tibble::tibble(
    group = factor(rep(labels, each = 10), levels = rev(labels)),
    value = -14:15
  )
  fit <- exp_kruskal(data, value, group)
  pairs <- tidy_rowwise(fit, model, type = "pairs")

  expect_identical(pairs$`Group 1`, labels[c(1, 1, 2)])
  expect_identical(pairs$`Group 2`, labels[c(2, 3, 3)])
  expect_equal(pairs$`Z Value`, c(-10, -20, -10) / sqrt(30 * 31 / 12 * (1 / 10 + 1 / 10)))
})

test_that("Dunn pairwise comparisons report two-sided P values", {
  # Dunn's Z with tie correction.
  r <- rank(PlantGrowth$weight)
  n <- length(r)
  ties <- table(PlantGrowth$weight)
  sigma2 <- n * (n + 1) / 12 - sum(ties^3 - ties) / (12 * (n - 1))
  means <- c(tapply(r, PlantGrowth$group, mean))
  z <- unname(means[c("ctrl", "ctrl", "trt1")] - means[c("trt1", "trt2", "trt2")]) / sqrt(sigma2 * 2 / 10)
  p <- 2 * stats::pnorm(-abs(z))
  expect_equal(p, c(0.2637, 0.0912, 0.0050), tolerance = 1e-3)
  expected_p <- list(none = p, bonferroni = pmin(1, p * 3), sidak = 1 - (1 - p)^3)

  for (method in names(expected_p)) {
    fit <- exp_kruskal(PlantGrowth, weight, group, pairs_adjust = method)
    pairs <- tidy_rowwise(fit, model, type = "pairs")
    expect_equal(colnames(pairs), c("Group 1", "Group 2", "Z Value", "P Value", "Method"))
    expect_equal(pairs$`Group 1`, c("ctrl", "ctrl", "trt1"))
    expect_equal(pairs$`Group 2`, c("trt1", "trt2", "trt2"))
    expect_equal(pairs$`Z Value`, z)
    expect_equal(pairs$`P Value`, expected_p[[method]])
  }

  # A model saved by a previous version has P and P.adjusted instead. It should not cause an error.
  saved <- fit
  names(saved$model[[1]]$dunn.test) <- sub("^altP", "P", names(saved$model[[1]]$dunn.test))
  expect_equal(tidy_rowwise(saved, model, type = "pairs"), pairs)
})

test_that("Dunn pairwise comparisons support Holm and Hochberg with any number of groups (tam#42375)", {
  # Step-down (Holm) and step-up (Hochberg) procedures by definition.
  holm <- function(p) {
    o <- order(p)
    adjusted <- p
    adjusted[o] <- pmin(1, cummax(p[o] * rev(seq_along(p))))
    adjusted
  }
  hochberg <- function(p) {
    o <- order(p, decreasing = TRUE)
    adjusted <- p
    adjusted[o] <- pmin(1, cummin(p[o] * seq_along(p)))
    adjusted
  }
  get_pairs <- function(data, method) {
    exp_kruskal(data, value, group, pairs_adjust = method) %>% tidy_rowwise(model, type = "pairs")
  }
  even <- tibble::tibble(group = rep(c("A", "B", "C"), each = 10), value = 1:30)
  cars <- tibble::tibble(group = as.character(mtcars$carb), value = mtcars$mpg) # 6 groups.
  for (data in list(even[even$group != "C", ], even, cars)) {
    none <- get_pairs(data, "none")
    for (method in c("holm", "hochberg")) {
      pairs <- get_pairs(data, method)
      expect_equal(pairs[c("Group 1", "Group 2", "Z Value")], none[c("Group 1", "Group 2", "Z Value")])
      expect_equal(pairs$`P Value`, get(method)(none$`P Value`))
    }
  }
  expect_equal(get_pairs(even, "holm")$Method[1], "Dunn's Test with Holm Correction")

  # With group_by, the adjustment is done within each group.
  repeated <- dplyr::bind_rows(two = even[even$group != "C", ], three = even, .id = "set") %>% dplyr::group_by(set)
  for (method in c("holm", "hochberg")) {
    pairs <- dplyr::ungroup(get_pairs(repeated, method))
    expect_equal(pairs$`P Value`[pairs$set == "two"], get_pairs(even[even$group != "C", ], method)$`P Value`)
    expect_equal(pairs$`P Value`[pairs$set == "three"], get_pairs(even, method)$`P Value`)
  }
})
