test_that("Dunn pairwise comparisons use numeric ranks", {
  data <- tibble::tibble(group = rep(c("A", "B", "C"), each = 10), value = 1:30)
  # The three groups have mean ranks 5.5, 15.5 and 25.5, with no ties.
  z <- c(-10, -20, -10) / sqrt(30 * 31 / 12 * (1 / 10 + 1 / 10))
  p <- 2 * stats::pnorm(-abs(z))
  expected_p <- list(
    none = p,
    bonferroni = stats::p.adjust(p, method = "bonferroni"),
    # The table reports the Holm step multipliers in ascending P-value order.
    holm = p * c(2, 3, 1)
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
