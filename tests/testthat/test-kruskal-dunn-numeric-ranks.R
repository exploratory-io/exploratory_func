test_that("Dunn pairwise comparisons use numeric ranks", {
  data <- tibble::tibble(group = rep(c("A", "B", "C"), each = 10), value = 1:30)
  # The three groups have mean ranks 5.5, 15.5 and 25.5, with no ties.
  z <- c(-10, -20, -10) / sqrt(30 * 31 / 12 * (1 / 10 + 1 / 10))
  p <- stats::pnorm(-abs(z))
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
