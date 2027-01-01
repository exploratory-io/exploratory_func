test_that("removing emoji preserves plain keycap characters in text", {
  input <- c("12-3", "電話 03-1234-5678 😀", "#1 *重要*", "満足度5👍",
             "0123456789#*", "", NA_character_)
  expected <- c("12-3", "電話 03-1234-5678 ", "#1 *重要*", "満足度5",
                "0123456789#*", "", NA_character_)

  data <- tibble::tibble(`航空 会社 #1 *メモ*` = input)
  result <- dplyr::mutate(
    data,
    `航空 会社 #1 *メモ*` = exploratory::str_remove_emoji(`航空 会社 #1 *メモ*`)
  )
  expect_identical(result[[1]], expected)
})

test_that("removing emoji consumes keycaps and preserves positional behavior", {
  expect_identical(
    exploratory::str_remove_emoji(c("A1️⃣B", "A#⃣B", "A*️⃣B")),
    rep("AB", 3)
  )
  input <- c("1️⃣#5*❤️", "5👍", "👍5", "👨‍👩‍👧", "👍🏽", "🇯🇵", "©")
  expect_identical(
    exploratory::str_remove_emoji(input, position = "start"),
    c("#5*❤️", "5👍", "5", "", "", "", "")
  )
  expect_identical(
    exploratory::str_remove_emoji(input, position = "end"),
    c("1️⃣#5*", "5", "👍5", "", "", "", "")
  )
})

test_that("tweet cleanup respects the numeric and punctuation token options", {
  tokenize <- function(remove_numbers) {
    tokens <- exploratory:::tokenize_with_postprocess(
      "5 # * 👍 1️⃣ hello",
      remove_punct = FALSE, remove_numbers = remove_numbers,
      tokenize_tweets = TRUE, remove_url = FALSE, remove_twitter = FALSE
    )
    as.list(tokens)[[1]]
  }
  expect_identical(tokenize(FALSE), c("5", "#", "*", "hello"))
  expect_identical(tokenize(TRUE), c("#", "*", "hello"))
})
