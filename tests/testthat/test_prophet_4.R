context("test prophet functions - Holiday Country Names, Repeat By")

set.seed(1)

test_that("do_prophet with holiday country", {
  ts <- seq.Date(as.Date("2010-01-01"), as.Date("2012-01-01"), by="day")
  raw_data <- data.frame(timestamp=ts, data=runif(length(ts)))
  ret <- raw_data %>%
    do_prophet(timestamp, data, 10, time_unit = "day", holiday_country_names=c("US","gb"))
  # verify the last date with forecasted_value
  expect_true("Christmas Day" %in% names(ret))
  # Test the Japanese holiday data we added.
  # JP was dropped from prophet's generated_holidays at some point; we patch it back in
  # by rebuilding sysdata from the GitHub version CSV (see tools/rebuild_prophet_sysdata.R).
  ret <- raw_data %>%
    do_prophet(timestamp, data, 10, time_unit = "day", holiday_country_names=c("US","JP"))
  expect_true("Greenery Day" %in% names(ret))
})

test_that("do_prophet with holiday_country_names given as a full country name (tam#41912)", {
  # Customer typed the full country name ("NORWAY") instead of its ISO code ("NO") into
  # the "Country for Holiday Data" property and got "Holidays in NORWAY are not currently
  # supported!". Norway's own holidays are supported by prophet, just under the code, so
  # a full country name (in any case) should now resolve to the right code and succeed.
  ts <- seq.Date(as.Date("2010-01-01"), as.Date("2012-01-01"), by="day")
  raw_data <- data.frame(timestamp=ts, data=runif(length(ts)))
  ret <- raw_data %>%
    do_prophet(timestamp, data, 10, time_unit = "day", holiday_country_names=c("NORWAY"))
  # Holiday names differ between prophet builds (Norway's May 17 is "Grunnlovsdag" in some,
  # "Constitution Day" in others), so look the name up by date in the installed data.
  holiday_on <- function(code, date) {
    rows <- generated_holidays$country %in% code & as.character(generated_holidays$ds) %in% date
    as.character(generated_holidays$holiday[rows])
  }
  norway_day <- holiday_on("NO", "2011-05-17")
  expect_length(norway_day, 1)
  expect_true(norway_day %in% names(ret))

  # Mixed case, and a second country given as a name alongside a code, together in one call.
  ret2 <- raw_data %>%
    do_prophet(timestamp, data, 10, time_unit = "day", holiday_country_names=c("Norway", "US"))
  expect_true(norway_day %in% names(ret2))
  # July 4 is a US holiday only. "Christmas Day" alone could come from Norway's data.
  us_day <- holiday_on("US", "2011-07-04")
  expect_length(us_day, 1)
  expect_true(us_day %in% names(ret2))
  expect_true("Christmas Day" %in% names(ret2))
})

test_that("normalize_holiday_country_names maps full names and codes to the supported code", {
  # Fixture standing in for prophet::generated_holidays$country, so this does not need
  # the real prophet package loaded.
  supported <- c("US", "GB", "NO", "JP")
  expect_equal(
    exploratory:::normalize_holiday_country_names(c("NORWAY", "Norway", "norway", "nor", "NO", "us", "gb"), supported),
    c("NO", "NO", "NO", "NO", "NO", "US", "GB")
  )
  # A value that does not map to any supported code is left unchanged, so the caller's
  # error still reports what the user actually typed.
  expect_equal(
    exploratory:::normalize_holiday_country_names(c("Not A Country"), supported),
    c("Not A Country")
  )
})

test_that("do_prophet with an unsupported holiday country names the valid forms in the error", {
  ts <- seq.Date(as.Date("2010-01-01"), as.Date("2012-01-01"), by="day")
  raw_data <- data.frame(timestamp=ts, data=runif(length(ts)))
  expect_error(
    raw_data %>% do_prophet(timestamp, data, 10, time_unit = "day", holiday_country_names=c("Not A Country")),
    "Enter a supported ISO country code.*or the country's English name"
  )
})

test_that("do_prophet with group_by", {
  ts <- seq.Date(as.Date("2010-01-01"), as.Date("2012-01-01"), by="day")
  raw_data_1 <- tibble::tibble(timestamp=ts, data=runif(length(ts)), grp='a')
  raw_data_2 <- tibble::tibble(timestamp=ts, data=runif(length(ts)), grp='b')
  raw_data <- raw_data_1 %>% bind_rows(raw_data_2) %>% group_by(grp)
  model_df <- raw_data %>%
    do_prophet(timestamp, data, 10, time_unit = "day", output="model")
  ret <- model_df %>% tidy_rowwise(model)
  expect_true("grp" %in% colnames(ret))
})
