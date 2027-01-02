context("test system functions")
test_that("test clean_data_frame",{
  # create df with dupicated columns names and data frame type column
  df <- data.frame(a = 1:5, a = 2:6)
  colnames(df)<-c("a", "a")
  df$b <- data.frame(c = 3:7, d = 4:8)
  result <- clean_data_frame(df)
  # data frame column should be flattened out and the result data frame should have 4 columns.
  expect_equal(length(colnames(result)), 4)
  colnames(result)
  expect_equal(colnames(result), c("a", "a.1", "b.c", "b.d"))

  df2 <- data.frame(a = 1:5)
  colnames(df2)<-c("country \\ year")
  result2 <- clean_data_frame(df2)
  expect_equal(colnames(result2), c("country  year"))

  # Stripping newlines from names can create duplicates; clean_data_frame should dedupe.
  df4 <- data.frame(
    `ABCDE` = 1:3,
    x = 4:6,
    check.names = FALSE
  )
  colnames(df4)[2] <- paste0("ABC", "\r\n", "DE")
  result4 <- clean_data_frame(df4)
  expect_equal(ncol(result4), 2)
  expect_equal(colnames(result4), c("ABCDE", "ABCDE_1"))

  df5 <- data.frame(
    `和歌山下津` = 1:3,
    x = 4:6,
    check.names = FALSE
  )
  colnames(df5)[2] <- paste0("和歌山", "\r\n", "下津")
  result5 <- clean_data_frame(df5)
  expect_equal(ncol(result5), 2)
  expect_equal(colnames(result5), c("和歌山下津", "和歌山下津_1"))

  # Make sure clean_data_frame drops row names.
  # Use mtcars for the test because it has row names.
  df3a <- mtcars
  df3a <- clean_data_frame(df3a)
  df3b <- mtcars
  row.names(df3b) <- NULL
  # Compare the row names between data frames.
  # One data frame is processed by clean_data_frame.
  # The other one is processed manually.
  expect_equal(row.names(df3a), row.names(df3b))
})

test_that("test within_date_range", {
  library(lubridate)
  df <- data.frame(
    date = c(
      lubridate::today(), lubridate::today(),
      lubridate::today()-5, lubridate::today()-5,
      lubridate::today()-lubridate::weeks(3), lubridate::today()-lubridate::weeks(3),
      lubridate::today() %m-% months(2), lubridate::today() %m-% months(2),
      lubridate::today() %m-% months(11), lubridate::today() %m-% months(11)
    )
  )
  df_today <- df %>% dplyr::filter(exploratory::within_date_range(date, "today"))
  expect_equal(nrow(df_today), 2)
  df_7days <- df %>% dplyr::filter(exploratory::within_date_range(date, "last_7_days"))
  expect_equal(nrow(df_7days), 4)
  df_4weeks <- df %>% dplyr::filter(exploratory::within_date_range(date, "last_4_weeks"))
  expect_equal(nrow(df_4weeks), 6)
  df_3months <- df %>% dplyr::filter(exploratory::within_date_range(date, "last_3_months"))
  expect_equal(nrow(df_3months), 8)
  df_12months <- df %>% dplyr::filter(exploratory::within_date_range(date, "last_12_months"))
  expect_equal(nrow(df_12months), 10)
  df_all <- df %>% dplyr::filter(exploratory::within_date_range(date, "all"))
  expect_equal(nrow(df_all), 10)
  df_mtod <- data.frame(
    date = c(
      floor_date(lubridate::today(), unit = "month"),
      floor_date(lubridate::today(), unit = "month")
    )
  )
  df_mtod_res <- df_mtod %>% dplyr::filter(exploratory::within_date_range(date, "month_to_date"))
  expect_equal(nrow(df_mtod_res), 2)

  df_qtod <- data.frame(
    date = c(
      lubridate::today(),
      lubridate::today()
    )
  )
  df_qtod_res <- df_qtod %>% dplyr::filter(exploratory::within_date_range(date, "quarter_to_date"))
  expect_equal(nrow(df_qtod_res), 2)

  df_ytod <- data.frame(
    date = c(
      lubridate::today(),
      lubridate::today(),
      lubridate::today()
    )
  )
  df_ytod_res <- df_ytod %>% dplyr::filter(exploratory::within_date_range(date, "year_to_date"))
  expect_equal(nrow(df_ytod_res),3)
})

test_that("test clean_names", {
  df0 <- data.frame("a space name" = c(1,2,3), "b space name" = c(4,5,6))
  df1 <- df0 %>% dplyr::rename(`a space name` = "a.space.name", `b space name` = "b.space.name")
  df2 <- exploratory::clean_names(df1, case = "remove_space")
  expect_equal(colnames(df2), c("aspacename", "bspacename"))
  df3 <- exploratory::clean_names(df1)
  expect_equal(colnames(df3), c("a_space_name", "b_space_name"))
  df4 <- exploratory::clean_names(df1, case ="parsed")
  expect_equal(colnames(df4), c("a_space_name", "b_space_name"))
  df5 <- exploratory::clean_names(df1, case ="snake")
  expect_equal(colnames(df5), c("a_space_name", "b_space_name"))
  df6 <- exploratory::clean_names(df1, case ="lower_camel")
  expect_equal(colnames(df6), c("aSpaceName", "bSpaceName"))
  df7 <- exploratory::clean_names(df1, case ="upper_camel")
  expect_equal(colnames(df7), c("ASpaceName", "BSpaceName"))
  df8 <- exploratory::clean_names(df1, case ="all_caps")
  expect_equal(colnames(df8), c("A_SPACE_NAME", "B_SPACE_NAME"))
  df9 <- exploratory::clean_names(df1, case ="lower_upper")
  expect_equal(colnames(df9), c("aSPACEname", "bSPACEname"))
  df10 <- exploratory::clean_names(df1, case ="upper_lower")
  expect_equal(colnames(df10), c("AspaceNAME", "BspaceNAME"))
  df11 <- exploratory::clean_names(df1, case ="old_janitor")
  expect_equal(colnames(df11), c("a_space_name", "b_space_name"))
  df12 <- df0 %>% dplyr::rename(` a space name ` = "a.space.name", ` b space name ` = "b.space.name")
  df13 <- exploratory::clean_names(df12, case ="trim_space")
  expect_equal(colnames(df13), c("a space name", "b space name"))


})

test_that("test parse_html_tables",{
  result <- parse_html_tables('https://download2.exploratory.io/test/table.html')
  expect_equal(length(result), 1)
})

test_that("test parse_html_tables with japanese euc-jp table",{
  result <- parse_html_tables('http://download.exploratory.io/test/table_eucjp.html', 'EUC-JP')
  expect_equal(length(result), 1)
})

test_that("test parse_html_tables with japanese shift_jis table",{
  result <- parse_html_tables('http://download.exploratory.io/test/table_sjis.html', 'SHIFT_JIS')
  expect_equal(length(result), 1)
})

if (FALSE) { # Disabled for now since this test is susceptible to webpage change and unstable.
  test_that("test scrape_html_table",{
    result <- scrape_html_table('https://www.cbinsights.com/research-unicorn-companies', 1, TRUE)
    expect_equal(ncol(result), 6)
    # may change if the web page is updated
    # seems it changes quite often, excluding this check.
    #expect_equal(nrow(result), 166)
  })
}


test_that("test scrape_html_table with japanese euc-jp table",{
  result <- scrape_html_table('http://download.exploratory.io/test/table_eucjp.html', 1, TRUE, 'EUC-JP')
  expect_equal(ncol(result), 2)
  expect_equal(nrow(result), 3)
})

test_that("test scrape_html_table with japanese shift_jis table",{
  result <- scrape_html_table('http://download.exploratory.io/test/table_sjis.html', 1, TRUE, 'SHIFT_JIS')
  expect_equal(ncol(result), 2)
  expect_equal(nrow(result), 3)
})


test_that("test statecode",{

  abbs <- c("NY", "CA", "IL", "DC", "DC")
  num_codes <- c("36", "06", "17", "11", "11")
  names <- c("New York","California","Illinois","District of Columbia","District of Columbia")
  dirty_names <- c("* New York","California[4]"," Illinois","* District of Columbia","* District of Columbia[3]")
  namesWithDifferentCases <- c("new york","califorNIA","ILLINOIS", "districtOf columbia","washington D.C.")
  divisions <- c("Middle Atlantic","Pacific", "East North Central", "South Atlantic", "South Atlantic")
  regions <- c("Northeast","West","North Central", "South", "South")

  expect_equal(names, statecode(abbs, "name"))
  expect_equal(divisions, statecode(abbs, "division"))
  expect_equal(regions, statecode(abbs, "region"))
  expect_equal(abbs, statecode(names, "alpha_code"))
  expect_equal(num_codes, statecode(names, "num_code"))
  # with different cases
  expect_equal(abbs, statecode(namesWithDifferentCases, "alpha_code"))
  # format test
  expect_equal(names, statecode(namesWithDifferentCases, "name"))
  # normalize test
  expect_equal(abbs, statecode(dirty_names, "alpha_code"))
})

test_that("test select_columns",{
  df <- data.frame(year=c(2014, 2015, 2016), sales=c(400, 500, 600), profit=c(200, 200, 300))
  # it selects only year and profit
  df1 <- df %>% exploratory::select_columns('year2', 'year1', 'year', 'profit', 'sales1')
  expect_equal(ncol(df1), 2)
  expect_equal(colnames(df1), c('year', 'profit'))

  df2 <- df %>% exploratory::select_columns('year')
  expect_true(is.data.frame(df2))
})

test_that("test select_columns with one column", {
  df <- structure(
    list(
      id = c("cus_AFEeV9EMHRXGeS", "cus_AA00SSatqya7uv", "cus_ARStNcs5xADH7a"),
      object = c("customer", "customer", "customer")
    ),
    .Names = c("id", "object"), class = "data.frame", row.names = c(443L, 609L, 131L)
  )

  col <- exploratory::select_columns(exploratory::clean_data_frame(df), "id") %>% colnames()
  expect_equal(col, "id")
})

test_that("test select_columns with exclude option",{
  df <- data.frame(year=c(2014, 2015, 2016), sales=c(400, 500, 600), profit=c(200, 200, 300))
  # It selects only sales. year and profit will be EXCLUDED
  df1 <- df %>% exploratory::select_columns('year2', 'year1', 'year', 'profit', 'sales1', exclude=TRUE)
  expect_equal(ncol(df1), 1)
  expect_equal(colnames(df1), c('sales'))
  expect_true(is.data.frame(df1))

})

test_that("countycode", {
  ret1 <- countycode(c("California", "CA"),c("San Francisco", "San Francisco"))
  expect_equal(ret1, c("06075", "06075"))
  ret2 <- countycode(c("MD", "MD", "MD"),c("Baltimore", "Baltimore City", "City of Baltimore"))
  expect_equal(ret2, c("24005", "24510", "24510"))
})
test_that("js_glue_transformer", {
  exploratory_env <- new.env()
  exploratory_env$.config <- new.env()

  exploratory_env$v <- c('a"',"b'","c")
  res <- exploratory:::glue_exploratory("@{ `v` }", .transformer=exploratory:::js_glue_transformer)
  expect_equal(as.character(res), '"a\\\"", "b\'", "c"') # default quote case.

  res <- exploratory:::glue_exploratory("@{`v`, quote=''}", .transformer=exploratory:::js_glue_transformer)
  expect_equal(as.character(res), "a\", b', c") # No quote case.

  exploratory_env$.config$v <- new.env()
  exploratory_env$.config$v$quote <- "" # Made the default no quote.
  res <- exploratory:::glue_exploratory("@{`v`}", .transformer=exploratory:::js_glue_transformer)
  expect_equal(as.character(res), "a\", b', c") # No quote result

  rm("v", envir=exploratory_env$.config) # clear config.

  exploratory_env$v <- c(T,F,NA)
  res <- exploratory:::glue_exploratory("@{v}", .transformer=exploratory:::js_glue_transformer)
  expect_equal(as.character(res), "true, false, null")

  # Empty vector case.
  exploratory_env$v <- as.character(c())
  res <- exploratory:::glue_exploratory("@{v}", .transformer=exploratory:::js_glue_transformer)
  expect_equal(as.character(res), "")

  exploratory_env$v <- 1
  exploratory_env$w <- 2
  exploratory_env$x <- 1000000
  res <- exploratory:::glue_exploratory("{a: {x: @{v}}, b:@{w}, c:@{x}}", .transformer=exploratory:::js_glue_transformer)
  expect_equal(as.character(res), "{a: {x: 1}, b:2, c:1000000}")

  exploratory_env$stock_symbols <- c("AAPL", "GOOG")
  res <- exploratory:::glue_exploratory("{stock:{$in:[@{stock_symbols}]}}", .transformer=exploratory:::js_glue_transformer)
  expect_equal(as.character(res), "{stock:{$in:[\"AAPL\", \"GOOG\"]}}")

  exploratory_env$stock_symbols <- c()
  res <- exploratory:::glue_exploratory("{stock:{$in:[@{stock_symbols}]}}", .transformer=exploratory:::js_glue_transformer)
  expect_equal(as.character(res), "{stock:{$in:[]}}", "message")

  exploratory_env$number_range <- c(-10, 20)
  res <- exploratory:::glue_exploratory("{salary:{$gte:@{number_range[1]}, $lt:@{number_range[2]}}}", .transformer=exploratory:::js_glue_transformer)
  expect_equal(as.character(res), "{salary:{$gte:-10, $lt:20}}")
})

test_that("sql_glue_transformer", {
  exploratory_env <- new.env()
  exploratory_env$.config <- new.env()

  exploratory_env$v <- c(1,2,3)
  res <- exploratory:::glue_exploratory("@{ v }", .transformer=exploratory:::sql_glue_transformer)
  expect_equal(as.character(res), "1, 2, 3")

  exploratory_env$v <- c('a"',"b'","c")
  res <- exploratory:::glue_exploratory("@{ `v` }", .transformer=exploratory:::sql_glue_transformer)
  expect_equal(as.character(res), "'a\"', 'b''', 'c'") # Not sure if this behavior works for all types of databases.

  exploratory_env$v <- c("a","b","c")
  res <- exploratory:::glue_exploratory("@{`v`, quote=FALSE}", .transformer=exploratory:::sql_glue_transformer)
  expect_equal(as.character(res), "a, b, c") # No quote case.

  exploratory_env$v <- c('a"',"b'","c")
  res <- exploratory:::glue_exploratory("@{ `v`, quote=\"\", escape=\"'\" }", .transformer=exploratory:::sql_glue_transformer)
  expect_equal(as.character(res), "a\", b'', c") # No quote but with escape.

  exploratory_env$dept_names <- c("Sales","HR","CEO's secretary", "Data Science\\Statistics")
  exploratory_env$empid_above <- 1100
  res <- exploratory:::glue_exploratory("select * from emp where deptname in (@{dept_names}) and empid > @{empid_above}", .transformer=exploratory:::sql_glue_transformer)
  expect_equal(as.character(res), "select * from emp where deptname in ('Sales', 'HR', 'CEO''s secretary', 'Data Science\\Statistics') and empid > 1100")

  exploratory_env$dept_names <- as.character(c())
  res <- exploratory:::glue_exploratory("select * from emp where deptname in (@{dept_names}) and empid > @{empid_above}", .transformer=exploratory:::sql_glue_transformer)
  expect_equal(as.character(res), "select * from emp where deptname in (NULL) and empid > 1100")

  exploratory_env$number_limit <- 1000000
  res <- exploratory:::glue_exploratory("select top @{number_limit} * from emp", .transformer=exploratory:::sql_glue_transformer)
  expect_equal(as.character(res), "select top 1000000 * from emp")

  exploratory_env$number_range <- c(-10, 20)
  res <- exploratory:::glue_exploratory("select * from emp where salary between @{number_range[1]} and @{number_range[2]}", .transformer=exploratory:::sql_glue_transformer)
  expect_equal(as.character(res), "select * from emp where salary between -10 and 20")
})

test_that("bigquery_glue_transformer", {
  exploratory_env <- new.env()
  exploratory_env$.config <- new.env()

  exploratory_env$v <- c(1,2,3)
  res <- exploratory:::glue_exploratory("@{ v }", .transformer=exploratory:::bigquery_glue_transformer)
  expect_equal(as.character(res), "1, 2, 3")

  exploratory_env$v <- c("a","b","c")
  res <- exploratory:::glue_exploratory("@{ `v` }", .transformer=exploratory:::bigquery_glue_transformer)
  expect_equal(as.character(res), "'a', 'b', 'c'") # Not sure if this behavior works for all types of databases.
  res <- exploratory:::glue_exploratory("@{ `v` , quote = FALSE }", .transformer=exploratory:::bigquery_glue_transformer)
  expect_equal(as.character(res), "a, b, c") # No quote case

  exploratory_env$dept_names <- c("Sales","HR","CEO's secretary", "Data Science\\Statistics")
  exploratory_env$empid_above <- 1100
  res <- exploratory:::glue_exploratory("select * from emp where deptname in (@{dept_names}) and empid > @{empid_above}", .transformer=exploratory:::bigquery_glue_transformer)
  expect_equal(as.character(res), "select * from emp where deptname in ('Sales', 'HR', 'CEO\\'s secretary', 'Data Science\\\\Statistics') and empid > 1100")

  exploratory_env$dept_names <- as.character(c())
  res <- exploratory:::glue_exploratory("select * from emp where deptname in (@{dept_names}) and empid > @{empid_above}", .transformer=exploratory:::bigquery_glue_transformer)
  expect_equal(as.character(res), "select * from emp where deptname in (NULL) and empid > 1100")

  exploratory_env$number_limit <- 1000000
  res <- exploratory:::glue_exploratory("select * from emp limit @{number_limit}", .transformer=exploratory:::bigquery_glue_transformer)
  expect_equal(as.character(res), "select * from emp limit 1000000")


})

test_that("glue_salesforce", {
  res <- exploratory:::glue_salesforce("${1+1}")
  expect_equal(as.character(res), "2")

  exploratory_env <- new.env()
  exploratory_env$.config <- new.env()
  exploratory_env$number_limit <- 1

  res <- exploratory:::glue_salesforce(exploratory:::glue_exploratory("${1+1 + @{number_limit}}", .transformer=exploratory:::salesforce_glue_transformer))
  expect_equal(as.character(res), "3")

})

test_that("prefecturecode", {

  df <- readRDS(url("https://www.dropbox.com/s/eygfwy9mo7xn9xb/prefecturecode_testdata.rds?raw=1"))

  res <- exploratory::prefecturecode(df$hiragana, output_type="name")
  expect_equal(FALSE, any(is.na(res)))

  res <- exploratory::prefecturecode(df$kanji.with.todofuken, output_type="name")
  expect_equal(FALSE, any(is.na(res)))
  # Test case for Hokkaido (Kanji), Tokyo (Kanji), and Osaka (Hiragana)
  df <- data.frame(a=c("\u5317\u6D77\u9053", "\u6771\u4eac", "", NA, "\u304a\u304a\u3055\u304b"))
  result <- exploratory::prefecturecode(df$a, output_type = "code")
  expect_equal(result,c("01", "13", NA, NA, "27"))


  res <- exploratory::prefecturecode(df$kanji, output_type="name")
  expect_equal(FALSE, any(is.na(res)))

  res <- exploratory::prefecturecode(df$romaji.wikipedia, output_type="name")
  expect_equal(FALSE, any(is.na(res)))

  res <- exploratory::prefecturecode(df$romaji.normalized, output_type="name")
  expect_equal(FALSE, any(is.na(res)))

  res <- exploratory::prefecturecode(df$romaji.test, output_type="name")
  expect_equal(FALSE, any(is.na(res)))

})

test_that("geocode_japan_prefecture", {
  df <- readRDS(url("https://www.dropbox.com/s/eygfwy9mo7xn9xb/prefecturecode_testdata.rds?raw=1"))

  res <- exploratory::geocode_japan_prefecture(df, "kanji")
  expect_equal(FALSE, any(is.na(res$longitude)))
  expect_equal(FALSE, any(is.na(res$latitude)))
})

test_that("city_code_japan", {
  # Data: tibble(
  #  x=c("Hokkaido", "Tokyo-to", "Kanagawa-ken", "Kanagawa-ken"),
  #  y=c("Sapporo-shi Shiraishi-ku", "Inagi-shi", "Ashigarashimo-gun Hakone-machi", "Hakone-machi"))
  # (In all Japanese Kanji chars).
  df <- tibble(
    x=c("\u5317\u6d77\u9053", "\u6771\u4eac\u90fd", "\u795e\u5948\u5ddd\u770c", "\u795e\u5948\u5ddd\u770c"),
    y=c("\u672d\u5e4c\u5e02\u767d\u77f3\u533a", "\u7a32\u57ce\u5e02", "\u8db3\u67c4\u4e0b\u90e1\u7bb1\u6839\u753a", "\u7bb1\u6839\u753a"))
  res <- exploratory::city_code_japan(df$x, df$y)
  expect_equal(FALSE, any(is.na(res)))
  expect_equal("01104", res[1])
  expect_equal("13225", res[2])
  # It should resolve the city code from the city name with "gun".
  expect_equal("14382", res[3])
  # It should resolve the city code from the city name without "gun".
  expect_equal("14382", res[4])

})

test_that("geocode_japan_city", {
  # Data: tibble(x=c("Hokkaido", "Tokyo-to"), y=c("Sapporo-shi Shiraishi-ku", "Inagi-shi"))  (In all Japanese Kanji chars).
  df <- tibble(x=c("\u5317\u6d77\u9053", "\u6771\u4eac\u90fd"), y=c("\u672d\u5e4c\u5e02\u767d\u77f3\u533a", "\u7a32\u57ce\u5e02"))
  df$code <- exploratory::city_code_japan(df$x, df$y)
  res <- exploratory::geocode_japan_city(df, "code")
  expect_equal(FALSE, any(is.na(res$longitude)))
  expect_equal(FALSE, any(is.na(res$latitude)))
})

test_that("center.pacific.ocean argument in geocode_world_country.", {
  df <- tibble(country.code=c("US"))
  res <- exploratory::geocode_world_country(df, "country.code", center.pacific.ocean=TRUE)
  expect_equal(264.287109, res$longitude[[1]])
  res <- exploratory::geocode_world_country(df, "country.code", center.pacific.ocean=FALSE)
  expect_equal(-95.712891, res$longitude[[1]])
})

test_that("read_parquet_file", {
  df <- read_parquet_file("https://dl.dropbox.com/s/sjkgk9gj0vemq36/sample.parquet")
  expect_equal(TRUE, is.data.frame(df))
})

test_that("read_parquet_file downlod failed error message", {
  tryCatch({
    df <- exploratory::read_parquet_file("https://dummy.dropbox.com/s/sjkgk9gj0vemq36/sample2.parquet")
  }, error = function(cond) {
    expect_equal(str_detect(cond$message, "EXP-DATASRC-15 ::"), TRUE)
    expect_equal(str_detect(cond$message, "Could not resolve host|Couldn't resolve host"), TRUE)
  })
})

test_that("read_parquet_file open local file failed error message", {
  tryCatch({
    df <- exploratory::read_parquet_file("test_dummy.parquet")
  }, error = function(cond) {
    if (Sys.info()["sysname"]=="Windows") { # Windows show different message than Linux and Mac.
      expect_equal(stringr::str_detect(cond$message, "EXP-DATASRC-13 :: \\[\"test_dummy.parquet\",\"IOError: Failed to open local file"), TRUE)
    } else {
      expect_equal(cond$message, c("EXP-DATASRC-14 :: [\"test_dummy.parquet\"] :: The file does not exist."))
    }
  })
})

test_that("read_rds_file failed to import remove file error message", {
  tryCatch({
    df <- exploratory::read_rds_file("https://dummy.dropbox.com/s/sjkgk9gj0vemq36/sample.rds")
  }, error = function(cond) {
    expect_equal(stringr::str_detect(cond$message, "EXP-DATASRC-13 :: \\[\"https://dummy.dropbox.com/s/sjkgk9gj0vemq36/sample.rds\""),TRUE)
  })
})

test_that("read_rds_file open local file failed error message", {
  tryCatch({
    df <- exploratory::read_rds_file("test_dummy.rds")
  }, error = function(cond) {
    expect_equal(cond$message, c("EXP-DATASRC-14 :: [\"test_dummy.rds\"] :: The file does not exist."))
  })
})

test_that("read_delim_file downlod failed error message", {
  tryCatch({
    df <- exploratory::read_delim_file("https://dummy.dropbox.com/s/sjkgk9gj0vemq36/sample.csv", delim = ",")
  }, error = function(cond) {
    expect_equal(str_detect(cond$message, "EXP-DATASRC-15 ::"), TRUE)
    expect_equal(str_detect(cond$message, "Could not resolve host|Couldn't resolve host"), TRUE)
  })
})

test_that("Dropbox shared links are normalized to direct download links", {
  expect_equal(
    exploratory:::normalize_dropbox_download_url("https://www.dropbox.com/s/f47baw5f3v0xoll/airline.csv?dl=1"),
    "https://dl.dropboxusercontent.com/s/f47baw5f3v0xoll/airline.csv?dl=1"
  )
  expect_equal(
    exploratory:::normalize_dropbox_download_url("https://www.dropbox.com/scl/fi/o3vuqea89mp6t24e61cmg/one-col.csv?rlkey=abc&dl=1"),
    "https://dl.dropboxusercontent.com/scl/fi/o3vuqea89mp6t24e61cmg/one-col.csv?rlkey=abc&dl=1"
  )
  expect_equal(
    exploratory:::normalize_dropbox_download_url("https://dummy.dropbox.com/s/sjkgk9gj0vemq36/sample.csv"),
    "https://dummy.dropbox.com/s/sjkgk9gj0vemq36/sample.csv"
  )
})

test_that("read_delim_file with guess delimiter error handling and retry with default comma delimiter", {
  df <- exploratory::read_delim_file("https://www.dropbox.com/scl/fi/o3vuqea89mp6t24e61cmg/one-col.csv?rlkey=6ko09im7w4bn5x0yrj9kjduzv&dl=1", delim = NULL)
  expect_equal(colnames(df), c("a"))
})

test_that("read_delim_file witout requirement delim argument error message", {
  tryCatch({
    df <- exploratory::read_delim_file("https://www.dropbox.com/s/tb6ppzockjao7vg/too_longer_header.csv?dl=1")
  }, error = function(cond) {
    expect_equal(cond$message, c("EXP-DATASRC-13 :: [\"https://www.dropbox.com/s/tb6ppzockjao7vg/too_longer_header.csv?dl=1\",\"argument \\\"delim\\\" is missing, with no default\"] :: Failed to import file."))
  })
})

test_that("read_delim_file with too long column name error message", {
  tryCatch({
    df <- exploratory::read_delim_file("https://www.dropbox.com/s/tb6ppzockjao7vg/too_longer_header.csv?dl=1", delim=",")
    as.name(colnames(df))
  }, error = function(cond) {
    expect_equal(cond$message, c("variable names are limited to 10000 bytes"))
  })
})


test_that("read_delim_file with incorrect encoding error message (invalid multibyte string)", {
  tryCatch({
    df <- exploratory::read_delim_file("https://www.dropbox.com/s/zqr228arxwnxsvp/b2010_ksmj.csv?dl=1", delim = ",",
                                       quote = "\"" , col_names = TRUE , na = c(''),n_max=50 ,
                                       locale=readr::locale(encoding = "UTF-8", decimal_mark = ".", tz = "Asia/Tokyo", grouping_mark = "," ),
                                       trim_ws = TRUE , progress = FALSE)
  }, error = function(cond) {
    if (Sys.info()["sysname"]=="Linux") { # for Linux case, exploratory::read_delim_file returns error message without ID to make it more readable.
      expect_equal(cond$message, c("The encoding of the file may not be UTF-8. Select other encoding and try again."))
    } else {
      expect_equal(cond$message, c("EXP-DATASRC-13 :: [\"https://www.dropbox.com/s/zqr228arxwnxsvp/b2010_ksmj.csv?dl=1\",\"invalid multibyte string, element 1\"] :: Failed to import file."))
    }
  })
})


test_that("read_delim_file open local file failed error message", {
  tryCatch({
    df <- exploratory::read_delim_file("test_dummy.csv", delim=",")
  }, error = function(cond) {
    expect_equal(cond$message, c("EXP-DATASRC-14 :: [\"test_dummy.csv\"] :: The file does not exist."))
  })
})

test_that("read_delim_file with text data", {
  df <- exploratory::read_delim_file(data_text = "a,b\n1,2", delim=",")
  expect_equal(nrow(df),1)
  expect_equal(ncol(df),2)
})

test_that("case_when mixed data types error message", {
  tryCatch({
    Global_Sales_1_source1 <- exploratory::read_excel_file("https://www.dropbox.com/s/t9ou9hmbqdxj75f/Global_Sales.xlsx?dl=1")
    Global_Sales_2 <- Global_Sales_1_source1 %>% dplyr::mutate(calculation_1 = case_when(Segment == "Consumer" ~ 1 , TRUE ~ Segment))
  }, error = function(e) {
    # dplyr 1.0.x: "must be a double vector" or "must be the same length as the vector"
    # dplyr 1.2.x: "Can't combine" (changed error format per https://github.com/tidyverse/dplyr/issues/6261)
    error_pattern <- "must be a double vector|must be the same length as the vector|Can't combine"
    if (!is.null(e$parent)) {
      expect_equal(stringr::str_detect(e$parent$message, error_pattern), TRUE)
    } else {
      expect_equal(stringr::str_detect(e$message, error_pattern), TRUE)
    }
  })
})

test_that("read_excel_file downlod failed error message", {
  tryCatch({
    df <- exploratory::read_excel_file("https://dl.dropbox.com/s/sjkgk9gj0vemq36/sample.xlsx")
  }, error = function(cond) {
    expect_equal(stringr::str_detect(cond$message, "EXP-DATASRC-13 :: \\[\"https://dl.dropbox.com/s/sjkgk9gj0vemq36/sample.xlsx\",\"zip file (.*) cannot be opened"), TRUE)
  })
})

test_that("read_excel_file open local file failed error message", {
  tryCatch({
    df <- exploratory::read_excel_file("test_dummy.xlsx")
  }, error = function(cond) {
    expect_equal(cond$message, c("EXP-DATASRC-14 :: [\"test_dummy.xlsx\"] :: The file does not exist."))
  })
})

test_that("read_parquet_file should be to read the parquet file with an invalid UTF-8 encoding.", {
  # Make sure that the current arrow version (5.0) can read this parquet file.
  # arrow 3.0/4.0, cannot read this parquet file and throw an error
  # "Invalid UTF-8 payload" but it is fixed in 5.0.
  df <- read_parquet_file("https://dl.dropbox.com/s/9yp6yk1jjnd8dz0/invalid_utf8_payload_test.parquet")
  expect_equal(TRUE, is.data.frame(df))
})

# Issue #35740 — skip_nul argument lets the user opt into arrow.skip_nul = TRUE so the
# Arrow -> R data.frame conversion strips NUL bytes from string columns instead of
# throwing "embedded nul in string". The R-side contract is that getOption("arrow.skip_nul")
# is restored to its prior value after the call, success or failure.

test_that("read_parquet_file restores arrow.skip_nul option to NULL after successful skip_nul = TRUE call", {
  loadNamespace("arrow")
  tmp <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp))
  arrow::write_parquet(tibble::tibble(x = c("a", "b", "c")), tmp)

  # Establish a known starting state: option unset.
  prior_holder <- options(arrow.skip_nul = NULL)
  on.exit(options(prior_holder), add = TRUE)
  expect_null(getOption("arrow.skip_nul"))

  df <- exploratory::read_parquet_file(tmp, skip_nul = TRUE)
  expect_true(is.data.frame(df))
  # Restored.
  expect_null(getOption("arrow.skip_nul"))
})

test_that("read_parquet_file preserves prior arrow.skip_nul = TRUE when call uses skip_nul = FALSE", {
  loadNamespace("arrow")
  tmp <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp))
  arrow::write_parquet(tibble::tibble(x = c("a", "b", "c")), tmp)

  prior_holder <- options(arrow.skip_nul = TRUE)
  on.exit(options(prior_holder), add = TRUE)
  expect_true(isTRUE(getOption("arrow.skip_nul")))

  df <- exploratory::read_parquet_file(tmp, skip_nul = FALSE)
  expect_true(is.data.frame(df))
  # Prior TRUE preserved — call does NOT flip it to FALSE.
  expect_true(isTRUE(getOption("arrow.skip_nul")))
})

test_that("read_parquet_file_internal default skip_nul is FALSE (back-compat for old callers)", {
  loadNamespace("arrow")
  tmp <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp))
  arrow::write_parquet(tibble::tibble(x = c("a", "b", "c")), tmp)

  prior_holder <- options(arrow.skip_nul = NULL)
  on.exit(options(prior_holder), add = TRUE)

  # Call internal directly with default args to verify the parameter default.
  df <- exploratory:::read_parquet_file_internal(tmp)
  expect_true(is.data.frame(df))
  expect_null(getOption("arrow.skip_nul"))
})

test_that("read_parquet_files forwards skip_nul to read_parquet_file (option restored after multi-file call)", {
  loadNamespace("arrow")
  tmp1 <- tempfile(fileext = ".parquet")
  tmp2 <- tempfile(fileext = ".parquet")
  on.exit(unlink(c(tmp1, tmp2)))
  arrow::write_parquet(tibble::tibble(x = c("a", "b")), tmp1)
  arrow::write_parquet(tibble::tibble(x = c("c", "d")), tmp2)

  prior_holder <- options(arrow.skip_nul = NULL)
  on.exit(options(prior_holder), add = TRUE)

  df <- exploratory::read_parquet_files(c(tmp1, tmp2), skip_nul = TRUE)
  expect_true(is.data.frame(df))
  expect_equal(nrow(df), 4L)
  expect_null(getOption("arrow.skip_nul"))
})

test_that("read_parquet_file_internal restores arrow.skip_nul on error path", {
  # Hand a non-existent file to arrow::read_parquet so it throws. The on.exit() restore
  # must still fire — otherwise a failed import would leak arrow.skip_nul = TRUE into
  # the user's R session.
  loadNamespace("arrow")
  prior_holder <- options(arrow.skip_nul = NULL)
  on.exit(options(prior_holder), add = TRUE)
  expect_null(getOption("arrow.skip_nul"))

  expect_error(
    exploratory:::read_parquet_file_internal("/tmp/__nonexistent_parquet_35740__.parquet", skip_nul = TRUE)
  )
  # Option must be restored even though the call errored.
  expect_null(getOption("arrow.skip_nul"))
})

test_that("test filter_cascade",{
  library(stringr)
  df <- readRDS(url("https://www.dropbox.com/s/p2vmd79ly1zugh9/airbnb_nyc_filter_7.rds?dl=1"))
  df <- df %>% filter_cascade(detect_outlier(reviews_per_month, "iqr") == "Normal", cut(reviews_per_month, breaks = 5, dig.lab = 10) %in% c("(0.21,0.31]"))
  expect_equal(nrow(df), 2661)
})

test_that("read_excel_files", {
  # Download the files to a local directory
  t_file <- tempfile(fileext = ".xls")
  t_file2 <- tempfile(fileext = ".xls")
  download.file("https://www.dropbox.com/scl/fi/7m4ay1x18jm1kq7kv58if/merge1.xls?rlkey=4wyi45j2cer002deefi7ndaav&dl=1", destfile = t_file, mode = "wb")
  download.file("https://www.dropbox.com/scl/fi/by7ulgjstptwo7jnftnrm/merge2.xls?rlkey=fql98njdx0vbgrw13h4n23iaz&dl=1", destfile = t_file2, mode = "wb")

  # Read the downloaded files
  df <- exploratory::read_excel_files(c(t_file, t_file2))
  expect_equal(colnames(df), c("id", "放送...1", "放送...2", "個人...3", "個人...4"))
})

# tam issue #37277 - "Data Source: Excel: Determine column data types like CSV."
# Regression coverage for the new guess_max parameter threaded through
# read_excel_file(): readxl's own default (min(1000, n_max) == 1000 rows for a
# real, non-preview import where n_max defaults to Inf) samples ONLY the first
# guess_max rows sequentially from the top of the sheet, unlike CSV import. So a
# column whose first 1000+ rows are blank is misdetected (typically as logical),
# and any real value appearing later in the file is silently discarded/coerced to
# NA on read. Passing a guess_max large enough to cover the whole sheet (which
# tam's RTranslator.toImportExcelScriptParameters now does for every real
# import/update/refresh) must fix this without needing any col_types override.
test_that("read_excel_file: guess_max controls whether a column with many leading blank rows is typed correctly", {
  skip_if_not_installed("openxlsx")

  t_file <- tempfile(fileext = ".xlsx")
  n_blank <- 1010 # just over readxl's default guess_max of 1000, keeps the test fast
  id_col <- as.character(seq_len(n_blank + 3))
  # A column that looks blank/NA for far more than 1000 rows, then contains
  # genuine date-like text further down the sheet (e.g. imported/typed as text
  # by the source system, matching the reported customer-ID/date scenario).
  mystery_col <- c(rep(NA_character_, n_blank), "2024-01-01", "2024-01-02", "2024-01-03")
  df_in <- data.frame(id = id_col, mystery_col = mystery_col, stringsAsFactors = FALSE)
  openxlsx::write.xlsx(df_in, t_file)
  on.exit(unlink(t_file), add = TRUE)

  # With readxl's default guess_max (1000, driven off the default n_max = Inf),
  # the long leading run of NAs makes the column guess as logical, and the real
  # values that appear after row 1000 are dropped to NA.
  df_default_guess <- exploratory::read_excel_file(t_file)
  expect_true(is.logical(df_default_guess$mystery_col))
  expect_true(all(is.na(df_default_guess$mystery_col)))

  # With a guess_max that covers the whole sheet (what tam now generates for a
  # real, non-preview import), the trailing real values are seen during type
  # guessing and the column comes back as character with its data intact --
  # matching CSV import's whole-file type detection.
  df_full_guess <- exploratory::read_excel_file(t_file, guess_max = n_blank + 3)
  expect_true(is.character(df_full_guess$mystery_col))
  expect_equal(
    df_full_guess$mystery_col[(n_blank + 1):(n_blank + 3)],
    c("2024-01-01", "2024-01-02", "2024-01-03")
  )
})

test_that("test setConnectionPoolMode", {
  # Save the original pool_connection value to restore later
  original_pool_connection <- exploratory::getConnectionPoolMode()

  # Test setting connection pool mode to TRUE
  exploratory::setConnectionPoolMode(TRUE)
  expect_true(exploratory::getConnectionPoolMode())

  # Test setting connection pool mode to FALSE
  exploratory::setConnectionPoolMode(FALSE)
  expect_false(exploratory::getConnectionPoolMode())

  # Restore the original value
  exploratory::setConnectionPoolMode(original_pool_connection)
})

test_that("unnest_safe handles group columns with and without '|' and other edge cases", {
  # 1. No grouping columns, simple unnest
  df1 <- tibble(id = 1:2, val = list(1:2, 3:4))
  res1 <- df1 %>% unnest_safe("val")
  expect_equal(res1$val, c(1,2,3,4))

  # 2. Grouping column with '|'
  df2 <- tibble(`group !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~` = c("A", "A", "B"), val = list(1:2, 3:4, 5:6)) %>% group_by(`group !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~`)
  res2 <- df2 %>% unnest_safe("val")
  expect_equal(res2$val, c(1,2,3,4,5,6))
  expect_true("group !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~" %in% colnames(res2))
  expect_equal(unique(res2$`group !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~`), c("A", "B"))

  # 3. Grouping column without '|'
  df3 <- tibble(g = c("A", "A", "B"), val = list(1:2, 3:4, 5:6)) %>% group_by(g)
  res3 <- df3 %>% unnest_safe("val")
  expect_equal(res3$val, c(1,2,3,4,5,6))
  expect_true("g" %in% colnames(res3))
  expect_equal(unique(res3$g), c("A", "B"))

  # 4. Multiple grouping columns, some with '|'
  df4 <- tibble(`group !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~` = c("A", "A", "B"), g2 = c(1,1,2), val = list(1:2, 3:4, 5:6)) %>% group_by(`group !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~`, g2)
  res4 <- df4 %>% unnest_safe("val")
  expect_equal(res4$val, c(1,2,3,4,5,6))
  expect_true(all(c("group !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~", "g2") %in% colnames(res4)))
  expect_equal(unique(res4$`group !\"#$%&'()*+, -./:;<=>?@[]^_'{|}~`), c("A", "B"))
  expect_equal(unique(res4$g2), c(1, 2))

  # 5. Unnesting a column with empty lists
  df5 <- tibble(id = 1:3, val = list(1:2, integer(0), 3:4))
  res5 <- df5 %>% unnest_safe("val")
  expect_equal(res5$val, c(1,2,3,4))
})

test_that("searchAndReadDelimFiles supports Perl regex patterns including negative lookahead", {
  # Create a temporary directory with test CSV files
  test_dir <- tempfile("test_perl_regex_")
  dir.create(test_dir)
  on.exit(unlink(test_dir, recursive = TRUE))

  # Create test CSV files
  write.csv(data.frame(a = 1:3, b = 4:6), file.path(test_dir, "data1.csv"), row.names = FALSE)
  write.csv(data.frame(a = 7:9, b = 10:12), file.path(test_dir, "data2.csv"), row.names = FALSE)
  write.csv(data.frame(a = 13:15, b = 16:18), file.path(test_dir, "Chart_data.csv"), row.names = FALSE)
  write.csv(data.frame(a = 19:21, b = 22:24), file.path(test_dir, "report.txt"), row.names = FALSE)

  # Test 1: Perl regex with negative lookahead - exclude files starting with "Chart"
  result <- exploratory::searchAndReadDelimFiles(
    folder = test_dir,
    pattern = "^(?!Chart).*\\.csv$",
    delim = ",",
    col_names = TRUE
  )
  # Should include data1.csv and data2.csv but NOT Chart_data.csv
  expect_equal(nrow(result), 6)  # 3 rows from each of 2 files

  # Test 2: Standard regex pattern still works (no regression)
  result2 <- exploratory::searchAndReadDelimFiles(
    folder = test_dir,
    pattern = "^.*\\.csv$",
    delim = ",",
    col_names = TRUE
  )
  # Should include all 3 CSV files
  expect_equal(nrow(result2), 9)  # 3 rows from each of 3 files

  # Test 3: Case insensitivity works
  write.csv(data.frame(a = 25:27, b = 28:30), file.path(test_dir, "DATA3.CSV"), row.names = FALSE)
  result3 <- exploratory::searchAndReadDelimFiles(
    folder = test_dir,
    pattern = "^data.*\\.csv$",
    delim = ",",
    col_names = TRUE
  )
  # Should include data1.csv, data2.csv, and DATA3.CSV (case insensitive)
  expect_equal(nrow(result3), 9)  # 3 rows from each of 3 files
})

test_that("searchAndReadExcelFiles supports Perl regex patterns including negative lookahead", {
  # Create a temporary directory with test Excel files
  test_dir <- tempfile("test_perl_regex_excel_")
  dir.create(test_dir)
  on.exit(unlink(test_dir, recursive = TRUE))

  # Create test Excel files
  df1 <- data.frame(a = 1:3, b = 4:6)
  df2 <- data.frame(a = 7:9, b = 10:12)
  df3 <- data.frame(a = 13:15, b = 16:18)

  openxlsx::write.xlsx(df1, file.path(test_dir, "data1.xlsx"))
  openxlsx::write.xlsx(df2, file.path(test_dir, "data2.xlsx"))
  openxlsx::write.xlsx(df3, file.path(test_dir, "Chart_data.xlsx"))

  # Test: Perl regex with negative lookahead - exclude files starting with "Chart"
  result <- exploratory::searchAndReadExcelFiles(
    folder = test_dir,
    pattern = "^(?!Chart).*\\.xlsx$"
  )
  # Should include data1.xlsx and data2.xlsx but NOT Chart_data.xlsx
  expect_equal(nrow(result), 6)  # 3 rows from each of 2 files
})

test_that("searchAndReadDelimFiles supports glob-style patterns", {
  # Create a temporary directory with test files
  test_dir <- tempfile("test_glob_delim_")
  dir.create(test_dir)
  on.exit(unlink(test_dir, recursive = TRUE))

  # Create test CSV and TSV files
  write.csv(data.frame(a = 1:3, b = 4:6), file.path(test_dir, "data1.csv"), row.names = FALSE)
  write.csv(data.frame(a = 7:9, b = 10:12), file.path(test_dir, "data2.csv"), row.names = FALSE)
  # Use CSV format but with .tsv extension to test pattern matching (not delimiter handling)
  write.csv(data.frame(a = 13:15, b = 16:18), file.path(test_dir, "data3.tsv"), row.names = FALSE)
  write.csv(data.frame(a = 19:21, b = 22:24), file.path(test_dir, "report.txt"), row.names = FALSE)

  # Test 1: Single glob pattern "*.csv"
  result <- exploratory::searchAndReadDelimFiles(
    folder = test_dir,
    pattern = "*.csv",
    delim = ",",
    col_names = TRUE
  )
  # Should include data1.csv and data2.csv only
  expect_equal(nrow(result), 6)  # 3 rows from each of 2 files

  # Test 2: Multiple glob patterns "*.csv|*.tsv"
  result2 <- exploratory::searchAndReadDelimFiles(
    folder = test_dir,
    pattern = "*.csv|*.tsv",
    delim = ",",
    col_names = TRUE
  )
  # Should include data1.csv, data2.csv, and data3.tsv
  expect_equal(nrow(result2), 9)  # 3 rows from each of 3 files
})

test_that("searchAndReadExcelFiles supports glob-style patterns", {
  # Create a temporary directory with test Excel files
  test_dir <- tempfile("test_glob_excel_")
  dir.create(test_dir)
  on.exit(unlink(test_dir, recursive = TRUE))

  # Create test Excel files (openxlsx only creates .xlsx format)
  df1 <- data.frame(a = 1:3, b = 4:6)
  df2 <- data.frame(a = 7:9, b = 10:12)
  df3 <- data.frame(a = 13:15, b = 16:18)

  openxlsx::write.xlsx(df1, file.path(test_dir, "data1.xlsx"))
  openxlsx::write.xlsx(df2, file.path(test_dir, "data2.xlsx"))
  openxlsx::write.xlsx(df3, file.path(test_dir, "report.xlsx"))
  # Create a non-xlsx file that should NOT be matched
  write.csv(df3, file.path(test_dir, "data3.csv"), row.names = FALSE)

  # Test: Glob pattern "*.xlsx"
  result <- exploratory::searchAndReadExcelFiles(
    folder = test_dir,
    pattern = "*.xlsx"
  )
  # Should include all 3 xlsx files but NOT the csv file
  expect_equal(nrow(result), 9)  # 3 rows from each of 3 files
})

test_that("searchAndReadDelimFiles matches files when the folder path contains regex metacharacters (tam#41254)", {
  # Reproduces the reported bug: "ファイル指定方法" = "全部" (All) on a folder whose path
  # contains literal parentheses (e.g. "...\\(#537)\\...") failed with EXP-DATASRC-3
  # ("no file in the folder that matches") even though the folder had matching CSVs.
  # The Desktop sends pattern = "*.csv|*.tsv|*.txt|*.text|*.tab" for "All"
  # (RTranslator.js), which hits the glob branch below. That branch -- like the "^" and
  # "contains"/"ends with" branches -- spliced the literal folder path into the regex
  # passed to grep(..., perl = TRUE) without escaping it, so "(#537)" was parsed as a
  # regex group instead of literal text and no path could match.
  parent_dir <- tempfile("test_regex_meta_")
  dir.create(parent_dir)
  on.exit(unlink(parent_dir, recursive = TRUE))

  test_dir <- file.path(parent_dir, "csv_test(#537)", "input")
  dir.create(test_dir, recursive = TRUE)

  write.csv(data.frame(a = 1:3, b = 4:6), file.path(test_dir, "data1.csv"), row.names = FALSE)
  write.csv(data.frame(a = 7:9, b = 10:12), file.path(test_dir, "data2.csv"), row.names = FALSE)

  # "All" (全部): the glob-style branch.
  result_all <- exploratory::searchAndReadDelimFiles(
    folder = test_dir,
    pattern = "*.csv|*.tsv|*.txt|*.text|*.tab",
    delim = ",",
    col_names = TRUE
  )
  expect_equal(nrow(result_all), 6)  # 3 rows from each of 2 files

  # "Starts with" style: the "^"-prefixed branch.
  result_starts_with <- exploratory::searchAndReadDelimFiles(
    folder = test_dir,
    pattern = "^.*\\.csv$",
    delim = ",",
    col_names = TRUE
  )
  expect_equal(nrow(result_starts_with), 6)

  # "Contains"/"ends with" style: the plain-substring branch.
  result_contains <- exploratory::searchAndReadDelimFiles(
    folder = test_dir,
    pattern = "data",
    delim = ",",
    col_names = TRUE
  )
  expect_equal(nrow(result_contains), 6)

  # Sanity check: a folder that genuinely has no matching files still raises
  # EXP-DATASRC-3, so the fix did not just suppress the error unconditionally.
  expect_error(
    exploratory::searchAndReadDelimFiles(folder = test_dir, pattern = "*.xyz", delim = ","),
    "no file"
  )
})

test_that("searchAndReadDelimFiles matches files in a folder path with symbols, spaces, and multibyte characters (tam#41254)", {
  # Per the project's R-feature convention, stress-test with a name combining spaces,
  # multibyte (Japanese) characters, and symbols. Windows forbids \ / : * ? " < > | in
  # file/folder names, so this uses the regex metacharacters that are still legal there.
  parent_dir <- tempfile("test_regex_meta_stress_")
  dir.create(parent_dir)
  on.exit(unlink(parent_dir, recursive = TRUE))

  folder_name <- "航空 会社 !@#$%^&()+[]{}~'_-,.;= 表"
  test_dir <- file.path(parent_dir, folder_name)
  dir.create(test_dir, recursive = TRUE)

  write.csv(data.frame(a = 1:2, b = 3:4), file.path(test_dir, "data1.csv"), row.names = FALSE)

  result <- exploratory::searchAndReadDelimFiles(
    folder = test_dir,
    pattern = "*.csv|*.tsv|*.txt|*.text|*.tab",
    delim = ",",
    col_names = TRUE
  )
  expect_equal(nrow(result), 2)
})

test_that("searchAndReadExcelFiles matches files when the folder path contains regex metacharacters (tam#41254)", {
  # Same bug shape as searchAndReadDelimFiles, for the Excel sibling. Desktop sends
  # pattern = "*.xls|*.xlsx|*.xlsm" for "All" (RTranslator.js) -- note glob_to_regex joins
  # multiple extensions with "|", and "|" has lower precedence than string concatenation,
  # so the folder prefix below only binds to the FIRST alternative (".../xlsm_test.../*.xls$");
  # the later alternatives are themselves unaffected by the escaping bug since they are not
  # folder-prefixed. The "^" and "contains" branches always apply the folder prefix to the
  # WHOLE pattern, so they are used here to unambiguously exercise the escaping fix.
  parent_dir <- tempfile("test_regex_meta_excel_")
  dir.create(parent_dir)
  on.exit(unlink(parent_dir, recursive = TRUE))

  test_dir <- file.path(parent_dir, "xlsx_test(#537)", "input")
  dir.create(test_dir, recursive = TRUE)

  openxlsx::write.xlsx(data.frame(a = 1:3, b = 4:6), file.path(test_dir, "data1.xlsx"))
  openxlsx::write.xlsx(data.frame(a = 7:9, b = 10:12), file.path(test_dir, "data2.xlsx"))

  # "Starts with" style: the "^"-prefixed branch.
  result_starts_with <- exploratory::searchAndReadExcelFiles(
    folder = test_dir,
    pattern = "^.*\\.xlsx$"
  )
  expect_equal(nrow(result_starts_with), 6)  # 3 rows from each of 2 files

  # "Contains"/"ends with" style: the plain-substring branch.
  result_contains <- exploratory::searchAndReadExcelFiles(
    folder = test_dir,
    pattern = "data"
  )
  expect_equal(nrow(result_contains), 6)

  # "All" (全部): the realistic multi-extension glob the Desktop actually sends. Still
  # a useful regression check even though (per the precedence note above) this
  # particular pattern happens to match via an unanchored later alternative.
  result_all <- exploratory::searchAndReadExcelFiles(
    folder = test_dir,
    pattern = "*.xls|*.xlsx|*.xlsm"
  )
  expect_equal(nrow(result_all), 6)
})

test_that("test setTokenInfo and getTokenInfo", {
  # Set a token and retrieve it
  exploratory::setTokenInfo("test_key_1", "test_value_1")
  expect_equal(exploratory::getTokenInfo("test_key_1"), "test_value_1")

  # Overwrite with a new value
  exploratory::setTokenInfo("test_key_1", "updated_value")
  expect_equal(exploratory::getTokenInfo("test_key_1"), "updated_value")

  # Set to NULL
  exploratory::setTokenInfo("test_key_1", NULL)
  expect_null(exploratory::getTokenInfo("test_key_1"))

  # Non-existent key returns NULL
  expect_null(exploratory::getTokenInfo("nonexistent_key"))
})

test_that("test resolveFredAPIKey falls back to the Default connection's token when no password is supplied", {
  # A real Connection's own API key (entered by the user) is used as-is, even if
  # a "Default" token happens to be seeded in the same session.
  exploratory::setTokenInfo("fred-api-key", "default-key-from-server")
  expect_equal(exploratory::resolveFredAPIKey("users-own-key"), "users-own-key")

  # "" (what the Desktop app sends for the "Default" connection placeholder,
  # since it never has a real per-user key) falls back to the seeded token.
  expect_equal(exploratory::resolveFredAPIKey(""), "default-key-from-server")

  # NULL (e.g. a hand-written R script that omits the password argument) also
  # falls back to the seeded token.
  expect_equal(exploratory::resolveFredAPIKey(NULL), "default-key-from-server")

  # If nothing was ever seeded (no "Default" key configured on the server),
  # a clear error is raised instead of silently calling fredr::fredr_set_key()
  # with an invalid/empty key.
  exploratory::setTokenInfo("fred-api-key", NULL)
  expect_error(exploratory::resolveFredAPIKey(""), "FRED API key is not available")
  expect_error(exploratory::resolveFredAPIKey(NULL), "FRED API key is not available")
})

test_that("test geocode_us_state", {
  df <- data.frame(state = c("CA", "NY"), stringsAsFactors = FALSE)
  result <- exploratory::geocode_us_state(df, "state")
  expect_true("longitude" %in% colnames(result))
  expect_true("latitude" %in% colnames(result))
  expect_equal(nrow(result), 2)
  # CA and NY should have valid coordinates
  expect_true(all(!is.na(result$longitude)))
  expect_true(all(!is.na(result$latitude)))
})

test_that("test geocode_us_county", {
  df <- data.frame(code = c("01003", "13005"), stringsAsFactors = FALSE)
  result <- exploratory::geocode_us_county(df, "code")
  expect_true("longitude" %in% colnames(result))
  expect_true("latitude" %in% colnames(result))
  expect_equal(nrow(result), 2)
  expect_true(all(!is.na(result$longitude)))
  expect_true(all(!is.na(result$latitude)))
})

test_that("test toDataFrame with data.frame input", {
  df <- data.frame(a = c("1", "2", "3"), b = c("x", "y", "z"), stringsAsFactors = FALSE)
  result <- exploratory::toDataFrame(df)
  expect_true(is.data.frame(result))
  # Column "a" should be type-converted to numeric
  expect_true(is.numeric(result$a))
  # Column "b" should remain character
  expect_true(is.character(result$b))
})

test_that("test toDataFrame with matrix input", {
  m <- matrix(1:6, nrow = 2, ncol = 3)
  result <- exploratory::toDataFrame(m)
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 2)
  expect_equal(ncol(result), 3)
})

test_that("test toDataFrame with guessDataType=FALSE", {
  df <- data.frame(a = c("1", "2", "3"), b = c("4.5", "5.5", "6.5"), stringsAsFactors = FALSE)
  result <- exploratory::toDataFrame(df, guessDataType = FALSE)
  expect_true(is.data.frame(result))
  # Columns should remain as character when guessDataType is FALSE
  expect_true(is.character(result$a))
  expect_true(is.character(result$b))
})

test_that("test createTempEnvironment", {
  env <- exploratory::createTempEnvironment()
  expect_true(is.environment(env))
  expect_identical(parent.env(env), globalenv())
})

test_that("test glob_to_regex", {
  # Single pattern
  result <- exploratory:::glob_to_regex("*.csv")
  expect_true(grepl("csv\\$$", result))
  expect_true(grepl(result, "data.csv"))
  expect_false(grepl(result, "data.tsv"))

  # Multi-pattern with pipe separator
  result2 <- exploratory:::glob_to_regex("*.csv|*.tsv")
  expect_true(grepl(result2, "data.csv"))
  expect_true(grepl(result2, "data.tsv"))
  expect_false(grepl(result2, "data.xlsx"))
})

test_that("test exp_cut basic", {
  x <- c(1, 5, 10, 15, 20, 25, 30)
  result <- exploratory:::exp_cut(x, breaks = 5)
  expect_true(is.factor(result))
  expect_equal(length(result), length(x))
  # No NAs should be produced for valid numeric input
  expect_false(any(is.na(result)))
})

test_that("test exp_cut with custom number of breaks", {
  x <- c(1, 5, 10, 15, 20)
  # exp_cut expects breaks to be a single number (number of bins), not a vector
  result <- exploratory:::exp_cut(x, breaks = 3)
  expect_true(is.factor(result))
  expect_equal(length(result), length(x))
})

test_that("test exp_cut edge cases", {
  # Empty vector
  result_empty <- exploratory:::exp_cut(numeric(0))
  expect_equal(length(result_empty), 0)

  # All same values (all zeros) - returns a factor as long as x, all "(0,0]"
  result_zeros <- exploratory:::exp_cut(c(0, 0, 0), breaks = 5)
  expect_equal(length(result_zeros), 3)
  expect_true(all(as.character(result_zeros) == "(0,0]"))

  # All same non-zero values
  result_same <- exploratory:::exp_cut(c(5, 5, 5), breaks = 5)
  expect_equal(length(result_same), 3)

  # With NAs
  result_na <- exploratory:::exp_cut(c(1, NA, 3, NA, 5), breaks = 3)
  expect_equal(length(result_na), 5)
  expect_true(is.na(result_na[2]))
  expect_true(is.na(result_na[4]))
})

test_that("test exp_cut with range options", {
  x <- c(1, 5, 10, 15, 20)

  # With lower.range and upper.range
  result <- exploratory:::exp_cut(x, breaks = 3, lower.range = 0, upper.range = 25, include.outside.range = TRUE)
  expect_true(is.factor(result))
  expect_equal(length(result), length(x))
  # No NAs since include.outside.range is TRUE
  expect_false(any(is.na(result)))

  # With include.outside.range = FALSE
  result2 <- exploratory:::exp_cut(x, breaks = 3, lower.range = 5, upper.range = 15, include.outside.range = FALSE)
  expect_true(is.factor(result2))
  # Values outside range (1, 20) should be NA
  expect_true(is.na(result2[1]))
  expect_true(is.na(result2[5]))
})

test_that("test exp_cut_by_step basic", {
  x <- c(1, 5, 10, 15, 20)
  result <- exploratory:::exp_cut_by_step(x, step = 5)
  expect_true(is.factor(result))
  expect_equal(length(result), length(x))
})

test_that("test exp_cut_by_step with range", {
  x <- c(1, 5, 10, 15, 20, 25)

  # With custom range and include.outside.range
  result <- exploratory:::exp_cut_by_step(x, step = 5, lower.range = 5, upper.range = 20, include.outside.range = TRUE)
  expect_true(is.factor(result))
  expect_equal(length(result), length(x))
  # All values should be assigned (no NAs) since include.outside.range is TRUE
  expect_false(any(is.na(result)))
})

test_that("test get_refs_in_script", {
  # Simple reference - returns NULL when no outside refs are detected
  result <- exploratory:::get_refs_in_script("dplyr::filter(df, x > 1)")
  expect_true(is.null(result) || is.character(result))

  # Pipe expression
  result2 <- exploratory:::get_refs_in_script("df %>% dplyr::filter(x > 1)")
  expect_true(is.null(result2) || is.character(result2))

  # Assignment
  result3 <- exploratory:::get_refs_in_script("y <- mean(x)")
  expect_true(is.null(result3) || is.character(result3))

  # Invalid script returns NULL
  result4 <- exploratory:::get_refs_in_script("this is {{{ not valid R")
  expect_null(result4)
})

test_that("test toJSON roundtrip", {
  df <- data.frame(a = 1:3, b = c("x", "y", "z"), stringsAsFactors = FALSE)
  json_str <- exploratory::toJSON(df)
  expect_true(is.character(json_str) || inherits(json_str, "json"))
  # Parse back and verify
  parsed <- jsonlite::fromJSON(as.character(json_str))
  expect_equal(parsed$a, df$a)
  expect_equal(parsed$b, df$b)
})

test_that("test convertFromJSON with JSON file", {
  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp))
  df_orig <- data.frame(x = 1:3, y = c("a", "b", "c"), stringsAsFactors = FALSE)
  jsonlite::write_json(df_orig, tmp)
  result <- exploratory:::convertFromJSON(tmp)
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 3)
  expect_equal(result$x, c(1L, 2L, 3L))
  expect_equal(result$y, c("a", "b", "c"))
})

test_that("test convertFromJSON with NDJSON file", {
  tmp <- tempfile(fileext = ".ndjson")
  on.exit(unlink(tmp))
  # Write NDJSON (one JSON object per line)
  lines <- c(
    '{"x":1,"y":"a"}',
    '{"x":2,"y":"b"}',
    '{"x":3,"y":"c"}'
  )
  writeLines(lines, tmp)
  result <- exploratory:::convertFromJSON(tmp)
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 3)
  expect_equal(result$x, c(1L, 2L, 3L))
  expect_equal(result$y, c("a", "b", "c"))
})

test_that("test isNDJSON", {
  # NDJSON file (each line is valid JSON)
  tmp_ndjson <- tempfile(fileext = ".ndjson")
  on.exit(unlink(tmp_ndjson), add = TRUE)
  writeLines(c('{"a":1}', '{"a":2}'), tmp_ndjson)
  expect_true(exploratory:::isNDJSON(tmp_ndjson))

  # Regular JSON array (first line is "[" which is not valid standalone JSON object in most cases,
  # but "[" is actually valid JSON, so test with a non-JSON file instead)
  tmp_nonjson <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp_nonjson), add = TRUE)
  writeLines(c("this is not json", "at all"), tmp_nonjson)
  expect_false(exploratory:::isNDJSON(tmp_nonjson))
})

test_that("test getObjectListFromRdata and getObjectFromRdata", {
  tmp <- tempfile(fileext = ".Rdata")
  on.exit(unlink(tmp))
  test_df <- data.frame(a = 1:3, b = 4:6)
  test_vec <- c(10, 20, 30)
  save(test_df, test_vec, file = tmp)

  # List objects - should only return data.frame objects
  temp_env <- exploratory::createTempEnvironment()
  obj_list <- exploratory::getObjectListFromRdata(tmp, temp_env)
  expect_true("test_df" %in% obj_list)
  # test_vec is not a data.frame, so it should not be in the list
  expect_false("test_vec" %in% obj_list)

  # Retrieve specific object
  retrieved_df <- exploratory::getObjectFromRdata(tmp, "test_df")
  expect_true(is.data.frame(retrieved_df))
  expect_equal(retrieved_df$a, 1:3)
  expect_equal(retrieved_df$b, 4:6)
})

test_that("test read_raw_lines", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines(c("line1", "line2", "line3", "line4", "line5"), tmp)

  # Read all lines
  result <- exploratory::read_raw_lines(tmp)
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 5)
  expect_equal(result$line, c("line1", "line2", "line3", "line4", "line5"))

  # Read with skip
  result_skip <- exploratory::read_raw_lines(tmp, skip = 2)
  expect_equal(nrow(result_skip), 3)
  expect_equal(result_skip$line, c("line3", "line4", "line5"))

  # Read with n_max
  result_nmax <- exploratory::read_raw_lines(tmp, n_max = 2)
  expect_equal(nrow(result_nmax), 2)
  expect_equal(result_nmax$line, c("line1", "line2"))
})

test_that("test read_log_file", {
  tmp <- tempfile(fileext = ".log")
  on.exit(unlink(tmp))
  # Write a simple log file in common log format style
  log_lines <- c(
    '127.0.0.1 - frank [10/Oct/2000:13:55:36 -0700] "GET /apache_pb.gif HTTP/1.0" 200 2326',
    '127.0.0.1 - jane [10/Oct/2000:13:56:00 -0700] "GET /index.html HTTP/1.0" 200 1024'
  )
  writeLines(log_lines, tmp)

  result <- exploratory::read_log_file(tmp)
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 2)

  # Test error on missing file
  expect_error(exploratory::read_log_file("/nonexistent/path/file.log"))
})

test_that("test guess_csv_file_encoding", {
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp))
  writeLines(c("a,b,c", "1,2,3", "4,5,6"), tmp)

  result <- exploratory::guess_csv_file_encoding(tmp)
  expect_true(is.data.frame(result))
  expect_true("encoding" %in% colnames(result))
  # UTF-8 or ASCII should be among the guesses
  expect_true(any(result$encoding %in% c("UTF-8", "ASCII")))
})

test_that("test searchAndReadParquetFiles", {
  skip_if_not_installed("arrow")

  test_dir <- tempfile("test_parquet_")
  dir.create(test_dir)
  on.exit(unlink(test_dir, recursive = TRUE))

  # Create test parquet files
  df1 <- data.frame(a = 1:3, b = 4:6)
  df2 <- data.frame(a = 7:9, b = 10:12)
  df3 <- data.frame(a = 13:15, b = 16:18)

  arrow::write_parquet(df1, file.path(test_dir, "data1.parquet"))
  arrow::write_parquet(df2, file.path(test_dir, "data2.parquet"))
  arrow::write_parquet(df3, file.path(test_dir, "report.parquet"))
  # Create a non-parquet file that should NOT be matched
  write.csv(df3, file.path(test_dir, "data3.csv"), row.names = FALSE)

  # Test: Glob pattern "*.parquet"
  result <- exploratory::searchAndReadParquetFiles(
    folder = test_dir,
    pattern = "*.parquet"
  )
  # Should include all 3 parquet files but NOT the csv file
  expect_equal(nrow(result), 9)  # 3 rows from each of 3 files

  # Test: error on missing folder
  expect_error(
    exploratory::searchAndReadParquetFiles(folder = "/nonexistent/folder", pattern = "*.parquet"),
    "does not exist"
  )

  # Test: error on no matching files
  expect_error(
    exploratory::searchAndReadParquetFiles(folder = test_dir, pattern = "*.xyz"),
    "no file"
  )
})

test_that("searchAndReadParquetFiles matches files when the folder path contains regex metacharacters (tam#41254)", {
  # Same bug shape as searchAndReadDelimFiles, for the Parquet sibling (Desktop sends
  # pattern = "*.parquet" for "All" -- see RTranslator.js).
  skip_if_not_installed("arrow")

  parent_dir <- tempfile("test_regex_meta_parquet_")
  dir.create(parent_dir)
  on.exit(unlink(parent_dir, recursive = TRUE))

  test_dir <- file.path(parent_dir, "parquet_test(#537)", "input")
  dir.create(test_dir, recursive = TRUE)

  arrow::write_parquet(data.frame(a = 1:3, b = 4:6), file.path(test_dir, "data1.parquet"))
  arrow::write_parquet(data.frame(a = 7:9, b = 10:12), file.path(test_dir, "data2.parquet"))

  result <- exploratory::searchAndReadParquetFiles(
    folder = test_dir,
    pattern = "*.parquet"
  )
  expect_equal(nrow(result), 6)  # 3 rows from each of 2 files
})

test_that("stripTrailingSemicolon", {
  # Oracle rejects a trailing semicolon through OCI, so it has to be dropped.
  expect_equal(exploratory:::stripTrailingSemicolon("select * from t;"), "select * from t")
  expect_equal(exploratory:::stripTrailingSemicolon("select * from t ;  "), "select * from t")
  expect_equal(exploratory:::stripTrailingSemicolon("select * from t"), "select * from t")
  # A semicolon inside the statement must be left alone.
  expect_equal(exploratory:::stripTrailingSemicolon("select ';' from t"), "select ';' from t")
})

test_that("oracleOCIPoolKey builds identical keys from getDBConnection and clearDBConnection defaults", {
  # getDBConnection passes connectionString = NULL by default while clearDBConnection passes "".
  # paste() silently drops NULL, so without normalization these two would produce different keys
  # and a connection could never be evicted from the pool.
  fromGet <- exploratory:::oracleOCIPoolKey("host", 1521, "svc", "user", "", 10000, NULL)
  fromClear <- exploratory:::oracleOCIPoolKey("host", 1521, "svc", "user", "UTC", 10000, "")
  expect_equal(fromGet, fromClear)
  # The trailing empty component is the additional parameters, which default to none.
  expect_equal(fromGet, "oracleoci:host:1521:svc:user:UTC:10000::")

  # Every component that changes the connection must change the key.
  expect_false(fromGet == exploratory:::oracleOCIPoolKey("host", 1521, "svc", "user", "Asia/Tokyo", 10000, ""))
  expect_false(fromGet == exploratory:::oracleOCIPoolKey("host", 1521, "svc", "user", "", 5000, ""))
  expect_false(fromGet == exploratory:::oracleOCIPoolKey("host", 1521, "svc", "user", "", 10000, "tns_alias"))
  expect_false(fromGet == exploratory:::oracleOCIPoolKey("other", 1521, "svc", "user", "", 10000, ""))
  expect_false(fromGet == exploratory:::oracleOCIPoolKey("host", 1521, "svc", "user", "", 10000, "", "prefetch=TRUE"))
})

test_that("MySQL SSL CA normalization is shared by connection pool keys", {
  expect_equal(
    exploratory:::normalize_mysql_ssl_ca("custom-ca.pem", sysname = "Linux"),
    "/etc/ssl/certs/rds-combined-ca-bundle.pem"
  )
  expect_equal(
    exploratory:::normalize_mysql_ssl_ca("custom-ca.pem", sysname = "Darwin"),
    "custom-ca.pem"
  )
  expect_equal(exploratory:::normalize_mysql_ssl_ca("", sysname = "Linux"), "")
  expect_equal(exploratory:::normalize_mysql_ssl_ca(NA_character_, sysname = "Linux"), "")

  fromGet <- exploratory:::mysql_pool_key(
    "host", 3306, "db", "user", "UTC", "custom-ca.pem", "require", sysname = "Linux"
  )
  fromClear <- exploratory:::mysql_pool_key(
    "host", 3306, "db", "user", "UTC", "/etc/ssl/certs/rds-combined-ca-bundle.pem", "require",
    sysname = "Linux"
  )
  expect_equal(fromGet, fromClear)
  expect_false(fromGet == exploratory:::mysql_pool_key(
    "host", 3306, "db", "user", "UTC", "custom-ca.pem", "verify-full", sysname = "Linux"
  ))
})

test_that("MySQL SSL modes use supported RMariaDB connection arguments", {
  # Regression coverage for tam#36505's corrected mapping: RMariaDB's
  # CLIENT_SSL flag alone verifies NOTHING (not the chain, not the hostname).
  # Only CLIENT_SSL_VERIFY_SERVER_CERT actually verifies the server
  # certificate. Before this fix, "verify-ca" was mapped to CLIENT_SSL alone
  # -- identical to "require" -- which silently claimed CA-chain verification
  # while performing none. "require" must never carry ssl.ca (there is
  # nothing for RMariaDB to verify with it), and "verify-ca"/"verify-full"
  # must both set CLIENT_SSL_VERIFY_SERVER_CERT and both carry ssl.ca.
  sslFlag <- 2048L
  verifyServerCertFlag <- 1073741824L
  verifiedFlag <- bitwOr(sslFlag, verifyServerCertFlag)

  expect_equal(
    exploratory:::rmariadb_ssl_connection_args("ca.pem", "disable", sslFlag, verifyServerCertFlag),
    list(client.flag = 0L)
  )
  expect_equal(
    exploratory:::rmariadb_ssl_connection_args("ca.pem", "allow", sslFlag, verifyServerCertFlag),
    list(client.flag = 0L, ssl.ca = "ca.pem")
  )
  expect_equal(
    exploratory:::rmariadb_ssl_connection_args("ca.pem", "prefer", sslFlag, verifyServerCertFlag),
    list(client.flag = 0L, ssl.ca = "ca.pem")
  )
  # "require": TLS is enforced, but NOTHING is verified -- CLIENT_SSL alone,
  # and critically, no ssl.ca even though one was passed in, since it would
  # not be used for anything and passing it would misleadingly suggest
  # verification is happening.
  expect_equal(
    exploratory:::rmariadb_ssl_connection_args("ca.pem", "require", sslFlag, verifyServerCertFlag),
    list(client.flag = sslFlag)
  )
  expect_equal(
    exploratory:::rmariadb_ssl_connection_args("", "require", sslFlag, verifyServerCertFlag),
    list(client.flag = sslFlag)
  )
  # "verify-ca" is not offered in the UI any more (RMariaDB cannot honestly
  # distinguish "verify chain" from "verify chain + hostname"), but is kept
  # here for backward compatibility and must map to the SAME verification as
  # "verify-full" -- never the old CLIENT_SSL-only behavior.
  expect_equal(
    exploratory:::rmariadb_ssl_connection_args("ca.pem", "verify-ca", sslFlag, verifyServerCertFlag),
    list(client.flag = verifiedFlag, ssl.ca = "ca.pem")
  )
  expect_equal(
    exploratory:::rmariadb_ssl_connection_args("ca.pem", "verify-full", sslFlag, verifyServerCertFlag),
    list(client.flag = verifiedFlag, ssl.ca = "ca.pem")
  )
  expect_equal(
    exploratory:::rmariadb_ssl_connection_args("", "verify-full", sslFlag, verifyServerCertFlag),
    list(client.flag = verifiedFlag)
  )
  expect_equal(
    exploratory:::rmariadb_client_flag("verify-ca", sslFlag, verifyServerCertFlag),
    exploratory:::rmariadb_client_flag("verify-full", sslFlag, verifyServerCertFlag)
  )

  # An unset ("") sslMode is what Amazon Aurora's plain "use SSL CA file"
  # checkbox still sends (it has no SSL Mode dropdown at all) -- a configured
  # CA file must keep being forwarded for it, unlike "require"/"disable".
  expect_equal(
    exploratory:::rmariadb_ssl_connection_args("ca.pem", "", sslFlag, verifyServerCertFlag),
    list(client.flag = 0L, ssl.ca = "ca.pem")
  )

  modes <- c("", "unknown")
  for (mode in modes) {
    args <- exploratory:::rmariadb_ssl_connection_args("ca.pem", mode, sslFlag, verifyServerCertFlag)
    expect_false("ssl.mode" %in% names(args))
  }
})

test_that("findOracleClientLibDir handles both Oracle client layouts", {
  base <- tempfile()
  dir.create(base)

  # Instant Client zip layout: the library sits directly in the directory.
  zipLayout <- file.path(base, "instantclient_23_9")
  dir.create(zipLayout)
  file.create(file.path(zipLayout, "libclntsh.dylib.23.1"))

  # Oracle home / Homebrew keg layout: the library sits in a lib subdirectory.
  homeLayout <- file.path(base, "client64")
  dir.create(file.path(homeLayout, "lib"), recursive = TRUE)
  file.create(file.path(homeLayout, "lib", "libclntsh.so.23.1"))

  emptyDir <- file.path(base, "nothing")
  dir.create(emptyDir)

  expect_equal(exploratory:::findOracleClientLibDir(zipLayout), zipLayout)
  expect_equal(exploratory:::findOracleClientLibDir(homeLayout), file.path(homeLayout, "lib"))
  expect_equal(exploratory:::findOracleClientLibDir(emptyDir), "")
  expect_equal(exploratory:::findOracleClientLibDir(""), "")
  expect_equal(exploratory:::findOracleClientLibDir(NULL), "")
  expect_equal(exploratory:::findOracleClientLibDir(NA), "")
})

test_that("resolveOracleClientLocation only reports an ORACLE_HOME for the lib subdirectory layout", {
  base <- tempfile()
  dir.create(base)

  homeLayout <- file.path(base, "client64")
  dir.create(file.path(homeLayout, "lib"), recursive = TRUE)
  file.create(file.path(homeLayout, "lib", "libclntsh.so.23.1"))

  zipLayout <- file.path(base, "instantclient_23_9")
  dir.create(zipLayout)
  file.create(file.path(zipLayout, "libclntsh.dylib.23.1"))

  # ROracle only ever looks at $ORACLE_HOME/lib, so home is the parent of the lib directory.
  # resolveOracleClientLocation derives home with dirname(), which on Windows rewrites every
  # separator to a forward slash, while tempfile() hands back backslashes -- so compare with the
  # separators neutralized rather than against the raw homeLayout string. (no-op on Mac/Linux)
  forwardSlashes <- function(p) gsub("\\\\", "/", p)
  resolved <- exploratory:::resolveOracleClientLocation(homeLayout)
  expect_equal(resolved$libDir, file.path(homeLayout, "lib"))
  expect_equal(forwardSlashes(resolved$home), forwardSlashes(homeLayout))

  # The zip layout cannot be expressed as an ORACLE_HOME, so home stays empty and the
  # caller falls back to loading the library directly.
  resolvedZip <- exploratory:::resolveOracleClientLocation(zipLayout)
  expect_equal(resolvedZip$libDir, zipLayout)
  expect_equal(resolvedZip$home, "")
})

test_that("applyOracleClientEnv reports whether an Oracle client can be found", {
  # An unusable explicit directory falls through to the well known locations, so the
  # outcome here depends on whether this machine has a client installed at all -- assert
  # whichever outcome that implies instead of skipping when one happens to be present.
  emptyDir <- tempfile()
  dir.create(emptyDir)
  clientInstalled <- exploratory:::resolveOracleClientLocation("")$libDir != ""
  if (clientInstalled) {
    expect_true(exploratory:::applyOracleClientEnv(emptyDir))
  } else {
    expect_false(exploratory:::applyOracleClientEnv(emptyDir))
  }
})

test_that("oracleOCINlsLang always forces the AL32UTF8 character set", {
  # Measured against a real database: an unset or US7ASCII NLS_LANG makes the server replace
  # every non-ASCII character with "?" before it reaches the client, and JA16SJIS returns
  # Shift-JIS bytes even though the driver is asked for UTF-8. Only AL32UTF8 is safe, so the
  # character set is forced rather than merely defaulted.
  expect_equal(exploratory:::oracleOCINlsLang(""), "American_America.AL32UTF8")
  expect_equal(exploratory:::oracleOCINlsLang(NULL), "American_America.AL32UTF8")
  expect_equal(exploratory:::oracleOCINlsLang(NA), "American_America.AL32UTF8")

  # A user's language and territory are preserved; only the character set is replaced.
  expect_equal(exploratory:::oracleOCINlsLang("Japanese_Japan.JA16SJIS"), "Japanese_Japan.AL32UTF8")
  expect_equal(exploratory:::oracleOCINlsLang("American_America.US7ASCII"), "American_America.AL32UTF8")
  expect_equal(exploratory:::oracleOCINlsLang("Japanese_Japan.AL32UTF8"), "Japanese_Japan.AL32UTF8")

  # Language and territory with no character set part at all.
  expect_equal(exploratory:::oracleOCINlsLang("Japanese_Japan"), "Japanese_Japan.AL32UTF8")

  # A territory containing a dot must not confuse the character set split.
  expect_equal(exploratory:::oracleOCINlsLang("A_B.C.JA16SJIS"), "A_B.C.AL32UTF8")
})

test_that("parseOracleOCIAdditionalParams accepts an empty setting", {
  expect_equal(exploratory:::parseOracleOCIAdditionalParams(""), list())
  expect_equal(exploratory:::parseOracleOCIAdditionalParams(NULL), list())
  expect_equal(exploratory:::parseOracleOCIAdditionalParams(NA), list())
  expect_equal(exploratory:::parseOracleOCIAdditionalParams("   "), list())
})

test_that("parseOracleOCIAdditionalParams converts values to the types ROracle expects", {
  # dbConnect wants a logical for prefetch and an integer for stmt_cache. Passing the raw
  # strings through would silently change behaviour, so they are converted here.
  res <- exploratory:::parseOracleOCIAdditionalParams("prefetch=TRUE;stmt_cache=20")
  expect_identical(res$prefetch, TRUE)
  expect_identical(res$stmt_cache, 20L)
  expect_identical(exploratory:::parseOracleOCIAdditionalParams("sysdba=false")$sysdba, FALSE)
  # Written by hand, so tolerate case and spacing.
  expect_identical(exploratory:::parseOracleOCIAdditionalParams(" prefetch = true ")$prefetch, TRUE)
})

test_that("parseOracleOCIAdditionalParams rejects anything dbConnect would silently drop", {
  # ROracle::dbConnect ignores arguments it does not declare, so an unknown key would look
  # like it took effect. Reject it here instead.
  expect_error(exploratory:::parseOracleOCIAdditionalParams("FWC=T"), "Unknown Oracle \\(OCI\\) additional parameter")
  expect_error(exploratory:::parseOracleOCIAdditionalParams("prefetch"), "Use the form key=value")
  expect_error(exploratory:::parseOracleOCIAdditionalParams("prefetch=YES"), "must be TRUE or FALSE")
  expect_error(exploratory:::parseOracleOCIAdditionalParams("prefetch=TRUE;stmt_cache=abc"), "must be a whole number")
})

test_that("parseOracleOCIAdditionalParams requires prefetch for a statement cache", {
  # ROracle only honours stmt_cache in prefetch mode.
  expect_error(exploratory:::parseOracleOCIAdditionalParams("stmt_cache=20"), "requires 'prefetch=TRUE'")
  expect_silent(exploratory:::parseOracleOCIAdditionalParams("prefetch=TRUE;stmt_cache=20"))
})

test_that("oracleOCIPoolKey separates connections that differ only by additional parameters", {
  base <- exploratory:::oracleOCIPoolKey("h", 1521, "SVC", "u", "UTC", 200000, "", "")
  withPrefetch <- exploratory:::oracleOCIPoolKey("h", 1521, "SVC", "u", "UTC", 200000, "", "prefetch=TRUE")
  expect_false(identical(base, withPrefetch))
})

# tam#32708: the Data Catalog download URL carries the API key and the user name.
test_that("append_data_catalog_credentials appends api_key and user_name", {
  base <- "https://exploratory.io/public/api/author/item/data"
  expect_equal(exploratory:::append_data_catalog_credentials(base, "KEY", "Hide Kojima"),
               paste0(base, "?api_key=KEY&user_name=Hide%20Kojima"))
  # an existing query string is continued with &, the api key stays first-come
  expect_equal(exploratory:::append_data_catalog_credentials(paste0(base, "?format=csv"), "KEY", "Ann"),
               paste0(base, "?format=csv&api_key=KEY&user_name=Ann"))
  # no name (NULL, NA, empty, blank): same URL as before the change
  for (name in list(NULL, NA_character_, "", "   ")) {
    expect_equal(exploratory:::append_data_catalog_credentials(base, "KEY", name), paste0(base, "?api_key=KEY"))
  }
  # no token: the name alone is still sent
  expect_equal(exploratory:::append_data_catalog_credentials(base, NULL, "Ann"), paste0(base, "?user_name=Ann"))
  # parameters the URL already has are not repeated
  expect_equal(exploratory:::append_data_catalog_credentials(paste0(base, "?api_key=OLD&user_name=Bob"), "KEY", "Ann"),
               paste0(base, "?api_key=OLD&user_name=Bob"))
  # a parameter whose name only ends in user_name / api_key is not the real one
  parsed <- httr::parse_url(exploratory:::append_data_catalog_credentials(paste0(base, "?my_user_name=x&not_api_key=y"), "KEY", "Ann"))
  expect_equal(parsed$query$user_name, "Ann")
  expect_equal(parsed$query$api_key, "KEY")
})

test_that("append_data_catalog_credentials round-trips a complex user name", {
  name <- "航空 会社 !\"#$%&'()*+, -./:;<=>?@[]^_{|}~ 表"
  url <- exploratory:::append_data_catalog_credentials("https://exploratory.io/public/api/a/b/data", "KEY", name)
  query <- sub("^[^?]*\\?", "", url)
  pairs <- strsplit(query, "&", fixed = TRUE)[[1]]
  # reserved characters of the name must not create extra parameters
  expect_equal(length(pairs), 2)
  expect_equal(utils::URLdecode(sub("^user_name=", "", pairs[2])), name)
})

test_that("append_data_catalog_credentials puts the parameters before a #fragment", {
  base <- "https://exploratory.io/public/api/a/b/data"
  expect_equal(exploratory:::append_data_catalog_credentials(paste0(base, "?format=csv#section"), "KEY", "Ann"),
               paste0(base, "?format=csv&api_key=KEY&user_name=Ann#section"))
  expect_equal(exploratory:::append_data_catalog_credentials(paste0(base, "#top"), "KEY", "Ann"),
               paste0(base, "?api_key=KEY&user_name=Ann#top"))
  same <- paste0(base, "?api_key=OLD&user_name=Bob#x")
  expect_equal(exploratory:::append_data_catalog_credentials(same, "KEY", "Ann"), same)
})

test_that("snowflakeConnectionString selects the authenticator by authMethod", {
  build <- function(...) exploratory:::snowflakeConnectionString("drv", "h.snowflakecomputing.com", 443, "WH", "DB", "user", ...)
  base <- "Driver=drv;Server=h.snowflakecomputing.com;Port=443;WAREHOUSE=WH;Database=DB;UID=user"
  # Username and password (default, and legacy connections with no authMethod).
  expect_equal(build(password = "pw"), paste0(base, ";PWD=pw"))
  expect_equal(build(password = "pw", authMethod = "basic"), paste0(base, ";PWD=pw"))
  # Key-pair.
  expect_equal(
    build(authMethod = "key-pair", secretKeyFile = "/k.p8", secretKeyFilePassword = "kp"),
    paste0(base, ";AUTHENTICATOR=SNOWFLAKE_JWT;PRIV_KEY_FILE=/k.p8;PRIV_KEY_FILE_PWD=kp")
  )
  # SSO: external browser, and never a PWD= entry.
  sso <- build(authMethod = "sso", role = "R", additionalParams = "x=y")
  expect_equal(sso, paste0(base, ";AUTHENTICATOR=externalbrowser;CLIENT_STORE_TEMPORARY_CREDENTIAL=true;role=R;x=y"))
  expect_false(grepl("PWD=", sso))
  # An explicit user setting is respected, not duplicated or overridden.
  sso_off <- build(authMethod = "sso", additionalParams = "client_store_temporary_credential=false")
  expect_equal(sso_off, paste0(base, ";AUTHENTICATOR=externalbrowser;client_store_temporary_credential=false"))
  # Token caching is SSO-only.
  expect_false(grepl("CLIENT_STORE_TEMPORARY_CREDENTIAL", build(password = "pw")))
})

test_that("Snowflake SSO gets a longer login timeout than other auth methods", {
  expect_gt(exploratory:::snowflakeLoginTimeout("sso"), 120)
  expect_equal(exploratory:::snowflakeLoginTimeout("basic"), 10)
  expect_equal(exploratory:::snowflakeLoginTimeout("key-pair"), 10)
  expect_equal(exploratory:::snowflakeLoginTimeout(""), 10)
})

test_that("snowflakeSecretKeyFile maps to the env var only for key-pair on Linux", {
  withr::local_envvar(SNOWFLAKE_SECRET_KEY_FILE = "/env/key.p8")
  on_linux <- Sys.info()["sysname"] == "Linux"
  expect_equal(exploratory:::snowflakeSecretKeyFile("key-pair", "/k.p8"), if (on_linux) "/env/key.p8" else "/k.p8")
  expect_equal(exploratory:::snowflakeSecretKeyFile("key-pair", ""), "")
  expect_equal(exploratory:::snowflakeSecretKeyFile("sso", "/k.p8"), "/k.p8")
  expect_equal(exploratory:::snowflakeSecretKeyFile("basic", "/k.p8"), "/k.p8")
})

test_that("Snowflake pool keys distinguish auth methods and cleanup uses the same key", {
  pool <- exploratory:::connection_pool
  key_args <- list(
    host = "h.snowflakecomputing.com",
    port = 443,
    catalog = "WH",
    databaseName = "DB",
    username = "user",
    timezone = "UTC",
    role = "R",
    additionalParams = "CLIENT_SESSION_KEEP_ALIVE=true"
  )
  basic_key <- do.call(exploratory:::snowflakePoolKey, c(key_args, authMethod = "basic"))
  sso_key <- do.call(exploratory:::snowflakePoolKey, c(key_args, authMethod = "sso"))
  pool[[basic_key]] <- "basic connection"
  pool[[sso_key]] <- "sso connection"
  on.exit({
    keys <- intersect(c(basic_key, sso_key), ls(envir = pool))
    if (length(keys) > 0) rm(list = keys, envir = pool)
  }, add = TRUE)

  expect_false(identical(basic_key, sso_key))
  exploratory::clearDBConnection(
    "snowflake", key_args$host, key_args$port, key_args$databaseName, key_args$username,
    catalog = key_args$catalog, additionalParams = key_args$additionalParams,
    timezone = key_args$timezone, role = key_args$role,
    authMethod = "sso"
  )
  expect_false(exists(sso_key, envir = pool, inherits = FALSE))
  expect_true(exists(basic_key, envir = pool, inherits = FALSE))
})

test_that("Snowflake key-pair cleanup evicts the same key getDBConnection pools under", {
  withr::local_envvar(SNOWFLAKE_SECRET_KEY_FILE = "/env/key.p8")
  pool <- exploratory:::connection_pool
  eff <- exploratory:::snowflakeSecretKeyFile("key-pair", "/ui/key.p8")
  key <- exploratory:::snowflakePoolKey("h", 443, "WH", "DB", "user", "UTC", "", "", "key-pair", eff, "")
  pool[[key]] <- "kp connection"
  on.exit(if (exists(key, envir = pool, inherits = FALSE)) rm(list = key, envir = pool), add = TRUE)
  exploratory::clearDBConnection("snowflake", "h", 443, "DB", "user", catalog = "WH", timezone = "UTC",
                                 authMethod = "key-pair", secretKeyFile = "/ui/key.p8")
  expect_false(exists(key, envir = pool, inherits = FALSE))
})

test_that("within_date_range includes the rows of today for POSIXct (tam#42085)", {
  today <- lubridate::today()
  days <- today - 0:400
  operators <- c("today", "last_7_days", "last_4_weeks", "last_3_months", "last_6_months", "last_12_months",
                 "month_to_date", "quarter_to_date", "year_to_date", "all")
  for (tz in c(Sys.timezone(), "UTC", "America/New_York")) {
    for (time in c("00:00:00", "10:00:00", "23:59:59")) {
      date_times <- as.POSIXct(paste(days, time), tz = tz)
      for (operator in operators) {
        # Same rows as Date column should be selected.
        expect_equal(exploratory::within_date_range(date_times, operator),
                     exploratory::within_date_range(days, operator), info = paste(tz, time, operator))
      }
    }
  }
  # Yesterday and tomorrow are not today.
  others <- as.POSIXct(c(paste(today - 1, "23:59:59"), paste(today + 1, "00:00:00"), NA), tz = Sys.timezone())
  expect_equal(exploratory::within_date_range(others, "today"), c(FALSE, FALSE, NA))
  expect_equal(exploratory::within_date_range(others, "last_7_days"), c(TRUE, FALSE, NA))
})
