# Tests for the Japanese text table of the Auto Fit report cells (tam#41427 PRD gap 20).

AUTO_FIT_JA_SOURCES <- c("auto_fit_tidiers.R", "auto_fit_ja.R")

auto_fit_ja_source_path <- function(file) {
  candidates <- c(file.path("R", file), file.path("..", "..", "R", file), system.file("R", file, package = "exploratory"))
  found <- candidates[file.exists(candidates)]
  if (length(found) == 0) NA_character_ else found[[1]]
}

# Every English text the tidiers pass to auto_fit_tr() / tr() as a literal, found by reading the source.
auto_fit_ja_keys_used <- function() {
  keys <- character(0)
  for (file in "auto_fit_tidiers.R") {
    path <- auto_fit_ja_source_path(file)
    if (is.na(path)) next
    lines <- readLines(path, warn = FALSE)
    text <- paste(gsub("\r", "", lines), collapse = "\n")
    # The first string literal after tr( or auto_fit_tr( ; strings may continue on the next line.
    found <- gregexpr("(auto_fit_tr|[^_a-zA-Z.]tr)\\(\\s*\"((\\\\.|[^\"\\\\])*)\"", text, perl = TRUE)[[1]]
    if (found[[1]] == -1) next
    pieces <- regmatches(text, list(found))[[1]]
    literals <- sub("^(auto_fit_tr|[^_a-zA-Z.]tr)\\(\\s*\"", "", pieces, perl = TRUE)
    literals <- sub("\"$", "", literals)
    keys <- c(keys, vapply(literals, function(lit) eval(parse(text = paste0("\"", lit, "\""))), character(1), USE.NAMES = FALSE))
  }
  unique(keys)
}

# The texts the tidiers pass to auto_fit_tr() through a vector or a variable, not a literal.
auto_fit_ja_keys_indirect <- function() {
  c(AUTO_FIT_SETTINGS_ITEMS, unname(AUTO_FIT_FEATURE_KIND_LABELS), AUTO_FIT_ROUNDS_SETTING,
    AUTO_FIT_ROUNDS_CAP_SETTING, "Random Forest", # XGBoost, LightGBM and CatBoost read the same in Japanese.
    AUTO_FIT_RANDOM_SPLITS, "ordered") # The split names shown in the Split value and the date column message.
}

placeholders <- function(text) sort(regmatches(text, gregexpr("\\{[A-Za-z_]+\\}", text))[[1]])

test_that("the tidier source is found and its literal texts are discovered", {
  skip_if(is.na(auto_fit_ja_source_path("auto_fit_tidiers.R")), "R/ source is not available")
  keys <- auto_fit_ja_keys_used()
  expect_gt(length(keys), 40)
  expect_true(all(c("Overfitting", "Test vs CV gap", "Best model", "Kept") %in% keys))
})

test_that("every English text the tidiers use has a Japanese entry", {
  skip_if(is.na(auto_fit_ja_source_path("auto_fit_tidiers.R")), "R/ source is not available")
  needed <- unique(c(auto_fit_ja_keys_used(), auto_fit_ja_keys_indirect()))
  missing <- setdiff(needed, names(AUTO_FIT_JA))
  expect_identical(missing, character(0))
  expect_false(anyDuplicated(names(AUTO_FIT_JA)) > 0)
  expect_true(all(nzchar(AUTO_FIT_JA)))
})

test_that("a Japanese entry has the same placeholders as its English key, and is Japanese", {
  for (key in names(AUTO_FIT_JA)) {
    expect_identical(placeholders(AUTO_FIT_JA[[key]]), placeholders(key), info = key)
    expect_true(grepl("[^ -~]", AUTO_FIT_JA[[key]]), info = key)
  }
})

test_that("the R source of the Japanese text is ASCII only", {
  for (file in AUTO_FIT_JA_SOURCES) {
    path <- auto_fit_ja_source_path(file)
    skip_if(is.na(path), "R/ source is not available")
    bytes <- readBin(path, "raw", file.size(path))
    expect_true(all(bytes < as.raw(128)), info = file)
  }
})

test_that("auto_fit_tr fills placeholders in one pass and falls back to the English text", {
  expect_identical(auto_fit_tr("Seed"), "Seed")
  expect_identical(auto_fit_tr("Seed", "ja"), AUTO_FIT_JA[["Seed"]])
  expect_identical(auto_fit_tr("Not in the table {x}", "ja", x = 3), "Not in the table 3")
  expect_identical(auto_fit_tr("All {used} rows were used.", "en", used = "1,500"), "All 1,500 rows were used.")
  # A value that looks like a placeholder is not filled again, and braces in a column name stay.
  stress <- "col {n} {|}"
  expect_identical(auto_fit_tr("`{column}` has {pct}% of the total importance", "en", column = stress, pct = 60),
                   paste0("`", stress, "` has 60% of the total importance"))
  expect_identical(auto_fit_tr("{model}: {n} of {total} trials failed.", "en", model = "{n}", n = 2, total = 5),
                   "{n}: 2 of 5 trials failed.")
  ja <- auto_fit_tr("{model}: {n} of {total} trials failed.", "ja", model = "XGBoost", n = 2, total = 5)
  expect_match(ja, "^XGBoost: ")
  expect_match(ja, "5")
  expect_false(grepl("[{}]", ja))
  # Numbers are written the way as.character() (and so paste0) writes them.
  expect_identical(auto_fit_tr("{n} candidates failed and are not ranked.", "en", n = 3L), "3 candidates failed and are not ranked.")
  expect_identical(auto_fit_tr("The test score ({test}) is worse than the CV score ({cv}) by more than {pct}%.", "en",
                               test = base::round(0.123456, 2), cv = base::round(0.2, 2), pct = 0.1 * 100),
                   "The test score (0.12) is worse than the CV score (0.2) by more than 10%.")
})

test_that("the Japanese text keeps the agreed words: a CV fold is a fold, a missing flag is a flag, the target is the objective variable", {
  # User decision 2026-12-06 (tam#41427): the fold of a cross validation is "フォールド", never
  # "分割" (that word stays for the train / test split); the target is "目的変数", never "ターゲット".
  fold <- "フォールド"
  expect_match(AUTO_FIT_JA[["Cross validation folds"]], fold, fixed = TRUE)
  expect_false(grepl("分割", AUTO_FIT_JA[["Cross validation folds"]], fixed = TRUE))
  expect_identical(AUTO_FIT_JA[["Missing Flag"]], "欠損フラグ")
  expect_match(AUTO_FIT_JA[["Target Encoding"]], "^目的変数", perl = TRUE)
  expect_false(any(grepl("ターゲット", AUTO_FIT_JA, fixed = TRUE)))
  expect_false(any(grepl("欠損の印", AUTO_FIT_JA, fixed = TRUE)))
  # Every sentence that mentions a fold uses the katakana word, not the split word.
  folds <- AUTO_FIT_JA[grepl("fold", names(AUTO_FIT_JA), ignore.case = TRUE)]
  expect_true(length(folds) > 0)
  expect_false(any(grepl("分割", folds, fixed = TRUE)))
})

test_that("the Japanese text uses the spec words: kept / dropped, the default settings, the random forest", {
  # PRD 12.1: a feature is "\u6b8b\u3057\u305f" (kept) or "\u5916\u3057\u305f" (dropped); the baseline is "\u65e2\u5b9a\u306e\u8a2d\u5b9a" (default settings), never "\u521d\u671f\u8a2d\u5b9a".
  expect_identical(AUTO_FIT_JA[["Kept"]], "\u6b8b\u3057\u305f")
  expect_identical(AUTO_FIT_JA[["Dropped"]], "\u5916\u3057\u305f")
  expect_identical(AUTO_FIT_JA[["Random Forest"]], "\u30e9\u30f3\u30c0\u30e0\u30d5\u30a9\u30ec\u30b9\u30c8")
  expect_false(any(grepl("\u521d\u671f\u8a2d\u5b9a", AUTO_FIT_JA, fixed = TRUE)))
  # The PRD's own sentence for a difference inside the noise.
  noise <- AUTO_FIT_JA[[grep("within the noise", names(AUTO_FIT_JA), value = TRUE)]]
  expect_match(noise, "^\u65e2\u5b9a\u306e\u8a2d\u5b9a\u3068\u306e\u5dee\u306f\u3001\u3070\u3089\u3064\u304d\u306e\u7bc4\u56f2\u3067\u3059")
  expect_match(AUTO_FIT_JA[["All {used} rows were used."]], "^\u3059\u3079\u3066\u306e\u884c")
  # The check that says every candidate saw the same rows is not about missing values.
  expect_false("Missing values" %in% names(AUTO_FIT_JA))
  expect_identical(AUTO_FIT_JA[["Rows evaluated"]], "\u8a55\u4fa1\u306b\u4f7f\u3063\u305f\u884c")
})

test_that("the Japanese text uses the product's terms and full-width parentheses (tam#41427)", {
  values <- unname(AUTO_FIT_JA)
  # The rows the model learns from are トレーニングデータ (never 学習用 / 学習データ); the limit is 時間の上限 (never 時間制限).
  expect_false(any(grepl("学習用|学習データ|時間制限", values)))
  # Half-width parentheses are an English habit: the Japanese report writes （）.
  expect_false(any(grepl("[()]", values)))
  td <- "トレーニングデータ"
  limit <- "時間の上限"
  expect_identical(AUTO_FIT_JA[["Training rows"]], paste0(td, "の行数"))
  expect_identical(AUTO_FIT_JA[["Time limit"]], limit)
  expect_identical(AUTO_FIT_JA[["Time limit (minutes)"]], paste0(limit, "（分）"))
  expect_identical(AUTO_FIT_JA[["Time used (minutes)"]], "使用時間（分）")
  expect_match(AUTO_FIT_JA[["The test rows may differ from the training rows (for example a change over time). Try an order or group split."]], td, fixed = TRUE)
})

test_that("RMSE is a statistic's name and stays English in the Japanese report", {
  expect_identical(auto_fit_tr("RMSE", "ja"), "RMSE")
  expect_identical(AUTO_FIT_MODEL_METRICS_JA[["RMSE"]], "RMSE")
  # The spelled out Japanese name appears nowhere, also not inside a longer text.
  spelled_out <- "\u4e8c\u4e57\u5e73\u5747\u5e73\u65b9\u6839\u8aa4\u5dee"
  expect_false(any(grepl(spelled_out, c(AUTO_FIT_JA, AUTO_FIT_MODEL_METRICS_JA), fixed = TRUE)))
})

test_that("check messages quote scores with 3 decimals, like every score in the report", {
  expect_identical(AUTO_FIT_CHECK_DECIMALS, 3)
  expect_identical(auto_fit_number_text(1.23456, AUTO_FIT_CHECK_DECIMALS), "1.235")
})
