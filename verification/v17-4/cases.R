# 検算に使うデータ。base R だけで作る(種は固定)。自社の関数は使わない。
N_RANDOM <- 200L

## ---- #42083 ウェルチの分散分析 ----
cases_42083 <- function() {
  tg <- data.frame(y = datasets::ToothGrowth$len, g = as.character(datasets::ToothGrowth$dose))
  out <- list(
    hand         = data.frame(y = c(1, 2, 3, 4, 6, 8, 7, 8, 9, 12), g = rep(c("A", "B", "C"), c(3, 3, 4))),
    tooth        = tg,
    tooth_div100 = transform(tg, y = y / 100),
    tooth_x1000  = transform(tg, y = y * 1000)
  )
  for (i in seq_len(N_RANDOM)) {
    set.seed(42083000L + i)
    k <- sample(2:5, 1)
    n <- sample(3:30, k, replace = TRUE)
    scale <- 10^sample(-3:6, 1)
    mu <- rnorm(k, 0, sample(c(0, 0.5, 2), 1)); s <- runif(k, 0.3, 4)
    y <- unlist(Map(function(n, m, s) rnorm(n, m, s), n, mu, s))
    if (i %% 3 == 0) y <- base::round(y, 1)                # 同順位
    d <- data.frame(y = (y + 5) * scale, g = rep(LETTERS[seq_len(k)], n))
    d <- d[sample(nrow(d)), ]
    if (i %% 4 == 0) d <- rbind(d, data.frame(y = NA_real_, g = sample(d$g, 3)))  # 目的変数が空
    if (i %% 5 == 0) d <- rbind(d, data.frame(y = (rnorm(3, 9)) * scale, g = NA)) # カテゴリが空
    rownames(d) <- NULL
    fam <- paste0(if (i %% 4 == 0) "_yNA" else "", if (i %% 5 == 0) "_gNA" else "")
    out[[sprintf("rnd%03d%s", i, fam)]] <- d
  }
  out
}

## ---- #42084 クラスカル・ウォリスのペアの比較 ----
METHODS_42084 <- c("none", "bonferroni", "sidak", "holm", "hochberg")
cases_42084 <- function() {
  out <- list(
    issue_1to30 = data.frame(y = 1:30, g = rep(c("A", "B", "C"), each = 10)),
    hand_ties   = data.frame(y = c(1, 2, 2, 10, 10, 11, 2, 100, 200), g = rep(c("A", "B", "C"), each = 3)),
    negative    = data.frame(y = c(-20, -3, -1, 0, 5, 7, 8, 9, 10, 100), g = rep(c("A", "B"), each = 5)),
    dash_names  = data.frame(y = 1:30, g = rep(c("東京 - 西", "東京 - 東", "大阪"), each = 10)),
    int_group   = data.frame(y = c(5, 12, 9, 100, 30, 8, 7, 1, 2, 3, 44, 21), g = rep(c(2L, 10L, 9L), each = 4))
  )
  for (i in seq_len(N_RANDOM)) {
    set.seed(42084000L + i)
    k <- sample(2:5, 1); n <- sample(3:30, k, replace = TRUE)
    y <- unlist(Map(function(n, m) rnorm(n, m, 40), n, rnorm(k, 60, 30)))
    y <- base::round(y, sample(c(-1, 0, 2), 1))            # 桁数・負・同順位を混ぜる
    d <- data.frame(y = y, g = rep(paste0("g", sample(1:20, k)), n))
    d <- d[sample(nrow(d)), ]
    if (i %% 4 == 0) d <- rbind(d, data.frame(y = NA_real_, g = sample(d$g, 3)))
    if (i %% 5 == 0) d <- rbind(d, data.frame(y = c(1, 50, 200), g = NA))
    rownames(d) <- NULL
    fam <- paste0(if (i %% 4 == 0) "_yNA" else "", if (i %% 5 == 0) "_gNA" else "")
    out[[sprintf("rnd%03d%s", i, fam)]] <- d
  }
  out
}

## ---- #42085 日時を今日・過去7日間で絞る ----
# 「今日」の日付を固定して並べる。夏時間の切り替わり日・月末・うるう日を含む。
TODAYS_42085 <- as.Date(c("2027-01-02", "2026-03-08", "2026-11-01", "2028-02-29", "2026-03-31", "2026-05-31"))
OPS_42085 <- c("today", "last_7_days", "last_4_weeks", "last_3_months", "last_6_months", "last_12_months")
# 利用者の時間帯と列の時間帯の組
ZONES_42085 <- data.frame(
  sys = c("Asia/Tokyo", "America/Los_Angeles", "UTC", "Asia/Tokyo", "America/Los_Angeles", "Asia/Tokyo"),
  col = c("Asia/Tokyo", "America/Los_Angeles", "UTC", "UTC",        "UTC",                 "America/Los_Angeles"))
# 列の時間帯で見た日付(今日からのずれ)と時刻
DAYS_42085 <- c(-400, -367:-364, -184:-180, -93:-88, -30:-26, -8:2)
TIMES_42085 <- c("00:00:00", "00:00:01", "04:30:00", "10:00:00", "12:00:00", "15:00:00", "16:30:00", "23:59:59", "23:59:59.9")
rows_42085 <- function(today, col_tz) {
  g <- expand.grid(time = TIMES_42085, d = DAYS_42085, stringsAsFactors = FALSE)
  g$date <- today + g$d
  g$t <- as.POSIXct(paste(g$date, g$time), tz = col_tz, format = "%Y-%m-%d %H:%M:%OS")
  g[!is.na(g$t), ]
}

## ---- #42087 回帰の予測 ----
train_42087 <- function() {
  set.seed(42087)
  n <- 240
  d <- data.frame(ad = rnorm(n, 10, 2), price = rnorm(n, 50, 9), shop = sample(c("a", "b", "c", "d"), n, TRUE),
                  stringsAsFactors = FALSE)
  eff <- c(a = 0, b = 4, c = -3, d = 8)[d$shop]
  d$sales <- as.numeric(100 + 2 * d$ad - 0.3 * d$price + eff + rnorm(n, 0, 5))
  d$bought <- as.logical(rbinom(n, 1, plogis(as.numeric(-2 + 0.3 * d$ad - 0.02 * d$price + eff / 6))))
  d
}
cases_42087 <- function() {
  mk <- function(ad, price, shop) data.frame(id = seq_along(ad), ad = ad, price = price, shop = shop,
                                             memo = paste0("m", seq_along(ad)), stringsAsFactors = FALSE)
  out <- list(
    issue    = mk(c(10, NA, 11, 12, 9, 10), c(50, 40, 60, 55, 45, 50), c("a", "b", "新店", "c", NA, "b")),
    all_ok   = mk(c(10, 11, 12), c(50, 40, 60), c("a", "b", "c")),
    all_bad  = mk(c(NA, 11, 12), c(50, NA, 60), c("a", "b", "新店")),
    first_last = mk(c(NA, 11, 12, 9), c(50, 40, 60, NA), c("a", "b", "c", "d")),
    one_bad  = mk(NA_real_, 50, "a"))
  for (i in seq_len(N_RANDOM)) {
    set.seed(42087000L + i)
    n <- sample(1:40, 1)
    d <- mk(rnorm(n, 10, 2), rnorm(n, 50, 9), sample(c("a", "b", "c", "d"), n, TRUE))
    p <- sample(c(0, .1, .3, .8), 1)
    d$ad[runif(n) < p] <- NA; d$price[runif(n) < p / 2] <- NA
    d$shop[runif(n) < p / 2] <- NA; d$shop[runif(n) < p / 2] <- "新店"
    if (i %% 2 == 0 && n > 2) { j <- sample(n, 2); d[j[2], c("ad", "price", "shop")] <- d[j[1], c("ad", "price", "shop")] } # 同じ値の行
    out[[sprintf("rnd%03d", i)]] <- d
  }
  out
}

## ---- #42092 順序ロジスティック回帰 ----
NAMES_42092 <- c("満足度", "満足度5段階", "満足 度", "満足度(5段階)", "満足度 (5段階)", "満足度%", "satisfaction score",
                 "1st choice", "a-b", "Q1. どう?", "a\"b", "a'b", "if", "c1_", "x:y", "満足度(全角)", "a$b", "#1", "a+b", "log(x)")
PRED_NAMES_42092 <- list(plain = c("x", "y", "cat"), symbol = c("年齢 (歳)", "来店 回数", "地域%"))
train_42092 <- function() {
  set.seed(42092); n <- 400
  x <- rnorm(n); y <- rnorm(n); cat <- sample(c("p", "q", "r"), n, TRUE)
  z <- x - 0.5 * y + c(p = 0, q = 0.8, r = -0.6)[cat] + rlogis(n)
  data.frame(t = factor(as.integer(cut(z, c(-Inf, -1.5, 0, 1.5, Inf))), levels = 1:4, ordered = TRUE), x = x, y = y, cat = cat,
             stringsAsFactors = FALSE)
}

## ---- #42088 絵文字 ----
TEXT_42088 <- data.frame(stringsAsFactors = FALSE, matrix(byrow = TRUE, ncol = 3, c(
  # 入力, 位置, 正しい結果(手で決めた)
  "12-3", "any", "12-3",  "電話 03-1234-5678 \U0001F600", "any", "電話 03-1234-5678 ",  "#1 *重要*", "any", "#1 *重要*",
  "満足度5\U0001F44D", "any", "満足度5",  "\U0001F44D\U0001F3FD", "any", "",  "\U0001F1EF\U0001F1F5です", "any", "です",
  "\u2764\uFE0F好き", "any", "好き",  "\U0001F468\u200D\U0001F469\u200D\U0001F467家族3人", "any", "家族3人",
  "2026/12/31 \U0001F389\U0001F389 10%*2", "any", "2026/12/31  10%*2",  "全角１２３＃＊", "any", "全角１２３＃＊",
  "\U0001F600123", "start", "123",  "123\U0001F600", "start", "123\U0001F600",  "満足度5\U0001F44D", "end", "満足度5",  "\U0001F44D5", "end", "\U0001F44D5",
  "123", "start", "123",  "123", "end", "123",  "", "any", "",  "ABC abc !?", "any", "ABC abc !?")))
names(TEXT_42088) <- c("x", "position", "want")

## ---- #42089 抽出と欠損値 ----
TEXT_42089 <- c("a12b3", NA, "なし", "", "NA", "12", "NA 7", " ", "x@y.jp と z9@w.com", "(東京)と(大阪)", "()", "a1", "1a", "NANA3", "Ünï3", "nan", "0")
# 画面の「抽出する」が作る正規表現(CommandGeneratorBase.js)。base は同じ意味を base R の正規表現で書いたもの
PATTERNS_42089 <- data.frame(stringsAsFactors = FALSE, matrix(byrow = TRUE, ncol = 3, c(
  "alphabets", "[a-zA-Z]+", "[a-zA-Z]+",  "characters", "[:alpha:]+", "(*UCP)[[:alpha:]]+",  "numbers", "[:digit:]+", "(*UCP)[[:digit:]]+",
  "alphanumeric", "[a-zA-Z0-9]+", "[a-zA-Z0-9]+",  "charactersAndNumbers", "[:alnum:]+", "(*UCP)[[:alnum:]]+",
  "email", "([a-zA-Z0-9._-]+@[a-zA-Z0-9._-]+\\.[a-zA-Z0-9._-]+)", "([a-zA-Z0-9._-]+@[a-zA-Z0-9._-]+\\.[a-zA-Z0-9._-]+)")))
names(PATTERNS_42089) <- c("target", "stringr", "base")
# 「文字列型に変換」で変わってはいけないリスト列と、ふつうの列
LISTS_42089 <- list(all_na = NA, na_chr = NA_character_, two_na = c(NA, NA), part_na = c(NA, "b"), empty = character(0), null = NULL,
                    txt_na = "NA", blank = "", num = c(1.5, 2), num_na = c(1, NA), lgl = c(TRUE, NA), one = "a", nested = list("a", 1))
