# クラスカル・ウォリスの多重比較(両側)のデータ。2〜8 グループ、同順位あり・なし、行数はばらばら
cases_dunn <- function() { out <- list()
  for (i in 1:280) { set.seed(85000L + i); k <- (i - 1) %% 7 + 2; n <- sample(2:40, k, TRUE); ties <- i %% 2 == 0
    y <- unlist(Map(function(n, m) rnorm(n, m, 30), n, rnorm(k, 50, sample(c(0, 10, 40), 1)))); y <- if (ties) base::round(y, -1) else y
    d <- data.frame(y = y, g = rep(paste0("g", sample(1:30, k)), n)); d <- d[sample(nrow(d)), ]; rownames(d) <- NULL
    out[[sprintf("k%d_%s_%03d", k, if (ties) "同順位あり" else "同順位なし", i)]] <- d }
  out }
# 繰り返し(r)ごとにグループの数が違うデータ。補正はその繰り返しの中の組の数でかかる
cases_dunn_repeat <- function() lapply(setNames(1:20, sprintf("rep%02d", 1:20)), function(i) { set.seed(86000L + i)
  do.call(rbind, lapply(1:4, function(r) { k <- c(2, 3, 5, 4)[r]; n <- sample(4:20, k, TRUE); data.frame(r = paste0("R", r), g = rep(paste0("g", 1:k), n), y = base::round(unlist(Map(function(n, m) rnorm(n, m, 20), n, rnorm(k, 50, 20))), i %% 2)) })) })
# 説明変数の型
types_dunn <- function() { set.seed(87000); y <- base::round(rnorm(60, 50, 20) + rep(c(0, 15, 30), 20)); k3 <- rep(1:3, 20); k2 <- rep(1:2, each = 30)
  list("名前に ' - '" = list(y, c("東京 - 西", "東京 - 東", "大阪 - 北 - 1")[k3]), "論理値" = list(y, c(TRUE, FALSE)[k2]), "日付" = list(y, as.Date("2026-12-30") + k3), "日時" = list(y, as.POSIXct("2026-12-30 10:00:00", tz = "UTC") + 86400 * k3),
       "整数" = list(y, c(2L, 10L, 9L)[k3]), "小数" = list(y, c(-1.5, 2, 10.25)[k3]), "因子(使わない水準あり)" = list(y, factor(c("低", "中", "高")[k3], levels = c("低", "中", "高", "無し"))), "順序のある因子" = list(y, factor(c("低", "中", "高")[k3], levels = c("低", "中", "高"), ordered = TRUE)),
       "2 グループの因子" = list(y, factor(c("a - b", "c")[k2])), "空の行あり" = list(replace(y, 5, NA), replace(c("a", "b", "c")[k3], c(1, 8), NA))) }
