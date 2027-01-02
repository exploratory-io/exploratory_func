# #42083 と同じ原因で直した、2 要因・共変量あり・繰り返しありの分散分析のデータ。base R だけで作る
# fam: none = 空の行なし、cat = 要因が 1 つ空、multi = 複数の列で空、y = 目的変数も空
# partial = 繰り返しありで、対象者の一部の行だけ群が空(縦長のデータ)
FAMS <- c("none", "cat", "multi", "y")
cases_multi <- function() {
  out <- list()
  for (i in 1:120) { set.seed(83000L + i); n <- sample(40:90, 1); ka <- sample(2:4, 1); kb <- sample(2:3, 1); fam <- FAMS[i %% 4 + 1]
    d <- data.frame(a = paste0("a", c(rep(1:ka, kb * 3), sample(ka, n, TRUE))), b = paste0("b", c(rep(1:kb, each = ka * 3), sample(kb, n, TRUE))))
    d$x <- rnorm(nrow(d), 50, 8); d$y <- base::round(20 + 3 * (d$a == "a1") - 4 * (d$b == "b2") + 0.2 * d$x + rnorm(nrow(d), 0, 5), 1) * 10^sample(-2:4, 1)
    kind <- c("two", "twoint", "cov", "covint")[(i - 1) %/% 4 %% 4 + 1]; second <- if (kind %in% c("two", "twoint")) "b" else "x"
    far <- function(j) d$y[j] <<- d$y[j] * 3                                  # 空の行に離れた値を置き、混ざればすぐ分かるようにする
    if (fam != "none") { j <- sample(nrow(d), 4); d$a[j] <- NA; far(j) }
    if (fam %in% c("multi", "y")) { j <- sample(nrow(d), 4); d[[second]][j] <- NA; far(j); j <- sample(nrow(d), 2); d$a[j] <- NA; d[[second]][j] <- NA }
    if (fam == "y") d$y[sample(nrow(d), 3)] <- NA
    out[[sprintf("%s_%s_%03d", kind, fam, i)]] <- list(kind = kind, fam = fam, d = d) }
  for (i in 1:80) { set.seed(84000L + i); n <- sample(10:25, 1); k <- sample(3:4, 1); kind <- if (i %% 2) "rm1" else "rm2"; fam <- c("none", "cat", "partial", "y")[(i - 1) %/% 2 %% 4 + 1]
    s <- rnorm(n, 0, 3); g <- rep(c("u", "v"), length.out = n)
    d <- data.frame(id = rep(1:n, k), g = rep(g, k), m = rep(paste0("t", 1:k), each = n))
    d$y <- base::round(30 + s[d$id] + 2 * (d$m == "t2") + 1.5 * (d$g == "v") * (d$m == "t3") + rnorm(nrow(d), 0, 2), 1) * 10^sample(-1:3, 1)
    if (fam != "none" && kind == "rm1") d <- rbind(d, data.frame(id = NA, g = "u", m = NA, y = max(d$y) * 3))   # 条件が空の、だれの行でもない 1 行
    if (fam == "cat" && kind == "rm2") { j <- d$id %in% sample(n, 2); d$g[j] <- NA; d$y[j] <- d$y[j] * 3 }        # 対象者ごと群が空
    if (fam == "partial" && kind == "rm2") { j <- sample(which(d$id < n), 1); d$g[j] <- NA }                      # 1 行だけ群が空
    if (fam == "y") d$y[sample(n * k, 2)] <- NA
    if (fam == "partial" && kind == "rm1") fam <- "cat"
    out[[sprintf("%s_%s_%03d", kind, fam, i)]] <- list(kind = kind, fam = fam, d = d) }
  out
}
