# 正しい値。定義から base R で書き下ろす。自社の関数は呼ばない。
## 出典
# 2乗和・Eta2乗: 一元配置の分解 SST = SSB + SSW (重み無し)。Eta2乗 = SSB/SST。
#   Cohen (1988) Statistical Power Analysis, 8章: f = sqrt(eta2/(1-eta2))。
#   Omega2乗 = (SSB - dfb*MSW)/(SST + MSW)、MSW = SSW/(N-k) (Hays; Kroes & Finley, doi:10.1037/met0000581)。
# ウェルチの F: Welch (1951) Biometrika 38。R の oneway.test と WAnova 0.4.0 も同じ式。
# ダンの検定: Dunn (1964) Technometrics 6(3), doi:10.1080/00401706.1964.10490181。
oracle_anova <- function(d) {
  d <- d[!is.na(d$y) & !is.na(d$g), ]
  y <- d$y; g <- as.character(d$g); N <- length(y); gs <- sort(unique(g)); k <- length(gs)
  n <- sapply(gs, function(a) sum(g == a)); m <- sapply(gs, function(a) sum(y[g == a]) / sum(g == a))
  gm <- sum(y) / N
  ssb <- sum(n * (m - gm)^2); ssw <- sum((y - m[g])^2); sst <- sum((y - gm)^2)
  v <- sapply(gs, function(a) sum((y[g == a] - m[[a]])^2) / (sum(g == a) - 1))
  w <- n / v; mw <- sum(w * m) / sum(w)
  lam <- sum((1 - w / sum(w))^2 / (n - 1))
  Fw <- (sum(w * (m - mw)^2) / (k - 1)) / (1 + 2 * (k - 2) * lam / (k^2 - 1)); df2 <- (k^2 - 1) / (3 * lam)
  msw <- ssw / (N - k); msw_welch <- ssw / df2; eta <- ssb / sst
  c(SSB = ssb, SSW = ssw, SST = sst, ratioB = eta, ratioW = ssw / sst, MSB = ssb / (k - 1), eta2 = eta, peta2 = ssb / (ssb + ssw),
    cohenf = sqrt(eta / (1 - eta)), omega2 = (ssb - (k - 1) * msw) / (sst + msw),
    F = Fw, df1 = k - 1, df2 = df2, p = pf(Fw, k - 1, df2, lower.tail = FALSE),
    # 参考: 定義がほかにもある値。合否に使わず、どの定義に当たるかを見る
    alt_omega2_welchdf = (ssb - (k - 1) * msw_welch) / (sst + msw_welch),
    alt_omega2_kirk = (Fw - 1) * (k - 1) / ((k - 1) * (Fw - 1) + N),
    alt_omega2_AnL = (Fw - 1) / ((df2 + 1) / (k - 1) + Fw),
    alt_eta2_fromF = Fw * (k - 1) / (Fw * (k - 1) + df2))
}

oracle_dunn <- function(d) {
  d <- d[!is.na(d$y) & !is.na(d$g), ]
  y <- d$y; g <- as.character(d$g); N <- length(y)
  r <- sapply(y, function(v) sum(y < v) + (sum(y == v) + 1) / 2)      # 数の大小だけで決めた順位
  tie <- sum(sapply(unique(y), function(v) { t <- sum(y == v); t^3 - t }))
  s2 <- N * (N + 1) / 12 - tie / (12 * (N - 1))
  pr <- t(combn(sort(unique(g)), 2))
  z <- apply(pr, 1, function(p) (mean(r[g == p[1]]) - mean(r[g == p[2]])) / sqrt(s2 * (1 / sum(g == p[1]) + 1 / sum(g == p[2]))))
  p <- pnorm(-abs(z)); m <- length(p); o <- order(p); ro <- order(o)
  # dunn.test と同じ片側の P 値。Holm・Hochberg は 1 段ずつの値(raw)と、教科書の単調な値(mono)の 2 つを持つ
  raw <- pmin(1, p[o] * (m + 1 - seq_len(m)))
  data.frame(g1 = pr[, 1], g2 = pr[, 2], z = z, none = p, bonferroni = pmin(1, p * m), sidak = pmin(1, 1 - (1 - p)^m),
             holm = raw[ro], hochberg = raw[ro], holm_mono = cummax(raw)[ro], hochberg_mono = rev(cummin(rev(raw)))[ro])
}

# その月に同じ日が無いときは月末にそろえる(日付の列の今の動きと同じ)
minus_months <- function(d, k) {
  p <- as.POSIXlt(d); tot <- (p$year + 1900) * 12 + p$mon - k; y <- tot %/% 12; m <- tot %% 12
  last <- as.integer(format(as.Date(sprintf("%d-%02d-01", y + (m == 11), (m + 1) %% 12 + 1)) - 1, "%d"))
  as.Date(sprintf("%d-%02d-%02d", y, m + 1, min(p$mday, last)))
}
range_start <- function(today, op) switch(op, today = today, last_7_days = today - 6, last_4_weeks = today - 28,
  last_3_months = minus_months(today, 3), last_6_months = minus_months(today, 6), last_12_months = minus_months(today, 12))
# 定義A: 列の時間帯で見た日付が、今日までの範囲に入るか(Issue の書き方)
oracle_range_A <- function(t, today, op) { d <- as.Date(format(t, "%Y-%m-%d")); d >= range_start(today, op) & d <= today }
# 定義B: その瞬間が、利用者の時間帯の 0:00 から次の 0:00 までに入るか。同じ時間帯なら A と同じになる
oracle_range_B <- function(t, today, op, sys_tz) {
  lo <- as.POSIXct(paste(range_start(today, op), "00:00:00"), tz = sys_tz)
  hi <- as.POSIXct(paste(today + 1, "00:00:00"), tz = sys_tz)
  as.numeric(t) >= as.numeric(lo) & as.numeric(t) < as.numeric(hi)
}

# 係数は正規方程式 / ニュートン法で求める。予測できない行は NA
design_42087 <- function(d) cbind(1, d$ad, d$price, d$shop == "b", d$shop == "c", d$shop == "d")
oracle_coef_42087 <- function(tr, kind) {
  X <- design_42087(tr)
  if (kind == "lm") return(solve(crossprod(X), crossprod(X, tr$sales)))
  b <- rep(0, ncol(X)); y <- as.numeric(tr$bought)
  for (i in 1:50) { p <- 1 / (1 + exp(-X %*% b)); b <- b + solve(crossprod(X, X * as.vector(p * (1 - p))), crossprod(X, y - p)) }
  b
}
oracle_pred_42087 <- function(nw, b, kind) {
  ok <- is.finite(nw$ad) & is.finite(nw$price) & nw$shop %in% c("a", "b", "c", "d")
  out <- rep(NA_real_, nrow(nw)); if (any(ok)) out[ok] <- design_42087(nw[ok, ]) %*% b
  if (kind == "glm") 1 / (1 + exp(-out)) else out
}

# 比例オッズ: P(Y<=j) = logit^-1(theta_j - x'beta)。最尤を Fisher 情報付きの自前のニュートン法で解く
oracle_polr <- function(tr) {
  X <- cbind(tr$x, tr$y, tr$cat == "q", tr$cat == "r") * 1; y <- as.integer(tr$t); J <- nlevels(tr$t)
  probs <- function(par, X) { th <- par[1:(J - 1)]; e <- as.vector(X %*% par[-(1:(J - 1))]); cum <- cbind(0, sapply(th, function(a) plogis(a - e)), 1); cum[, -1, drop = FALSE] - cum[, -(J + 1), drop = FALSE] }
  grad <- function(par) { th <- c(-Inf, par[1:(J - 1)], Inf); e <- as.vector(X %*% par[-(1:(J - 1))]); hi <- th[y + 1] - e; lo <- th[y] - e
    d <- plogis(hi) - plogis(lo); fh <- dlogis(hi); fl <- dlogis(lo)
    c(sapply(1:(J - 1), function(j) sum((fh * (y == j) - fl * (y == j + 1)) / d)), -colSums(X * (fh - fl) / d)) }
  par <- c(qlogis(cumsum(tabulate(y, J))[1:(J - 1)] / length(y)), rep(0, ncol(X)))
  for (it in 1:60) { g <- grad(par); H <- sapply(seq_along(par), function(j) { h <- 1e-5; e <- replace(0 * par, j, h); (grad(par + e) - grad(par - e)) / (2 * h) })
    step <- solve(H, g); par <- par - step; if (max(abs(step)) < 1e-10) break }
  probs(par, X)
}

oracle_extract <- function(x, base_pattern) {
  vapply(x, function(s) if (is.na(s)) NA_character_ else paste(regmatches(s, gregexpr(base_pattern, s, perl = TRUE))[[1]], collapse = ", "), "", USE.NAMES = FALSE)
}
