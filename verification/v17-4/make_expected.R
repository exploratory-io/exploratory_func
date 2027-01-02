# 正しい値を作る。自社の R パッケージ(exploratory)は読み込まない。2 通り以上の計算が合わなければ止まる。
# 使い方: Rscript make_expected.R   (環境変数 CHECK_AUX に別パッケージの library。無い検算は「無し」と表示する)
args0 <- commandArgs(FALSE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", args0, value = TRUE))))
.libPaths(c(strsplit(Sys.getenv("CHECK_AUX", ""), ":")[[1]], .libPaths()))
source(file.path(here, "cases.R"), encoding = "UTF-8"); source(file.path(here, "oracle.R"), encoding = "UTF-8")
agree <- function(what, a, b, tol = 1e-8) {
  bad <- !(is.na(a) == is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) > tol * pmax(1e-300, abs(a), abs(b)) & abs(a - b) > 1e-13)
  if (any(bad)) stop("検算どうしが合わない: ", what, " ", paste(signif(a[bad], 8), signif(b[bad], 8), sep = "/", collapse = " "))
  tally[[what]] <<- (if (is.null(tally[[what]])) 0 else tally[[what]]) + length(a)
}
tally <- list(); has <- function(p) requireNamespace(p, quietly = TRUE)
num <- function(x) ifelse(is.na(x), "NA", formatC(x, digits = 15, format = "g"))
save_tsv <- function(d, f) write.table(d, file.path(here, "expected", f), sep = "\t", quote = FALSE, row.names = FALSE, fileEncoding = "UTF-8")
one <- function(issue) { switch(issue,
"42083" = {
  rows <- lapply(names(cs <- cases_42083()), function(nm) {
    d <- cs[[nm]]; e <- oracle_anova(d); cc <- d[complete.cases(d), ]
    fit <- lm(y ~ g, data = cc); a <- anova(fit); ow <- oneway.test(y ~ g, data = cc)
    agree("42083 2乗和 = R の anova(lm)", e[c("SSB", "SSW")], a[["Sum Sq"]]); agree("42083 Eta2乗 = R2", e[["eta2"]], summary(fit)$r.squared)
    agree("42083 F・自由度・P = oneway.test", e[c("F", "df1", "df2")], c(ow$statistic, ow$parameter), 1e-7); agree("42083 P", e[["p"]], ow$p.value, 1e-5)
    if (has("effectsize")) { s <- suppressMessages
      agree("42083 Omega2乗 = effectsize", max(0, e[["omega2"]]), s(effectsize::omega_squared(fit, partial = FALSE, ci = NULL))$Omega2)
      agree("42083 Cohen's F = effectsize", e[["cohenf"]], s(effectsize::cohens_f(fit, partial = FALSE, ci = NULL))$Cohens_f) }
    if (has("WAnova")) { st <- aggregate(y ~ g, cc, function(v) c(length(v), mean(v), sd(v)))
      w <- WAnova::welch_anova.test(st$g, st$y[, 1], st$y[, 2], st$y[, 3]); agree("42083 F = WAnova", e[["F"]], w$f_value, 1e-7); agree("42083 参考 AnL = WAnova", e[["alt_omega2_AnL"]], w$omega_sq, 1e-6) }
    data.frame(case = nm, item = names(e), value = num(e)) })
  save_tsv(do.call(rbind, rows), "42083.tsv")
}, "42084" = {
  rows <- lapply(names(cs <- cases_42084()), function(nm) {
    d <- cs[[nm]]; e <- oracle_dunn(d); cc <- d[complete.cases(d), ]
    if (length(unique(cc$g)) == 2) { agree("42084 k=2 は Z^2 = kruskal.test の H", e$z^2, kruskal.test(cc$y, factor(cc$g))$statistic, 1e-7) }
    agree("42084 Holm(教科書) = p.adjust", e$holm_mono, p.adjust(e$none, "holm")); agree("42084 Hochberg(教科書) = p.adjust", e$hochberg_mono, p.adjust(e$none, "hochberg"))
    if (has("rstatix")) { cc$g <- as.character(cc$g); r <- as.data.frame(rstatix::dunn_test(cc, y ~ g, p.adjust.method = "none"))
      i <- match(paste(e$g1, e$g2), paste(r$group1, r$group2)); s <- ifelse(is.na(i), -1, 1); i[is.na(i)] <- match(paste(e$g2, e$g1), paste(r$group1, r$group2))[is.na(i)]
      agree("42084 |Z| = rstatix", abs(e$z), abs(r$statistic[i]), 1e-7); agree("42084 P = rstatix の半分(両側)", e$none, r$p[i] / 2, 1e-6) }
    if (has("dunn.test")) { suppressMessages(capture.output(q <- dunn.test::dunn.test(cc$y, factor(cc$g, levels = sort(unique(as.character(cc$g)))), method = "none", kw = FALSE, table = FALSE)))
      agree("42084 Z = dunn.test(因子)", sort(e$z), sort(q$Z), 1e-7) }
    data.frame(case = nm, e[c("g1", "g2")], lapply(e[-(1:2)], num)) })
  save_tsv(do.call(rbind, rows), "42084.tsv")
}, "42085" = {
  rows <- list()
  for (z in seq_len(nrow(ZONES_42085))) for (td in as.character(TODAYS_42085)) { td <- as.Date(td); r <- rows_42085(td, ZONES_42085$col[z])
    for (op in OPS_42085) { A <- oracle_range_A(r$t, td, op); B <- oracle_range_B(r$t, td, op, ZONES_42085$sys[z])
      if (ZONES_42085$sys[z] == ZONES_42085$col[z]) agree("42085 日付で見た答え = 瞬間で見た答え(同じ時間帯)", A * 1, B * 1)
      dates <- switch(op, today = td, last_7_days = seq(td, by = "-1 day", length.out = 7), last_4_weeks = seq(td, by = "-1 day", length.out = 29), NULL)
      if (!is.null(dates)) agree("42085 日付を 1 日ずつ数えた答え", A * 1, (r$date %in% dates) * 1)
      rows[[length(rows) + 1]] <- data.frame(sys = ZONES_42085$sys[z], col = ZONES_42085$col[z], today = td, op = op, nA = sum(A), nB = sum(B), A = paste(A * 1, collapse = ""), B = paste(B * 1, collapse = "")) } }
  save_tsv(do.call(rbind, rows), "42085.tsv")
}, "42087" = {
  tr <- train_42087(); tr$shop <- factor(tr$shop); b1 <- oracle_coef_42087(tr, "lm"); b2 <- oracle_coef_42087(tr, "glm")
  f1 <- lm(sales ~ ad + price + shop, tr); f2 <- glm(bought ~ ad + price + shop, binomial, tr, control = glm.control(epsilon = 1e-14, maxit = 100))
  rows <- lapply(names(cs <- cases_42087()), function(nm) { d <- cs[[nm]]; p1 <- oracle_pred_42087(d, b1, "lm"); p2 <- oracle_pred_42087(d, b2, "glm")
    s <- d; s$shop <- factor(s$shop, levels = levels(tr$shop))
    agree("42087 線形回帰 = R の predict", p1, unname(predict(f1, s))); agree("42087 ロジスティック = R の predict", p2, unname(predict(f2, s, type = "response")), 1e-7)
    data.frame(case = nm, id = d$id, lm = num(p1), glm = num(p2)) })
  save_tsv(do.call(rbind, rows), "42087.tsv")
}, "42088" = {
  d <- readLines(gzfile(file.path(here, "unicode/emoji-test.txt.gz")), encoding = "UTF-8"); d <- d[grepl("^[0-9A-F]", d)]
  code <- trimws(sub(";.*", "", d)); status <- trimws(sub("#.*", "", sub("^[^;]*;", "", d))); version <- sub(".* E([0-9.]+) .*", "\\1", d)
  # 絵文字 1 つだけの文字列は空になる。キーキャップ(1️⃣ など)は Issue が「残ってよい」としたので別扱い
  save_tsv(data.frame(code = code, status = status, version = version, want = ifelse(grepl("20E3$", code), "keycap", "empty")), "42088.tsv"); tally[["42088 絵文字の並び(Unicode emoji-test)"]] <<- length(code)
}, "42089" = {
  rows <- lapply(seq_len(nrow(PATTERNS_42089)), function(i) do.call(rbind, lapply(c("any", "start", "end"), function(pos) {
    p <- PATTERNS_42089$base[i]; u <- grepl("^\\(\\*UCP\\)", p); q <- sub("^\\(\\*UCP\\)", "", p)
    p <- paste0(if (u) "(*UCP)", if (pos == "start") "^", q, if (pos == "end") "$")
    e <- oracle_extract(TEXT_42089, p)
    if (has("stringi")) { sp <- paste0(if (pos == "start") "^", PATTERNS_42089$stringr[i], if (pos == "end") "$")
      m <- stringi::stri_extract_all_regex(TEXT_42089, gsub("^(\\^?)\\[:(alpha|digit|alnum):\\]", "\\1[[:\\2:]]", sp), omit_no_match = TRUE)
      alt <- vapply(m, function(v) if (length(v) == 1 && is.na(v)) NA_character_ else paste(v, collapse = ", "), "")
      if (!identical(alt, e)) stop("42089 抽出の 2 通りが合わない: ", PATTERNS_42089$target[i], pos); tally[["42089 base R = stringi"]] <<- (if (is.null(tally[["42089 base R = stringi"]])) 0 else tally[["42089 base R = stringi"]]) + length(e) }
    data.frame(target = PATTERNS_42089$target[i], position = pos, row = seq_along(e), is_na = is.na(e), value = ifelse(is.na(e), "", e)) })))
  save_tsv(do.call(rbind, rows), "42089.tsv")
}, "42092" = {
  tr <- train_42092(); P <- oracle_polr(tr)
  m <- MASS::polr(t ~ x + y + cat, data = transform(tr, cat = factor(cat)), control = list(reltol = 1e-16, maxit = 1000))
  if (max(abs(P - predict(m, type = "probs"))) > 1e-4) stop("42092 が MASS::polr と合わない"); tally[["42092 確率 = MASS::polr (差 1e-4 以内)"]] <<- length(P)
  if (has("ordinal")) { o <- ordinal::clm(t ~ x + y + cat, data = tr); q <- predict(o, newdata = tr[c("x", "y", "cat")], type = "prob")$fit
    if (max(abs(P - q)) > 1e-6) stop("42092 が ordinal::clm と合わない"); tally[["42092 確率 = ordinal::clm (記号の無い列名)"]] <<- length(P) }
  save_tsv(data.frame(row = seq_len(nrow(P)), setNames(as.data.frame(apply(P, 2, num)), paste0("p", 1:4)), class = max.col(P, "first")), "42092.tsv")
}) }
want <- commandArgs(TRUE); if (!length(want)) want <- c("42083", "42084", "42085", "42087", "42088", "42089", "42092")
for (i in want) one(i)
if ("exploratory" %in% loadedNamespaces()) stop("自社のパッケージが読み込まれている")
for (k in names(tally)) cat(sprintf("一致 %s: %d 個\n", k, as.integer(tally[[k]])))
cat("別パッケージ:", paste(sapply(c("effectsize", "WAnova", "rstatix", "dunn.test", "ordinal", "stringi"), function(p) paste0(p, "=", if (has(p)) as.character(packageVersion(p)) else "無し")), collapse = " "), "\n")
