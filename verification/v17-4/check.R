# 固定した正しい値(expected/)と、library に入れた exploratory の値を比べる。
# 使い方: Rscript check.R <library> <ラベル> <Issue 番号>
args0 <- commandArgs(FALSE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", args0, value = TRUE))))
a <- commandArgs(TRUE); lib <- a[1]; label <- a[2]; issue <- a[3]
.libPaths(c(lib, strsplit(Sys.getenv("CHECK_DEPS", ""), ":")[[1]], .libPaths()))
if (!file.exists(file.path(lib, "exploratory"))) stop("library に exploratory が無い: ", lib)
suppressPackageStartupMessages({ library(dplyr); library(stringr); library(lubridate); library(exploratory) })
stopifnot(dirname(find.package("exploratory")) == normalizePath(lib))
source(file.path(here, "cases.R"), encoding = "UTF-8"); source(file.path(here, "oracle.R"), encoding = "UTF-8")
rd <- function(f) read.delim(file.path(here, "expected", f), quote = "", encoding = "UTF-8", colClasses = "character", na.strings = NULL)
nn <- function(x) { x <- trimws(x); x[x == "NA"] <- NA; as.numeric(x) }
res <- list()
# gate = TRUE は合否に使う項目、FALSE は参考
put <- function(case, item, want, got, gate = TRUE, tol = 1e-7) {
  if (length(got) != length(want)) { ok <- FALSE; want <- paste0("長さ", length(want)); got <- paste0("長さ", length(got)) }
  else if (is.numeric(want) && is.numeric(got)) ok <- (is.na(want) & is.na(got)) | (!is.na(want) & !is.na(got) & abs(want - got) <= tol * pmax(abs(want), abs(got)) + 1e-12)
  else ok <- (is.na(want) & is.na(got)) | (!is.na(want) & !is.na(got) & as.character(want) == as.character(got))
  if (length(ok) == 0) return(invisible())                 # 0 行どうし。行の数は別の項目で見る
  f <- function(x) if (is.numeric(x)) signif(x, 6) else x
  res[[length(res) + 1]] <<- data.frame(case = case, item = item, want = as.character(f(want)), got = as.character(f(got)), ok = ok, gate = gate)
}
quiet <- function(e) { out <- NULL; capture.output(out <- suppressMessages(suppressWarnings(e))); out }
try_msg <- function(e) tryCatch(quiet(e), error = function(err) structure(list(msg = conditionMessage(err)), class = "failed"))
failed <- function(x) inherits(x, "failed")

run <- list(
"42083" = function() {
  E <- rd("42083.tsv"); cs <- cases_42083()
  M <- c(SSB = "Sum of Squares|1", SSW = "Sum of Squares|2", SST = "Sum of Squares|3", ratioB = "SS Ratio|1", ratioW = "SS Ratio|2", MSB = "Mean Square|1",
         eta2 = "Eta Squared|1", peta2 = "Partial Eta Squared|1", cohenf = "Cohen's F|1", omega2 = "Omega Squared|1", F = "F Value|1", df1 = "DF|1", df2 = "DF|2", p = "P Value|1")
  for (nm in names(cs)) { d <- tibble::as_tibble(cs[[nm]]); e <- E[E$case == nm, ]; w <- setNames(nn(e$value), e$item)
    t <- try_msg(d %>% exp_anova(y, g, var.equal = FALSE) %>% tidy_rowwise(model, type = "model"))
    if (failed(t)) { put(nm, "実行", "できる", t$msg); next }
    for (k in names(M)) { p <- strsplit(M[[k]], "\\|")[[1]]; put(nm, k, w[[k]], as.numeric(t[[p[1]]][as.integer(p[2])]), tol = if (k %in% c("p", "F", "df2")) 1e-6 else 1e-7) }
    om <- as.numeric(t[["Omega Squared"]][1]); for (k in grep("^alt_omega2", names(w), value = TRUE)) put(nm, k, w[[k]], om, gate = FALSE)
    # 「等分散を仮定」オンの表。Issue の範囲外
    q <- try_msg(d %>% exp_anova(y, g, var.equal = TRUE) %>% tidy_rowwise(model, type = "model"))
    fam <- if (grepl("gNA", nm)) "カテゴリが空の行あり" else "カテゴリが空の行なし"
    put(nm, paste("等分散オンの Eta2乗", fam), w[["eta2"]], if (failed(q)) q$msg else as.numeric(q[["Eta Squared"]][1]), gate = FALSE)
    cc <- d[complete.cases(d), ]; put(nm, paste("検出力", fam), pwr::pwr.anova.test(k = length(unique(cc$g)), n = min(table(cc$g)), f = w[["cohenf"]], sig.level = 0.05)$power, as.numeric(t$Power[1]), gate = FALSE, tol = 1e-5)
    put(nm, paste("行数", fam), nrow(cc), as.numeric(t$Rows[1]), gate = FALSE)
    # 検出力を指定したときの表
    u <- try_msg(d %>% exp_anova(y, g, var.equal = FALSE, power = 0.8) %>% tidy_rowwise(model, type = "model"))
    if (failed(u)) put(nm, "検出力指定の表", "できる", u$msg) else for (k in c("SSB", "SSW", "SST", "ratioB")) { p <- strsplit(M[[k]], "\\|")[[1]]; put(nm, paste0("検出力指定 ", k), w[[k]], as.numeric(u[[p[1]]][as.integer(p[2])])) } }
},
"42084" = function() {
  E <- rd("42084.tsv"); cs <- cases_42084()
  for (nm in names(cs)) for (m in METHODS_42084) { d <- tibble::as_tibble(cs[[nm]]); e <- E[E$case == nm, ]
    if (m != "none" && grepl("^rnd", nm) && as.integer(substr(nm, 4, 6)) %% 4 != 1) next
    t <- try_msg(d %>% exp_kruskal(y, g, pairs_adjust = m) %>% tidy_rowwise(model, type = "pairs"))
    # 2 グループで Holm・Hochberg を選ぶと dunn.test 1.4.1 自身が落ちる。直す前も同じで Issue の範囲外なので参考にする
    if (failed(t)) { lib_bug <- nrow(e) == 1 && m %in% c("holm", "hochberg"); put(nm, paste(m, if (lib_bug) "実行(2 グループ)" else "実行"), "できる", t$msg, gate = !lib_bug); next }
    k1 <- match(paste(e$g1, e$g2, sep = "|"), paste(t$`Group 1`, t$`Group 2`, sep = "|")); k2 <- match(paste(e$g1, e$g2, sep = "|"), paste(t$`Group 2`, t$`Group 1`, sep = "|"))
    put(nm, paste(m, "ペアの数"), nrow(e), nrow(t)); i <- ifelse(is.na(k1), k2, k1); s <- ifelse(is.na(k1), -1, 1)
    put(nm, paste(m, "ペアの名前"), TRUE, !anyNA(i)); if (anyNA(i)) next
    if (m == "none") put(nm, paste("Z", e$g1, e$g2), nn(e$z), s * t$`Z Value`[i])
    tie <- anyDuplicated(signif(nn(e$none), 9)) > 0
    if (m %in% c("holm", "hochberg") && tie) put(nm, paste(m, "P(同じ P があるので並べて比較)"), sort(nn(e[[m]])), sort(t$`P Value`), tol = 1e-6)
    else put(nm, paste(m, "P"), nn(e[[m]]), t$`P Value`[i], tol = 1e-6)
    if (m %in% c("holm", "hochberg")) put(nm, paste(m, "P(教科書の単調な値)"), nn(e[[paste0(m, "_mono")]]), t$`P Value`[i], gate = FALSE, tol = 1e-6)
    if (m == "none") { cc <- cs[[nm]][complete.cases(cs[[nm]]), ]; k <- kruskal.test(cc$y, factor(cc$g)); h <- quiet(d %>% exp_kruskal(y, g) %>% tidy_rowwise(model, type = "model"))
      put(nm, "検定の H・自由度・P", as.numeric(c(k$statistic, k$parameter, k$p.value)), as.numeric(c(h$`H Value`, h$DF, h$`P Value`))) } }
},
"42085" = function() {
  E <- rd("42085.tsv"); real <- lubridate::today
  mock <- function(f) { ns <- asNamespace("lubridate"); unlockBinding("today", ns); assign("today", f, ns); lockBinding("today", ns) }
  for (i in seq_len(nrow(E))) { e <- E[i, ]; td <- as.Date(e$today); Sys.setenv(TZ = e$sys); mock(function(tzone = "") td); r <- rows_42085(td, e$col)
    bits <- function(s) as.integer(strsplit(s, "")[[1]]); same <- e$sys == e$col
    got <- try_msg(within_date_range(r$t, e$op)); nm <- paste(e$sys, "列", e$col, e$today)
    if (failed(got)) { put(nm, e$op, "できる", got$msg); next }
    got <- as.integer(got); d <- which(got != bits(e$A)); put(nm, paste(e$op, "列の時間帯の日付で数えた行"), paste(e$nA, "行、ずれ 0"), paste(sum(got), "行、ずれ", length(d)))
    if (!same) put(nm, paste(e$op, "利用者の時間帯の 0:00 で数えた行"), paste(e$nB, "行、ずれ 0"), paste(sum(got), "行、ずれ", sum(got != bits(e$B))), gate = FALSE)
    dd <- quiet(within_date_range(r$date, e$op)); put(nm, paste(e$op, "日付の列と同じ"), 0, sum(got != as.integer(dd)))
    if (length(d)) put(nm, paste(e$op, "ずれた行の例"), "", paste(format(r$t[head(d, 3)], "%m-%d %H:%M:%S"), collapse = " "), gate = FALSE) }
  mock(real)
  # 本物の今日。置き換え無しで、実際の時計で流す
  for (tz in c("Asia/Tokyo", "America/Los_Angeles", "Pacific/Kiritimati", "Pacific/Pago_Pago", "UTC")) { Sys.setenv(TZ = tz); td <- Sys.Date(); td <- as.Date(format(Sys.time(), "%Y-%m-%d"))
    r <- rows_42085(td, tz); f <- tibble::tibble(t = c(r$t, as.POSIXct(NA)))
    for (op in OPS_42085) put(paste("本物の今日", tz), op, sum(oracle_range_A(r$t, td, op)), nrow(quiet(f %>% filter(within_date_range(t, op)))))
    ten <- tibble::tibble(t = as.POSIXct(paste(td - 6:0, "10:00:00"), tz = tz)); put(paste("本物の今日", tz), "Issue の例 今日・過去7日間", c(1, 7), c(nrow(quiet(ten %>% filter(within_date_range(t, "today")))), nrow(quiet(ten %>% filter(within_date_range(t, "last_7_days"))))))
    nt <- tibble::tibble(t = as.POSIXct(format(r$t, "%Y-%m-%d %H:%M:%S")))                     # 時間帯の付いていない列
    for (op in OPS_42085) put(paste("本物の今日", tz), paste(op, "時間帯なしの列"), sum(oracle_range_A(r$t, td, op)), nrow(quiet(nt %>% filter(within_date_range(t, op)))))
    for (op in c("month_to_date", "quarter_to_date", "year_to_date", "all")) { a <- try_msg(f %>% filter(within_date_range(t, op)) %>% nrow()); b <- quiet(tibble::tibble(t = c(r$date, as.Date(NA))) %>% filter(within_date_range(t, op)) %>% nrow())
      put(paste("本物の今日", tz), paste(op, "日付の列と同じ行数(Issue の範囲外)"), b, if (failed(a)) a$msg else a, gate = FALSE) } }
},
"42087" = function() {
  E <- rd("42087.tsv"); tr <- tibble::as_tibble(train_42087()); cs <- cases_42087()
  ms <- list(lm = quiet(tr %>% build_lm.fast(sales, ad, price, shop, seed = 1)), glm = quiet(tr %>% build_lm.fast(bought, ad, price, shop, model_type = "glm", family = "binomial", link = "logit", seed = 1)))
  tf <- transform(as.data.frame(tr), shop = factor(shop)); base_fit <- list(lm = lm(sales ~ ad + price + shop, tf), glm = glm(bought ~ ad + price + shop, binomial, tf))
  for (k in names(ms)) for (nm in names(cs)) { d <- tibble::as_tibble(cs[[nm]]); w <- nn(E[E$case == nm, k]); t <- try_msg(d %>% add_prediction(ms[[k]]))
    if (failed(t)) { put(nm, paste(k, "実行"), "できる", t$msg); next }
    put(nm, paste(k, "行の数"), nrow(d), nrow(t)); put(nm, paste(k, "行の並び(id)"), paste(d$id, collapse = ","), paste(t$id, collapse = ","))
    pc <- if (k == "glm") "predicted_probability" else "predicted_value"; stopifnot(pc %in% names(t))
    put(nm, paste(k, "予測値"), w[match(t$id, d$id)], as.numeric(t[[pc]]), tol = 1e-6)          # 残った行の値は正しいか
    if (nrow(t) == nrow(d)) put(nm, paste(k, "空の行は予測できない行だけ"), is.na(w), is.na(t[[pc]]))
    s <- d; s$shop <- factor(s$shop, levels = c("a", "b", "c", "d")); ok <- which(!is.na(w)); se <- rep(NA_real_, nrow(d))   # 標準誤差も同じ行に付くか
    if (length(ok)) se[ok] <- predict(base_fit[[k]], s[ok, ], se.fit = TRUE)$se.fit
    put(nm, paste(k, "標準誤差"), se[match(t$id, d$id)], as.numeric(t$standard_error), tol = 1e-5)
    if (nrow(t) == nrow(d)) for (cn in c("memo", "ad", "price")) put(nm, paste(k, "元の列", cn), d[[cn]], t[[cn]])
    if (nrow(t) == nrow(d)) put(nm, paste(k, "元の列 shop(学習に無い名前も残るか)"), d$shop, as.character(t$shop), gate = FALSE) }
  rf <- quiet(tr %>% exp_rpart(sales, ad, price, shop)); rr <- quiet(tr %>% calc_feature_imp(sales, ad, price, shop))
  for (x in list(list("決定木", rf), list("ランダムフォレスト", rr))) { t <- try_msg(tibble::as_tibble(cs$issue) %>% add_prediction(x[[2]])); put("issue", paste(x[[1]], "行の数(比較用)"), 6, if (failed(t)) t$msg else nrow(t), gate = FALSE)
    if (!failed(t)) put("issue", paste(x[[1]], "3 行目の店の名前(比較用)"), "新店", as.character(t$shop)[match(3, t$id)], gate = FALSE) }
},
"42088" = function() {
  for (i in seq_len(nrow(TEXT_42088))) with(TEXT_42088[i, ], put(x, position, want, exploratory::str_remove_emoji(x, position = position)))
  E <- rd("42088.tsv"); s <- vapply(strsplit(E$code, " "), function(h) intToUtf8(strtoi(h, 16L)), ""); got <- exploratory::str_remove_emoji(s); k <- E$want == "keycap"
  left <- function(x) vapply(x, function(v) paste(sprintf("%04X", utf8ToInt(v)), collapse = " "), "", USE.NAMES = FALSE)
  # stringi の ICU が知らない新しい絵文字は、直しと関係なく残る。Unicode の版で分けて数える
  known <- as.numeric(E$version) <= as.numeric(stringi::stri_info()$Unicode.version)
  for (kn in c(TRUE, FALSE)) for (st in unique(E$status)) { j <- which(!k & E$status == st & known == kn); if (!length(j)) next
    nm <- paste("絵文字", st, if (kn) "(ICU が知っている版まで)" else "(ICU より新しい版)"); put(nm, paste0(if (kn) "消えた数" else "新しい絵文字の消えた数", " / ", length(j)), length(j), sum(got[j] == ""), gate = kn)
    b <- j[got[j] != ""]; if (length(b)) put(nm, "残る例(元の符号 -> 残り)", "", paste(head(paste0(E$code[b], " -> ", left(got[b])), 8), collapse = "; "), gate = FALSE) }
  put("キーキャップ", "結果の例(1️⃣)", "", left(got[E$code == "0031 FE0F 20E3"]), gate = FALSE)
  f <- readLines(gzfile(file.path(here, "unicode/emoji-data.txt.gz"))); f <- f[grepl("^[0-9A-F]", f)]; rng <- trimws(sub(";.*", "", f)); pr <- trimws(sub("#.*", "", sub("^[^;]*;", "", f)))
  cp <- function(p) unlist(lapply(strsplit(rng[pr == p], "..", fixed = TRUE), function(h) { h <- strtoi(h, 16L); if (length(h) == 2) h[1]:h[2] else h }))
  emo <- union(setdiff(cp("Emoji"), c(0x23, 0x2A, 0x30:0x39)), cp("Extended_Pictographic")); all <- setdiff(c(1:0xD7FF, 0xE000:0x1FFFF), emo)
  ch <- vapply(all, intToUtf8, ""); bad <- all[exploratory::str_remove_emoji(ch) != ch]; put("絵文字でない文字 1 字ずつ", paste0("消えた数 / ", length(all)), 0, length(bad))
  if (length(bad)) put("絵文字でない文字 1 字ずつ", "消えた文字", "", paste(sprintf("%04X", head(bad, 20)), collapse = " "), gate = FALSE)
  emo <- intersect(emo, c(1:0xD7FF, 0xE000:0x1FFFF)); put("絵文字 1 字ずつ", paste0("消えた数 / ", length(emo)), length(emo), sum(exploratory::str_remove_emoji(vapply(emo, intToUtf8, "")) == ""), gate = FALSE)
  put("空の値", "any", NA_character_, exploratory::str_remove_emoji(NA_character_))
},
"42089" = function() {
  E <- rd("42089.tsv"); d <- tibble::tibble(x = TEXT_42089)
  forms <- list(mutate = function(p) d %>% mutate(n = list_to_text(str_extract_all(x, p))),
                same_col = function(p) d %>% mutate(x = list_to_text(str_extract_all(x, p))) %>% rename(n = x),
                stringr_prefix = function(p) d %>% mutate(n = exploratory::list_to_text(stringr::str_extract_all(x, p))),
                regex = function(p) d %>% mutate(n = list_to_text(str_extract_all(x, regex(p, ignore_case = TRUE)))),
                across = function(p) d %>% mutate(across(x, ~ list_to_text(str_extract_all(.x, p)), .names = "n")),
                mutate_at = function(p) d %>% mutate_at(vars(x), list(~ list_to_text(str_extract_all(., p)))) %>% rename(n = x),
                grouped = function(p) d %>% mutate(k = row_number() %% 2) %>% group_by(k) %>% mutate(n = list_to_text(str_extract_all(x, p))) %>% ungroup())
  for (i in seq_len(nrow(PATTERNS_42089))) for (pos in c("any", "start", "end")) { t <- PATTERNS_42089$target[i]; e <- E[E$target == t & E$position == pos, ]; w <- ifelse(e$is_na == "TRUE", NA_character_, e$value)
    p <- paste0(if (pos == "start") "^", PATTERNS_42089$stringr[i], if (pos == "end") "$")
    for (f in names(forms)) { g <- try_msg(forms[[f]](p)$n); put(paste(t, pos), paste("書き方", f), w, if (failed(g)) rep(paste("エラー", g$msg), length(w)) else g) } }
  w <- c("東京, 大阪", NA, ""); y <- c("(東京)と(大阪)", NA, "なし")
  g <- try_msg(tibble::tibble(x = y) %>% mutate(n = list_to_text(str_extract_inside(x, "(", ")", all = TRUE, include_special_chars = FALSE)))); put("かっこの中", "str_extract_inside", w, if (failed(g)) rep(g$msg, 3) else g$n)
  g <- try_msg(tibble::tibble(x = c("http://a.jp", NA, "b")) %>% mutate(n = paste(str_extract_url(x), collapse = " "))); put("URL", "画面の式 paste(str_extract_url(列), collapse = ' ')", c("http://a.jp", NA, ""), if (failed(g)) rep(g$msg, 3) else g$n, gate = FALSE)
  f <- tibble::tibble(x = factor(c("a1", NA))) %>% mutate(n = list_to_text(str_extract_all(x, "[:digit:]+"))); put("因子の列", "mutate", c("1", NA), f$n)
  # 「文字列型に変換」は今の結果のまま。欠損値は "NA" の文字になる(定義: 要素を ", " でつなぐ)
  L <- tibble::tibble(l = unname(LISTS_42089)); w <- vapply(LISTS_42089, function(v) paste(ifelse(is.na(v), "NA", as.character(v)), collapse = ", "), "", USE.NAMES = FALSE)
  L2 <- d %>% mutate(l = str_extract_all(x, "[:digit:]+")); w2 <- ifelse(is.na(TEXT_42089), "NA", E$value[E$target == "numbers" & E$position == "any"])
  conv <- list(mutate = function(q) q %>% mutate(l = list_to_text(l)), across = function(q) q %>% mutate(across(l, list_to_text)), mutate_at = function(q) q %>% mutate_at(vars(l), list(~ list_to_text(.))),
               sep = function(q) q %>% mutate(l = gsub("|", ", ", list_to_text(l, sep = "|"), fixed = TRUE)))
  for (f in names(conv)) { put("型変換 リスト列", f, w, conv[[f]](L)$l); put("型変換 前のステップで抽出したリスト列", f, w2, conv[[f]](L2)$l) }
  V <- tibble::tibble(chr = c("NA", NA, ""), num = c(1.5, NA, 3), lgl = c(TRUE, NA, FALSE), fct = factor(c("b", NA, "a")), dt = as.Date(c("2027-01-02", NA, "2026-12-31")))
  put("型変換 as.character", "一括", unlist(lapply(as.list(V), base::as.character), use.names = FALSE), unlist(as.list(V %>% mutate(across(everything(), as.character))), use.names = FALSE))
  g <- try_msg(d[0, ] %>% mutate(n = list_to_text(str_extract_all(x, "[:digit:]+")))); put("0 行", "行の数", 0, if (failed(g)) g$msg else nrow(g))
},
"42092" = function() {
  E <- rd("42092.tsv"); P <- sapply(E[paste0("p", 1:4)], nn); tr <- train_42092(); cl <- E$class
  for (pn in names(PRED_NAMES_42092)) for (nm in NAMES_42092) { d <- tibble::as_tibble(tr); names(d) <- c(nm, PRED_NAMES_42092[[pn]]); cs <- paste0(nm, " / 説明変数 ", pn)
    m <- try_msg(rlang::inject(build_polr(d, !!rlang::sym(nm), !!!rlang::syms(PRED_NAMES_42092[[pn]])))); if (failed(m)) { put(cs, "学習", "できる", m$msg); next }
    # 比べるのは全 400 行 x 4 カテゴリ。差の最大で見る
    for (w in c("目的変数あり", "目的変数なし")) { nd <- as.data.frame(d); if (w == "目的変数なし") nd <- nd[-1]
      q <- try_msg(exploratory:::clm_predict(m$model[[1]], nd)); if (failed(q)) put(cs, paste("確率", w), "差 1e-5 以内", q$msg) else put(cs, paste("確率", w), "差 1e-5 以内", if (all(dim(q) == dim(P)) && max(abs(as.matrix(q) - P)) < 1e-5) "差 1e-5 以内" else "ずれ")
      q <- try_msg(exploratory:::clm_predict(m$model[[1]], nd, type = "class")); put(cs, paste("カテゴリ", w), 0, if (failed(q)) q$msg else sum(as.integer(as.character(unlist(q))) != cl)) }
    q <- try_msg(exploratory:::clm_predict(m$model[[1]], NULL, type = "class")); put(cs, "新しいデータなしのカテゴリ", 0, if (failed(q)) q$msg else sum(as.integer(as.character(unlist(q))) != cl))
    g <- try_msg(broom::augment(m$model[[1]], newdata = as.data.frame(d))); put(cs, "augment の確率", "差 1e-5 以内", if (failed(g)) g$msg else if (max(abs(as.matrix(g[paste0("predicted_probability_", 1:4)]) - P)) < 1e-5) "差 1e-5 以内" else "ずれ") }
})
run[[issue]]()
r <- do.call(rbind, res); r$ok[is.na(r$ok)] <- FALSE; dir.create(file.path(here, "results"), FALSE)
bad <- r[!r$ok, ]; one <- function(x) gsub("[\t\r\n]+", " ", x)
bad$case <- one(bad$case); bad$item <- one(bad$item); bad$want <- one(bad$want); bad$got <- one(bad$got)
write.table(head(bad[order(!bad$gate), ], 400), file.path(here, "results", paste0(label, "-", issue, "-mismatch.tsv")), sep = "\t", quote = FALSE, row.names = FALSE, fileEncoding = "UTF-8")
gt <- r[r$gate, ]; cat(sprintf("%s #%s 合否の項目 %d / 一致 %d / 不一致 %d (データ %d 組のうち %d 組で不一致)\n", label, issue, nrow(gt), sum(gt$ok), sum(!gt$ok), length(unique(gt$case)), length(unique(gt$case[!gt$ok]))))
key <- sub("^(Z|Z .*)$", "Z", gt$item); t <- table(key, gt$ok); for (k in rownames(t)) if ("FALSE" %in% colnames(t) && t[k, "FALSE"] > 0) cat("   不一致", k, t[k, "FALSE"], "/", sum(t[k, ]), "\n")
rr <- r[!r$gate, ]; if (nrow(rr)) { t <- table(sub("^(Z .*)$", "Z", rr$item), factor(rr$ok, c(FALSE, TRUE))); for (k in rownames(t)) cat("   参考", k, "一致", t[k, "TRUE"], "/", sum(t[k, ]), "\n") }
quit(status = if (all(gt$ok)) 0 else 1)
