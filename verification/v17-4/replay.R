# わざと間違えたモデルの反例を、本物の R の関数に 1 つずつ流す。
# 使い方: Rscript replay.R <models/run.sh の作業フォルダー> <library> <before|after>
args0 <- commandArgs(FALSE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", args0, value = TRUE)))); a <- commandArgs(TRUE)
.libPaths(c(a[2], strsplit(Sys.getenv("CHECK_DEPS", ""), ":")[[1]], .libPaths())); suppressPackageStartupMessages({ library(dplyr); library(exploratory) })
source(file.path(here, "cases.R"), encoding = "UTF-8"); source(file.path(here, "oracle.R"), encoding = "UTF-8")
quiet <- function(e) { capture.output(o <- suppressMessages(suppressWarnings(e))); o }
traces <- function(m) { l <- readLines(file.path(a[1], m, "out.txt")); i <- grep("^State 1:", l); lapply(i, function(k) { b <- l[(k + 1):(k + 12)]; b <- b[seq_len(which(b == "")[1] - 1)]
  v <- sub("^/\\\\ [a-zA-Z]+ = ", "", b); names(v) <- sub("^/\\\\ ([a-zA-Z]+) = .*", "\\1", b); v }) }
ints <- function(s) as.integer(regmatches(s, gregexpr("-?[0-9]+", s))[[1]])
say <- function(m, n, broke) { ok <- n > 0 && (if (a[3] == "before") broke == n else broke == 0); cat(sprintf("%s: 反例 %d 本を %s に流した。誤りが出た %d 本 -> %s\n", m, n, if (a[3] == "before") "直す前" else "直した後", broke, if (ok) "想定どおり" else "想定と違う")); ok }
ns <- asNamespace("lubridate"); mock <- function(d) { unlockBinding("today", ns); assign("today", function(tzone = "") d, ns) }
zone <- function(o) if (o == 0) "Etc/GMT" else sprintf("Etc/GMT%+d", -6L * o)
at <- function(t) as.POSIXct("2026-12-23", tz = "UTC") + t * 6 * 3600                 # 目盛り 40 が 2027-01-02 0:00 UTC
date_case <- function(v) { u <- as.integer(v[["userOff"]]); k <- as.integer(v[["colOff"]]); Sys.setenv(TZ = zone(u)); td <- as.Date(format(at(as.integer(v[["now"]])), "%Y-%m-%d", tz = zone(u))); mock(td)
  t <- at(as.integer(v[["row"]])); attr(t, "tzone") <- zone(k); list(t = t, td = td, op = gsub('"', "", v[["op"]]), got = isTRUE(quiet(within_date_range(t, gsub('"', "", v[["op"]])))), tz = zone(u)) }
ok <- c()
T <- traces("DateRange-before"); ok <- c(ok, say("DateRange-before(0:00 以外の今日の行が落ちる)", length(T), sum(vapply(T, function(v) { x <- date_case(v); x$got != oracle_range_A(x$t, x$td, x$op) }, NA))))
T <- traces("DateRange-tz"); n <- sum(vapply(T, function(v) { x <- date_case(v); x$got != oracle_range_B(x$t, x$td, x$op, x$tz) }, NA))
cat(sprintf("DateRange-tz: 列と利用者の時間帯が違う反例 %d 本のうち、利用者の時間帯の「今日」と合わない %d 本(参考)\n", length(T), n))
tr <- tibble::as_tibble(train_42087()); m <- quiet(tr %>% build_lm.fast(sales, ad, price, shop, seed = 1)); b <- oracle_coef_42087(tr, "lm")
for (k in c("RowRestore-before", "RowRestore-shifted")) { T <- traces(k); r <- vapply(T, function(v) { bad <- grepl("TRUE", strsplit(v[["bad"]], ",")[[1]]); n <- length(bad)
  d <- tibble::tibble(id = seq_len(n), ad = ifelse(bad, NA_real_, 8 + seq_len(n)), price = 50, shop = "a"); p <- quiet(d %>% add_prediction(m)); w <- oracle_pred_42087(d, b, "lm")
  !(nrow(p) == n && identical(as.integer(p$id), d$id) && identical(is.na(p$predicted_value), is.na(w)) && isTRUE(all.equal(p$predicted_value, w, tolerance = 1e-6))) }, NA)
  ok <- c(ok, say(k, length(T), sum(r))) }
T <- traces("DunnRank-before"); set.seed(1); key <- vapply(T, function(v) paste(v[["val"]], v[["grp"]], v[["order"]]), ""); T <- T[!duplicated(key)]
r <- vapply(T, function(v) { o <- ints(v[["order"]]); d <- data.frame(y = ints(v[["val"]]), g = paste0("g", o[ints(v[["grp"]])])); e <- oracle_dunn(d); q <- quiet(tibble::as_tibble(d) %>% exp_kruskal(y, g) %>% tidy_rowwise(model, type = "pairs"))
  i <- match(paste(e$g1, e$g2), paste(q$`Group 1`, q$`Group 2`)); anyNA(i) || any(abs(q$`Z Value`[i] - e$z) > 1e-8) }, NA)
ok <- c(ok, say("DunnRank-before(文字の順の順位)", length(T), sum(r)))
quit(status = if (all(ok)) 0 else 1)
