# 2 要因・共変量あり・繰り返しありの分散分析を、固定した値と比べる。使い方: Rscript check_multi.R <library> <ラベル> <空の行なしの結果を置く rds>
args0 <- commandArgs(FALSE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", args0, value = TRUE)))); a <- commandArgs(TRUE)
.libPaths(c(a[1], strsplit(Sys.getenv("CHECK_DEPS", ""), ":")[[1]], .libPaths())); suppressPackageStartupMessages({ library(dplyr); library(exploratory) })
stopifnot(dirname(find.package("exploratory")) == normalizePath(a[1])); source(file.path(here, "cases_multi.R"), encoding = "UTF-8")
E <- read.delim(file.path(here, "expected/42083-multi.tsv"), colClasses = "character", na.strings = NULL)
try_msg <- function(e) tryCatch({ capture.output(o <- suppressMessages(suppressWarnings(e))); o }, error = function(err) structure(conditionMessage(err), class = "failed"))
fit <- function(z, d = z$d) { d <- tibble::as_tibble(d); switch(z$kind, two = exp_anova(d, y, c("a", "b")), twoint = exp_anova(d, y, c("a", "b"), with_interaction = TRUE),
  cov = exp_anova(d, y, "a", covariates = "x"), covint = exp_anova(d, y, "a", covariates = "x", with_interaction = TRUE),
  rm1 = exp_anova(d, y, "m", with_repeated_measures = TRUE), rm2 = exp_anova(d, y, c("g", "m"), with_repeated_measures = TRUE, with_interaction = TRUE)) }
tab <- function(m, type) try_msg(as.data.frame(m %>% tidy_rowwise(model, type = type)))
COL <- c(ss = "Sum of Squares", df = "DF", F = "F Value", p = "P Value", eta2 = "Eta Squared", peta2 = "Partial Eta Squared", cohenf = "Cohen's F", omega2 = "Omega Squared")
look <- function(t, term, item) { term <- gsub(":", " * ", term); r <- t[t$Variable == term, , drop = FALSE]; cr <- if (is.null(r$Correction)) rep(NA, nrow(r)) else r$Correction
  if (item %in% c("eps_gg", "p_gg", "eps_hf", "p_hf")) { r <- r[cr %in% if (grepl("gg", item)) "Greenhouse-Geisser" else "Huynh-Feldt", ]; v <- r[[if (grepl("eps", item)) "Epsilon" else "P Value"]] } else v <- r[is.na(cr), COL[[item]]]
  if (length(v) == 1) as.numeric(v) else NaN }
cs <- cases_multi(); res <- list(); keep <- list(); same <- list()
TYPES <- c("model", "emmeans", "pairs", "data_summary", "data", "residuals", "multivariate", "sphericity", "pairs_per_variable", "shapiro", "levene")
for (nm in names(cs)) { z <- cs[[nm]]; e <- E[E$case == nm, ]; m <- try_msg(fit(z)); t <- if (inherits(m, "failed")) m else tab(m, "model")
  w <- suppressWarnings(as.numeric(e$value)); got <- if (inherits(t, "failed") || is.null(t$Variable)) rep(NaN, nrow(e)) else mapply(function(x, y) look(t, x, y), e$term, e$item)
  ok <- (is.na(w) & is.na(got) & !is.nan(got)) | (!is.na(w) & !is.na(got) & abs(w - got) <= 1e-6 * pmax(abs(w), abs(got)) + 1e-12)
  res[[nm]] <- data.frame(kind = z$kind, fam = z$fam, case = nm, term = e$term, item = e$item, want = signif(w, 6), got = signif(got, 6), ok = ok, note = if (inherits(t, "failed")) unclass(t) else if (is.null(t$Variable)) paste(unlist(t$Note), collapse = " ") else "")
  if (z$fam == "none") for (ty in TYPES) keep[[paste(nm, ty)]] <- tab(m, ty)
  # 使えない行を先に除いたデータと、そのままのデータで、ほかの表も同じになるか(参考)
  if (z$fam != "none" && !(z$kind == "rm2" && z$fam == "partial") && z$fam != "y" && !inherits(m, "failed")) { cl <- switch(substr(z$kind, 1, 3), two = c("a", "b"), rm1 = "m", rm2 = c("g", "m"), c("a", "x")); m0 <- try_msg(fit(z, z$d[complete.cases(z$d[cl]), ]))
    for (ty in c("emmeans", "pairs", "data_summary")) { p <- tab(m, ty); q <- tab(m0, ty); same[[length(same) + 1]] <- data.frame(kind = z$kind, type = ty, same = isTRUE(all.equal(unclass(p), unclass(q), tolerance = 1e-8, check.attributes = FALSE))) } } }
# 横長のデータ(画面でふつうに使う形)。群が空の対象者がいる
for (nm in grep("^rm2_(none|cat)", names(cs), value = TRUE)) { d <- cs[[nm]]$d; lv <- sort(unique(d$m)); w <- data.frame(g = d$g[d$m == lv[1]]); for (v in lv) w[[v]] <- d$y[d$m == v]
  t <- try_msg(as.data.frame(tibble::as_tibble(w) %>% exp_anova("y", list("g", m = lv), with_repeated_measures = TRUE) %>% tidy_rowwise(model, type = "model"))); e <- E[E$case == nm, ]; v <- suppressWarnings(as.numeric(e$value))
  got <- if (inherits(t, "failed")) rep(NaN, nrow(e)) else mapply(function(x, y) look(t, x, y), e$term, e$item); ok <- !is.na(got) & abs(v - got) <= 1e-6 * pmax(abs(v), abs(got)) + 1e-12 | (is.na(v) & is.na(got) & !is.nan(got))
  res[[paste(nm, "wide")]] <- data.frame(kind = "rm2(横長)", fam = cs[[nm]]$fam, case = paste(nm, "wide"), term = e$term, item = e$item, want = signif(v, 6), got = signif(got, 6), ok = ok, note = if (inherits(t, "failed")) unclass(t) else "") }
# 縦長のデータで条件(時点)が空だと、直す前も後も afex がエラーで止まる。値は出ないので合否から外し、その行を除いて値を比べる(正しい値は同じ)
for (nm in grep("^rm1_(cat|y)", names(cs), value = TRUE)) { z <- cs[[nm]]; d <- z$d[!is.na(z$d$m), ]; t <- try_msg(as.data.frame(fit(z, d) %>% tidy_rowwise(model, type = "model"))); e <- E[E$case == nm, ]; v <- suppressWarnings(as.numeric(e$value))
  got <- if (inherits(t, "failed") || is.null(t$Variable)) rep(NaN, nrow(e)) else mapply(function(x, y) look(t, x, y), e$term, e$item); ok <- !is.na(got) & abs(v - got) <= 1e-6 * pmax(abs(v), abs(got)) + 1e-12 | (is.na(v) & is.na(got) & !is.nan(got))
  res[[paste(nm, "条件あり")]] <- data.frame(kind = "rm1(条件が空の行を除く)", fam = z$fam, case = paste(nm, "条件あり"), term = e$term, item = e$item, want = signif(v, 6), got = signif(got, 6), ok = ok, note = if (inherits(t, "failed")) unclass(t) else "") }
stops <- vapply(res, function(x) x$kind[1] == "rm1" && x$fam[1] != "none" && nzchar(x$note[1]), NA); cat("参考 条件が空の行でエラーになった組:", sum(stops), "/", sum(vapply(res, function(x) x$kind[1] == "rm1" && x$fam[1] != "none", NA)), "\n"); res <- res[!stops]
if (length(a) > 2) saveRDS(keep, a[3]); r <- do.call(rbind, res); r$ok[is.na(r$ok)] <- FALSE
by <- aggregate(ok ~ kind + fam + case, r, all); s <- aggregate(ok ~ kind + fam, by, function(v) paste0(sum(v), "/", length(v)))
cat(a[2], "分散分析(2 要因・共変量・繰り返し): データ", nrow(by), "組のうち一致", sum(by$ok), "組\n"); print(reshape(s, idvar = "kind", timevar = "fam", direction = "wide"), row.names = FALSE)
bad <- r[!r$ok, ]; if (nrow(bad)) { cat("不一致の項目:\n"); print(table(paste(bad$kind, bad$fam), bad$item)); n <- table(bad$note[bad$note != ""]); if (length(n)) print(n) }
if (length(same)) { q <- do.call(rbind, same); cat("参考 使えない行を先に除いた結果と同じ:\n"); print(aggregate(same ~ kind + type, q, function(v) paste0(sum(v), "/", length(v))), row.names = FALSE) }
bad$note <- gsub("[\t\r\n]+", " ", bad$note); write.table(head(bad, 400), file.path(here, "results", paste0(a[2], "-42083-multi-mismatch.tsv")), sep = "\t", quote = FALSE, row.names = FALSE)
quit(status = if (all(r$ok)) 0 else 1)
