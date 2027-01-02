# 2 要因・共変量あり・繰り返しありの正しい値。使えない行を除いたデータで、car / afex と、行列の式の 2 通りで計算する。
# 自社のパッケージは読み込まない。使い方: CHECK_DEPS=<library> Rscript make_expected_multi.R
args0 <- commandArgs(FALSE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", args0, value = TRUE))))
.libPaths(c(strsplit(Sys.getenv("CHECK_DEPS", ""), ":")[[1]], .libPaths())); source(file.path(here, "cases_multi.R"), encoding = "UTF-8"); suppressPackageStartupMessages(loadNamespace("afex"))
n_ok <- 0L
agree <- function(what, a, b, tol = 1e-7) { a <- unname(a); b <- unname(b); if (length(a) != length(b) || any(abs(a - b) > tol * pmax(abs(a), abs(b)) + 1e-9)) stop("検算どうしが合わない: ", what, " ", paste(signif(a, 7), signif(b, 7), sep = "/", collapse = " ")); n_ok <<- n_ok + length(a) }
effects <- function(ss, df, sse, dfe, total) { ms <- sse / dfe; eta <- ss / total; Fv <- (ss / df) / ms
  data.frame(ss = ss, df = df, F = Fv, p = pf(Fv, df, dfe, lower.tail = FALSE), eta2 = eta, peta2 = ss / (ss + sse), cohenf = ifelse(eta < 1, sqrt(eta / (1 - eta)), NA), omega2 = (ss - df * ms) / (total + ms)) }
long <- function(nm, term, e) data.frame(case = nm, term = term, item = names(e), value = formatC(unlist(e), digits = 15, format = "g"))
fixed <- function(nm, kind, d) { s <- if (kind %in% c("two", "twoint")) "b" else "x"; d <- d[complete.cases(d[c("y", "a", s)]), ]; d$a <- factor(d$a); if (s == "b") d$b <- factor(d$b)
  f <- as.formula(paste("y ~ a", if (grepl("int", kind)) "*" else "+", s)); con <- if (s == "b") list(a = "contr.helmert", b = "contr.helmert") else list(a = "contr.helmert")
  m <- lm(f, d, contrasts = con); A <- car::Anova(m, type = "III"); tm <- setdiff(rownames(A), c("(Intercept)", "Residuals")); sse <- A["Residuals", "Sum Sq"]; dfe <- A["Residuals", "Df"]
  # 2 通り目: 計画行列からその項の列を外したときの、残差の 2乗和の増え方
  X <- model.matrix(m); as <- attr(X, "assign"); rss <- function(Z) sum(qr.resid(qr(Z), d$y)^2)
  agree(nm, A[tm, "Sum Sq"], sapply(seq_along(tm), function(j) rss(X[, as != j, drop = FALSE]) - rss(X)), 1e-6); agree(nm, sse, rss(X))
  total <- sum((d$y - sum(d$y) / nrow(d))^2); e <- effects(A[tm, "Sum Sq"], A[tm, "Df"], sse, dfe, total); agree(nm, e$F, A[tm, "F value"]); agree(nm, e$p, A[tm, "Pr(>F)"], 1e-5)
  do.call(rbind, c(lapply(seq_along(tm), function(j) long(nm, tm[j], e[j, ])), list(long(nm, "(Residuals)", data.frame(ss = sse, df = dfe)), long(nm, "(Total)", data.frame(ss = total, df = nrow(d) - 1))))) }
repeated <- function(nm, kind, d) { d <- d[!is.na(d$id), ]; n <- max(d$id); k <- length(unique(d$m)); two <- kind == "rm2"
  # 1 行でも使えない対象者は、対象者ごと外す
  bad <- unique(d$id[is.na(d$y) | (two & is.na(d$g))]); d <- d[!d$id %in% bad, ]; ids <- sort(unique(d$id)); Y <- sapply(sort(unique(d$m)), function(t) { q <- d[d$m == t, ]; q$y[match(ids, q$id)] })
  g <- factor(d$g[match(ids, d$id)]); N <- length(ids); X <- if (two) model.matrix(~g, contrasts.arg = list(g = "contr.sum")) else matrix(1, N, 1); dfe <- N - ncol(X)
  C <- qr.Q(qr(contr.helmert(k))); B <- matrix(1 / sqrt(k), k, 1); E <- function(Z, X) crossprod(qr.resid(qr(X), Z)); tr <- function(M) sum(diag(M))
  drop1 <- function(Z, j) { X0 <- X[, -j, drop = FALSE]; (if (ncol(X0)) tr(E(Z, X0)) else sum(Z^2)) - tr(E(Z, X)) }
  Zb <- Y %*% B; Zw <- Y %*% C; eb <- tr(E(Zb, X)); ew <- tr(E(Zw, X)); S <- E(Zw, X); p <- k - 1; total <- sum((Y - sum(Y) / length(Y))^2)
  gg <- tr(S)^2 / (p * sum(S^2)); hf <- ((dfe + 1) * p * gg - 2) / (p * (dfe - p * gg))
  w <- effects(c(drop1(Zw, 1), if (two) drop1(Zw, 2)), rep(p, 1 + two), ew, dfe * p, total); w$eps_gg <- gg; w$p_gg <- pf(w$F, w$df * gg, dfe * p * gg, lower.tail = FALSE); w$eps_hf <- hf; w$p_hf <- pf(w$F, w$df * min(1, hf), dfe * p * min(1, hf), lower.tail = FALSE)
  q <- data.frame(id = factor(d$id), g = factor(d$g), m = factor(d$m), y = d$y); a <- suppressWarnings(suppressMessages(afex::aov_car(if (two) y ~ g * m + Error(id / m) else y ~ m + Error(id / m), data = q, type = "III")))
  sm <- suppressWarnings(summary(a$Anova)); u <- unclass(sm$univariate.tests); r <- c("m", if (two) "g:m"); agree(nm, w$ss, u[r, "Sum Sq"]); agree(nm, rep(ew, length(r)), u[r, "Error SS"]); agree(nm, w$F, u[r, "F value"]); agree(nm, w$p, u[r, "Pr(>F)"], 1e-5)
  v <- unclass(sm$pval.adjustments); agree(nm, w$eps_gg, v[r, "GG eps"]); agree(nm, w$p_gg, v[r, "Pr(>F[GG])"], 1e-5); agree(nm, w$eps_hf, v[r, "HF eps"], 1e-6); agree(nm, w$p_hf, v[r, "Pr(>F[HF])"], 1e-5)
  out <- lapply(seq_along(r), function(j) long(nm, r[j], w[j, ])); out <- c(out, list(long(nm, "Error(m)", data.frame(ss = ew, df = dfe * p)), long(nm, "(Error)", data.frame(ss = eb, df = dfe))))
  if (two) { b <- effects(drop1(Zb, 2), 1, eb, dfe, total); agree(nm, b$ss, u["g", "Sum Sq"]); agree(nm, b$F, u["g", "F value"]); out <- c(out, list(long(nm, "g", b))) }
  do.call(rbind, out) }
cs <- cases_multi(); r <- do.call(rbind, lapply(names(cs), function(nm) { z <- cs[[nm]]; (if (grepl("^rm", z$kind)) repeated else fixed)(nm, z$kind, z$d) }))
if ("exploratory" %in% loadedNamespaces()) stop("自社のパッケージが読み込まれている")
write.table(r, file.path(here, "expected/42083-multi.tsv"), sep = "\t", quote = FALSE, row.names = FALSE); cat("データ", length(cs), "組、2 通りの計算が一致した値", n_ok, "個、固定した値", nrow(r), "個\n"); print(table(sub("_\\d+$", "", names(cs))))
