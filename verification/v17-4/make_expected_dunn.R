# 両側の P 値と 5 つの補正。手で書いた式、p.adjust、rstatix の 3 通り。自社のパッケージは読み込まない
# 使い方: CHECK_AUX=<rstatix の library>:<依存の library> Rscript make_expected_dunn.R
args0 <- commandArgs(FALSE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", args0, value = TRUE))))
.libPaths(c(strsplit(Sys.getenv("CHECK_AUX", ""), ":")[[1]], .libPaths())); for (f in c("cases.R", "cases_dunn.R", "oracle.R")) source(file.path(here, f), encoding = "UTF-8")
adj <- function(p) { m <- length(p); o <- order(p); u <- order(o); s <- p[o]; i <- seq_len(m)
  data.frame(none = p, bonferroni = pmin(1, m * p), sidak = -expm1(m * log1p(-p)),                                  # 1 - (1 - p)^m を桁落ちなしで
    holm = sapply(i, function(j) min(1, max((m + 1 - seq_len(j)) * s[seq_len(j)])))[u], hochberg = sapply(i, function(j) min(1, min((m + 1 - j:m) * s[j:m])))[u]) }
n <- c(p.adjust = 0, rstatix = 0); near <- function(a, b, t = 1e-9) { if (any(abs(a - b) > t * pmax(a, b) + 1e-300)) stop("検算どうしが合わない"); length(a) }
rs <- requireNamespace("rstatix", quietly = TRUE)
one <- function(nm, d) { d$g <- as.character(d$g); e <- oracle_dunn(d); p <- 2 * pnorm(-abs(e$z)); a <- adj(p); for (m in c("none", "bonferroni", "holm", "hochberg")) n["p.adjust"] <<- n["p.adjust"] + near(a[[m]], p.adjust(p, m))
  if (rs) { cc <- d[complete.cases(d), ]; for (m in c("none", "bonferroni", "holm", "hochberg")) { r <- suppressMessages(as.data.frame(rstatix::dunn_test(cc, y ~ g, p.adjust.method = m))); i <- match(paste(pmin(e$g1, e$g2), pmax(e$g1, e$g2)), paste(pmin(r$group1, r$group2), pmax(r$group1, r$group2))); n["rstatix"] <<- n["rstatix"] + near(a[[m]], r$p.adj[i], 1e-7) } }
  data.frame(case = nm, g1 = e$g1, g2 = e$g2, z = formatC(e$z, digits = 15, format = "g"), lapply(a, formatC, digits = 15, format = "g")) }
a <- cases_dunn(); o <- cases_42084(); r <- cases_dunn_repeat(); r <- unlist(lapply(names(r), function(k) { s <- split(r[[k]][c("y", "g")], r[[k]]$r); names(s) <- paste(k, names(s)); s }), recursive = FALSE); t <- lapply(types_dunn(), function(v) data.frame(y = v[[1]], g = as.character(v[[2]])))
all <- c(a, o, r, t); write.table(do.call(rbind, lapply(names(all), function(k) one(k, all[[k]]))), file.path(here, "expected/42084-two-sided.tsv"), sep = "\t", quote = FALSE, row.names = FALSE, fileEncoding = "UTF-8")
if ("exploratory" %in% loadedNamespaces()) stop("自社のパッケージが読み込まれている"); cat("データ", length(all), "組。一致した値: p.adjust と", n[1], "個、rstatix と", n[2], "個\n")
