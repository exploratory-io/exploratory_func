# ペアの比較の P 値: 渡した版の値と、rstatix の両側の値の比較。使い方: CHECK_DEPS=... CHECK_AUX=<rstatix の library> Rscript pvalue_dunn.R <library>
args0 <- commandArgs(FALSE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", args0, value = TRUE))))
.libPaths(c(commandArgs(TRUE)[1], strsplit(Sys.getenv("CHECK_AUX", ""), ":")[[1]], strsplit(Sys.getenv("CHECK_DEPS", ""), ":")[[1]], .libPaths())); suppressPackageStartupMessages({ library(dplyr); library(exploratory) })
source(file.path(here, "cases.R"), encoding = "UTF-8"); source(file.path(here, "oracle.R"), encoding = "UTF-8")
q <- function(e) { capture.output(o <- suppressMessages(suppressWarnings(e))); as.data.frame(o) }; yes <- function(p) ifelse(p <= 0.05, "はい", "いいえ")
one <- function(d, m = "none") { d <- tibble::as_tibble(d[complete.cases(d), ]); t <- q(d %>% exp_kruskal(y, g, pairs_adjust = m) %>% tidy_rowwise(model, type = "pairs")); r <- q(rstatix::dunn_test(d, y ~ g, p.adjust.method = m))
  i <- match(paste(pmin(t$`Group 1`, t$`Group 2`), pmax(t$`Group 1`, t$`Group 2`)), paste(pmin(r$group1, r$group2), pmax(r$group1, r$group2)))
  data.frame(pair = paste(t$`Group 1`, "-", t$`Group 2`), Z = t$`Z Value`, now = t$`P Value`, two = r$p.adj[i], now5 = yes(t$`P Value`), two5 = yes(r$p.adj[i])) }
pg <- data.frame(y = datasets::PlantGrowth$weight, g = as.character(datasets::PlantGrowth$group))
for (m in c("none", "bonferroni")) { cat("R 付属の PlantGrowth(3 群、各 10 行)。補正:", m, "\n"); x <- one(pg, m); x[2:4] <- lapply(x[2:4], signif, 4); print(x, row.names = FALSE) }
cs <- cases_42084(); a <- do.call(rbind, lapply(cs, one)); cat("205 組のデータの全ペア", nrow(a), "のうち、5% 以下かどうかが違う:", sum(a$now5 != a$two5), " いまの P = 両側:", sum(abs(a$now - a$two) < 1e-9), "\n")
