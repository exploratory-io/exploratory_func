# 前の版で保存したモデルを新しい版で開く。使い方: save: Rscript saved_models.R <前の library> save <rds> / open: Rscript saved_models.R <新しい library> <ラベル> <rds>
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))), "lib.R"), encoding = "UTF-8")
tr <- tibble::as_tibble(train_42087()); po <- tibble::as_tibble(train_42092()); cs <- cases_dunn()[c(1:28)]; an <- tibble::as_tibble(cases_42083()$tooth)
if (a[2] == "save") { K <- list(); for (nm in names(cs)) for (m in METHODS_42084) { f <- try_msg(tibble::as_tibble(cs[[nm]]) %>% exp_kruskal(y, g, pairs_adjust = m)); if (!failed(f)) K[[paste(nm, m, sep = "@")]] <- f }
  R <- try_msg(tibble::as_tibble(cases_dunn_repeat()[[1]]) %>% group_by(r) %>% exp_kruskal(y, g, pairs_adjust = "bonferroni"))
  saveRDS(list(kruskal = K, 繰り返し = R, 分散分析 = exp_anova(an, y, g), lm = try_msg(tr %>% build_lm.fast(sales, ad, price, shop, seed = 1)), glm = try_msg(tr %>% build_lm.fast(bought, ad, price, shop, model_type = "glm", family = "binomial", link = "logit", seed = 1)), polr = try_msg(build_polr(po, t, x, y, cat))), a[3])
  cat("保存した多重比較のモデル", length(K), "個\n"); quit() }
S <- readRDS(a[3]); E <- read.delim(file.path(here, "expected/42084-two-sided.tsv"), colClasses = "character", quote = "", encoding = "UTF-8"); E <- split(E, E$case)
for (k in names(S$kruskal)) { z <- strsplit(k, "@")[[1]]; for (ty in c("model", "pairs", "data_summary", "prob_dist", "data")) { t <- try_msg(tidy_rowwise(S$kruskal[[k]], model, type = ty)); hit(paste("保存済みの多重比較", ty, "が開く"), !failed(t) && nrow(t) > 0, c(k, if (failed(t)) unclass(t)))
  if (ty == "pairs" && !failed(t)) { e <- E[[z[1]]]; w <- as.numeric(e[[z[2]]]); i <- match(paste(pmin(e$g1, e$g2), pmax(e$g1, e$g2)), paste(pmin(t$`Group 1`, t$`Group 2`), pmax(t$`Group 1`, t$`Group 2`))); p <- t$`P Value`[i]; zz <- abs(t$`Z Value`[i]); u <- data.frame(none = pnorm(-zz))
    hit(paste("参考 保存済みの P 値が、保存されている Z の両側の値と合う(補正なし)"), if (z[2] == "none") near(p, 2 * u$none, 1e-6) else TRUE, c(k, signif(p, 4))); hit(paste("保存済みの列の並び"), identical(names(t), c("Group 1", "Group 2", "Z Value", "P Value", "Method")), names(t)) } } }
t <- try_msg(tidy_rowwise(S$繰り返し, model, type = "pairs")); hit("保存済みの繰り返しの多重比較が開く", !failed(t) && nrow(t) == 1 + 3 + 10 + 6, if (failed(t)) unclass(t) else nrow(t))
for (ty in c("model", "emmeans", "pairs", "data_summary")) { t <- try_msg(tidy_rowwise(S$分散分析, model, type = ty)); hit("保存済みの分散分析が開く", !failed(t), c(ty, if (failed(t)) unclass(t))) }
nw <- tibble::as_tibble(cases_42087()$issue); for (k in c("lm", "glm")) { t <- try_msg(nw %>% add_prediction(S[[k]])); hit("保存済みの回帰で予測できて 6 行残る", !failed(t) && nrow(t) == 6, c(k, if (failed(t)) unclass(t))); t <- try_msg(tidy_rowwise(S[[k]], model)); hit("保存済みの回帰が開く", !failed(t), c(k, if (failed(t)) unclass(t))) }
q <- try_msg(exploratory:::clm_predict(S$polr$model[[1]], as.data.frame(po))); hit("参考 保存済みの順序ロジスティックで、新しいセッションでも予測できる", !failed(q) && all(dim(q) == c(400, 4)), if (failed(q)) unclass(q)); report()
