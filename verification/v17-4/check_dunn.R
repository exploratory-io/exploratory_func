# 多重比較の両側の P 値と補正。使い方: Rscript check_dunn.R <library> <ラベル> <Z と全体の検定を置く rds>
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))), "lib.R"), encoding = "UTF-8")
E <- read.delim(file.path(here, "expected/42084-two-sided.tsv"), colClasses = "character", quote = "", encoding = "UTF-8"); E <- split(E, E$case); num <- c("z", METHODS_42084); keep <- list(); tiny <- c(0, 0)
LABEL <- c(none = "No Adjustment", bonferroni = "Bonferroni", sidak = "Sidak", holm = "Holm", hochberg = "Hochberg")
pairs_ok <- function(tag, nm, e, t, m) { k2 <- if (nrow(e) == 1) "2 グループ" else "3 グループ以上"; if (failed(t)) return(hit(paste(tag, "P値", m, k2), FALSE, c(nm, "エラー", unclass(t))))
  i <- match(paste(e$g1, e$g2, sep = "|"), paste(t$`Group 1`, t$`Group 2`, sep = "|")); j <- match(paste(e$g1, e$g2, sep = "|"), paste(t$`Group 2`, t$`Group 1`, sep = "|")); s <- ifelse(is.na(i), -1, 1); i <- ifelse(is.na(i), j, i)
  hit(paste(tag, "組の名前と数"), !anyNA(i) && nrow(t) == nrow(e), c(nm, m, t$`Group 1`[1], "/", t$`Group 2`[1])); if (anyNA(i)) return(invisible())
  p <- t$`P Value`[i]; w <- as.numeric(e[[m]]); z <- s * t$`Z Value`[i]; raw <- as.numeric(e$none); hit(paste(tag, "Z"), near(z, as.numeric(e$z)), c(nm, m)); hit(paste(tag, "P値", m, k2), near(p, w, 1e-6), c(nm, "正しい値", signif(w, 4), "出た値", signif(p, 4)))
  tiny <<- tiny + c(sum(w > 0 & abs(p - w) > 1e-6 * w), length(w))                                        # とても小さい P 値での桁落ち
  hit("守ること: P は 0〜1", all(p >= 0 & p <= 1), c(nm, m)); hit("守ること: 補正後 >= 補正前", all(p >= raw - 1e-12), c(nm, m, signif(p, 4)))
  o <- order(-abs(z)); q <- p[o]; az <- abs(z)[o]; hit(paste("守ること: |Z| が大きいほど P は小さいか同じ", m), all(diff(q) >= -1e-12) && all(diff(q)[abs(diff(az)) < 1e-12] <= 1e-12), c(nm, signif(q, 4)))
  hit("補正の説明", all(grepl(LABEL[[m]], t$Method, fixed = TRUE)), c(nm, m, t$Method[1])) }
run <- function(tag, cs) for (nm in names(cs)) { d <- tibble::as_tibble(cs[[nm]]); for (m in METHODS_42084) { f <- try_msg(d %>% exp_kruskal(y, g, pairs_adjust = m)); pairs_ok(tag, nm, E[[nm]], if (failed(f)) f else try_msg(tidy_rowwise(f, model, type = "pairs")), m)
  if (m == "none" && !failed(f)) { p <- try_msg(tidy_rowwise(f, model, type = "pairs")); keep[[nm]] <<- list(Z = setNames(p$`Z Value`, paste(p$`Group 1`, p$`Group 2`)), 全体 = as.data.frame(try_msg(tidy_rowwise(f, model, type = "model")))) } } }
run("乱数 2〜8 グループ", cases_dunn()); run("前回の 205 組", cases_42084())
T <- lapply(types_dunn(), function(v) { d <- tibble::tibble(y = v[[1]]); d$g <- v[[2]]; d }); for (nm in names(T)) { run(paste0("型 ", nm), T[nm]) }
R <- cases_dunn_repeat(); for (nm in names(R)) for (m in METHODS_42084) { t <- try_msg(tibble::as_tibble(R[[nm]]) %>% group_by(r) %>% exp_kruskal(y, g, pairs_adjust = m) %>% tidy_rowwise(model, type = "pairs"))
  for (r in paste0("R", 1:4)) pairs_ok("繰り返しごと", paste(nm, r), E[[paste(nm, r)]], if (failed(t)) t else t[t$r == r, ], m) }
cat(a[2], "相対の差が 1e-6 を超える P 値:", tiny[1], "/", tiny[2], "\n"); saveRDS(keep, a[3]); report()
