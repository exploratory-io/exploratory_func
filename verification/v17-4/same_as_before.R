# 空の行が無いデータで、直す前と後の表が完全に同じかを見る。使い方: Rscript same_as_before.R <master の rds> <fix の rds>
f <- commandArgs(TRUE); a <- readRDS(f[1]); b <- readRDS(f[2]); stopifnot(length(a) > 0, identical(names(a), names(b)))
s <- mapply(identical, a, b); e <- vapply(a, inherits, NA, "failed"); cat("空の行が無いデータ: 値のある表", sum(!e), "枚のうち、直す前と完全に同じ", sum(s & !e), "枚。その分析に無い表", sum(e), "枚はどちらも同じエラー", sum(s & e), "枚\n")
quit(status = if (all(s)) 0 else 1)
