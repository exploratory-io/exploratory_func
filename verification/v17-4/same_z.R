# 多重比較の Z と、全体の検定の表(H・P・自由度・効果量・行数)が前の版と同じか。使い方: Rscript same_z.R <前の rds> <後の rds>
f <- commandArgs(TRUE); o <- readRDS(f[1]); n <- readRDS(f[2]); stopifnot(length(n) > 0, setequal(names(o), names(n))); o <- o[names(n)]
z <- mapply(function(x, y) isTRUE(all.equal(x$Z, y$Z, tolerance = 1e-12)), n, o); m <- mapply(function(x, y) identical(x[[2]], y[[2]]), n, o)
cat("前の版と比べた", length(n), "組。Z が同じ", sum(z), "組、全体の検定の表が同じ", sum(m), "組\n"); quit(status = if (all(z, m)) 0 else 1)
