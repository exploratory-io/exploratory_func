# check_dunn.R・check_predict.R・saved_models.R の共通部分
args0 <- commandArgs(FALSE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", args0, value = TRUE)))); a <- commandArgs(TRUE)
.libPaths(c(a[1], strsplit(Sys.getenv("CHECK_DEPS", ""), ":")[[1]], .libPaths())); suppressPackageStartupMessages({ library(dplyr); library(exploratory) })
stopifnot(dirname(find.package("exploratory")) == normalizePath(a[1])); for (f in c("cases.R", "cases_dunn.R", "oracle.R")) source(file.path(here, f), encoding = "UTF-8")
try_msg <- function(e) tryCatch({ capture.output(o <- suppressMessages(suppressWarnings(e))); o }, error = function(err) { m <- conditionMessage(err); if (!nzchar(m) && !is.null(err$parent)) m <- conditionMessage(err$parent); structure(m, class = "failed") })
failed <- function(x) inherits(x, "failed"); tally <- list(); first <- list()
hit <- function(item, ok, why = "") { ok <- isTRUE(ok); tally[[item]] <<- (if (is.null(tally[[item]])) c(0, 0) else tally[[item]]) + c(ok, 1); if (!ok && is.null(first[[item]])) first[[item]] <<- paste(why, collapse = " ") }
report <- function() { for (k in names(tally)) cat(sprintf("%s %s: 一致 %d / %d%s\n", a[2], k, tally[[k]][1], tally[[k]][2], if (is.null(first[[k]])) "" else paste0("  例: ", substr(gsub("\n", " ", first[[k]]), 1, 220)))); quit(status = if (any(!grepl("^参考", names(first)))) 1 else 0) }
hit0 <- function(t, tag, w) { ok <- !failed(t); hit(paste(tag, "予測が動く"), ok, w); ok }
near <- function(x, y, tol = 1e-7) length(x) == length(y) && !anyNA(x) && all(abs(x - y) <= tol * pmax(abs(x), abs(y)) + 1e-14)
