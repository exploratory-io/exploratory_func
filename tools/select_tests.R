#!/usr/bin/env Rscript
# Select the tests/testthat files a PR can affect, from its changed files.
#
# Usage: Rscript tools/select_tests.R --changed-from <file> [--why]
#   <file> holds one repo-root-relative changed path per line (git diff --name-only).
#   Prints one test file name per line (basename, e.g. test_build_lm.R). Prints nothing
#   when no test can be affected (docs-only change). Exit 0 always on a usable answer.
#   Fail safe: anything it cannot reason about selects ALL test files.
#
# Data shape: a call graph over R/. Nodes are top-level definitions (plus one node per
# file for top-level code). An edge A -> B means A's body mentions the name B (as a
# symbol, a function call or a string, so do.call("f") and match.fun("f") count).
# Affected set = the changed nodes plus everything that reaches them (their callers,
# transitively). A test is selected when it mentions an affected name, or when it is
# named after a changed R file. S3 methods (a.b.c) are also reached through callers of
# their generic prefixes (a, a.b).
#
# Over-approximates on purpose: a name collision only adds tests, never drops one.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2 || args[1] != "--changed-from") {
  stop("usage: select_tests.R --changed-from <file> [--why]")
}
why <- "--why" %in% args
changed <- trimws(readLines(args[2], warn = FALSE))
changed <- changed[nzchar(changed)]

test_dir <- "tests/testthat"
all_tests <- sort(list.files(test_dir, pattern = "^test.*\\.R$"))
say <- function(...) if (why) message("select_tests: ", ...)
select_all <- function(reason) {
  say("ALL tests: ", reason)
  cat(all_tests, sep = "\n")
  quit(status = 0)
}

# Files that change every test's world, or that we cannot map to R names.
full_run_patterns <- c(
  "^DESCRIPTION$", "^NAMESPACE$", "^\\.Rbuildignore$",
  "^R/sysdata\\.rda$", "^data/", "^inst/", "^src/",
  "^tests/testthat\\.R$", "^tests/testthat/helper",
  "^tools/select_tests\\.R$"
)
# Files that no test can observe.
no_test_patterns <- c(
  "\\.md$", "^docs/", "^\\.github/", "^data-raw/", "^tools/githooks/",
  "^tools/check_bare_round\\.R$", "^LICENSE", "^\\.gitignore$", "\\.Rproj$"
)

if (length(changed) == 0) select_all("empty changed-file list")
for (p in full_run_patterns) {
  hit <- grep(p, changed, value = TRUE)
  if (length(hit)) select_all(paste("changed", hit[1]))
}

r_changed <- grep("^R/.+\\.[Rr]$", changed, value = TRUE)
test_changed <- basename(grep("^tests/testthat/test[^/]*\\.R$", changed, value = TRUE))
fixture_changed <- grep("^tests/testthat/", setdiff(changed, grep("^tests/testthat/test[^/]*\\.R$", changed, value = TRUE)), value = TRUE)
other <- setdiff(changed, c(r_changed, grep("^tests/testthat/", changed, value = TRUE)))
unknown <- other[!Reduce(`|`, lapply(no_test_patterns, function(p) grepl(p, other)), FALSE)]
if (length(unknown)) select_all(paste("unclassified file", unknown[1]))

# Names mentioned by each top-level expression of a parsed file: symbols, calls, strings.
# One getParseData per file; tokens are assigned to expressions by source position.
mention_tokens <- c("SYMBOL", "SYMBOL_FUNCTION_CALL", "STR_CONST", "SYMBOL_SUB", "SYMBOL_FORMALS")
mentions_per_expr <- function(ex) {
  pd <- utils::getParseData(ex, includeText = TRUE)
  refs <- rep(list(character()), length(ex))
  if (is.null(pd) || length(ex) == 0) return(refs)
  tok <- pd[pd$token %in% mention_tokens, ]
  if (nrow(tok) == 0) return(refs)
  is_str <- tok$token == "STR_CONST"
  words <-data.frame(line = tok$line1, col = tok$col1, txt = tok$text, stringsAsFactors = FALSE)
  words$txt[is_str] <- gsub("^[\"']|[\"']$", "", words$txt[is_str])
  # A string is also recorded as "str:<s>", so S3 class names can be told from plain symbols.
  if (any(is_str)) {
    strs <- words[is_str, ]
    strs$txt <- paste0("str:", strs$txt)
    words <- rbind(words, strs)
  }
  starts <- do.call(rbind, lapply(attr(ex, "srcref"), function(r) c(r[1], r[2])))
  key <- function(l, c) l * 1e6 + c
  idx <- findInterval(key(words$line, words$col), key(starts[, 1], starts[, 2]))
  keep <- idx > 0 & nzchar(words$txt)
  txt <- words$txt
  lapply(split(txt[keep], factor(idx[keep], levels = seq_along(ex))), unique)
}

mentions <- function(ex) unique(unlist(mentions_per_expr(ex), use.names = FALSE))

parse_file <- function(path) {
  tryCatch(parse(path, keep.source = TRUE), error = function(e) NULL)
}

# ---- graph over R/ ----------------------------------------------------------
r_files <- list.files("R", pattern = "\\.[Rr]$", full.names = TRUE)
node_refs <- list()   # node name -> character vector of mentioned names
node_file <- character()
for (f in r_files) {
  ex <- parse_file(f)
  if (is.null(ex)) select_all(paste("cannot parse", f))
  file_node <- paste0("file:", f)
  node_refs[[file_node]] <- character()
  node_file[file_node] <- f
  refs_by_expr <- mentions_per_expr(ex)
  for (i in seq_along(ex)) {
    e <- ex[[i]]
    refs <- refs_by_expr[[i]]
    is_def <- is.call(e) && length(e) == 3 &&
      as.character(e[[1]])[1] %in% c("<-", "=", "<<-") &&
      (is.symbol(e[[2]]) || is.character(e[[2]]))
    if (is_def) {
      nm <- as.character(e[[2]])
      node_refs[[nm]] <- unique(c(node_refs[[nm]], refs))
      node_file[nm] <- f
    } else {
      node_refs[[file_node]] <- unique(c(node_refs[[file_node]], refs))
    }
  }
}
nodes <- names(node_refs)
defined <- nodes[!startsWith(nodes, "file:")]

# S3: a method generic.class runs when some code builds an object of that class, so the
# method is reached from code that mentions the class as a string (class(x) <- "cls").
# Reaching it from callers of the generic would link every tidy() caller to every tidy.*.
class_suffixes <- function(nm) {
  parts <- strsplit(nm, ".", fixed = TRUE)[[1]]
  if (length(parts) < 2) return(character())
  s <- vapply(2:length(parts), function(k) paste(parts[k:length(parts)], collapse = "."), "")
  s[nzchar(s)]
}

# callers[[x]]: nodes whose body mentions x.
callers <- new.env(parent = emptyenv())
add_caller <- function(name, node) {
  callers[[name]] <- unique(c(callers[[name]], node))
}
for (n in nodes) {
  for (r in node_refs[[n]]) add_caller(r, n)
}
for (d in defined) {
  for (sfx in class_suffixes(d)) {
    for (c in callers[[paste0("str:", sfx)]]) add_caller(d, c)
  }
}

# ---- affected set -----------------------------------------------------------
changed_nodes <- character()
for (f in r_changed) {
  if (!file.exists(f)) {
    # deleted file: its old definitions are gone; fail safe.
    select_all(paste("deleted R file", f))
  }
  changed_nodes <- c(changed_nodes, names(node_file)[node_file == f])
}
affected <- unique(changed_nodes)
frontier <- affected
while (length(frontier)) {
  nxt <- character()
  for (n in frontier) {
    for (c in callers[[n]]) {
      if (!c %in% affected) {
        affected <- c(affected, c)
        nxt <- c(nxt, c)
      }
    }
  }
  frontier <- nxt
}
affected_names <- setdiff(affected, grep("^file:", affected, value = TRUE))
if (nzchar(Sys.getenv("SELECT_DEBUG"))) {
  message("changed: ", paste(changed_nodes, collapse = " "))
  message("affected(", length(affected_names), "): ", paste(utils::head(affected_names, 80), collapse = " "))
}
# A changed file's own top-level code (setMethod, .onLoad, option setup) cannot be traced.
if (any(startsWith(changed_nodes, "file:") & lengths(node_refs[changed_nodes]) > 0)) {
  top <- changed_nodes[startsWith(changed_nodes, "file:") & lengths(node_refs[changed_nodes]) > 0]
  select_all(paste("top-level code in", sub("^file:", "", top[1])))
}

# ---- tests ------------------------------------------------------------------
selected <- intersect(test_changed, all_tests)
for (t in all_tests) {
  ex <- parse_file(file.path(test_dir, t))
  if (is.null(ex)) {
    selected <- c(selected, t)
    next
  }
  hit <- intersect(mentions(ex), affected_names)
  stem <- sub("\\.R$", "", sub("^test[_-]", "", t))
  named_after <- any(sub("\\.[Rr]$", "", basename(r_changed)) == stem)
  if (length(hit) || named_after) {
    say(t, " <- ", if (named_after) "named after changed file" else paste(utils::head(hit, 3), collapse = ", "))
    selected <- c(selected, t)
  }
}
# A changed fixture is read by path, so select the tests that name it.
for (fx in fixture_changed) {
  key <- basename(fx)
  for (t in all_tests) {
    if (any(grepl(key, readLines(file.path(test_dir, t), warn = FALSE), fixed = TRUE))) {
      selected <- c(selected, t)
    }
  }
}
selected <- sort(unique(selected))
say(length(selected), " of ", length(all_tests), " test files selected")
if (length(selected)) cat(selected, sep = "\n")
