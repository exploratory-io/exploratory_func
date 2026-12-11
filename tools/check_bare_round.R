# Reports bare round( calls in R/ that the guard in tests/testthat/test_round_mode.R
# would reject in CI. Base R only, so it is fast enough to run on every commit.
#
# Usage: Rscript tools/check_bare_round.R [repo_root]
#
# The detector and the allow list are read from the test file itself, so there is
# exactly one definition of the rule.

args <- commandArgs(trailingOnly = TRUE)
root <- if (length(args) > 0) args[[1]] else "."

guard_file <- file.path(root, "tests", "testthat", "test_round_mode.R")
wanted <- c("ROUND_FOLLOW_SITES", "find_bare_round_calls")
guard <- new.env()
for (expr in parse(guard_file)) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.name(expr[[2]]) &&
      as.character(expr[[2]]) %in% wanted) {
    eval(expr, guard)
  }
}
missing_defs <- wanted[!vapply(wanted, exists, logical(1), envir = guard, inherits = FALSE)]
if (length(missing_defs) > 0) {
  stop("Not found in ", guard_file, ": ", paste(missing_defs, collapse = ", "))
}

hits <- guard$find_bare_round_calls(file.path(root, "R"))
allowed <- guard$ROUND_FOLLOW_SITES
files <- union(unique(hits$file), names(allowed))
problems <- character(0)
for (f in files) {
  lines <- hits$line[hits$file == f]
  expected <- if (f %in% names(allowed)) allowed[[f]] else 0L
  if (length(lines) != expected) {
    problems <- c(problems, sprintf("  R/%s: %d bare round( (allowed %d), lines: %s",
                                    f, length(lines), expected, paste(lines, collapse = ", ")))
  }
}

if (length(problems) > 0) {
  message("Bare round( check failed:\n", paste(problems, collapse = "\n"),
          "\nUse base::round( for computation, so the user's rounding setting cannot change results.",
          "\nOnly display text and user-facing counts may call round(; list those in",
          "\nROUND_FOLLOW_SITES in tests/testthat/test_round_mode.R.")
  quit(status = 1)
}
