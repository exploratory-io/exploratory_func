#!/bin/bash
# Prints the tests/testthat files a PR build must run, one path per line.
# Prints every test file when the build is not a PR merge build, when FULL_TESTS=1,
# or when the selector cannot decide. Prints nothing when no test can be affected.
#
# Jenkins (ghprb) checks out the PR merge commit, so its first parent is the target
# branch and `git diff HEAD^1 HEAD` is exactly the PR's change. No base ref is needed.
#
# Usage, from the workspace root:  SELECTED=$(tools/jenkins_select_tests.sh [docker image])
#
# Jenkins job Exploratory_Func_Test ("R Unit Test"): replace the `ls -l tests/testthat/test*.R`
# at the top of the sharding awk pipeline with
#
#   if [ -x tools/jenkins_select_tests.sh ]; then
#     SELECTED=$(tools/jenkins_select_tests.sh r-exploratory:${R_EXPLORATORY_DOCKER_IMAGE_VERSION})
#   else
#     SELECTED=$(ls tests/testthat/test*.R)     # PR that predates this script
#   fi
#   if [ -z "$SELECTED" ]; then echo "No test is affected by this PR."; exit 0; fi
#   ls -l $SELECTED | awk ...                   # rest of the pipeline unchanged
#
# Set FULL_TESTS=1 in the job to force the whole suite.
set -u
IMAGE="${1:-}"
all_tests() { ls tests/testthat/test*.R; }

if [ "${FULL_TESTS:-0}" = "1" ] || [ -z "${ghprbPullId:-}" ] || ! git rev-parse -q --verify HEAD^2 >/dev/null; then
  echo "select_tests: full run (FULL_TESTS, not a PR merge build)" >&2
  all_tests; exit 0
fi

changed=$(mktemp)
trap 'rm -f "$changed"' EXIT
if ! git -c safe.directory='*' diff --name-only HEAD^1 HEAD > "$changed"; then
  echo "select_tests: full run (git diff failed)" >&2
  all_tests; exit 0
fi

if [ -n "$IMAGE" ]; then
  names=$(docker run --rm -v "$PWD":/w -v "$changed":/changed.txt:ro -w /w "$IMAGE" \
    Rscript tools/select_tests.R --changed-from /changed.txt --why)
else
  names=$(Rscript tools/select_tests.R --changed-from "$changed" --why)
fi
rc=$?
if [ $rc -ne 0 ]; then
  echo "select_tests: full run (selector failed, rc=$rc)" >&2
  all_tests; exit 0
fi
for n in $names; do echo "tests/testthat/$n"; done
