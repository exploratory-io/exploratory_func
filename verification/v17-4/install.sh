#!/bin/sh
# 使い方: install.sh <git の ref> <入れ先の library>   利用者の library には書かない
set -eu
DEPS=${CHECK_DEPS:?CHECK_DEPS に依存パッケージの library を指定}
mkdir -p "$2"; LIB=$(cd "$2" && pwd)
case "$LIB/" in *"/.exploratory/"*) echo "利用者の library には入れない" >&2; exit 2;; esac
TOP=$(git -C "$(dirname "$0")" rev-parse --show-toplevel); SRC=$(mktemp -d)/exploratory; mkdir "$SRC"
git -C "$TOP" archive "$1" | tar x -C "$SRC"
R_LIBS="$DEPS" R CMD INSTALL --no-docs --no-test-load --library="$LIB" "$SRC" > "$LIB/install.log" 2>&1 || { tail -20 "$LIB/install.log"; exit 1; }
git -C "$TOP" rev-parse "$1" > "$LIB/REF"
