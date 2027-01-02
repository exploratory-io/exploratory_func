#!/bin/sh
# 直す前(origin/master)と直した後を、同じ検算で比べる。使い方: CHECK_DEPS=<依存パッケージの library> ./run.sh [直した後の ref] [作業フォルダー]
# PREV は、保存したモデルと Z の比較に使う 1 つ前の版(既定 8ccb9b34)
cd "$(dirname "$0")"; REF=${1:-origin/feature/v17-4-fixes}; W=${2:-$(mktemp -d)}; mkdir -p "$W/log" results
ISSUES="42083 42084 42085 42087 42088 42089 42092"; : "${CHECK_DEPS:?依存パッケージの library を指定}"; export CHECK_DEPS
./install.sh origin/master "$W/lib-master" & a=$!; ./install.sh "$REF" "$W/lib-fix" & b=$!; ./install.sh "${PREV:-8ccb9b3423c95c093ce5c72c853eaa9447e42403}" "$W/lib-prev" & c=$!; wait $a || exit 2; wait $b || exit 2; wait $c || exit 2
for l in master fix; do for i in $ISSUES; do (Rscript check.R "$W/lib-$l" $l $i > "$W/log/$l-$i.log" 2>&1; echo "終了コード $?" >> "$W/log/$l-$i.log") & done; (Rscript check_multi.R "$W/lib-$l" $l "$W/$l.rds" > "$W/log/$l-multi.log" 2>&1; echo "終了コード $?" >> "$W/log/$l-multi.log") & done; wait
# 2 つ目の組: 両側の P 値、保存したモデル、予測の区間
t() { n=$1; shift; Rscript "$@" > "$W/log/$n.log" 2>&1; echo "終了コード $?" >> "$W/log/$n.log"; }
(t prev-dunn check_dunn.R "$W/lib-prev" prev "$W/dunn-prev.rds") & (t fix-dunn check_dunn.R "$W/lib-fix" fix "$W/dunn-fix.rds") &
for l in master prev; do (t $l-save saved_models.R "$W/lib-$l" save "$W/saved-$l.rds"; t fix-open-$l saved_models.R "$W/lib-fix" "$l の保存" "$W/saved-$l.rds") & done
(t master-predict check_predict.R "$W/lib-master" master "$W/pred-master.rds"; t fix-predict check_predict.R "$W/lib-fix" fix "$W/pred-fix.rds" "$W/pred-master.rds") & wait
t fix-z same_z.R "$W/dunn-prev.rds" "$W/dunn-fix.rds"
Rscript same_as_before.R "$W/master.rds" "$W/fix.rds" > "$W/log/fix-same.log" 2>&1; echo "終了コード $?" >> "$W/log/fix-same.log"
{ for l in master fix; do echo "$l = $(cat "$W/lib-$l/REF")"; done; for i in $ISSUES; do cat "$W/log/master-$i.log" "$W/log/fix-$i.log"; done; cat "$W/log/master-multi.log" "$W/log/fix-multi.log" "$W/log/fix-same.log" "$W/log/prev-dunn.log" "$W/log/fix-dunn.log" "$W/log/fix-z.log" "$W/log/fix-open-master.log" "$W/log/fix-open-prev.log" "$W/log/fix-predict.log"; } > results/summary.txt
cat results/summary.txt
# JAVA・TLA2TOOLS・LEAN があれば、モデルを流し、反例を本物の R の関数でもたどる
if [ -n "${JAVA:-}" ] && [ -n "${TLA2TOOLS:-}" ] && [ -n "${LEAN:-}" ]; then
  ./models/run.sh "$W/models" || M=1
  (Rscript replay.R "$W/models" "$W/lib-master" before > "$W/log/replay-master.txt" 2>&1 || echo 想定と違う >> "$W/log/replay-master.txt") & (Rscript replay.R "$W/models" "$W/lib-fix" after > "$W/log/replay-fix.txt" 2>&1 || echo 想定と違う >> "$W/log/replay-fix.txt") & wait
  cat "$W/log/replay-master.txt" "$W/log/replay-fix.txt" | tee results/replay.txt; grep -q 想定と違う results/replay.txt && M=1
else echo "モデルは流していない(JAVA・TLA2TOOLS・LEAN を指定する)"; fi
# 0 = 直した後がすべて一致。1 = 不一致がある。2 = 検算そのものが動かなかった
for i in $ISSUES; do grep -q "合否の項目" "$W/log/fix-$i.log" && grep -q "合否の項目" "$W/log/master-$i.log" || { echo "検算が動かなかった: $i"; exit 2; }; done
[ -z "${M:-}" ] && ! grep -q "終了コード [1-9]" "$W"/log/fix-*.log
