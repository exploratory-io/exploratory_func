#!/bin/sh
# モデルをすべて流す。使い方: JAVA=<java> TLA2TOOLS=<tla2tools.jar> LEAN=<lean 4.34.1> ./models/run.sh [作業フォルダー]
# 「守る」モデルは違反 0、「わざと間違えた」モデルは違反ありが正しい結果。合わなければ終了コード 1
cd "$(dirname "$0")"; W=${1:-$(mktemp -d)}; mkdir -p "$W" ../results; S=$W/summary.txt; : > "$S"
for c in DateRange-after RowRestore-after DunnRank-after PAdjust-after DateRange-before DateRange-tz RowRestore-before RowRestore-shifted DunnRank-before PAdjust-stepraw; do
  ( m=${c%%-*}; d=$W/$c; mkdir -p "$d"; cp $m.tla $c.cfg "$d/"; cd "$d" || exit
    mkdir -p tmp; "$JAVA" -Djava.io.tmpdir="$PWD/tmp" -XX:+UseSerialGC -cp "$TLA2TOOLS" tlc2.TLC -workers 1 -continue -config $c.cfg $m.tla > out.txt 2>&1
    n=$(sed -n 's/.*generated, \([0-9]*\) distinct.*/\1/p' out.txt | tail -1); v=$(grep -c 'is violated' out.txt)
    case $c in *-after) [ -n "$n" ] && [ "$v" = 0 ] && r=想定どおり || r=想定と違う;; *) [ -n "$n" ] && [ "$v" -gt 0 ] && r=想定どおり || r=想定と違う;; esac
    echo "$c: $r 状態 ${n:-動かず} 違反 $v $(sed -n 's/.*Invariant \(.*\) is violated.*/\1/p' out.txt | sort | uniq -c | awk '{printf "%s=%s ", $2, $1}')" > line.txt ) &
done
( cp SumOfSquares.lean "$W/"; cd "$W"; printf '\n#print axioms V174.effect_size_in_range\n' >> SumOfSquares.lean; if "$LEAN" SumOfSquares.lean > lean.txt 2>&1 && ! grep -q sorry lean.txt; then echo "SumOfSquares (Lean 4): 想定どおり $(tail -1 lean.txt)"; else echo "SumOfSquares (Lean 4): 想定と違う $(head -3 lean.txt | tr '\n' ' ')"; fi > leanline.txt ) &
wait; cat "$W"/*/line.txt "$W/leanline.txt" > "$S"; cat "$S"; cp "$S" ../results/models.txt; ! grep -q 想定と違う "$S"
