# RowRestore

TLC reached 56 states and 56 steps. The chart draws 5 states and 4 arrows.
The chart does not draw 14 steps that stay in one chart state.

## SameRowsSameOrder breaks
The shortest path has 3 steps:
0. 予測するデータがある
1. 空の値・知らないカテゴリの行を外す: 予測できない行を外した
2. 残った行の予測値を計算する: 予測値を計算した
3. 結果を返す: 結果から行が消えた

## Rules that hold
OnlyBadRowsAreEmpty, ValueBelongsToItsRow, NoDeadlock
