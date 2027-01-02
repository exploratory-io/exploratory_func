---------------------------- MODULE DunnRank ----------------------------
(* #42084 値を数の順位で扱う。順位は 2 倍した整数(同順位は平均なので)。平均順位の差は分母を払って比べる。 *)
EXTENDS Integers, FiniteSets
CONSTANTS Policy, NRows
VARIABLES val, grp, order, diff, pc
vars == <<val, grp, order, diff, pc>>
Values == {2, 10, 11}                       \* 数では 2 < 10 < 11、文字では "10" < "11" < "2"
TextPos(v) == CASE v = 10 -> 1 [] v = 11 -> 2 [] v = 2 -> 3
Key(v) == IF Policy = "before" THEN TextPos(v) ELSE v
Rows == 1..NRows
Groups == {1, 2, 3}
Perms == {p \in [Groups -> Groups] : \A a, b \in Groups : p[a] = p[b] => a = b}
Rank2(key(_), i) == 2 * Cardinality({j \in Rows : key(val[j]) < key(val[i])}) + Cardinality({j \in Rows : key(val[j]) = key(val[i])}) + 1
RECURSIVE SumOver(_, _)
SumOver(f, S) == IF S = {} THEN 0 ELSE LET x == CHOOSE x \in S : TRUE IN f[x] + SumOver(f, S \ {x})
RowsOf(g) == {i \in Rows : grp[i] = g}
\* 平均順位の差 x 2 x 2 つの群の行数
Gap(key(_), a, b) == LET r == [i \in Rows |-> Rank2(key, i)] IN SumOver(r, RowsOf(a)) * Cardinality(RowsOf(b)) - SumOver(r, RowsOf(b)) * Cardinality(RowsOf(a))
Number(v) == v
Init == /\ val \in [Rows -> Values] /\ grp \in [Rows -> Groups] /\ \A g \in Groups : RowsOf(g) # {}
        /\ order \in Perms /\ diff = [a \in Groups |-> [b \in Groups |-> 0]] /\ pc = "data"
\* order は画面でのグループの並び。前に来るほうを引かれる側にする
PairsAreCompared == /\ pc = "data" /\ pc' = "done" /\ UNCHANGED <<val, grp, order>>
   /\ diff' = [a \in Groups |-> [b \in Groups |-> IF order[a] < order[b] THEN Gap(Key, a, b) ELSE Gap(Key, b, a)]]
Done == pc = "done" /\ UNCHANGED vars
Next == PairsAreCompared \/ Done
Spec == Init /\ [][Next]_vars
Abs(x) == IF x < 0 THEN -x ELSE x
RankedAsNumbers == pc = "done" => \A a, b \in Groups : Abs(diff[a][b]) = Abs(Gap(Number, a, b))
OrderDoesNotMatter == pc = "done" => \A a, b \in Groups : a # b => diff[a][b] = (IF order[a] < order[b] THEN 1 ELSE -1) * Gap(Key, a, b)
\* いちばん離れた 2 群は、順位でも離れている(全部の値が a < b なら差は負)
Direction == pc = "done" => \A a, b \in Groups : (order[a] < order[b] /\ (\A i \in RowsOf(a), j \in RowsOf(b) : val[i] < val[j])) => diff[a][b] < 0
=============================================================================
