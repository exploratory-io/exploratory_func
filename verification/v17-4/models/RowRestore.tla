---------------------------- MODULE RowRestore ----------------------------
(* #42087 予測できない行を外して予測し、元の位置に戻す。行は番号で見分ける。予測値は行番号そのものとする。 *)
EXTENDS Integers, Sequences, FiniteSets
CONSTANTS MaxRows, Policy
VARIABLES bad, work, pred, out, pc
vars == <<bad, work, pred, out, pc>>
Empty == 0
N == Len(bad)
RECURSIVE Pick(_, _)
Pick(s, i) == IF i > Len(s) THEN << >> ELSE (IF s[i] THEN << >> ELSE <<i>>) \o Pick(s, i + 1)
Init == /\ \E n \in 1..MaxRows : bad \in [1..n -> BOOLEAN]
        /\ work = << >> /\ pred = << >> /\ out = << >> /\ pc = "input"
RowsAreSetAside == pc = "input" /\ work' = Pick(bad, 1) /\ pc' = "predict" /\ UNCHANGED <<bad, pred, out>>
ValuesAreComputed == pc = "predict" /\ pred' = work /\ pc' = "restore" /\ UNCHANGED <<bad, work, out>>
\* 外した行より前にある、残った行の数で戻し先を決める
Kept(i) == Cardinality({j \in 1..i : ~bad[j]})
Restore == CASE Policy = "before" -> [k \in 1..Len(work) |-> [id |-> work[k], value |-> pred[k]]]
             [] Policy = "after"  -> [i \in 1..N |-> [id |-> i, value |-> IF bad[i] THEN Empty ELSE pred[Kept(i)]]]
             [] Policy = "shifted" -> [i \in 1..N |-> [id |-> i, value |-> IF i <= Len(pred) THEN pred[i] ELSE Empty]]
RowsComeBack == pc = "restore" /\ out' = Restore /\ pc' = "done" /\ UNCHANGED <<bad, work, pred>>
Done == pc = "done" /\ UNCHANGED vars
Next == RowsAreSetAside \/ ValuesAreComputed \/ RowsComeBack \/ Done
Spec == Init /\ [][Next]_vars
SameRowsSameOrder == pc = "done" => Len(out) = N /\ \A i \in 1..Len(out) : out[i].id = i
OnlyBadRowsAreEmpty == pc = "done" => \A i \in 1..Len(out) : (out[i].value = Empty) <=> bad[out[i].id]
ValueBelongsToItsRow == pc = "done" => \A i \in 1..Len(out) : out[i].value \in {Empty, out[i].id}
=============================================================================
