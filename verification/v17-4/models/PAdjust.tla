---------------------------- MODULE PAdjust ----------------------------
(* 多重比較の P 値の補正。補正前の P 値は p[i] / S(両側、2 * (1 - Phi(|Z|)) なので |Z| が大きいほど小さい)。 *)
(* 補正後は adj[i] / Den。Policy = "stepraw" は 8ccb9b34 まで使っていた、段ごとの値をそのまま出す Holm と Hochberg。 *)
EXTENDS Integers, FiniteSets
CONSTANTS S, Sizes, Policy
VARIABLES p, method, adj, pc
vars == <<p, method, adj, pc>>
Methods == {"none", "bonferroni", "sidak", "holm", "hochberg"}
M == Cardinality(DOMAIN p)
Pairs == DOMAIN p
Min(a, b) == IF a < b THEN a ELSE b
SetMax(X) == CHOOSE x \in X : \A y \in X : x >= y
SetMin(X) == CHOOSE x \in X : \A y \in X : x <= y
\* 小さい順の番号(同じ値は並びの順)
Rank(i) == Cardinality({j \in Pairs : p[j] < p[i] \/ (p[j] = p[i] /\ j <= i)})
Step(i) == (M + 1 - Rank(i)) * p[i]
Den == IF method = "sidak" THEN S ^ M ELSE S
Adjusted(i) ==
  CASE method = "none" -> p[i]
    [] method = "bonferroni" -> Min(S, M * p[i])
    [] method = "sidak" -> S ^ M - (S - p[i]) ^ M
    [] method = "holm" -> IF Policy = "stepraw" THEN Min(S, Step(i)) ELSE Min(S, SetMax({Step(j) : j \in {j \in Pairs : Rank(j) <= Rank(i)}}))
    [] method = "hochberg" -> IF Policy = "stepraw" THEN Min(S, Step(i)) ELSE Min(S, SetMin({Step(j) : j \in {j \in Pairs : Rank(j) >= Rank(i)}}))
Init == /\ \E n \in Sizes : p \in [1..n -> 0..S]
        /\ method \in Methods /\ adj = p /\ pc = "raw"
PValuesAreAdjusted == pc = "raw" /\ adj' = [i \in Pairs |-> Adjusted(i)] /\ pc' = "done" /\ UNCHANGED <<p, method>>
Done == pc = "done" /\ UNCHANGED vars
Next == PValuesAreAdjusted \/ Done
Spec == Init /\ [][Next]_vars
ZeroToOne == pc = "done" => \A i \in Pairs : adj[i] >= 0 /\ adj[i] <= Den
NotBelowRaw == pc = "done" => \A i \in Pairs : adj[i] * S >= p[i] * Den
\* |Z| が大きい組ほど(補正前の P が小さいほど)、補正後の P も小さいか同じ。|Z| が同じなら同じ
KeepsOrderOfZ == pc = "done" => \A i, j \in Pairs : p[i] <= p[j] => adj[i] <= adj[j]
=============================================================================
