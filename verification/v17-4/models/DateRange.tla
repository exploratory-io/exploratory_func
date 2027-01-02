---------------------------- MODULE DateRange ----------------------------
(* #42085 日時の列を「今日」「過去7日間」で絞る。1 日を 4 区切り(0:00 / 6:00 / 12:00 / 18:00)で数える。 *)
(* t は世界共通の時刻、UserOff と ColOff は利用者と列の時間帯のずれ。Policy は比べ方。 *)
EXTENDS Integers
CONSTANTS Policy, Offsets, Operators
VARIABLES now, row, userOff, colOff, op, shown, pc
AllOffsets == {-2, 0, 2}
vars == <<now, row, userOff, colOff, op, shown, pc>>
Day(t, off) == (t + off) \div 4
Today == Day(now, userOff)
Lo == IF op = "today" THEN Today ELSE Today - 6
\* 直す前: 「今日」は 0:00 ちょうどだけ、「過去7日間」は今日の 0:00 まで(列の時間帯の 0:00)
Before == IF op = "today" THEN row + colOff = Today * 4 ELSE /\ row + colOff >= Lo * 4 /\ row + colOff <= Today * 4
After == Day(row, colOff) >= Lo /\ Day(row, colOff) <= Today
Keep == IF Policy = "before" THEN Before ELSE After
Init == /\ now \in 40..43 /\ row \in 8..51 /\ userOff \in Offsets /\ colOff \in Offsets /\ op \in Operators
        /\ shown = FALSE /\ pc = "choose"
YouFilter == pc = "choose" /\ shown' = Keep /\ pc' = "done" /\ UNCHANGED <<now, row, userOff, colOff, op>>
Done == pc = "done" /\ UNCHANGED vars
Next == YouFilter \/ Done
Spec == Init /\ [][Next]_vars
RowDate == Day(row, colOff)
\* 画面で見える日付(列の時間帯)が今日の行は、何時でも必ず残る
TodayRowsStay == pc = "done" /\ RowDate = Today => shown
\* 「今日」に昨日と明日の行は入らない
NoNeighbours == pc = "done" /\ op = "today" /\ RowDate # Today => ~shown
\* 日付の列で絞ったときと同じ(今日を含み、6 日前から)
SameAsDateColumn == pc = "done" => (shown <=> (RowDate >= Lo /\ RowDate <= Today))
\* 利用者の時間帯の今日 0:00 から次の 0:00 まで。時間帯が違うときは SameAsDateColumn と両立しない
UsersToday == pc = "done" /\ op = "today" => (shown <=> Day(row, userOff) = Today)
=============================================================================
