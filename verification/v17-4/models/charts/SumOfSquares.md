# V174.effect_size_in_range

Clean. Closed proof resting on standard axioms at most (Classical.choice, Quot.sound, propext).

File: `SumOfSquares.lean` · Module: `SumOfSquares` · Lean: `v4.34.1`
Lemmas: 8 drawn of 8 · Proof blocks: 3 drawn of 3.

## Axioms
- `Classical.choice` (standard)
- `Quot.sound` (standard)
- `propext` (standard)

## Goals
- **root** (clean, assigned, proof)
  `g : Rat`
  `gs : List Group`
  `h : 0 < overall g gs`
  `⊢ between g gs + within gs = overall g gs ∧ 0 ≤ between g gs / overall g gs ∧ between g gs / overall g gs ≤ 1`
  Tactics: `have e := between_add_within g gs`; `have b := between_nonneg g gs`; `have w := within_nonneg gs`; `have i : 0 ≤ (overall g gs)⁻¹ := Rat.le_of_lt (Rat.inv_pos.mpr h)`; `refine ⟨e, ?_, ?_⟩`
- **root.0 (refine_1)** (clean, assigned, proof)
  `g : Rat`
  `gs : List Group`
  `h : 0 < overall g gs`
  `e : between g gs + within gs = overall g gs`
  `b : 0 ≤ between g gs`
  `w : 0 ≤ within gs`
  `i : 0 ≤ (overall g gs)⁻¹`
  `⊢ 0 ≤ between g gs / overall g gs`
  Tactics: `rw [Rat.div_def]`; `exact Rat.mul_nonneg b i`
- **root.1 (refine_2)** (clean, assigned, proof)
  `g : Rat`
  `gs : List Group`
  `h : 0 < overall g gs`
  `e : between g gs + within gs = overall g gs`
  `b : 0 ≤ between g gs`
  `w : 0 ≤ within gs`
  `i : 0 ≤ (overall g gs)⁻¹`
  `⊢ between g gs / overall g gs ≤ 1`
  Tactics: `have one : overall g gs * (overall g gs)⁻¹ = 1 := Rat.mul_inv_cancel _ (by grind)`; `have rest := Rat.mul_nonneg w i`; `have sum : between g gs * (overall g gs)⁻¹ + within gs * (overall g gs)⁻¹ = 1 := by rw [← Rat.add_mul, e, one]`; `rw [Rat.div_def]`; `grind`

## Lemmas
- `V174.effect_size_in_range` (theorem, SumOfSquares:93) — Eta2乗 (群間 / 全体) は 0 以上 1 以下で、2乗和の分解も成り立つ
  `∀ (g : Rat) (gs : List V174.Group), 0 < V174.overall g gs → V174.between g gs + V174.within gs = V174.overall g gs ∧ 0 ≤ V174.between g gs / V174.overall g gs ∧ V174.between g gs / V174.overall g gs ≤ 1`
  Library: Classical.byContradiction, Eq.symm, Iff.mpr, Lean.Grind.CommRing.eq_int_module, Lean.Grind.CommRing.eq_norm, Lean.Grind.CommRing.le_int_module, Lean.Grind.CommRing.le_norm, Lean.Grind.CommRing.lt_int_module, Lean.Grind.CommRing.lt_norm_expr, Lean.Grind.CommRing.not_le_norm, Lean.Grind.Linarith.le_lt_combine, Lean.Grind.Linarith.le_norm, Lean.Grind.Linarith.le_of_eq, Lean.Grind.Linarith.lt_norm, Lean.Grind.Linarith.lt_unsat, Lean.Grind.Order.eq_mp, Lean.Grind.Order.le_lt_trans_k, Lean.Grind.Order.le_of_eq_2_k, Lean.Grind.Order.lt_unsat_k, Lean.Grind.instIsLinearOrderRat, Lean.Grind.instLawfulOrderLTRat, Lean.Grind.instOrderedAddRat, Lean.Grind.instOrderedRingRat, Lean.Grind.not_not, Rat.add_mul, Rat.div_def, Rat.inv_pos, Rat.le_of_lt, Rat.mul_inv_cancel, Rat.mul_nonneg, Std.IsLinearOrder.toIsLinearPreorder, Std.IsLinearPreorder.toIsPreorder, congrArg
- `V174.between_add_within` (theorem, SumOfSquares:66) — 群間 + 群内 = 全体
  `∀ (g : Rat) (gs : List V174.Group), V174.between g gs + V174.within gs = V174.overall g gs`
  Library: Classical.byContradiction, Eq.symm, Lean.Grind.CommRing.Stepwise.core, Lean.Grind.CommRing.Stepwise.d_init, Lean.Grind.CommRing.Stepwise.imp_1eq, Lean.Grind.CommRing.Stepwise.mul, Lean.Grind.CommRing.Stepwise.simp, Lean.Grind.CommRing.Stepwise.unsat_eq, Lean.Grind.CommRing.diseq0_to_eq, Lean.Grind.CommRing.diseq_to_eq, Lean.Grind.Semiring.mul_zero, Lean.Grind.instIsCharPRatOfNatNat, congrArg, congrFun'
- `V174.between_nonneg` (theorem, SumOfSquares:77) — 群間の 2乗和は 0 以上
  `∀ (g : Rat) (gs : List V174.Group), 0 ≤ V174.between g gs`
  Library: Classical.byContradiction, Lean.Grind.CommRing.le_int_module, Lean.Grind.CommRing.le_norm, Lean.Grind.CommRing.lt_int_module, Lean.Grind.CommRing.not_le_norm, Lean.Grind.Linarith.le_lt_combine, Lean.Grind.Linarith.le_norm, Lean.Grind.Linarith.lt_norm, Lean.Grind.Linarith.lt_unsat, Lean.Grind.instIsLinearOrderRat, Lean.Grind.instLawfulOrderLTRat, Lean.Grind.instOrderedAddRat, Lean.Grind.instOrderedRingRat, Rat.mul_nonneg, Std.IsLinearOrder.toIsLinearPreorder, Std.IsLinearPreorder.toIsPreorder, Std.instReflLeOfIsPreorder, Std.le_refl._simp_1, of_eq_true
- `V174.count_nonneg` (theorem, SumOfSquares:34) — 行の数は 0 以上
  `∀ (xs : List Rat), 0 ≤ V174.count xs`
  Library: Classical.byContradiction, Eq.symm, Eq.trans, Lean.Grind.CommRing.le_norm_expr, Lean.Grind.Order.eq_mp, Lean.Grind.Order.eq_trans_true, Lean.Grind.Order.le_eq_true_of_le_k, Lean.Grind.instIsLinearOrderRat, Lean.Grind.instLawfulOrderLTRat, Lean.Grind.instOrderedRingRat, Std.IsLinearOrder.toIsLinearPreorder, Std.IsLinearPreorder.toIsPreorder, Std.instReflLeOfIsPreorder, Std.le_refl._simp_1, eq_false, of_eq_true
- `V174.sq_nonneg` (theorem, SumOfSquares:26) — 差の 2乗の合計は 0 以上
  `∀ (c : Rat) (xs : List Rat), 0 ≤ V174.sq c xs`
  Library: Classical.byContradiction, Lean.Grind.CommRing.le_int_module, Lean.Grind.CommRing.le_norm, Lean.Grind.CommRing.lt_int_module, Lean.Grind.CommRing.not_le_norm, Lean.Grind.Linarith.le_lt_combine, Lean.Grind.Linarith.le_norm, Lean.Grind.Linarith.lt_norm, Lean.Grind.Linarith.lt_unsat, Lean.Grind.instIsLinearOrderRat, Lean.Grind.instLawfulOrderLTRat, Lean.Grind.instOrderedAddRat, Lean.Grind.instOrderedRingRat, Std.IsLinearOrder.toIsLinearPreorder, Std.IsLinearPreorder.toIsPreorder, Std.instReflLeOfIsPreorder, Std.le_refl._simp_1, of_eq_true
- `V174.sq_shift` (theorem, SumOfSquares:40) — 基準を m から g に替えたときの差の 2乗の合計
  `∀ (m g : Rat) (xs : List Rat), V174.sq g xs = V174.sq m xs + 2 * (m - g) * (V174.total xs - m * V174.count xs) + V174.count xs * ((m - g) * (m - g))`
  Library: Classical.byContradiction, Lean.Grind.CommRing.Stepwise.d_init, Lean.Grind.CommRing.Stepwise.imp_1eq, Rat.mul_zero, Rat.zero_mul, congr, congrArg
- `V174.square_nonneg` (theorem, SumOfSquares:18) — 2乗した値は 0 以上
  `∀ (a : Rat), 0 ≤ a * a`
  Library: Classical.byContradiction, Eq.symm, Eq.trans, Lean.Grind.CommRing.le_norm_expr, Lean.Grind.Order.eq_mp, Lean.Grind.Order.eq_trans_true, Lean.Grind.Order.le_eq_true_of_le_k, Lean.Grind.instIsLinearOrderRat, Lean.Grind.instLawfulOrderLTRat, Lean.Grind.instOrderedRingRat, Rat.le_total, Rat.mul_nonneg, Std.IsLinearOrder.toIsLinearPreorder, Std.IsLinearPreorder.toIsPreorder, eq_false
- `V174.within_nonneg` (theorem, SumOfSquares:85) — 群内の 2乗和は 0 以上
  `∀ (gs : List V174.Group), 0 ≤ V174.within gs`
  Library: Classical.byContradiction, Lean.Grind.CommRing.le_int_module, Lean.Grind.CommRing.le_norm, Lean.Grind.CommRing.lt_int_module, Lean.Grind.CommRing.not_le_norm, Lean.Grind.Linarith.le_lt_combine, Lean.Grind.Linarith.le_norm, Lean.Grind.Linarith.lt_norm, Lean.Grind.Linarith.lt_unsat, Lean.Grind.instIsLinearOrderRat, Lean.Grind.instLawfulOrderLTRat, Lean.Grind.instOrderedAddRat, Lean.Grind.instOrderedRingRat, Std.IsLinearOrder.toIsLinearPreorder, Std.IsLinearPreorder.toIsPreorder, Std.instReflLeOfIsPreorder, Std.le_refl._simp_1, of_eq_true
