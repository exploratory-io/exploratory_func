/-! #42083 2乗和の恒等式と効果量の範囲。値は有理数、行の数と群の数はいくつでもよい。 -/
namespace V174

/-- 基準 c からの差の 2乗の合計 -/
def sq (c : Rat) : List Rat → Rat
  | [] => 0
  | x :: xs => (x - c) * (x - c) + sq c xs

def total : List Rat → Rat
  | [] => 0
  | x :: xs => x + total xs

def count : List Rat → Rat
  | [] => 0
  | _ :: xs => 1 + count xs

/-- 2乗した値は 0 以上 -/
theorem square_nonneg (a : Rat) : 0 ≤ a * a := by
  rcases Rat.le_total (a := 0) (b := a) with h | h
  · exact Rat.mul_nonneg h h
  · have h' : 0 ≤ -a := by grind
    have := Rat.mul_nonneg h' h'
    grind

/-- 差の 2乗の合計は 0 以上 -/
theorem sq_nonneg (c : Rat) (xs : List Rat) : 0 ≤ sq c xs := by
  induction xs with
  | nil => simp [sq]
  | cons x xs ih =>
    have := square_nonneg (x - c)
    simp only [sq]; grind

/-- 行の数は 0 以上 -/
theorem count_nonneg (xs : List Rat) : 0 ≤ count xs := by
  induction xs with
  | nil => simp [count]
  | cons x xs ih => simp only [count]; grind

/-- 基準を m から g に替えたときの差の 2乗の合計 -/
theorem sq_shift (m g : Rat) (xs : List Rat) :
    sq g xs = sq m xs + 2 * (m - g) * (total xs - m * count xs) + count xs * ((m - g) * (m - g)) := by
  induction xs with
  | nil => simp [sq, total, count]; grind
  | cons x xs ih => simp only [sq, total, count]; rw [ih]; grind

/-- 群 1 つ。mean は値の合計を行の数で割った平均 -/
structure Group where
  values : List Rat
  mean : Rat
  isMean : mean * count values = total values

def within : List Group → Rat
  | [] => 0
  | a :: gs => sq a.mean a.values + within gs

/-- 重み無しの群間の 2乗和。行の数だけを掛ける -/
def between (g : Rat) : List Group → Rat
  | [] => 0
  | a :: gs => count a.values * ((a.mean - g) * (a.mean - g)) + between g gs

def overall (g : Rat) : List Group → Rat
  | [] => 0
  | a :: gs => sq g a.values + overall g gs

/-- 群間 + 群内 = 全体 -/
theorem between_add_within (g : Rat) (gs : List Group) : between g gs + within gs = overall g gs := by
  induction gs with
  | nil => simp [between, within, overall]; try grind
  | cons a gs ih =>
    have h := sq_shift a.mean g a.values
    have hm := a.isMean
    have hz : total a.values - a.mean * count a.values = 0 := by grind
    rw [hz] at h
    simp only [between, within, overall]; grind

/-- 群間の 2乗和は 0 以上 -/
theorem between_nonneg (g : Rat) (gs : List Group) : 0 ≤ between g gs := by
  induction gs with
  | nil => simp [between]
  | cons a gs ih =>
    have := Rat.mul_nonneg (count_nonneg a.values) (square_nonneg (a.mean - g))
    simp only [between]; grind

/-- 群内の 2乗和は 0 以上 -/
theorem within_nonneg (gs : List Group) : 0 ≤ within gs := by
  induction gs with
  | nil => simp [within]
  | cons a gs ih =>
    have := sq_nonneg a.mean a.values
    simp only [within]; grind

/-- Eta2乗 (群間 / 全体) は 0 以上 1 以下で、2乗和の分解も成り立つ -/
theorem effect_size_in_range (g : Rat) (gs : List Group) (h : 0 < overall g gs) :
    between g gs + within gs = overall g gs ∧
      0 ≤ between g gs / overall g gs ∧ between g gs / overall g gs ≤ 1 := by
  have e := between_add_within g gs
  have b := between_nonneg g gs
  have w := within_nonneg gs
  have i : 0 ≤ (overall g gs)⁻¹ := Rat.le_of_lt (Rat.inv_pos.mpr h)
  refine ⟨e, ?_, ?_⟩
  · rw [Rat.div_def]; exact Rat.mul_nonneg b i
  · have one : overall g gs * (overall g gs)⁻¹ = 1 := Rat.mul_inv_cancel _ (by grind)
    have rest := Rat.mul_nonneg w i
    have sum : between g gs * (overall g gs)⁻¹ + within gs * (overall g gs)⁻¹ = 1 := by rw [← Rat.add_mul, e, one]
    rw [Rat.div_def]; grind

/-! 直す前の式。分散の逆数の重みを付けた群間の 2乗和。群は A = 1,2,3 と B = 4,6,8。 -/
/-- 重み付きの平均と、それを使った2乗和。wa = 3/1、wb = 3/4 (行の数 / 分散) -/
def weightedBetween (wa wb ma mb : Rat) : Rat :=
  let g := (wa * ma + wb * mb) / (wa + wb)
  wa * ((ma - g) * (ma - g)) + wb * ((mb - g) * (mb - g))

/-- 直す前: 群間 + 群内 が全体に一致しない (全体は 34、群内は 10) -/
theorem before_breaks_identity : weightedBetween 3 (3 / 4) 2 6 + 10 ≠ 34 := by decide +kernel

/-- 直す前: 単位を 10 倍にすると Eta2乗 が変わる (重みは 1/100、群内は 100 倍) -/
theorem before_depends_on_unit :
    weightedBetween 3 (3 / 4) 2 6 / (weightedBetween 3 (3 / 4) 2 6 + 10) ≠
      weightedBetween (3 / 100) (3 / 400) 20 60 / (weightedBetween (3 / 100) (3 / 400) 20 60 + 1000) := by decide +kernel

/-- 直した後: 同じデータで 24 + 10 = 34 -/
theorem after_example : (3 * ((2 - 4) * (2 - 4)) + 3 * ((6 - 4) * (6 - 4)) : Rat) + 10 = 34 := by decide +kernel

end V174
