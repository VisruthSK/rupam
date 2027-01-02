import Rupam.Core
import Init.Data.Int.Lemmas
import Init.Data.Int.DivMod.Lemmas

namespace Rupam

theorem checkedInt_ok_iff {value : RInt} :
    checkedInt n = .ok value ↔ value.val = n := by
  constructor
  · unfold checkedInt
    split
    · intro success
      cases success
      rfl
    · intro impossible
      cases impossible
  · intro same
    subst n
    exact checkedInt_ok value.val value.property

theorem checkedInt_overflow_iff :
    checkedInt n = .error .arithmeticOverflow ↔ ¬ Portable n := by
  unfold checkedInt
  split <;> simp_all

theorem checkedInt_succeeds_iff : (∃ value, checkedInt n = .ok value) ↔ Portable n := by
  constructor
  · rintro ⟨value, checked⟩
    rw [← checkedInt_ok_iff.mp checked]
    exact value.property
  · intro fits
    exact ⟨⟨n, fits⟩, checkedInt_ok n fits⟩

def negateInt (x : RInt) : RInt :=
  ⟨-x.val, by
    have bounds := x.property
    unfold Portable at bounds ⊢
    omega⟩

def subtractInt (x y : RInt) : Outcome RInt := checkedInt (x.val - y.val)

theorem subtractInt_overflow_iff (x y : RInt) :
    subtractInt x y = .error .arithmeticOverflow ↔
      x.val - y.val < -intMax ∨ intMax < x.val - y.val := by
  rw [subtractInt, checkedInt_overflow_iff]
  unfold Portable
  omega

theorem subtractInt_bounds {x y result : RInt} {a b c d : Int}
    (hx : a ≤ x.val ∧ x.val ≤ b) (hy : c ≤ y.val ∧ y.val ≤ d)
    (evaluated : subtractInt x y = .ok result) :
    a - d ≤ result.val ∧ result.val ≤ b - c := by
  rw [checkedInt_ok_iff.mp evaluated]
  omega

theorem subtractInt_no_overflow_of_bounds {x y : RInt} {a b c d : Int}
    (hx : a ≤ x.val ∧ x.val ≤ b) (hy : c ≤ y.val ∧ y.val ≤ d)
    (fits : -intMax ≤ a - d ∧ b - c ≤ intMax) :
    ∃ result, subtractInt x y = .ok result := by
  rw [subtractInt, checkedInt_succeeds_iff]
  unfold Portable
  omega

theorem subtractInt_translation_injective (offset : RInt) {x y result : RInt}
    (left : subtractInt x offset = .ok result) (right : subtractInt y offset = .ok result) :
    x = y := by
  have same := (checkedInt_ok_iff.mp left).symm.trans (checkedInt_ok_iff.mp right)
  exact Subtype.ext (by omega)

def absInt (x : RInt) : RInt :=
  if x.val < 0 then negateInt x else x

theorem absInt_exact (x : RInt) : (absInt x).val = (x.val.natAbs : Int) := by
  unfold absInt
  split
  · change -x.val = (x.val.natAbs : Int)
    omega
  · omega

theorem absInt_positive_iff (x : RInt) : 0 < (absInt x).val ↔ x.val ≠ 0 := by
  rw [absInt_exact]
  omega

theorem addInt_bounds {x y result : RInt} {a b c d : Int}
    (hx : a ≤ x.val ∧ x.val ≤ b) (hy : c ≤ y.val ∧ y.val ≤ d)
    (evaluated : addInt x y = .ok result) :
    a + c ≤ result.val ∧ result.val ≤ b + d := by
  rw [checkedInt_ok_iff.mp evaluated]
  exact ⟨Int.add_le_add hx.1 hy.1, Int.add_le_add hx.2 hy.2⟩

theorem addInt_no_overflow_of_bounds {x y : RInt} {a b c d : Int}
    (hx : a ≤ x.val ∧ x.val ≤ b) (hy : c ≤ y.val ∧ y.val ≤ d)
    (fits : -intMax ≤ a + c ∧ b + d ≤ intMax) :
    ∃ result, addInt x y = .ok result := by
  have within : Portable (x.val + y.val) :=
    ⟨Int.le_trans fits.1 (Int.add_le_add hx.1 hy.1),
      Int.le_trans (Int.add_le_add hx.2 hy.2) fits.2⟩
  exact ⟨_, checkedInt_ok _ within⟩

theorem addInt_translation_injective (offset : RInt) {x y result : RInt}
    (left : addInt x offset = .ok result) (right : addInt y offset = .ok result) :
    x = y := by
  have same := (checkedInt_ok_iff.mp left).symm.trans (checkedInt_ok_iff.mp right)
  exact Subtype.ext (by omega)

theorem multiplyInt_nonnegative {x y result : RInt} (hx : 0 ≤ x.val) (hy : 0 ≤ y.val)
    (evaluated : multiplyInt x y = .ok result) : 0 ≤ result.val := by
  rw [checkedInt_ok_iff.mp evaluated]
  exact Int.mul_nonneg hx hy

theorem multiplyInt_positive {x y result : RInt} (hx : 0 < x.val) (hy : 0 < y.val)
    (evaluated : multiplyInt x y = .ok result) : 0 < result.val := by
  rw [checkedInt_ok_iff.mp evaluated]
  exact Int.mul_pos hx hy

private theorem scale_bounds {a b x : Int} (within : a ≤ x ∧ x ≤ b) (factor : Int) :
    min (a * factor) (b * factor) ≤ x * factor ∧
      x * factor ≤ max (a * factor) (b * factor) := by
  by_cases nonnegative : 0 ≤ factor
  · exact ⟨Int.le_trans (Int.min_le_left _ _) (Int.mul_le_mul_of_nonneg_right within.1 nonnegative),
      Int.le_trans (Int.mul_le_mul_of_nonneg_right within.2 nonnegative) (Int.le_max_right _ _)⟩
  · have nonpositive : factor ≤ 0 := by omega
    exact ⟨Int.le_trans (Int.min_le_right _ _) (Int.mul_le_mul_of_nonpos_right within.2 nonpositive),
      Int.le_trans (Int.mul_le_mul_of_nonpos_right within.1 nonpositive) (Int.le_max_left _ _)⟩

private theorem product_bounds {a b c d x y : Int} (hx : a ≤ x ∧ x ≤ b) (hy : c ≤ y ∧ y ≤ d) :
    min (min (a * c) (a * d)) (min (b * c) (b * d)) ≤ x * y ∧
      x * y ≤ max (max (a * c) (a * d)) (max (b * c) (b * d)) := by
  have left := scale_bounds hy a
  have right := scale_bounds hy b
  rw [Int.mul_comm c a, Int.mul_comm d a, Int.mul_comm y a] at left
  rw [Int.mul_comm c b, Int.mul_comm d b, Int.mul_comm y b] at right
  have result := scale_bounds hx y
  exact ⟨Int.le_trans (Int.le_min.mpr
    ⟨Int.le_trans (Int.min_le_left _ _) left.1, Int.le_trans (Int.min_le_right _ _) right.1⟩) result.1,
    Int.le_trans result.2 (Int.max_le.mpr
      ⟨Int.le_trans left.2 (Int.le_max_left _ _), Int.le_trans right.2 (Int.le_max_right _ _)⟩)⟩

theorem multiplyInt_bounds {x y result : RInt} {a b c d : Int}
    (hx : a ≤ x.val ∧ x.val ≤ b) (hy : c ≤ y.val ∧ y.val ≤ d)
    (evaluated : multiplyInt x y = .ok result) :
    min (min (a * c) (a * d)) (min (b * c) (b * d)) ≤ result.val ∧
      result.val ≤ max (max (a * c) (a * d)) (max (b * c) (b * d)) := by
  rw [checkedInt_ok_iff.mp evaluated]
  exact product_bounds hx hy

theorem multiplyInt_no_overflow_of_bounds {x y : RInt} {a b c d : Int}
    (hx : a ≤ x.val ∧ x.val ≤ b) (hy : c ≤ y.val ∧ y.val ≤ d)
    (fits : -intMax ≤ min (min (a * c) (a * d)) (min (b * c) (b * d)) ∧
      max (max (a * c) (a * d)) (max (b * c) (b * d)) ≤ intMax) :
    ∃ result, multiplyInt x y = .ok result := by
  rw [multiplyInt, checkedInt_succeeds_iff]
  have bounds := product_bounds hx hy
  exact ⟨Int.le_trans fits.1 bounds.1, Int.le_trans bounds.2 fits.2⟩

-- A checked caller supplies the nonzero-divisor obligation.
def divInt (x y : RInt) (_nonzero : y.val ≠ 0) : RInt :=
  ⟨x.val.tdiv y.val, by
    have magnitude := Int.natAbs_tdiv_le_natAbs x.val y.val
    have numerator := x.property
    unfold Portable at numerator ⊢
    omega⟩

theorem divInt_truncates (x y : RInt) (nonzero : y.val ≠ 0) :
    (divInt x y nonzero).val.natAbs = x.val.natAbs / y.val.natAbs :=
  Int.natAbs_tdiv x.val y.val

theorem divInt_sign (x y : RInt) (nonzero : y.val ≠ 0) :
    (divInt x y nonzero).val.sign =
      if x.val.natAbs < y.val.natAbs then 0 else x.val.sign * y.val.sign :=
  Int.sign_tdiv x.val y.val

private theorem fmod_between_of_negative (a b : Int) (negative : b < 0) :
    b < a.fmod b ∧ a.fmod b ≤ 0 := by
  have positive : 0 < -b := by omega
  have lower := Int.fmod_nonneg_of_pos (-a) positive
  have upper := Int.fmod_lt_of_pos (-a) positive
  rw [Int.neg_fmod_neg] at lower upper
  omega

def modInt (x y : RInt) (nonzero : y.val ≠ 0) : RInt :=
  ⟨x.val.fmod y.val, by
    have divisor := y.property
    unfold Portable at divisor ⊢
    by_cases positive : 0 < y.val
    · have lower := Int.fmod_nonneg_of_pos x.val positive
      have upper := Int.fmod_lt_of_pos x.val positive
      omega
    · have bounds := fmod_between_of_negative x.val y.val (by omega)
      omega⟩

theorem modInt_sign (x y : RInt) (nonzero : y.val ≠ 0) :
    (0 < y.val → 0 ≤ (modInt x y nonzero).val ∧ (modInt x y nonzero).val < y.val) ∧
    (y.val < 0 → y.val < (modInt x y nonzero).val ∧ (modInt x y nonzero).val ≤ 0) :=
  ⟨fun positive => ⟨Int.fmod_nonneg_of_pos x.val positive, Int.fmod_lt_of_pos x.val positive⟩,
    fmod_between_of_negative x.val y.val⟩

theorem modInt_exact (x y : RInt) (nonzero : y.val ≠ 0) :
    (modInt x y nonzero).val + y.val * (x.val.fdiv y.val) = x.val :=
  Int.fmod_add_mul_fdiv x.val y.val

end Rupam
