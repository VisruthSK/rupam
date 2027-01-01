import Rupam.Core

namespace Rupam

-- `nonzero(x)` in lib/library.rp.
def nonzero [DecidableEq α] (zero : α) (value : Option α) : Option α :=
  value.filter (· ≠ zero)

-- `coalesce(x != 0, FALSE)`
def surelyNonzero [DecidableEq α] (zero : α) (value : Option α) : Bool :=
  (value.map fun v => decide (v ≠ zero)).getD false

theorem nonzero_eq_guard [DecidableEq α] (zero : α) (value : Option α) :
    nonzero zero value = if surelyNonzero zero value then value else none := by
  cases value with
  | none => rfl
  | some v => by_cases h : v = zero <;> simp [nonzero, surelyNonzero, h]

theorem nonzero_ne_zero [DecidableEq α] {zero v : α} {value : Option α}
    (present : nonzero zero value = some v) : v ≠ zero := by
  simpa using (Option.filter_eq_some_iff.mp present).2

-- Dividing by `nonzero(d)` is dividing under the guard `d != 0`. This is what
-- lets `standardize` be `(x - middle) / nonzero(spread)`.
theorem divide_by_nonzero [DecidableEq β] (divide : α → β → Outcome γ) (zero : β)
    (value : Option α) (divisor : Option β) :
    lift₂ divide value (nonzero zero divisor) =
      if surelyNonzero zero divisor then lift₂ divide value divisor else .ok none := by
  rw [nonzero_eq_guard]
  split
  · rfl
  · cases value <;> rfl

-- `None` is the identity that a reduction's combine function lacks, so "None
-- over no present values" needs no rule of its own.
def combine (f : α → α → α) : Option α → Option α → Option α
  | none, b => b
  | a, none => a
  | some a, some b => some (f a b)

def reduceSkip (f : α → α → α) (values : List (Option α)) : Option α :=
  values.foldr (combine f) none

theorem combine_none (f : α → α → α) (a : Option α) : combine f a none = a := by
  cases a <;> rfl

theorem combine_assoc (f : α → α → α) (assoc : ∀ a b c, f (f a b) c = f a (f b c))
    (a b c : Option α) :
    combine f (combine f a b) c = combine f a (combine f b c) := by
  cases a <;> cases b <;> cases c <;> simp [combine, assoc]

theorem combine_isSome (f : α → α → α) (a b : Option α) :
    (combine f a b).isSome = (a.isSome || b.isSome) := by
  cases a <;> cases b <;> rfl

theorem reduceSkip_isSome (f : α → α → α) (values : List (Option α)) :
    (reduceSkip f values).isSome = values.any Option.isSome := by
  induction values with
  | nil => rfl
  | cons head tail ih =>
    rw [List.any_cons, ← ih]
    exact combine_isSome f head (reduceSkip f tail)

-- Why `mean(x)` is present in every group of `by =` when `x` is required.
theorem reduceSkip_present (f : α → α → α) (values : List α) (rows : values ≠ []) :
    (reduceSkip f (values.map some)).isSome = true := by
  rw [reduceSkip_isSome]
  cases values with
  | nil => exact absurd rfl rows
  | cons _ _ => rfl

-- A reduction may be computed in parts.
theorem reduceSkip_append (f : α → α → α) (assoc : ∀ a b c, f (f a b) c = f a (f b c))
    (xs ys : List (Option α)) :
    reduceSkip f (xs ++ ys) = combine f (reduceSkip f xs) (reduceSkip f ys) := by
  induction xs with
  | nil => rfl
  | cons head tail ih =>
    show combine f head (reduceSkip f (tail ++ ys)) = _
    rw [ih, ← combine_assoc f assoc]
    rfl

-- `any` and `all` under `keep`. Unlike the other combine functions, a decisive value
-- wins over a missing one, so missing is not the identity here.
def kleene (decisive : Bool) : Option Bool → Option Bool → Option Bool
  | some a, some b => some (if a = decisive then a else b)
  | some a, none => if a = decisive then some a else none
  | none, some b => if b = decisive then some b else none
  | none, none => none

def reduceKeep (decisive : Bool) (values : List (Option Bool)) : Option Bool :=
  values.foldr (kleene decisive) (some !decisive)

theorem kleene_identity (decisive : Bool) (a : Option Bool) :
    kleene decisive (some !decisive) a = a := by
  cases decisive <;> rcases a with _ | a <;> first | rfl | (cases a <;> rfl)

theorem kleene_assoc (decisive : Bool) (a b c : Option Bool) :
    kleene decisive (kleene decisive a b) c = kleene decisive a (kleene decisive b c) := by
  cases decisive <;> rcases a with _ | _ | _ <;> rcases b with _ | _ | _ <;>
    rcases c with _ | _ | _ <;> rfl

theorem reduceKeep_append (decisive : Bool) (xs ys : List (Option Bool)) :
    reduceKeep decisive (xs ++ ys) =
      kleene decisive (reduceKeep decisive xs) (reduceKeep decisive ys) := by
  induction xs with
  | nil => exact (kleene_identity decisive _).symm
  | cons head tail ih =>
    show kleene decisive head (reduceKeep decisive (tail ++ ys)) = _
    rw [ih, ← kleene_assoc]
    rfl

-- Under `skip`, and on a column with no missing values, the result is present.
theorem reduceKeep_present (decisive : Bool) (values : List Bool) :
    (reduceKeep decisive (values.map some)).isSome = true := by
  induction values with
  | nil => rfl
  | cons head tail ih =>
    show (kleene decisive (some head) (reduceKeep decisive (tail.map some))).isSome = true
    cases h : reduceKeep decisive (tail.map some) with
    | none => simp [h] at ih
    | some _ => rfl

theorem reduceKeep_decisive (decisive : Bool) (values : List (Option Bool)) :
    reduceKeep decisive values = some decisive ↔ some decisive ∈ values := by
  induction values with
  | nil => cases decisive <;> simp [reduceKeep]
  | cons head tail ih =>
    show kleene decisive head (reduceKeep decisive tail) = some decisive ↔ _
    rw [List.mem_cons, ← ih]
    generalize reduceKeep decisive tail = rest
    cases decisive <;> rcases head with _ | _ | _ <;> rcases rest with _ | _ | _ <;>
      simp [kleene]

-- `mean(x)` as `sum(x) / sum(some(x))`: the count is zero exactly where the sum
-- is missing, so the division never divides by zero.
def countPresent (values : List (Option α)) : Nat :=
  values.countP Option.isSome

theorem countPresent_pos (f : α → α → α) (values : List (Option α)) :
    0 < countPresent values ↔ (reduceSkip f values).isSome = true := by
  rw [reduceSkip_isSome, countPresent, List.countP_pos_iff, List.any_eq_true]

-- `pmin(a, b)` and `pmax(a, b)` in lib/library.rp.
def pmin [LE α] [DecidableLE α] (a b : α) : α := if a ≤ b then a else b
def pmax [LE α] [DecidableLE α] (a b : α) : α := if b ≤ a then a else b

theorem pmin_is_one [LE α] [DecidableLE α] (a b : α) : pmin a b = a ∨ pmin a b = b := by
  unfold pmin; split <;> simp

theorem pmax_is_one [LE α] [DecidableLE α] (a b : α) : pmax a b = a ∨ pmax a b = b := by
  unfold pmax; split <;> simp

theorem pmin_le [LE α] [DecidableLE α] (refl : ∀ a : α, a ≤ a)
    (total : ∀ a b : α, a ≤ b ∨ b ≤ a) (a b : α) : pmin a b ≤ a ∧ pmin a b ≤ b := by
  unfold pmin
  split
  · exact ⟨refl a, by assumption⟩
  · rename_i above
    exact ⟨(total a b).resolve_left above, refl b⟩

theorem le_pmax [LE α] [DecidableLE α] (refl : ∀ a : α, a ≤ a)
    (total : ∀ a b : α, a ≤ b ∨ b ≤ a) (a b : α) : a ≤ pmax a b ∧ b ≤ pmax a b := by
  unfold pmax
  split
  · exact ⟨refl a, by assumption⟩
  · rename_i below
    exact ⟨(total b a).resolve_left below, refl b⟩

-- `floor(x)` is `x - x % 1.0`. On exact numbers that is the whole number at or below `x`.
theorem floor_by_remainder (n d : Int) (positive : 0 < d) :
    (n - n % d) % d = 0 ∧ n - n % d ≤ n ∧ n < n - n % d + d := by
  have low := Int.emod_nonneg n (Int.ne_of_gt positive)
  have high := Int.emod_lt_of_pos n positive
  refine ⟨?_, by omega, by omega⟩
  rw [Int.sub_emod, Int.emod_emod, Int.sub_self, Int.zero_emod]

end Rupam
