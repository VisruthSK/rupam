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

-- `mean(x)` as `sum(x) / sum(some(x))`: the count is zero exactly where the sum
-- is missing, so the division never divides by zero.
def countPresent (values : List (Option α)) : Nat :=
  values.countP Option.isSome

theorem countPresent_pos (f : α → α → α) (values : List (Option α)) :
    0 < countPresent values ↔ (reduceSkip f values).isSome = true := by
  rw [reduceSkip_isSome, countPresent, List.countP_pos_iff, List.any_eq_true]

end Rupam
