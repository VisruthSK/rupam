namespace Rupam

inductive Kind where
  | number
  | vector

abbrev Kind.Value : Kind → Type
  | .number => Int
  | .vector => List Int

def Kind.size : (kind : Kind) → kind.Value → Int
  | .number, n => n
  | .vector, xs => xs.length

structure Quantity where
  whole : Int
  terms : List (Int × Nat)

def total (lengths : Nat → Nat) : List (Int × Nat) → Int
  | [] => 0
  | term :: rest => term.1 * (lengths term.2 : Int) + total lengths rest

def Quantity.at (quantity : Quantity) (lengths : Nat → Nat) : Int :=
  quantity.whole + total lengths quantity.terms

def negated : List (Int × Nat) → List (Int × Nat)
  | [] => []
  | term :: rest => (-term.1, term.2) :: negated rest

theorem total_append (lengths : Nat → Nat) (a b : List (Int × Nat)) :
    total lengths (a ++ b) = total lengths a + total lengths b := by
  induction a with
  | nil => exact (Int.zero_add _).symm
  | cons term rest ih =>
    change term.1 * (lengths term.2 : Int) + total lengths (rest ++ b) =
      term.1 * (lengths term.2 : Int) + total lengths rest + total lengths b
    rw [ih, Int.add_assoc]

theorem total_negated (lengths : Nat → Nat) (terms : List (Int × Nat)) :
    total lengths (negated terms) = -total lengths terms := by
  induction terms with
  | nil => rfl
  | cons term rest ih =>
    change -term.1 * (lengths term.2 : Int) + total lengths (negated rest) =
      -(term.1 * (lengths term.2 : Int) + total lengths rest)
    rw [ih, Int.neg_add, Int.neg_mul]

theorem total_nonneg (lengths : Nat → Nat) (terms : List (Int × Nat))
    (positive : ∀ term ∈ terms, 0 ≤ term.1) : 0 ≤ total lengths terms := by
  induction terms with
  | nil => exact Int.le_refl 0
  | cons term rest ih =>
    exact Int.add_nonneg
      (Int.mul_nonneg (positive term (.head _)) (Int.natCast_nonneg _))
      (ih fun other member => positive other (.tail _ member))

def Quantity.plus (a b : Quantity) : Quantity :=
  ⟨a.whole + b.whole, a.terms ++ b.terms⟩

def Quantity.minus (a b : Quantity) : Quantity :=
  ⟨a.whole - b.whole, a.terms ++ negated b.terms⟩

def Quantity.items (first last : Quantity) : Quantity :=
  (last.minus first).plus ⟨1, []⟩

theorem Quantity.plus_at (a b : Quantity) (lengths : Nat → Nat) :
    (a.plus b).at lengths = a.at lengths + b.at lengths := by
  simp only [Quantity.plus, Quantity.at, total_append]
  omega

theorem Quantity.minus_at (a b : Quantity) (lengths : Nat → Nat) :
    (a.minus b).at lengths = a.at lengths - b.at lengths := by
  simp only [Quantity.minus, Quantity.at, total_append, total_negated]
  omega

theorem Quantity.items_at (first last : Quantity) (lengths : Nat → Nat) :
    (first.items last).at lengths = last.at lengths - first.at lengths + 1 := by
  rw [Quantity.items, Quantity.plus_at, Quantity.minus_at]
  rfl

def Quantity.between (first last : Quantity) : Option Quantity :=
  if (first.items last).terms = [] then some ⟨max (first.items last).whole 0, []⟩
  else if 0 ≤ (first.items last).whole ∧ ∀ term ∈ (first.items last).terms, 0 ≤ term.1 then
    some (first.items last)
  else none

theorem Quantity.between_at {first last count : Quantity} (found : first.between last = some count) (lengths : Nat → Nat) :
    count.at lengths = ((last.at lengths - first.at lengths + 1).toNat : Int) := by
  rw [← Quantity.items_at]
  unfold Quantity.between at found
  split at found
  next empty =>
    cases found
    simp only [Quantity.at, empty, total]
    omega
  next =>
    split at found
    next certain =>
      cases found
      have terms := total_nonneg lengths _ certain.2
      have whole := certain.1
      simp only [Quantity.at]
      omega
    next => cases found

inductive Sized : Kind → Type where
  | literal (n : Int) : Sized .number
  | length (xs : Sized .vector) : Sized .number
  | plus (a b : Sized .number) : Sized .number
  | minus (a b : Sized .number) : Sized .number
  | named (vector : Nat) : Sized .vector
  | listed (xs : List Int) : Sized .vector
  | range (first last : Sized .number) : Sized .vector
  | mapped (f : Int → Int) (xs : Sized .vector) : Sized .vector
  | chosen (condition : Bool) (yes no : Sized kind) : Sized kind
  | each (f : Int → Int → Int) (xs ys : Sized .vector) : Sized .vector

def both (f : α → β → Option γ) : Option α → Option β → Option γ
  | some a, some b => f a b
  | _, _ => none

theorem both_some (found : both f a b = some c) :
    ∃ x y, a = some x ∧ b = some y ∧ f x y = some c := by
  cases a with
  | none => cases found
  | some x =>
    cases b with
    | none => cases found
    | some y => exact ⟨x, y, rfl, rfl, found⟩

def sideBySide (f : Int → Int → Int) (xs ys : List Int) : Option (List Int) :=
  if xs.length = ys.length then some (List.zipWith f xs ys) else none

def Sized.eval (vectors : Nat → List Int) : Sized kind → Option kind.Value
  | .literal n => some n
  | .length xs => (xs.eval vectors).map fun items => (items.length : Int)
  | .plus a b => both (fun x y => some (x + y)) (a.eval vectors) (b.eval vectors)
  | .minus a b => both (fun x y => some (x - y)) (a.eval vectors) (b.eval vectors)
  | .named vector => some (vectors vector)
  | .listed xs => some xs
  | .range first last =>
    both (fun x y => some ((List.range (y - x + 1).toNat).map fun (k : Nat) => x + (k : Int)))
      (first.eval vectors) (last.eval vectors)
  | .mapped f xs => (xs.eval vectors).map fun items => items.map f
  | .chosen condition yes no => if condition then yes.eval vectors else no.eval vectors
  | .each f xs ys => both (sideBySide f) (xs.eval vectors) (ys.eval vectors)

def same (a b : Quantity) : Option Quantity :=
  if a.whole = b.whole ∧ a.terms = b.terms then some a else none

def Sized.measure : Sized kind → Option Quantity
  | .literal n => some ⟨n, []⟩
  | .length xs => xs.measure
  | .plus a b => both (fun p q => some (p.plus q)) a.measure b.measure
  | .minus a b => both (fun p q => some (p.minus q)) a.measure b.measure
  | .named vector => some ⟨0, [(1, vector)]⟩
  | .listed xs => some ⟨xs.length, []⟩
  | .range first last => both Quantity.between first.measure last.measure
  | .mapped _ xs => xs.measure
  | .chosen _ yes no => both same yes.measure no.measure
  | .each _ xs ys => xs.measure.or ys.measure

theorem Sized.measure_sound (vectors : Nat → List Int) (term : Sized kind) :
    ∀ {count value}, term.measure = some count → term.eval vectors = some value →
      kind.size value = count.at fun vector => (vectors vector).length := by
  induction term with
  | literal n =>
    intro count value measured evaluated
    cases measured
    cases evaluated
    exact (Int.add_zero n).symm
  | length xs ih =>
    intro count value measured evaluated
    obtain ⟨items, found, equal⟩ := Option.map_eq_some_iff.mp evaluated
    cases equal
    exact ih measured found
  | plus a b iha ihb =>
    intro count value measured evaluated
    obtain ⟨p, q, left, right, joined⟩ := both_some measured
    obtain ⟨x, y, first, second, sum⟩ := both_some evaluated
    cases joined
    cases sum
    rw [Quantity.plus_at, ← iha left first, ← ihb right second]
    rfl
  | minus a b iha ihb =>
    intro count value measured evaluated
    obtain ⟨p, q, left, right, joined⟩ := both_some measured
    obtain ⟨x, y, first, second, difference⟩ := both_some evaluated
    cases joined
    cases difference
    rw [Quantity.minus_at, ← iha left first, ← ihb right second]
    rfl
  | named vector =>
    intro count value measured evaluated
    cases measured
    cases evaluated
    simp [Kind.size, Quantity.at, total]
  | listed xs =>
    intro count value measured evaluated
    cases measured
    cases evaluated
    exact (Int.add_zero _).symm
  | range first last ihFirst ihLast =>
    intro count value measured evaluated
    obtain ⟨p, q, left, right, joined⟩ := both_some measured
    obtain ⟨x, y, low, high, items⟩ := both_some evaluated
    cases items
    rw [Quantity.between_at joined, ← ihFirst left low, ← ihLast right high]
    simp [Kind.size]
  | mapped f xs ih =>
    intro count value measured evaluated
    obtain ⟨items, found, equal⟩ := Option.map_eq_some_iff.mp evaluated
    cases equal
    have size := ih measured found
    simpa [Kind.size] using size
  | chosen condition yes no ihYes ihNo =>
    intro count value measured evaluated
    obtain ⟨p, q, left, right, joined⟩ := both_some measured
    unfold same at joined
    split at joined
    next agree =>
      cases joined
      cases condition with
      | true => exact ihYes left evaluated
      | false =>
        have size := ihNo right evaluated
        rw [size]
        simp only [Quantity.at, agree.1, agree.2]
    next => cases joined
  | each f xs ys ihLeft ihRight =>
    intro count value measured evaluated
    obtain ⟨left, right, first, second, joined⟩ := both_some evaluated
    unfold sideBySide at joined
    split at joined
    next equal =>
      cases joined
      have size : Kind.size .vector (List.zipWith f left right) = (left.length : Int) := by
        simp [Kind.size, equal]
      rw [size]
      cases known : xs.measure with
      | some found =>
        rw [Sized.measure, known] at measured
        cases measured
        exact ihLeft known first
      | none =>
        rw [Sized.measure, known] at measured
        rw [equal]
        exact ihRight measured second
    next => cases joined

theorem Sized.each_proved (left : Sized .vector) (right : Sized .vector)
    (knownLeft : left.measure = some count) (knownRight : right.measure = some count)
    (first : left.eval vectors = some xs) (second : right.eval vectors = some ys) :
    (Sized.each f left right).eval vectors = some (List.zipWith f xs ys) := by
  have equal := (left.measure_sound vectors knownLeft first).trans
    (right.measure_sound vectors knownRight second).symm
  have lengths : xs.length = ys.length := Int.ofNat.inj equal
  rw [Sized.eval, first, second]
  simp [both, sideBySide, lengths]

theorem Sized.each_refuted (left : Sized .vector) (right : Sized .vector)
    (knownLeft : left.measure = some ⟨m, []⟩) (knownRight : right.measure = some ⟨n, []⟩)
    (different : m ≠ n) : (Sized.each f left right).eval vectors = none := by
  cases evaluated : (Sized.each f left right).eval vectors with
  | none => rfl
  | some value =>
    obtain ⟨xs, ys, first, second, joined⟩ := both_some evaluated
    unfold sideBySide at joined
    split at joined
    next equal =>
      have sizeLeft := left.measure_sound vectors knownLeft first
      have sizeRight := right.measure_sound vectors knownRight second
      simp only [Kind.size, Quantity.at, total] at sizeLeft sizeRight
      omega
    next => cases joined

end Rupam
