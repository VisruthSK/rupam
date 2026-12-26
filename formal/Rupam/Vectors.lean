import Rupam.IntegerRefinements
import Rupam.IntegerPatterns
import Init.Data.List.OfFn

namespace Rupam

def indexPosition (size : Nat) (index : RInt) : Option (Fin size) :=
  if within : 1 ≤ index.val ∧ index.val ≤ (size : Int) then
    some ⟨(index.val - 1).toNat, by omega⟩
  else none

theorem indexPosition_iff (index : RInt) (position : Fin size) :
    indexPosition size index = some position ↔ index.val = (position.val : Int) + 1 := by
  unfold indexPosition
  have bounded := position.isLt
  split
  · simp only [Option.some.injEq, Fin.ext_iff]
    omega
  · simp
    omega

theorem indexPosition_out_of_bounds (size : Nat) (index : RInt) :
    indexPosition size index = none ↔ index.val < 1 ∨ (size : Int) < index.val := by
  unfold indexPosition
  split <;> simp_all <;> omega

def indexVector (values : Vector α size) (index : RInt) : Option α :=
  (indexPosition size index).map values.get

theorem indexVector_at (values : Vector α size) (index : RInt) (position : Fin size)
    (same : index.val = (position.val : Int) + 1) :
    indexVector values index = some (values.get position) := by
  rw [indexVector, (indexPosition_iff index position).mpr same]
  rfl

theorem indexVector_out_of_bounds (values : Vector α size) (index : RInt) :
    indexVector values index = none ↔ index.val < 1 ∨ (size : Int) < index.val := by
  rw [← indexPosition_out_of_bounds size index]
  unfold indexVector
  cases indexPosition size index <;> simp

def indexVectorEnd (values : Vector α size) : Option α :=
  match size, values with
  | 0, _ => none
  | n + 1, values => some (values.get (Fin.last n))

theorem indexVectorEnd_succeeds_iff (values : Vector α size) :
    (∃ value, indexVectorEnd values = some value) ↔ 0 < size := by
  cases size <;> simp [indexVectorEnd]

-- Both inclusive endpoints have already been checked against the vector size.
def sliceAtPositions (values : Vector α size) (first last : Fin size) : List α :=
  (values.toList.drop first.val).take (last.val + 1 - first.val)

theorem sliceAtPositions_length (values : Vector α size) (first last : Fin size) :
    (sliceAtPositions values first last).length = last.val + 1 - first.val := by
  rw [sliceAtPositions, List.length_take, List.length_drop]
  have bounded := last.isLt
  simp only [Vector.length_toList]
  omega

theorem sliceAtPositions_at (values : Vector α size) (first last : Fin size)
    (offset : Fin (sliceAtPositions values first last).length) :
    ∃ within : first.val + offset.val < size,
      (sliceAtPositions values first last)[offset.val] = values[first.val + offset.val] := by
  have bounded := last.isLt
  have limit : offset.val < last.val + 1 - first.val :=
    Nat.lt_of_lt_of_le offset.isLt (Nat.le_of_eq (sliceAtPositions_length values first last))
  have within : first.val + offset.val < size := by omega
  refine ⟨within, ?_⟩
  simp only [sliceAtPositions, List.getElem_take, List.getElem_drop, Vector.getElem_toList]

-- Fold steps use the supplied accumulator type and stop at the first failure.
def reduceVector (values : Vector α size) (initial : β) (step : β → α → Outcome β) : Outcome β :=
  values.toList.foldlM step initial

theorem reduceVector_empty (initial : β) (step : β → α → Outcome β) :
    reduceVector (#v[] : Vector α 0) initial step = .ok initial := rfl

theorem reduceVector_push (values : Vector α size) (value : α) (initial : β)
    (step : β → α → Outcome β) :
    reduceVector (values.push value) initial step = (do
      let accumulator ← reduceVector values initial step
      step accumulator value) := by
  simp [reduceVector, Vector.toList_push, List.foldlM_append]

def memberOfVector [DecidableEq α] (value : Option α) (candidates : List (Option α)) : Option Bool :=
  match value with
  | none => none
  | some value =>
    if some value ∈ candidates then some true
    else if none ∈ candidates then none else some false

theorem memberOfVector_true_iff [DecidableEq α] (value : α) (candidates : List (Option α)) :
    memberOfVector (some value) candidates = some true ↔ some value ∈ candidates := by
  by_cases present : some value ∈ candidates <;> by_cases missing : none ∈ candidates <;>
    simp [memberOfVector, present, missing]

theorem memberOfVector_false_iff [DecidableEq α] (value : α) (candidates : List (Option α)) :
    memberOfVector (some value) candidates = some false ↔
      some value ∉ candidates ∧ none ∉ candidates := by
  by_cases present : some value ∈ candidates <;> by_cases missing : none ∈ candidates <;>
    simp [memberOfVector, present, missing]

theorem memberOfVector_unknown_iff [DecidableEq α] (value : α) (candidates : List (Option α)) :
    memberOfVector (some value) candidates = none ↔
      some value ∉ candidates ∧ none ∈ candidates := by
  by_cases present : some value ∈ candidates <;> by_cases missing : none ∈ candidates <;>
    simp [memberOfVector, present, missing]

-- Finite range expressions use portable endpoints, with an extra unit
-- removed from the corresponding end for each exclusive bound.
def integerRangeValues (lower upper : RInt) (includeLower includeUpper : Bool) : List RInt :=
  let first := lower.val + (if includeLower then 0 else 1)
  let last := upper.val - (if includeUpper then 0 else 1)
  List.ofFn fun position : Fin (last - first + 1).toNat =>
    ⟨first + (position.val : Int), by
      have lowerBound := lower.property.1
      have upperBound := upper.property.2
      have positionBound := position.isLt
      cases includeLower <;> cases includeUpper <;> simp_all <;>
        unfold Portable <;> omega⟩

theorem integerRangeValues_mem_iff (lower upper value : RInt) (includeLower includeUpper : Bool) :
    value ∈ integerRangeValues lower upper includeLower includeUpper ↔
      (if includeLower then lower.val ≤ value.val else lower.val < value.val) ∧
      (if includeUpper then value.val ≤ upper.val else value.val < upper.val) := by
  unfold integerRangeValues
  rw [List.mem_ofFn]
  constructor
  · rintro ⟨position, eq⟩
    have atPosition := congrArg Subtype.val eq
    have bounded := position.isLt
    cases includeLower <;> cases includeUpper <;> simp_all <;> omega
  · intro within
    let first := lower.val + (if includeLower then 0 else 1)
    let last := upper.val - (if includeUpper then 0 else 1)
    have offsets : first ≤ value.val ∧ value.val ≤ last := by
      cases includeLower <;> cases includeUpper <;> simp_all [first, last] <;> omega
    have bounded : (value.val - first).toNat < (last - first + 1).toNat := by omega
    refine ⟨⟨(value.val - first).toNat, bounded⟩, Subtype.ext ?_⟩
    change first + ((value.val - first).toNat : Int) = value.val
    omega

theorem integerRangeValues_increasing (lower upper : RInt) (includeLower includeUpper : Bool) :
    (integerRangeValues lower upper includeLower includeUpper).Pairwise
      (fun a b => a.val < b.val) := by
  rw [List.pairwise_iff_getElem]
  intro a b inA inB before
  simp only [integerRangeValues, List.getElem_ofFn]
  omega

theorem integerRangeValues_agrees_with_pattern (lower upper value : RInt)
    (includeLower includeUpper : Bool) :
    value ∈ integerRangeValues lower upper includeLower includeUpper ↔
      (IntegerRange.mk
        (if includeLower then .inclusive lower.val else .exclusive lower.val)
        (if includeUpper then .inclusive upper.val else .exclusive upper.val)).Covers value := by
  rw [integerRangeValues_mem_iff]
  cases includeLower <;> cases includeUpper <;> rfl

def increasingIntSequence (first last : RInt) (stride : Nat) (positive : 0 < stride) : List RInt :=
  if forward : first.val ≤ last.val then
    let distance := (last.val - first.val).toNat
    List.ofFn fun position : Fin (distance / stride + 1) =>
      ⟨first.val + ((position.val * stride : Nat) : Int), by
        have positionBound : position.val ≤ distance / stride := by omega
        have offsetBound := (Nat.le_div_iff_mul_le positive).mp positionBound
        have firstBound := first.property.1
        have lastBound := last.property.2
        unfold Portable
        dsimp [distance] at offsetBound
        omega⟩
  else []

theorem increasingIntSequence_mem_iff (first last value : RInt) (stride : Nat) (positive : 0 < stride) :
    value ∈ increasingIntSequence first last stride positive ↔
      value.val ≤ last.val ∧ ∃ k : Nat, value.val = first.val + ((k * stride : Nat) : Int) := by
  unfold increasingIntSequence
  split <;> rename_i forward
  · dsimp only
    rw [List.mem_ofFn]
    constructor
    · rintro ⟨position, eq⟩
      have positionBound := position.isLt
      have offsetBound := (Nat.le_div_iff_mul_le positive).mp
        (show position.val ≤ (last.val - first.val).toNat / stride by omega)
      have same : first.val + ((position.val * stride : Nat) : Int) = value.val := congrArg Subtype.val eq
      exact ⟨by omega, ⟨position.val, same.symm⟩⟩
    · rintro ⟨bounded, ⟨steps, same⟩⟩
      have offsetBound : steps * stride ≤ (last.val - first.val).toNat := by omega
      have stepsBound := (Nat.le_div_iff_mul_le positive).mpr offsetBound
      exact ⟨⟨steps, by omega⟩, Subtype.ext same.symm⟩
  · simp only [List.not_mem_nil, false_iff, not_and]
    rintro bounded ⟨k, same⟩
    omega

def integerSequence (first last step : RInt) (nonzero : step.val ≠ 0) : List RInt :=
  have positive : 0 < step.val.natAbs := by omega
  if step.val > 0 then increasingIntSequence first last step.val.natAbs positive
  else (increasingIntSequence (negateInt first) (negateInt last) step.val.natAbs positive).map negateInt

theorem integerSequence_mem_positive (first last step value : RInt)
    (nonzero : step.val ≠ 0) (positive : 0 < step.val) :
    value ∈ integerSequence first last step nonzero ↔
      value.val ≤ last.val ∧ ∃ k : Nat, value.val = first.val + ((k * step.val.natAbs : Nat) : Int) := by
  rw [integerSequence, ite_eq_left positive, increasingIntSequence_mem_iff]

theorem integerSequence_mem_negative (first last step value : RInt)
    (nonzero : step.val ≠ 0) (negative : step.val < 0) :
    value ∈ integerSequence first last step nonzero ↔
      last.val ≤ value.val ∧ ∃ k : Nat, value.val = first.val - ((k * step.val.natAbs : Nat) : Int) := by
  rw [integerSequence, ite_eq_right (by omega : ¬0 < step.val), List.mem_map]
  constructor
  · rintro ⟨candidate, member, equal⟩
    obtain ⟨within, ⟨steps, atStep⟩⟩ := (increasingIntSequence_mem_iff _ _ _ _ _).mp member
    have flipped : -candidate.val = value.val := congrArg Subtype.val equal
    change candidate.val ≤ -last.val at within
    change candidate.val = -first.val + ((steps * step.val.natAbs : Nat) : Int) at atStep
    exact ⟨by omega, ⟨steps, by omega⟩⟩
  · rintro ⟨within, ⟨steps, atStep⟩⟩
    refine ⟨negateInt value, (increasingIntSequence_mem_iff _ _ _ _ _).mpr ?_, ?_⟩
    · change -value.val ≤ -last.val ∧ ∃ k : Nat,
        -value.val = -first.val + ((k * step.val.natAbs : Nat) : Int)
      exact ⟨by omega, ⟨steps, by omega⟩⟩
    · exact Subtype.ext (by change -(-value.val) = value.val; omega)

theorem increasingIntSequence_ordered (first last : RInt) (stride : Nat) (positive : 0 < stride) :
    (increasingIntSequence first last stride positive).Pairwise (fun a b => a.val < b.val) := by
  unfold increasingIntSequence
  split
  · rw [List.pairwise_iff_getElem]
    intro a b inA inB before
    have steps := Nat.mul_lt_mul_of_pos_right before positive
    simp only [List.getElem_ofFn]
    omega
  · exact .nil

theorem integerSequence_ordered_positive (first last step : RInt)
    (nonzero : step.val ≠ 0) (positive : 0 < step.val) :
    (integerSequence first last step nonzero).Pairwise (fun a b => a.val < b.val) := by
  rw [integerSequence, ite_eq_left positive]
  exact increasingIntSequence_ordered _ _ _ _

theorem integerSequence_ordered_negative (first last step : RInt)
    (nonzero : step.val ≠ 0) (negative : step.val < 0) :
    (integerSequence first last step nonzero).Pairwise (fun a b => b.val < a.val) := by
  rw [integerSequence, ite_eq_right (by omega : ¬0 < step.val), List.pairwise_map]
  apply (increasingIntSequence_ordered _ _ _ _).imp
  intro a b before
  change -b.val < -a.val
  omega

end Rupam
