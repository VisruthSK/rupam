import Rupam.Scope
import Init.Data.List.Sort.Lemmas
import Init.Data.ByteArray.Lex

namespace Rupam

def utf8Before (a b : String) : Bool := decide (a.toUTF8 ≤ b.toUTF8)

theorem utf8Before_transitive (a b c : String) (ab : utf8Before a b) (bc : utf8Before b c) :
    utf8Before a c :=
  decide_eq_true (Std.le_trans (of_decide_eq_true ab) (of_decide_eq_true bc))

theorem utf8Before_total (a b : String) : utf8Before a b || utf8Before b a := by
  simp only [utf8Before, Bool.or_eq_true, decide_eq_true_eq]
  exact Std.le_total

-- Reverse only the present payload comparison for descending order.
def optionalBefore (le : α → α → Bool) (descending : Bool) : Option α → Option α → Bool
  | some a, some b => if descending then le b a else le a b
  | some _, none | none, none => true
  | none, some _ => false

theorem optionalBefore_transitive (le : α → α → Bool) (descending : Bool)
    (transitive : ∀ a b c, le a b → le b c → le a c)
    (a b c : Option α) (ab : optionalBefore le descending a b) (bc : optionalBefore le descending b c) :
    optionalBefore le descending a c := by
  cases a <;> cases b <;> cases c <;> cases descending <;>
    simp_all [optionalBefore]
  · exact transitive _ _ _ ab bc
  · exact transitive _ _ _ bc ab

theorem optionalBefore_total (le : α → α → Bool) (descending : Bool)
    (total : ∀ a b, le a b || le b a) (a b : Option α) :
    optionalBefore le descending a b || optionalBefore le descending b a := by
  cases a <;> cases b <;> cases descending <;> simp [optionalBefore, total]

theorem optionalBefore_missing_last (le : α → α → Bool) (descending : Bool) (value : α) :
    optionalBefore le descending (some value) none = true ∧
      optionalBefore le descending none (some value) = false :=
  ⟨rfl, rfl⟩

def Group.arrange (group : Group domain) (le : Row domain → Row domain → Bool) : Group domain :=
  ⟨group.rows.mergeSort le, (List.mergeSort_perm group.rows le).nodup_iff.mpr group.unique⟩

theorem Group.arrange_permutation (group : Group domain) (le : Row domain → Row domain → Bool) :
    (group.arrange le).rows.Perm group.rows :=
  List.mergeSort_perm group.rows le

theorem Group.arrange_sorted (group : Group domain) (le : Row domain → Row domain → Bool)
    (transitive : ∀ a b c, le a b → le b c → le a c)
    (total : ∀ a b, le a b || le b a) :
    (group.arrange le).rows.Pairwise (fun a b => le a b = true) :=
  List.pairwise_mergeSort transitive total group.rows

theorem Group.arrange_strict_of_unique (group : Group domain)
    (le : Row domain → Row domain → Bool)
    (transitive : ∀ a b c, le a b → le b c → le a c)
    (total : ∀ a b, le a b || le b a)
    (noTies : ∀ a b, le a b → le b a → a = b) :
    (group.arrange le).rows.Pairwise (fun a b => le a b = true ∧ le b a = false) := by
  apply (group.arrange_sorted le transitive total).imp₂ _ (group.arrange le).unique
  intro a b before different
  exact ⟨before, Bool.eq_false_iff.mpr (fun after => different (noTies a b before after))⟩

-- The caller has already checked that the supplied observation order has no ties.
def Group.sliceHead (group : Group domain) {le : Row domain → Row domain → Bool}
    (_order : group.rows.Pairwise (fun a b => le a b = true ∧ le b a = false))
    (count : Nat) : Group domain :=
  ⟨group.rows.take count, (List.take_sublist count group.rows).nodup group.unique⟩

variable {domain : Domain} {le : Row domain → Row domain → Bool}

theorem Group.sliceHead_length (group : Group domain)
    (order : group.rows.Pairwise (fun a b => le a b = true ∧ le b a = false)) (count : Nat) :
    (group.sliceHead order count).rows.length = min count group.rows.length :=
  List.length_take

theorem Group.sliceHead_order (group : Group domain)
    (order : group.rows.Pairwise (fun a b => le a b = true ∧ le b a = false)) (count : Nat) :
    (group.sliceHead order count).rows.Pairwise (fun a b => le a b = true ∧ le b a = false) :=
  order.sublist (List.take_sublist count group.rows)

theorem Group.sliceHead_at (group : Group domain)
    (order : group.rows.Pairwise (fun a b => le a b = true ∧ le b a = false)) (count : Nat)
    (position : Fin (group.sliceHead order count).rows.length) :
    (group.sliceHead order count).rows[position.val] =
      group.rows[position.val]'(Nat.lt_of_lt_of_le position.isLt
        (List.take_sublist count group.rows).length_le) := by
  exact List.getElem_take

inductive Shift where
  | lag
  | lead

def Shift.source (shift : Shift) (offset : Nat) (atPosition : Fin size) : Option (Fin size) :=
  match shift with
  | .lag =>
    if offset ≤ atPosition.val then some ⟨atPosition.val - offset, by omega⟩ else none
  | .lead =>
    if within : atPosition.val + offset < size then some ⟨atPosition.val + offset, within⟩ else none

theorem Shift.lag_source_iff (offset : Nat) (atPosition source : Fin size) :
    Shift.lag.source offset atPosition = some source ↔ source.val + offset = atPosition.val := by
  rw [Shift.source]
  split <;> rename_i within
  · simp only [Option.some.injEq, Fin.ext_iff]
    omega
  · simp
    omega

theorem Shift.lead_source_iff (offset : Nat) (atPosition source : Fin size) :
    Shift.lead.source offset atPosition = some source ↔ atPosition.val + offset = source.val := by
  rw [Shift.source]
  split <;> rename_i within
  · simp only [Option.some.injEq, Fin.ext_iff]
  · have bounded := source.isLt
    simp
    omega

theorem Shift.lag_boundary (offset : Nat) (atPosition : Fin size) :
    Shift.lag.source offset atPosition = none ↔ atPosition.val < offset := by
  simp [Shift.source]

theorem Shift.lead_boundary (offset : Nat) (atPosition : Fin size) :
    Shift.lead.source offset atPosition = none ↔ size ≤ atPosition.val + offset := by
  simp [Shift.source]

theorem Shift.source_zero (shift : Shift) (atPosition : Fin size) :
    shift.source 0 atPosition = some atPosition := by
  cases shift with
  | lag => exact (Shift.lag_source_iff 0 _ _).mpr (Nat.add_zero _)
  | lead => exact (Shift.lead_source_iff 0 _ _).mpr (Nat.add_zero _)

-- A supplied order enumerates exactly the enclosing rows. The sorting
-- expressions and their totality have already been checked.
structure OrderedScope (scope : EvaluationScope) where
  member : Fin scope.positions.length → scope.Member
  position : scope.Member → Fin scope.positions.length
  member_position : ∀ row, member (position row) = row
  position_member : ∀ slot, position (member slot) = slot

theorem EvaluationScope.mem_members {scope : EvaluationScope} (row : scope.Member) :
    row ∈ scope.members := by
  simp [EvaluationScope.members]

def OrderedScope.shift (order : OrderedScope scope) (direction : Shift) (offset : Nat)
    (fallback : Option α) (input : ScopedCalculation scope (Option α)) :
    ScopedCalculation scope (Option α) :=
  input.transform fun values => .ok fun row =>
    match direction.source offset (order.position row) with
    | some slot => values (order.member slot) (EvaluationScope.mem_members _)
    | none => fallback

theorem OrderedScope.shift_at_source (order : OrderedScope scope) (direction : Shift)
    (offset : Nat) (fallback : Option α) (input : ScopedCalculation scope (Option α))
    (first : scope.Member) (rest : List scope.Member) {values output}
    (readWhole : input.run scope.members = .ok values)
    (shifted : (order.shift direction offset fallback input).run (first :: rest) = .ok output)
    (row : scope.Member) (demanded : row ∈ first :: rest) (source : Fin scope.positions.length)
    (within : direction.source offset (order.position row) = some source) :
    output row demanded = values (order.member source) (EvaluationScope.mem_members _) := by
  unfold shift at shifted
  rw [ScopedCalculation.transform_at _ _ first rest readWhole rfl] at shifted
  cases shifted
  simp [within]

theorem OrderedScope.shift_at_boundary (order : OrderedScope scope) (direction : Shift)
    (offset : Nat) (fallback : Option α) (input : ScopedCalculation scope (Option α))
    (first : scope.Member) (rest : List scope.Member) {values output}
    (readWhole : input.run scope.members = .ok values)
    (shifted : (order.shift direction offset fallback input).run (first :: rest) = .ok output)
    (row : scope.Member) (demanded : row ∈ first :: rest)
    (outside : direction.source offset (order.position row) = none) :
    output row demanded = fallback := by
  unfold shift at shifted
  rw [ScopedCalculation.transform_at _ _ first rest readWhole rfl] at shifted
  cases shifted
  simp [outside]

theorem OrderedScope.shift_zero (order : OrderedScope scope) (direction : Shift)
    (fallback : Option α) (input : ScopedCalculation scope (Option α))
    (first : scope.Member) (rest : List scope.Member) {values}
    (readWhole : input.run scope.members = .ok values) :
    (order.shift direction 0 fallback input).run (first :: rest) =
      .ok (fun row _ => values row (EvaluationScope.mem_members row)) := by
  unfold shift
  rw [ScopedCalculation.transform_at _ _ first rest readWhole rfl]
  simp [Shift.source_zero, order.member_position]

end Rupam
