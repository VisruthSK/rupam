import Rupam.Core

namespace Rupam

inductive Known (α : Type) where
  | value (value : α)
  | fails
  | unknown

def Known.ofOutcome : Outcome α → Known α
  | .ok value => .value value
  | .error _ => .fails

def Known.map (f : α → β) : Known α → Known β
  | .value value => .value (f value)
  | .fails => .fails
  | .unknown => .unknown

def Known.both (f : α → β → Outcome γ) : Known α → Known β → Known γ
  | .value left, .value right => .ofOutcome (f left right)
  | .fails, _ | _, .fails => .fails
  | _, _ => .unknown

def Known.bind (known : Known α) (next : α → Known β) : Known β :=
  match known with
  | .value value => next value
  | .fails => .fails
  | .unknown => .unknown

def Known.Describes : Known α → Outcome α → Prop
  | .value value, outcome => outcome = .ok value
  | .fails, outcome => ∃ failure, outcome = .error failure
  | .unknown, _ => True

-- Vectors and columns stand for inputs, so their cells are unknown.
def Expr.constant : Expr s t → Known t.denote
  | .literal value => .value value
  | .vector _ | .column _ => .unknown
  | .broadcastVector value | .broadcast value => value.constant
  | .optional value => value.constant.map some
  | .add _ left right => .both addInt left.constant right.constant
  | .addOptional _ left right => .both (lift₂ addInt) left.constant right.constant
  | .ifThenElse condition yes no =>
    condition.constant.bind fun condition => if condition then yes.constant else no.constant
  | .coalesce left right =>
    left.constant.bind fun
      | some value => .value value
      | none => right.constant
  | .coalesceOptional left right =>
    left.constant.bind fun
      | some value => .value (some value)
      | none => right.constant
  | .and left right =>
    left.constant.bind fun left =>
      if left == some false then .value (some false)
      else right.constant.map (combineTruth false left)
  | .or left right =>
    left.constant.bind fun left =>
      if left == some true then .value (some true)
      else right.constant.map (combineTruth true left)
  | .not value => value.constant.map not3

theorem Known.describes_ofOutcome (outcome : Outcome α) :
    (Known.ofOutcome outcome).Describes outcome := by
  cases outcome with
  | ok _ => rfl
  | error failure => exact ⟨failure, rfl⟩

theorem Known.describes_map (f : α → β) {known : Known α} {outcome : Outcome α}
    (sound : known.Describes outcome) : (known.map f).Describes (f <$> outcome) := by
  cases known with
  | value _ => cases sound; rfl
  | fails => obtain ⟨failure, rfl⟩ := sound; exact ⟨failure, rfl⟩
  | unknown => trivial

theorem Known.describes_bind {known : Known α} {outcome : Outcome α}
    {next : α → Known β} {rest : α → Outcome β}
    (sound : known.Describes outcome) (each : ∀ value, (next value).Describes (rest value)) :
    (known.bind next).Describes (outcome >>= rest) := by
  cases known with
  | value value => cases sound; exact each value
  | fails => obtain ⟨failure, rfl⟩ := sound; exact ⟨failure, rfl⟩
  | unknown => trivial

theorem Known.describes_both (f : α → β → Outcome γ)
    {left : Known α} {right : Known β} {a : Outcome α} {b : Outcome β}
    (leftSound : left.Describes a) (rightSound : right.Describes b) :
    (Known.both f left right).Describes (do f (← a) (← b)) := by
  cases left with
  | value l =>
    cases leftSound
    cases right with
    | value r => cases rightSound; exact Known.describes_ofOutcome (f l r)
    | fails => obtain ⟨failure, rfl⟩ := rightSound; exact ⟨failure, rfl⟩
    | unknown => trivial
  | fails =>
    obtain ⟨failure, rfl⟩ := leftSound
    cases right <;> exact ⟨failure, rfl⟩
  | unknown =>
    cases right with
    | value _ => trivial
    | unknown => trivial
    | fails =>
      obtain ⟨failure, rfl⟩ := rightSound
      cases a with
      | ok _ => exact ⟨failure, rfl⟩
      | error earlier => exact ⟨earlier, rfl⟩

private theorem describes_guarded (decisive : Bool) (left : Option Bool)
    {known : Known (Option Bool)} {right : Outcome (Option Bool)}
    (sound : known.Describes right) :
    (if left == some decisive then Known.value (some decisive)
      else known.map (combineTruth decisive left)).Describes
      (guardedBoolean decisive left fun _ => right) := by
  unfold guardedBoolean
  split
  · rfl
  · exact Known.describes_map (combineTruth decisive left) sound

-- A known value is the value at every position; a known failure always fails.
theorem Expr.constant_sound (e : Expr s t) (position : Position s) :
    e.constant.Describes (e.eval position) := by
  induction e with
  | literal _ => rfl
  | vector _ | column _ => trivial
  | broadcastVector _ ih | broadcast _ ih => exact ih ()
  | optional _ ih => exact Known.describes_map some (ih position)
  | add align _ _ left right =>
    exact Known.describes_both addInt (left _) (right _)
  | addOptional align _ _ left right =>
    exact Known.describes_both (lift₂ addInt) (left _) (right _)
  | ifThenElse _ _ _ condition yes no =>
    refine Known.describes_bind (condition position) fun value => ?_
    cases value
    · exact no position
    · exact yes position
  | coalesce _ _ left right =>
    refine Known.describes_bind (left position) fun value => ?_
    cases value
    · exact right position
    · rfl
  | coalesceOptional _ _ left right =>
    refine Known.describes_bind (left position) fun value => ?_
    cases value
    · exact right position
    · rfl
  | and _ _ left right =>
    exact Known.describes_bind (left position) fun value =>
      describes_guarded false value (right position)
  | or _ _ left right =>
    exact Known.describes_bind (left position) fun value =>
      describes_guarded true value (right position)
  | not _ ih => exact Known.describes_map not3 (ih position)

end Rupam
