import Rupam.Scope

namespace Rupam

-- The session fixes these identities before recording evidence. A scope and
-- its active observations are part of the key even when the stage is shared.
structure EvidenceSite where
  snapshot : Nat
  stage : Nat
  target : Nat
  scope : EvaluationScope
  active : List scope.Member

structure CheckEvidence (_site : EvidenceSite)
    (permitted : Outcome α → Prop) (test : α → Bool) : Prop where
  proves : ∀ value, permitted (.ok value) → test value = true

def guardedCheck (test : α → Bool) (onFailure : Failure) (evaluated : Outcome α) : Outcome α := do
  let value ← evaluated
  if test value then .ok value else .error onFailure

theorem CheckEvidence.eliminate {α : Type} {permitted : Outcome α → Prop} {test : α → Bool}
    (evidence : CheckEvidence site permitted test)
    (result : Outcome α) (allowed : permitted result) (onFailure : Failure) :
    guardedCheck test onFailure result = result := by
  cases result with
  | error failure => rfl
  | ok value =>
    have passes := evidence.proves value allowed
    change (if test value then Except.ok value else Except.error onFailure) =
      (Except.ok value : Outcome α)
    rw [passes] <;> rfl

theorem CheckEvidence.counterexample (site : EvidenceSite) (permitted : Outcome α → Prop)
    (test : α → Bool) (value : α) (allowed : permitted (.ok value)) (fails : test value = false) :
    ¬ CheckEvidence site permitted test := by
  intro evidence
  have contradiction := evidence.proves value allowed
  rw [fails] at contradiction
  cases contradiction

-- Finite validation certifies precisely the successful results it inspected.
def ObservedOutcome (observed : List (Outcome α)) : Outcome α → Prop :=
  fun result => result ∈ observed

def checkObserved (test : α → Bool) (observed : List (Outcome α)) : Bool :=
  observed.all fun outcome => match outcome with
    | .ok value => test value
    | .error _ => true

theorem checkObserved_iff (site : EvidenceSite) (test : α → Bool) (observed : List (Outcome α)) :
    checkObserved test observed = true ↔ CheckEvidence site (ObservedOutcome observed) test := by
  rw [checkObserved, List.all_eq_true]
  constructor
  · intro passed
    exact ⟨fun value seen => passed (.ok value) seen⟩
  · intro evidence result seen
    cases result with
    | ok value => exact evidence.proves value seen
    | error _ => rfl

theorem CheckEvidence.of_complete_observations (site : EvidenceSite) (test : α → Bool)
    (observed : List (Outcome α)) (permitted : Outcome α → Prop)
    (passed : checkObserved test observed = true)
    (complete : ∀ value, permitted (.ok value) → .ok value ∈ observed) :
    CheckEvidence site permitted test :=
  ⟨fun value allowed => ((checkObserved_iff site test observed).mp passed).proves value
    (complete value allowed)⟩

-- Moving evidence requires an explicit semantic preservation fact. Identity
-- alone is insufficient when the computation or its permitted outcomes change.
theorem CheckEvidence.transport {α : Type} {permitted : Outcome α → Prop} {test : α → Bool}
    (old : CheckEvidence oldSite permitted test)
    (newSite : EvidenceSite) (newPermitted : Outcome α → Prop)
    (preserves : ∀ value, newPermitted (.ok value) → permitted (.ok value)) :
    CheckEvidence newSite newPermitted test :=
  ⟨fun value allowed => old.proves value (preserves value allowed)⟩

theorem EvidenceSite.changed_stage (first second : EvidenceSite)
    (changed : first.stage ≠ second.stage) : first ≠ second := by
  intro same
  exact changed (congrArg EvidenceSite.stage same)

end Rupam
