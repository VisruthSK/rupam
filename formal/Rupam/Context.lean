import Rupam.Policy
import Rupam.Scope

namespace Rupam

inductive CollectionKind where
  | vector
  | group
  deriving DecidableEq

def EvaluationScope.kind : EvaluationScope → CollectionKind
  | .vector _ => .vector
  | .group _ => .group

structure OrderWitness (scope : EvaluationScope) where
  rank : scope.Index → Nat
  ordered : scope.positions.Pairwise (fun left right => rank left < rank right)

structure ConsumptionContext where
  scope : EvaluationScope
  policy : PolicyContext := {}
  order : Option (OrderWitness scope) := none

inductive Requirement where
  | collection (kind : CollectionKind)
  | domain (domain : Domain)
  | order
  | missing (policy : PolicyDemand)
  deriving DecidableEq

def Requirement.Holds (context : ConsumptionContext) : Requirement → Prop
  | .collection kind => context.scope.kind = kind
  | .domain expected => context.scope.shape = .column expected
  | .order => context.scope.kind = .vector ∨ context.order.isSome = true
  | .missing demand => (demand.resolve context.policy).toOption.isSome = true

instance (context : ConsumptionContext) (requirement : Requirement) :
    Decidable (requirement.Holds context) := by
  cases requirement <;> unfold Requirement.Holds <;> infer_instance

abbrev Requirement.Evidence (context : ConsumptionContext) (requirement : Requirement) :=
  PLift (requirement.Holds context)

def Requirement.policyValue (demand : PolicyDemand) (context : ConsumptionContext)
    (evidence : (Requirement.missing demand).Evidence context) : MissingPolicy :=
  (demand.resolve context.policy).toOption.get evidence.down

theorem Requirement.policyValue_matches (demand : PolicyDemand) (context : ConsumptionContext)
    (evidence : (Requirement.missing demand).Evidence context) :
    DischargesPolicy context.policy demand (Requirement.policyValue demand context evidence) := by
  cases resolved : demand.resolve context.policy with
  | error failure =>
    have available := evidence.down
    change (demand.resolve context.policy).toOption.isSome = true at available
    rw [resolved] at available
    cases available
  | ok policy =>
    have chosen : (demand.resolve context.policy).toOption = some policy :=
      congrArg Except.toOption resolved
    have same : Requirement.policyValue demand context evidence = policy :=
      Option.get_of_eq_some evidence.down chosen
    rw [same]
    exact PolicyDemand.resolve_sound resolved

def Requirement.discharge (context : ConsumptionContext) (requirement : Requirement) :
    Except Requirement (requirement.Evidence context) :=
  if valid : requirement.Holds context then .ok ⟨valid⟩
  else .error requirement

theorem Requirement.discharge_complete (context : ConsumptionContext) (requirement : Requirement)
    (evidence : requirement.Evidence context) :
    ∃ checked, requirement.discharge context = .ok checked := by
  exact ⟨evidence, by simp [discharge, evidence.down]⟩

-- Each requirement keeps its own evidence, including its lexically fixed policy.
inductive Supplies (context : ConsumptionContext) : List Requirement → Type where
  | nil : Supplies context []
  | cons : requirement.Evidence context → Supplies context rest →
      Supplies context (requirement :: rest)

theorem Supplies.unique (first second : Supplies context requirements) : first = second := by
  induction first with
  | nil =>
    cases second
    rfl
  | cons proof rest sameTail =>
    cases second with
    | cons otherProof otherTail =>
      have sameHead : proof = otherProof := by
        cases proof
        cases otherProof
        rfl
      rw [sameHead, sameTail otherTail]

theorem Supplies.holds_of_mem (supplies : Supplies context requirements)
    (member : requirement ∈ requirements) : requirement.Holds context := by
  induction supplies with
  | nil => exact False.elim (List.not_mem_nil member)
  | cons head tail inTail =>
    cases List.mem_cons.mp member with
    | inl here =>
      cases here
      exact head.down
    | inr later => exact inTail later

def Supplies.fromHolds (context : ConsumptionContext) :
    (requirements : List Requirement) →
      (∀ requirement ∈ requirements, requirement.Holds context) → Supplies context requirements
  | [], _ => .nil
  | head :: tail, available =>
    .cons ⟨available head List.mem_cons_self⟩
      (fromHolds context tail (fun requirement member =>
        available requirement (List.mem_cons_of_mem _ member)))

def Supplies.restrict (supplies : Supplies context available) (requested : List Requirement)
    (covered : requested ⊆ available) : Supplies context requested :=
  fromHolds context requested (fun _ member => supplies.holds_of_mem (covered member))

theorem Supplies.same_requirements (context : ConsumptionContext) (first second : List Requirement)
    (same : ∀ requirement, requirement ∈ first ↔ requirement ∈ second) :
    Nonempty (Supplies context first) ↔ Nonempty (Supplies context second) := by
  constructor
  · intro ⟨state⟩
    exact ⟨state.restrict second (fun {_} member => (same _).mpr member)⟩
  · intro ⟨state⟩
    exact ⟨state.restrict first (fun {_} member => (same _).mp member)⟩

def Supplies.split (left : List Requirement) :
    Supplies context (left ++ right) → Supplies context left × Supplies context right
  | evidence => match left, evidence with
    | [], evidence => (.nil, evidence)
    | _ :: tail, .cons proof rest =>
      let (before, after) := rest.split tail
      (.cons proof before, after)

def Supplies.discharge (context : ConsumptionContext) :
    (requirements : List Requirement) → Except Requirement (Supplies context requirements)
  | [] => .ok .nil
  | head :: rest => do
    let evidence ← head.discharge context
    let tail ← Supplies.discharge context rest
    pure (.cons evidence tail)

theorem Supplies.discharge_complete (evidence : Supplies context requirements) :
    ∃ checked, Supplies.discharge context requirements = .ok checked := by
  induction evidence with
  | nil => exact ⟨.nil, rfl⟩
  | cons proof rest tailComplete =>
    obtain ⟨headEvidence, headAccepted⟩ := Requirement.discharge_complete context _ proof
    obtain ⟨tailEvidence, tailAccepted⟩ := tailComplete
    refine ⟨.cons headEvidence tailEvidence, ?_⟩
    rw [discharge, headAccepted]
    change (do
      let tail ← Supplies.discharge context _
      pure (Supplies.cons headEvidence tail)) = _
    rw [tailAccepted]
    rfl

theorem Supplies.discharge_iff (context : ConsumptionContext) (requirements : List Requirement) :
    (∃ checked, Supplies.discharge context requirements = .ok checked) ↔
      Nonempty (Supplies context requirements) := by
  constructor
  · intro ⟨checked, _⟩
    exact ⟨checked⟩
  · intro ⟨evidence⟩
    exact evidence.discharge_complete

theorem Requirement.policyValue_eq_of_resolve_eq (demand : PolicyDemand)
    (first : (Requirement.missing demand).Evidence left)
    (second : (Requirement.missing demand).Evidence right)
    (same : demand.resolve left.policy = demand.resolve right.policy) :
    Requirement.policyValue demand left first = Requirement.policyValue demand right second := by
  have firstResolved := (Requirement.policyValue_matches demand left first).resolve
  have secondResolved := (Requirement.policyValue_matches demand right second).resolve
  exact Except.ok.inj (firstResolved.symm.trans (same.trans secondResolved))

-- Discharge uses source order for diagnostics, even though satisfaction
-- only depends on which requirements occur.
theorem Supplies.discharge_append (context : ConsumptionContext) (left right : List Requirement) :
    (do
      let supplied ← Supplies.discharge context (left ++ right)
      pure (supplied.split left)) =
    (do
      let before ← Supplies.discharge context left
      let after ← Supplies.discharge context right
      pure (before, after)) := by
  induction left with
  | nil =>
    simp only [List.nil_append, Supplies.discharge]
    cases Supplies.discharge context right <;> rfl
  | cons head tail ih =>
    cases headChecked : head.discharge context with
    | error missing =>
      simp [List.cons_append, Supplies.discharge, headChecked, bind, Except.bind]
    | ok evidence =>
      have extended := congrArg (Except.map (fun (pair : Supplies context tail × Supplies context right) =>
        (Supplies.cons evidence pair.1, pair.2))) ih
      simp only [List.cons_append, Supplies.discharge, headChecked]
      cases combined : Supplies.discharge context (tail ++ right) <;>
        cases before : Supplies.discharge context tail <;>
        cases after : Supplies.discharge context right <;>
        simp [combined, before, after, bind, Except.bind, pure, Except.pure, Except.map,
          Supplies.split] at extended ⊢ <;> exact extended

theorem Supplies.discharge_error_iff (context : ConsumptionContext) (needs : List Requirement)
    (missing : Requirement) :
    Supplies.discharge context needs = .error missing ↔
      ∃ before after, needs = before ++ missing :: after ∧
        Nonempty (Supplies context before) ∧ ¬ missing.Holds context := by
  induction needs with
  | nil => simp [Supplies.discharge]
  | cons head tail ih =>
    by_cases holds : head.Holds context
    · have checked : head.discharge context = .ok ⟨holds⟩ := by simp [Requirement.discharge, holds]
      constructor
      · intro result
        have rejected : Supplies.discharge context tail = .error missing := by
          simp only [Supplies.discharge, checked, bind, Except.bind] at result
          split at result
          · cases result
            assumption
          · cases result
        obtain ⟨before, after, splitNeeds, ⟨beforeSupplies⟩, absent⟩ := ih.mp rejected
        exact ⟨head :: before, after, congrArg (head :: ·) splitNeeds, ⟨.cons ⟨holds⟩ beforeSupplies⟩, absent⟩
      · intro ⟨before, after, splitNeeds, ⟨beforeSupplies⟩, absent⟩
        cases before with
        | nil =>
          have sameHead := (List.cons.inj splitNeeds).1
          exact False.elim (absent (sameHead ▸ holds))
        | cons first rest =>
          obtain ⟨sameHead, splitTail⟩ := List.cons.inj splitNeeds
          subst first
          cases beforeSupplies with
          | cons proof restSupplies =>
            have rejected := ih.mpr ⟨rest, after, splitTail, ⟨restSupplies⟩, absent⟩
            simp [Supplies.discharge, checked, rejected, bind, Except.bind]
    · have rejected : head.discharge context = .error head := by simp [Requirement.discharge, holds]
      constructor
      · intro result
        have sameHead : head = missing := by simpa [Supplies.discharge, rejected, bind, Except.bind] using result
        subst missing
        exact ⟨[], tail, rfl, ⟨.nil⟩, holds⟩
      · intro ⟨before, after, splitNeeds, ⟨beforeSupplies⟩, _⟩
        cases before with
        | nil =>
          have sameHead := (List.cons.inj splitNeeds).1
          subst missing
          simp [Supplies.discharge, rejected, bind, Except.bind]
        | cons first rest =>
          have sameHead := (List.cons.inj splitNeeds).1
          subst first
          exact False.elim (holds (beforeSupplies.holds_of_mem List.mem_cons_self))

-- Two contexts agree on the decisions used by this list. Collection,
-- domain and order requirements are carried by Supplies at each site.
def Requirement.SamePolicies (left right : ConsumptionContext) (needs : List Requirement) : Prop :=
  ∀ demand, .missing demand ∈ needs → demand.resolve left.policy = demand.resolve right.policy

theorem Requirement.SamePolicies.of_subset (same : Requirement.SamePolicies left right available)
    (covered : requested ⊆ available) : Requirement.SamePolicies left right requested :=
  fun demand member => same demand (covered member)

theorem Requirement.samePolicies_of_captured (left right : ConsumptionContext)
    (captured : Requirement.missing .unresolved ∉ needs) :
    Requirement.SamePolicies left right needs := by
  intro demand member
  cases demand with
  | fixed policy => rfl
  | unresolved => exact False.elim (captured member)

theorem Requirement.samePolicies_append (left right : ConsumptionContext)
    (first second : List Requirement) :
    Requirement.SamePolicies left right (first ++ second) ↔
      Requirement.SamePolicies left right first ∧ Requirement.SamePolicies left right second := by
  constructor
  · intro same
    exact ⟨same.of_subset (List.subset_append_left ..), same.of_subset (List.subset_append_right ..)⟩
  · intro ⟨before, after⟩ demand member
    rcases List.mem_append.mp member with inBefore | inAfter
    · exact before demand inBefore
    · exact after demand inAfter

end Rupam
