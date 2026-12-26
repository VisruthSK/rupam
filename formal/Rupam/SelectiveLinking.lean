import Rupam.StageLinking
import Rupam.ContextUse
import Rupam.QualifiedInference

namespace Rupam

variable {context : ConsumptionContext}

private def StageEnvironment.tail (environment : StageEnvironment context (head :: rest)) :
    StageEnvironment context rest :=
  ⟨fun {_} binding => environment.lookup (.next binding)⟩

-- A source argument requires a schema only at a stage that consumes it.
def StageInputs.ReadyFor (stage : Stage) :
    StageInputs context locals → (Nat → Bool) → Prop
  | .nil, _ => True
  | .ordinary _ tail, used => tail.ReadyFor stage (fun slot => used (slot + 1))
  | .deferred closure tail, used =>
    (used 0 = true → closure.Ready stage) ∧ tail.ReadyFor stage (fun slot => used (slot + 1))

def StageInputs.forUses :
    StageInputs context locals → (Nat → Bool) → StageEnvironment context locals →
      StageInputs context locals
  | .nil, _, _ => .nil
  | .ordinary value tail, used, unused =>
    .ordinary value (tail.forUses (fun slot => used (slot + 1)) unused.tail)
  | .deferred closure tail, used, unused =>
    let selected := tail.forUses (fun slot => used (slot + 1)) unused.tail
    if used 0 then .deferred closure selected
    else .ordinary (unused.lookup .first) selected

theorem StageInputs.forUses_ready_iff (arguments : StageInputs context locals) (stage : Stage)
    (used : Nat → Bool) (unused : StageEnvironment context locals) :
    (arguments.forUses used unused).Ready stage ↔ arguments.ReadyFor stage used := by
  induction arguments generalizing used with
  | nil => rfl
  | ordinary _ tail available =>
    exact available (fun slot => used (slot + 1)) unused.tail
  | deferred closure tail available =>
    cases kept : used 0 <;> simp [forUses, Ready, ReadyFor, kept, available]

theorem StageInputs.forUses_bindings_agree (arguments : StageInputs context locals)
    (stage : Stage) (aligned : context.scope.shape = .column stage.domain)
    (used : Nat → Bool) (first second : StageEnvironment context locals)
    (firstReady : (arguments.forUses used first).Ready stage)
    (secondReady : (arguments.forUses used second).Ready stage)
    (binding : Local locals type) (live : used binding.index = true) :
    ((arguments.forUses used first).direct stage aligned firstReady).lookup binding =
      ((arguments.forUses used second).direct stage aligned secondReady).lookup binding := by
  induction arguments generalizing used with
  | nil => nomatch binding
  | ordinary value tail inherits =>
    cases binding with
    | first => rfl
    | next binding =>
      exact inherits _ first.tail second.tail firstReady secondReady binding live
  | deferred closure tail inherits =>
    cases kept : used 0 with
    | false =>
      cases binding with
      | first =>
        change used 0 = true at live
        rw [kept] at live
        cases live
      | next binding =>
        simp only [forUses, kept, Bool.false_eq_true, ite_false, Ready] at firstReady secondReady ⊢
        exact inherits _ first.tail second.tail firstReady secondReady binding live
    | true =>
      cases binding with
      | first =>
        simp only [forUses, kept, ite_true]
        rfl
      | next binding =>
        simp only [forUses, kept, ite_true, Ready] at firstReady secondReady ⊢
        exact inherits _ first.tail second.tail firstReady.2 secondReady.2 binding live

theorem ContextElaborates.link_uses_preserves_source (derivation : ContextElaborates locals source result needs)
    (arguments : StageInputs context locals) (stage : Stage)
    (aligned : context.scope.shape = .column stage.domain)
    (first second : StageEnvironment context locals)
    (ready : arguments.ReadyFor stage derivation.core.uses) :
    let used := derivation.core.uses
    let linked := arguments.forUses used first
    let direct := arguments.forUses used second
    let checked := (arguments.forUses_ready_iff stage used second).mpr ready
    derivation.core.linkedRun linked stage aligned =
      .ok (derivation.runSource context (direct.direct stage aligned checked).lookup) := by
  let used := derivation.core.uses
  have firstReady := (arguments.forUses_ready_iff stage used first).mpr ready
  have secondReady := (arguments.forUses_ready_iff stage used second).mpr ready
  change derivation.core.linkedRun (arguments.forUses used first) stage aligned =
    .ok (derivation.runSource context ((arguments.forUses used second).direct stage aligned secondReady).lookup)
  rw [derivation.core.eliminate_deferred_lookup (arguments.forUses used first) stage aligned firstReady,
    ← derivation.run_preserves_source]
  unfold ContextTerm.run
  congr 1
  congr 1
  funext available
  apply congrArg (fun value => (pure value : Except Requirement (result.denote Ty.denote context)))
  apply derivation.core.eval_agrees_on_used
  intro type binding live
  exact arguments.forUses_bindings_agree stage aligned used first second firstReady secondReady binding live

theorem ContextElaborates.linked_qualified_lifting {input output : Ty}
    (derivation : ContextElaborates locals source (.calculation input) needs)
    (arguments : StageInputs context locals) (stage : Stage)
    (aligned : context.scope.shape = .column stage.domain)
    (first second : StageEnvironment context locals)
    (ready : arguments.ReadyFor stage derivation.core.uses)
    (function : input.denote → Outcome output.denote)
    (demand : List context.scope.Member) :
    let used := derivation.core.uses
    let linked := arguments.forUses used first
    let direct := arguments.forUses used second
    let checked := (arguments.forUses_ready_iff stage used second).mpr ready
    (derivation.core.linkedRun linked stage aligned).map (fun argument =>
      argument.map (fun calculation =>
        QualifiedApplies.calculation.run context function calculation .nil demand)) =
      .ok ((derivation.runSource context (direct.direct stage aligned checked).lookup).map
        (fun calculation => ValuesAt.toList <$> (calculation.map function).run demand)) := by
  simp only [derivation.link_uses_preserves_source arguments stage aligned first second ready]
  rfl

-- A checked extracted call and its inlined Core body can share the same
-- stage-relative reads. The readiness premise checks only the slots the
-- extracted call uses.
theorem ContextElaborates.link_uses_preserves_inlining
    (body : ContextElaborates (input :: locals) bodySource output latent)
    (argument : ContextElaborates locals argumentSource input [])
    (arguments : StageInputs context locals) (stage : Stage)
    (aligned : context.scope.shape = .column stage.domain)
    (unused : StageEnvironment context locals)
    (ready : arguments.ReadyFor stage (ContextElaborates.apply (.lambda body) argument).core.uses) :
    let call := ContextElaborates.apply (.lambda body) argument
    let used := call.core.uses
    let usedInputs := arguments.forUses used unused
    let checked := (arguments.forUses_ready_iff stage used unused).mpr ready
    call.core.linkedRun usedInputs stage aligned =
      .ok ((body.core.substitute (Substitution.inline argument.core)).run context
        (usedInputs.direct stage aligned checked).lookup) := by
  dsimp only
  rw [(ContextElaborates.apply (.lambda body) argument).link_uses_preserves_source
    arguments stage aligned unused unused ready, ContextElaborates.inlining_preserves_source]

-- Selective linking succeeds exactly at the schemas used by the source.
-- The direct interpretation may fill dead slots differently from the linker.
theorem ContextInferred.linked_iff (checked : ContextInferred locals source)
    (arguments : StageInputs context locals) (stage : Stage)
    (aligned : context.scope.shape = .column stage.domain)
    (linked direct : StageEnvironment context locals)
    (plan : Except Requirement (checked.type.denote Ty.denote context)) :
    let used := checked.derivation.core.uses
    checked.derivation.core.linkedRun (arguments.forUses used linked) stage aligned = .ok plan ↔
      ∃ ready : arguments.ReadyFor stage used,
        let valid := (arguments.forUses_ready_iff stage used direct).mpr ready
        checked.derivation.runSource context
          ((arguments.forUses used direct).direct stage aligned valid).lookup = plan := by
  intro used
  constructor
  · intro observed
    have ready : arguments.ReadyFor stage used := by
      apply (arguments.forUses_ready_iff stage used linked).mp
      apply ((arguments.forUses used linked).link_succeeds_iff stage aligned).mp
      unfold ContextTerm.linkedRun at observed
      cases result : (arguments.forUses used linked).link stage aligned with
      | error failure => rw [result] at observed; cases observed
      | ok env => exact ⟨env, rfl⟩
    exact ⟨ready, Except.ok.inj ((checked.derivation.link_uses_preserves_source
      arguments stage aligned linked direct ready).symm.trans observed)⟩
  · rintro ⟨ready, same⟩
    exact (checked.derivation.link_uses_preserves_source arguments stage aligned linked direct ready).trans
      (congrArg Except.ok same)

theorem ContextInferred.linked_missing_iff (checked : ContextInferred locals source)
    (arguments : StageInputs context locals) (stage : Stage)
    (aligned : context.scope.shape = .column stage.domain)
    (unused : StageEnvironment context locals) (missing : Requirement) :
    let used := checked.derivation.core.uses
    checked.derivation.core.linkedRun (arguments.forUses used unused) stage aligned =
      .ok (.error missing) ↔
      arguments.ReadyFor stage used ∧
        ∃ before after, checked.needs = before ++ missing :: after ∧
          Nonempty (Supplies context before) ∧ ¬ missing.Holds context := by
  dsimp only
  refine Iff.trans (checked.linked_iff arguments stage aligned unused unused _) ?_
  simp only [← ContextElaborates.run_preserves_source, ContextTerm.run_error_iff, exists_prop]

theorem ContextInferred.linked_value_iff (checked : ContextInferred locals source)
    (arguments : StageInputs context locals) (stage : Stage)
    (aligned : context.scope.shape = .column stage.domain)
    (linked direct : StageEnvironment context locals)
    (value : checked.type.denote Ty.denote context) :
    let used := checked.derivation.core.uses
    checked.derivation.core.linkedRun (arguments.forUses used linked) stage aligned =
      .ok (.ok value) ↔
      ∃ (ready : arguments.ReadyFor stage used) (supply : Supplies context checked.needs),
        let valid := (arguments.forUses_ready_iff stage used direct).mpr ready
        checked.derivation.sourceEval context
          ((arguments.forUses used direct).direct stage aligned valid).lookup supply = value := by
  dsimp only
  refine Iff.trans (checked.linked_iff arguments stage aligned linked direct _) ?_
  apply exists_congr
  intro ready
  unfold ContextElaborates.runSource
  cases result : Supplies.discharge context checked.needs with
  | error failure =>
    constructor
    · intro impossible; cases impossible
    · rintro ⟨supply, _⟩
      obtain ⟨_, ok⟩ := supply.discharge_complete
      rw [result] at ok
      cases ok
  | ok supply =>
    constructor
    · intro observed
      exact ⟨supply, Except.ok.inj observed⟩
    · rintro ⟨other, same⟩
      rw [other.unique supply] at same
      exact congrArg Except.ok same

-- Compare a linked helper call with interpreting its argument and body
-- separately at the consuming stage. No readiness or discharge assumption
-- is needed, and the argument may itself have contextual requirements.
theorem ContextElaborates.linked_extraction_iff
    (body : ContextElaborates (input :: locals) bodySource output latent)
    (argument : ContextElaborates locals argumentSource input argumentNeeds)
    (arguments : StageInputs context locals) (stage : Stage)
    (aligned : context.scope.shape = .column stage.domain)
    (linked direct : StageEnvironment context locals)
    (plan : Except Requirement (output.denote Ty.denote context)) :
    let call := ContextElaborates.apply (.lambda body) argument
    let used := call.core.uses
    call.core.linkedRun (arguments.forUses used linked) stage aligned = .ok plan ↔
      ∃ ready : arguments.ReadyFor stage used,
        let valid := (arguments.forUses_ready_iff stage used direct).mpr ready
        let env := (arguments.forUses used direct).direct stage aligned valid
        (do
          let value ← argument.runSource context env.lookup
          body.runSource context (ContextEnvironment.push value env.lookup)) = plan := by
  intro call used
  let checked : ContextInferred locals _ := ⟨output, _, call⟩
  refine Iff.trans (checked.linked_iff arguments stage aligned linked direct plan) ?_
  apply exists_congr
  intro ready
  let valid := (arguments.forUses_ready_iff stage used direct).mpr ready
  let env := (arguments.forUses used direct).direct stage aligned valid
  exact iff_of_eq (congrArg (· = plan) ((call.run_preserves_source context env.lookup).symm.trans
    (body.extraction_preserves_execution argument context env.lookup)))

theorem ContextInferred.linked_schema_failure_iff (checked : ContextInferred locals source)
    (arguments : StageInputs context locals) (stage : Stage)
    (aligned : context.scope.shape = .column stage.domain)
    (unused : StageEnvironment context locals) :
    let used := checked.derivation.core.uses
    (∃ failure, checked.derivation.core.linkedRun (arguments.forUses used unused) stage aligned =
      .error failure) ↔ ¬ arguments.ReadyFor stage used := by
  intro used
  rw [← arguments.forUses_ready_iff stage used unused,
      ← (arguments.forUses used unused).link_succeeds_iff stage aligned]
  unfold ContextTerm.linkedRun
  cases (arguments.forUses used unused).link stage aligned <;>
    simp [Bind.bind, Except.bind, Pure.pure, Except.pure]

end Rupam
