import Rupam.ContextInference
import Rupam.Substitution

namespace Rupam

-- Interpret the source typing rules directly. The environment provides
-- ordinary values and deferred reads at their current consuming stage.
def ContextElaborates.sourceEval (context : ConsumptionContext)
    (environment : ContextEnvironment Ty.denote context locals) :
    ContextElaborates locals source t needs → Supplies context needs → t.denote Ty.denote context
  | .reference binding _, _ => environment binding
  | .literal _ value, _ => .broadcast (fun _ => .ok value)
  | .vector _ _ cells, _ => cells
  | .sum _ demand, _ => fun evidence input =>
    match evidence with
    | .cons _ (.cons policy .nil) =>
      input.reduce (sumInt (Requirement.policyValue demand context policy))
  | .first _ demand, _ => fun evidence input =>
    match evidence with
    | .cons _ (.cons _ (.cons policy .nil)) =>
      input.reduce (firstWithPolicy (Requirement.policyValue demand context policy))
  | .sumVector _ demand, _ => fun evidence input =>
    match evidence with
    | .cons policy .nil =>
      .broadcast (fun _ => sumInt (Requirement.policyValue demand context policy) input.toList)
  | .lambda body, _ =>
    fun forCall argument => body.sourceEval context (environment.push argument) forCall
  | .apply (functionNeeds := functionNeeds) (argumentNeeds := argumentNeeds) fn argument, available =>
    let (forFunction, rest) := available.split functionNeeds
    let (forArgument, forCall) := rest.split argumentNeeds
    let closure := fn.sourceEval context environment forFunction
    closure forCall (argument.sourceEval context environment forArgument)
  | .add (leftNeeds := leftNeeds) left right numeric, available =>
    let (forLeft, forRight) := available.split leftNeeds
    (left.sourceEval context environment forLeft).zipWith (right.sourceEval context environment forRight)
      numeric.compute
  | .conditional (testNeeds := testNeeds) (yesNeeds := yesNeeds) test yes no common, available =>
    let (forTest, forBranches) := available.split testNeeds
    let (forYes, forNo) := forBranches.split yesNeeds
    (test.sourceEval context environment forTest).ifThenElse
      ((yes.sourceEval context environment forYes).map fun value => .ok (common.leftValue value))
      ((no.sourceEval context environment forNo).map fun value => .ok (common.rightValue value))

theorem ScopedCalculation.map_success_identity (calculation : ScopedCalculation scope α) :
    calculation.map Except.ok = calculation := by
  cases calculation with
  | mk evaluate =>
    unfold ScopedCalculation.map
    apply congrArg (ScopedCalculation.mk (scope := scope) (α := α))
    funext first rest
    change (do
      let values ← evaluate first rest
      ValuesAt.collect (first :: rest) fun row member => .ok (values row member)) =
      evaluate first rest
    cases observed : evaluate first rest with
    | error failure => rfl
    | ok values =>
      have everyRow : ∀ row member, ∃ value,
          (Except.ok (values row member) : Outcome α) = .ok value :=
        fun row member => ⟨values row member, rfl⟩
      obtain ⟨collected, read⟩ := ValuesAt.collect_succeeds _ _ everyRow
      change ValuesAt.collect (first :: rest) (fun row member => .ok (values row member)) = .ok values
      rw [read]
      congr 1
      funext row member
      exact (Except.ok.inj (ValuesAt.collect_at read row member)).symm

theorem ContextElaborates.core_preserves_source (derivation : ContextElaborates locals source t needs)
    (context : ConsumptionContext) (environment : ContextEnvironment Ty.denote context locals)
    (available : Supplies context needs) :
    derivation.core.eval context environment available = derivation.sourceEval context environment available := by
  induction derivation with
  | reference binding found => rfl
  | literal type value => rfl
  | vector type size values => rfl
  | sum kind demand => rfl
  | first kind demand => rfl
  | sumVector size demand => rfl
  | lambda body agrees =>
    funext supplied argument
    exact agrees (environment.push argument) supplied
  | apply fn argument fnAgrees argAgrees =>
    simp only [core, ContextTerm.eval, sourceEval, fnAgrees, argAgrees]
  | add left right numeric leftAgrees rightAgrees =>
    simp only [core, ContextTerm.eval, sourceEval, leftAgrees, rightAgrees]
    rfl
  | @conditional _ _ testNeeds _ _ yesNeeds _ _ _ _ test yes no common testAgrees yesAgrees noAgrees =>
    simp only [core, ContextTerm.eval, sourceEval, testAgrees, yesAgrees, noAgrees]
    let (forTest, forBranches) := available.split testNeeds
    let (forYes, forNo) := forBranches.split yesNeeds
    let flags : ScopedCalculation context.scope Bool := test.sourceEval context environment forTest
    exact congrArg (fun checked => checked.ifThenElse
      ((yes.sourceEval context environment forYes).map fun value => .ok (common.leftValue value))
      ((no.sourceEval context environment forNo).map fun value => .ok (common.rightValue value)))
      (ScopedCalculation.map_success_identity flags)

def ContextElaborates.runSource (derivation : ContextElaborates locals source t needs)
    (context : ConsumptionContext) (environment : ContextEnvironment Ty.denote context locals) :
    Except Requirement (t.denote Ty.denote context) := do
  let available ← Supplies.discharge context needs
  pure (derivation.sourceEval context environment available)

theorem ContextElaborates.run_preserves_source (derivation : ContextElaborates locals source t needs)
    (context : ConsumptionContext) (environment : ContextEnvironment Ty.denote context locals) :
    derivation.core.run context environment = derivation.runSource context environment := by
  simp only [ContextTerm.run, runSource, core_preserves_source]

theorem ContextElaborates.sourceEval_related (derivation : ContextElaborates locals source t needs)
    (left right : ConsumptionContext) (sameScope : left.scope = right.scope)
    (leftEnv : ContextEnvironment Ty.denote left locals)
    (rightEnv : ContextEnvironment Ty.denote right locals)
    (related : ∀ {valueType} (binding : Local locals valueType),
      valueType.Related Ty.denote left right sameScope (leftEnv binding) (rightEnv binding))
    (leftSupply : Supplies left needs) (rightSupply : Supplies right needs)
    (policies : Requirement.SamePolicies left right needs) :
    t.Related Ty.denote left right sameScope
      (derivation.sourceEval left leftEnv leftSupply) (derivation.sourceEval right rightEnv rightSupply) := by
  rw [← derivation.core_preserves_source left leftEnv leftSupply,
    ← derivation.core_preserves_source right rightEnv rightSupply]
  exact derivation.core.eval_related left right sameScope leftEnv rightEnv related leftSupply rightSupply policies

-- At the same consuming environment, a checked helper call agrees with
-- capture-avoiding inlining when the argument needs no immediate supply.
-- This also preserves the failed discharge when the body cannot be supplied.
theorem ContextElaborates.inlining_preserves_source
    (body : ContextElaborates (input :: locals) bodySource output latent)
    (argument : ContextElaborates locals argumentSource input [])
    (context : ConsumptionContext) (environment : ContextEnvironment Ty.denote context locals) :
    (ContextElaborates.apply (.lambda body) argument).runSource context environment =
      (body.core.substitute (Substitution.inline argument.core)).run context environment := by
  rw [← ContextElaborates.run_preserves_source]
  simp only [ContextTerm.run, ContextElaborates.core, ContextTerm.inlining, List.nil_append]

private theorem discharge_then (context : ConsumptionContext) (left right : List Requirement)
    (observe : Supplies context left → Supplies context right → α) :
    (do
      let all ← Supplies.discharge context (left ++ right)
      pure (observe (all.split left).1 (all.split left).2)) =
    (do
      let first ← Supplies.discharge context left
      let second ← Supplies.discharge context right
      pure (observe first second)) := by
  have paired := congrArg (fun result : Except Requirement (Supplies context left × Supplies context right) =>
    result >>= fun pair => pure (observe pair.1 pair.2)) (Supplies.discharge_append context left right)
  simpa only [bind_assoc, pure_bind] using paired

-- The function expression, argument expression and latent requirements can
-- all have nonempty obligations. A deferred argument remains a calculation.
theorem ContextElaborates.run_application
    (fn : ContextElaborates locals function (.function latent input output) functionNeeds)
    (arg : ContextElaborates locals argument input argumentNeeds)
    (context : ConsumptionContext) (environment : ContextEnvironment Ty.denote context locals) :
    (ContextElaborates.apply fn arg).core.run context environment = (do
      let closure ← fn.runSource context environment
      let value ← arg.runSource context environment
      let supplied ← Supplies.discharge context latent
      pure (closure supplied value)) := by
  rw [run_preserves_source]
  simp only [runSource, sourceEval, bind_assoc, pure_bind]
  refine Eq.trans (discharge_then context functionNeeds (argumentNeeds ++ latent)
    (fun supplied rest => fn.sourceEval context environment supplied (rest.split argumentNeeds).2
      (arg.sourceEval context environment (rest.split argumentNeeds).1))) ?_
  apply congrArg (Bind.bind (Supplies.discharge context functionNeeds))
  funext supplied
  exact discharge_then context argumentNeeds latent (fun forArgument forCall =>
    fn.sourceEval context environment supplied forCall (arg.sourceEval context environment forArgument))

theorem ContextElaborates.extraction_preserves_execution
    (body : ContextElaborates (input :: locals) bodySource output latent)
    (argument : ContextElaborates locals argumentSource input argumentNeeds)
    (context : ConsumptionContext) (environment : ContextEnvironment Ty.denote context locals) :
    (ContextElaborates.apply (.lambda body) argument).core.run context environment = (do
      let value ← argument.runSource context environment
      body.runSource context (environment.push value)) := by
  rw [run_application]
  simp only [runSource, Supplies.discharge, pure_bind, bind_assoc, sourceEval]
  rfl

end Rupam
