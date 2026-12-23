import Rupam.Context
import Rupam.Pointwise
import Rupam.Application

namespace Rupam

inductive ContextType (atom : Type) where
  | calculation (result : atom)
  | vectorValue (size : Nat) (element : atom)
  | function (latent : List Requirement) (input output : ContextType atom)
  deriving DecidableEq

def ContextType.denote (payload : atom → Type) (context : ConsumptionContext) :
    ContextType atom → Type
  | .calculation result => ScopedCalculation context.scope (payload result)
  | .vectorValue size element => Vector (payload element) size
  | .function latent input output =>
    Supplies context latent → input.denote payload context → output.denote payload context

inductive Local : List (ContextType atom) → ContextType atom → Type where
  | first : Local (t :: rest) t
  | next : Local rest t → Local (other :: rest) t

abbrev ContextEnvironment (payload : atom → Type) (context : ConsumptionContext)
    (locals : List (ContextType atom)) :=
  ∀ {t}, Local locals t → t.denote payload context

def ContextEnvironment.push (value : input.denote payload context)
    (environment : ContextEnvironment payload context locals) :
    ContextEnvironment payload context (input :: locals)
  | _, .first => value
  | _, .next binding => environment binding

-- A lambda has no immediate requirements. Its body needs its latent
-- requirements when called, even if the function has been passed as a value.
inductive ContextTerm (payload : atom → Type) :
    List (ContextType atom) → ContextType atom → List Requirement → Type where
  | variable : Local locals t → ContextTerm payload locals t []
  | scalar : payload result → ContextTerm payload locals (.calculation result) []
  | vector : Vector (payload element) size → ContextTerm payload locals (.vectorValue size element) []
  | pointwise : (payload input → Outcome (payload output)) →
      ContextTerm payload locals (.function [] (.calculation input) (.calculation output)) []
  | reducer (kind : CollectionKind) (policy : PolicyDemand) :
      (MissingPolicy → List (payload input) → Outcome (payload output)) →
      ContextTerm payload locals
        (.function [.collection kind, .missing policy] (.calculation input) (.calculation output)) []
  | vectorReducer (policy : PolicyDemand) :
      (MissingPolicy → List (payload input) → Outcome (payload output)) →
      ContextTerm payload locals
        (.function [.missing policy] (.vectorValue size input) (.calculation output)) []
  | orderedReducer (kind : CollectionKind) (policy : PolicyDemand) :
      (MissingPolicy → List (payload input) → Outcome (payload output)) →
      ContextTerm payload locals
        (.function [.collection kind, .order, .missing policy] (.calculation input) (.calculation output)) []
  | mapResult : (payload input → Outcome (payload output)) →
      ContextTerm payload locals (.calculation input) needs →
      ContextTerm payload locals (.calculation output) needs
  | combine : (payload left → payload right → Outcome (payload result)) →
      ContextTerm payload locals (.calculation left) leftNeeds →
      ContextTerm payload locals (.calculation right) rightNeeds →
      ContextTerm payload locals (.calculation result) (leftNeeds ++ rightNeeds)
  | conditional : (payload predicate → Bool) →
      ContextTerm payload locals (.calculation predicate) conditionNeeds →
      ContextTerm payload locals (.calculation result) yesNeeds →
      ContextTerm payload locals (.calculation result) noNeeds →
      ContextTerm payload locals (.calculation result) (conditionNeeds ++ (yesNeeds ++ noNeeds))
  | lambda : ContextTerm payload (input :: locals) output latent →
      ContextTerm payload locals (.function latent input output) []
  | apply : ContextTerm payload locals (.function latent input output) functionNeeds →
      ContextTerm payload locals input argumentNeeds →
      ContextTerm payload locals output (functionNeeds ++ (argumentNeeds ++ latent))

def ContextTerm.eval (context : ConsumptionContext)
    (environment : ContextEnvironment payload context locals) :
    ContextTerm payload locals t needs → Supplies context needs → t.denote payload context
  | .variable binding, _ => environment binding
  | .scalar value, _ => .broadcast (fun _ => .ok value)
  | .vector values, _ => values
  | .pointwise operation, _ => fun _ input => input.map operation
  | .reducer _ demand operation, _ => fun evidence input =>
    match evidence with
    | .cons _ (.cons policy .nil) =>
      input.reduce (operation (Requirement.policyValue demand context policy))
  | .vectorReducer demand operation, _ => fun evidence input =>
    match evidence with
    | .cons policy .nil =>
      .broadcast (fun _ => operation (Requirement.policyValue demand context policy) input.toList)
  | .orderedReducer _ demand operation, _ => fun evidence input =>
    match evidence with
    | .cons _ (.cons _ (.cons policy .nil)) =>
      input.reduce (operation (Requirement.policyValue demand context policy))
  | .mapResult operation input, supplies =>
    (input.eval context environment supplies).map operation
  | .combine (leftNeeds := leftNeeds) operation left right, supplies =>
    let (forLeft, forRight) := supplies.split leftNeeds
    (left.eval context environment forLeft).zipWith (right.eval context environment forRight) operation
  | .conditional (conditionNeeds := conditionNeeds) (yesNeeds := yesNeeds) test condition yes no, supplies =>
    let (forCondition, forBranches) := supplies.split conditionNeeds
    let (forYes, forNo) := forBranches.split yesNeeds
    ((condition.eval context environment forCondition).map (fun flag => .ok (test flag))).ifThenElse
      (yes.eval context environment forYes) (no.eval context environment forNo)
  | .lambda body, _ =>
    fun latent argument => body.eval context (environment.push argument) latent
  | .apply (functionNeeds := functionNeeds) (argumentNeeds := argumentNeeds) fn argument, supplies =>
    let (forFunction, rest) := supplies.split functionNeeds
    let (forArgument, forCall) := rest.split argumentNeeds
    (fn.eval context environment forFunction) forCall (argument.eval context environment forArgument)

def ContextTerm.run (term : ContextTerm payload locals t needs) (context : ConsumptionContext)
    (environment : ContextEnvironment payload context locals) :
    Except Requirement (t.denote payload context) := do
  let supplies ← Supplies.discharge context needs
  pure (term.eval context environment supplies)

theorem ContextTerm.run_checks_requirements (term : ContextTerm payload locals t needs)
    (context : ConsumptionContext) (environment : ContextEnvironment payload context locals) :
    (∃ result, term.run context environment = .ok result) ↔ Nonempty (Supplies context needs) := by
  constructor
  · intro ⟨result, evaluated⟩
    unfold ContextTerm.run at evaluated
    cases checked : Supplies.discharge context needs with
    | error requirement =>
      rw [checked] at evaluated
      cases evaluated
    | ok supplies => exact ⟨supplies⟩
  · intro ⟨evidence⟩
    obtain ⟨checked, accepted⟩ := evidence.discharge_complete
    refine ⟨term.eval context environment checked, ?_⟩
    unfold ContextTerm.run
    rw [accepted]
    rfl

theorem ContextTerm.evidence_coherence (term : ContextTerm payload locals t needs)
    (context : ConsumptionContext) (environment : ContextEnvironment payload context locals)
    (first second : Supplies context needs) :
    term.eval context environment first = term.eval context environment second := by
  rw [first.unique second]

theorem ContextTerm.apply_lambda (context : ConsumptionContext)
    (environment : ContextEnvironment payload context locals)
    (body : ContextTerm payload (input :: locals) output latent)
    (argument : ContextTerm payload locals input argumentNeeds)
    (supplies : Supplies context (argumentNeeds ++ latent)) :
    (ContextTerm.apply (.lambda body) argument).eval context environment supplies =
      let (forArgument, forCall) := supplies.split argumentNeeds
      body.eval context (environment.push (argument.eval context environment forArgument)) forCall :=
  rfl

-- The checked body of `fn(f) (fn(x) f(x))`.
def ContextTerm.forward (latent : List Requirement) (input output : ContextType atom) :
    ContextTerm payload locals
      (.function [] (.function latent input output) (.function latent input output)) [] :=
  .lambda (.lambda (.apply (.variable (.next .first)) (.variable .first)))

theorem ContextTerm.forward_preserves_call (context : ConsumptionContext)
    (environment : ContextEnvironment payload context locals)
    (function : (ContextType.function latent input output).denote payload context)
    (argument : input.denote payload context) (supplies : Supplies context latent) :
    ((ContextTerm.forward latent input output).eval context environment .nil .nil function)
      supplies argument = function supplies argument :=
  rfl

theorem ContextTerm.forward_lifted_call (context : ConsumptionContext)
    (environment : ContextEnvironment Ty.denote context locals)
    (function : (ContextType.function latent (.calculation input) output).denote Ty.denote context)
    (supplies : Supplies context latent)
    (call : CheckedCall actuals parameters context.scope.shape)
    (body : ScalarBody parameters input) (values : ArgumentValues actuals) :
    ((ContextTerm.forward latent (.calculation input) output).eval context environment .nil .nil function)
      supplies (call.asCalculation body values) =
      function supplies (ScopedCalculation.pointwise (fun position =>
        body.eval (fun param => .ok (call.passing.valuesAt call.alignment values position param)))) := by
  change function supplies (call.asCalculation body values) = _
  exact congrArg (function supplies) (call.asCalculation_eq body values)

theorem ContextTerm.forwarded_application
    (fn : ContextTerm payload locals (.function latent input output) [])
    (argument : ContextTerm payload locals input argumentNeeds)
    (context : ConsumptionContext) (environment : ContextEnvironment payload context locals)
    (supplies : Supplies context (argumentNeeds ++ latent)) :
    (ContextTerm.apply (.apply (.forward latent input output) fn) argument).eval
      context environment supplies =
    (ContextTerm.apply fn argument).eval context environment supplies :=
  rfl

-- A forwarded reducer sees the argument's original scope, even when a
-- surrounding conditional demands only a proper subset of its rows.
theorem ContextTerm.forwarded_reducer_scope {atom : Type} {payload : atom → Type}
    {input output : atom} {locals : List (ContextType atom)}
    {needs : List Requirement} (kind : CollectionKind) (demand : PolicyDemand)
    (operation : MissingPolicy → List (payload input) → Outcome (payload output))
    (argument : ContextTerm payload locals (.calculation input) needs)
    (context : ConsumptionContext) (environment : ContextEnvironment payload context locals)
    (supplies : Supplies context (needs ++ [Requirement.collection kind, Requirement.missing demand])) :
    let reducer := ContextTerm.reducer (payload := payload) (locals := locals) kind demand operation
    let call := ContextTerm.apply (.apply (.forward _ _ _) reducer) argument
    let source := argument.eval context environment (supplies.split needs).1
    ∃ policy, DischargesPolicy context.policy demand policy ∧
      call.eval context environment supplies = source.reduce (operation policy) := by
  dsimp only
  rw [forwarded_application]
  simp only [ContextTerm.eval, Supplies.split]
  generalize supplies.split needs = evidence
  obtain ⟨argumentSupply, latent⟩ := evidence
  cases latent with | cons collection rest =>
  cases rest with | cons policy tail =>
  cases tail
  dsimp only
  exact ⟨_, Requirement.policyValue_matches demand context policy, rfl⟩

theorem ContextTerm.forwarded_reducer_failure_iff {atom : Type} {payload : atom → Type}
    {input output : atom} {locals : List (ContextType atom)}
    {needs : List Requirement} (kind : CollectionKind) (demand : PolicyDemand)
    (operation : MissingPolicy → List (payload input) → Outcome (payload output))
    (argument : ContextTerm payload locals (.calculation input) needs)
    (context : ConsumptionContext) (environment : ContextEnvironment payload context locals)
    (supplies : Supplies context (needs ++ [Requirement.collection kind, Requirement.missing demand]))
    (rows : List context.scope.Member) (failure : Failure) :
    let reducer := ContextTerm.reducer (payload := payload) (locals := locals) kind demand operation
    let call := ContextTerm.apply (.apply (.forward _ _ _) reducer) argument
    let source := argument.eval context environment (supplies.split needs).1
    (call.eval context environment supplies).run rows = .error failure ↔
      rows ≠ [] ∧ (source.run context.scope.members = .error failure ∨
        ∃ values policy, source.run context.scope.members = .ok values ∧
          DischargesPolicy context.policy demand policy ∧
          operation policy values.toList = .error failure) := by
  dsimp only
  obtain ⟨policy, chosen, evaluated⟩ :=
    forwarded_reducer_scope kind demand operation argument context environment supplies
  erw [evaluated, ScopedCalculation.reduce_failure_iff]
  constructor
  · rintro ⟨active, failed | ⟨values, read, failed⟩⟩
    · exact ⟨active, .inl failed⟩
    · exact ⟨active, .inr ⟨values, _, read, chosen, failed⟩⟩
  · rintro ⟨active, failed | ⟨values, other, read, resolved, failed⟩⟩
    · exact ⟨active, .inl failed⟩
    · exact ⟨active, .inr ⟨values, read, by rw [chosen.unique resolved]; exact failed⟩⟩

theorem ContextTerm.vector_reducer_reads_its_argument {atom : Type} {payload : atom → Type}
    {input output : atom} {locals : List (ContextType atom)} (demand : PolicyDemand)
    (operation : MissingPolicy → List (payload input) → Outcome (payload output))
    (context : ConsumptionContext) (environment : ContextEnvironment payload context locals)
    (policy : (Requirement.missing demand).Evidence context) (values : Vector (payload input) size)
    (first : context.scope.Member) (rest : List context.scope.Member) :
    (((ContextTerm.vectorReducer (size := size) demand operation).eval context environment .nil)
      (.cons policy .nil) values).run (first :: rest) = (do
        let result ← operation (Requirement.policyValue demand context policy) values.toList
        pure fun _ _ => result) := rfl

theorem ContextTerm.run_error_iff (term : ContextTerm payload locals t needs)
    (context : ConsumptionContext) (environment : ContextEnvironment payload context locals)
    (missing : Requirement) :
    term.run context environment = .error missing ↔
      ∃ before after, needs = before ++ missing :: after ∧
        Nonempty (Supplies context before) ∧ ¬ missing.Holds context := by
  rw [← Supplies.discharge_error_iff]
  unfold ContextTerm.run
  cases Supplies.discharge context needs <;> simp [bind, Except.bind, pure, Except.pure]

-- Related function values preserve the relation when called with related
-- arguments and matching resolutions of their latent policies. Calculations
-- agree as scoped computations, which includes failures at every active mask.
def ContextType.Related (payload : atom → Type) (left right : ConsumptionContext)
    (sameScope : left.scope = right.scope) :
    (t : ContextType atom) → t.denote payload left → t.denote payload right → Prop
  | .calculation result, l, r =>
    cast (congrArg (fun scope => ScopedCalculation scope (payload result)) sameScope) l = r
  | .vectorValue _ _, l, r => l = r
  | .function latent input output, l, r =>
    ∀ (leftSupply : Supplies left latent) (rightSupply : Supplies right latent),
      Requirement.SamePolicies left right latent →
      ∀ (a : input.denote payload left) (b : input.denote payload right),
        input.Related payload left right sameScope a b →
        output.Related payload left right sameScope (l leftSupply a) (r rightSupply b)

theorem ContextTerm.eval_related (term : ContextTerm payload locals t needs)
    (left right : ConsumptionContext) (sameScope : left.scope = right.scope)
    (leftEnv : ContextEnvironment payload left locals)
    (rightEnv : ContextEnvironment payload right locals)
    (related : ∀ {valueType} (binding : Local locals valueType),
      valueType.Related payload left right sameScope (leftEnv binding) (rightEnv binding))
    (leftSupply : Supplies left needs) (rightSupply : Supplies right needs)
    (policies : Requirement.SamePolicies left right needs) :
    t.Related payload left right sameScope
      (term.eval left leftEnv leftSupply) (term.eval right rightEnv rightSupply) := by
  cases left with
  | mk scope policy order =>
    cases right with
    | mk scope' policy' order' =>
      dsimp only at sameScope
      cases sameScope
      induction term with
      | «variable» binding => exact related binding
      | scalar value => rfl
      | vector values => rfl
      | pointwise operation =>
        intro _ _ _ a b same
        change a = b at same
        cases same
        rfl
      | reducer kind demand operation =>
        intro l r agree a b same
        change a = b at same
        cases same
        cases l with
        | cons _ l =>
          cases l with
          | cons lp l =>
            cases l
            cases r with
            | cons _ r =>
              cases r with
              | cons rp r =>
                cases r
                have chosen := Requirement.policyValue_eq_of_resolve_eq demand lp rp (agree demand (by simp))
                change a.reduce (operation (Requirement.policyValue demand _ lp)) =
                  a.reduce (operation (Requirement.policyValue demand _ rp))
                rw [chosen]
      | vectorReducer demand operation =>
        intro l r agree a b same
        change a = b at same
        cases same
        cases l with
        | cons lp l =>
          cases l
          cases r with
          | cons rp r =>
            cases r
            have chosen := Requirement.policyValue_eq_of_resolve_eq demand lp rp (agree demand (by simp))
            change ScopedCalculation.broadcast (fun _ => operation (Requirement.policyValue demand _ lp) a.toList) =
              ScopedCalculation.broadcast (fun _ => operation (Requirement.policyValue demand _ rp) a.toList)
            rw [chosen]
      | orderedReducer kind demand operation =>
        intro l r agree a b same
        change a = b at same
        cases same
        cases l with
        | cons _ l =>
          cases l with
          | cons _ l =>
            cases l with
            | cons lp l =>
              cases l
              cases r with
              | cons _ r =>
                cases r with
                | cons _ r =>
                  cases r with
                  | cons rp r =>
                    cases r
                    have chosen := Requirement.policyValue_eq_of_resolve_eq demand lp rp (agree demand (by simp))
                    change a.reduce (operation (Requirement.policyValue demand _ lp)) =
                      a.reduce (operation (Requirement.policyValue demand _ rp))
                    rw [chosen]
      | mapResult operation input ih =>
        have same := ih leftEnv leftSupply rightEnv rightSupply policies related
        simp only [ContextType.Related] at same
        change input.eval _ leftEnv leftSupply = input.eval _ rightEnv rightSupply at same
        simp only [ContextType.Related, ContextTerm.eval, cast_eq, same]
      | @combine _ _ _ _ ln rn operation l r leftIH rightIH =>
        have ⟨lp, rp⟩ := (Requirement.samePolicies_append _ _ ln rn).mp policies
        have sameLeft := leftIH leftEnv (leftSupply.split ln).1 rightEnv (rightSupply.split ln).1 lp related
        have sameRight := rightIH leftEnv (leftSupply.split ln).2 rightEnv (rightSupply.split ln).2 rp related
        change l.eval _ leftEnv (leftSupply.split ln).1 = l.eval _ rightEnv (rightSupply.split ln).1 at sameLeft
        change r.eval _ leftEnv (leftSupply.split ln).2 = r.eval _ rightEnv (rightSupply.split ln).2 at sameRight
        simp [ContextType.Related, ContextTerm.eval, sameLeft, sameRight]
      | @conditional _ _ cn _ yn nn test condition yes no conditionIH yesIH noIH =>
        have ⟨cp, rest⟩ := (Requirement.samePolicies_append _ _ cn (yn ++ nn)).mp policies
        have ⟨yp, np⟩ := (Requirement.samePolicies_append _ _ yn nn).mp rest
        have sameCondition := conditionIH leftEnv (leftSupply.split cn).1 rightEnv
          (rightSupply.split cn).1 cp related
        have sameYes := yesIH leftEnv ((leftSupply.split cn).2.split yn).1 rightEnv
          ((rightSupply.split cn).2.split yn).1 yp related
        have sameNo := noIH leftEnv ((leftSupply.split cn).2.split yn).2 rightEnv
          ((rightSupply.split cn).2.split yn).2 np related
        change condition.eval _ leftEnv (leftSupply.split cn).1 =
          condition.eval _ rightEnv (rightSupply.split cn).1 at sameCondition
        change yes.eval _ leftEnv ((leftSupply.split cn).2.split yn).1 =
          yes.eval _ rightEnv ((rightSupply.split cn).2.split yn).1 at sameYes
        change no.eval _ leftEnv ((leftSupply.split cn).2.split yn).2 =
          no.eval _ rightEnv ((rightSupply.split cn).2.split yn).2 at sameNo
        simp [ContextType.Related, ContextTerm.eval, sameCondition, sameYes, sameNo]
      | lambda body ih =>
        intro l r agree a b same
        apply ih (leftEnv.push a) l (rightEnv.push b) r agree
        intro valueType binding
        cases binding with
        | first => exact same
        | next binding => exact related binding
      | @apply _ latent _ _ fnNeeds argNeeds fn arg fnIH argIH =>
        have ⟨fp, rest⟩ := (Requirement.samePolicies_append _ _ fnNeeds (argNeeds ++ latent)).mp policies
        have ⟨ap, callPolicies⟩ := (Requirement.samePolicies_append _ _ argNeeds latent).mp rest
        have sameFunction := fnIH leftEnv (leftSupply.split fnNeeds).1 rightEnv
          (rightSupply.split fnNeeds).1 fp related
        have sameArgument := argIH leftEnv ((leftSupply.split fnNeeds).2.split argNeeds).1 rightEnv
          ((rightSupply.split fnNeeds).2.split argNeeds).1 ap related
        exact sameFunction ((leftSupply.split fnNeeds).2.split argNeeds).2
          ((rightSupply.split fnNeeds).2.split argNeeds).2 callPolicies _ _ sameArgument

theorem ContextTerm.run_related {payload : atom → Type} {locals : List (ContextType atom)}
    {t : ContextType atom} {needs : List Requirement} (term : ContextTerm payload locals t needs)
    (left right : ConsumptionContext) (sameScope : left.scope = right.scope)
    (leftEnv : ContextEnvironment payload left locals)
    (rightEnv : ContextEnvironment payload right locals)
    (related : ∀ {valueType} (binding : Local locals valueType),
      valueType.Related payload left right sameScope (leftEnv binding) (rightEnv binding))
    (available : ∀ requirement ∈ needs, requirement.Holds left ↔ requirement.Holds right)
    (policies : Requirement.SamePolicies left right needs) :
    match term.run left leftEnv, term.run right rightEnv with
    | .ok a, .ok b => t.Related payload left right sameScope a b
    | .error a, .error b => a = b
    | _, _ => False := by
  unfold ContextTerm.run
  cases checked : Supplies.discharge left needs with
  | ok leftSupply =>
    let supplied := Supplies.fromHolds right needs
      (fun requirement member => (available requirement member).mp (leftSupply.holds_of_mem member))
    obtain ⟨rightSupply, checkedRight⟩ := supplied.discharge_complete
    rw [checkedRight]
    exact term.eval_related left right sameScope leftEnv rightEnv related leftSupply rightSupply policies
  | error missing =>
    obtain ⟨before, after, splitNeeds, ⟨beforeSupply⟩, absent⟩ :=
      (Supplies.discharge_error_iff left needs missing).mp checked
    have checkedRight := (Supplies.discharge_error_iff right needs missing).mpr
      ⟨before, after, splitNeeds,
        ⟨Supplies.fromHolds right before fun requirement member =>
          (available requirement (splitNeeds.symm ▸ List.mem_append_left _ member)).mp
            (beforeSupply.holds_of_mem member)⟩,
        fun valid => absent ((available missing (splitNeeds.symm ▸ List.mem_append_right _ List.mem_cons_self)).mpr valid)⟩
    rw [checkedRight]
    rfl

end Rupam
