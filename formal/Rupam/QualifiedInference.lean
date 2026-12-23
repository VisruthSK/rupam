import Rupam.HigherOrder
import Rupam.Elaboration

namespace Rupam

-- Data keep shape and cell type separate. Closure types record which call
-- rule applies and, for a contextual closure, what the caller must supply.
inductive QualifiedType where
  | data (shape : Shape) (cell : Ty)
  | calculation (result : Ty)
  | pointwise (input output : Ty)
  | contextual (latent : List Requirement) (input output : QualifiedType)
  deriving DecidableEq

def QualifiedType.denote (context : ConsumptionContext) : QualifiedType → Type
  | .data shape cell => (shape.valueType cell).denote
  | .calculation result => ScopedCalculation context.scope result.denote
  | .pointwise input output => input.denote → Outcome output.denote
  | .contextual latent input output =>
    Supplies context latent → input.denote context → Outcome (output.denote context)

def QualifiedType.Demand (context : ConsumptionContext) : QualifiedType → Type
  | .data shape _ => List (Position shape)
  | .calculation _ => List context.scope.Member
  | .pointwise .. | .contextual .. => Unit

def QualifiedType.Observation (context : ConsumptionContext) : QualifiedType → Type
  | .data _ cell | .calculation cell => List cell.denote
  | type@(.pointwise ..) => type.denote context
  | type@(.contextual ..) => type.denote context

private def positionedValue (shape : Shape) (cell : Ty) :
    (shape.valueType cell).denote → Position shape → cell.denote :=
  match shape with
  | .scalar => fun value _ => value
  | .vector _ => Vector.get
  | .column _ => fun read => read

def QualifiedType.observe (context : ConsumptionContext) :
    (type : QualifiedType) → type.denote context → type.Demand context →
      Outcome (type.Observation context)
  | .data shape cell, value, positions => .ok (positions.map (positionedValue shape cell value))
  | .calculation _, compute, positions => ValuesAt.toList <$> compute.run positions
  | .pointwise .., closure, _ | .contextual .., closure, _ => .ok closure

def ContextType.qualified : ContextType Ty → QualifiedType
  | .calculation result => .calculation result
  | .vectorValue size element => .data (.vector size) element
  | .function latent input output => .contextual latent input.qualified output.qualified

def QualifiedType.observeCall (context : ConsumptionContext) :
    (type : QualifiedType) → (Unit → Outcome (type.denote context)) →
      type.Demand context → Outcome (type.Observation context)
  | .data .., _, [] | .calculation _, _, [] => .ok []
  | .data shape cell, call, first :: rest =>
    call () >>= fun value => observe context (.data shape cell) value (first :: rest)
  | .calculation cell, call, first :: rest =>
    call () >>= fun value => observe context (.calculation cell) value (first :: rest)
  | .pointwise .., call, _ | .contextual .., call, _ => call ()

theorem QualifiedType.observeCall_ok (context : ConsumptionContext) (type : QualifiedType)
    (value : type.denote context) (demand : type.Demand context) :
    type.observeCall context (fun _ => .ok value) demand = type.observe context value demand := by
  cases type <;> cases demand <;> rfl

inductive QualifiedApplies :
    QualifiedType → QualifiedType → QualifiedType → List Requirement → Bool → Type where
  | pointwise : CheckedCall [shape.valueType cell] [input] result →
      QualifiedApplies (.pointwise input output) (.data shape cell) (.data result output) [] true
  | calculation :
      QualifiedApplies (.pointwise input output) (.calculation input) (.calculation output) [] true
  | contextual :
      QualifiedApplies (.contextual latent input output) input output latent false

structure QualifiedApplication (function argument : QualifiedType) where
  output : QualifiedType
  latent : List Requirement
  pointwise : Bool
  proof : QualifiedApplies function argument output latent pointwise

def QualifiedApplies.infer (function argument : QualifiedType) :
    Option (QualifiedApplication function argument) :=
  match function, argument with
  | .pointwise input output, .data shape cell => do
    let ⟨result, call⟩ ← CheckedCall.infer [shape.valueType cell] [input]
    pure ⟨.data result output, [], true, .pointwise call⟩
  | .pointwise input output, .calculation actual =>
    if exact : actual = input then
      some ⟨.calculation output, [], true, exact.symm ▸ QualifiedApplies.calculation⟩
    else none
  | .contextual latent input output, argument =>
    if exact : argument = input then
      some ⟨output, latent, false, exact.symm ▸ QualifiedApplies.contextual⟩
    else none
  | _, _ => none

theorem QualifiedApplies.infer_complete (call : QualifiedApplies function argument output latent scalar) :
    infer function argument = some ⟨output, latent, scalar, call⟩ := by
  cases call with
  | pointwise checked => simp [infer, checked.infer_complete, bind, Option.bind, pure]
  | calculation => simp [infer]
  | contextual => simp [infer]

theorem QualifiedApplies.coherent
    (first : QualifiedApplies function argument output latent scalar)
    (second : QualifiedApplies function argument other otherLatent otherPointwise) :
    (⟨output, latent, scalar, first⟩ : QualifiedApplication function argument) =
      ⟨other, otherLatent, otherPointwise, second⟩ :=
  Option.some.inj (first.infer_complete.symm.trans second.infer_complete)

theorem QualifiedApplies.infer_rejects_iff (function argument : QualifiedType) :
    infer function argument = none ↔ ¬ Nonempty (QualifiedApplication function argument) := by
  constructor
  · intro rejected ⟨⟨_, _, _, call⟩⟩
    have accepted := call.infer_complete
    rw [rejected] at accepted
    cases accepted
  · intro impossible
    cases infer function argument with
    | none => rfl
    | some call => exact False.elim (impossible ⟨call⟩)

private def pointwiseBody {input output : Ty} (function : input.denote → Outcome output.denote) :
    ScalarBody [input] output :=
  .apply (.literal (t := .function input output) function) (.arg .first)

def QualifiedApplies.run (context : ConsumptionContext) :
    QualifiedApplies function argument result latent scalar →
      function.denote context → argument.denote context → Supplies context latent →
      result.Demand context → Outcome (result.Observation context)
  | .pointwise call, fn, value, _, positions =>
    call.runValues (pointwiseBody fn) (ArgumentValues.cons value ArgumentValues.nil) positions
  | .calculation (output := output), fn, input, _, positions =>
    (QualifiedType.calculation output).observe context (input.map fn) positions
  | .contextual (output := output), fn, value, supplies, positions =>
    output.observeCall context (fun _ => fn supplies value) positions

theorem QualifiedApplies.run_pointwise {shape : Shape} {cell output : Ty}
    (call : CheckedCall [shape.valueType cell] [input] result) (context : ConsumptionContext)
    (function : input.denote → Outcome output.denote) (argument : (shape.valueType cell).denote)
    (positions : List (Position result)) :
    (QualifiedApplies.pointwise call).run context function argument .nil positions =
      positions.mapM (fun position =>
        function (call.passing.valuesAt call.alignment
          (ArgumentValues.cons argument ArgumentValues.nil) position .first)) := by
  simp only [run, CheckedCall.runValues_eq]
  rfl

theorem QualifiedApplies.run_calculation {input output : Ty} (context : ConsumptionContext)
    (function : input.denote → Outcome output.denote)
    (argument : ScopedCalculation context.scope input.denote)
    (demand : List context.scope.Member) :
    QualifiedApplies.calculation.run context function argument .nil demand =
      (ValuesAt.toList <$> (argument.map function).run demand) := rfl

theorem QualifiedApplies.run_calculation_argument_failure {input output : Ty}
    (context : ConsumptionContext) (function : input.denote → Outcome output.denote)
    (argument : ScopedCalculation context.scope input.denote)
    (first : context.scope.Member) (rest : List context.scope.Member) {failure : Failure}
    (failed : argument.run (first :: rest) = .error failure) :
    QualifiedApplies.calculation.run context function argument .nil (first :: rest) =
      .error failure := by
  change (ValuesAt.toList <$> (do
    let values ← argument.run (first :: rest)
    ValuesAt.collect (first :: rest) fun position member => function (values position member))) = _
  rw [failed]
  rfl

theorem QualifiedApplies.run_coherent
    (first second : QualifiedApplies function argument result latent scalar)
    (context : ConsumptionContext) (fn : function.denote context) (value : argument.denote context)
    (supplies : Supplies context latent) (demand : result.Demand context) :
    first.run context fn value supplies demand = second.run context fn value supplies demand := by
  have same : first = second := by
    have checked := first.coherent second
    injection checked
  rw [same]

theorem QualifiedApplies.run_contextual (context : ConsumptionContext)
    (function : (QualifiedType.contextual latent input output).denote context)
    (argument : input.denote context) (supplies : Supplies context latent)
    (positions : output.Demand context) :
    QualifiedApplies.contextual.run context function argument supplies positions =
      output.observeCall context (fun _ => function supplies argument) positions := rfl

-- A forwarded closure can return the lifted calculation to its caller.
-- The result's scope and demand then stay identical to lifting at the call.
theorem QualifiedApplies.forward_pointwise_preserves_demand {shape : Shape} {cell input output : Ty}
    (context : ConsumptionContext)
    (call : CheckedCall [shape.valueType cell] [input] context.scope.shape)
    (function : input.denote → Outcome output.denote) (argument : (shape.valueType cell).denote)
    (demanded : List context.scope.Member) :
    (QualifiedApplies.contextual (input := .data shape cell) (output := .calculation output)).run
        context (fun _ value =>
          .ok (call.asCalculation (pointwiseBody function) (ArgumentValues.cons value ArgumentValues.nil)))
        argument .nil demanded =
      (QualifiedApplies.pointwise call).run context function argument .nil
        (demanded.map Subtype.val) := by
  erw [run_contextual, QualifiedType.observeCall_ok]
  exact call.asCalculation_toList (pointwiseBody function)
    (ArgumentValues.cons argument ArgumentValues.nil) demanded

theorem QualifiedApplies.run_contextual_inactive {input : QualifiedType} {output : Ty}
    (context : ConsumptionContext)
    (function : (QualifiedType.contextual latent input (.calculation output)).denote context)
    (argument : input.denote context) (supplies : Supplies context latent) :
    QualifiedApplies.contextual.run context function argument supplies [] = .ok [] := rfl

theorem QualifiedApplies.run_lifted_reduction {input cell output : Ty}
    (context : ConsumptionContext) (argument : ScopedCalculation context.scope input.denote)
    (pointwise : input.denote → Outcome cell.denote)
    (reduce : Supplies context latent → List cell.denote → Outcome output.denote)
    (supplies : Supplies context latent) (first : context.scope.Member)
    (rest : List context.scope.Member) :
    (QualifiedApplies.contextual (input := .calculation input) (output := .calculation output)).run
        context (fun supplied calculation => .ok ((calculation.map pointwise).reduce (reduce supplied)))
        argument supplies (first :: rest) =
      (do
        let cells ← (argument.map pointwise).run context.scope.members
        let result ← reduce supplies cells.toList
        pure (List.replicate (rest.length + 1) result)) := by
  change (ValuesAt.toList <$> ((argument.map pointwise).reduce (reduce supplies)).run (first :: rest)) = _
  rw [ScopedCalculation.reduce_demanded]
  cases (argument.map pointwise).run context.scope.members with
  | error failure => rfl
  | ok cells =>
    cases reduced : reduce supplies cells.toList <;>
      simp only [bind, Except.bind, reduced] <;>
      simp [ValuesAt.toList, Functor.map, Except.map, pure, Except.pure, Function.comp_def,
        List.replicate_succ, List.map_const'] <;> rfl

def QualifiedApplication.run (call : QualifiedApplication function argument)
    (context : ConsumptionContext) (fn : function.denote context) (value : argument.denote context)
    (demand : call.output.Demand context) :
    Except Requirement (Outcome (call.output.Observation context)) := do
  let supplied ← Supplies.discharge context call.latent
  pure (call.proof.run context fn value supplied demand)

theorem QualifiedApplication.run_requires_exactly (call : QualifiedApplication function argument)
    (context : ConsumptionContext) (fn : function.denote context) (value : argument.denote context)
    (demand : call.output.Demand context) :
    (∃ observation, call.run context fn value demand = .ok observation) ↔
      Nonempty (Supplies context call.latent) := by
  constructor
  · intro ⟨observation, ran⟩
    unfold run at ran
    cases checked : Supplies.discharge context call.latent with
    | error requirement => rw [checked] at ran; cases ran
    | ok supplied => exact ⟨supplied⟩
  · intro ⟨supplied⟩
    obtain ⟨checked, accepted⟩ := supplied.discharge_complete
    exact ⟨call.proof.run context fn value checked demand, by rw [run, accepted]; rfl⟩

abbrev QualifiedLocals (context : ConsumptionContext) (locals : List (ContextType Ty)) :=
  ∀ {t}, Local locals t → t.qualified.denote context

def QualifiedLocals.push (value : input.qualified.denote context)
    (environment : QualifiedLocals context locals) : QualifiedLocals context (input :: locals)
  | _, .first => value
  | _, .next binding => environment binding

private def scopedResult : Outcome (ScopedCalculation scope α) → ScopedCalculation scope α
  | .ok calculation => calculation
  | .error failure => .broadcast (fun _ => .error failure)

def ContextTerm.evalQualified (context : ConsumptionContext)
    (environment : QualifiedLocals context locals) :
    ContextTerm Ty.denote locals t needs → Supplies context needs → Outcome (t.qualified.denote context)
  | .variable binding, _ => .ok (environment binding)
  | .scalar value, _ => .ok (.broadcast (fun _ => .ok value))
  | .vector values, _ => .ok values
  | .pointwise operation, _ => .ok fun _ input => .ok (input.map operation)
  | .reducer _ demand operation, _ => .ok fun evidence input =>
    match evidence with
    | .cons _ (.cons policy .nil) =>
      .ok (input.reduce (operation (Requirement.policyValue demand context policy)))
  | .vectorReducer demand operation, _ => .ok fun evidence input =>
    match evidence with
    | .cons policy .nil =>
      .ok (.broadcast (fun _ => operation (Requirement.policyValue demand context policy) input.toList))
  | .orderedReducer _ demand operation, _ => .ok fun evidence input =>
    match evidence with
    | .cons _ (.cons _ (.cons policy .nil)) =>
      .ok (input.reduce (operation (Requirement.policyValue demand context policy)))
  | .mapResult operation input, supply =>
    .ok ((scopedResult (input.evalQualified context environment supply)).map operation)
  | .combine (leftNeeds := ln) operation left right, supply =>
    let (l, r) := supply.split ln
    .ok ((scopedResult (left.evalQualified context environment l)).zipWith
      (scopedResult (right.evalQualified context environment r)) operation)
  | .conditional (conditionNeeds := cn) (yesNeeds := yn) test condition yes no, supply =>
    let (c, branches) := supply.split cn
    let (y, n) := branches.split yn
    let flags := scopedResult (condition.evalQualified context environment c)
    .ok ((flags.map (fun flag => .ok (test flag))).ifThenElse
      (scopedResult (yes.evalQualified context environment y))
      (scopedResult (no.evalQualified context environment n)))
  | .lambda body, _ =>
    .ok fun supplied argument => body.evalQualified context (environment.push argument) supplied
  | .apply (functionNeeds := fnNeeds) (argumentNeeds := argNeeds) fn argument, supply => do
    let (f, rest) := supply.split fnNeeds
    let (a, call) := rest.split argNeeds
    let closure ← fn.evalQualified context environment f
    let value ← argument.evalQualified context environment a
    closure call value

structure QualifiedJudgment where
  type : QualifiedType
  needs : List Requirement
  scalarOnly : Bool
  deriving DecidableEq

def QualifiedJudgment.value (type : QualifiedType) : QualifiedJudgment := ⟨type, [], true⟩

def QualifiedJudgment.abstract (input : QualifiedType) (body : QualifiedJudgment) :
    QualifiedJudgment :=
  .value (if body.scalarOnly then
    match input, body.type, body.needs with
    | .data .scalar a, .data .scalar b, [] => .pointwise a b
    | _, _, _ => .contextual body.needs input body.type
  else .contextual body.needs input body.type)

def QualifiedApplication.judgment (function argument : QualifiedJudgment)
    (call : QualifiedApplication function.type argument.type) : QualifiedJudgment :=
  ⟨call.output, function.needs ++ argument.needs ++ call.latent,
    function.scalarOnly && argument.scalarOnly && call.pointwise⟩

inductive QualifiedNumbers : QualifiedType → QualifiedType → QualifiedType → Type where
  | int : IntOperands lt rt t →
      QualifiedNumbers (.data .scalar lt) (.data .scalar rt) (.data .scalar t)

def QualifiedNumbers.infer (left right : QualifiedType) :
    Option (Σ output, QualifiedNumbers left right output) :=
  match left, right with
  | .data .scalar lt, .data .scalar rt => do
    let ⟨type, numeric⟩ ← IntOperands.infer lt rt
    pure ⟨.data .scalar type, .int numeric⟩
  | _, _ => none

theorem QualifiedNumbers.infer_complete (numeric : QualifiedNumbers left right output) :
    infer left right = some ⟨output, numeric⟩ := by
  cases numeric with
  | int operands => simp [infer, operands.infer_complete, bind, Option.bind, pure]

def QualifiedJudgment.arithmetic (left right : QualifiedJudgment) (type : QualifiedType) :
    QualifiedJudgment :=
  ⟨type, left.needs ++ right.needs, left.scalarOnly && right.scalarOnly⟩

-- Names are resolved before this judgment. A signature may be supplied by a
-- primitive, an annotated declaration, or an already inferred definition.
inductive QualifiedSource where
  | reference (slot : Nat)
  | literal (type : Ty) (value : type.denote)
  | vector (element : Ty) (size : Nat) (values : Vector element.denote size)
  | contextualPrimitive (type : ContextType Ty) (value : ContextTerm Ty.denote [] type [])
  | lambda (body : QualifiedSource)
  | apply (function argument : QualifiedSource)
  | multiply (left right : QualifiedSource)
  | letIn (value body : QualifiedSource)

def QualifiedSource.generalizable : QualifiedSource → Bool
  | .reference _ | .literal .. | .vector .. | .contextualPrimitive .. | .lambda _ => true
  | .apply .. | .multiply .. | .letIn .. => false

-- These are the predicates of the scheme. Existentials bind the internal
-- interfaces of source subterms. The constraints contain no source syntax.
inductive Qualification where
  | truth
  | impossible
  | same (left right : QualifiedJudgment)
  | both (left right : Qualification)
  | existsType (under : QualifiedType → Qualification)
  | existsJudgment (under : QualifiedJudgment → Qualification)
  | application (function argument target : QualifiedJudgment)
  | arithmetic (left right target : QualifiedJudgment)

def Qualification.Holds : Qualification → Prop
  | .truth => True
  | .impossible => False
  | .same left right => left = right
  | .both left right => left.Holds ∧ right.Holds
  | .existsType under => ∃ type, (under type).Holds
  | .existsJudgment under => ∃ judgment, (under judgment).Holds
  | .application function argument target =>
    ∃ call : QualifiedApplication function.type argument.type, call.judgment function argument = target
  | .arithmetic left right target =>
    ∃ output, Nonempty (QualifiedNumbers left.type right.type output) ∧
      left.arithmetic right output = target

abbrev QualifiedBinding := QualifiedType → Qualification

def QualifiedBinding.mono (type : QualifiedType) : QualifiedBinding :=
  fun instanceType => .same (.value type) (.value instanceType)

-- The declarative rules use the call and primitive judgments directly.
inductive Qualifies : List QualifiedBinding → QualifiedSource → QualifiedJudgment → Prop where
  | reference (binding : QualifiedBinding) (found : lexical[slot]? = some binding)
      (instantiates : (binding type).Holds) :
      Qualifies lexical (.reference slot) (.value type)
  | literal (type : Ty) (value : type.denote) :
      Qualifies lexical (.literal type value) (.value (.data .scalar type))
  | vector (element : Ty) (size : Nat) (values : Vector element.denote size) :
      Qualifies lexical (.vector element size values) (.value (.data (.vector size) element))
  | contextualPrimitive (type : ContextType Ty) (value : ContextTerm Ty.denote [] type []) :
      Qualifies lexical (.contextualPrimitive type value) (.value type.qualified)
  | lambda :
      Qualifies (QualifiedBinding.mono input :: lexical) body result →
      Qualifies lexical (.lambda body) (result.abstract input)
  | apply (fn : Qualifies lexical function functionJudgment)
      (arg : Qualifies lexical argument argumentJudgment)
      (call : QualifiedApplication functionJudgment.type argumentJudgment.type) :
      Qualifies lexical (.apply function argument) (call.judgment functionJudgment argumentJudgment)
  | multiply (left : Qualifies lexical a leftJudgment)
      (right : Qualifies lexical b rightJudgment)
      (numeric : QualifiedNumbers leftJudgment.type rightJudgment.type output) :
      Qualifies lexical (.multiply a b) (leftJudgment.arithmetic rightJudgment output)
  | letIn (generalizable : value.generalizable = true) (binding : QualifiedBinding)
      (definition : Qualifies lexical value (.value witness))
      (instances : ∀ type, (binding type).Holds → Qualifies lexical value (.value type))
      (body : Qualifies (binding :: lexical) scope judgment) :
      Qualifies lexical (.letIn value scope) judgment

def QualifiedSource.generate (lexical : List QualifiedBinding) :
    QualifiedSource → QualifiedJudgment → Qualification
  | .reference slot, expected =>
    match lexical[slot]? with
    | none => .impossible
    | some binding => .existsType fun type => .both (binding type) (.same (.value type) expected)
  | .literal type _, expected => .same (.value (.data .scalar type)) expected
  | .vector element size _, expected => .same (.value (.data (.vector size) element)) expected
  | .contextualPrimitive type _, expected => .same (.value type.qualified) expected
  | .lambda body, expected => .existsType fun input => .existsJudgment fun result =>
    .both (body.generate (QualifiedBinding.mono input :: lexical) result)
      (.same (result.abstract input) expected)
  | .apply function argument, expected => .existsJudgment fun fn => .existsJudgment fun arg =>
    .both (function.generate lexical fn)
      (.both (argument.generate lexical arg) (.application fn arg expected))
  | .multiply left right, expected => .existsJudgment fun a => .existsJudgment fun b =>
    .both (left.generate lexical a)
      (.both (right.generate lexical b) (.arithmetic a b expected))
  | .letIn value body, expected =>
    if value.generalizable then
      let binding : QualifiedBinding := fun type => value.generate lexical (.value type)
      .existsType fun witness => .both (binding witness) (body.generate (binding :: lexical) expected)
    else .impossible

def QualifiedBinding.Subsumes (general specific : QualifiedBinding) : Prop :=
  ∀ type, (specific type).Holds → (general type).Holds

private def bindingsSubsume (general specific : List QualifiedBinding) : Prop :=
  ∀ (slot : Nat) binding, specific[slot]? = some binding →
    ∃ wider : QualifiedBinding, general[slot]? = some wider ∧ wider.Subsumes binding

private theorem bindingsSubsume.cons (rest : bindingsSubsume general specific)
    (head : wider.Subsumes narrow) : bindingsSubsume (wider :: general) (narrow :: specific) := by
  intro slot binding found
  cases slot with
  | zero =>
    cases Option.some.inj found
    exact ⟨wider, rfl, head⟩
  | succ slot => exact rest slot binding found

private theorem bindingsSubsume.refl (lexical : List QualifiedBinding) :
    bindingsSubsume lexical lexical :=
  fun _ binding found => ⟨binding, found, fun _ holds => holds⟩

private theorem QualifiedSource.generate_monotone (source : QualifiedSource)
    (wider : bindingsSubsume general specific)
    (satisfied : (source.generate specific judgment).Holds) :
    (source.generate general judgment).Holds := by
  induction source generalizing general specific judgment with
  | reference slot =>
    simp only [generate] at satisfied ⊢
    cases found : specific[slot]? with
    | none =>
      rw [found] at satisfied
      exact False.elim satisfied
    | some binding =>
      rw [found] at satisfied
      obtain ⟨widerBinding, widerFound, subsumes⟩ := wider _ _ found
      rw [widerFound]
      obtain ⟨type, constraints, same⟩ := satisfied
      exact ⟨type, subsumes type constraints, same⟩
  | literal | vector | contextualPrimitive => exact satisfied
  | lambda body monotone =>
    obtain ⟨input, result, constraints, same⟩ := satisfied
    exact ⟨input, result, monotone (wider.cons (fun _ holds => holds)) constraints, same⟩
  | apply function argument widerFunction widerArgument =>
    obtain ⟨fn, arg, functionConstraints, argumentConstraints, call⟩ := satisfied
    exact ⟨fn, arg, widerFunction wider functionConstraints, widerArgument wider argumentConstraints, call⟩
  | multiply left right widerLeft widerRight =>
    obtain ⟨a, b, leftConstraints, rightConstraints, numeric⟩ := satisfied
    exact ⟨a, b, widerLeft wider leftConstraints, widerRight wider rightConstraints, numeric⟩
  | letIn value body widerValue widerBody =>
    by_cases generalizable : value.generalizable = true
    · simp only [generate, generalizable, ite_true] at satisfied ⊢
      obtain ⟨type, definition, scope⟩ := satisfied
      exact ⟨type, widerValue wider definition, widerBody (wider.cons (fun _ => widerValue wider)) scope⟩
    · simp [generate, generalizable, Qualification.Holds] at satisfied

theorem Qualifies.satisfies (typed : Qualifies lexical source judgment) :
    (source.generate lexical judgment).Holds := by
  induction typed with
  | reference binding found instantiates =>
    rw [QualifiedSource.generate, found]
    exact ⟨_, instantiates, rfl⟩
  | literal | vector | contextualPrimitive => rfl
  | lambda _ body => exact ⟨_, _, body, rfl⟩
  | apply _ _ call function argument => exact ⟨_, _, function, argument, call, rfl⟩
  | multiply _ _ numeric left right => exact ⟨_, _, left, right, _, ⟨numeric⟩, rfl⟩
  | letIn generalizable _ _ _ _ definition instances body =>
    simp only [QualifiedSource.generate, generalizable, ite_true]
    exact ⟨_, definition, QualifiedSource.generate_monotone _
      (bindingsSubsume.cons (bindingsSubsume.refl _) instances) body⟩

theorem QualifiedSource.generation_sound (source : QualifiedSource)
    (lexical : List QualifiedBinding) (judgment : QualifiedJudgment)
    (satisfied : (source.generate lexical judgment).Holds) :
    Qualifies lexical source judgment := by
  induction source generalizing lexical judgment with
  | reference slot =>
    rw [generate] at satisfied
    cases found : lexical[slot]? with
    | none => rw [found] at satisfied; exact False.elim satisfied
    | some binding =>
      rw [found] at satisfied
      obtain ⟨type, instantiates, rfl⟩ := satisfied
      exact .reference binding found instantiates
  | literal type value =>
    change QualifiedJudgment.value (.data .scalar type) = judgment at satisfied
    exact satisfied ▸ Qualifies.literal type value
  | vector element size values =>
    change QualifiedJudgment.value (.data (.vector size) element) = judgment at satisfied
    exact satisfied ▸ Qualifies.vector element size values
  | contextualPrimitive type value =>
    change QualifiedJudgment.value type.qualified = judgment at satisfied
    exact satisfied ▸ Qualifies.contextualPrimitive type value
  | lambda body correct =>
    obtain ⟨input, result, typed, rfl⟩ := satisfied
    exact .lambda (correct _ _ typed)
  | apply function argument correctFunction correctArgument =>
    obtain ⟨fn, arg, functionTyped, argumentTyped, call, rfl⟩ := satisfied
    exact .apply (correctFunction _ _ functionTyped) (correctArgument _ _ argumentTyped) call
  | multiply left right correctLeft correctRight =>
    obtain ⟨a, b, leftTyped, rightTyped, _, ⟨numeric⟩, rfl⟩ := satisfied
    exact .multiply (correctLeft _ _ leftTyped) (correctRight _ _ rightTyped) numeric
  | letIn value body correctValue correctBody =>
    by_cases generalizable : value.generalizable = true
    · simp only [generate, generalizable, ite_true] at satisfied
      obtain ⟨type, definition, scope⟩ := satisfied
      exact .letIn generalizable _ (correctValue _ _ definition)
        (fun type constraints => correctValue _ (.value type) constraints) (correctBody _ _ scope)
    · simp [generate, generalizable, Qualification.Holds] at satisfied

-- A pure definition can be installed in the next lexical environment. Each
-- use independently supplies the witnesses for its own interface.
def QualifiedSource.binding (source : QualifiedSource) (lexical : List QualifiedBinding) :
    QualifiedBinding := fun type => source.generate lexical (.value type)

theorem QualifiedSource.binding_instances (source : QualifiedSource)
    (lexical : List QualifiedBinding) (type : QualifiedType) :
    (source.binding lexical type).Holds ↔ Qualifies lexical source (.value type) :=
  ⟨source.generation_sound lexical (.value type), Qualifies.satisfies⟩

theorem Qualifies.reference_mono
    (typed : Qualifies lexical (.reference slot) judgment)
    (found : lexical[slot]? = some (QualifiedBinding.mono type)) :
    judgment = .value type := by
  cases typed with
  | reference binding resolved instantiated =>
    cases Option.some.inj (resolved.symm.trans found)
    exact instantiated.symm

def QualifiedSource.square : QualifiedSource :=
  .lambda (.multiply (.reference 0) (.reference 0))

theorem QualifiedSource.square_scheme (judgment : QualifiedJudgment) :
    (square.generate [] judgment).Holds ↔
      ∃ input output, Nonempty (IntOperands input input output) ∧
        judgment = .value (.pointwise input output) := by
  constructor
  · intro holds
    have typed := square.generation_sound [] judgment holds
    cases typed with
    | lambda body =>
      cases body with
      | multiply left right numeric =>
        cases left.reference_mono (by rfl)
        cases right.reference_mono (by rfl)
        cases numeric with
        | int operands => exact ⟨_, _, ⟨operands⟩, rfl⟩
  · rintro ⟨input, output, ⟨operands⟩, rfl⟩
    have reference : Qualifies [.mono (.data .scalar input)] (.reference 0)
        (.value (.data .scalar input)) := .reference _ rfl rfl
    exact (Qualifies.lambda (.multiply reference reference (.int operands))).satisfies

def QualifiedSource.forwarder : QualifiedSource :=
  .lambda (.lambda (.apply (.reference 1) (.reference 0)))

theorem QualifiedSource.forwarder_scheme (judgment : QualifiedJudgment) :
    (forwarder.generate [] judgment).Holds ↔
      ∃ function argument, ∃ call : QualifiedApplication function argument,
        judgment = (((call.judgment (.value function) (.value argument)).abstract argument).abstract function) := by
  constructor
  · intro holds
    have typed := forwarder.generation_sound [] judgment holds
    cases typed with
    | lambda outer =>
      cases outer with
      | lambda inner =>
        cases inner with
        | apply fn arg call =>
          cases fn.reference_mono (by rfl)
          cases arg.reference_mono (by rfl)
          exact ⟨_, _, call, rfl⟩
  · rintro ⟨function, argument, call, rfl⟩
    have fn : Qualifies [.mono argument, .mono function] (.reference 1) (.value function) :=
      .reference _ rfl rfl
    have arg : Qualifies [.mono argument, .mono function] (.reference 0) (.value argument) :=
      .reference _ rfl rfl
    exact (Qualifies.lambda (.lambda (.apply fn arg call))).satisfies

theorem QualifiedSource.forwarder_retains_context (input output : QualifiedType)
    (latent : List Requirement) :
    let function := QualifiedType.contextual latent input output
    (forwarder.generate [] (.value (.contextual [] function function))).Holds := by
  apply (forwarder_scheme _).mpr
  exact ⟨_, input, ⟨output, latent, false, .contextual⟩, rfl⟩

theorem QualifiedSource.forwarder_retains_pointwise (input output : Ty) :
    let function := QualifiedType.pointwise input output
    (forwarder.generate [] (.value (.contextual [] function function))).Holds := by
  apply (forwarder_scheme _).mpr
  let call : CheckedCall [input] [input] .scalar :=
    ⟨[.scalar], .cons .whole .nil, .cons .scalar .nil⟩
  exact ⟨_, .data .scalar input, ⟨.data .scalar output, [], true, .pointwise call⟩, rfl⟩

-- Before the source rules fix a passing role, a forwarder can put the
-- lifting inside its returned closure or at the call to that closure.
theorem QualifiedSource.forwarder_lifting_placements (size : Nat) (input output : Ty) :
    let function := QualifiedType.pointwise input output
    let argument := QualifiedType.data (.vector size) input
    let result := QualifiedType.data (.vector size) output
    (forwarder.generate [] (.value (.contextual [] function function))).Holds ∧
    (forwarder.generate [] (.value (.contextual [] function (.contextual [] argument result)))).Holds := by
  constructor
  · exact forwarder_retains_pointwise input output
  · apply (forwarder_scheme _).mpr
    let call : CheckedCall [.vector size input] [input] (.vector size) :=
      ⟨[.vector size], .cons .vector .nil, .cons .vectorRight .nil⟩
    exact ⟨_, .data (.vector size) input,
      ⟨.data (.vector size) output, [], true, .pointwise call⟩, rfl⟩

-- The same source judgment specializes both definitions. The contextual
-- consumer retains its requirements until the lifted argument is supplied.
private theorem QualifiedSource.forwarder_consumes_lifted
    (numeric : IntOperands element element cell)
    (argument : ∀ lexical, Qualifies lexical operand (.value actual))
    (operation : ContextTerm Ty.denote [] (.function latent receiver output) [])
    (lifting : QualifiedApplies (.pointwise element cell) actual receiver.qualified [] true) :
    let reducer := QualifiedSource.contextualPrimitive _ operation
    let program := QualifiedSource.letIn square (.letIn forwarder
      (.apply (.apply (.reference 0) reducer) (.apply (.reference 1) operand)))
    (program.generate [] ⟨output.qualified, latent, false⟩).Holds := by
  let sq := QualifiedSource.square.binding []
  let fw := QualifiedSource.forwarder.binding [sq]
  let input := receiver.qualified
  let function := QualifiedType.contextual latent input output.qualified
  have squareWitness : (sq (.pointwise element cell)).Holds :=
    (square_scheme _).mpr ⟨_, _, ⟨numeric⟩, rfl⟩
  have forwardWitness : (fw (.contextual [] function function)).Holds :=
    QualifiedSource.generate_monotone _ (by intro _ _ found; cases found)
      (forwarder_retains_context input output.qualified latent)
  have squareRef : Qualifies [fw, sq] (.reference 1) (.value (.pointwise element cell)) :=
    .reference sq rfl squareWitness
  have forwardRef : Qualifies [fw, sq] (.reference 0) (.value (.contextual [] function function)) :=
    .reference fw rfl forwardWitness
  have lifted : Qualifies [fw, sq] (.apply (.reference 1) operand) (.value input) :=
    .apply squareRef (argument _) ⟨_, [], true, lifting⟩
  have forwarded : Qualifies [fw, sq] (.apply (.reference 0) (.contextualPrimitive _ operation))
      ⟨function, [], false⟩ :=
    .apply forwardRef (.contextualPrimitive _ operation) ⟨_, [], false, .contextual⟩
  have applied := Qualifies.apply forwarded lifted ⟨output.qualified, latent, false, .contextual⟩
  exact (Qualifies.letIn rfl sq (square.generation_sound _ _ squareWitness)
    (fun _ => square.generation_sound _ _) (.letIn rfl fw
      (forwarder.generation_sound _ _ forwardWitness)
      (fun _ => forwarder.generation_sound _ _) applied)).satisfies

theorem QualifiedSource.forwarder_consumes_lifted_vector
    (numeric : IntOperands element element cell) (values : Vector element.denote size)
    (operation : ContextTerm Ty.denote [] (.function latent (.vectorValue size cell) output) []) :
    let reducer := QualifiedSource.contextualPrimitive _ operation
    let vector := QualifiedSource.vector element size values
    let program := QualifiedSource.letIn square (.letIn forwarder
      (.apply (.apply (.reference 0) reducer) (.apply (.reference 1) vector)))
    (program.generate [] ⟨output.qualified, latent, false⟩).Holds :=
  forwarder_consumes_lifted numeric (fun _ => .vector element size values) operation
    (.pointwise ⟨[.vector size], .cons .vector .nil, .cons .vectorRight .nil⟩)

theorem QualifiedSource.forwarder_consumes_lifted_calculation
    (numeric : IntOperands element element cell)
    (scopedArgument : ContextTerm Ty.denote [] (.calculation element) [])
    (operation : ContextTerm Ty.denote [] (.function latent (.calculation cell) output) []) :
    let reducer := QualifiedSource.contextualPrimitive _ operation
    let argument := QualifiedSource.contextualPrimitive _ scopedArgument
    let program := QualifiedSource.letIn square (.letIn forwarder
      (.apply (.apply (.reference 0) reducer) (.apply (.reference 1) argument)))
    (program.generate [] ⟨output.qualified, latent, false⟩).Holds :=
  forwarder_consumes_lifted numeric (fun _ => .contextualPrimitive _ scopedArgument) operation .calculation

-- The depth counts binders crossed since the replacement was defined.
private def QualifiedSource.mapReferences (replace : Nat → Nat → QualifiedSource) (depth : Nat) :
    QualifiedSource → QualifiedSource
  | .reference slot => replace depth slot
  | .literal t value => .literal t value
  | .vector t size values => .vector t size values
  | .contextualPrimitive t value => .contextualPrimitive t value
  | .lambda body => .lambda (body.mapReferences replace (depth + 1))
  | .apply fn arg => .apply (fn.mapReferences replace depth) (arg.mapReferences replace depth)
  | .multiply left right => .multiply (left.mapReferences replace depth) (right.mapReferences replace depth)
  | .letIn value body => .letIn (value.mapReferences replace depth) (body.mapReferences replace (depth + 1))

private theorem QualifiedSource.binding_congr (body : QualifiedSource)
    (lexical : List QualifiedBinding) (a b : QualifiedBinding)
    (same : ∀ type, (a type).Holds ↔ (b type).Holds) (judgment : QualifiedJudgment) :
    (body.generate (a :: lexical) judgment).Holds ↔ (body.generate (b :: lexical) judgment).Holds :=
  ⟨body.generate_monotone ((bindingsSubsume.refl lexical).cons (fun type => (same type).mp)),
   body.generate_monotone ((bindingsSubsume.refl lexical).cons (fun type => (same type).mpr))⟩

private theorem QualifiedSource.mapReferences_iff (term : QualifiedSource)
    (replace : Nat → Nat → QualifiedSource) (fromEnv toEnv : List QualifiedBinding)
    (pureRefs : ∀ depth slot, (replace depth slot).generalizable = true)
    (references : ∀ (bound : List QualifiedBinding) slot judgment,
      ((replace bound.length slot).generate (bound ++ toEnv) judgment).Holds ↔
        ((QualifiedSource.reference slot).generate (bound ++ fromEnv) judgment).Holds)
    (bound : List QualifiedBinding) (judgment : QualifiedJudgment) :
    ((term.mapReferences replace bound.length).generate (bound ++ toEnv) judgment).Holds ↔
      (term.generate (bound ++ fromEnv) judgment).Holds := by
  induction term generalizing bound judgment with
  | reference slot => exact references bound slot judgment
  | literal | vector | contextualPrimitive => rfl
  | lambda body ih =>
    simp only [mapReferences, generate, Qualification.Holds]
    apply exists_congr
    intro input
    apply exists_congr
    intro result
    exact and_congr_left' (ih (QualifiedBinding.mono input :: bound) result)
  | apply fn arg left right | multiply fn arg left right =>
    simp only [mapReferences, generate, Qualification.Holds, left, right]
  | letIn value body valueIH bodyIH =>
    have same : (value.mapReferences replace bound.length).generalizable = value.generalizable := by
      cases value <;> first | rfl | exact pureRefs _ _
    simp only [mapReferences, generate, same]
    split
    · simp only [Qualification.Holds]
      apply exists_congr
      intro witness
      refine and_congr (valueIH bound _) ?_
      exact ((body.mapReferences replace (bound.length + 1)).binding_congr (bound ++ toEnv)
        ((value.mapReferences replace bound.length).binding (bound ++ toEnv))
        (value.binding (bound ++ fromEnv))
        (fun type => valueIH bound (.value type)) judgment).trans
          (bodyIH (value.binding (bound ++ fromEnv) :: bound) judgment)
    · rfl

private def QualifiedSource.weaken (term : QualifiedSource) (count : Nat) :=
  term.mapReferences (fun depth slot =>
    .reference (if slot < depth then slot else count + slot)) 0

theorem QualifiedSource.weaken_iff (term : QualifiedSource)
    (lexical extra : List QualifiedBinding) (judgment : QualifiedJudgment) :
    ((term.weaken extra.length).generate (extra ++ lexical) judgment).Holds ↔
      (term.generate lexical judgment).Holds := by
  refine term.mapReferences_iff _ lexical (extra ++ lexical) (fun _ _ => rfl) ?_ [] judgment
  intro bound slot expected
  simp only [generate]
  by_cases localSlot : slot < bound.length
  · simp only [ite_eq_left localSlot, List.getElem?_append_left localSlot]
  · rw [ite_eq_right localSlot, List.getElem?_append_right (by omega),
      List.getElem?_append_right (by omega), List.getElem?_append_right (by omega)]
    rw [show extra.length + slot - bound.length - extra.length = slot - bound.length by omega]

def QualifiedSource.inlineValue (body value : QualifiedSource) :=
  body.mapReferences (fun depth slot =>
    if slot < depth then .reference slot
    else if slot = depth then value.weaken depth
    else .reference (slot - 1)) 0

private theorem QualifiedSource.generalizable_value (value : QualifiedSource)
    (eligible : value.generalizable = true) (lexical : List QualifiedBinding)
    (judgment : QualifiedJudgment) :
    (value.generate lexical judgment).Holds ↔
      ∃ type, (value.binding lexical type).Holds ∧ QualifiedJudgment.value type = judgment := by
  constructor
  · intro holds
    have typed := value.generation_sound lexical judgment holds
    cases typed <;> first | exact ⟨_, holds, rfl⟩ | cases eligible
  · rintro ⟨type, valid, rfl⟩
    exact valid

theorem QualifiedSource.inlineValue_iff (body value : QualifiedSource)
    (eligible : value.generalizable = true) (lexical : List QualifiedBinding)
    (judgment : QualifiedJudgment) :
    ((body.inlineValue value).generate lexical judgment).Holds ↔
      (body.generate (value.binding lexical :: lexical) judgment).Holds := by
  unfold inlineValue
  refine body.mapReferences_iff _ _ _ ?_ ?_ [] judgment
  · intro depth slot
    split
    · rfl
    split
    · cases value <;> first | rfl | cases eligible
    · rfl
  · intro bound slot expected
    split
    · rename_i localSlot
      simp only [generate, List.getElem?_append_left localSlot]
    split
    · rename_i same
      subst slot
      rw [weaken_iff, generalizable_value value eligible, generate,
        List.getElem?_append_right (Nat.le_refl _), Nat.sub_self]
      rfl
    · simp only [generate]
      rw [List.getElem?_append_right (by omega), List.getElem?_append_right (by omega)]
      rw [show slot - bound.length = (slot - 1 - bound.length) + 1 by omega]
      rfl

theorem QualifiedSource.let_inline_iff (body value : QualifiedSource)
    (eligible : value.generalizable = true) (lexical : List QualifiedBinding)
    (judgment : QualifiedJudgment) :
    Qualifies lexical (.letIn value body) judgment ↔
      (∃ type, Qualifies lexical value (.value type)) ∧
        Qualifies lexical (body.inlineValue value) judgment := by
  have generated (term : QualifiedSource) (goal : QualifiedJudgment) :
      Qualifies lexical term goal ↔ (term.generate lexical goal).Holds :=
    ⟨Qualifies.satisfies, term.generation_sound lexical goal⟩
  simp only [generated, inlineValue_iff body value eligible, generate, eligible,
    ite_true, Qualification.Holds, exists_and_right]
  rfl

def ContextType.RepresentsQualified (context : ConsumptionContext) :
    (type : ContextType Ty) → type.denote Ty.denote context →
      Outcome (type.qualified.denote context) → Prop
  | .calculation _, value, result => result = .ok value
  | .vectorValue .., value, result => result = .ok value
  | .function latent input output, fn, result =>
    ∃ closure, result = .ok closure ∧
      ∀ (supply : Supplies context latent) (a : input.denote Ty.denote context)
        (b : input.qualified.denote context), input.RepresentsQualified context a (.ok b) →
        output.RepresentsQualified context (fn supply a) (closure supply b)

theorem ContextType.RepresentsQualified.success
    {type : ContextType Ty} {value : type.denote Ty.denote context}
    {result : Outcome (type.qualified.denote context)}
    (related : type.RepresentsQualified context value result) :
    ∃ actual, result = .ok actual ∧ type.RepresentsQualified context value (.ok actual) := by
  suffices h : ∃ actual, result = .ok actual by
    obtain ⟨actual, rfl⟩ := h
    exact ⟨actual, rfl, related⟩
  cases type with
  | calculation _ | vectorValue _ _ => exact ⟨value, related⟩
  | function _ _ _ =>
    obtain ⟨closure, ok, _⟩ := related
    exact ⟨closure, ok⟩

theorem ContextTerm.evalQualified_preserves
    (term : ContextTerm Ty.denote locals t needs) (context : ConsumptionContext)
    (source : ContextEnvironment Ty.denote context locals) (target : QualifiedLocals context locals)
    (supply : Supplies context needs)
    (related : ∀ {type} (binding : Local locals type),
      type.RepresentsQualified context (source binding) (.ok (target binding))) :
    t.RepresentsQualified context (term.eval context source supply)
      (term.evalQualified context target supply) := by
  induction term with
  | «variable» binding => exact related binding
  | scalar | vector => rfl
  | pointwise operation =>
    refine ⟨_, rfl, ?_⟩
    intro _ a b same
    cases Except.ok.inj same
    rfl
  | reducer kind demand operation =>
    refine ⟨_, rfl, ?_⟩
    intro supplied a b same
    cases Except.ok.inj same
    cases supplied with | cons _ rest =>
    cases rest with | cons _ tail =>
    cases tail
    rfl
  | vectorReducer demand operation =>
    refine ⟨_, rfl, ?_⟩
    intro supplied a b same
    cases Except.ok.inj same
    cases supplied with | cons _ tail =>
    cases tail
    rfl
  | orderedReducer kind demand operation =>
    refine ⟨_, rfl, ?_⟩
    intro supplied a b same
    cases Except.ok.inj same
    cases supplied with | cons _ rest =>
    cases rest with | cons _ rest =>
    cases rest with | cons _ tail =>
    cases tail
    rfl
  | mapResult operation input ih =>
    have same := ih source target supply related
    simp only [ContextType.RepresentsQualified] at same ⊢
    simp only [evalQualified, eval, same, scopedResult]
  | @combine _ _ _ _ ln rn operation left right leftIH rightIH =>
    have a := leftIH source target (supply.split ln).1 related
    have b := rightIH source target (supply.split ln).2 related
    simp only [ContextType.RepresentsQualified] at a b ⊢
    simp only [evalQualified, eval, a, b, scopedResult]
  | @conditional _ _ cn _ yn nn test condition yes no conditionIH yesIH noIH =>
    have a := conditionIH source target (supply.split cn).1 related
    have b := yesIH source target ((supply.split cn).2.split yn).1 related
    have c := noIH source target ((supply.split cn).2.split yn).2 related
    simp only [ContextType.RepresentsQualified] at a b c ⊢
    simp only [evalQualified, eval, a, b, c, scopedResult]
  | lambda body ih =>
    refine ⟨_, rfl, ?_⟩
    intro supplied a b same
    apply ih (source.push a) (target.push b) supplied
    intro type binding
    cases binding with
    | first => exact same
    | next binding => exact related binding
  | @apply _ _ _ _ fnNeeds argNeeds fn arg fnIH argIH =>
    obtain ⟨closure, accepted, applies⟩ := fnIH source target (supply.split fnNeeds).1 related
    obtain ⟨value, evaluated, same⟩ :=
      (argIH source target ((supply.split fnNeeds).2.split argNeeds).1 related).success
    simp only [evalQualified, eval, accepted, evaluated, Bind.bind, Except.bind]
    exact applies _ _ value same

def ContextTerm.runQualifiedApplication
    (function : ContextTerm Ty.denote locals (.function latent input output) functionNeeds)
    (argument : ContextTerm Ty.denote locals input argumentNeeds)
    (context : ConsumptionContext) (environment : QualifiedLocals context locals)
    (supplies : Supplies context (functionNeeds ++ (argumentNeeds ++ latent)))
    (positions : output.qualified.Demand context) :
    Outcome (output.qualified.Observation context) :=
  output.qualified.observeCall context (fun _ =>
    (ContextTerm.apply function argument).evalQualified context environment supplies) positions

theorem ContextTerm.runQualifiedApplication_eq
    (function : ContextTerm Ty.denote locals (.function latent input output) functionNeeds)
    (argument : ContextTerm Ty.denote locals input argumentNeeds)
    (context : ConsumptionContext) (environment : QualifiedLocals context locals)
    (supplies : Supplies context (functionNeeds ++ (argumentNeeds ++ latent)))
    (positions : output.qualified.Demand context)
    (closure : (ContextType.function latent input output).qualified.denote context)
    (value : input.qualified.denote context)
    (fn : function.evalQualified context environment (supplies.split functionNeeds).1 = .ok closure)
    (arg : argument.evalQualified context environment
      ((supplies.split functionNeeds).2.split argumentNeeds).1 = .ok value) :
    function.runQualifiedApplication argument context environment supplies positions =
      (QualifiedApplies.contextual (input := input.qualified) (output := output.qualified)).run
        context closure value ((supplies.split functionNeeds).2.split argumentNeeds).2 positions := by
  simp only [runQualifiedApplication, evalQualified, fn, arg, Bind.bind, Except.bind, QualifiedApplies.run]

theorem ContextTerm.qualified_observation
    (term : ContextTerm Ty.denote locals (.calculation t) needs) (context : ConsumptionContext)
    (source : ContextEnvironment Ty.denote context locals) (target : QualifiedLocals context locals)
    (supply : Supplies context needs) (rows : List context.scope.Member)
    (related : ∀ {type} (binding : Local locals type),
      type.RepresentsQualified context (source binding) (.ok (target binding))) :
    (QualifiedType.calculation t).observeCall context
        (fun _ => term.evalQualified context target supply) rows =
      (ValuesAt.toList <$> (term.eval context source supply).run rows) := by
  have same := term.evalQualified_preserves context source target supply related
  simp only [ContextType.RepresentsQualified] at same
  rw [same]
  cases rows <;> rfl

theorem QualifiedApplies.contextual_failure {input : QualifiedType} {output : Ty}
    (context : ConsumptionContext)
    (function : (QualifiedType.contextual latent input (.calculation output)).denote context)
    (argument : input.denote context) (supplies : Supplies context latent)
    (first : context.scope.Member) (rest : List context.scope.Member)
    (failed : function supplies argument = .error reason) :
    QualifiedApplies.contextual.run context function argument supplies (first :: rest) =
      .error reason := by
  simp [run, QualifiedType.observeCall, failed, Bind.bind, Except.bind]

end Rupam
