import Rupam.Unification

namespace Rupam

-- Ordinary lexical expressions after names have been resolved to slots.
inductive OrdinarySource where
  | literal (t : Ty) (value : t.denote)
  | reference (slot : Nat)
  | lambda (body : OrdinarySource)
  | apply (function argument : OrdinarySource)

inductive OrdinaryCore : List Monotype → Monotype → Type where
  | literal (t : Ty) (value : t.denote) : OrdinaryCore context (.cell t)
  | reference (slot : Nat) (found : context[slot]? = some t) : OrdinaryCore context t
  | lambda : OrdinaryCore (input :: context) output → OrdinaryCore context (.arrow input output)
  | apply : OrdinaryCore context (.arrow input output) → OrdinaryCore context input →
      OrdinaryCore context output

def OrdinaryCore.erase : OrdinaryCore context t → OrdinarySource
  | .literal t value => .literal t value
  | .reference slot _ => .reference slot
  | .lambda body => .lambda body.erase
  | .apply fn argument => .apply fn.erase argument.erase

def OrdinaryCore.retype (typeEq : a = b) (term : OrdinaryCore context a) : OrdinaryCore context b :=
  typeEq ▸ term

theorem OrdinaryCore.erase_retype (typeEq : a = b) (term : OrdinaryCore context a) :
    (term.retype typeEq).erase = term.erase := by
  cases typeEq
  rfl

abbrev OrdinaryEnvironment (assignment : Nat → Type) (context : List Monotype) :=
  (slot : Nat) → {t : Monotype} → context[slot]? = some t → t.interpret assignment

def OrdinaryEnvironment.push (value : input.interpret assignment)
    (environment : OrdinaryEnvironment assignment context) :
    OrdinaryEnvironment assignment (input :: context)
  | 0, _, found => Option.some.inj found ▸ value
  | slot + 1, _, found => environment slot found

def OrdinaryCore.eval (assignment : Nat → Type) (environment : OrdinaryEnvironment assignment context) :
    OrdinaryCore context t → t.interpret assignment
  | .literal _ value => value
  | .reference slot found => environment slot found
  | .lambda body => fun argument => body.eval assignment (environment.push argument)
  | .apply fn argument =>
    let value := argument.eval assignment environment
    fn.eval assignment environment value

def OrdinaryCore.closedSchemeValue (core : OrdinaryCore [] t) (lexical : Nat → Type) :
    (Scheme.generalise [] t []).Value lexical :=
  fun arguments => core.eval ((Scheme.generalise [] t []).typeArguments lexical arguments)
    (fun _ {t} found => by
      change (none : Option Monotype) = some t at found
      cases found)

inductive Generates : List Monotype → OrdinarySource → Monotype → List TypeEquation → Type where
  | literal (t : Ty) (value : t.denote) : Generates context (.literal t value) (.cell t) []
  | reference (slot : Nat) (found : context[slot]? = some t) :
      Generates context (.reference slot) t []
  | lambda : Generates (input :: context) body output equations →
      Generates context (.lambda body) (.arrow input output) equations
  | apply : Generates context fn ft fNeeds → Generates context argument atype aNeeds →
      Generates context (.apply fn argument) result
        (⟨ft, .arrow atype result⟩ :: (fNeeds ++ aNeeds))

structure Generated (context : List Monotype) (source : OrdinarySource) where
  next : Nat
  type : Monotype
  equations : List TypeEquation
  derivation : Generates context source type equations

inductive OrdinaryInferenceError where
  | unknownSlot (slot : Nat)
  | unification (problem : UnificationError)

def OrdinarySource.generate (context : List Monotype) (next : Nat) :
    (source : OrdinarySource) → Except OrdinaryInferenceError (Generated context source)
  | .literal t value => .ok ⟨next, .cell t, [], .literal t value⟩
  | .reference slot =>
    match found : context[slot]? with
    | some t => .ok ⟨next, t, [], .reference slot found⟩
    | none => .error (.unknownSlot slot)
  | .lambda body => do
    let input := Monotype.variable next
    let inferred ← body.generate (input :: context) (next + 1)
    pure ⟨inferred.next, .arrow input inferred.type, inferred.equations, .lambda inferred.derivation⟩
  | .apply fn argument => do
    let f ← fn.generate context next
    let a ← argument.generate context f.next
    let result := Monotype.variable a.next
    pure ⟨a.next + 1, result, ⟨f.type, .arrow a.type result⟩ :: (f.equations ++ a.equations),
      .apply f.derivation a.derivation⟩

def OrdinarySource.allocations : OrdinarySource → Nat
  | .literal _ _ | .reference _ => 0
  | .lambda body => body.allocations + 1
  | .apply function argument => function.allocations + argument.allocations + 1

theorem OrdinarySource.generate_fresh_count (source : OrdinarySource) (context : List Monotype)
    (next : Nat) (result : Generated context source)
    (accepted : source.generate context next = .ok result) :
    result.next = next + source.allocations := by
  induction source generalizing context next with
  | literal _ _ =>
    cases accepted
    simp [allocations]
  | reference slot =>
    unfold generate at accepted
    split at accepted
    · cases accepted
      simp [allocations]
    · cases accepted
  | lambda body generatedBody =>
    unfold generate at accepted
    dsimp only at accepted
    cases inference : body.generate (.variable next :: context) (next + 1) with
    | error problem =>
      rw [inference] at accepted
      cases accepted
    | ok inferred =>
      rw [inference] at accepted
      have count := generatedBody _ _ inferred inference
      have sameNext := congrArg Generated.next (Except.ok.inj accepted)
      simp only [allocations] at *
      omega
  | apply function argument generatedFunction generatedArgument =>
    unfold generate at accepted
    cases functionResult : function.generate context next with
    | error problem =>
      rw [functionResult] at accepted
      cases accepted
    | ok f =>
      rw [functionResult] at accepted
      simp only [bind, Except.bind] at accepted
      cases argumentResult : argument.generate context f.next with
      | error problem =>
        rw [argumentResult] at accepted
        cases accepted
      | ok a =>
        rw [argumentResult] at accepted
        have nextFunction := generatedFunction _ _ f functionResult
        have nextArgument := generatedArgument _ _ a argumentResult
        have sameNext := congrArg Generated.next (Except.ok.inj accepted)
        simp only [allocations] at *
        omega

def Generates.elaborate (assignment : TypeAssignment) :
    Generates context source type equations →
    (∀ equation ∈ equations, equation.Holds assignment) →
    OrdinaryCore (context.map (Monotype.substitute assignment)) (type.substitute assignment)
  | .literal t value, _ => .literal t value
  | .reference slot found, _ =>
    .reference slot (by simp [List.getElem?_map, found])
  | .lambda body, solved => .lambda (body.elaborate assignment solved)
  | .apply fn argument, solved =>
    have compatible := solved _ List.mem_cons_self
    let left := fn.elaborate assignment (fun equation member =>
      solved equation (List.mem_cons_of_mem _ (List.mem_append_left _ member)))
    let right := argument.elaborate assignment (fun equation member =>
      solved equation (List.mem_cons_of_mem _ (List.mem_append_right _ member)))
    .apply (OrdinaryCore.retype compatible left) right

theorem Generates.elaborate_erases (derivation : Generates context source type equations)
    (assignment : TypeAssignment) (solved : ∀ equation ∈ equations, equation.Holds assignment) :
    (derivation.elaborate assignment solved).erase = source := by
  induction derivation with
  | literal t value => rfl
  | reference slot found => rfl
  | lambda body bodyErases =>
    simp only [Generates.elaborate, OrdinaryCore.erase, bodyErases]
  | @apply localContext fnSource ft fNeeds argSource atype aNeeds result fn argument fnErases argErases =>
    let forFunction : ∀ equation ∈ fNeeds, equation.Holds assignment :=
      fun equation member => solved equation (List.mem_cons_of_mem _ (List.mem_append_left _ member))
    let forArgument : ∀ equation ∈ aNeeds, equation.Holds assignment :=
      fun equation member => solved equation (List.mem_cons_of_mem _ (List.mem_append_right _ member))
    have compatible : ft.substitute assignment = (.arrow atype result : Monotype).substitute assignment :=
      solved _ List.mem_cons_self
    change OrdinarySource.apply ((fn.elaborate assignment forFunction).retype compatible).erase
      (argument.elaborate assignment forArgument).erase = _
    rw [OrdinaryCore.erase_retype compatible (fn.elaborate assignment forFunction),
      fnErases forFunction, argErases forArgument]

structure OrdinaryInferred (context : List Monotype) (source : OrdinarySource) where
  assignment : TypeAssignment
  type : Monotype
  core : OrdinaryCore (context.map (Monotype.substitute assignment)) type
  erases : core.erase = source

def OrdinarySource.infer (source : OrdinarySource) (context : List Monotype) (fuel : Nat) :
    Except OrdinaryInferenceError (OrdinaryInferred context source) := do
  let next := firstUnusedTypeName (context.flatMap Monotype.variables)
  let generated ← source.generate context next
  let solved ← (solveTypeEquations fuel generated.equations).mapError .unification
  pure ⟨solved.assignment, generated.type.substitute solved.assignment,
    generated.derivation.elaborate solved.assignment solved.sound,
    generated.derivation.elaborate_erases solved.assignment solved.sound⟩

private abbrev TypeAssignment.AgreesBelow (first second : TypeAssignment) (next : Nat) :=
  ∀ name, name < next → first name = second name

private theorem substitute_agrees_below (type : Monotype) (next : Nat)
    (bounded : ∀ name ∈ type.variables, name < next)
    (agrees : TypeAssignment.AgreesBelow first second next) :
    type.substitute first = type.substitute second := by
  induction type with
  | «variable» name => exact agrees name (bounded name (by simp [Monotype.variables]))
  | cell type => rfl
  | arrow left right leftIH rightIH =>
    simp only [Monotype.substitute, leftIH (fun n m => bounded n (List.mem_append_left _ m)),
      rightIH (fun n m => bounded n (List.mem_append_right _ m))]

private def assignType (assignment : TypeAssignment) (slot : Nat) (type : Monotype) : TypeAssignment :=
  fun name => if name = slot then type else assignment name

private theorem assignType_agrees (assignment : TypeAssignment) (slot : Nat) (type : Monotype) :
    (assignType assignment slot type).AgreesBelow assignment slot := by
  intro name below
  simp [assignType, Nat.ne_of_lt below]

-- Each subtree chooses types only at its fresh names. Its result and
-- equations keep their meaning when a later subtree adds more choices.
private theorem OrdinaryCore.generate_complete (core : OrdinaryCore actual type)
    (context : List Monotype) (next : Nat) (initial : TypeAssignment)
    (lexical : context.map (Monotype.substitute initial) = actual)
    (bounded : ∀ t ∈ context, ∀ name ∈ t.variables, name < next) :
    ∃ (generated : Generated context core.erase) (witness : TypeAssignment),
      core.erase.generate context next = .ok generated ∧ witness.AgreesBelow initial next ∧
      ∀ (other : TypeAssignment), other.AgreesBelow witness generated.next →
        generated.type.substitute other = type ∧
        ∀ equation ∈ generated.equations, equation.Holds other := by
  induction core generalizing context next initial with
  | literal t value =>
    exact ⟨⟨next, .cell t, [], .literal t value⟩, initial, rfl, fun _ _ => rfl,
      fun _ _ => ⟨rfl, by simp⟩⟩
  | @reference actual expected slot found =>
    have mapped := congrArg (fun types : List Monotype => types[slot]?) lexical
    rw [List.getElem?_map, found] at mapped
    cases lookup : context[slot]? with
    | none => simp [lookup] at mapped
    | some t =>
      have member := List.mem_of_getElem? lookup
      have same : t.substitute initial = expected := by simpa [lookup] using mapped
      refine ⟨⟨next, t, [], .reference slot lookup⟩, initial, ?_, fun _ _ => rfl, ?_⟩
      · simp only [OrdinaryCore.erase, OrdinarySource.generate]
        split
        · rename_i inferred found
          rw [lookup] at found
          cases found
          rfl
        · rename_i found
          rw [lookup] at found
          contradiction
      · intro other agrees
        exact ⟨(substitute_agrees_below t next (bounded t member) agrees).trans same, by simp⟩
  | @lambda input actual output body smaller =>
    let updated := assignType initial next input
    have agree := assignType_agrees initial next input
    have bodyContext : (Monotype.variable next :: context).map (Monotype.substitute updated) =
        input :: actual := by
      simp only [List.map_cons]
      congr 1
      · simp [Monotype.substitute, updated, assignType]
      · rw [← lexical]
        exact List.map_congr_left (fun t member => substitute_agrees_below t next (bounded t member) agree)
    have bodyBound : ∀ t ∈ Monotype.variable next :: context, ∀ name ∈ t.variables,
        name < next + 1 := by
      intro t member name inType
      rcases List.mem_cons.mp member with rfl | member
      · have same : name = next := by simpa [Monotype.variables] using inType
        omega
      · have below := bounded t member name inType
        omega
    obtain ⟨bodyGen, witness, generated, preserves, solves⟩ :=
      smaller (Monotype.variable next :: context) (next + 1) updated bodyContext bodyBound
    refine ⟨⟨bodyGen.next, .arrow (.variable next) bodyGen.type, bodyGen.equations,
      .lambda bodyGen.derivation⟩, witness, ?_, ?_, ?_⟩
    · simp [OrdinaryCore.erase, OrdinarySource.generate, generated, bind, Except.bind, pure, Except.pure]
    · exact fun n below => (preserves n (by omega)).trans (agree n below)
    · intro other agrees
      obtain ⟨bodyType, valid⟩ := solves other agrees
      have count := OrdinarySource.generate_fresh_count _ _ _ _ generated
      have equalInput : other next = input :=
        (agrees next (show next < bodyGen.next by omega)).trans ((preserves next (by omega)).trans (by simp [updated, assignType]))
      exact ⟨by simp [Monotype.substitute, bodyType, equalInput], valid⟩
  | @apply actual input output fn arg fnIH argIH =>
    obtain ⟨fnGen, afterFn, fnGenerated, fnPreserves, fnSolves⟩ :=
      fnIH context next initial lexical bounded
    have fnCount := OrdinarySource.generate_fresh_count _ _ _ _ fnGenerated
    have argContext : context.map (Monotype.substitute afterFn) = actual := by
      rw [← lexical]
      exact List.map_congr_left (fun t member => substitute_agrees_below t next (bounded t member) fnPreserves)
    have argBound : ∀ t ∈ context, ∀ name ∈ t.variables, name < fnGen.next := by
      intro t member name inType
      have below := bounded t member name inType
      omega
    obtain ⟨argGen, afterArg, argGenerated, argPreserves, argSolves⟩ :=
      argIH context fnGen.next afterFn argContext argBound
    have argCount := OrdinarySource.generate_fresh_count _ _ _ _ argGenerated
    let witness := assignType afterArg argGen.next output
    have finalPreserves := assignType_agrees afterArg argGen.next output
    refine ⟨⟨argGen.next + 1, .variable argGen.next,
      ⟨fnGen.type, .arrow argGen.type (.variable argGen.next)⟩ :: (fnGen.equations ++ argGen.equations),
      .apply fnGen.derivation argGen.derivation⟩, witness, ?_, ?_, ?_⟩
    · simp [OrdinaryCore.erase, OrdinarySource.generate, fnGenerated, argGenerated, bind, Except.bind, pure, Except.pure]
    · intro name below
      exact (finalPreserves name (by omega)).trans ((argPreserves name (by omega)).trans (fnPreserves name below))
    · intro other agrees
      have fnAgrees : other.AgreesBelow afterFn fnGen.next := fun name below =>
        (agrees name (show name < argGen.next + 1 by omega)).trans
          ((finalPreserves name (by omega)).trans (argPreserves name below))
      have argAgrees : other.AgreesBelow afterArg argGen.next := fun name below =>
        (agrees name (show name < argGen.next + 1 by omega)).trans (finalPreserves name below)
      obtain ⟨fnType, fnValid⟩ := fnSolves other fnAgrees
      obtain ⟨argType, argValid⟩ := argSolves other argAgrees
      have resultType : other argGen.next = output :=
        (agrees argGen.next (Nat.lt_succ_self _)).trans (by simp [witness, assignType])
      refine ⟨resultType, ?_⟩
      intro equation member
      rcases List.mem_cons.mp member with rfl | member
      · change fnGen.type.substitute other = .arrow (argGen.type.substitute other) (other argGen.next)
        rw [fnType, argType, resultType]
      · rcases List.mem_append.mp member with member | member
        · exact fnValid equation member
        · exact argValid equation member

-- A solution of the generated equations specializes both the inferred
-- context and result type by the same substitution.
private theorem OrdinarySource.infer_principal (source : OrdinarySource) (context : List Monotype)
    (fuel : Nat) (generated : Generated context source)
    (generation : source.generate context (firstUnusedTypeName (context.flatMap Monotype.variables)) =
      .ok generated)
    (inferred : OrdinaryInferred context source) (accepted : source.infer context fuel = .ok inferred)
    (other : TypeAssignment) (valid : ∀ equation ∈ generated.equations, equation.Holds other) :
    (inferred.type.substitute other = generated.type.substitute other) ∧
      ((context.map (Monotype.substitute inferred.assignment)).map (Monotype.substitute other) =
        context.map (Monotype.substitute other)) := by
  unfold infer at accepted
  dsimp only at accepted
  rw [generation] at accepted
  change (do
    let solved ← (solveTypeEquations fuel generated.equations).mapError OrdinaryInferenceError.unification
    pure (⟨solved.assignment, generated.type.substitute solved.assignment,
      generated.derivation.elaborate solved.assignment solved.sound,
      generated.derivation.elaborate_erases solved.assignment solved.sound⟩ :
        OrdinaryInferred context source)) = .ok inferred at accepted
  cases solved : solveTypeEquations fuel generated.equations with
  | error problem =>
    rw [solved] at accepted
    cases accepted
  | ok result =>
    rw [solved] at accepted
    cases accepted
    have factors := solveTypeEquations_mostGeneral fuel generated.equations result solved other valid
    have specializes (type : Monotype) :
        (type.substitute result.assignment).substitute other = type.substitute other := by
      rw [Monotype.substitute_comp]
      simp only [factors]
    exact ⟨specializes _, by simp only [List.map_map, Function.comp_def, specializes]⟩

private theorem OrdinaryCore.constraint_witness (core : OrdinaryCore actual type)
    (context : List Monotype) (initial : TypeAssignment)
    (lexical : context.map (Monotype.substitute initial) = actual) :
    ∃ (generated : Generated context core.erase) (witness : TypeAssignment),
      core.erase.generate context (firstUnusedTypeName (context.flatMap Monotype.variables)) =
        .ok generated ∧
      context.map (Monotype.substitute witness) = actual ∧
      generated.type.substitute witness = type ∧
      ∀ equation ∈ generated.equations, equation.Holds witness := by
  let next := firstUnusedTypeName (context.flatMap Monotype.variables)
  have bounded (t : Monotype) (member : t ∈ context) (name : Nat) (inType : name ∈ t.variables) :
      name < next :=
    firstUnusedTypeName_above _ name (List.mem_flatMap.mpr ⟨t, member, inType⟩)
  obtain ⟨generated, witness, generation, preserves, solves⟩ :=
    core.generate_complete context next initial lexical bounded
  obtain ⟨resultType, valid⟩ := solves witness (fun _ _ => rfl)
  refine ⟨generated, witness, generation, ?_, resultType, valid⟩
  rw [← lexical]
  exact List.map_congr_left (fun t member => substitute_agrees_below t next (bounded t member) preserves)

theorem OrdinaryCore.infer_complete (core : OrdinaryCore actual type)
    (context : List Monotype) (initial : TypeAssignment)
    (lexical : context.map (Monotype.substitute initial) = actual) :
    ∃ bound, ∀ fuel ≥ bound, ∃ inferred, core.erase.infer context fuel = .ok inferred := by
  obtain ⟨generated, witness, generation, _, _, valid⟩ := core.constraint_witness context initial lexical
  obtain ⟨bound, complete⟩ := solveTypeEquations_complete generated.equations witness valid
  refine ⟨bound, ?_⟩
  intro fuel enough
  obtain ⟨solved, accepted⟩ := complete fuel enough
  unfold OrdinarySource.infer
  dsimp only
  rw [generation]
  simp [accepted, bind, Except.bind, Except.mapError, pure, Except.pure]

theorem OrdinarySource.infer_eventually_succeeds_iff (source : OrdinarySource) (context : List Monotype) :
    (∃ bound, ∀ fuel ≥ bound, ∃ inferred, source.infer context fuel = .ok inferred) ↔
    (∃ (assignment : TypeAssignment) (type : Monotype)
      (core : OrdinaryCore (context.map (Monotype.substitute assignment)) type), core.erase = source) := by
  constructor
  · intro ⟨bound, accepts⟩
    obtain ⟨inferred, _⟩ := accepts bound (Nat.le_refl _)
    exact ⟨inferred.assignment, inferred.type, inferred.core, inferred.erases⟩
  · intro ⟨assignment, _, core, erases⟩
    rw [← erases]
    exact core.infer_complete context assignment rfl

theorem OrdinarySource.infer_rejects_untypable (source : OrdinarySource) (context : List Monotype)
    (fuel : Nat) (problem : OrdinaryInferenceError)
    (rejected : source.infer context fuel = .error problem)
    (finished : problem ≠ .unification .stepLimit) :
    ¬ ∃ (assignment : TypeAssignment) (type : Monotype)
      (core : OrdinaryCore (context.map (Monotype.substitute assignment)) type), core.erase = source := by
  intro ⟨assignment, _, core, erases⟩
  subst source
  obtain ⟨generated, witness, generation, _, _, valid⟩ := core.constraint_witness context assignment rfl
  unfold OrdinarySource.infer at rejected
  dsimp only at rejected
  rw [generation] at rejected
  simp only [bind, Except.bind] at rejected
  cases solving : solveTypeEquations fuel generated.equations with
  | ok solved =>
    rw [solving] at rejected
    cases rejected
  | error reason =>
    rw [solving] at rejected
    cases rejected
    exact solveTypeEquations_rejects_unsatisfiable fuel generated.equations reason solving
      (fun limited => finished (congrArg OrdinaryInferenceError.unification limited)) ⟨witness, valid⟩

-- A competing checked typing can specialize the principal context and
-- result together, including when the supplied lexical types are open.
theorem OrdinaryCore.inferred_typing_principal (core : OrdinaryCore actual type)
    (context : List Monotype) (initial : TypeAssignment)
    (lexical : context.map (Monotype.substitute initial) = actual)
    (fuel : Nat) (inferred : OrdinaryInferred context core.erase)
    (accepted : core.erase.infer context fuel = .ok inferred) :
    ∃ witness : TypeAssignment, inferred.type.substitute witness = type ∧
      ((context.map (Monotype.substitute inferred.assignment)).map (Monotype.substitute witness)) =
        actual := by
  obtain ⟨generated, witness, generation, fixed, resultType, valid⟩ :=
    core.constraint_witness context initial lexical
  obtain ⟨specializesType, specializesContext⟩ :=
    core.erase.infer_principal context fuel generated generation inferred accepted witness valid
  exact ⟨witness, specializesType.trans resultType, specializesContext.trans fixed⟩

private theorem Monotype.fixes_of_substitute_eq (type : Monotype) (replace : TypeAssignment)
    (same : type.substitute replace = type) : ∀ name ∈ type.variables, replace name = .variable name := by
  induction type with
  | «variable» n =>
    intro name member
    have equal : name = n := by simpa [Monotype.variables] using member
    subst name
    exact same
  | cell t => simp [Monotype.variables]
  | arrow left right leftIH rightIH =>
    intro name member
    rcases List.mem_append.mp member with member | member
    · exact leftIH (Monotype.arrow.inj same).1 name member
    · exact rightIH (Monotype.arrow.inj same).2 name member

-- Generalizing relative to the inferred lexical context quantifies only
-- variables that a competing typing at that same context may instantiate.
theorem OrdinaryCore.generalised_scheme_principal (core : OrdinaryCore actual type)
    (context : List Monotype) (fuel : Nat) (inferred : OrdinaryInferred context core.erase)
    (accepted : core.erase.infer context fuel = .ok inferred)
    (lexical : context.map (Monotype.substitute inferred.assignment) = actual) :
    ∃ arguments : TypeAssignment,
      (Scheme.generalise (actual.map Scheme.mono) inferred.type []).instantiate arguments = type := by
  obtain ⟨witness, resultType, contextType⟩ :=
    core.inferred_typing_principal context inferred.assignment lexical fuel inferred accepted
  rw [lexical] at contextType
  have fixed (name : Nat) (member : name ∈ (actual.map Scheme.mono).flatMap Scheme.freeVariables) :
      witness name = .variable name := by
    obtain ⟨scheme, inContext, free⟩ := List.mem_flatMap.mp member
    obtain ⟨t, member, rfl⟩ := List.mem_map.mp inContext
    have each (types : List Monotype) (same : types.map (Monotype.substitute witness) = types) :
        ∀ t ∈ types, t.substitute witness = t := by
      induction types with
      | nil => simp
      | cons head tail ih =>
        obtain ⟨headFixed, tailFixed⟩ := List.cons.inj same
        intro t member
        rcases List.mem_cons.mp member with rfl | member
        · exact headFixed
        · exact ih tailFixed t member
    exact t.fixes_of_substitute_eq witness (each actual contextType t member) name
      (by simpa [Scheme.mono, Scheme.freeVariables] using free)
  refine ⟨witness, Eq.trans ?_ resultType⟩
  unfold Scheme.instantiate
  generalize inferred.type = body
  have agrees (t : Monotype) (supports : ∀ n ∈ t.variables, n ∈ body.variables) :
      t.substitute ((Scheme.generalise (actual.map Scheme.mono) body []).replacement witness) =
        t.substitute witness := by
    induction t with
    | «variable» n =>
      change (Scheme.generalise (actual.map Scheme.mono) body []).replacement witness n = witness n
      by_cases lexicalName : n ∈ (actual.map Scheme.mono).flatMap Scheme.freeVariables
      · exact (Scheme.instantiate_preserves_lexical_name _ _ _ _ _ lexicalName).trans
          (fixed n lexicalName).symm
      · have quantified := (Scheme.quantifies_iff (actual.map Scheme.mono) body [] n).mpr
          ⟨supports n (by simp [Monotype.variables]), lexicalName⟩
        simp only [Scheme.replacement, ite_eq_left quantified]
    | cell t => rfl
    | arrow left right leftIH rightIH =>
      simp only [Monotype.substitute, leftIH (fun n m => supports n (List.mem_append_left _ m)),
        rightIH (fun n m => supports n (List.mem_append_right _ m))]
  exact agrees body (fun _ member => member)

-- The total solver fixes a single checked elaboration, independently of
-- any competing typing or instantiation of the open lexical context.
theorem OrdinarySource.infer_stabilizes (source : OrdinarySource) (context : List Monotype) :
    ∃ bound, ∀ fuel ≥ bound, source.infer context fuel = source.infer context bound := by
  let next := firstUnusedTypeName (context.flatMap Monotype.variables)
  cases generated : source.generate context next with
  | error problem =>
    refine ⟨0, fun fuel _ => ?_⟩
    unfold infer
    dsimp only
    rw [generated]
    rfl
  | ok constraints =>
    obtain ⟨bound, _, stable⟩ := solveTypeEquationsTotal_eq constraints.equations
    refine ⟨bound, fun fuel enough => ?_⟩
    unfold infer
    dsimp only
    rw [generated]
    simp only [Bind.bind, Except.bind, stable fuel enough, stable bound (Nat.le_refl _)]

theorem OrdinarySource.principal_or_untypable (source : OrdinarySource) (context : List Monotype) :
    ∃ bound,
      (∃ inferred : OrdinaryInferred context source,
        (∀ fuel ≥ bound, source.infer context fuel = .ok inferred) ∧
        ∀ (initial : TypeAssignment) (type : Monotype)
          (core : OrdinaryCore (context.map (Monotype.substitute initial)) type),
          core.erase = source →
          ∃ witness : TypeAssignment, inferred.type.substitute witness = type ∧
            (context.map (Monotype.substitute inferred.assignment)).map (Monotype.substitute witness) =
              context.map (Monotype.substitute initial)) ∨
      (∃ problem, (∀ fuel ≥ bound, source.infer context fuel = .error problem) ∧
        ¬ ∃ (initial : TypeAssignment) (type : Monotype)
          (core : OrdinaryCore (context.map (Monotype.substitute initial)) type), core.erase = source) := by
  obtain ⟨bound, stable⟩ := source.infer_stabilizes context
  refine ⟨bound, ?_⟩
  cases result : source.infer context bound with
  | ok inferred =>
    refine .inl ⟨inferred, fun fuel enough => (stable fuel enough).trans result, ?_⟩
    intro initial type core same
    subst source
    exact core.inferred_typing_principal context initial rfl bound inferred result
  | error problem =>
    refine .inr ⟨problem, fun fuel enough => (stable fuel enough).trans result, ?_⟩
    intro typable
    obtain ⟨start, complete⟩ := (source.infer_eventually_succeeds_iff context).mpr typable
    obtain ⟨_, accepted⟩ := complete (max start bound) (Nat.le_max_left _ _)
    rw [stable _ (Nat.le_max_right _ _), result] at accepted
    cases accepted

end Rupam
