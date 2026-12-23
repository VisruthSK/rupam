import Rupam.Implicit
import Rupam.Unification

namespace Rupam

-- The checker's shape indices abstract away vector length and column domain.
inductive ShapeIndex where
  | scalar
  | vector
  | column
  deriving DecidableEq

def ShapeIndex.join : ShapeIndex → ShapeIndex → Option ShapeIndex
  | .scalar, b => some b
  | a, .scalar => some a
  | .vector, .vector => some .vector
  | .column, .column => some .column
  | .vector, .column | .column, .vector => none

private def ShapeIndex.JoinResult (initial : ShapeIndex) (operands : List ShapeIndex) :
    ShapeIndex → Prop
  | .scalar => initial = .scalar ∧ .vector ∉ operands ∧ .column ∉ operands
  | .vector => initial ≠ .column ∧ (initial = .vector ∨ .vector ∈ operands) ∧ .column ∉ operands
  | .column => initial ≠ .vector ∧ (initial = .column ∨ .column ∈ operands) ∧ .vector ∉ operands

private theorem ShapeIndex.fold_join_iff (initial : ShapeIndex) (operands : List ShapeIndex)
    (result : ShapeIndex) :
    operands.foldlM ShapeIndex.join initial = some result ↔ initial.JoinResult operands result := by
  induction operands generalizing initial with
  | nil => cases initial <;> cases result <;> simp [List.foldlM, JoinResult, pure]
  | cons head tail ih =>
    cases initial <;> cases head <;> cases result <;>
      simp [List.foldlM, ShapeIndex.join, Option.bind, bind, ih, JoinResult]

structure IndexValuation (shapes presences : Nat) where
  shape : Fin shapes → ShapeIndex
  optional : Fin presences → Bool

inductive IndexConstraint (shapes presences : Nat) where
  | allows (index : Fin shapes) (domain : List ShapeIndex)
  | shapeJoin (result : Fin shapes) (operands : List (Fin shapes))
  | presence (index : Fin presences) (optional : Bool)
  | presenceJoin (result : Fin presences) (operands : List (Fin presences))
  | select (result : Fin presences) (shape : Fin shapes) (column other : Fin presences)
  | policy (input : Fin presences) (demand : PolicyDemand)

def IndexConstraint.Holds (context : PolicyContext) (values : IndexValuation shapes presences) :
    IndexConstraint shapes presences → Prop
  | .allows index domain => values.shape index ∈ domain
  | .shapeJoin result operands =>
    (operands.foldlM (fun shape operand => shape.join (values.shape operand)) .scalar) =
      some (values.shape result)
  | .presence index optional => values.optional index = optional
  | .presenceJoin result operands => values.optional result = operands.any values.optional
  | .select result shape column other =>
    values.optional result = (if values.shape shape = .column then values.optional column
      else values.optional other)
  | .policy input demand =>
    (Term.decide context (demand, if values.optional input then .optional else .required)).toOption.isSome = true

instance (context : PolicyContext) (values : IndexValuation shapes presences)
    (constraint : IndexConstraint shapes presences) : Decidable (constraint.Holds context values) := by
  cases constraint <;> unfold IndexConstraint.Holds <;> infer_instance

-- This characterization justifies the local propagation from a known
-- collection operand. It is independent of the operand's position.
theorem IndexConstraint.shapeJoin_known_collection (context : PolicyContext)
    (values : IndexValuation shapes presences) (result : Fin shapes) (operands : List (Fin shapes))
    (collection : ShapeIndex) (notScalar : collection ≠ .scalar)
    (known : collection ∈ operands.map values.shape) :
    (IndexConstraint.shapeJoin result operands).Holds context values ↔
      values.shape result = collection ∧
        ∀ shape ∈ operands.map values.shape, shape = .scalar ∨ shape = collection := by
  change operands.foldlM (fun shape operand => shape.join (values.shape operand)) .scalar =
    some (values.shape result) ↔ _
  have fold (initial : ShapeIndex) (indices : List (Fin shapes)) :
      indices.foldlM (fun shape operand => shape.join (values.shape operand)) initial =
        (indices.map values.shape).foldlM ShapeIndex.join initial := by
    induction indices generalizing initial with
    | nil => rfl
    | cons _ _ ih => simp [List.foldlM, ih]
  rw [fold, ShapeIndex.fold_join_iff]
  have vectorOnly : ShapeIndex.column ∉ operands.map values.shape ↔
      ∀ shape ∈ operands.map values.shape, shape = .scalar ∨ shape = .vector := by
    constructor
    · intro absent shape member
      cases shape <;> simp_all
    · intro allowed member
      exact (allowed .column member).elim ShapeIndex.noConfusion ShapeIndex.noConfusion
  have columnOnly : ShapeIndex.vector ∉ operands.map values.shape ↔
      ∀ shape ∈ operands.map values.shape, shape = .scalar ∨ shape = .column := by
    constructor
    · intro absent shape member
      cases shape <;> simp_all
    · intro allowed member
      exact (allowed .vector member).elim ShapeIndex.noConfusion ShapeIndex.noConfusion
  cases collection with
  | scalar => exact False.elim (notScalar rfl)
  | vector =>
    cases values.shape result <;> simp [ShapeIndex.JoinResult, known]
    simpa using vectorOnly
  | column =>
    cases values.shape result <;> simp [ShapeIndex.JoinResult, known]
    simpa using columnOnly

theorem IndexConstraint.select_noncolumn (context : PolicyContext) (values : IndexValuation shapes presences)
    (result : Fin presences) (shape : Fin shapes) (column other : Fin presences)
    (excluded : values.shape shape ≠ .column) :
    (IndexConstraint.select result shape column other).Holds context values ↔
      values.optional result = values.optional other := by
  simp [IndexConstraint.Holds, excluded]

theorem IndexConstraint.select_excludes_other (context : PolicyContext)
    (values : IndexValuation shapes presences) (result : Fin presences)
    (shape : Fin shapes) (column other : Fin presences)
    (different : values.optional result ≠ values.optional other) :
    (IndexConstraint.select result shape column other).Holds context values ↔
      values.shape shape = .column ∧ values.optional result = values.optional column := by
  by_cases isColumn : values.shape shape = .column <;>
    simp [IndexConstraint.Holds, isColumn, different]

theorem IndexConstraint.select_excludes_column (context : PolicyContext)
    (values : IndexValuation shapes presences) (result : Fin presences)
    (shape : Fin shapes) (column other : Fin presences)
    (different : values.optional result ≠ values.optional column) :
    (IndexConstraint.select result shape column other).Holds context values ↔
      values.shape shape ≠ .column ∧ values.optional result = values.optional other := by
  by_cases isColumn : values.shape shape = .column <;>
    simp [IndexConstraint.Holds, isColumn, different]

theorem IndexConstraint.select_same_branches (context : PolicyContext)
    (values : IndexValuation shapes presences) (result : Fin presences)
    (shape : Fin shapes) (column other : Fin presences)
    (same : values.optional column = values.optional other) :
    (IndexConstraint.select result shape column other).Holds context values ↔
      values.optional result = values.optional other := by
  simp [IndexConstraint.Holds, same]

-- Indices introduced by a scalar reduction that returns a value only
-- when there is a present input, as in Builtins.reduction_presence.
structure ReductionIndices (shapes presences : Nat) where
  inputShape : Fin shapes
  resultShape : Fin shapes
  inputPresence : Fin presences
  resultPresence : Fin presences
  scopeEmpty : Fin presences
  vectorEmpty : Fin presences
  inputEmpty : Fin presences

def ReductionIndices.constraints (indices : ReductionIndices shapes presences) (policy : PolicyDemand) :
    List (IndexConstraint shapes presences) :=
  [.allows indices.inputShape [.vector, .column],
    .allows indices.resultShape [.scalar],
    .presence indices.vectorEmpty true,
    .select indices.inputEmpty indices.inputShape indices.scopeEmpty indices.vectorEmpty,
    .presenceJoin indices.resultPresence [indices.inputPresence, indices.inputEmpty],
    .policy indices.inputPresence policy]

theorem ReductionIndices.constraints_iff (indices : ReductionIndices shapes presences)
    (context : PolicyContext) (policy : PolicyDemand) (values : IndexValuation shapes presences) :
    (∀ constraint ∈ indices.constraints policy, constraint.Holds context values) ↔
      (values.shape indices.inputShape = .vector ∨ values.shape indices.inputShape = .column) ∧
      values.shape indices.resultShape = .scalar ∧
      values.optional indices.vectorEmpty = true ∧
      values.optional indices.inputEmpty =
        (if values.shape indices.inputShape = .column then values.optional indices.scopeEmpty else true) ∧
      values.optional indices.resultPresence =
        (values.optional indices.inputPresence ||
          if values.shape indices.inputShape = .column then values.optional indices.scopeEmpty else true) ∧
      (∃ selected, Term.decide context
        (policy, if values.optional indices.inputPresence then .optional else .required) = .ok selected) := by
  have decide_iff : ∀ verdict : Except PolicyError MissingPolicy,
      verdict.toOption.isSome = true ↔ ∃ selected, verdict = .ok selected := by
    intro verdict
    cases verdict <;> simp [Except.toOption]
  simp only [ReductionIndices.constraints, List.forall_mem_cons]
  simp [IndexConstraint.Holds, decide_iff]
  intro _ _ empty
  by_cases column : values.shape indices.inputShape = .column <;>
    simp [column, empty] <;> intro selected <;> simp [selected]

-- Demand for a required reduction result flows backwards through both
-- the presence join and the scope selection.
theorem ReductionIndices.required_iff (indices : ReductionIndices shapes presences)
    (context : PolicyContext) (policy : PolicyDemand) (values : IndexValuation shapes presences)
    (valid : ∀ constraint ∈ indices.constraints policy, constraint.Holds context values) :
    values.optional indices.resultPresence = false ↔
      values.optional indices.inputPresence = false ∧
      values.shape indices.inputShape = .column ∧ values.optional indices.scopeEmpty = false := by
  obtain ⟨_, _, _, _, result, _⟩ := (indices.constraints_iff context policy values).mp valid
  rw [result]
  by_cases column : values.shape indices.inputShape = .column <;> simp [column]

private def assignments (domain : List α) : (n : Nat) → List (Fin n → α)
  | 0 => [Fin.elim0]
  | n + 1 => domain.flatMap fun head => (assignments domain n).map (Fin.cases head)

private theorem mem_assignments (domain : List α) (complete : ∀ x, x ∈ domain)
    (n : Nat) (values : Fin n → α) : values ∈ assignments domain n := by
  induction n with
  | zero =>
    simp only [assignments, List.mem_singleton]
    funext index
    exact index.elim0
  | succ n ih =>
    apply List.mem_flatMap.mpr
    refine ⟨values 0, complete _, List.mem_map.mpr ⟨fun i => values i.succ, ih _, ?_⟩⟩
    funext index
    exact Fin.cases rfl (fun _ => rfl) index

private def IndexValuation.enumerate (shapes presences : Nat) : List (IndexValuation shapes presences) :=
  (assignments [.scalar, .vector, .column] shapes).flatMap fun shape =>
    (assignments [false, true] presences).map fun optional => ⟨shape, optional⟩

private theorem IndexValuation.mem_enumerate (values : IndexValuation shapes presences) :
    values ∈ enumerate shapes presences := by
  apply List.mem_flatMap.mpr
  refine ⟨values.shape, mem_assignments _ (fun shape => by cases shape <;> simp) _ _,
    List.mem_map.mpr ⟨values.optional, mem_assignments _ (fun b => by cases b <;> simp) _ _, rfl⟩⟩

def IndexConstraint.solve (context : PolicyContext) (constraints : List (IndexConstraint shapes presences)) :
    List (IndexValuation shapes presences) :=
  (IndexValuation.enumerate shapes presences).filter fun values =>
    constraints.all fun constraint => decide (constraint.Holds context values)

theorem IndexConstraint.mem_solve (context : PolicyContext) (constraints : List (IndexConstraint shapes presences))
    (values : IndexValuation shapes presences) :
    values ∈ solve context constraints ↔ ∀ constraint ∈ constraints, constraint.Holds context values := by
  simp [solve, values.mem_enumerate, List.all_eq_true]

-- Restricting to a lexical valuation comes before projecting the interface.
-- Internal variables may have several assignments for one interface.
def IndexConstraint.instances (context : PolicyContext) (constraints : List (IndexConstraint shapes presences))
    (lexical : IndexValuation shapes presences → Bool) (interface : IndexValuation shapes presences → α) :
    List α :=
  ((solve context constraints).filter lexical).map interface

theorem IndexConstraint.mem_instances (context : PolicyContext)
    (constraints : List (IndexConstraint shapes presences))
    (lexical : IndexValuation shapes presences → Bool) (interface : IndexValuation shapes presences → α)
    (result : α) :
    result ∈ instances context constraints lexical interface ↔
      ∃ values, lexical values = true ∧ interface values = result ∧
        ∀ constraint ∈ constraints, constraint.Holds context values := by
  simp only [instances, List.mem_map, List.mem_filter, mem_solve]
  exact ⟨fun ⟨values, ⟨valid, fixed⟩, same⟩ => ⟨values, fixed, same, valid⟩,
    fun ⟨values, fixed, same, valid⟩ => ⟨values, ⟨valid, fixed⟩, same⟩⟩

theorem IndexConstraint.instances_congr (context : PolicyContext)
    (first second : List (IndexConstraint shapes presences))
    (same : ∀ constraint, constraint ∈ first ↔ constraint ∈ second)
    (lexical : IndexValuation shapes presences → Bool) (interface : IndexValuation shapes presences → α)
    (result : α) :
    result ∈ instances context first lexical interface ↔ result ∈ instances context second lexical interface := by
  simp only [mem_instances]
  constructor
  · intro ⟨values, fixed, equal, valid⟩
    exact ⟨values, fixed, equal, fun constraint member => valid constraint ((same constraint).mpr member)⟩
  · intro ⟨values, fixed, equal, valid⟩
    exact ⟨values, fixed, equal, fun constraint member => valid constraint ((same constraint).mp member)⟩

-- Both selections wait on an unknown shape in the local propagator.
-- Their conjunction still has no solution for any of the three shapes.
theorem IndexConstraint.opposite_selections_unsatisfiable (context : PolicyContext) :
    solve context ([.presence 1 false, .presence 2 true, .select 0 0 1 2, .select 0 0 2 1] :
      List (IndexConstraint 1 3)) = [] := by
  cases context
  rfl

-- Defaulting a collection to Vector here would reject the sole solution.
theorem IndexConstraint.selection_forces_column (context : PolicyContext) :
    (solve context ([.allows 0 [.vector, .column], .presence 0 false, .presence 1 true,
      .select 0 0 0 1] : List (IndexConstraint 1 2))).map (fun values => values.shape 0) = [.column] := by
  cases context
  rfl

private def optionalJoin : List (IndexConstraint 0 3) :=
  [.presence 0 true, .presenceJoin 0 [1, 2]]

private def optionalOn (left right : Bool) : IndexValuation 0 3 :=
  ⟨Fin.elim0, fun index => if index = 0 then true else if index = 1 then left else right⟩

theorem IndexConstraint.optional_join_no_least (context : PolicyContext) :
    ¬ ∃ least ∈ solve context optionalJoin,
      ∀ other ∈ solve context optionalJoin, ∀ index,
        least.optional index = true → other.optional index = true := by
  intro ⟨least, model, minimal⟩
  have hasModel (a b : Bool) (someOptional : (a || b) = true) :
      optionalOn a b ∈ solve context optionalJoin := by
    apply (mem_solve context optionalJoin _).mpr
    intro constraint member
    simp only [optionalJoin, List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl
    · rfl
    · cases a <;> cases b <;> first | rfl | cases someOptional
  have firstModel := hasModel false true rfl
  have secondModel := hasModel true false rfl
  have leftFalse : least.optional 1 = false := by
    cases equal : least.optional 1 with
    | false => rfl
    | true => cases minimal _ firstModel 1 equal
  have rightFalse : least.optional 2 = false := by
    cases equal : least.optional 2 with
    | false => rfl
    | true => cases minimal _ secondModel 2 equal
  have valid := (mem_solve context optionalJoin least).mp model
  have required := valid (.presence 0 true) (by simp [optionalJoin])
  have joined := valid (.presenceJoin 0 [1, 2]) (by simp [optionalJoin])
  simp [IndexConstraint.Holds, leftFalse, rightFalse] at required joined
  exact Bool.noConfusion (required.symm.trans joined)

inductive VectorRepresentation where
  | direct
  | wrapped
  deriving DecidableEq

def VectorRepresentation.shape : VectorRepresentation → ShapeIndex
  | .direct => .vector
  | .wrapped => .scalar

-- A direct vector unifies the element types. A wrapped vector unifies the
-- scalar's base with a nested vector and fixes its outer presence.
def VectorRepresentation.candidates (domain : List ShapeIndex) : List VectorRepresentation :=
  [.direct, .wrapped].filter fun repr => decide (repr.shape ∈ domain)

theorem VectorRepresentation.mem_candidates (domain : List ShapeIndex) (repr : VectorRepresentation) :
    repr ∈ candidates domain ↔ repr.shape ∈ domain := by
  cases repr <;> simp [candidates, shape] <;> exact ⟨of_decide_eq_true, decide_eq_true⟩

theorem VectorRepresentation.restrict_candidates (domain allowed : List ShapeIndex) :
    (candidates domain).filter (fun repr => decide (repr.shape ∈ allowed)) =
      candidates (domain.filter (fun shape => decide (shape ∈ allowed))) := by
  simp [candidates, List.filter_filter, List.mem_filter, Bool.and_comm]

theorem VectorRepresentation.scalar_after_vector :
    (candidates [.scalar, .vector, .column]).filter (fun repr => decide (repr.shape = .scalar)) = [.wrapped] := rfl

-- Index choices can determine which value-type equalities apply. Keeping
-- those equalities guarded avoids committing the type substitution early.
structure IndexedTypeEquation (shapes presences : Nat) where
  when : List (IndexConstraint shapes presences)
  equation : TypeEquation

structure IndexedTypeProblem (shapes presences : Nat) where
  constraints : List (IndexConstraint shapes presences)
  equations : List (IndexedTypeEquation shapes presences)

def IndexedTypeProblem.active (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (values : IndexValuation shapes presences) : List TypeEquation :=
  (problem.equations.filter fun entry => entry.when.all fun premise =>
    decide (premise.Holds context values)).map IndexedTypeEquation.equation

def IndexedTypeProblem.Admits (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (values : IndexValuation shapes presences) (assignment : TypeAssignment) : Prop :=
  (∀ constraint ∈ problem.constraints, constraint.Holds context values) ∧
    ∀ entry ∈ problem.equations,
      (∀ premise ∈ entry.when, premise.Holds context values) → entry.equation.Holds assignment

theorem IndexedTypeProblem.admits_iff (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (values : IndexValuation shapes presences) (assignment : TypeAssignment) :
    problem.Admits context values assignment ↔
      values ∈ IndexConstraint.solve context problem.constraints ∧
        ∀ equation ∈ problem.active context values, equation.Holds assignment := by
  have active_iff (equation : TypeEquation) :
      equation ∈ problem.active context values ↔
        ∃ entry ∈ problem.equations,
          (∀ premise ∈ entry.when, premise.Holds context values) ∧ entry.equation = equation := by
    simp only [active, List.mem_map, List.mem_filter, List.all_eq_true, decide_eq_true_eq]
    exact ⟨fun ⟨entry, ⟨member, holds⟩, eq⟩ => ⟨entry, member, holds, eq⟩,
      fun ⟨entry, member, holds, eq⟩ => ⟨entry, ⟨member, holds⟩, eq⟩⟩
  constructor
  · intro ⟨valid, equations⟩
    refine ⟨(IndexConstraint.mem_solve _ _ _).mpr valid, ?_⟩
    intro equation member
    obtain ⟨entry, inProblem, holds, equal⟩ := (active_iff equation).mp member
    rw [← equal]
    exact equations entry inProblem holds
  · intro ⟨valid, equations⟩
    exact ⟨(IndexConstraint.mem_solve _ _ _).mp valid,
      fun entry member holds => equations _ ((active_iff _).mpr ⟨entry, member, holds, rfl⟩)⟩

-- Keep each branch's result, including fuel exhaustion. An unfinished
-- search cannot silently remove a branch from the residual family.
abbrev IndexedTypeProblem.Branch (problem : IndexedTypeProblem shapes presences) (context : PolicyContext) :=
  Σ values : IndexValuation shapes presences,
    Except UnificationError (SolvedEquations (problem.active context values))

def IndexedTypeProblem.solve (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (fuel : Nat) : List (problem.Branch context) :=
  (IndexConstraint.solve context problem.constraints).map fun values =>
    ⟨values, solveTypeEquations fuel (problem.active context values)⟩

theorem IndexedTypeProblem.mem_branch (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (fuel : Nat) (values : IndexValuation shapes presences)
    (result : Except UnificationError (SolvedEquations (problem.active context values))) :
    (⟨values, result⟩ : problem.Branch context) ∈ problem.solve context fuel ↔
      values ∈ IndexConstraint.solve context problem.constraints ∧
        solveTypeEquations fuel (problem.active context values) = result := by
  rw [solve, List.mem_map]
  constructor
  · intro ⟨chosen, valid, equal⟩
    have same : chosen = values := congrArg Sigma.fst equal
    subst chosen
    cases equal
    exact ⟨valid, rfl⟩
  · intro ⟨valid, same⟩
    exact ⟨values, valid, by rw [same]⟩

theorem IndexedTypeProblem.branch_sound (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (fuel : Nat) (values : IndexValuation shapes presences)
    (solved : SolvedEquations (problem.active context values))
    (member : (⟨values, .ok solved⟩ : problem.Branch context) ∈ problem.solve context fuel) :
    problem.Admits context values solved.assignment :=
  (problem.admits_iff context values solved.assignment).mpr
    ⟨((problem.mem_branch context fuel values (.ok solved)).mp member).1, solved.sound⟩

theorem IndexedTypeProblem.branch_principal (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (fuel : Nat) (values : IndexValuation shapes presences)
    (solved : SolvedEquations (problem.active context values))
    (member : (⟨values, .ok solved⟩ : problem.Branch context) ∈ problem.solve context fuel)
    (other : TypeAssignment) (admissible : problem.Admits context values other) :
    ∀ name, (solved.assignment name).substitute other = other name :=
  solveTypeEquations_mostGeneral fuel _ solved
    ((problem.mem_branch context fuel values (.ok solved)).mp member).2 other
    ((problem.admits_iff context values other).mp admissible).2

theorem IndexedTypeProblem.branch_complete (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (values : IndexValuation shapes presences)
    (other : TypeAssignment) (admissible : problem.Admits context values other) :
    ∃ bound, ∀ fuel ≥ bound, ∃ solved : SolvedEquations (problem.active context values),
      (⟨values, .ok solved⟩ : problem.Branch context) ∈ problem.solve context fuel := by
  obtain ⟨indices, equations⟩ := (problem.admits_iff context values other).mp admissible
  obtain ⟨bound, enough⟩ := solveTypeEquations_complete _ other equations
  refine ⟨bound, fun fuel large => ?_⟩
  obtain ⟨solved, accepted⟩ := enough fuel large
  exact ⟨solved, (problem.mem_branch context fuel values (.ok solved)).mpr ⟨indices, accepted⟩⟩

theorem IndexedTypeProblem.principal_family (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (values : IndexValuation shapes presences) (assignment : TypeAssignment) :
    problem.Admits context values assignment ↔
      ∃ bound, ∀ fuel ≥ bound, ∃ solved : SolvedEquations (problem.active context values),
        (⟨values, .ok solved⟩ : problem.Branch context) ∈ problem.solve context fuel ∧
        ∀ name, (solved.assignment name).substitute assignment = assignment name := by
  constructor
  · intro admissible
    obtain ⟨bound, complete⟩ := problem.branch_complete context values assignment admissible
    refine ⟨bound, fun fuel enough => ?_⟩
    obtain ⟨solved, member⟩ := complete fuel enough
    exact ⟨solved, member, problem.branch_principal context fuel values solved member assignment admissible⟩
  · intro ⟨bound, accepts⟩
    obtain ⟨solved, member, factor⟩ := accepts bound (Nat.le_refl _)
    apply (problem.admits_iff context values assignment).mpr
    have indices := ((problem.mem_branch context bound values (.ok solved)).mp member).1
    refine ⟨indices, ?_⟩
    intro equation active
    have holds := solved.sound equation active
    have specializes (type : Monotype) :
        (type.substitute solved.assignment).substitute assignment = type.substitute assignment := by
      rw [Monotype.substitute_comp]
      simp only [factor]
    exact (specializes equation.left).symm.trans
      ((congrArg (Monotype.substitute assignment) holds).trans (specializes equation.right))

-- The witness bound can be shared across every admissible index valuation.
-- In each valuation the search needs only one witness to bound its fuel.
theorem IndexedTypeProblem.uniform_complete (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) :
    ∃ bound, ∀ fuel ≥ bound, ∀ values (assignment : TypeAssignment),
      problem.Admits context values assignment →
      ∃ solved : SolvedEquations (problem.active context values),
        (⟨values, .ok solved⟩ : problem.Branch context) ∈ problem.solve context fuel ∧
        ∀ name, (solved.assignment name).substitute assignment = assignment name := by
  classical
  have coverage (choices : List (IndexValuation shapes presences)) :
      ∃ bound, ∀ fuel ≥ bound, ∀ values ∈ choices,
        (∃ assignment, problem.Admits context values assignment) →
        ∃ solved : SolvedEquations (problem.active context values),
          (⟨values, .ok solved⟩ : problem.Branch context) ∈ problem.solve context fuel := by
    induction choices with
    | nil => exact ⟨0, by simp⟩
    | cons head tail ih =>
      obtain ⟨tailBound, coversTail⟩ := ih
      by_cases admissible : ∃ assignment, problem.Admits context head assignment
      · obtain ⟨witness, valid⟩ := admissible
        obtain ⟨headBound, coversHead⟩ := problem.branch_complete context head witness valid
        refine ⟨max headBound tailBound, ?_⟩
        intro fuel enough values member hasSolution
        rcases List.mem_cons.mp member with rfl | inTail
        · exact coversHead fuel (Nat.le_trans (Nat.le_max_left _ _) enough)
        · exact coversTail fuel (Nat.le_trans (Nat.le_max_right _ _) enough) values inTail hasSolution
      · refine ⟨tailBound, ?_⟩
        intro fuel enough values member hasSolution
        rcases List.mem_cons.mp member with rfl | inTail
        · exact False.elim (admissible hasSolution)
        · exact coversTail fuel enough values inTail hasSolution
  obtain ⟨bound, all⟩ := coverage (IndexConstraint.solve context problem.constraints)
  refine ⟨bound, ?_⟩
  intro fuel enough values assignment admitted
  have indices := ((problem.admits_iff context values assignment).mp admitted).1
  obtain ⟨solved, member⟩ := all fuel enough values indices ⟨assignment, admitted⟩
  exact ⟨solved, member, problem.branch_principal context fuel values solved member assignment admitted⟩

def IndexedTypeProblem.solveTotal (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) : List (problem.Branch context) :=
  (IndexConstraint.solve context problem.constraints).map fun values =>
    ⟨values, solveTypeEquationsTotal (problem.active context values)⟩

theorem IndexedTypeProblem.solveTotal_eq (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) :
    ∃ bound, ∀ fuel ≥ bound, problem.solve context fuel = problem.solveTotal context := by
  have commonBound (choices : List (IndexValuation shapes presences)) :
      ∃ bound, ∀ fuel ≥ bound, ∀ values ∈ choices,
        solveTypeEquations fuel (problem.active context values) =
          solveTypeEquationsTotal (problem.active context values) := by
    induction choices with
    | nil => exact ⟨0, by simp⟩
    | cons head tail ih =>
      obtain ⟨firstBound, _, first⟩ := solveTypeEquationsTotal_eq (problem.active context head)
      obtain ⟨tailBound, rest⟩ := ih
      refine ⟨max firstBound tailBound, ?_⟩
      intro fuel enough values member
      rcases List.mem_cons.mp member with rfl | inTail
      · exact first fuel (Nat.le_trans (Nat.le_max_left _ _) enough)
      · exact rest fuel (Nat.le_trans (Nat.le_max_right _ _) enough) values inTail
  obtain ⟨bound, stable⟩ := commonBound (IndexConstraint.solve context problem.constraints)
  refine ⟨bound, fun fuel enough => ?_⟩
  unfold solve solveTotal
  apply List.map_congr_left
  intro values member
  rw [stable fuel enough values member]

theorem IndexedTypeProblem.solveTotal_principal (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (values : IndexValuation shapes presences) (assignment : TypeAssignment) :
    problem.Admits context values assignment ↔
      ∃ solved : SolvedEquations (problem.active context values),
        (⟨values, .ok solved⟩ : problem.Branch context) ∈ problem.solveTotal context ∧
        ∀ name, (solved.assignment name).substitute assignment = assignment name := by
  obtain ⟨bound, settled⟩ := problem.solveTotal_eq context
  rw [problem.principal_family context values assignment]
  constructor
  · intro ⟨witnessBound, covers⟩
    let fuel := max bound witnessBound
    rw [← settled fuel (Nat.le_max_left _ _)]
    exact covers fuel (Nat.le_max_right _ _)
  · intro admits
    exact ⟨bound, fun fuel enough => (settled fuel enough).symm ▸ admits⟩

-- The two representations of a concrete vector impose different base
-- equations. A later scalar restriction retains the wrapped equation only.
private def vectorChoice : IndexedTypeProblem 1 0 :=
  let element := Ty.required .int
  ⟨[.allows 0 [.scalar, .vector], .allows 0 [.scalar]],
    [⟨[.allows 0 [.vector]], ⟨.variable 0, .cell element⟩⟩,
      ⟨[.allows 0 [.scalar]], ⟨.variable 0, .cell (.vector 2 element)⟩⟩]⟩

theorem IndexedTypeProblem.late_scalar_preserves_wrapped_solution :
    ∃ solved : SolvedEquations (vectorChoice.active {} ⟨fun _ => .scalar, Fin.elim0⟩),
      (⟨⟨fun _ => .scalar, Fin.elim0⟩, .ok solved⟩ : vectorChoice.Branch {}) ∈ vectorChoice.solve {} 1 ∧
        solved.assignment 0 = .cell (.vector 2 (.required .int)) := by
  let values : IndexValuation 1 0 := ⟨fun _ => .scalar, Fin.elim0⟩
  have indices : values ∈ IndexConstraint.solve {} vectorChoice.constraints := by
    apply (IndexConstraint.mem_solve _ _ _).mpr
    intro constraint member
    simp only [vectorChoice, List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl <;> simp [IndexConstraint.Holds, values]
  let assignment : TypeAssignment := fun n => if n = 0 then .cell (.vector 2 (.required .int)) else .variable n
  have checked : ∃ solved : SolvedEquations (vectorChoice.active {} values),
      solveTypeEquations 1 (vectorChoice.active {} values) = .ok solved ∧ solved.assignment = assignment :=
    ⟨_, rfl, rfl⟩
  obtain ⟨solved, accepted, same⟩ := checked
  exact ⟨solved, (vectorChoice.mem_branch {} 1 values (.ok solved)).mpr ⟨indices, accepted⟩,
    congrArg (fun replace : TypeAssignment => replace 0) same⟩

-- Erase proof witnesses and failures only after solving all guarded branches.
def IndexedTypeProblem.solutions (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) : List (IndexValuation shapes presences × TypeAssignment) :=
  (problem.solveTotal context).filterMap fun branch =>
    match branch.2 with
    | .ok solved => some (branch.1, solved.assignment)
    | .error _ => none

theorem IndexedTypeProblem.mem_solutions (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) (values : IndexValuation shapes presences) (principal : TypeAssignment) :
    (values, principal) ∈ problem.solutions context ↔
      ∃ solved : SolvedEquations (problem.active context values),
        (⟨values, .ok solved⟩ : problem.Branch context) ∈ problem.solveTotal context ∧
        solved.assignment = principal := by
  rw [solutions, List.mem_filterMap]
  constructor
  · rintro ⟨⟨indices, result⟩, member, same⟩
    cases result with
    | error => cases same
    | ok solved =>
      cases same
      exact ⟨solved, member, rfl⟩
  · rintro ⟨solved, member, rfl⟩
    exact ⟨⟨values, .ok solved⟩, member, rfl⟩

theorem IndexedTypeProblem.instance_sound (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) {values : IndexValuation shapes presences} {principal : TypeAssignment}
    (member : (values, principal) ∈ problem.solutions context) (replace : TypeAssignment) :
    problem.Admits context values (fun name => (principal name).substitute replace) := by
  obtain ⟨solved, found, rfl⟩ := (problem.mem_solutions context values principal).mp member
  obtain ⟨bound, stable⟩ := problem.solveTotal_eq context
  rw [← stable bound (Nat.le_refl _)] at found
  obtain ⟨indices, equations⟩ := (problem.admits_iff context values solved.assignment).mp
    (problem.branch_sound context bound values solved found)
  refine (problem.admits_iff context values _).mpr ⟨indices, ?_⟩
  intro equation active
  unfold TypeEquation.Holds
  rw [← Monotype.substitute_comp, ← Monotype.substitute_comp, equations equation active]

-- Project away internal variables only after instantiation. The lexical
-- environment and the visible interface can both observe shared indices.
theorem IndexedTypeProblem.projected_principal (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext)
    (lexical : IndexValuation shapes presences → TypeAssignment → Γ)
    (interface : IndexValuation shapes presences → TypeAssignment → τ)
    (given : ρ → Prop) (environment : ρ → Γ) (candidate : ρ → τ) :
    (∀ valuation, given valuation → ∃ values assignment,
      problem.Admits context values assignment ∧
      lexical values assignment = environment valuation ∧
      interface values assignment = candidate valuation) ↔
    (∀ valuation, given valuation → ∃ values principal, ∃ replace : TypeAssignment,
      (values, principal) ∈ problem.solutions context ∧
      let instanceOf := fun name => (principal name).substitute replace
      lexical values instanceOf = environment valuation ∧
      interface values instanceOf = candidate valuation) := by
  constructor
  · intro sound valuation valid
    obtain ⟨values, assignment, admitted, fixed, same⟩ := sound valuation valid
    obtain ⟨solved, member, factors⟩ := (problem.solveTotal_principal context values assignment).mp admitted
    refine ⟨values, solved.assignment, assignment,
      (problem.mem_solutions context values _).mpr ⟨solved, member, rfl⟩, ?_⟩
    dsimp only
    rw [funext factors]
    exact ⟨fixed, same⟩
  · intro instances valuation valid
    obtain ⟨values, principal, replace, member, fixed, same⟩ := instances valuation valid
    exact ⟨values, _, problem.instance_sound context member replace, fixed, same⟩

theorem IndexedTypeProblem.rejects_iff (problem : IndexedTypeProblem shapes presences)
    (context : PolicyContext) :
    problem.solutions context = [] ↔ ¬ ∃ values assignment, problem.Admits context values assignment := by
  constructor
  · rintro empty ⟨values, assignment, admitted⟩
    obtain ⟨solved, found, _⟩ := (problem.solveTotal_principal context values assignment).mp admitted
    have member := (problem.mem_solutions context values _).mpr ⟨solved, found, rfl⟩
    rw [empty] at member
    cases member
  · intro impossible
    cases result : problem.solutions context with
    | nil => rfl
    | cons head tail =>
      have member : (head.1, head.2) ∈ problem.solutions context := by rw [result]; exact List.mem_cons_self
      exact False.elim (impossible ⟨_, _, problem.instance_sound context member Monotype.variable⟩)

-- Reordering constraints can change the chosen unifier. Each surviving
-- branch still has a counterpart at the same indices, and the two
-- substitutions factor through one another on every type variable.
theorem IndexedTypeProblem.reordered_branches (first second : IndexedTypeProblem shapes presences)
    (context : PolicyContext)
    (constraints : ∀ c, c ∈ first.constraints ↔ c ∈ second.constraints)
    (equations : ∀ e, e ∈ first.equations ↔ e ∈ second.equations)
    {values : IndexValuation shapes presences} {left : TypeAssignment}
    (member : (values, left) ∈ first.solutions context) :
    ∃ right, (values, right) ∈ second.solutions context ∧
      (∀ name, (right name).substitute left = left name) ∧
      (∀ name, (left name).substitute right = right name) := by
  have equivalent (assignment : TypeAssignment) :
      first.Admits context values assignment ↔ second.Admits context values assignment := by
    simp only [Admits, constraints, equations]
  obtain ⟨l, found, rfl⟩ := (first.mem_solutions context values left).mp member
  obtain ⟨bound, stable⟩ := first.solveTotal_eq context
  rw [← stable bound (Nat.le_refl _)] at found
  have admitted := first.branch_sound context bound values l found
  obtain ⟨r, accepted, factors⟩ := (second.solveTotal_principal context values l.assignment).mp
    ((equivalent _).mp admitted)
  refine ⟨r.assignment, (second.mem_solutions context values _).mpr ⟨r, accepted, rfl⟩, factors, ?_⟩
  obtain ⟨otherBound, otherStable⟩ := second.solveTotal_eq context
  rw [← otherStable otherBound (Nat.le_refl _)] at accepted
  exact first.branch_principal context bound values l found r.assignment
    ((equivalent _).mpr (second.branch_sound context otherBound values r accepted))

structure IndexedRowEquation (shapes presences : Nat) where
  when : List (IndexConstraint shapes presences)
  equation : RowEquation

namespace IndexedRowEquation

def active (system : List (IndexedRowEquation shapes presences))
    (context : PolicyContext) (values : IndexValuation shapes presences) : List RowEquation :=
  (system.filter fun entry => entry.when.all fun premise =>
    decide (premise.Holds context values)).map IndexedRowEquation.equation

def Admits (system : List (IndexedRowEquation shapes presences))
    (problem : IndexedTypeProblem shapes presences) (context : PolicyContext)
    (values : IndexValuation shapes presences) (types : TypeAssignment) (rows : RowAssignment) : Prop :=
  problem.Admits context values types ∧ (∀ name, (rows name).Finite) ∧
    ∀ entry ∈ system,
      (∀ premise ∈ entry.when, premise.Holds context values) → entry.equation.Holds types rows

private theorem admits_iff (system : List (IndexedRowEquation shapes presences))
    (problem : IndexedTypeProblem shapes presences) (context : PolicyContext)
    (values : IndexValuation shapes presences) (types : TypeAssignment) (rows : RowAssignment) :
    Admits system problem context values types rows ↔
      values ∈ IndexConstraint.solve context problem.constraints ∧
      (∀ name, (rows name).Finite) ∧
      (∀ e ∈ problem.active context values, e.Holds types) ∧
      ∀ e ∈ active system context values, e.Holds types rows := by
  simp only [Admits, problem.admits_iff, active, List.forall_mem_map, List.mem_filter,
    List.all_eq_true, decide_eq_true_eq]
  grind

-- The row solver and ordinary solver share one substitution in each
-- surviving index branch. Different branches may expose different fields.
def solve (system : List (IndexedRowEquation shapes presences))
    (problem : IndexedTypeProblem shapes presences) (context : PolicyContext) :
    List (IndexValuation shapes presences × TypeAssignment) :=
  (IndexConstraint.solve context problem.constraints).filterMap fun values =>
    let equations := RowEquation.compile (active system context values) (problem.active context values)
    (solveTypeEquationsTotal equations).toOption.map fun result => (values, result.assignment)

private theorem mem_solve (system : List (IndexedRowEquation shapes presences))
    (problem : IndexedTypeProblem shapes presences) (context : PolicyContext)
    (values : IndexValuation shapes presences) (assignment : TypeAssignment) :
    (values, assignment) ∈ solve system problem context ↔
      values ∈ IndexConstraint.solve context problem.constraints ∧
      ∃ solved, solveTypeEquationsTotal (RowEquation.compile (active system context values)
        (problem.active context values)) = .ok solved ∧ solved.assignment = assignment := by
  rw [solve, List.mem_filterMap]
  constructor
  · rintro ⟨indices, member, found⟩
    obtain ⟨solved, accepted, equal⟩ := Option.map_eq_some_iff.mp found
    cases equal
    refine ⟨member, solved, ?_, rfl⟩
    cases result : solveTypeEquationsTotal
        (RowEquation.compile (active system context values) (problem.active context values)) <;>
      simp [result, Except.toOption] at accepted ⊢
    exact accepted
  · rintro ⟨member, solved, accepted, rfl⟩
    exact ⟨values, member, by simp [accepted, Except.toOption]⟩

theorem principal (system : List (IndexedRowEquation shapes presences))
    (problem : IndexedTypeProblem shapes presences) (context : PolicyContext)
    (values : IndexValuation shapes presences) (types : TypeAssignment) (rows : RowAssignment) :
    Admits system problem context values types rows ↔
      ∃ assignment, (values, assignment) ∈ solve system problem context ∧
        ∃ (replace : TypeAssignment) (extra : RowAssignment),
          (∀ name, (extra name).Finite) ∧ RowEquation.Outside (active system context values) extra ∧
          let raw := fun name => (assignment name).substitute replace
          RowEquation.projectTypes (active system context values) raw = types ∧
            RowEquation.extend (active system context values) raw extra = rows := by
  rw [admits_iff, RowEquation.principal]
  constructor
  · rintro ⟨indices, solved, accepted, factors⟩
    exact ⟨_, (mem_solve system problem context values _).mpr ⟨indices, solved, accepted, rfl⟩, factors⟩
  · rintro ⟨assignment, member, factors⟩
    obtain ⟨indices, solved, accepted, rfl⟩ := (mem_solve system problem context values assignment).mp member
    exact ⟨indices, solved, accepted, factors⟩

theorem solvable_iff (system : List (IndexedRowEquation shapes presences))
    (problem : IndexedTypeProblem shapes presences) (context : PolicyContext)
    (values : IndexValuation shapes presences) :
    (∃ assignment, (values, assignment) ∈ solve system problem context) ↔
      ∃ types rows, Admits system problem context values types rows := by
  constructor
  · rintro ⟨assignment, member⟩
    obtain ⟨indices, solved, accepted, _⟩ := (mem_solve system problem context values assignment).mp member
    obtain ⟨types, rows, valid⟩ := (RowEquation.solvable_iff _ _).mp ⟨solved, accepted⟩
    exact ⟨types, rows, (admits_iff _ _ _ _ _ _).mpr ⟨indices, valid⟩⟩
  · rintro ⟨types, rows, valid⟩
    obtain ⟨assignment, member, _⟩ := (principal _ _ _ _ _ _).mp valid
    exact ⟨assignment, member⟩

end IndexedRowEquation

end Rupam
