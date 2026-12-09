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

end Rupam
