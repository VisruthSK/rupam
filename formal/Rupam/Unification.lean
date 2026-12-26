import Rupam.Schemes

namespace Rupam

abbrev TypeAssignment := Nat → Monotype

structure TypeEquation where
  left : Monotype
  right : Monotype

abbrev TypeEquation.Holds (assignment : TypeAssignment) (equation : TypeEquation) : Prop :=
  equation.left.substitute assignment = equation.right.substitute assignment

structure SolvedEquations (equations : List TypeEquation) where
  assignment : TypeAssignment
  sound : ∀ equation ∈ equations, equation.Holds assignment

inductive UnificationError where
  | infiniteType (name : Nat)
  | incompatible (left right : Monotype)
  | unsolved
  | stepLimit

private def TypeAssignment.bind (previous : TypeAssignment) (name : Nat) (value : Monotype) :
    TypeAssignment :=
  fun input => (previous input).substitute (fun identifier =>
    if identifier = name then value else .variable identifier)

private def simplifyEquations :
    Nat → List TypeEquation → TypeAssignment → Except UnificationError TypeAssignment
  | _, [], assignment => .ok assignment
  | 0, _ :: _, _ => .error .stepLimit
  | fuel + 1, equation :: rest, assignment =>
    let left := equation.left.substitute assignment
    let right := equation.right.substitute assignment
    if left = right then simplifyEquations fuel rest assignment
    else
      match left, right with
      | .variable name, value | value, .variable name =>
        if value.variables.contains name then .error (.infiniteType name)
        else simplifyEquations fuel rest (assignment.bind name value)
      | .arrow a b, .arrow c d =>
        simplifyEquations fuel (⟨a, c⟩ :: ⟨b, d⟩ :: rest) assignment
      | _, _ => .error (.incompatible left right)

def checkTypeAssignment (equations : List TypeEquation) (assignment : TypeAssignment) :
    Except UnificationError (SolvedEquations equations) :=
  if accepted : equations.all (fun equation => decide (equation.Holds assignment)) = true then
    .ok ⟨assignment, fun equation member =>
      of_decide_eq_true (List.all_eq_true.mp accepted equation member)⟩
  else .error .unsolved

theorem checkTypeAssignment_succeeds_iff (equations : List TypeEquation)
    (assignment : TypeAssignment) :
    (∃ result, checkTypeAssignment equations assignment = .ok result) ↔
      ∀ equation ∈ equations, equation.Holds assignment := by
  constructor
  · intro ⟨result, checked⟩
    unfold checkTypeAssignment at checked
    split at checked
    · rename_i accepted
      exact fun equation member => of_decide_eq_true (List.all_eq_true.mp accepted equation member)
    · cases checked
  · intro valid
    have accepted : equations.all (fun equation => decide (equation.Holds assignment)) = true :=
      List.all_eq_true.mpr (fun equation member => decide_eq_true (valid equation member))
    exact ⟨⟨assignment, valid⟩, by simp [checkTypeAssignment, accepted]⟩

-- The search can fail or run out of steps. Every accepted substitution is
-- checked against all original equations, including ones simplified away.
def solveTypeEquations (fuel : Nat) (equations : List TypeEquation) :
    Except UnificationError (SolvedEquations equations) := do
  let candidate ← simplifyEquations fuel equations Monotype.variable
  checkTypeAssignment equations candidate

theorem Monotype.substitute_comp (type : Monotype) (first second : TypeAssignment) :
    (type.substitute first).substitute second =
      type.substitute (fun name => (first name).substitute second) := by
  induction type <;> simp_all [Monotype.substitute]

private def TypeAssignment.FixedOn (assignment : TypeAssignment) (type : Monotype) : Prop :=
  ∀ name ∈ type.variables, assignment name = .variable name

-- Every variable remaining in a normalized type is fixed by the current
-- substitution. Decomposing arrows can therefore enqueue their components
-- without applying earlier bindings twice.
private def TypeAssignment.Stable (assignment : TypeAssignment) : Prop :=
  ∀ name, assignment.FixedOn (assignment name)

private theorem TypeAssignment.fixedOn_substitute (assignment : TypeAssignment)
    (stable : assignment.Stable) (type : Monotype) :
    assignment.FixedOn (type.substitute assignment) := by
  induction type with
  | «variable» name => exact stable name
  | cell type => simp [TypeAssignment.FixedOn, Monotype.substitute, Monotype.variables]
  | arrow _ _ left right =>
    intro name member
    rcases List.mem_append.mp member with member | member
    · exact left name member
    · exact right name member

private theorem TypeAssignment.bind_stable (current : TypeAssignment) (stable : current.Stable)
    (name : Nat) (value : Monotype) (fixed : current.FixedOn value)
    (occurs : name ∉ value.variables) : (current.bind name value).Stable := by
  let single : TypeAssignment := fun id => if id = name then value else .variable id
  have avoids : ∀ type, current.FixedOn type → ∀ id ∈ (type.substitute single).variables,
      current id = .variable id ∧ id ≠ name := by
    intro type
    induction type with
    | «variable» old =>
      intro unchanged id member
      by_cases same : old = name
      · subst old
        change id ∈ (if name = name then value else Monotype.variable name).variables at member
        have inValue : id ∈ value.variables := by simpa using member
        exact ⟨fixed id inValue, fun eq => occurs (eq ▸ inValue)⟩
      · have eq : id = old := by
          simpa [Monotype.substitute, single, same, Monotype.variables] using member
        subst id
        exact ⟨unchanged old (by simp [Monotype.variables]), same⟩
    | cell type => simp [Monotype.substitute, Monotype.variables]
    | arrow left right leftIH rightIH =>
      intro unchanged id member
      rcases List.mem_append.mp member with member | member
      · exact leftIH (fun n m => unchanged n (List.mem_append_left _ m)) id member
      · exact rightIH (fun n m => unchanged n (List.mem_append_right _ m)) id member
  intro input id member
  obtain ⟨unchanged, different⟩ := avoids (current input) (stable input) id member
  simp [TypeAssignment.bind, unchanged, Monotype.substitute, different]

private theorem bind_factors (current extension : TypeAssignment) (name : Nat)
    (value : Monotype) (agrees : extension name = value.substitute extension) (input : Nat) :
    ((current.bind name value) input).substitute extension =
      (current input).substitute extension := by
  unfold TypeAssignment.bind
  rw [Monotype.substitute_comp]
  congr 1
  funext identifier
  by_cases same : identifier = name
  · subst identifier
    simp [agrees]
  · simp [same, Monotype.substitute]

private theorem simplifyEquations_factors (fuel : Nat) (pending : List TypeEquation)
    (current candidate extension : TypeAssignment) (stable : current.Stable)
    (accepted : simplifyEquations fuel pending current = .ok candidate)
    (valid : ∀ equation ∈ pending,
      equation.Holds (fun name => (current name).substitute extension)) :
    ∀ name, (candidate name).substitute extension = (current name).substitute extension := by
  induction fuel generalizing pending current with
  | zero =>
    cases pending with
    | nil =>
      cases accepted
      intro name
      rfl
    | cons equation rest => cases accepted
  | succ fuel smaller =>
    cases pending with
    | nil =>
      cases accepted
      intro name
      rfl
    | cons equation rest =>
      have head := valid equation (by simp)
      change equation.left.substitute _ = equation.right.substitute _ at head
      rw [← Monotype.substitute_comp, ← Monotype.substitute_comp] at head
      have leftFixed := current.fixedOn_substitute stable equation.left
      have rightFixed := current.fixedOn_substitute stable equation.right
      have tail := fun item member => valid item (List.mem_cons_of_mem equation member)
      unfold simplifyEquations at accepted
      dsimp only at accepted
      split at accepted
      · exact smaller rest current stable accepted tail
      · split at accepted
        next _ _ name normalizedLeft =>
          rw [normalizedLeft] at head
          let value := equation.right.substitute current
          split at accepted
          · cases accepted
          · rename_i missing
            have stays := current.bind_stable stable name value rightFixed (by simpa using missing)
            have factors := bind_factors current extension name value head
            intro input
            refine (smaller rest (current.bind name value) stays accepted ?_ input).trans (factors input)
            simpa only [factors] using tail
        next _ _ name normalizedRight _ =>
          rw [normalizedRight] at head
          let value := equation.left.substitute current
          split at accepted
          · cases accepted
          · rename_i missing
            have stays := current.bind_stable stable name value leftFixed (by simpa using missing)
            have factors := bind_factors current extension name value head.symm
            intro input
            refine (smaller rest (current.bind name value) stays accepted ?_ input).trans (factors input)
            simpa only [factors] using tail
        next a b c d normalizedLeft normalizedRight =>
          rw [normalizedLeft, normalizedRight] at head
          rw [normalizedLeft] at leftFixed
          rw [normalizedRight] at rightFixed
          have components := Monotype.arrow.inj head
          have leftInput := a.substitute_unchanged current
            (fun n m => leftFixed n (List.mem_append_left _ m))
          have leftOutput := b.substitute_unchanged current
            (fun n m => leftFixed n (List.mem_append_right _ m))
          have rightInput := c.substitute_unchanged current
            (fun n m => rightFixed n (List.mem_append_left _ m))
          have rightOutput := d.substitute_unchanged current
            (fun n m => rightFixed n (List.mem_append_right _ m))
          apply smaller _ current stable accepted
          intro item member
          simp only [List.mem_cons] at member
          rcases member with rfl | rfl | member
          · change a.substitute _ = c.substitute _
            rw [← Monotype.substitute_comp, ← Monotype.substitute_comp, leftInput, rightInput]
            exact components.1
          · change b.substitute _ = d.substitute _
            rw [← Monotype.substitute_comp, ← Monotype.substitute_comp, leftOutput, rightOutput]
            exact components.2
          · exact tail item member
        next => cases accepted

private abbrev TypeAssignment.thenApply (first second : TypeAssignment) : TypeAssignment :=
  fun name => (first name).substitute second

private theorem simplifyEquations_sound (fuel : Nat) (pending : List TypeEquation)
    (current candidate : TypeAssignment) (stable : current.Stable)
    (accepted : simplifyEquations fuel pending current = .ok candidate) :
    (∃ extension, candidate = current.thenApply extension) ∧
      ∀ equation ∈ pending, equation.Holds candidate := by
  induction fuel generalizing pending current with
  | zero =>
    cases pending with
    | nil =>
      cases accepted
      exact ⟨⟨Monotype.variable, funext fun name =>
        (candidate name).substitute_unchanged _ (fun _ _ => rfl) |>.symm⟩, by simp⟩
    | cons equation rest => cases accepted
  | succ fuel smaller =>
    cases pending with
    | nil =>
      cases accepted
      exact ⟨⟨Monotype.variable, funext fun name =>
        (candidate name).substitute_unchanged _ (fun _ _ => rfl) |>.symm⟩, by simp⟩
    | cons equation rest =>
      have finish (extension : TypeAssignment) (after : candidate = current.thenApply extension)
          (head : (equation.left.substitute current).substitute extension =
            (equation.right.substitute current).substitute extension)
          (tail : ∀ item ∈ rest, item.Holds candidate) :
          (∃ extension, candidate = current.thenApply extension) ∧
            ∀ item ∈ equation :: rest, item.Holds candidate := by
        refine ⟨⟨extension, after⟩, ?_⟩
        intro item member
        rcases List.mem_cons.mp member with rfl | member
        · change item.left.substitute candidate = item.right.substitute candidate
          rw [after, ← Monotype.substitute_comp, ← Monotype.substitute_comp]
          exact head
        · exact tail item member
      have bound (name : Nat) (value : Monotype) (fixed : current.FixedOn value)
          (missing : name ∉ value.variables)
          (step : simplifyEquations fuel rest (current.bind name value) = .ok candidate) :
          ∃ extension, candidate = current.thenApply extension ∧
            extension name = value.substitute extension ∧ (∀ item ∈ rest, item.Holds candidate) := by
        obtain ⟨⟨extra, after⟩, tail⟩ :=
          smaller rest (current.bind name value) (current.bind_stable stable name value fixed missing) step
        let single : TypeAssignment := fun id => if id = name then value else .variable id
        let extension := single.thenApply extra
        have unchanged := value.substitute_unchanged single (fun id member => by
          have different : id ≠ name := fun same => missing (same ▸ member)
          simp [single, different])
        refine ⟨extension, ?_, ?_, tail⟩
        · rw [after]
          funext id
          exact Monotype.substitute_comp (current id) single extra
        · change (single name).substitute extra = value.substitute extension
          rw [← Monotype.substitute_comp, unchanged]
          simp [single]
      have leftFixed := current.fixedOn_substitute stable equation.left
      have rightFixed := current.fixedOn_substitute stable equation.right
      unfold simplifyEquations at accepted
      dsimp only at accepted
      split at accepted
      · rename_i same
        obtain ⟨⟨extension, after⟩, tail⟩ := smaller rest current stable accepted
        exact finish extension after (congrArg (Monotype.substitute extension) same) tail
      · split at accepted
        next _ _ name normalizedLeft =>
          split at accepted
          · cases accepted
          · rename_i missing
            obtain ⟨extension, after, head, tail⟩ :=
              bound name _ rightFixed (by simpa using missing) accepted
            apply finish extension after _ tail
            rw [normalizedLeft]
            exact head
        next _ _ name normalizedRight _ =>
          split at accepted
          · cases accepted
          · rename_i missing
            obtain ⟨extension, after, head, tail⟩ :=
              bound name _ leftFixed (by simpa using missing) accepted
            apply finish extension after _ tail
            rw [normalizedRight]
            exact head.symm
        next a b c d normalizedLeft normalizedRight =>
          obtain ⟨⟨extension, after⟩, solved⟩ := smaller _ current stable accepted
          have agrees (type : Monotype) (fixed : current.FixedOn type) :
              type.substitute candidate = type.substitute extension := by
            rw [after, ← Monotype.substitute_comp, type.substitute_unchanged current fixed]
          rw [normalizedLeft] at leftFixed
          rw [normalizedRight] at rightFixed
          have input := solved ⟨a, c⟩ List.mem_cons_self
          have output := solved ⟨b, d⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
          change a.substitute candidate = c.substitute candidate at input
          change b.substitute candidate = d.substitute candidate at output
          rw [agrees a (fun n m => leftFixed n (List.mem_append_left _ m)),
            agrees c (fun n m => rightFixed n (List.mem_append_left _ m))] at input
          rw [agrees b (fun n m => leftFixed n (List.mem_append_right _ m)),
            agrees d (fun n m => rightFixed n (List.mem_append_right _ m))] at output
          apply finish extension after _ (fun item member => solved item
            (List.mem_cons_of_mem _ (List.mem_cons_of_mem _ member)))
          rw [normalizedLeft, normalizedRight]
          simp only [Monotype.substitute, input, output]
        next => cases accepted

private theorem Monotype.substitute_size_ge (type : Monotype) (assignment : TypeAssignment)
    (name : Nat) (occurs : name ∈ type.variables) :
    sizeOf (assignment name) ≤ sizeOf (type.substitute assignment) := by
  induction type with
  | «variable» id =>
    have same : name = id := by simpa [Monotype.variables] using occurs
    subst id
    exact Nat.le_refl _
  | cell type => simp [Monotype.variables] at occurs
  | arrow left right leftIH rightIH =>
    rcases List.mem_append.mp occurs with occurs | occurs
    · have bound := leftIH occurs
      simp only [Monotype.substitute, Monotype.arrow.sizeOf_spec]
      omega
    · have bound := rightIH occurs
      simp only [Monotype.substitute, Monotype.arrow.sizeOf_spec]
      omega

private theorem Monotype.occurs_rejects (type : Monotype) (other : TypeAssignment) (name : Nat)
    (occurs : name ∈ type.variables) (different : type ≠ .variable name) :
    other name ≠ type.substitute other := by
  cases type with
  | «variable» id =>
    have same : name = id := by simpa [Monotype.variables] using occurs
    subst id
    exact False.elim (different rfl)
  | cell type => simp [Monotype.variables] at occurs
  | arrow left right =>
    intro equal
    have sizes := congrArg sizeOf equal
    simp only [Monotype.substitute, Monotype.arrow.sizeOf_spec] at sizes
    rcases List.mem_append.mp occurs with occurs | occurs
    · have bound := left.substitute_size_ge other name occurs
      omega
    · have bound := right.substitute_size_ge other name occurs
      omega

-- The size of the pending equations under any witness solution bounds
-- the remaining search. Binding preserves this interpretation of the tail.
private noncomputable def equationWeight (assignment : TypeAssignment) (equation : TypeEquation) : Nat :=
  1 + sizeOf (equation.left.substitute assignment) + sizeOf (equation.right.substitute assignment)

private noncomputable def pendingWeight (assignment : TypeAssignment) : List TypeEquation → Nat
  | [] => 0
  | equation :: tail => equationWeight assignment equation + pendingWeight assignment tail

private theorem simplifyEquations_complete (fuel : Nat) (pending : List TypeEquation)
    (current extension : TypeAssignment) (stable : current.Stable)
    (valid : ∀ equation ∈ pending, equation.Holds (current.thenApply extension))
    (enough : pendingWeight (current.thenApply extension) pending ≤ fuel) :
    ∃ candidate, simplifyEquations fuel pending current = .ok candidate := by
  induction fuel generalizing pending current with
  | zero =>
    cases pending with
    | nil => exact ⟨current, rfl⟩
    | cons equation rest =>
      simp only [pendingWeight, equationWeight] at enough
      omega
  | succ fuel smaller =>
    cases pending with
    | nil => exact ⟨current, rfl⟩
    | cons equation rest =>
      have head := valid equation List.mem_cons_self
      change equation.left.substitute _ = equation.right.substitute _ at head
      rw [← Monotype.substitute_comp, ← Monotype.substitute_comp] at head
      have tail := fun item member => valid item (List.mem_cons_of_mem equation member)
      have restEnough : pendingWeight (current.thenApply extension) rest ≤ fuel := by
        simp only [pendingWeight, equationWeight] at enough
        omega
      have bindNext (name : Nat) (value : Monotype) (fixed : current.FixedOn value)
          (different : value ≠ .variable name) (equal : extension name = value.substitute extension) :
          ∃ candidate, (if value.variables.contains name then .error (.infiniteType name)
            else simplifyEquations fuel rest (current.bind name value)) = .ok candidate := by
        have missing : name ∉ value.variables :=
          fun occurs => value.occurs_rejects extension name occurs different equal
        have clear : value.variables.contains name = false := by simpa using missing
        have factors : (current.bind name value).thenApply extension = current.thenApply extension :=
          funext (bind_factors current extension name value equal)
        rw [clear]
        exact smaller rest (current.bind name value) (current.bind_stable stable name value fixed missing)
          (by rwa [factors]) (by rwa [factors])
      have leftFixed := current.fixedOn_substitute stable equation.left
      have rightFixed := current.fixedOn_substitute stable equation.right
      unfold simplifyEquations
      dsimp only
      split
      · exact smaller rest current stable tail restEnough
      · rename_i different
        split
        next _ _ name normalizedLeft =>
          rw [normalizedLeft] at head different
          exact bindNext name _ rightFixed (Ne.symm different) head
        next _ _ name normalizedRight _ =>
          rw [normalizedRight] at head different
          exact bindNext name _ leftFixed different head.symm
        next a b c d normalizedLeft normalizedRight =>
          rw [normalizedLeft, normalizedRight] at head
          rw [normalizedLeft] at leftFixed
          rw [normalizedRight] at rightFixed
          have agrees (type : Monotype) (fixed : current.FixedOn type) :
              type.substitute (current.thenApply extension) = type.substitute extension := by
            rw [← Monotype.substitute_comp, type.substitute_unchanged current fixed]
          have leftInput := agrees a (fun n m => leftFixed n (List.mem_append_left _ m))
          have leftOutput := agrees b (fun n m => leftFixed n (List.mem_append_right _ m))
          have rightInput := agrees c (fun n m => rightFixed n (List.mem_append_left _ m))
          have rightOutput := agrees d (fun n m => rightFixed n (List.mem_append_right _ m))
          apply smaller _ current stable
          · intro item member
            simp only [List.mem_cons] at member
            rcases member with rfl | rfl | member
            · change a.substitute _ = c.substitute _
              rw [leftInput, rightInput]
              exact (Monotype.arrow.inj head).1
            · change b.substitute _ = d.substitute _
              rw [leftOutput, rightOutput]
              exact (Monotype.arrow.inj head).2
            · exact tail item member
          · simp only [pendingWeight, equationWeight] at enough ⊢
            rw [← Monotype.substitute_comp, ← Monotype.substitute_comp, normalizedLeft,
              normalizedRight] at enough
            simp only [Monotype.substitute, Monotype.arrow.sizeOf_spec] at enough
            rw [leftInput, leftOutput, rightInput, rightOutput]
            omega
        next _ _ noLeft noRight noArrows =>
          cases left : equation.left.substitute current with
          | «variable» name => exact False.elim (noLeft name left)
          | cell l =>
            cases right : equation.right.substitute current with
            | «variable» name => exact False.elim (noRight name right)
            | cell r =>
              rw [left, right] at head different
              exact False.elim (different head)
            | arrow _ _ =>
              rw [left, right] at head
              cases head
          | arrow a b =>
            cases right : equation.right.substitute current with
            | «variable» name => exact False.elim (noRight name right)
            | cell r =>
              rw [left, right] at head
              cases head
            | arrow c d => exact False.elim (noArrows a b c d left right)

theorem solveTypeEquations_complete (equations : List TypeEquation) (other : TypeAssignment)
    (valid : ∀ equation ∈ equations, equation.Holds other) :
    ∃ bound, ∀ fuel ≥ bound, ∃ result, solveTypeEquations fuel equations = .ok result := by
  refine ⟨pendingWeight other equations, ?_⟩
  intro fuel enough
  have stable : TypeAssignment.Stable Monotype.variable := fun _ _ _ => rfl
  obtain ⟨candidate, accepted⟩ :=
    simplifyEquations_complete fuel equations Monotype.variable other stable valid enough
  have sound := (simplifyEquations_sound fuel equations Monotype.variable candidate stable accepted).2
  obtain ⟨result, checked⟩ := (checkTypeAssignment_succeeds_iff equations candidate).mpr sound
  exact ⟨result, by simp [solveTypeEquations, accepted, checked, bind, Except.bind]⟩

private theorem simplifyEquations_addFuel (fuel extra : Nat) (pending : List TypeEquation)
    (current : TypeAssignment) (finished : simplifyEquations fuel pending current ≠ .error .stepLimit) :
    simplifyEquations (fuel + extra) pending current = simplifyEquations fuel pending current := by
  induction fuel generalizing pending current with
  | zero =>
    cases pending with
    | nil => cases extra <;> rfl
    | cons equation rest => exact False.elim (finished rfl)
  | succ fuel smaller =>
    cases pending with
    | nil =>
      rw [Nat.succ_add]
      rfl
    | cons equation rest =>
      rw [Nat.succ_add]
      unfold simplifyEquations at finished ⊢
      dsimp only at finished ⊢
      split
      · rename_i same
        rw [ite_eq_left same] at finished
        exact smaller rest current finished
      · rename_i different
        rw [ite_eq_right different] at finished
        split
        next _ _ name normalizedLeft =>
          rw [normalizedLeft] at finished
          split
          · rfl
          · rename_i missing
            exact smaller rest _ (by simpa only [ite_eq_right missing] using finished)
        next _ _ name normalizedRight _ =>
          rw [normalizedRight] at finished
          split
          · rfl
          · rename_i missing
            exact smaller rest _ (by simpa only [ite_eq_right missing] using finished)
        next a b c d normalizedLeft normalizedRight =>
          rw [normalizedLeft, normalizedRight] at finished
          exact smaller _ current finished
        next => rfl

private def TypeEquation.names (assignment : TypeAssignment) (equation : TypeEquation) : List Nat :=
  (equation.left.substitute assignment).variables ++ (equation.right.substitute assignment).variables

private theorem Monotype.variables_substitute (type : Monotype) (replace : TypeAssignment)
    (name : Nat) (member : name ∈ (type.substitute replace).variables) :
    ∃ source ∈ type.variables, name ∈ (replace source).variables := by
  induction type with
  | «variable» source => exact ⟨source, by simp [Monotype.variables], member⟩
  | cell type => exact False.elim (List.not_mem_nil member)
  | arrow input output left right =>
    rcases List.mem_append.mp member with member | member
    · obtain ⟨source, inInput, chosen⟩ := left member
      exact ⟨source, List.mem_append_left _ inInput, chosen⟩
    · obtain ⟨source, inOutput, chosen⟩ := right member
      exact ⟨source, List.mem_append_right _ inOutput, chosen⟩

private theorem bound_after_bind (support : List Nat) (current : TypeAssignment)
    (name : Nat) (value : Monotype) (valueSupported : value.variables ⊆ support)
    (avoids : name ∉ value.variables) (item : TypeEquation)
    (itemSupported : item.names current ⊆ support) :
    item.names (current.bind name value) ⊆ support.filter (· != name) := by
  let single : TypeAssignment := fun id => if id = name then value else .variable id
  have after (type : Monotype) (bounded : (type.substitute current).variables ⊆ support) :
      (type.substitute (current.bind name value)).variables ⊆ support.filter (· != name) := by
    intro id member
    rw [show current.bind name value = current.thenApply single from rfl, ← Monotype.substitute_comp] at member
    obtain ⟨source, old, chosen⟩ := (type.substitute current).variables_substitute single id member
    apply List.mem_filter.mpr
    by_cases same : source = name
    · have inValue : id ∈ value.variables := by simpa [single, same] using chosen
      exact ⟨valueSupported inValue, by simpa using fun eq : id = name => avoids (eq ▸ inValue)⟩
    · have equal : id = source := by simpa [single, same, Monotype.variables] using chosen
      subst id
      exact ⟨bounded old, by simpa using same⟩
  intro id member
  rcases List.mem_append.mp member with member | member
  · exact after item.left (fun {_} old => itemSupported (List.mem_append_left _ old)) member
  · exact after item.right (fun {_} old => itemSupported (List.mem_append_right _ old)) member

private theorem without_name_shorter (support : List Nat) (name : Nat) (member : name ∈ support) :
    (support.filter (· != name)).length < support.length := by
  induction support with
  | nil => exact False.elim (List.not_mem_nil member)
  | cons head tail ih =>
    by_cases same : head = name
    · subst head
      have bound := List.length_filter_le (p := (· != name)) (l := tail)
      simp
      omega
    · have bound := ih ((List.mem_cons.mp member).resolve_left (Ne.symm same))
      simpa [same, Ne.symm same] using Nat.succ_lt_succ bound

private theorem simplifyEquations_finishes (pending : List TypeEquation) (current : TypeAssignment)
    (support : List Nat) (stable : current.Stable)
    (bounded : ∀ item ∈ pending, item.names current ⊆ support) :
    ∃ fuel, simplifyEquations fuel pending current ≠ .error .stepLimit := by
  cases pendingShape : pending with
  | nil => exact ⟨0, by simp [simplifyEquations]⟩
  | cons equation rest =>
    rw [pendingShape] at bounded
    have head := bounded equation List.mem_cons_self
    have left : (equation.left.substitute current).variables ⊆ support :=
      fun {_} member => head (List.mem_append_left _ member)
    have right : (equation.right.substitute current).variables ⊆ support :=
      fun {_} member => head (List.mem_append_right _ member)
    have tail : ∀ item ∈ rest, item.names current ⊆ support :=
      fun item member => bounded item (List.mem_cons_of_mem _ member)
    have smallerTail : pendingWeight current rest < pendingWeight current (equation :: rest) := by
      simp only [pendingWeight, equationWeight]
      omega
    have afterBind (name : Nat) (value : Monotype) (inSupport : name ∈ support)
        (covered : value.variables ⊆ support) (fixed : current.FixedOn value)
        (avoids : name ∉ value.variables) :
        ∃ fuel, simplifyEquations fuel rest (current.bind name value) ≠ .error .stepLimit := by
      have shorter := without_name_shorter support name inSupport
      exact simplifyEquations_finishes rest (current.bind name value) (support.filter (· != name))
        (current.bind_stable stable name value fixed avoids)
        (fun item member => bound_after_bind support current name value covered avoids item (tail item member))
    rcases Decidable.em (equation.left.substitute current = equation.right.substitute current) with equal | unequal
    · obtain ⟨fuel, finished⟩ := simplifyEquations_finishes rest current support stable tail
      exact ⟨fuel + 1, by simpa [simplifyEquations, equal] using finished⟩
    · have leftFixed := current.fixedOn_substitute stable equation.left
      have rightFixed := current.fixedOn_substitute stable equation.right
      have shape (fuel : Nat) :
          simplifyEquations (fuel + 1) (equation :: rest) current =
            (match equation.left.substitute current, equation.right.substitute current with
            | .variable name, value | value, .variable name =>
              if value.variables.contains name then .error (.infiniteType name)
              else simplifyEquations fuel rest (current.bind name value)
            | .arrow a b, .arrow c d =>
              simplifyEquations fuel (⟨a, c⟩ :: ⟨b, d⟩ :: rest) current
            | _, _ => .error (.incompatible (equation.left.substitute current) (equation.right.substitute current))) := by
        simp [simplifyEquations, unequal]
      -- The only steps that can grow the equation trees eliminate a name.
      cases l : equation.left.substitute current with
      | «variable» name =>
        by_cases occurs : name ∈ (equation.right.substitute current).variables
        · exact ⟨1, by rw [shape, l]; simp [occurs]⟩
        · have inSupport : name ∈ support := left (by rw [l]; simp [Monotype.variables])
          obtain ⟨fuel, finished⟩ := afterBind name _ inSupport right rightFixed occurs
          exact ⟨fuel + 1, by rw [shape, l]; simpa [occurs] using finished⟩
      | cell t =>
        cases r : equation.right.substitute current with
        | «variable» name =>
          by_cases occurs : name ∈ (equation.left.substitute current).variables
          · simp [l, Monotype.variables] at occurs
          · have inSupport : name ∈ support := right (by rw [r]; simp [Monotype.variables])
            obtain ⟨fuel, finished⟩ := afterBind name _ inSupport left leftFixed occurs
            exact ⟨fuel + 1, by rw [shape, l, r]; simpa [l, Monotype.variables] using finished⟩
        | cell _ | arrow _ _ => exact ⟨1, by rw [shape, l, r]; intro impossible; cases impossible⟩
      | arrow a b =>
        cases r : equation.right.substitute current with
        | «variable» name =>
          by_cases occurs : name ∈ (equation.left.substitute current).variables
          · have inArrow : name ∈ (Monotype.arrow a b).variables := by rwa [l] at occurs
            exact ⟨1, by rw [shape, l, r]; simp [inArrow]⟩
          · have inSupport : name ∈ support := right (by rw [r]; simp [Monotype.variables])
            obtain ⟨fuel, finished⟩ := afterBind name _ inSupport left leftFixed occurs
            have absent : name ∉ (Monotype.arrow a b).variables := by rwa [l] at occurs
            exact ⟨fuel + 1, by rw [shape, l, r]; simpa [l, absent] using finished⟩
        | cell _ => exact ⟨1, by rw [shape, l, r]; intro impossible; cases impossible⟩
        | arrow c d =>
          rw [l] at left leftFixed
          rw [r] at right rightFixed
          have fa := a.substitute_unchanged current (fun n m => leftFixed n (List.mem_append_left _ m))
          have fb := b.substitute_unchanged current (fun n m => leftFixed n (List.mem_append_right _ m))
          have fc := c.substitute_unchanged current (fun n m => rightFixed n (List.mem_append_left _ m))
          have fd := d.substitute_unchanged current (fun n m => rightFixed n (List.mem_append_right _ m))
          have decomposed : ∀ item ∈ (⟨a, c⟩ : TypeEquation) :: ⟨b, d⟩ :: rest,
              item.names current ⊆ support := by
            intro item member name appears
            simp only [List.mem_cons] at member
            rcases member with rfl | rfl | old
            · simp only [TypeEquation.names, fa, fc] at appears
              rcases List.mem_append.mp appears with appears | appears
              · exact left (List.mem_append_left _ appears)
              · exact right (List.mem_append_left _ appears)
            · simp only [TypeEquation.names, fb, fd] at appears
              rcases List.mem_append.mp appears with appears | appears
              · exact left (List.mem_append_right _ appears)
              · exact right (List.mem_append_right _ appears)
            · exact tail item old appears
          have smallerArrows : pendingWeight current (⟨a, c⟩ :: ⟨b, d⟩ :: rest) <
              pendingWeight current (equation :: rest) := by
            simp only [pendingWeight, equationWeight, fa, fb, fc, fd, l, r, Monotype.arrow.sizeOf_spec]
            omega
          obtain ⟨fuel, finished⟩ := simplifyEquations_finishes _ current support stable decomposed
          exact ⟨fuel + 1, by rwa [shape, l, r]⟩
termination_by (support.length, pendingWeight current pending)
decreasing_by
  · exact Prod.Lex.left _ _ shorter
  · rw [pendingShape]
    exact Prod.Lex.right _ smallerTail
  · rw [pendingShape]
    exact Prod.Lex.right _ smallerArrows

private theorem simplifyEquations_hasFuel (equations : List TypeEquation) :
    ∃ bound, simplifyEquations bound equations Monotype.variable ≠ .error .stepLimit := by
  let support := equations.flatMap (TypeEquation.names Monotype.variable)
  exact simplifyEquations_finishes equations Monotype.variable support
    (fun _ _ _ => rfl) (fun item member _ included => List.mem_flatMap.mpr ⟨item, member, included⟩)

private def NeedsMoreFuel (equations : List TypeEquation) (next fuel : Nat) : Prop :=
  next = 2 * fuel + 1 ∧ simplifyEquations fuel equations Monotype.variable = .error .stepLimit

private theorem searchAccessible (equations : List TypeEquation) (bound : Nat)
    (complete : simplifyEquations bound equations Monotype.variable ≠ .error .stepLimit)
    (fuel : Nat) : Acc (NeedsMoreFuel equations) fuel := by
  constructor
  intro next step
  obtain ⟨rfl, unfinished⟩ := step
  have below : fuel < bound := by
    by_cases less : fuel < bound
    · exact less
    · obtain ⟨extra, same⟩ := Nat.exists_eq_add_of_le (Nat.le_of_not_gt less)
      rw [same] at unfinished
      exact False.elim (complete
        ((simplifyEquations_addFuel bound extra equations Monotype.variable complete).symm.trans unfinished))
  exact searchAccessible equations bound complete (2 * fuel + 1)
termination_by bound - fuel
decreasing_by omega

private theorem searchWellFounded (equations : List TypeEquation) : WellFounded (NeedsMoreFuel equations) := by
  obtain ⟨bound, complete⟩ := simplifyEquations_hasFuel equations
  exact ⟨searchAccessible equations bound complete⟩

private def searchUntilDone (equations : List TypeEquation) (fuel : Nat) : Except UnificationError TypeAssignment :=
  (searchWellFounded equations).fix (C := fun _ => Except UnificationError TypeAssignment)
    (fun fuel more =>
      match inspected : simplifyEquations fuel equations Monotype.variable with
      | .error .stepLimit => more (2 * fuel + 1) ⟨rfl, inspected⟩
      | answer => answer)
    fuel

private theorem searchUntilDone_eq (equations : List TypeEquation) (bound : Nat)
    (complete : simplifyEquations bound equations Monotype.variable ≠ .error .stepLimit)
    (fuel : Nat) :
    searchUntilDone equations fuel = simplifyEquations bound equations Monotype.variable := by
  unfold searchUntilDone
  rw [WellFounded.fix_eq]
  split
  · rename_i limited
    have strict : fuel < bound := by
      by_cases less : fuel < bound
      · exact less
      · obtain ⟨extra, same⟩ := Nat.exists_eq_add_of_le (Nat.le_of_not_gt less)
        rw [same] at limited
        exact False.elim (complete
          ((simplifyEquations_addFuel bound extra equations Monotype.variable complete).symm.trans limited))
    exact searchUntilDone_eq equations bound complete (2 * fuel + 1)
  · rename_i finished
    by_cases below : fuel ≤ bound
    · obtain ⟨extra, rfl⟩ := Nat.exists_eq_add_of_le below
      exact (simplifyEquations_addFuel fuel extra equations Monotype.variable finished).symm
    · obtain ⟨extra, rfl⟩ := Nat.exists_eq_add_of_le (by omega : bound ≤ fuel)
      exact simplifyEquations_addFuel bound extra equations Monotype.variable complete
termination_by bound - fuel
decreasing_by omega

-- A total entry point for the ordinary solver. The search uses the same
-- rules and checks the same candidate as the fuelled entry point.
def solveTypeEquationsTotal (equations : List TypeEquation) :
    Except UnificationError (SolvedEquations equations) := do
  let candidate ← searchUntilDone equations 0
  checkTypeAssignment equations candidate

theorem solveTypeEquationsTotal_eq (equations : List TypeEquation) :
    ∃ bound, solveTypeEquationsTotal equations ≠ .error .stepLimit ∧
      ∀ fuel ≥ bound, solveTypeEquations fuel equations = solveTypeEquationsTotal equations := by
  obtain ⟨bound, searched⟩ := simplifyEquations_hasFuel equations
  have same : solveTypeEquationsTotal equations = solveTypeEquations bound equations := by
    unfold solveTypeEquationsTotal solveTypeEquations
    rw [searchUntilDone_eq equations bound searched 0]
  refine ⟨bound, ?_, ?_⟩
  · rw [same]
    unfold solveTypeEquations
    cases search : simplifyEquations bound equations Monotype.variable with
    | error problem =>
      intro equal
      cases equal
      exact searched search
    | ok candidate =>
      change checkTypeAssignment equations candidate ≠ .error .stepLimit
      unfold checkTypeAssignment
      split <;> intro impossible <;> cases impossible
  · intro fuel enough
    rw [same]
    obtain ⟨extra, rfl⟩ := Nat.exists_eq_add_of_le enough
    unfold solveTypeEquations
    rw [simplifyEquations_addFuel bound extra equations Monotype.variable searched]

theorem solveTypeEquations_finishes (equations : List TypeEquation) :
    ∃ bound, solveTypeEquations bound equations ≠ .error .stepLimit ∧
      ∀ fuel ≥ bound, solveTypeEquations fuel equations = solveTypeEquations bound equations := by
  obtain ⟨bound, finished, stable⟩ := solveTypeEquationsTotal_eq equations
  have same := stable bound (Nat.le_refl _)
  exact ⟨bound, fun unfinished => finished (same.symm.trans unfinished),
    fun fuel enough => (stable fuel enough).trans same.symm⟩

theorem solveTypeEquations_rejects_unsatisfiable (fuel : Nat) (equations : List TypeEquation)
    (reason : UnificationError) (rejected : solveTypeEquations fuel equations = .error reason)
    (finished : reason ≠ .stepLimit) :
    ¬ ∃ assignment, ∀ equation ∈ equations, equation.Holds assignment := by
  intro ⟨assignment, valid⟩
  obtain ⟨bound, complete⟩ := solveTypeEquations_complete equations assignment valid
  have searched : simplifyEquations fuel equations Monotype.variable ≠ .error .stepLimit := by
    intro limited
    unfold solveTypeEquations at rejected
    rw [limited] at rejected
    cases rejected
    exact finished rfl
  obtain ⟨result, accepted⟩ := complete (fuel + bound) (by omega)
  unfold solveTypeEquations at accepted rejected
  rw [simplifyEquations_addFuel fuel bound equations Monotype.variable searched, rejected] at accepted
  cases accepted

-- Every other solution is obtained by applying it after the solver's result.
theorem solveTypeEquations_mostGeneral (fuel : Nat) (equations : List TypeEquation)
    (result : SolvedEquations equations) (accepted : solveTypeEquations fuel equations = .ok result)
    (other : TypeAssignment) (valid : ∀ equation ∈ equations, equation.Holds other) :
    ∀ name, (result.assignment name).substitute other = other name := by
  unfold solveTypeEquations at accepted
  cases search : simplifyEquations fuel equations Monotype.variable with
  | error problem =>
    rw [search] at accepted
    cases accepted
  | ok candidate =>
    rw [search] at accepted
    change checkTypeAssignment equations candidate = .ok result at accepted
    have same : result.assignment = candidate := by
      unfold checkTypeAssignment at accepted
      split at accepted
      · cases accepted
        rfl
      · cases accepted
    rw [same]
    exact simplifyEquations_factors fuel equations Monotype.variable candidate other
      (fun _ _ _ => rfl) search valid

theorem solveTypeEquationsTotal_succeeds_iff (equations : List TypeEquation) :
    (∃ result, solveTypeEquationsTotal equations = .ok result) ↔
      ∃ assignment, ∀ equation ∈ equations, equation.Holds assignment := by
  constructor
  · intro ⟨result, _⟩
    exact ⟨result.assignment, result.sound⟩
  · intro ⟨assignment, valid⟩
    obtain ⟨finish, _, stable⟩ := solveTypeEquationsTotal_eq equations
    obtain ⟨success, accepts⟩ := solveTypeEquations_complete equations assignment valid
    let fuel := max finish success
    obtain ⟨result, accepted⟩ := accepts fuel (Nat.le_max_right _ _)
    exact ⟨result, (stable fuel (Nat.le_max_left _ _)).symm.trans accepted⟩

-- Field maps enforce uniqueness and discard declaration order. A finite
-- support lets the solver enumerate shared labels without inspecting tails.
abbrev TypeRow := String → Option Monotype

def TypeRow.Finite (row : TypeRow) : Prop :=
  ∃ labels : List String, ∀ label, row label ≠ none → label ∈ labels

structure RowHead where
  field : TypeRow
  labels : List String
  covers : ∀ label, field label ≠ none → label ∈ labels

def RowHead.shared (left right : RowHead) : List TypeEquation :=
  left.labels.filterMap fun label => do
    let a ← left.field label
    let b ← right.field label
    pure ⟨a, b⟩

def RowHead.atType (head : RowHead) (assignment : TypeAssignment) : TypeRow :=
  fun label => (head.field label).map (Monotype.substitute assignment)

theorem RowHead.shared_iff (left right : RowHead) (assignment : TypeAssignment) :
    (∀ equation ∈ left.shared right, equation.Holds assignment) ↔
    ∀ label a b, left.atType assignment label = some a →
      right.atType assignment label = some b → a = b := by
  constructor
  · intro valid label a b ha hb
    obtain ⟨x, hx, rfl⟩ := Option.map_eq_some_iff.mp ha
    obtain ⟨y, hy, rfl⟩ := Option.map_eq_some_iff.mp hb
    apply valid ⟨x, y⟩
    exact List.mem_filterMap.mpr ⟨label, left.covers label (by simp [hx]), by simp [hx, hy]⟩
  · intro agree equation member
    obtain ⟨label, _, found⟩ := List.mem_filterMap.mp member
    cases hx : left.field label <;> cases hy : right.field label <;>
      simp [hx, hy] at found
    subst equation
    exact agree label _ _ (by simp [atType, hx]) (by simp [atType, hy])

-- Both row extensions must be disjoint, even when a duplicate would
-- have the same field type.
def TypeRow.Unifies (left right leftRest rightRest : TypeRow) : Prop :=
  ∀ label,
    (left label ≠ none → leftRest label = none) ∧
    (right label ≠ none → rightRest label = none) ∧
    (left label).or (leftRest label) = (right label).or (rightRest label)

def TypeRow.FreshFor (rest left right : TypeRow) : Prop :=
  ∀ label, left label ≠ none ∨ right label ≠ none → rest label = none

def TypeRow.remainder (here there rest : TypeRow) : TypeRow :=
  fun label => if here label = none then (there label).or (rest label) else none

theorem TypeRow.unifies_iff (left right leftRest rightRest : TypeRow) :
    left.Unifies right leftRest rightRest ↔
      (∀ label a b, left label = some a → right label = some b → a = b) ∧
      ∃ rest : TypeRow, rest.FreshFor left right ∧
        leftRest = left.remainder right rest ∧ rightRest = right.remainder left rest := by
  constructor
  · intro valid
    refine ⟨?_, (fun label => if left label = none ∧ right label = none then leftRest label else none),
      ?_, ?_, ?_⟩
    · intro label a b ha hb
      simpa [ha, hb, Option.or] using (valid label).2.2
    · intro label present
      rcases present with ha | hb <;> simp_all only [ne_eq, false_and, and_false, ite_false]
    · funext label
      have point := valid label
      cases ha : left label <;> cases hb : right label <;>
        simp [ha, hb, Option.or, remainder] at point ⊢ <;> simp_all
    · funext label
      have point := valid label
      cases ha : left label <;> cases hb : right label <;>
        simp [ha, hb, Option.or, remainder] at point ⊢ <;> simp_all
  · rintro ⟨agree, rest, fresh, rfl, rfl⟩ label
    cases ha : left label <;> cases hb : right label <;>
      simp [remainder, ha, hb, Option.or]
    exact agree label _ _ ha hb

theorem TypeRow.fresh_unique {left right first second : TypeRow}
    (a : first.FreshFor left right) (b : second.FreshFor left right)
    (same : left.remainder right first = left.remainder right second) :
    first = second := by
  funext label
  by_cases occupied : left label ≠ none ∨ right label ≠ none
  · exact (a label occupied).trans (b label occupied).symm
  · simp at occupied
    simpa [remainder, occupied.1, occupied.2, Option.or] using congrFun same label

theorem TypeRow.finite_remainder_iff {left right rest : TypeRow}
    (fresh : rest.FreshFor left right) (finite : right.Finite) :
    (left.remainder right rest).Finite ↔ rest.Finite := by
  constructor
  · rintro ⟨labels, covers⟩
    refine ⟨labels, fun label present => covers label ?_⟩
    have vacant : ¬ (left label ≠ none ∨ right label ≠ none) := fun h => present (fresh label h)
    simp at vacant
    simpa [remainder, vacant.1, vacant.2, Option.or] using present
  · obtain ⟨fields, covers⟩ := finite
    rintro ⟨labels, other⟩
    refine ⟨fields ++ labels, ?_⟩
    intro label present
    by_cases here : right label = none
    · apply List.mem_append_right
      apply other label
      intro absent
      simp [remainder, here, absent, Option.or] at present
    · exact List.mem_append_left _ (covers label here)

theorem RowHead.finite (head : RowHead) (assignment : TypeAssignment) :
    (head.atType assignment).Finite :=
  ⟨head.labels, fun label present => head.covers label fun absent =>
    present (by simp [atType, absent])⟩

-- A shared tail variable may not absorb a field that occurs on only one
-- side. This includes closed rows by taking the common tail to be empty.
theorem TypeRow.same_tail_iff (left right tail : TypeRow) :
    left.Unifies right tail tail ↔ left = right ∧ tail.FreshFor left right := by
  constructor
  · intro valid
    constructor
    · funext label
      have point := valid label
      cases ha : left label <;> cases hb : right label <;>
        simp [ha, hb, Option.or] at point ⊢ <;> grind
    · intro label present
      exact present.elim (valid label).1 (valid label).2.1
  · rintro ⟨rfl, fresh⟩ label
    exact ⟨fun h => fresh label (.inl h), fun h => fresh label (.inr h), rfl⟩

theorem TypeRow.closed_right_iff (left right tail : TypeRow) :
    left.Unifies right tail (fun _ => none) ↔
      (∀ label a, left label = some a → right label = some a) ∧
      tail = left.remainder right (fun _ => none) := by
  constructor
  · intro valid
    constructor
    · intro label a ha
      have point := valid label
      cases hb : right label <;> simp [ha, hb, Option.or] at point ⊢ <;> simp_all
    · funext label
      have point := valid label
      cases ha : left label <;> cases hb : right label <;>
        simp [ha, hb, Option.or, remainder] at point ⊢ <;> simp_all
  · rintro ⟨included, rfl⟩ label
    cases ha : left label with
    | none => cases hb : right label <;> simp [remainder, ha, hb, Option.or]
    | some a => simp [remainder, ha, included label a ha, Option.or]

theorem solveTypeEquationsTotal_factors (equations : List TypeEquation)
    (assignment : TypeAssignment) :
    (∀ equation ∈ equations, equation.Holds assignment) ↔
      ∃ solved, solveTypeEquationsTotal equations = .ok solved ∧
        ∃ replace : TypeAssignment, assignment = fun name => (solved.assignment name).substitute replace := by
  constructor
  · intro valid
    obtain ⟨solved, found⟩ := (solveTypeEquationsTotal_succeeds_iff equations).mpr ⟨assignment, valid⟩
    obtain ⟨bound, _, stable⟩ := solveTypeEquationsTotal_eq equations
    exact ⟨solved, found, assignment, (funext (solveTypeEquations_mostGeneral bound equations solved
      ((stable bound (Nat.le_refl _)).trans found) assignment valid)).symm⟩
  · rintro ⟨solved, _, replace, rfl⟩ equation member
    unfold TypeEquation.Holds
    rw [← Monotype.substitute_comp, ← Monotype.substitute_comp, solved.sound equation member]

-- The same substitution solves ordinary constraints and the shared fields.
-- Every other label may occur in the fresh tail, with arbitrary field type.
theorem RowHead.open_principal (left right : RowHead) (equations : List TypeEquation)
    (assignment : TypeAssignment) (leftRest rightRest : TypeRow) :
    ((∀ equation ∈ equations, equation.Holds assignment) ∧ leftRest.Finite ∧ rightRest.Finite ∧
      (left.atType assignment).Unifies (right.atType assignment) leftRest rightRest) ↔
    ∃ solved, solveTypeEquationsTotal (equations ++ left.shared right) = .ok solved ∧
      ∃ (replace : TypeAssignment) (rest : TypeRow),
        assignment = (fun name => (solved.assignment name).substitute replace) ∧
        rest.Finite ∧ rest.FreshFor (left.atType assignment) (right.atType assignment) ∧
        leftRest = (left.atType assignment).remainder (right.atType assignment) rest ∧
        rightRest = (right.atType assignment).remainder (left.atType assignment) rest := by
  rw [TypeRow.unifies_iff, ← left.shared_iff]
  constructor
  · rintro ⟨valid, finite, _, shared, rest, fresh, rfl, rfl⟩
    obtain ⟨solved, accepted, replace, factor⟩ :=
      (solveTypeEquationsTotal_factors (equations ++ left.shared right) assignment).mp
        (fun eq member => (List.mem_append.mp member).elim (valid eq) (shared eq))
    exact ⟨solved, accepted, replace, rest, factor,
      (TypeRow.finite_remainder_iff fresh (right.finite assignment)).mp finite, fresh, rfl, rfl⟩
  · rintro ⟨solved, accepted, replace, rest, factor, finite, fresh, rfl, rfl⟩
    have valid := (solveTypeEquationsTotal_factors _ assignment).mpr ⟨solved, accepted, replace, factor⟩
    have swapped : rest.FreshFor (right.atType assignment) (left.atType assignment) :=
      fun label present => fresh label present.symm
    exact ⟨fun eq member => valid eq (List.mem_append_left _ member),
      (TypeRow.finite_remainder_iff fresh (right.finite assignment)).mpr finite,
      (TypeRow.finite_remainder_iff swapped (left.finite assignment)).mpr finite,
      fun eq member => valid eq (List.mem_append_right _ member), rest, fresh, rfl, rfl⟩

-- A tail shared by several equations must give the same answer for
-- each label in all of them. Only labels occurring in the system need
-- solver slots. At every other label the equations just equate tails.
structure RowExpression where
  head : RowHead
  tail : Option Nat

structure RowEquation where
  left : RowExpression
  right : RowExpression

abbrev RowAssignment := Nat → TypeRow

def RowExpression.rest (expr : RowExpression) (rows : RowAssignment) : TypeRow :=
  match expr.tail with
  | none => fun _ => none
  | some name => rows name

def RowEquation.Holds (types : TypeAssignment) (rows : RowAssignment) (eq : RowEquation) :=
  (eq.left.head.atType types).Unifies (eq.right.head.atType types)
    (eq.left.rest rows) (eq.right.rest rows)

namespace RowEquation

def labels (system : List RowEquation) : List String :=
  (system.flatMap fun eq => eq.left.head.labels ++ eq.right.head.labels).eraseDups

private abbrev Slots := List (Nat × String)

private def slots (system : List RowEquation) : Slots :=
  let tails := (system.flatMap fun eq => eq.left.tail.toList ++ eq.right.tail.toList).eraseDups
  tails.flatMap fun name => (labels system).map fun label => (name, label)

-- Encode Option using two disjoint constructors of the free term algebra.
-- These tags are internal to field equations. Type variables start after
-- all field slots, so ordinary equations cannot inspect a tag.
private def absent : Monotype := .cell (.required .bool)
private def encode : Option Monotype → Monotype
  | none => absent
  | some type => .arrow absent type

private def decode : Monotype → Option Monotype
  | .arrow _ type => some type
  | _ => none

private def shifted (keys : Slots) (type : Monotype) :=
  type.substitute (fun n => .variable (keys.length + n))

private def packed (keys : Slots) (types : TypeAssignment) (rows : RowAssignment) : TypeAssignment :=
  fun n => match keys[n]? with
    | some (name, label) => encode (rows name label)
    | none => types (n - keys.length)

private def unpack (keys : Slots) (raw : TypeAssignment) : TypeAssignment :=
  fun n => raw (keys.length + n)

private theorem unpack_packed (keys : Slots) (types : TypeAssignment) (rows : RowAssignment) :
    unpack keys (packed keys types rows) = types := by
  funext n
  simp [unpack, packed]

private theorem shifted_substitute (keys : Slots) (type : Monotype) (raw : TypeAssignment) :
    (shifted keys type).substitute raw = type.substitute (unpack keys raw) := by
  rw [shifted, Monotype.substitute_comp]
  rfl

private def tailAt (keys : Slots) (tail : Option Nat) (label : String) : Monotype :=
  match tail with
  | none => absent
  | some name => .variable (keys.idxOf (name, label))

private theorem tailAt_packed (keys : Slots) (expr : RowExpression) (label : String)
    (covered : ∀ name, expr.tail = some name → (name, label) ∈ keys)
    (types : TypeAssignment) (rows : RowAssignment) :
    (tailAt keys expr.tail label).substitute (packed keys types rows) =
      encode (expr.rest rows label) := by
  cases h : expr.tail with
  | none => simp [tailAt, RowExpression.rest, h, absent, encode, Monotype.substitute]
  | some name =>
    have member := covered name h
    have found : keys[keys.idxOf (name, label)]? = some (name, label) := by
      rw [List.getElem?_eq_getElem (List.idxOf_lt_length_iff.mpr member), List.getElem_idxOf]
    simp [tailAt, Monotype.substitute, packed, found, RowExpression.rest, h]

private def entry (keys : Slots) (expr : RowExpression) (label : String) : Monotype :=
  match expr.head.field label with
  | none => tailAt keys expr.tail label
  | some type => encode (some (shifted keys type))

private def lacks (keys : Slots) (expr : RowExpression) (label : String) : List TypeEquation :=
  match expr.head.field label with
  | none => []
  | some _ => [⟨tailAt keys expr.tail label, absent⟩]

private def atLabel (keys : Slots) (eq : RowEquation) (label : String) : List TypeEquation :=
  ⟨entry keys eq.left label, entry keys eq.right label⟩ ::
    (lacks keys eq.left label ++ lacks keys eq.right label)

private def readFields (keys : Slots) (raw : TypeAssignment) : RowAssignment :=
  fun name label => decode (raw (keys.idxOf (name, label)))

private theorem decode_tail (keys : Slots) (expr : RowExpression) (label : String)
    (raw : TypeAssignment) :
    decode ((tailAt keys expr.tail label).substitute raw) = expr.rest (readFields keys raw) label := by
  unfold RowExpression.rest
  cases expr.tail <;> rfl

private theorem decode_entry (keys : Slots) (expr : RowExpression) (label : String)
    (raw : TypeAssignment) :
    decode ((entry keys expr label).substitute raw) =
      (expr.head.atType (unpack keys raw) label).or (expr.rest (readFields keys raw) label) := by
  cases field : expr.head.field label with
  | none => simpa [entry, RowHead.atType, field, Option.or] using decode_tail keys expr label raw
  | some type =>
    simp [entry, RowHead.atType, field, Option.or, encode, Monotype.substitute, decode, shifted_substitute]

private theorem lacks_sound (keys : Slots) (expr : RowExpression) (label : String)
    (raw : TypeAssignment) (valid : ∀ e ∈ lacks keys expr label, e.Holds raw)
    (present : expr.head.atType (unpack keys raw) label ≠ none) :
    expr.rest (readFields keys raw) label = none := by
  obtain ⟨type, field⟩ := Option.ne_none_iff_exists'.mp (show expr.head.field label ≠ none from
    fun absent => present (by simp [RowHead.atType, absent]))
  have eq := valid ⟨tailAt keys expr.tail label, absent⟩ (by simp [lacks, field])
  rw [← decode_tail keys expr label raw]
  exact congrArg decode eq

private theorem entry_packed (keys : Slots) (expr : RowExpression) (label : String)
    (covered : ∀ name, expr.tail = some name → (name, label) ∈ keys)
    (types : TypeAssignment) (rows : RowAssignment) :
    (entry keys expr label).substitute (packed keys types rows) =
      encode ((expr.head.atType types label).or (expr.rest rows label)) := by
  cases field : expr.head.field label with
  | none => simpa [entry, RowHead.atType, field, Option.or] using
      tailAt_packed keys expr label covered types rows
  | some type =>
    simp [entry, RowHead.atType, field, Option.or, encode, Monotype.substitute,
      shifted_substitute, unpack_packed, absent]

private theorem lacks_complete (keys : Slots) (expr : RowExpression) (label : String)
    (covered : ∀ name, expr.tail = some name → (name, label) ∈ keys)
    (types : TypeAssignment) (rows : RowAssignment)
    (disjoint : expr.head.atType types label ≠ none → expr.rest rows label = none) :
    ∀ e ∈ lacks keys expr label, e.Holds (packed keys types rows) := by
  cases field : expr.head.field label with
  | none => simp [lacks, field]
  | some type =>
    have missing := disjoint (by simp [RowHead.atType, field])
    simp only [lacks, field, List.forall_mem_singleton, TypeEquation.Holds,
      tailAt_packed keys expr label covered types rows, missing]
    rfl

def compile (system : List RowEquation) (equations : List TypeEquation) : List TypeEquation :=
  let keys := slots system
  (equations.map fun eq => ⟨shifted keys eq.left, shifted keys eq.right⟩) ++
    system.flatMap fun eq => (labels system).flatMap (atLabel keys eq)

private theorem compile_iff (system : List RowEquation) (equations : List TypeEquation)
    (raw : TypeAssignment) :
    (∀ e ∈ compile system equations, e.Holds raw) ↔
      (∀ e ∈ equations, e.Holds (unpack (slots system) raw)) ∧
      ∀ eq ∈ system, ∀ label ∈ labels system,
        ∀ e ∈ atLabel (slots system) eq label, e.Holds raw := by
  simp only [compile, List.forall_mem_append, List.forall_mem_map, TypeEquation.Holds,
    shifted_substitute, List.mem_flatMap]
  grind

private theorem covered (system : List RowEquation) (eq : RowEquation) (member : eq ∈ system)
    (label : String) (included : label ∈ labels system) (name : Nat)
    (belongs : eq.left.tail = some name ∨ eq.right.tail = some name) :
    (name, label) ∈ slots system := by
  apply List.mem_flatMap.mpr
  refine ⟨name, ?_, List.mem_map.mpr ⟨label, included, rfl⟩⟩
  rw [List.mem_eraseDups]
  exact List.mem_flatMap.mpr ⟨eq, member, by simpa using belongs⟩

private theorem outside (system : List RowEquation) (eq : RowEquation) (member : eq ∈ system)
    (label : String) (absent : label ∉ labels system) (types : TypeAssignment) :
    eq.left.head.atType types label = none ∧ eq.right.head.atType types label = none := by
  have missing : label ∉ eq.left.head.labels ++ eq.right.head.labels := by
    intro present
    exact absent (List.mem_eraseDups.mpr (List.mem_flatMap.mpr ⟨eq, member, present⟩))
  have l : eq.left.head.field label = none := by
    apply Decidable.byContradiction
    intro present
    exact missing (List.mem_append_left _ (eq.left.head.covers _ present))
  have r : eq.right.head.field label = none := by
    apply Decidable.byContradiction
    intro present
    exact missing (List.mem_append_right _ (eq.right.head.covers _ present))
  simp [RowHead.atType, l, r]

-- Preserve every tail field outside the finite support. For a feasibility
-- test the all-empty extension always works, but it is not principal.
def Outside (system : List RowEquation) (rows : RowAssignment) : Prop :=
  ∀ eq ∈ system, ∀ label ∉ labels system, eq.left.rest rows label = eq.right.rest rows label

def extend (system : List RowEquation) (raw : TypeAssignment) (extra : RowAssignment) :
    RowAssignment :=
  fun name label => if (name, label) ∈ slots system then readFields (slots system) raw name label
    else extra name label

private theorem rest_extend (system : List RowEquation) (raw : TypeAssignment)
    (extra : RowAssignment) (expr : RowExpression) (label : String)
    (support : ∀ name, expr.tail = some name → (name, label) ∈ slots system) :
    expr.rest (extend system raw extra) label = expr.rest (readFields (slots system) raw) label := by
  unfold RowExpression.rest
  cases h : expr.tail with
  | none => rfl
  | some name => simp [extend, support name h]

private theorem extend_outside (system : List RowEquation) (raw : TypeAssignment)
    (extra : RowAssignment) (expr : RowExpression) (label : String) (absent : label ∉ labels system) :
    expr.rest (extend system raw extra) label = expr.rest extra label := by
  unfold RowExpression.rest
  cases expr.tail <;> simp [extend, slots, absent]

theorem extend_finite (system : List RowEquation) (raw : TypeAssignment)
    (extra : RowAssignment) (finite : ∀ name, (extra name).Finite) (name : Nat) :
    (extend system raw extra name).Finite := by
  obtain ⟨support, covers⟩ := finite name
  refine ⟨labels system ++ support, ?_⟩
  intro label present
  by_cases inside : label ∈ labels system
  · exact List.mem_append_left _ inside
  · exact List.mem_append_right _ (covers label (by simpa [extend, slots, inside] using present))

def projectTypes (system : List RowEquation) (raw : TypeAssignment) : TypeAssignment :=
  unpack (slots system) raw

private theorem project_packed (system : List RowEquation) (types : TypeAssignment)
    (rows : RowAssignment) :
    extend system (packed (slots system) types rows) rows = rows := by
  funext name label
  by_cases member : (name, label) ∈ slots system
  · have found : (slots system)[(slots system).idxOf (name, label)]? = some (name, label) := by
      rw [List.getElem?_eq_getElem (List.idxOf_lt_length_iff.mpr member), List.getElem_idxOf]
    simp only [extend, member, ite_true, readFields, packed, found]
    cases rows name label <;> rfl
  · simp [extend, member]

theorem compile_sound (system : List RowEquation) (equations : List TypeEquation)
    (raw : TypeAssignment) (extra : RowAssignment) (outsideValid : Outside system extra)
    (valid : ∀ e ∈ compile system equations, e.Holds raw) :
    (∀ e ∈ equations, e.Holds (projectTypes system raw)) ∧
    ∀ eq ∈ system, eq.Holds (projectTypes system raw) (extend system raw extra) := by
  obtain ⟨ordinary, fields⟩ := (compile_iff system equations raw).mp valid
  refine ⟨ordinary, ?_⟩
  intro eq member label
  by_cases inside : label ∈ labels system
  · have covers := covered system eq member label inside
    rw [rest_extend system raw extra eq.left label (fun n h => covers n (.inl h)),
      rest_extend system raw extra eq.right label (fun n h => covers n (.inr h))]
    have slot := fields eq member label inside
    simp only [atLabel, List.forall_mem_cons, List.forall_mem_append] at slot
    refine ⟨lacks_sound _ _ _ _ slot.2.1, lacks_sound _ _ _ _ slot.2.2, ?_⟩
    have equal := congrArg decode slot.1
    rw [decode_entry, decode_entry] at equal
    exact equal
  · obtain ⟨left, right⟩ := outside system eq member label inside (projectTypes system raw)
    simp only [left, right, extend_outside system raw extra _ label inside,
      outsideValid eq member label inside, ne_eq, not_true_eq_false, false_implies, and_self]

private theorem compile_complete (system : List RowEquation) (equations : List TypeEquation)
    (types : TypeAssignment) (rows : RowAssignment)
    (ordinary : ∀ e ∈ equations, e.Holds types)
    (valid : ∀ eq ∈ system, eq.Holds types rows) :
    Outside system rows ∧ ∀ e ∈ compile system equations, e.Holds (packed (slots system) types rows) := by
  constructor
  · intro eq member label beyond
    obtain ⟨left, right⟩ := outside system eq member label beyond types
    simpa [left, right, Option.or] using (valid eq member label).2.2
  · apply (compile_iff _ _ _).mpr
    rw [unpack_packed]
    refine ⟨ordinary, ?_⟩
    intro eq member label inside
    have covers := covered system eq member label inside
    obtain ⟨lacksL, lacksR, same⟩ := valid eq member label
    simp only [atLabel, List.forall_mem_cons, List.forall_mem_append]
    refine ⟨?_, lacks_complete _ _ _ (fun n h => covers n (.inl h)) _ _ lacksL,
      lacks_complete _ _ _ (fun n h => covers n (.inr h)) _ _ lacksR⟩
    unfold TypeEquation.Holds
    rw [entry_packed _ _ _ (fun n h => covers n (.inl h)),
      entry_packed _ _ _ (fun n h => covers n (.inr h)), same]

-- An instance assigns the remaining ordinary variables and supplies the
-- unmentioned fields. Equalities between those fields persist even when
-- every explicit field was eliminated.
theorem principal (system : List RowEquation) (equations : List TypeEquation)
    (types : TypeAssignment) (rows : RowAssignment) :
    ((∀ name, (rows name).Finite) ∧ (∀ e ∈ equations, e.Holds types) ∧
      ∀ eq ∈ system, eq.Holds types rows) ↔
    ∃ solved, solveTypeEquationsTotal (compile system equations) = .ok solved ∧
      ∃ (replace : TypeAssignment) (extra : RowAssignment),
        (∀ name, (extra name).Finite) ∧ Outside system extra ∧
        let raw := fun name => (solved.assignment name).substitute replace
        projectTypes system raw = types ∧ extend system raw extra = rows := by
  constructor
  · rintro ⟨finite, ordinary, valid⟩
    obtain ⟨outsideValid, compiled⟩ := compile_complete system equations types rows ordinary valid
    obtain ⟨solved, accepted, replace, factor⟩ := (solveTypeEquationsTotal_factors _ _).mp compiled
    refine ⟨solved, accepted, replace, rows, finite, outsideValid, ?_⟩
    dsimp only
    rw [← factor]
    exact ⟨unpack_packed _ _ _, project_packed system types rows⟩
  · rintro ⟨solved, accepted, replace, extra, finite, valid, rfl, rfl⟩
    exact ⟨extend_finite system _ extra finite, compile_sound system equations _ extra valid
      ((solveTypeEquationsTotal_factors _ _).mpr ⟨solved, accepted, replace, rfl⟩)⟩

theorem solvable_iff (system : List RowEquation) (equations : List TypeEquation) :
    (∃ solved, solveTypeEquationsTotal (compile system equations) = .ok solved) ↔
      ∃ (types : TypeAssignment) (rows : RowAssignment), (∀ name, (rows name).Finite) ∧
        (∀ e ∈ equations, e.Holds types) ∧ ∀ eq ∈ system, eq.Holds types rows := by
  constructor
  · rintro ⟨solved, _⟩
    let empty : RowAssignment := fun _ _ => none
    have finite : ∀ name, (empty name).Finite := fun _ => ⟨[], by simp [empty]⟩
    have valid : Outside system empty := by
      intro eq _ label _
      unfold RowExpression.rest
      cases eq.left.tail <;> cases eq.right.tail <;> rfl
    exact ⟨_, _, extend_finite system solved.assignment empty finite,
      compile_sound system equations solved.assignment empty valid solved.sound⟩
  · rintro ⟨types, rows, valid⟩
    obtain ⟨solved, accepted, _⟩ := (principal system equations types rows).mp valid
    exact ⟨solved, accepted⟩

end RowEquation

end Rupam
