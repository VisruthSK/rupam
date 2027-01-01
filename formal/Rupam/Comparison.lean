import Rupam.Core

namespace Rupam

def Shape.isVector : Shape → Bool
  | .vector _ => true
  | _ => false

inductive Compares : Shape → Shape → Shape → Type where
  | whole : Compares (.vector n) (.vector m) .scalar
  | aligned : Align a b result → (a.isVector && b.isVector) = false → Compares a b result

def Compares.infer : Shape → Shape → Option Shape
  | .vector _, .vector _ => some .scalar
  | a, b => (Align.infer a b).map Sigma.fst

theorem Compares.infer_aligned (apart : (a.isVector && b.isVector) = false) :
    Compares.infer a b = (Align.infer a b).map Sigma.fst := by
  cases a <;> cases b <;> simp_all [Compares.infer, Shape.isVector]

theorem Compares.infer_complete (comparison : Compares a b result) :
    Compares.infer a b = some result := by
  cases comparison with
  | whole => rfl
  | aligned alignment apart =>
    rw [Compares.infer_aligned apart, alignment.infer_complete]
    rfl

theorem Compares.infer_sound (found : Compares.infer a b = some result) :
    Nonempty (Compares a b result) := by
  cases apart : a.isVector && b.isVector with
  | true =>
    cases a <;> cases b <;> simp [Shape.isVector] at apart
    cases found
    exact ⟨.whole⟩
  | false =>
    rw [Compares.infer_aligned apart] at found
    cases checked : Align.infer a b with
    | none => simp [checked] at found
    | some witness =>
      simp [checked] at found
      subst found
      exact ⟨.aligned witness.2 apart⟩

theorem Compares.result_unique (first : Compares a b left) (second : Compares a b right) :
    left = right :=
  Option.some.inj (first.infer_complete.symm.trans second.infer_complete)

theorem Compares.vector_result_forces_single (comparison : Compares (.vector n) b (.vector m)) :
    b = .scalar := by
  cases comparison with
  | aligned alignment apart => cases alignment <;> simp_all [Shape.isVector]

theorem Compares.single_result_forces_vector (comparison : Compares (.vector n) b .scalar) :
    b.isVector = true := by
  cases comparison with
  | whole => rfl
  | aligned alignment _ => cases alignment

end Rupam
