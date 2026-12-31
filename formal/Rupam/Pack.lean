namespace Rupam

-- `f(a, ...rest)` takes its fixed arguments and collects the others in order.
def collect (fixed : Nat) (arguments : List α) : Option (List α × List α) :=
  if fixed ≤ arguments.length then some (arguments.take fixed, arguments.drop fixed)
  else none

theorem collect_call (front pack : List α) :
    collect front.length (front ++ pack) = some (front, pack) := by
  simp [collect]

theorem collect_keeps {fixed : Nat} {arguments front pack : List α}
    (given : collect fixed arguments = some (front, pack)) :
    front.length = fixed ∧ front ++ pack = arguments := by
  unfold collect at given
  split at given
  · simp only [Option.some.injEq, Prod.mk.injEq] at given
    obtain ⟨rfl, rfl⟩ := given
    simp_all
  · contradiction

-- An argument of a call in the body: an expression, or `...rest`.
inductive Argument (α : Type) where
  | single (value : α)
  | spread

def splice (pack : List α) : List (Argument α) → List α
  | [] => []
  | .single value :: others => value :: splice pack others
  | .spread :: others => pack ++ splice pack others

-- Passing `...rest` on is the call written with those arguments in its place.
theorem collect_passed_on (front pack : List α) :
    collect front.length (splice pack (front.map .single ++ [.spread])) =
      some (front, pack) := by
  have spliced : splice pack (front.map .single ++ [.spread]) = front ++ pack := by
    induction front with
    | nil => simp [splice]
    | cons head tail ih => simp [splice, ih]
  rw [spliced, collect_call]

end Rupam
