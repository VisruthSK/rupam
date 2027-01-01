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

-- `...names: {...new}` takes arguments that each have a name.
def named : List (Option β × α) → Option (List (β × α))
  | [] => some []
  | (none, _) :: _ => none
  | (some name, value) :: others => (named others).map ((name, value) :: ·)

theorem named_iff {arguments : List (Option β × α)} {pack : List (β × α)} :
    named arguments = some pack ↔
      arguments = pack.map fun (name, value) => (some name, value) := by
  induction arguments generalizing pack with
  | nil => cases pack <;> simp [named]
  | cons first others ih =>
    obtain ⟨name, value⟩ := first
    cases name with
    | none => cases pack <;> simp [named]
    | some name =>
      cases pack with
      | nil => simp [named]
      | cons head tail =>
        simp only [named, Option.map_eq_some_iff, ih, List.cons.injEq, List.map_cons,
          Prod.ext_iff, Option.some.injEq]
        constructor
        · rintro ⟨rest, eq, ⟨rfl, rfl⟩, rfl⟩
          exact ⟨⟨rfl, rfl⟩, eq⟩
        · rintro ⟨⟨rfl, rfl⟩, eq⟩
          exact ⟨tail, eq, ⟨rfl, rfl⟩, rfl⟩

theorem named_refuses {arguments : List (Option β × α)} {value : α}
    (unnamed : (none, value) ∈ arguments) : named arguments = none := by
  cases given : named arguments with
  | none => rfl
  | some pack => simp [named_iff.mp given] at unnamed

end Rupam
