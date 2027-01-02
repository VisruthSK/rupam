namespace Rupam

-- A table function that the library defines. A target program makes the native
-- call, and a session runs the meaning. The two give the same table.
structure Call (Tables Result : Type) where
  native : Tables → Result
  meaning : Tables → Result
  faithful : ∀ tables, native tables = meaning tables

def distinct [DecidableEq κ] : List κ → List κ
  | [] => []
  | key :: keys => key :: (distinct keys).filter (· ≠ key)

theorem distinct_matches [DecidableEq κ] (key : κ) (keys : List κ) :
    (distinct keys).filter (fun other => key = other) =
      if key ∈ keys then [key] else [] := by
  induction keys with
  | nil => rfl
  | cons first rest ih =>
    by_cases same : key = first
    · subst same
      have none_left :
          ((distinct rest).filter (· ≠ key)).filter (fun other => key = other) = [] := by
        simp only [List.filter_filter, List.filter_eq_nil_iff]
        intro other _
        by_cases equal : key = other <;> simp [equal]
      simp only [distinct, List.filter_cons, decide_true, ite_true, none_left]
      simp
    · have untouched :
          ((distinct rest).filter (· ≠ first)).filter (fun other => key = other) =
            (distinct rest).filter (fun other => key = other) := by
        simp only [List.filter_filter]
        apply List.filter_congr
        intro other _
        by_cases equal : key = other
        · subst equal
          simp [same]
        · simp [equal]
      simp only [distinct, List.filter_cons, same, decide_false, untouched, ih]
      simp [same]

structure Joined (α β κ : Type) where
  left : List α
  right : List β
  leftKey : α → Option κ
  rightKey : β → Option κ

-- Each left row with what it found in a table of keys. A missing key finds
-- nothing.
def leftJoin [DecidableEq κ] (left : List α) (key : α → Option κ) (found : List κ) :
    List (α × Option κ) :=
  left.flatMap fun row =>
    match found.filter (fun other => key row = some other) with
    | [] => [(row, none)]
    | keys => keys.map fun other => (row, some other)

def nativeSemiJoin [DecidableEq κ] (tables : Joined α β κ) : List α :=
  tables.left.filter fun row =>
    match tables.leftKey row with
    | none => false
    | some key => decide (key ∈ tables.right.filterMap tables.rightKey)

def semiJoinMeaning [DecidableEq κ] (tables : Joined α β κ) : List α :=
  ((leftJoin tables.left tables.leftKey (distinct (tables.right.filterMap tables.rightKey))).filter
    (·.2.isSome)).map (·.1)

def semiJoin [DecidableEq κ] : Call (Joined α β κ) (List α) where
  native := nativeSemiJoin
  meaning := semiJoinMeaning
  faithful := by
    intro ⟨left, right, leftKey, rightKey⟩
    simp only [nativeSemiJoin, semiJoinMeaning]
    induction left with
    | nil => rfl
    | cons row rest ih =>
      simp only [leftJoin, List.flatMap_cons, List.filter_append, List.map_append] at *
      rw [List.filter_cons, ih]
      cases found : leftKey row with
      | none =>
        have nothing :
            (distinct (right.filterMap rightKey)).filter
              (fun other => decide ((none : Option κ) = some other)) = [] := by simp
        simp only [nothing]
        simp
      | some key =>
        have matched := distinct_matches key (right.filterMap rightKey)
        simp only [Option.some.injEq, matched]
        by_cases present : key ∈ right.filterMap rightKey <;> simp only [present] <;> simp

end Rupam
