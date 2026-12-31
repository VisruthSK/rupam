namespace Rupam

-- What `...` in `select` stands for: each column that is not mentioned, in the
-- table's order, and each renamed column under its new names where it was.
def everyOther [DecidableEq α] (columns mentioned : List α) (renamed : List (α × α)) :
    List (α × α) :=
  columns.flatMap fun column =>
    match renamed.filter (·.2 = column) with
    | [] => if column ∈ mentioned then [] else [(column, column)]
    | renamings => renamings

def newName [DecidableEq α] (renamed : List (α × α)) (column : α) : α :=
  ((renamed.find? (·.2 = column)).map (·.1)).getD column

-- `rename(t, ...names)` is `select(..., ...names)`: when no column is renamed
-- twice, every column stays in its place, under its new name if it has one.
theorem rename_is_select [DecidableEq α] (columns : List α) (renamed : List (α × α))
    (once : ∀ column, (renamed.filter (·.2 = column)).length ≤ 1) :
    everyOther columns [] renamed =
      columns.map fun column => (newName renamed column, column) := by
  induction columns with
  | nil => rfl
  | cons column rest ih =>
    simp only [everyOther, List.flatMap_cons, List.map_cons] at *
    rw [ih]
    have found : renamed.find? (·.2 = column) = (renamed.filter (·.2 = column)).head? := by
      rw [List.head?_filter]
    have single := once column
    cases shape : renamed.filter (·.2 = column) with
    | nil => simp [newName, found, shape]
    | cons first others =>
      have none_left : others = [] := by
        rw [shape] at single
        simpa using single
      have source : first.2 = column := by
        have inside : first ∈ renamed.filter (·.2 = column) := by simp [shape]
        simpa using (List.mem_filter.mp inside).2
      subst none_left
      obtain ⟨new, old⟩ := first
      simp only at source
      subst source
      simp [newName, found, shape]

end Rupam
