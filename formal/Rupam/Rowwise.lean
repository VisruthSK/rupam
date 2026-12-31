import Rupam.Core

namespace Rupam

def rowValues (values : List (Row d → α)) (row : Row d) : List α :=
  values.map fun value => value row

def rowwise (values : List (Row d → α)) (body : List α → Outcome β) : Row d → Outcome β :=
  fun row => body (rowValues values row)

theorem rowwise_reads_its_row (values others : List (Row d → α))
    (body : List α → Outcome β) (row : Row d)
    (same : rowValues values row = rowValues others row) :
    rowwise values body row = rowwise others body row := by
  unfold rowwise
  rw [same]

theorem rowwise_expands (values : List (Row d → α)) (item : List α → α → β)
    (reduce : List β → Outcome γ) :
    rowwise values (fun read => reduce (read.map (item read))) =
      rowwise (values.map fun value row => item (rowValues values row) (value row)) reduce := by
  funext row
  simp only [rowwise, rowValues, List.map_map]
  rfl

theorem rowwise_combines (values : List (Row d → α)) (first : List α → Outcome β)
    (second : List α → Outcome γ) (combine : β → γ → Outcome δ) :
    rowwise values (fun read => do combine (← first read) (← second read)) =
      fun row => (do combine (← rowwise values first row) (← rowwise values second row)) :=
  rfl

theorem rowwise_counts (values : List (Row d → α)) (body : List α → Nat → Outcome β) :
    rowwise values (fun read => body read read.length) =
      rowwise values (fun read => body read values.length) := by
  funext row
  simp only [rowwise, rowValues, List.length_map]

end Rupam
