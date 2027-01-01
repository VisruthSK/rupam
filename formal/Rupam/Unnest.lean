import Rupam.Core

namespace Rupam

def opened (keepEmpty : Bool) : Option (List α) → List (Option α)
  | none => [none]
  | some [] => if keepEmpty then [none] else []
  | some items => items.map some

def unnest (keepEmpty : Bool) (rows : List (ρ × Option (List α))) : List (ρ × Option α) :=
  rows.flatMap fun (rest, cell) => (opened keepEmpty cell).map (rest, ·)

theorem every_row_stays_when_empty_is_kept (cell : Option (List α)) :
    opened true cell ≠ [] := by
  match cell with
  | none => simp [opened]
  | some [] => simp [opened]
  | some (_ :: _) => simp [opened]

theorem no_item_is_missing_when_empty_is_dropped (items : List α) :
    none ∉ opened false (some items) := by
  cases items <;> simp [opened]

theorem unnest_keeps_the_order_of_rows (keepEmpty : Bool)
    (first second : List (ρ × Option (List α))) :
    unnest keepEmpty (first ++ second) = unnest keepEmpty first ++ unnest keepEmpty second := by
  simp [unnest]

theorem items_keep_their_order (rest : ρ) (items : List α) (held : items ≠ []) :
    unnest keepEmpty [(rest, some items)] = items.map fun item => (rest, some item) := by
  cases items with
  | nil => exact absurd rfl held
  | cons => simp [unnest, opened]

end Rupam
