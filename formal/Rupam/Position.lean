namespace Rupam

def readAt (column : List α) (row : Nat) (offset : Int) : Option α :=
  if 0 ≤ (row : Int) + offset then column[((row : Int) + offset).toNat]? else none

def lagged (rows : Nat) (outside : α) (column : List α) (row : Nat) : Option α :=
  if row + 1 > rows then readAt column row (-(rows : Int)) else some outside

def led (rows : Nat) (outside : α) (column : List α) (row : Nat) : Option α :=
  if row + 1 + rows ≤ column.length then readAt column row rows else some outside

def soFar (step : β → α → β) (start : β) (column : List α) (row : Nat) : β :=
  (column.take (row + 1)).foldl step start

def running (step : β → α → β) (start : β) : List α → List β
  | [] => []
  | value :: rest => step start value :: running step (step start value) rest

theorem lagged_reads_a_row (rows : Nat) (column : List α) (row : Nat)
    (inside : row < column.length) (guard : row + 1 > rows) :
    ∃ value, readAt column row (-(rows : Int)) = some value := by
  have position : ((row : Int) + -(rows : Int)).toNat = row - rows := by omega
  have after : 0 ≤ (row : Int) + -(rows : Int) := by omega
  have before : row - rows < column.length := by omega
  exact ⟨column[row - rows], by simp [readAt, after, position, before]⟩

theorem led_reads_a_row (rows : Nat) (column : List α) (row : Nat)
    (guard : row + 1 + rows ≤ column.length) :
    ∃ value, readAt column row rows = some value := by
  have position : ((row : Int) + (rows : Int)).toNat = row + rows := by omega
  have after : 0 ≤ (row : Int) + (rows : Int) := by omega
  have before : row + rows < column.length := by omega
  exact ⟨column[row + rows], by simp [readAt, after, position, before]⟩

theorem lagged_shifts (rows : Nat) (outside : α) (column : List α) (row : Nat)
    (_ : row < column.length) :
    lagged rows outside column row = (List.replicate rows outside ++ column)[row]? := by
  unfold lagged
  by_cases guard : row + 1 > rows
  · have position : ((row : Int) + -(rows : Int)).toNat = row - rows := by omega
    have after : 0 ≤ (row : Int) + -(rows : Int) := by omega
    have beyond : (List.replicate rows outside).length ≤ row := by simp; omega
    rw [ite_eq_left guard, readAt, ite_eq_left after, position, List.getElem?_append_right beyond]
    simp
  · have within : row < (List.replicate rows outside).length := by simp; omega
    rw [ite_eq_right guard, List.getElem?_append_left within]
    simp at within
    simp [within]

theorem led_shifts (rows : Nat) (outside : α) (column : List α) (row : Nat)
    (_ : row < column.length) :
    led rows outside column row =
      (column.drop rows ++ List.replicate rows outside)[row]? := by
  unfold led
  by_cases guard : row + 1 + rows ≤ column.length
  · have position : ((row : Int) + (rows : Int)).toNat = row + rows := by omega
    have after : 0 ≤ (row : Int) + (rows : Int) := by omega
    have within : row < (column.drop rows).length := by simp; omega
    rw [ite_eq_left guard, readAt, ite_eq_left after, position, List.getElem?_append_left within,
      List.getElem?_drop, Nat.add_comm]
  · have beyond : (column.drop rows).length ≤ row := by simp; omega
    have place : row - (column.length - rows) < rows := by omega
    rw [ite_eq_right guard, List.getElem?_append_right beyond]
    simp [place]

theorem soFar_runs (step : β → α → β) (start : β) (column : List α) (row : Nat)
    (inside : row < column.length) :
    (running step start column)[row]? = some (soFar step start column row) := by
  induction column generalizing start row with
  | nil => simp at inside
  | cons value rest induct =>
    cases row with
    | zero => simp [running, soFar]
    | succ row =>
      have inside : row < rest.length := by simpa using inside
      simpa [running, soFar] using induct (step start value) row inside

end Rupam
