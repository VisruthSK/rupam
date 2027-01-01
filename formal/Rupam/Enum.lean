namespace Rupam

structure Enum (stored : Type) where
  names : List String
  storedValues : List stored
  sameLength : storedValues.length = names.length
  namesDistinct : names.Nodup
  storedDistinct : storedValues.Nodup

abbrev Enum.Level (enum : Enum stored) := Fin enum.names.length

def Enum.name (enum : Enum stored) (level : enum.Level) : String :=
  enum.names[level]

def Enum.store (enum : Enum stored) (level : enum.Level) : stored :=
  enum.storedValues[level.val]'(by rw [enum.sameLength]; exact level.isLt)

def position [DecidableEq α] : List α → α → Option Nat
  | [], _ => none
  | head :: tail, value => if head = value then some 0 else (position tail value).map (· + 1)

theorem position_getElem [DecidableEq α] (values : List α) (distinct : values.Nodup)
    (index : Nat) (inside : index < values.length) :
    position values values[index] = some index := by
  induction values generalizing index with
  | nil => exact absurd inside (Nat.not_lt_zero index)
  | cons head tail tailFinds =>
    have ⟨headFresh, tailDistinct⟩ := List.nodup_cons.mp distinct
    cases index with
    | zero => simp [position]
    | succ index =>
      have inTail : index < tail.length := Nat.lt_of_succ_lt_succ inside
      have different : head ≠ tail[index] := fun same =>
        headFresh (same ▸ List.getElem_mem inTail)
      simp [position, different, tailFinds tailDistinct index inTail]

theorem Enum.position_name (enum : Enum stored) (level : enum.Level) :
    position enum.names (enum.name level) = some level.val :=
  position_getElem enum.names enum.namesDistinct level.val level.isLt

theorem Enum.position_stored [DecidableEq stored] (enum : Enum stored) (level : enum.Level) :
    position enum.storedValues (enum.store level) = some level.val :=
  position_getElem enum.storedValues enum.storedDistinct level.val _

theorem Enum.name_injective (enum : Enum stored) {left right : enum.Level}
    (same : enum.name left = enum.name right) : left = right := by
  have positions := congrArg (position enum.names) same
  rw [enum.position_name, enum.position_name] at positions
  exact Fin.ext (Option.some.inj positions)

theorem Enum.store_injective [DecidableEq stored] (enum : Enum stored)
    {left right : enum.Level} (same : enum.store left = enum.store right) : left = right := by
  have positions := congrArg (position enum.storedValues) same
  rw [enum.position_stored, enum.position_stored] at positions
  exact Fin.ext (Option.some.inj positions)

theorem Enum.order_by_position (enum : Enum stored) (left right : enum.Level) :
    left < right ↔
      ∃ low high, position enum.names (enum.name left) = some low ∧
        position enum.names (enum.name right) = some high ∧ low < high := by
  rw [enum.position_name, enum.position_name]
  constructor
  · intro before
    exact ⟨left.val, right.val, rfl, rfl, before⟩
  · rintro ⟨low, high, leftAt, rightAt, before⟩
    cases leftAt
    cases rightAt
    exact before

def Enum.levels (enum : Enum stored) : List enum.Level := List.finRange enum.names.length

theorem Enum.levels_complete (enum : Enum stored) (level : enum.Level) :
    level ∈ enum.levels := List.mem_finRange level

theorem Enum.levels_once (enum : Enum stored) : enum.levels.Nodup :=
  List.nodup_finRange enum.names.length

theorem Enum.levels_in_order (enum : Enum stored) :
    enum.levels.map enum.name = enum.names := by
  apply List.ext_getElem
  · simp [Enum.levels]
  · intro index _ _
    simp [Enum.levels, Enum.name]

theorem Enum.reorder_total (source target : Enum stored)
    (covers : ∀ name, name ∈ source.names → name ∈ target.names) (level : source.Level) :
    ∃ moved : target.Level, target.name moved = source.name level ∧
      ∀ other : target.Level, target.name other = source.name level → other = moved := by
  obtain ⟨index, inside, found⟩ :=
    List.getElem_of_mem (covers (source.name level) (List.getElem_mem level.isLt))
  refine ⟨⟨index, inside⟩, found, ?_⟩
  intro other same
  exact target.name_injective (same.trans found.symm)

theorem Enum.reorder_keeps_equality (source target : Enum stored)
    {left right : source.Level} {leftMoved rightMoved : target.Level}
    (leftSame : target.name leftMoved = source.name left)
    (rightSame : target.name rightMoved = source.name right) :
    leftMoved = rightMoved ↔ left = right := by
  constructor
  · intro same
    subst same
    exact source.name_injective (leftSame.symm.trans rightSame)
  · intro same
    subst same
    exact target.name_injective (leftSame.trans rightSame.symm)

end Rupam
