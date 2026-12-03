import Rupam.Deferred

namespace Rupam

-- A named selector retains source order and proves that each field exists.
inductive ResolvedNames (stage : Stage) : List String → Type where
  | nil : ResolvedNames stage []
  | cons (type : Ty) (present : stage.schema name = some type) :
      ResolvedNames stage rest → ResolvedNames stage (name :: rest)

def ResolvedNames.resolve (stage : Stage) :
    (names : List String) → Except ColumnError (ResolvedNames stage names)
  | [] => .ok .nil
  | name :: rest =>
    match found : stage.schema name with
    | none => .error (.absent name)
    | some type => (.cons type found ·) <$> resolve stage rest

def Stage.resolveSelector (stage : Stage) (names : List String) :
    Except ColumnError (ResolvedNames stage names.eraseDups) :=
  ResolvedNames.resolve stage names.eraseDups

theorem ResolvedNames.selected_exists (selected : ResolvedNames stage names) (seen : name ∈ names) :
    ∃ t, stage.schema name = some t := by
  induction selected with
  | nil => exact False.elim (List.not_mem_nil seen)
  | cons type present rest tail =>
    cases List.mem_cons.mp seen with
    | inl same =>
      subst name
      exact ⟨type, present⟩
    | inr member => exact tail member

def ResolvedNames.project {stage : Stage} {names : List String} (_ : ResolvedNames stage names) : Stage where
  domain := stage.domain
  schema name := if name ∈ names then stage.schema name else none
  read := fun name expected present row => by
    change (if name ∈ names then stage.schema name else none) = some expected at present
    by_cases included : name ∈ names
    · rw [ite_eq_left included] at present
      exact stage.read name expected present row
    · rw [ite_eq_right included] at present
      cases present

theorem ResolvedNames.project_schema (selected : ResolvedNames stage names)
    (name : String) (included : name ∈ names) :
    selected.project.schema name = stage.schema name := by
  simp [project, included]

theorem ResolvedNames.project_reads_selected (selected : ResolvedNames stage names)
    (name : String) (included : name ∈ names) (type : Ty)
    (original : stage.schema name = some type) (projected : selected.project.schema name = some type)
    (row : Row stage.domain) :
    selected.project.read name type projected row = stage.read name type original row := by
  simp [project, included]

theorem ResolvedNames.project_removes_unselected (selected : ResolvedNames stage names)
    (name : String) (excluded : name ∉ names) : selected.project.schema name = none := by
  simp [project, excluded]

theorem ResolvedNames.project_preserves_key (selected : ResolvedNames stage names)
    (name : String) (included : name ∈ names) (type : Ty) (present : stage.schema name = some type)
    (unique : ∀ {a b}, stage.read name type present a = stage.read name type present b → a = b)
    {a b : Row stage.domain}
    (same : selected.project.read name type ((selected.project_schema name included).trans present) a =
      selected.project.read name type ((selected.project_schema name included).trans present) b) :
    a = b := by
  apply unique
  simpa only [selected.project_reads_selected name included type present] using same

-- The ordered names come from the checked schema.
def selectorRange (names : List String) (first last : String) : Option (List String) :=
  let low := names.idxOf first
  let high := names.idxOf last
  if low ≤ high ∧ high < names.length then
    some ((names.drop low).take (high - low + 1))
  else none

theorem selectorRange_succeeds_iff (names : List String) (first last : String) (selected : List String) :
    selectorRange names first last = some selected ↔
      names.idxOf first ≤ names.idxOf last ∧ last ∈ names ∧
        selected = (names.drop (names.idxOf first)).take (names.idxOf last - names.idxOf first + 1) := by
  unfold selectorRange
  by_cases ordered : names.idxOf first ≤ names.idxOf last
  · simp [ordered, List.idxOf_lt_length_iff, eq_comm (a := selected)]
  · simp [ordered]

theorem selectorRange_at (names : List String) (first last : String) {selected : List String}
    (resolved : selectorRange names first last = some selected) (position : Fin selected.length) :
    ∃ within : names.idxOf first + position.val < names.length,
      selected[position.val] = names[names.idxOf first + position.val] := by
  obtain ⟨ordered, present, rfl⟩ := (selectorRange_succeeds_iff names first last selected).mp resolved
  have below : position.val < (names.drop (names.idxOf first)).length :=
    Nat.lt_of_lt_of_le position.isLt (List.take_sublist _ _).length_le
  have within : names.idxOf first + position.val < names.length := by
    rw [List.length_drop] at below
    omega
  exact ⟨within, List.getElem_take.trans List.getElem_drop⟩

-- Name resolution supplies the input field for each output name. A renamed
-- field and a projected alias use the same read operation.
private def Stage.readRemapped (stage : Stage) (t : Ty) :
    (input : Option String) → input.bind stage.schema = some t → Row stage.domain → t.denote
  | none, present, _ => nomatch present
  | some name, present, row => stage.read name t present row

def Stage.remapColumns (stage : Stage) (sourceName : String → Option String) : Stage where
  domain := stage.domain
  schema name := (sourceName name).bind stage.schema
  read name t present := stage.readRemapped t (sourceName name) present

theorem Stage.remapColumns_reads (stage : Stage) (sourceName : String → Option String)
    (alias original : String) (resolved : sourceName alias = some original)
    (type : Ty) (present : stage.schema original = some type) (row : Row stage.domain)
    (available : (stage.remapColumns sourceName).schema alias = some type) :
    (stage.remapColumns sourceName).read alias type available row = stage.read original type present row := by
  change stage.readRemapped type (sourceName alias) available row = _
  change (sourceName alias).bind stage.schema = some type at available
  revert available
  rw [resolved]
  intro _
  rfl

theorem Stage.remapColumns_preserves_key (stage : Stage) (sourceName : String → Option String)
    (alias original : String) (resolved : sourceName alias = some original)
    (type : Ty) (present : stage.schema original = some type)
    (available : (stage.remapColumns sourceName).schema alias = some type)
    (unique : ∀ {a b}, stage.read original type present a = stage.read original type present b → a = b)
    {a b : Row stage.domain}
    (same : (stage.remapColumns sourceName).read alias type available a =
      (stage.remapColumns sourceName).read alias type available b) : a = b := by
  apply unique
  simpa only [stage.remapColumns_reads sourceName alias original resolved type present] using same

end Rupam
