import Rupam.Reductions
import Init.Data.Vector.OfFn

namespace Rupam

-- Key equality and missingness are supplied by the checked key type. For a
-- composite key, missingness means that at least one component is absent.
structure Grouping (domain : Domain) (key : Type) where
  entryKey : Row domain → key
  accepts : Row domain → Bool

def Grouping.start (keys : Row domain → key) (missing : key → Bool) :
    MissingPolicy → Outcome (Grouping domain key)
  | .skip => .ok ⟨keys, fun row => !missing (keys row)⟩
  | .keep => .ok ⟨keys, fun _ => true⟩
  | .error =>
    if (List.finRange domain.size).any (fun row => missing (keys row)) then .error .missingValue
    else .ok ⟨keys, fun _ => true⟩

def Grouping.group (partition : Grouping domain key) [DecidableEq key] (identity : key) :
    Group domain :=
  ⟨(List.finRange domain.size).filter (fun row =>
      partition.accepts row && decide (partition.entryKey row = identity)),
    List.Sublist.nodup List.filter_sublist (List.nodup_finRange domain.size)⟩

theorem Grouping.member_iff (partition : Grouping domain key) [DecidableEq key]
    (identity : key) (row : Row domain) :
    row ∈ (partition.group identity).rows ↔
      partition.accepts row = true ∧ partition.entryKey row = identity := by
  simp [group, List.mem_finRange]

theorem Grouping.accepted_has_group (partition : Grouping domain key) [DecidableEq key]
    (row : Row domain) (accepted : partition.accepts row = true) :
    row ∈ (partition.group (partition.entryKey row)).rows :=
  (partition.member_iff _ row).mpr ⟨accepted, rfl⟩

theorem Grouping.unique_group (partition : Grouping domain key) [DecidableEq key]
    (row : Row domain) (first second : key)
    (inFirst : row ∈ (partition.group first).rows)
    (inSecond : row ∈ (partition.group second).rows) : first = second := by
  have firstKey := ((partition.member_iff first row).mp inFirst).2
  have secondKey := ((partition.member_iff second row).mp inSecond).2
  exact firstKey.symm.trans secondKey

def Grouping.keys (partition : Grouping domain key) [DecidableEq key] : List key :=
  ((List.finRange domain.size).filter partition.accepts |>.map partition.entryKey).eraseDups

private theorem eraseDups_nodup [DecidableEq α] (values : List α) : values.eraseDups.Nodup := by
  cases values with
  | nil => simp
  | cons head tail =>
    rw [List.eraseDups_cons, List.nodup_cons, List.mem_eraseDups]
    refine ⟨by simp, eraseDups_nodup _⟩
termination_by values.length
decreasing_by
  have := List.length_filter_le (p := fun value : α => !value == head) (l := tail)
  simp only [List.length_cons]
  omega

theorem Grouping.keys_nodup (partition : Grouping domain key) [DecidableEq key] :
    partition.keys.Nodup :=
  eraseDups_nodup _

theorem Grouping.start_entry_key (keys : Row domain → key) (missing : key → Bool)
    (policy : MissingPolicy) {partition : Grouping domain key}
    (started : Grouping.start keys missing policy = .ok partition) :
    partition.entryKey = keys := by
  cases policy <;> simp only [start] at started
  · cases started
    rfl
  · cases started
    rfl
  · split at started
    · cases started
    · cases started
      rfl

theorem Grouping.start_skip_accepts (keys : Row domain → key) (missing : key → Bool)
    {partition : Grouping domain key}
    (started : Grouping.start keys missing .skip = .ok partition) (row : Row domain) :
    partition.accepts row = true ↔ missing (keys row) = false := by
  cases started
  simp

theorem Grouping.start_keep_accepts (keys : Row domain → key) (missing : key → Bool)
    {partition : Grouping domain key}
    (started : Grouping.start keys missing .keep = .ok partition) (row : Row domain) :
    partition.accepts row = true := by
  cases started
  rfl

theorem Grouping.start_error_iff (keys : Row domain → key) (missing : key → Bool) :
    Grouping.start keys missing .error = .error .missingValue ↔
      ∃ row, missing (keys row) = true := by
  unfold start
  simp [List.mem_finRange]

theorem Grouping.observed_keys (partition : Grouping domain key) [DecidableEq key]
    (identity : key) : identity ∈ partition.keys ↔ ∃ row, row ∈ (partition.group identity).rows := by
  unfold keys
  rw [List.mem_eraseDups]
  constructor
  · intro observed
    obtain ⟨row, kept, keyAtRow⟩ := List.mem_map.mp observed
    exact ⟨row, (partition.member_iff identity row).mpr
      ⟨(List.mem_filter.mp kept).2, keyAtRow⟩⟩
  · intro ⟨row, member⟩
    obtain ⟨accepted, keyAtRow⟩ := (partition.member_iff identity row).mp member
    exact List.mem_map.mpr ⟨row, List.mem_filter.mpr ⟨List.mem_finRange row, accepted⟩, keyAtRow⟩

theorem Grouping.observed_group_nonempty (partition : Grouping domain key) [DecidableEq key]
    (identity : key) (observed : identity ∈ partition.keys) :
    (partition.group identity).rows ≠ [] := by
  obtain ⟨row, member⟩ := (partition.observed_keys identity).mp observed
  intro empty
  rw [empty] at member
  exact List.not_mem_nil member

-- A grouped summary visits each observed key once. Its length is the number
-- of nonempty groups, including a group containing missing keys under keep.
def Grouping.summarize (partition : Grouping domain key) [DecidableEq key]
    (evaluate : (identity : key) → Group domain → Outcome α) :
    Outcome (Vector (key × α) partition.keys.length) :=
  Vector.ofFnM fun position => do
    let identity := partition.keys[position.val]
    let value ← evaluate identity (partition.group identity)
    pure (identity, value)

def summarizeUngrouped (domain : Domain) (evaluate : Group domain → Outcome α) :
    Outcome (Vector α 1) :=
  (fun value => #v[value]) <$> evaluate ⟨List.finRange domain.size, List.nodup_finRange _⟩

theorem Grouping.keys_empty_iff (partition : Grouping domain key) [DecidableEq key] :
    partition.keys = [] ↔ ∀ row, partition.accepts row = false := by
  constructor
  · intro empty row
    cases accepted : partition.accepts row with
    | false => rfl
    | true =>
      have observed := (partition.observed_keys (partition.entryKey row)).mpr
        ⟨row, partition.accepted_has_group row accepted⟩
      rw [empty] at observed
      exact False.elim (List.not_mem_nil observed)
  · intro excluded
    by_cases empty : partition.keys = []
    · exact empty
    · obtain ⟨key, observed⟩ := List.exists_mem_of_ne_nil _ empty
      obtain ⟨row, member⟩ := (partition.observed_keys key).mp observed
      have accepted := ((partition.member_iff key row).mp member).1
      rw [excluded row] at accepted
      cases accepted

theorem Grouping.summarize_without_groups (partition : Grouping domain key) [DecidableEq key]
    (evaluate : (identity : key) → Group domain → Outcome α)
    (excluded : ∀ row, partition.accepts row = false) :
    Vector.toList <$> partition.summarize evaluate = .ok [] := by
  have atZero {n : Nat} (read : Fin n → Outcome (key × α)) (empty : n = 0) :
      Vector.toList <$> Vector.ofFnM read = .ok [] := by
    subst n
    rw [Vector.ofFnM_zero]
    rfl
  exact atZero _ (congrArg List.length (partition.keys_empty_iff.mpr excluded))

def distinctKeys [DecidableEq key] (policy : MissingPolicy) (keys : Row domain → key)
    (missing : key → Bool) : Outcome (List key) :=
  (·.keys) <$> Grouping.start keys missing policy

theorem distinctKeys_nodup [DecidableEq key] (policy : MissingPolicy)
    (keys : Row domain → key) (missing : key → Bool) {result : List key}
    (evaluated : distinctKeys policy keys missing = .ok result) : result.Nodup := by
  unfold distinctKeys at evaluated
  cases started : Grouping.start keys missing policy with
  | error _ =>
    rw [started] at evaluated
    cases evaluated
  | ok partition =>
    rw [started] at evaluated
    cases evaluated
    exact partition.keys_nodup

theorem distinctKeys_skip_iff [DecidableEq key] (keys : Row domain → key) (missing : key → Bool)
    {result : List key} (evaluated : distinctKeys .skip keys missing = .ok result) (value : key) :
    value ∈ result ↔ (∃ row, keys row = value) ∧ missing value = false := by
  cases evaluated
  change value ∈ (Grouping.mk keys (fun row => !missing (keys row))).keys ↔ _
  rw [Grouping.observed_keys]
  simp only [Grouping.member_iff]
  change (∃ row, (!missing (keys row)) = true ∧ keys row = value) ↔ _
  simp only [Bool.not_eq_true']
  constructor
  · rintro ⟨row, accepted, rfl⟩
    exact ⟨⟨row, rfl⟩, accepted⟩
  · rintro ⟨⟨row, rfl⟩, accepted⟩
    exact ⟨row, accepted, rfl⟩

theorem distinctKeys_keep_iff [DecidableEq key] (keys : Row domain → key) (missing : key → Bool)
    {result : List key} (evaluated : distinctKeys .keep keys missing = .ok result) (value : key) :
    value ∈ result ↔ ∃ row, keys row = value := by
  cases evaluated
  change value ∈ (Grouping.mk keys (fun _ => true)).keys ↔ _
  simp [Grouping.observed_keys, Grouping.member_iff]

theorem distinctKeys_error_iff [DecidableEq key] (keys : Row domain → key) (missing : key → Bool) :
    distinctKeys .error keys missing = .error .missingValue ↔ ∃ row, missing (keys row) = true := by
  rw [← Grouping.start_error_iff keys missing]
  unfold distinctKeys
  cases Grouping.start keys missing .error <;> simp [Functor.map, Except.map]

def distinctCount [DecidableEq α] (policy : MissingPolicy) (cells : List (Option α)) :
    Outcome RInt := do
  let keys ← distinctKeys (domain := ⟨0, cells.length⟩) policy
    (fun row => cells[row.val]) Option.isNone
  countRows keys

private theorem ofFnM_at {evaluate : Fin n → Outcome α} {result : Vector α n}
    (evaluated : Vector.ofFnM evaluate = .ok result) (position : Fin n) :
    evaluate position = .ok (result.get position) := by
  induction n with
  | zero => exact Fin.elim0 position
  | succ n previous =>
    rw [Vector.ofFnM_succ] at evaluated
    cases initialRun : Vector.ofFnM (fun i => evaluate i.castSucc) with
    | error _ =>
      rw [initialRun] at evaluated
      cases evaluated
    | ok initial =>
      rw [initialRun] at evaluated
      change (do let value ← evaluate (Fin.last n); pure (initial.push value)) = _ at evaluated
      cases last : evaluate (Fin.last n) with
      | error _ =>
        rw [last] at evaluated
        cases evaluated
      | ok value =>
        rw [last] at evaluated
        cases evaluated
        refine Fin.lastCases ?_ (fun i => ?_) position
        · change evaluate (Fin.last n) = .ok (initial.push value)[n]
          rw [Vector.getElem_push_eq]
          exact last
        · change evaluate i.castSucc = .ok (initial.push value)[i.val]
          rw [Vector.getElem_push_lt i.isLt]
          exact previous initialRun i

theorem Grouping.summarize_at (partition : Grouping domain key) [DecidableEq key]
    (evaluate : (identity : key) → Group domain → Outcome α)
    {result : Vector (key × α) partition.keys.length}
    (summarized : partition.summarize evaluate = .ok result)
    (position : Fin partition.keys.length) :
    let identity := partition.keys[position.val]
    (result.get position).1 = identity ∧
      evaluate identity (partition.group identity) = .ok (result.get position).2 := by
  dsimp only
  have output := ofFnM_at summarized position
  dsimp only at output
  cases h : evaluate partition.keys[position.val] (partition.group partition.keys[position.val]) with
  | error _ =>
    rw [h] at output
    cases output
  | ok value =>
    rw [h] at output
    have pair : (partition.keys[position.val], value) = result.get position := Except.ok.inj output
    rw [← pair]
    exact ⟨rfl, rfl⟩

def Grouping.broadcastSummary (partition : Grouping domain key) [DecidableEq key]
    (summary : Vector (key × α) partition.keys.length) (row : Row domain) : Option α :=
  if accepted : partition.accepts row = true then
    let identity := partition.entryKey row
    have observed := (partition.observed_keys identity).mpr
      ⟨row, partition.accepted_has_group row accepted⟩
    some (summary.get ⟨partition.keys.idxOf identity, List.idxOf_lt_length_iff.mpr observed⟩).2
  else none

theorem Grouping.broadcastSummary_excluded (partition : Grouping domain key) [DecidableEq key]
    (summary : Vector (key × α) partition.keys.length) (row : Row domain)
    (excluded : partition.accepts row = false) :
    partition.broadcastSummary summary row = none := by
  simp [broadcastSummary, excluded]

theorem Grouping.broadcastSummary_at (partition : Grouping domain key) [DecidableEq key]
    (evaluate : (identity : key) → Group domain → Outcome α)
    {summary : Vector (key × α) partition.keys.length}
    (summarized : partition.summarize evaluate = .ok summary)
    (row : Row domain) (accepted : partition.accepts row = true) :
    some <$> evaluate (partition.entryKey row) (partition.group (partition.entryKey row)) =
      .ok (partition.broadcastSummary summary row) := by
  unfold broadcastSummary
  rw [dite_eq_left accepted]
  have observed := (partition.observed_keys _).mpr ⟨row, partition.accepted_has_group row accepted⟩
  let position : Fin partition.keys.length :=
    ⟨partition.keys.idxOf (partition.entryKey row), List.idxOf_lt_length_iff.mpr observed⟩
  have atPosition := (partition.summarize_at evaluate summarized position).2
  have keyAtPosition : partition.keys[position.val] = partition.entryKey row :=
    List.getElem_idxOf _
  rw [keyAtPosition] at atPosition
  rw [atPosition]
  rfl

end Rupam
