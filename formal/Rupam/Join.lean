import Rupam.Scope

namespace Rupam

-- Both key readers have already been checked against the same key type.
-- A composite key reader returns none if any component is missing.
structure JoinKeys (left right : Domain) (key : Type) where
  leftKey : Row left → Option key
  rightKey : Row right → Option key

namespace JoinKeys

variable (keys : JoinKeys left right key) [DecidableEq key]

inductive KeyOutput where
  | coalesced
  | both

def outputNames (left right rightKeys : List String) (mode : KeyOutput) : List String :=
  left ++ match mode with
  | .coalesced => right.filter (fun name => name ∉ rightKeys)
  | .both => right

def checkOutputNames (left right rightKeys : List String) (mode : KeyOutput) : Bool :=
  decide (outputNames left right rightKeys mode).Nodup

theorem checkOutputNames_iff (left right rightKeys : List String) (mode : KeyOutput) :
    checkOutputNames left right rightKeys mode = true ↔
      (outputNames left right rightKeys mode).Nodup := by
  simp [checkOutputNames]

theorem checkOutputNames_collision (left right rightKeys : List String) (mode : KeyOutput)
    (name : String) (inLeft : name ∈ left) (inRight : name ∈ right)
    (kept : mode = .both ∨ name ∉ rightKeys) :
    checkOutputNames left right rightKeys mode = false := by
  apply Bool.eq_false_iff.mpr
  intro checked
  have nodup := (checkOutputNames_iff left right rightKeys mode).mp checked
  unfold outputNames at nodup
  apply (List.nodup_append.mp nodup).2.2 name inLeft name _ rfl
  cases mode with
  | coalesced => exact List.mem_filter.mpr ⟨inRight, decide_eq_true (kept.resolve_left (by simp))⟩
  | both => exact inRight

def Matches (l : Row left) (r : Row right) : Prop :=
  ∃ k, keys.leftKey l = some k ∧ keys.rightKey r = some k

def matchesKey (l : Row left) (r : Row right) : Bool :=
  match keys.leftKey l with
  | none => false
  | some k => decide (keys.rightKey r = some k)

theorem matches_iff (l : Row left) (r : Row right) :
    keys.matchesKey l r = true ↔ keys.Matches l r := by
  cases h : keys.leftKey l <;> simp [matchesKey, Matches, h]

omit [DecidableEq key] in
theorem missing_left_no_match (l : Row left) (r : Row right)
    (missing : keys.leftKey l = none) : ¬ keys.Matches l r := by
  simp [Matches, missing]

omit [DecidableEq key] in
theorem missing_right_no_match (l : Row left) (r : Row right)
    (missing : keys.rightKey r = none) : ¬ keys.Matches l r := by
  simp [Matches, missing]

def rightMatches (l : Row left) : List (Row right) :=
  (List.finRange right.size).filter (keys.matchesKey l)

def leftMatches (r : Row right) : List (Row left) :=
  (List.finRange left.size).filter (fun l => keys.matchesKey l r)

@[simp] theorem mem_rightMatches (l : Row left) (r : Row right) :
    r ∈ keys.rightMatches l ↔ keys.Matches l r := by
  simp [rightMatches, List.mem_finRange, matches_iff]

@[simp] theorem mem_leftMatches (l : Row left) (r : Row right) :
    l ∈ keys.leftMatches r ↔ keys.Matches l r := by
  simp [leftMatches, List.mem_finRange, matches_iff]

theorem rightMatches_nodup (l : Row left) : (keys.rightMatches l).Nodup :=
  List.filter_sublist.nodup (List.nodup_finRange _)

theorem leftMatches_nodup (r : Row right) : (keys.leftMatches r).Nodup :=
  List.filter_sublist.nodup (List.nodup_finRange _)

theorem rightMatches_nonempty (l : Row left) :
    keys.rightMatches l ≠ [] ↔ ∃ r, keys.Matches l r := by
  rw [← List.isEmpty_eq_false_iff, List.isEmpty_eq_false_iff_exists_mem]
  simp only [keys.mem_rightMatches]

theorem leftMatches_nonempty (r : Row right) :
    keys.leftMatches r ≠ [] ↔ ∃ l, keys.Matches l r := by
  rw [← List.isEmpty_eq_false_iff, List.isEmpty_eq_false_iff_exists_mem]
  simp only [keys.mem_leftMatches]

inductive Relationship where
  | oneToOne | manyToOne | oneToMany | manyToMany

def Relationship.limitsLeft : Relationship → Bool
  | .oneToOne | .manyToOne => true
  | .oneToMany | .manyToMany => false

def Relationship.limitsRight : Relationship → Bool
  | .oneToOne | .oneToMany => true
  | .manyToOne | .manyToMany => false

def UniqueMatches (relation : Relationship) : Prop :=
  (relation.limitsLeft = true → ∀ l a b, keys.Matches l a → keys.Matches l b → a = b) ∧
  (relation.limitsRight = true → ∀ r a b, keys.Matches a r → keys.Matches b r → a = b)

def checkRelationship (relation : Relationship) : Bool :=
  (!relation.limitsLeft ||
    (List.finRange left.size).all (fun l => (keys.rightMatches l).length ≤ 1)) &&
  (!relation.limitsRight ||
    (List.finRange right.size).all (fun r => (keys.leftMatches r).length ≤ 1))

private theorem length_le_one_iff {rows : List α} (unique : rows.Nodup) :
    rows.length ≤ 1 ↔ ∀ a b, a ∈ rows → b ∈ rows → a = b := by
  cases rows with
  | nil => simp
  | cons first rest =>
    cases rest with
    | nil => simp
    | cons second rest =>
      constructor
      · simp
      · intro all
        have same := all first second (by simp) (by simp)
        subst second
        exact False.elim ((List.nodup_cons.mp unique).1 (by simp))

theorem checkRelationship_iff (relation : Relationship) :
    keys.checkRelationship relation = true ↔ keys.UniqueMatches relation := by
  cases relation <;>
    simp [checkRelationship, UniqueMatches, Relationship.limitsLeft, Relationship.limitsRight,
      List.all_eq_true, List.mem_finRange, length_le_one_iff, rightMatches_nodup,
      leftMatches_nodup]

inductive Kind where
  | inner | left | right | full

def Kind.coversLeft : Kind → Bool
  | .right => false
  | _ => true

def Kind.coversRight : Kind → Bool
  | .left => false
  | _ => true

def Kind.retainsLeft : Kind → Bool
  | .left | .full => true
  | .inner | .right => false

def Kind.retainsRight : Kind → Bool
  | .right | .full => true
  | .inner | .left => false

def Covered (kind : Kind) : Prop :=
  (kind.coversLeft = true → ∀ l, ∃ r, keys.Matches l r) ∧
  (kind.coversRight = true → ∀ r, ∃ l, keys.Matches l r)

def checkCoverage (kind : Kind) : Bool :=
  (!kind.coversLeft || (List.finRange left.size).all (fun l => !(keys.rightMatches l).isEmpty)) &&
  (!kind.coversRight || (List.finRange right.size).all (fun r => !(keys.leftMatches r).isEmpty))

theorem checkCoverage_iff (kind : Kind) :
    keys.checkCoverage kind = true ↔ keys.Covered kind := by
  cases kind <;>
    simp [checkCoverage, Covered, Kind.coversLeft, Kind.coversRight, List.all_eq_true,
      List.mem_finRange, rightMatches_nonempty, leftMatches_nonempty]

-- Provenance distinguishes matched rows from the two kinds of outer padding.
inductive Origin (left right : Domain) where
  | matched (l : Row left) (r : Row right)
  | leftOnly (l : Row left)
  | rightOnly (r : Row right)
  deriving DecidableEq

def Origin.leftRow : Origin left right → Option (Row left)
  | .matched l _ | .leftOnly l => some l
  | .rightOnly _ => none

def Origin.rightRow : Origin left right → Option (Row right)
  | .matched _ r | .rightOnly r => some r
  | .leftOnly _ => none

def Origin.coalescedKey (keys : JoinKeys left right key) : Origin left right → Option key
  | .matched l _ | .leftOnly l => keys.leftKey l
  | .rightOnly r => keys.rightKey r

def rows (kind : Kind) : List (Origin left right) :=
  (List.finRange left.size).flatMap (fun l => (keys.rightMatches l).map (.matched l)) ++
  (if kind.retainsLeft then
    ((List.finRange left.size).filter (fun l => (keys.rightMatches l).isEmpty)).map .leftOnly
    else []) ++
  (if kind.retainsRight then
    ((List.finRange right.size).filter (fun r => (keys.leftMatches r).isEmpty)).map .rightOnly
    else [])

theorem mem_rows_iff (kind : Kind) (origin : Origin left right) :
    origin ∈ keys.rows kind ↔
      match origin with
      | .matched l r => keys.Matches l r
      | .leftOnly l => kind.retainsLeft = true ∧ ¬ ∃ r, keys.Matches l r
      | .rightOnly r => kind.retainsRight = true ∧ ¬ ∃ l, keys.Matches l r := by
  cases kind <;> cases origin <;>
    simp [rows, Kind.retainsLeft, Kind.retainsRight, List.mem_finRange,
      ← keys.rightMatches_nonempty, ← keys.leftMatches_nonempty]

theorem matched_coalescedKey (kind : Kind) (l : Row left) (r : Row right)
    (emitted : Origin.matched l r ∈ keys.rows kind) :
    ∃ k, (Origin.matched l r).coalescedKey keys = some k ∧ keys.rightKey r = some k :=
  (keys.mem_rows_iff kind (.matched l r)).mp emitted

theorem left_join_has_left_source (origin : Origin left right)
    (emitted : origin ∈ keys.rows .left) : ∃ l, origin.leftRow = some l := by
  cases origin with
  | matched l _ => exact ⟨l, rfl⟩
  | leftOnly l => exact ⟨l, rfl⟩
  | rightOnly r => cases ((keys.mem_rows_iff .left (.rightOnly r)).mp emitted).1

theorem right_join_has_right_source (origin : Origin left right)
    (emitted : origin ∈ keys.rows .right) : ∃ r, origin.rightRow = some r := by
  cases origin with
  | matched _ r => exact ⟨r, rfl⟩
  | leftOnly l => cases ((keys.mem_rows_iff .right (.leftOnly l)).mp emitted).1
  | rightOnly r => exact ⟨r, rfl⟩

theorem rows_nodup (kind : Kind) : (keys.rows kind).Nodup := by
  have matched : ((List.finRange left.size).flatMap
      (fun l => (keys.rightMatches l).map (Origin.matched l))).Nodup := by
    rw [List.Nodup, List.pairwise_flatMap]
    constructor
    · intro l _
      exact List.pairwise_map.mpr ((keys.rightMatches_nodup l).imp (by simp))
    · apply (List.nodup_finRange left.size).imp
      intro a b different x hx y hy
      obtain ⟨_, _, rfl⟩ := List.mem_map.mp hx
      obtain ⟨_, _, rfl⟩ := List.mem_map.mp hy
      exact fun same => different (Origin.matched.inj same).1
  have leftOnly : (((List.finRange left.size).filter
      (fun l => (keys.rightMatches l).isEmpty)).map (Origin.leftOnly (right := right))).Nodup :=
    List.pairwise_map.mpr ((List.filter_sublist.nodup (List.nodup_finRange _)).imp (by simp))
  have rightOnly : (((List.finRange right.size).filter
      (fun r => (keys.leftMatches r).isEmpty)).map (Origin.rightOnly (left := left))).Nodup :=
    List.pairwise_map.mpr ((List.filter_sublist.nodup (List.nodup_finRange _)).imp (by simp))
  cases kind <;>
    simp [rows, Kind.retainsLeft, Kind.retainsRight, List.nodup_append, matched, leftOnly, rightOnly]
  · rintro _ _ _ _ rfl _ _ different
    cases different
  · rintro _ _ _ _ rfl _ _ different
    cases different
  · rintro _ _ _ _ rfl _ (⟨_, _, rfl⟩ | ⟨_, _, rfl⟩) different <;> cases different

-- A key on the left can distinguish output rows when each left row has
-- at most one match, provided both output rows have a left source.
theorem left_source_unique (kind : Kind)
    (unique : keys.UniqueMatches .manyToOne) {first second : Origin left right} {l : Row left}
    (firstIn : first ∈ keys.rows kind) (secondIn : second ∈ keys.rows kind)
    (firstSource : first.leftRow = some l) (secondSource : second.leftRow = some l) :
    first = second := by
  have firstRule := (keys.mem_rows_iff kind first).mp firstIn
  have secondRule := (keys.mem_rows_iff kind second).mp secondIn
  cases first <;> cases second <;> simp [Origin.leftRow] at firstSource secondSource
  all_goals subst_vars
  · rw [unique.1 rfl _ _ _ firstRule secondRule]
  · exact False.elim (secondRule.2 ⟨_, firstRule⟩)
  · exact False.elim (firstRule.2 ⟨_, secondRule⟩)
  · rfl

theorem right_source_unique (kind : Kind)
    (unique : keys.UniqueMatches .oneToMany) {first second : Origin left right} {r : Row right}
    (firstIn : first ∈ keys.rows kind) (secondIn : second ∈ keys.rows kind)
    (firstSource : first.rightRow = some r) (secondSource : second.rightRow = some r) :
    first = second := by
  have firstRule := (keys.mem_rows_iff kind first).mp firstIn
  have secondRule := (keys.mem_rows_iff kind second).mp secondIn
  cases first <;> cases second <;> simp [Origin.rightRow] at firstSource secondSource
  all_goals subst_vars
  · rw [unique.2 rfl _ _ _ firstRule secondRule]
  · exact False.elim (secondRule.2 ⟨_, firstRule⟩)
  · exact False.elim (firstRule.2 ⟨_, secondRule⟩)
  · rfl

theorem left_join_preserves_key (label : Row left → α)
    (distinct : ∀ a b, label a = label b → a = b)
    (unique : keys.UniqueMatches .manyToOne) {a b : Origin left right}
    (first : a ∈ keys.rows .left) (second : b ∈ keys.rows .left)
    (same : a.leftRow.map label = b.leftRow.map label) : a = b := by
  obtain ⟨l₁, left₁⟩ := keys.left_join_has_left_source a first
  obtain ⟨l₂, left₂⟩ := keys.left_join_has_left_source b second
  rw [left₁, left₂] at same
  have sameSource := distinct l₁ l₂ (Option.some.inj same)
  subst l₂
  exact keys.left_source_unique .left unique first second left₁ left₂

theorem right_join_preserves_key (label : Row right → α)
    (distinct : ∀ a b, label a = label b → a = b)
    (unique : keys.UniqueMatches .oneToMany) {a b : Origin left right}
    (first : a ∈ keys.rows .right) (second : b ∈ keys.rows .right)
    (same : a.rightRow.map label = b.rightRow.map label) : a = b := by
  obtain ⟨r₁, right₁⟩ := keys.right_join_has_right_source a first
  obtain ⟨r₂, right₂⟩ := keys.right_join_has_right_source b second
  rw [right₁, right₂] at same
  have sameSource := distinct r₁ r₂ (Option.some.inj same)
  subst r₂
  exact keys.right_source_unique .right unique first second right₁ right₂

omit [DecidableEq key] in
theorem unique_right_key_limits_left
    (unique : ∀ a b k, keys.rightKey a = some k → keys.rightKey b = some k → a = b) :
    keys.UniqueMatches .manyToOne := by
  refine ⟨?_, by simp [Relationship.limitsRight]⟩
  intro _ _ _ _ ⟨a, leftA, rightA⟩ ⟨b, leftB, rightB⟩
  have same := Option.some.inj (leftA.symm.trans leftB)
  subst b
  exact unique _ _ a rightA rightB

omit [DecidableEq key] in
theorem unique_left_key_limits_right
    (unique : ∀ a b k, keys.leftKey a = some k → keys.leftKey b = some k → a = b) :
    keys.UniqueMatches .oneToMany := by
  refine ⟨by simp [Relationship.limitsLeft], ?_⟩
  intro _ _ _ _ ⟨a, leftA, rightA⟩ ⟨b, leftB, rightB⟩
  have same := Option.some.inj (rightA.symm.trans rightB)
  subst b
  exact unique _ _ a leftA leftB

theorem inner_join_preserves_left_key (label : Row left → α)
    (distinct : ∀ a b, label a = label b → a = b)
    (unique : keys.UniqueMatches .manyToOne) {a b : Origin left right}
    (first : a ∈ keys.rows .inner) (second : b ∈ keys.rows .inner)
    (same : a.leftRow.map label = b.leftRow.map label) : a = b := by
  have included : ∀ origin, origin ∈ keys.rows .inner → origin ∈ keys.rows .left := by
    intro origin member
    cases origin <;> simp [mem_rows_iff, Kind.retainsLeft, Kind.retainsRight] at member ⊢
    exact member
  exact keys.left_join_preserves_key label distinct unique (included a first) (included b second) same

theorem inner_join_preserves_right_key (label : Row right → α)
    (distinct : ∀ a b, label a = label b → a = b)
    (unique : keys.UniqueMatches .oneToMany) {a b : Origin left right}
    (first : a ∈ keys.rows .inner) (second : b ∈ keys.rows .inner)
    (same : a.rightRow.map label = b.rightRow.map label) : a = b := by
  have included : ∀ origin, origin ∈ keys.rows .inner → origin ∈ keys.rows .right := by
    intro origin member
    cases origin <;> simp [mem_rows_iff, Kind.retainsLeft, Kind.retainsRight] at member ⊢
    exact member
  exact keys.right_join_preserves_key label distinct unique (included a first) (included b second) same

omit [DecidableEq key] in
theorem coalesced_key_present (leftPresent : ∀ l, ∃ k, keys.leftKey l = some k)
    (rightPresent : ∀ r, ∃ k, keys.rightKey r = some k) (origin : Origin left right) :
    ∃ k, origin.coalescedKey keys = some k := by
  cases origin with
  | matched l _ | leftOnly l => exact leftPresent l
  | rightOnly r => exact rightPresent r

theorem full_join_left_source_iff
    (unique : ∀ a b k, keys.leftKey a = some k → keys.leftKey b = some k → a = b)
    (origin : Origin left right) (emitted : origin ∈ keys.rows .full)
    (value : origin.coalescedKey keys = some k) (l : Row left) :
    origin.leftRow = some l ↔ keys.leftKey l = some k := by
  cases origin with
  | matched source _ | leftOnly source =>
    change keys.leftKey source = some k at value
    rw [Origin.leftRow, Option.some.injEq]
    exact ⟨fun same => same ▸ value, fun atRow => unique source l k value atRow⟩
  | rightOnly r =>
    change keys.rightKey r = some k at value
    have unmatched := ((keys.mem_rows_iff .full (.rightOnly r)).mp emitted).2
    exact ⟨by simp [Origin.leftRow], fun atRow => False.elim (unmatched ⟨l, k, atRow, value⟩)⟩

theorem full_join_right_source_iff
    (unique : ∀ a b k, keys.rightKey a = some k → keys.rightKey b = some k → a = b)
    (origin : Origin left right) (emitted : origin ∈ keys.rows .full)
    (value : origin.coalescedKey keys = some k) (r : Row right) :
    origin.rightRow = some r ↔ keys.rightKey r = some k := by
  have fromRight (source : Row right) (atSource : keys.rightKey source = some k) :
      some source = some r ↔ keys.rightKey r = some k := by
    rw [Option.some.injEq]
    exact ⟨fun same => same ▸ atSource, fun atRow => unique source r k atSource atRow⟩
  cases origin with
  | matched l source =>
    obtain ⟨matchedKey, fromLeft, rightValue⟩ := keys.matched_coalescedKey .full l source emitted
    have same := Option.some.inj (fromLeft.symm.trans value)
    exact fromRight source (same ▸ rightValue)
  | leftOnly l =>
    change keys.leftKey l = some k at value
    have unmatched := ((keys.mem_rows_iff .full (.leftOnly l)).mp emitted).2
    exact ⟨by simp [Origin.rightRow], fun atRow => False.elim (unmatched ⟨r, k, value, atRow⟩)⟩
  | rightOnly source => exact fromRight source value

theorem full_join_preserves_required_coalesced_key
    (leftPresent : ∀ l, ∃ k, keys.leftKey l = some k)
    (rightPresent : ∀ r, ∃ k, keys.rightKey r = some k)
    (uniqueLeft : ∀ a b k, keys.leftKey a = some k → keys.leftKey b = some k → a = b)
    (uniqueRight : ∀ a b k, keys.rightKey a = some k → keys.rightKey b = some k → a = b)
    {a b : Origin left right} (first : a ∈ keys.rows .full) (second : b ∈ keys.rows .full)
    (same : a.coalescedKey keys = b.coalescedKey keys) : a = b := by
  obtain ⟨k, keyA⟩ := keys.coalesced_key_present leftPresent rightPresent a
  have keyB := same.symm.trans keyA
  have leftSame : a.leftRow = b.leftRow := by
    apply Option.ext
    intro row
    exact (keys.full_join_left_source_iff uniqueLeft a first keyA row).trans
      (keys.full_join_left_source_iff uniqueLeft b second keyB row).symm
  have rightSame : a.rightRow = b.rightRow := by
    apply Option.ext
    intro row
    exact (keys.full_join_right_source_iff uniqueRight a first keyA row).trans
      (keys.full_join_right_source_iff uniqueRight b second keyB row).symm
  cases a <;> cases b <;> simp_all [Origin.leftRow, Origin.rightRow]

inductive MissingKeys where
  | skip | error

def checkMissing (policy : MissingKeys) : Bool :=
  match policy with
  | .skip => true
  | .error =>
    (List.finRange left.size).all (fun l => (keys.leftKey l).isSome) &&
    (List.finRange right.size).all (fun r => (keys.rightKey r).isSome)

omit [DecidableEq key] in
theorem checkMissing_error_iff : keys.checkMissing .error = true ↔
    (∀ l, ∃ k, keys.leftKey l = some k) ∧ (∀ r, ∃ k, keys.rightKey r = some k) := by
  simp [checkMissing, List.all_eq_true, List.mem_finRange, Option.isSome_iff_exists]

-- The declared relationship, or evidence for it, is supplied by the caller.
def run (kind : Kind) (relation : Relationship) (missing : MissingKeys) (requireCoverage : Bool) :
    Option (List (Origin left right)) :=
  if keys.checkMissing missing && keys.checkRelationship relation &&
      (!requireCoverage || keys.checkCoverage kind) then some (keys.rows kind)
  else none

theorem run_succeeds_iff (kind : Kind) (relation : Relationship) (missing : MissingKeys)
    (requireCoverage : Bool) (result : List (Origin left right)) :
    keys.run kind relation missing requireCoverage = some result ↔
      keys.checkMissing missing = true ∧ keys.UniqueMatches relation ∧
        (requireCoverage = true → keys.Covered kind) ∧ result = keys.rows kind := by
  unfold run
  have checks :
      (keys.checkMissing missing && keys.checkRelationship relation &&
        (!requireCoverage || keys.checkCoverage kind)) = true ↔
        keys.checkMissing missing = true ∧ keys.UniqueMatches relation ∧
          (requireCoverage = true → keys.Covered kind) := by
    cases requireCoverage <;> simp [checkRelationship_iff, checkCoverage_iff, and_assoc]
  rw [← and_assoc (a := keys.UniqueMatches relation), ← and_assoc, ← checks]
  split <;> simp_all [eq_comm (a := keys.rows kind) (b := result)]

def filterLeft (matched : Bool) : List (Row left) :=
  (List.finRange left.size).filter (fun l => !(keys.rightMatches l).isEmpty == matched)

theorem filterLeft_nodup (matched : Bool) : (keys.filterLeft matched).Nodup :=
  List.filter_sublist.nodup (List.nodup_finRange _)

theorem mem_semi_iff (l : Row left) : l ∈ keys.filterLeft true ↔ ∃ r, keys.Matches l r := by
  simp [filterLeft, List.mem_finRange, rightMatches_nonempty]

theorem mem_anti_iff (l : Row left) : l ∈ keys.filterLeft false ↔ ¬ ∃ r, keys.Matches l r := by
  simp [filterLeft, List.mem_finRange, ← keys.rightMatches_nonempty]

def runFilterLeft (matched : Bool) (missing : MissingKeys) : Option (List (Row left)) :=
  if keys.checkMissing missing then some (keys.filterLeft matched) else none

theorem runFilterLeft_succeeds_iff (matched : Bool) (missing : MissingKeys)
    (result : List (Row left)) :
    keys.runFilterLeft matched missing = some result ↔
      keys.checkMissing missing = true ∧ result = keys.filterLeft matched := by
  unfold runFilterLeft
  split <;> simp_all [eq_comm (a := keys.filterLeft matched) (b := result)]

end JoinKeys
end Rupam
