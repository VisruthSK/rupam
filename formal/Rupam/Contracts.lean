import Rupam.Join

namespace Rupam

-- These checks take the complete normalized column from one snapshot.
def checkRequired (column : Row domain → Option α) : Bool :=
  (List.finRange domain.size).all fun row => (column row).isSome

theorem checkRequired_iff (column : Row domain → Option α) :
    checkRequired column = true ↔ ∀ row, ∃ value, column row = some value := by
  simp [checkRequired, List.all_eq_true, List.mem_finRange, Option.isSome_iff_exists]

def checkUniquePresent [DecidableEq α] (column : Row domain → Option α) : Bool :=
  decide (((List.finRange domain.size).filterMap column).Nodup)

theorem checkUniquePresent_iff [DecidableEq α] (column : Row domain → Option α) :
    checkUniquePresent column = true ↔ ∀ a b value, column a = some value →
      column b = some value → a = b := by
  rw [checkUniquePresent, decide_eq_true_eq, List.Nodup, List.pairwise_filterMap]
  constructor
  · intro checked a b value atA atB
    have ordered (first second : Row domain) (before : first.val < second.val)
        (atFirst : column first = some value) (atSecond : column second = some value) : False := by
      have firstBound : first.val < (List.finRange domain.size).length := by simp
      have secondBound : second.val < (List.finRange domain.size).length := by simp
      have different := List.pairwise_iff_getElem.mp checked first.val second.val
        firstBound secondBound before
      simp only [List.getElem_finRange] at different
      exact different value atFirst value atSecond rfl
    rcases Nat.lt_trichotomy a.val b.val with before | same | after
    · exact False.elim (ordered a b before atA atB)
    · exact Fin.ext same
    · exact False.elim (ordered b a after atB atA)
  · intro entails
    apply (List.nodup_finRange domain.size).imp
    intro a b different first atA second atB same
    subst second
    exact different (entails a b first atA atB)

def checkPrimaryKey [DecidableEq α] (column : Row domain → Option α) : Bool :=
  checkRequired column && checkUniquePresent column

theorem checkPrimaryKey_iff [DecidableEq α] (column : Row domain → Option α) :
    checkPrimaryKey column = true ↔
      (∀ row, ∃ value, column row = some value) ∧
      (∀ a b value, column a = some value → column b = some value → a = b) := by
  rw [checkPrimaryKey, Bool.and_eq_true, checkRequired_iff, checkUniquePresent_iff]

-- An assertion that is unknown at a missing cell can only refine present data.
def checkPresentAssertion (test : α → Bool) (column : Row domain → Option α) : Bool :=
  (List.finRange domain.size).all fun row => ((column row).map test).getD true

theorem checkPresentAssertion_iff (test : α → Bool) (column : Row domain → Option α) :
    checkPresentAssertion test column = true ↔
      ∀ row value, column row = some value → test value = true := by
  simp only [checkPresentAssertion, List.all_eq_true, List.mem_finRange, true_implies]
  constructor
  · intro checked row value found
    simpa [found] using checked row
  · intro entails row
    cases found : column row with
    | none => rfl
    | some value => exact entails row value found

theorem required_foreign_key_covers_left (keys : JoinKeys left right α) [DecidableEq α]
    (required : checkRequired keys.leftKey = true)
    (references : ∀ value, (∃ l, keys.leftKey l = some value) → ∃ r, keys.rightKey r = some value) :
    keys.checkCoverage .left = true := by
  apply (keys.checkCoverage_iff .left).mpr
  refine ⟨?_, by simp [JoinKeys.Kind.coversRight]⟩
  intro _ l
  obtain ⟨value, atLeft⟩ := (checkRequired_iff keys.leftKey).mp required l
  obtain ⟨r, atRight⟩ := references value ⟨l, atLeft⟩
  exact ⟨r, value, atLeft, atRight⟩

def checkRequiredForeignKey (keys : JoinKeys left right α) [DecidableEq α] : Bool :=
  checkRequired keys.leftKey && checkPrimaryKey keys.rightKey && keys.checkCoverage .left

theorem checkRequiredForeignKey_sound (keys : JoinKeys left right α) [DecidableEq α]
    (checked : checkRequiredForeignKey keys = true) :
    keys.Covered .left ∧ keys.UniqueMatches .manyToOne := by
  have facts : (checkRequired keys.leftKey = true ∧ checkPrimaryKey keys.rightKey = true) ∧
      keys.checkCoverage .left = true := by
    simpa only [checkRequiredForeignKey, Bool.and_eq_true] using checked
  obtain ⟨⟨_, primary⟩, coverage⟩ := facts
  exact ⟨(keys.checkCoverage_iff .left).mp coverage,
    keys.unique_right_key_limits_left ((checkPrimaryKey_iff keys.rightKey).mp primary).2⟩

end Rupam
