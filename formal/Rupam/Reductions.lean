import Rupam.Scope
import Init.Data.List.MinMaxOn

namespace Rupam

def countRows (rows : List α) : Outcome RInt :=
  checkedInt (Int.ofNat rows.length)

theorem countRows_exact (rows : List α) {result : RInt}
    (counted : countRows rows = .ok result) : result.val = Int.ofNat rows.length := by
  unfold countRows checkedInt at counted
  split at counted
  · cases counted
    rfl
  · cases counted

theorem countRows_positive_iff (rows : List α) {result : RInt}
    (counted : countRows rows = .ok result) : 0 < result.val ↔ rows ≠ [] := by
  rw [countRows_exact rows counted]
  exact Int.natCast_pos.trans List.length_pos_iff

theorem countRows_overflow_iff (rows : List α) :
    countRows rows = .error .arithmeticOverflow ↔ intMax < (rows.length : Int) := by
  unfold countRows checkedInt
  split <;> rename_i fits
  · simpa using fits.2
  · have nonnegative : 0 ≤ (rows.length : Int) := Int.natCast_nonneg _
    have lower : -intMax ≤ (rows.length : Int) := Int.le_trans (by decide) nonnegative
    simp [Portable, lower, Int.not_le] at fits
    simp [fits]

-- The decisive value is true for any and false for all.
def reduceBoolean (decisive : Bool) (policy : MissingPolicy) (cells : List (Option Bool)) :
    Outcome (Option Bool) :=
  let missing := cells.any Option.isNone
  if policy == .error && missing then .error .missingValue
  else .ok (if cells.any (· == some decisive) then some decisive
    else if policy == .keep && missing then none else some (!decisive))

def anyWithPolicy := reduceBoolean true
def allWithPolicy := reduceBoolean false

theorem reduceBoolean_skip (decisive : Bool) (cells : List (Option Bool)) :
    reduceBoolean decisive .skip cells =
      .ok (some (if some decisive ∈ cells then decisive else !decisive)) := by
  by_cases found : some decisive ∈ cells <;> simp [reduceBoolean, found]

theorem reduceBoolean_keep (decisive : Bool) (cells : List (Option Bool)) :
    reduceBoolean decisive .keep cells =
      .ok (if some decisive ∈ cells then some decisive
        else if none ∈ cells then none else some (!decisive)) := by
  simp [reduceBoolean]

theorem reduceBoolean_error (decisive : Bool) (cells : List (Option Bool)) :
    reduceBoolean decisive .error cells =
      (if none ∈ cells then .error .missingValue else reduceBoolean decisive .skip cells) := by
  simp [reduceBoolean]

theorem reduceBoolean_perm (decisive : Bool) (policy : MissingPolicy)
    (permutation : cells.Perm other) :
    reduceBoolean decisive policy cells = reduceBoolean decisive policy other := by
  cases policy <;>
    simp [reduceBoolean_skip, reduceBoolean_keep, reduceBoolean_error, permutation.mem_iff]

theorem firstWithPolicy_error (cells : List (Option α)) :
    firstWithPolicy .error cells = .error .missingValue ↔ none ∈ cells := by
  unfold firstWithPolicy
  split <;> simp_all

theorem lastWithPolicy_error (cells : List (Option α)) :
    lastWithPolicy .error cells = .error .missingValue ↔ none ∈ cells := by
  simp [lastWithPolicy, firstWithPolicy_error]

private theorem sumInt_missing (cells : List (Option RInt)) :
    ((cells.filterMap id).length != cells.length) = true ↔ none ∈ cells := by
  rw [bne_iff_ne]
  have atMost := List.length_filterMap_le id cells
  have less : (cells.filterMap id).length ≠ cells.length ↔
      (cells.filterMap id).length < cells.length := by omega
  rw [less, List.length_filterMap_lt_length_iff_exists]
  simp

theorem sumInt_skip (cells : List (Option RInt)) :
    sumInt .skip cells =
      (if (cells.filterMap id).isEmpty then .ok none
        else if Portable ((cells.filterMap id).map fun x => (x.val.natAbs : Int)).sum then
          some <$> checkedInt ((cells.filterMap id).map Subtype.val).sum
        else .error .arithmeticOverflow) := by
  unfold sumInt
  cases (cells.filterMap id).length != cells.length <;> rfl

theorem sumInt_keep (cells : List (Option RInt)) :
    sumInt .keep cells = (if none ∈ cells then .ok none else sumInt .skip cells) := by
  have test := sumInt_missing cells
  unfold sumInt
  cases check : (cells.filterMap id).length != cells.length
  · have absent : none ∉ cells := fun member => Bool.false_ne_true (check.symm.trans (test.mpr member))
    simp only [check, ite_eq_right absent]
  · simp only [check, ite_eq_left (test.mp check)]
    rfl

theorem sumInt_error (cells : List (Option RInt)) :
    sumInt .error cells =
      (if none ∈ cells then .error .missingValue else sumInt .skip cells) := by
  have test := sumInt_missing cells
  unfold sumInt
  cases check : (cells.filterMap id).length != cells.length
  · have absent : none ∉ cells := fun member => Bool.false_ne_true (check.symm.trans (test.mpr member))
    simp only [check, ite_eq_right absent]
  · simp only [check, ite_eq_left (test.mp check)]

private theorem total_fits_of_magnitude (xs : List RInt)
    (fits : Portable (xs.map fun x => (x.val.natAbs : Int)).sum) :
    Portable (xs.map Subtype.val).sum := by
  have bounds : ∀ ys : List RInt,
      let m := (ys.map fun x => (x.val.natAbs : Int)).sum;
      -m ≤ (ys.map Subtype.val).sum ∧ (ys.map Subtype.val).sum ≤ m := by
    intro ys
    induction ys with
    | nil => simp
    | cons x xs ih =>
      simp only [List.map_cons, List.sum_cons]
      dsimp only at ih
      omega
  have := bounds xs
  dsimp only at this
  unfold Portable at *
  omega

theorem sumInt_skip_present_iff (cells : List (Option RInt)) :
    (∃ result, sumInt .skip cells = .ok (some result)) ↔
      (∃ value, some value ∈ cells) ∧
        Portable ((cells.filterMap id).map fun x => (x.val.natAbs : Int)).sum := by
  rw [sumInt_skip]
  have nonempty : (cells.filterMap id).isEmpty = false ↔ ∃ value, some value ∈ cells := by
    rw [List.isEmpty_eq_false_iff_exists_mem]
    simp only [List.mem_filterMap, id_eq]
    exact ⟨fun ⟨_, _, member, eq⟩ => ⟨_, eq ▸ member⟩, fun ⟨value, member⟩ =>
      ⟨value, some value, member, rfl⟩⟩
  rw [← nonempty]
  by_cases empty : (cells.filterMap id).isEmpty = true
  · simp [empty]
  · have notEmpty := Bool.eq_false_iff.mpr empty
    simp only [notEmpty, Bool.false_eq_true, ite_false, true_and, checkedInt]
    split <;> rename_i fits
    · rw [dite_eq_left (total_fits_of_magnitude _ fits)]
      exact ⟨fun _ => fits, fun _ => ⟨_, rfl⟩⟩
    · constructor
      · rintro ⟨_, impossible⟩
        cases impossible
      · exact fun h => False.elim (fits h)

theorem sumInt_skip_exact (cells : List (Option RInt)) {result : RInt}
    (reduced : sumInt .skip cells = .ok (some result)) :
    result.val = ((cells.filterMap id).map Subtype.val).sum := by
  rw [sumInt_skip] at reduced
  split at reduced
  · cases reduced
  · split at reduced <;> try contradiction
    unfold checkedInt at reduced
    split at reduced
    · cases reduced
      rfl
    · cases reduced

private def boolAsInt (value : Bool) : RInt :=
  if value then ⟨1, by decide⟩ else ⟨0, by decide⟩

def sumBool (policy : MissingPolicy) (cells : List (Option Bool)) : Outcome (Option RInt) :=
  sumInt policy (cells.map (Option.map boolAsInt))

private theorem boolCells_exact (cells : List (Option Bool)) :
    ((cells.map (Option.map boolAsInt)).filterMap id |>.map Subtype.val).sum =
      Int.ofNat (cells.countP (· == some true)) := by
  induction cells with
  | nil => rfl
  | cons cell rest ih =>
    cases cell with
    | none => exact ih
    | some value =>
      cases value
      · change 0 + ((rest.map (Option.map boolAsInt)).filterMap id |>.map Subtype.val).sum = _
        rw [Int.zero_add, ih]
        rfl
      · change 1 + ((rest.map (Option.map boolAsInt)).filterMap id |>.map Subtype.val).sum = _
        rw [ih]
        simp [Int.add_comm]

theorem sumBool_skip_exact (cells : List (Option Bool)) {result : RInt}
    (reduced : sumBool .skip cells = .ok (some result)) :
    result.val = Int.ofNat (cells.countP (· == some true)) :=
  (sumInt_skip_exact _ reduced).trans (boolCells_exact cells)

-- A minimum or maximum is chosen from the present observations.
def reduceExtremum (select : List α → Option α) (policy : MissingPolicy) (cells : List (Option α)) :
    Outcome (Option α) :=
  if cells.any Option.isNone then
    match policy with
    | .skip => .ok (select (cells.filterMap id))
    | .keep => .ok none
    | .error => .error .missingValue
  else .ok (select (cells.filterMap id))

theorem reduceExtremum_skip (select : List α → Option α) (cells : List (Option α)) :
    reduceExtremum select .skip cells = .ok (select (cells.filterMap id)) := by
  simp [reduceExtremum]

theorem reduceExtremum_keep_missing (select : List α → Option α) (cells : List (Option α))
    (missing : none ∈ cells) : reduceExtremum select .keep cells = .ok none := by
  simp [reduceExtremum, missing]

theorem reduceExtremum_error_iff (select : List α → Option α) (cells : List (Option α)) :
    reduceExtremum select .error cells = .error .missingValue ↔ none ∈ cells := by
  simp [reduceExtremum]

def minInt (policy : MissingPolicy) (cells : List (Option RInt)) : Outcome (Option RInt) :=
  reduceExtremum (List.minOn? Subtype.val) policy cells

def maxInt (policy : MissingPolicy) (cells : List (Option RInt)) : Outcome (Option RInt) :=
  reduceExtremum (List.maxOn? Subtype.val) policy cells

private theorem extremum_skipped (cells : List (Option α))
    (select : List α → Option α)
    (isMember : ∀ {values selected}, select values = some selected → selected ∈ values)
    {result : α} (evaluated : reduceExtremum select .skip cells = .ok (some result)) :
    some result ∈ cells := by
  rw [reduceExtremum_skip] at evaluated
  have member := isMember (Except.ok.inj evaluated)
  obtain ⟨cell, present, rfl⟩ := List.mem_filterMap.mp member
  exact present

theorem minInt_skip_member (cells : List (Option RInt)) {result : RInt}
    (evaluated : minInt .skip cells = .ok (some result)) : some result ∈ cells :=
  extremum_skipped cells _ List.minOn?_mem evaluated

theorem maxInt_skip_member (cells : List (Option RInt)) {result : RInt}
    (evaluated : maxInt .skip cells = .ok (some result)) : some result ∈ cells :=
  extremum_skipped cells _ List.maxOn?_mem evaluated

theorem minInt_skip_bound (cells : List (Option RInt)) {result value : RInt}
    (evaluated : minInt .skip cells = .ok (some result)) (present : some value ∈ cells) :
    result.val ≤ value.val := by
  rw [minInt, reduceExtremum_skip] at evaluated
  have member : value ∈ cells.filterMap id := List.mem_filterMap.mpr ⟨some value, present, rfl⟩
  have bound := List.apply_minOn_le_of_mem (f := fun x : RInt => x.val) member
  rw [List.minOn_eq_of_minOn?_eq_some (Except.ok.inj evaluated)] at bound
  exact bound

theorem maxInt_skip_bound (cells : List (Option RInt)) {result value : RInt}
    (evaluated : maxInt .skip cells = .ok (some result)) (present : some value ∈ cells) :
    value.val ≤ result.val := by
  rw [maxInt, reduceExtremum_skip] at evaluated
  have member : value ∈ cells.filterMap id := List.mem_filterMap.mpr ⟨some value, present, rfl⟩
  have bound := List.le_apply_maxOn_of_mem (f := fun x : RInt => x.val) member
  rw [List.maxOn_eq_of_maxOn?_eq_some (Except.ok.inj evaluated)] at bound
  exact bound

end Rupam
