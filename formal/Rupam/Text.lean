namespace Rupam

-- Text is its Unicode code points, and `characters(s)` is one text for each.
abbrev Text := List Char

def characters (s : Text) : List Text := s.map ([·])

theorem characters_flatten (s : Text) : (characters s).flatten = s := by
  induction s with
  | nil => rfl
  | cons head tail ih =>
    simp only [characters, List.map_cons, List.flatten_cons] at *
    rw [ih]; rfl

theorem characters_injective {s t : Text} (same : characters s = characters t) : s = t := by
  rw [← characters_flatten s, ← characters_flatten t, same]

theorem characters_append (s t : Text) :
    characters (s ++ t) = characters s ++ characters t := by
  simp [characters]

-- `str_length`, `str_starts` and `str_ends` in lib/library.rp.
def strLength (s : Text) : Nat := (characters s).length

def matchesAt (letters wanted : List Text) (before : Nat) : Bool :=
  (List.range wanted.length).all fun place => letters[before + place]? == wanted[place]?

def strStarts (s start : Text) : Bool := matchesAt (characters s) (characters start) 0

def strEnds (s ending : Text) : Bool :=
  decide ((characters ending).length ≤ (characters s).length) &&
    matchesAt (characters s) (characters ending)
      ((characters s).length - (characters ending).length)

theorem strLength_eq (s : Text) : strLength s = s.length := by
  simp [strLength, characters]

theorem matchesAt_iff (letters wanted : List Text) (before : Nat) :
    matchesAt letters wanted before = true ↔ wanted <+: letters.drop before := by
  simp only [matchesAt, List.all_eq_true, List.mem_range, beq_iff_eq,
    List.prefix_iff_getElem?, List.getElem?_drop]
  exact forall_congr' fun place => forall_congr' fun inside => by
    rw [List.getElem?_eq_getElem inside]

theorem characters_prefix (s t : Text) : characters s <+: characters t ↔ s <+: t := by
  constructor
  · rintro ⟨rest, eq⟩
    refine ⟨rest.flatten, ?_⟩
    rw [← characters_flatten t, ← eq, List.flatten_append, characters_flatten]
  · rintro ⟨rest, rfl⟩
    exact ⟨characters rest, (characters_append s rest).symm⟩

theorem strStarts_iff (s start : Text) : strStarts s start = true ↔ start <+: s := by
  rw [strStarts, matchesAt_iff, List.drop_zero, characters_prefix]

theorem strEnds_iff (s ending : Text) : strEnds s ending = true ↔ ending <:+ s := by
  have length_eq (t : Text) : (characters t).length = t.length := by simp [characters]
  have drop_eq (n : Nat) : (characters s).drop n = characters (s.drop n) := by
    simp [characters, List.map_drop]
  rw [strEnds, Bool.and_eq_true, decide_eq_true_eq, matchesAt_iff, drop_eq,
    characters_prefix, length_eq, length_eq]
  constructor
  · rintro ⟨short, starts⟩
    have : ending = s.drop (s.length - ending.length) :=
      starts.eq_of_length (by simp; omega)
    rw [this]; exact List.drop_suffix _ _
  · rintro ⟨front, rfl⟩
    simp

end Rupam
