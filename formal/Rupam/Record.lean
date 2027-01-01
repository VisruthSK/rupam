import Rupam.Core

namespace Rupam

def field (read : ρ → α) (record : Option ρ) : Option α :=
  record.map read

def optionalField (read : ρ → Option α) (record : Option ρ) : Option α :=
  record.bind read

theorem field_of_missing (read : ρ → α) : field read none = none := rfl

theorem path_reads_the_inner_record (outer : ρ → σ) (inner : σ → α) (record : Option ρ) :
    field inner (field outer record) = field (fun held => inner (outer held)) record := by
  cases record <;> rfl

theorem path_through_optional_records (outer : ρ → Option σ) (inner : σ → Option α)
    (record : Option ρ) :
    optionalField inner (optionalField outer record) =
      optionalField (fun held => optionalField inner (outer held)) record := by
  cases record <;> rfl

def stored (record : Option (α × β)) : Option α × Option β :=
  (record.map Prod.fst, record.map Prod.snd)

def loaded : Option α × Option β → Option (α × β)
  | (some required, some rest) => some (required, rest)
  | _ => none

theorem required_field_keeps_missing_records (record : Option (α × β)) :
    loaded (stored record) = record := by
  cases record <;> rfl

theorem optional_fields_lose_missing_records :
    ¬ ∃ load : Option α → Option (Option α), ∀ record, load (record.bind id) = record := by
  intro ⟨load, keeps⟩
  have missing := keeps none
  have empty := keeps (some none)
  simp only [Option.bind] at missing empty
  exact absurd (missing.symm.trans empty) (by simp)

end Rupam
