import Rupam.Core

namespace Rupam

-- `assert(condition, message)` and the rest of its block.
def asserted (condition : Bool) (failure : Failure) (rest : Unit → Outcome α) : Outcome α :=
  if condition then rest () else .error failure

-- A target program keeps only the rest of the block.
def erased (rest : Unit → Outcome α) : Outcome α := rest ()

theorem asserted_ok {condition : Bool} {failure : Failure} {rest : Unit → Outcome α}
    {value : α} :
    asserted condition failure rest = .ok value ↔
      condition = true ∧ erased rest = .ok value := by
  cases condition <;> simp [asserted, erased]

theorem erasure_preserves_results {condition : Bool} {failure : Failure}
    {rest : Unit → Outcome α} {value : α}
    (checked : asserted condition failure rest = .ok value) : erased rest = .ok value :=
  (asserted_ok.mp checked).2

theorem asserted_assumes {condition : Bool} {failure : Failure}
    {rest other : Unit → Outcome α}
    (same : condition = true → rest () = other ()) :
    asserted condition failure rest = asserted condition failure other := by
  cases condition <;> simp_all [asserted]

end Rupam
