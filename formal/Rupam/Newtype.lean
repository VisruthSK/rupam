import Rupam.Pointwise

namespace Rupam

structure Newtype (base : Type) where
  name : String
  refinement : base → Prop

structure Wrapped (newtype : Newtype base) where
  value : base
  refined : newtype.refinement value

def Newtype.wrap (newtype : Newtype base) (value : base)
    (refined : newtype.refinement value) : Wrapped newtype :=
  ⟨value, refined⟩

theorem Newtype.unwrap_wrap (newtype : Newtype base) (value : base)
    (refined : newtype.refinement value) :
    (newtype.wrap value refined).value = value := rfl

theorem Newtype.wrap_unwrap {newtype : Newtype base} (wrapped : Wrapped newtype) :
    newtype.wrap wrapped.value wrapped.refined = wrapped := rfl

theorem Wrapped.equal_iff_values_equal {newtype : Newtype base}
    (left right : Wrapped newtype) : left = right ↔ left.value = right.value := by
  constructor
  · intro same
    rw [same]
  · intro same
    cases left
    cases right
    cases same
    rfl

theorem Wrapped.unwrap_establishes {newtype : Newtype base} (wrapped : Wrapped newtype)
    {required : base → Prop} (implied : ∀ value, newtype.refinement value → required value) :
    required wrapped.value :=
  implied wrapped.value wrapped.refined

def ScopedCalculation.unwrap {scope : EvaluationScope} {newtype : Newtype base}
    (input : ScopedCalculation scope (Option (Wrapped newtype))) :
    ScopedCalculation scope (Option base) :=
  input.map fun value => .ok (value.map Wrapped.value)

theorem ScopedCalculation.unwrap_at {scope : EvaluationScope} {newtype : Newtype base}
    (input : ScopedCalculation scope (Option (Wrapped newtype)))
    (positions : List scope.Member)
    {arguments : ValuesAt positions (Option (Wrapped newtype))}
    {output : ValuesAt positions (Option base)}
    (argumentsRead : input.run positions = .ok arguments)
    (unwrapped : input.unwrap.run positions = .ok output)
    (position : scope.Member) (member : position ∈ positions) :
    output position member = (arguments position member).map Wrapped.value :=
  (Except.ok.inj (input.map_at _ positions argumentsRead unwrapped position member)).symm

theorem ScopedCalculation.unwrap_succeeds {scope : EvaluationScope}
    {newtype : Newtype base} (input : ScopedCalculation scope (Option (Wrapped newtype)))
    (positions : List scope.Member)
    {arguments : ValuesAt positions (Option (Wrapped newtype))}
    (argumentsRead : input.run positions = .ok arguments) :
    ∃ output, input.unwrap.run positions = .ok output :=
  (input.map_succeeds_iff _ positions argumentsRead).mpr fun _ _ => ⟨_, rfl⟩

inductive Primitive where
  | int | float | bool | string | date | time
  deriving DecidableEq

inductive KeyType where
  | primitive (type : Primitive)
  | newtype (name : String) (type : Primitive)
  deriving DecidableEq

def KeyType.representation : KeyType → Primitive
  | .primitive type | .newtype _ type => type

def KeyType.join (left right : KeyType) : Option KeyType :=
  if left = right then some left else none

theorem KeyType.join_newtypes_iff (left right : String) (base : Primitive) :
    ((KeyType.newtype left base).join (.newtype right base)).isSome ↔ left = right := by
  simp [KeyType.join]

theorem KeyType.newtype_never_joins_base (name : String) (base : Primitive) :
    (KeyType.newtype name base).join (.primitive base) = none := by
  simp [KeyType.join]

theorem KeyType.join_representation {left right result : KeyType}
    (joined : left.join right = some result) :
    left.representation = result.representation ∧
      right.representation = result.representation := by
  unfold KeyType.join at joined
  split at joined
  · rename_i same
    cases joined
    exact ⟨rfl, congrArg _ same.symm⟩
  · cases joined

end Rupam
