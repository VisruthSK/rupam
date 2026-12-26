import Rupam.QualificationCheck

namespace Rupam

inductive SchemeSort where
  | base
  | cell
  | shape
  | requirements
  | flag
  | type

abbrev SchemeSort.denote : SchemeSort → Type
  | .base => Base
  | .cell => Ty
  | .shape => Shape
  | .requirements => List Requirement
  | .flag => Bool
  | .type => QualifiedType

inductive SchemeVariable : List SchemeSort → SchemeSort → Type where
  | first : SchemeVariable (sort :: rest) sort
  | next : SchemeVariable rest sort → SchemeVariable (other :: rest) sort

def SchemeVariable.weaken (slot : SchemeVariable scope sort) :
    (added : List SchemeSort) → SchemeVariable (added ++ scope) sort
  | [] => slot
  | _ :: rest => .next (slot.weaken rest)

abbrev SchemeValuation (scope : List SchemeSort) :=
  ∀ {sort}, SchemeVariable scope sort → sort.denote

def SchemeValuation.lexical (valuation : SchemeValuation (quantified ++ scope)) :
    SchemeValuation scope :=
  fun slot => valuation (slot.weaken quantified)

inductive SchemeTerm (scope : List SchemeSort) : SchemeSort → Type where
  | variable : SchemeVariable scope sort → SchemeTerm scope sort
  | constant : sort.denote → SchemeTerm scope sort
  | required : SchemeTerm scope .base → SchemeTerm scope .cell
  | optional : SchemeTerm scope .base → SchemeTerm scope .cell
  | data : SchemeTerm scope .shape → SchemeTerm scope .cell → SchemeTerm scope .type
  | calculation : SchemeTerm scope .cell → SchemeTerm scope .type
  | pointwise : SchemeTerm scope .cell → SchemeTerm scope .cell → SchemeTerm scope .type
  | contextual : SchemeTerm scope .requirements → SchemeTerm scope .type → SchemeTerm scope .type →
      SchemeTerm scope .type

def SchemeTerm.eval (valuation : SchemeValuation scope) : SchemeTerm scope sort → sort.denote
  | .variable slot => valuation slot
  | .constant value => value
  | .required base => .required (base.eval valuation)
  | .optional base => .optional (base.eval valuation)
  | .data shape cell => .data (shape.eval valuation) (cell.eval valuation)
  | .calculation cell => .calculation (cell.eval valuation)
  | .pointwise input output => .pointwise (input.eval valuation) (output.eval valuation)
  | .contextual needs input output =>
    .contextual (needs.eval valuation) (input.eval valuation) (output.eval valuation)

abbrev SchemeSubstitution (source target : List SchemeSort) :=
  ∀ {sort}, SchemeVariable source sort → SchemeTerm target sort

private def SchemeSubstitution.cons (head : SchemeTerm target sort)
    (tail : SchemeSubstitution source target) : SchemeSubstitution (sort :: source) target
  | _, .first => head
  | _, .next slot => tail slot

def SchemeSubstitution.valuation (replace : SchemeSubstitution source target)
    (valuation : SchemeValuation target) : SchemeValuation source :=
  fun slot => (replace slot).eval valuation

def SchemeTerm.substitute (replace : SchemeSubstitution source target) :
    SchemeTerm source sort → SchemeTerm target sort
  | .variable slot => replace slot
  | .constant value => .constant value
  | .required base => .required (base.substitute replace)
  | .optional base => .optional (base.substitute replace)
  | .data shape cell => .data (shape.substitute replace) (cell.substitute replace)
  | .calculation cell => .calculation (cell.substitute replace)
  | .pointwise input output => .pointwise (input.substitute replace) (output.substitute replace)
  | .contextual needs input output =>
    .contextual (needs.substitute replace) (input.substitute replace) (output.substitute replace)

theorem SchemeTerm.eval_substitute (term : SchemeTerm source sort)
    (replace : SchemeSubstitution source target) (valuation : SchemeValuation target) :
    (term.substitute replace).eval valuation = term.eval (replace.valuation valuation) := by
  induction term <;> simp_all [substitute, eval, SchemeSubstitution.valuation]

structure SchemeInterface (scope : List SchemeSort) where
  type : SchemeTerm scope .type
  needs : SchemeTerm scope .requirements
  scalarOnly : SchemeTerm scope .flag

def SchemeInterface.eval (interface : SchemeInterface scope) (valuation : SchemeValuation scope) :
    QualifiedJudgment :=
  ⟨interface.type.eval valuation, interface.needs.eval valuation, interface.scalarOnly.eval valuation⟩

def SchemeInterface.substitute (interface : SchemeInterface source)
    (replace : SchemeSubstitution source target) : SchemeInterface target :=
  ⟨interface.type.substitute replace, interface.needs.substitute replace,
    interface.scalarOnly.substitute replace⟩

-- Residual schemes retain qualifiers. Solving or simplifying them can
-- restrict how they are displayed, but must preserve their instances.
structure ResidualScheme (scope : List SchemeSort) where
  quantified : List SchemeSort
  interface : SchemeInterface (quantified ++ scope)
  qualifies : SchemeValuation (quantified ++ scope) → Qualification

def ResidualScheme.Sound (scheme : ResidualScheme scope) (source : QualifiedSource)
    (environment : SchemeValuation scope → List QualifiedBinding) : Prop :=
  ∀ valuation, (scheme.qualifies valuation).Holds →
    Qualifies (environment valuation.lexical) source (scheme.interface.eval valuation)

structure ResidualScheme.Instance (general specific : ResidualScheme scope) where
  substitute : SchemeSubstitution (general.quantified ++ scope) (specific.quantified ++ scope)
  fixesLexical : ∀ {sort} (slot : SchemeVariable scope sort),
    substitute (slot.weaken general.quantified) = .variable (slot.weaken specific.quantified)
  interface_eq : general.interface.substitute substitute = specific.interface
  entails : ∀ valuation, (specific.qualifies valuation).Holds →
    (general.qualifies (substitute.valuation valuation)).Holds

theorem SchemeInterface.eval_substitute (interface : SchemeInterface source)
    (replace : SchemeSubstitution source target) (valuation : SchemeValuation target) :
    (interface.substitute replace).eval valuation = interface.eval (replace.valuation valuation) := by
  simp only [SchemeInterface.substitute, SchemeInterface.eval, SchemeTerm.eval_substitute]

theorem ResidualScheme.Instance.sound {general specific : ResidualScheme scope}
    (instanceOf : general.Instance specific)
    (sound : general.Sound source environment) : specific.Sound source environment := by
  intro valuation qualifies
  let generalValuation : SchemeValuation (general.quantified ++ scope) :=
    SchemeSubstitution.valuation instanceOf.substitute valuation
  have lexical : (generalValuation.lexical : SchemeValuation scope) =
      (valuation.lexical : SchemeValuation scope) := by
    funext sort slot
    change (instanceOf.substitute (slot.weaken general.quantified)).eval valuation =
      valuation (slot.weaken specific.quantified)
    rw [instanceOf.fixesLexical]
    rfl
  have typed := sound generalValuation (instanceOf.entails valuation qualifies)
  rw [lexical, ← SchemeInterface.eval_substitute, instanceOf.interface_eq] at typed
  exact typed

-- A change of residual constraints may replace the generated scheme when it
-- preserves the interface and the valid valuations pointwise.
def ResidualScheme.withQualification (scheme : ResidualScheme scope)
    (qualifies : SchemeValuation (scheme.quantified ++ scope) → Qualification) :
    ResidualScheme scope :=
  { scheme with qualifies }

private theorem SchemeTerm.substitute_identity (term : SchemeTerm scope sort) :
    term.substitute (fun slot => .variable slot) = term := by
  induction term <;> simp_all [SchemeTerm.substitute]

private theorem SchemeInterface.substitute_identity (interface : SchemeInterface scope) :
    interface.substitute (fun slot => .variable slot) = interface := by
  cases interface
  simp only [SchemeInterface.substitute, SchemeTerm.substitute_identity]

private theorem SchemeTerm.substitute_comp (term : SchemeTerm source sort)
    (first : SchemeSubstitution source middle) (second : SchemeSubstitution middle target) :
    (term.substitute first).substitute second =
      term.substitute (fun slot => (first slot).substitute second) := by
  induction term <;> simp_all [SchemeTerm.substitute]

private theorem SchemeInterface.substitute_comp (interface : SchemeInterface source)
    (first : SchemeSubstitution source middle) (second : SchemeSubstitution middle target) :
    (interface.substitute first).substitute second =
      interface.substitute (fun slot => (first slot).substitute second) := by
  simp only [SchemeInterface.substitute, SchemeTerm.substitute_comp]

def ResidualScheme.Instance.trans {general middle specific : ResidualScheme scope}
    (first : general.Instance middle) (second : middle.Instance specific) :
    general.Instance specific := by
  let compose : SchemeSubstitution (general.quantified ++ scope) (specific.quantified ++ scope) :=
    fun slot => (first.substitute slot).substitute second.substitute
  refine ⟨compose, ?_, ?_, ?_⟩
  · intro sort slot
    change (first.substitute (slot.weaken general.quantified)).substitute second.substitute = _
    rw [first.fixesLexical]
    exact second.fixesLexical slot
  · rw [← SchemeInterface.substitute_comp, first.interface_eq, second.interface_eq]
  · intro valuation valid
    have agrees : (SchemeSubstitution.valuation compose valuation : SchemeValuation _) =
        (SchemeSubstitution.valuation first.substitute
          (SchemeSubstitution.valuation second.substitute valuation) : SchemeValuation _) := by
      funext sort slot
      exact (first.substitute slot).eval_substitute second.substitute valuation
    rw [agrees]
    exact first.entails _ (second.entails valuation valid)

def ResidualScheme.Instance.qualification_congr (general : ResidualScheme scope)
    (instanceOf : general.Instance specific)
    (qualifies : SchemeValuation (general.quantified ++ scope) → Qualification)
    (preserves : ∀ valuation, (qualifies valuation).Holds ↔ (general.qualifies valuation).Holds) :
    (general.withQualification qualifies).Instance specific :=
  ⟨instanceOf.substitute, instanceOf.fixesLexical, instanceOf.interface_eq,
    fun valuation valid => (preserves _).mpr (instanceOf.entails valuation valid)⟩

def ResidualScheme.Instance.of_qualification (scheme : ResidualScheme scope)
    (qualifies : SchemeValuation (scheme.quantified ++ scope) → Qualification)
    (entails : ∀ valuation, (qualifies valuation).Holds → (scheme.qualifies valuation).Holds) :
    scheme.Instance (scheme.withQualification qualifies) := by
  refine ⟨fun slot => .variable slot, fun _ => rfl, scheme.interface.substitute_identity, ?_⟩
  intro valuation valid
  exact entails valuation valid

def ResidualScheme.Instance.refl (scheme : ResidualScheme scope) : scheme.Instance scheme :=
  ⟨fun slot => .variable slot, fun _ => rfl, scheme.interface.substitute_identity, fun _ valid => valid⟩

private def freeInterface : SchemeInterface (.type :: .requirements :: .flag :: scope) :=
  ⟨.variable .first, .variable (.next .first), .variable (.next (.next .first))⟩

def QualifiedSource.residual (source : QualifiedSource)
    (environment : SchemeValuation scope → List QualifiedBinding) : ResidualScheme scope :=
  { quantified := [.type, .requirements, .flag]
    interface := freeInterface
    qualifies := fun valuation =>
      (source.generate (environment valuation.lexical) (freeInterface.eval valuation)).reduceFacts }

private def ResidualScheme.factor (specific : ResidualScheme scope) :
    SchemeSubstitution (.type :: .requirements :: .flag :: scope) (specific.quantified ++ scope) :=
  SchemeSubstitution.cons specific.interface.type
    (SchemeSubstitution.cons specific.interface.needs
      (SchemeSubstitution.cons specific.interface.scalarOnly
        (fun slot => .variable (slot.weaken specific.quantified))))

theorem QualifiedSource.residual_sound (source : QualifiedSource)
    (environment : SchemeValuation scope → List QualifiedBinding) :
    (source.residual environment).Sound source environment :=
  fun valuation valid =>
    source.generation_sound (environment valuation.lexical) (freeInterface.eval valuation)
      (Qualification.reduceFacts_preserves _ |>.mp valid)

theorem QualifiedSource.residual_principal (source : QualifiedSource)
    (environment : SchemeValuation scope → List QualifiedBinding)
    (specific : ResidualScheme scope) (sound : specific.Sound source environment) :
    Nonempty ((source.residual environment).Instance specific) := by
  refine ⟨⟨specific.factor, fun _ => rfl, rfl, ?_⟩⟩
  intro valuation valid
  exact (Qualification.reduceFacts_preserves _).mpr (sound valuation valid).satisfies

theorem QualifiedSource.requalified_principal (source : QualifiedSource)
    (environment : SchemeValuation scope → List QualifiedBinding)
    (qualifies : SchemeValuation ((source.residual environment).quantified ++ scope) → Qualification)
    (preserves : ∀ valuation, (qualifies valuation).Holds ↔
      ((source.residual environment).qualifies valuation).Holds) :
    let rewritten := (source.residual environment).withQualification qualifies
    rewritten.Sound source environment ∧
      ∀ specific : ResidualScheme scope, specific.Sound source environment →
        Nonempty (rewritten.Instance specific) := by
  refine ⟨(ResidualScheme.Instance.of_qualification (source.residual environment) qualifies
    (fun valuation => (preserves valuation).mp)).sound (source.residual_sound environment), ?_⟩
  intro specific sound
  obtain ⟨factors⟩ := source.residual_principal environment specific sound
  exact ⟨ResidualScheme.Instance.qualification_congr (source.residual environment) factors qualifies preserves⟩

-- Principal representatives in the residual language have the same
-- instances, even when their quantifier lists and qualifications differ.
theorem QualifiedSource.principal_same_instances (source : QualifiedSource)
    (environment : SchemeValuation scope → List QualifiedBinding)
    (candidate : ResidualScheme scope) (sound : candidate.Sound source environment)
    (principal : ∀ specific : ResidualScheme scope, specific.Sound source environment →
      Nonempty (candidate.Instance specific)) (specific : ResidualScheme scope) :
    Nonempty (candidate.Instance specific) ↔
      Nonempty ((source.residual environment).Instance specific) := by
  obtain ⟨fromGenerated⟩ := source.residual_principal environment candidate sound
  obtain ⟨toGenerated⟩ := principal (source.residual environment) (source.residual_sound environment)
  exact ⟨fun ⟨instanceOf⟩ => ⟨fromGenerated.trans instanceOf⟩,
    fun ⟨instanceOf⟩ => ⟨toGenerated.trans instanceOf⟩⟩

-- The lexical assumption is shared by all instances, including under
-- weakening by a different number of quantified slots on each side.
theorem QualifiedSource.principal_under_givens (source : QualifiedSource)
    (environment : SchemeValuation scope → List QualifiedBinding)
    (given : SchemeValuation scope → Qualification) :
    let generated := source.residual environment
    let relative := fun scheme : ResidualScheme scope =>
      scheme.withQualification fun valuation =>
        .both (given valuation.lexical) (scheme.qualifies valuation)
    (relative generated).Sound source environment ∧
      ∀ specific : ResidualScheme scope,
        (relative specific).Sound source environment ↔
          Nonempty ((relative generated).Instance (relative specific)) := by
  intro generated relative
  have sound : (relative generated).Sound source environment := by
    intro valuation valid
    change (given valuation.lexical).Holds ∧ (generated.qualifies valuation).Holds at valid
    exact source.residual_sound environment valuation valid.2
  refine ⟨sound, fun specific => ⟨?_, fun ⟨instanceOf⟩ => instanceOf.sound sound⟩⟩
  intro valid
  refine ⟨⟨specific.factor, fun _ => rfl, rfl, ?_⟩⟩
  intro valuation admitted
  change (given valuation.lexical).Holds ∧ (specific.qualifies valuation).Holds at admitted
  exact ⟨admitted.1, (Qualification.reduceFacts_preserves _).mpr (valid valuation admitted).satisfies⟩

private def SchemeValuation.push (value : sort.denote) (valuation : SchemeValuation scope) :
    SchemeValuation (sort :: scope)
  | _, .first => value
  | _, .next slot => valuation slot

-- Every principal representative has exactly the certified interfaces at
-- each fixed lexical valuation, including needs and pointwise eligibility.
theorem QualifiedSource.principal_certificates_iff (source : QualifiedSource)
    (environment : SchemeValuation scope → List QualifiedBinding)
    (candidate : ResidualScheme scope) (sound : candidate.Sound source environment)
    (principal : ∀ specific : ResidualScheme scope, specific.Sound source environment →
      Nonempty (candidate.Instance specific))
    (lexical : SchemeValuation scope) (judgment : QualifiedJudgment) :
    (∃ valuation : SchemeValuation (candidate.quantified ++ scope),
      (valuation.lexical : SchemeValuation scope) = @lexical ∧
      (candidate.qualifies valuation).Holds ∧ candidate.interface.eval valuation = judgment) ↔
    ∃ certificate, source.verify (environment lexical) judgment certificate = true := by
  rw [source.verify_exists_iff]
  constructor
  · rintro ⟨valuation, rfl, valid, rfl⟩
    exact sound valuation valid
  · intro typed
    obtain ⟨instanceOf⟩ := principal _ (source.residual_sound environment)
    let valuation : SchemeValuation ((source.residual environment).quantified ++ scope) :=
      SchemeValuation.push (sort := .type) judgment.type
        (SchemeValuation.push (sort := .requirements) judgment.needs
          (SchemeValuation.push (sort := .flag) judgment.scalarOnly lexical))
    refine ⟨SchemeSubstitution.valuation instanceOf.substitute valuation, ?_, instanceOf.entails valuation ?_, ?_⟩
    · funext sort slot
      change (instanceOf.substitute (slot.weaken candidate.quantified)).eval valuation = lexical slot
      rw [instanceOf.fixesLexical]
      rfl
    · exact (Qualification.reduceFacts_preserves _).mpr typed.satisfies
    · rw [← SchemeInterface.eval_substitute, instanceOf.interface_eq]
      rfl

-- Eliminating a local helper preserves the principal interface. Keep a
-- witness for the definition because the body can ignore the binding.
theorem QualifiedSource.let_inline_principal (body value : QualifiedSource)
    (eligible : value.generalizable = true)
    (environment : SchemeValuation scope → List QualifiedBinding) :
    let source := QualifiedSource.letIn value body
    let inlined := (body.inlineValue value).residual environment
    let checked := inlined.withQualification fun valuation =>
      .both (.existsType (value.binding (environment valuation.lexical)))
        (inlined.qualifies valuation)
    checked.Sound source environment ∧
      ∀ specific : ResidualScheme scope,
        specific.Sound source environment ↔ Nonempty (checked.Instance specific) := by
  intro source inlined checked
  have sound : checked.Sound source environment := by
    intro valuation accepted
    change (∃ type, (value.binding (environment valuation.lexical) type).Holds) ∧
      (inlined.qualifies valuation).Holds at accepted
    obtain ⟨type, witness⟩ := accepted.1
    exact (body.let_inline_iff value eligible _ _).mpr
      ⟨⟨type, (value.binding_instances _ type).mp witness⟩,
        (body.inlineValue value).residual_sound environment valuation accepted.2⟩
  refine ⟨sound, fun specific => ⟨?_, fun ⟨instanceOf⟩ => instanceOf.sound sound⟩⟩
  intro valid
  refine ⟨⟨specific.factor, fun _ => rfl, rfl, ?_⟩⟩
  intro valuation admitted
  obtain ⟨⟨type, witness⟩, typed⟩ :=
    (body.let_inline_iff value eligible _ _).mp (valid valuation admitted)
  exact ⟨⟨type, witness.satisfies⟩, (Qualification.reduceFacts_preserves _).mpr typed.satisfies⟩

theorem QualifiedSource.inline_mutual_instances (body value : QualifiedSource)
    (eligible : value.generalizable = true)
    (environment : SchemeValuation scope → List QualifiedBinding)
    (defined : ∀ lexical, ∃ type, Qualifies (environment lexical) value (.value type)) :
    let original := (QualifiedSource.letIn value body).residual environment
    let inlined := (body.inlineValue value).residual environment
    Nonempty (original.Instance inlined) ∧ Nonempty (inlined.Instance original) := by
  constructor
  · apply QualifiedSource.residual_principal
    intro valuation valid
    exact (body.let_inline_iff value eligible _ _).mpr
      ⟨defined _, (body.inlineValue value).residual_sound environment valuation valid⟩
  · apply QualifiedSource.residual_principal
    intro valuation valid
    exact ((body.let_inline_iff value eligible _ _).mp
      ((QualifiedSource.letIn value body).residual_sound environment valuation valid)).2

end Rupam
