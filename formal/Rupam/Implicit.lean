import Rupam.Context

namespace Rupam

inductive Presence where
  | required
  | optional
  deriving DecidableEq, Repr

def Presence.join : Presence → Presence → Presence
  | .required, other => other
  | .optional, _ => .optional

theorem Presence.join_comm (p q : Presence) : p.join q = q.join p := by
  cases p <;> cases q <;> rfl

inductive Term where
  | parameter
  | literal (presence : Presence)
  | pointwise (left right : Term)
  | reduce (demand : PolicyDemand) (input : Term)
  | call (supplied : Option MissingPolicy) (body argument : Term)

namespace Term

def presence (assumed : Presence) : Term → Presence
  | parameter => assumed
  | literal known => known
  | pointwise left right => (left.presence assumed).join (right.presence assumed)
  | reduce _ _ => .optional
  | call _ body argument => body.presence (argument.presence assumed)

def substitute : Term → Term → Term
  | parameter, value => value
  | literal known, _ => literal known
  | pointwise left right, value => pointwise (left.substitute value) (right.substitute value)
  | reduce demand input, value => reduce demand (input.substitute value)
  | call supplied body argument, value => call supplied body (argument.substitute value)

def supply (outer : Option MissingPolicy) : Term → Term
  | parameter => parameter
  | literal known => literal known
  | pointwise left right => pointwise (left.supply outer) (right.supply outer)
  | reduce demand input => reduce (demand.supply outer) (input.supply outer)
  | call supplied body argument => call (supplied <|> outer) body (argument.supply outer)

def inline : Term → Term
  | parameter => parameter
  | literal known => literal known
  | pointwise left right => pointwise left.inline right.inline
  | reduce demand input => reduce demand input.inline
  | call supplied body argument => (body.inline.supply supplied).substitute argument.inline

def latent : Term → List (PolicyDemand × Term)
  | parameter => []
  | literal _ => []
  | pointwise left right => left.latent ++ right.latent
  | reduce demand input => input.latent ++ [(demand, input)]
  | call supplied body argument =>
    argument.latent ++
      body.latent.map fun r => (r.1.supply supplied, r.2.substitute argument)

def profile (assumed : Presence) (term : Term) : List (PolicyDemand × Presence) :=
  term.latent.map fun r => (r.1, r.2.presence assumed)

def valueArguments : Term → Prop
  | parameter => True
  | literal _ => True
  | pointwise left right => left.valueArguments ∧ right.valueArguments
  | reduce _ input => input.valueArguments
  | call _ body argument =>
    argument.latent = [] ∧ body.valueArguments ∧ argument.valueArguments

theorem presence_substitute (value term : Term) (assumed : Presence) :
    (term.substitute value).presence assumed = term.presence (value.presence assumed) := by
  induction term with
  | parameter => rfl
  | literal => rfl
  | pointwise left right left_ih right_ih =>
    simp only [substitute, presence, left_ih, right_ih]
  | reduce => rfl
  | call supplied body argument _ argument_ih =>
    simp only [substitute, presence, argument_ih]

theorem presence_supply (outer : Option MissingPolicy) (term : Term) (assumed : Presence) :
    (term.supply outer).presence assumed = term.presence assumed := by
  induction term generalizing assumed with
  | parameter => rfl
  | literal => rfl
  | pointwise left right left_ih right_ih =>
    simp only [supply, presence, left_ih, right_ih]
  | reduce => rfl
  | call supplied body argument _ argument_ih =>
    simp only [supply, presence, argument_ih]

theorem presence_inline (term : Term) (assumed : Presence) :
    term.inline.presence assumed = term.presence assumed := by
  induction term generalizing assumed with
  | parameter => rfl
  | literal => rfl
  | pointwise left right left_ih right_ih =>
    simp only [inline, presence, left_ih, right_ih]
  | reduce => rfl
  | call supplied body argument body_ih argument_ih =>
    simp only [inline, presence, presence_substitute, presence_supply, body_ih,
      argument_ih]

theorem substitute_substitute (inner outer term : Term) :
    (term.substitute inner).substitute outer = term.substitute (inner.substitute outer) := by
  induction term with
  | parameter => rfl
  | literal => rfl
  | pointwise left right left_ih right_ih =>
    simp only [substitute, left_ih, right_ih]
  | reduce demand input input_ih =>
    simp only [substitute, input_ih]
  | call supplied body argument _ argument_ih =>
    simp only [substitute, argument_ih]

theorem latent_substitute (value term : Term) (pure : value.latent = []) :
    (term.substitute value).latent =
      term.latent.map fun r => (r.1, r.2.substitute value) := by
  induction term with
  | parameter => simp [substitute, latent, pure]
  | literal => rfl
  | pointwise left right left_ih right_ih =>
    simp [substitute, latent, left_ih, right_ih]
  | reduce demand input input_ih =>
    simp [substitute, latent, input_ih]
  | call supplied body argument _ argument_ih =>
    simp [substitute, latent, argument_ih, substitute_substitute, Function.comp_def]

theorem latent_supply (outer : Option MissingPolicy) (term : Term) (assumed : Presence) :
    (term.supply outer).latent.map (fun r => (r.1, r.2.presence assumed)) =
      term.latent.map fun r => (r.1.supply outer, r.2.presence assumed) := by
  induction term generalizing assumed with
  | parameter => rfl
  | literal => rfl
  | pointwise left right left_ih right_ih =>
    simp only [supply, latent, List.map_append, left_ih, right_ih]
  | reduce demand input input_ih =>
    simp only [supply, latent, List.map_append, input_ih, List.map_cons, List.map_nil,
      presence_supply]
  | call supplied body argument _ argument_ih =>
    simp only [supply, latent, List.map_append, List.map_map, argument_ih]
    congr 1
    apply List.map_congr_left
    intro r _
    simp only [Function.comp_apply, presence_substitute, presence_supply,
      PolicyDemand.supply_in_order]

theorem profile_nil (term : Term) (assumed : Presence) (empty : term.profile assumed = []) :
    term.latent = [] := by
  unfold profile at empty
  exact List.map_eq_nil_iff.mp empty

theorem profile_inline (term : Term) (values : term.valueArguments) (assumed : Presence) :
    term.inline.profile assumed = term.profile assumed := by
  induction term generalizing assumed with
  | parameter => rfl
  | literal => rfl
  | pointwise left right left_ih right_ih =>
    simp only [valueArguments] at values
    simp only [inline, profile, latent, List.map_append] at *
    rw [left_ih values.1, right_ih values.2]
  | reduce demand input input_ih =>
    simp only [valueArguments] at values
    have inner := input_ih values assumed
    simp only [profile] at inner
    simp only [inline, profile, latent, List.map_append, List.map_cons, List.map_nil,
      inner, presence_inline]
  | call supplied body argument body_ih argument_ih =>
    obtain ⟨pure, body_values, argument_values⟩ := values
    have argument_profile : argument.inline.profile assumed = [] := by
      rw [argument_ih argument_values assumed]
      simp [profile, pure]
    have inlined_pure := profile_nil argument.inline assumed argument_profile
    have body_profile := body_ih body_values (argument.presence assumed)
    simp only [profile] at body_profile
    simp only [inline, profile, latent, pure, List.nil_append]
    rw [latent_substitute _ _ inlined_pure, List.map_map]
    simp only [Function.comp_def, presence_substitute, presence_inline]
    rw [latent_supply, List.map_map]
    have lifted :=
      congrArg (List.map fun (p : PolicyDemand × Presence) => (p.1.supply supplied, p.2))
        body_profile
    simp only [List.map_map, Function.comp_def] at lifted
    simp only [Function.comp_def, presence_substitute]
    exact lifted

def decide (context : PolicyContext) : PolicyDemand × Presence →
    Except PolicyError MissingPolicy
  | (_, .required) => .ok .skip
  | (demand, .optional) => demand.resolve context

theorem extraction_preserves_decisions (term : Term) (values : term.valueArguments)
    (context : PolicyContext) (assumed : Presence) :
    (term.inline.profile assumed).map (decide context) =
      (term.profile assumed).map (decide context) := by
  rw [profile_inline term values assumed]

theorem decide_required (context : PolicyContext) (demand : PolicyDemand) :
    decide context (demand, .required) = .ok .skip := rfl

theorem presence_pointwise_comm (left right : Term) (assumed : Presence) :
    (pointwise left right).presence assumed = (pointwise right left).presence assumed := by
  simp only [presence, Presence.join_comm]

theorem profile_pointwise_perm (left right : Term) (assumed : Presence) :
    ((pointwise left right).profile assumed).Perm ((pointwise right left).profile assumed) := by
  simp only [profile, latent, List.map_append]
  exact List.perm_append_comm

-- Required inputs bypass policy lookup. Optional inputs use the same
-- discharge judgment as a latent missing-policy requirement.
theorem decide_accepts_iff (context : ConsumptionContext) (demand : PolicyDemand) (presence : Presence) :
    (∃ policy, decide context.policy (demand, presence) = .ok policy) ↔
      Nonempty (Supplies context (match presence with
        | .required => []
        | .optional => [.missing demand])) := by
  cases presence with
  | required => exact ⟨fun _ => ⟨.nil⟩, fun _ => ⟨.skip, rfl⟩⟩
  | optional =>
    constructor
    · intro ⟨policy, accepted⟩
      have resolved : demand.resolve context.policy = .ok policy := accepted
      exact ⟨.cons ⟨by simp [Requirement.Holds, resolved, Except.toOption]⟩ .nil⟩
    · intro ⟨supplies⟩
      cases supplies with
      | cons evidence rest =>
        exact ⟨_, (Requirement.policyValue_matches demand context evidence).resolve⟩

theorem decide_optional_agrees (context : ConsumptionContext) (demand : PolicyDemand)
    (evidence : (Requirement.missing demand).Evidence context) :
    decide context.policy (demand, .optional) = .ok (Requirement.policyValue demand context evidence) :=
  (Requirement.policyValue_matches demand context evidence).resolve

end Term

end Rupam
