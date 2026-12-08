import Quint

quint_module "signer.json" (main := signer_probe) (declared := false)
end signer_probe

open signer_probe

namespace TraceRefinement

abbrev BaseTheory := Theory 0 "" []
abbrev SpecState := State (FieldAbstractType 0 "" [])
abbrev Allowed (th : BaseTheory) (s : SpecState) (op : Opcode) :=
  action_allowed (χ := FieldAbstractType 0 "" []) op th s = true

/-- Each row instantiates the imported transition system at its observed operands. -/
abbrev EffectTransition (id : Int) (effect : String) (args : List Int) :=
  (relationalTransitionSystem id effect args).tr ⟨⟩

def afterPush (s : SpecState) (id : Int) : SpecState :=
  { last_event := .PushEffectHandlerFrameEvent id, state := { s.state with
      effect_arena := s.state.effect_arena ++ [{
        parent := s.state.effect_head, owner := s.state.curr, frame_id := id, effects := Quint.Set.ofList [] }]
      effect_head := some (Quint.List.length s.state.effect_arena)
      effect_local_depth := s.state.effect_local_depth + 1 } }

theorem pushStep {effect args} (s : SpecState) (id : Int) (allowed : Allowed ⟨⟩ s .PushEffectHandlerFrame)
    (range : «starstream::is_u32» id = true) :
    EffectTransition id effect args s .push_effect_handler_frame (afterPush s id) := by
  simp only [EffectTransition, relationalTransitionSystem, Next, NextAct,
    push_effect_handler_frame.ext.derived_eq, push_effect_handler_frame.ext.tr]
  exact ⟨allowed, range, rfl⟩

def afterAdd (s : SpecState) (i : Int) (effect : String) : SpecState :=
  let scope := Quint.List.nth s.state.effect_arena i
  { last_event := .AddEffectHandlerEvent effect, state := { s.state with
    effect_arena := Quint.List.replaceAt s.state.effect_arena i
      { scope with effects := «utils::insert» scope.effects effect } } }

local macro "reduceFields" : tactic =>
  `(tactic| dsimp +instances only [FieldRepresentation.get, FieldRepresentation.setSingle, getFrom,
    setIn, id, CanonicalField.set, IteratedArrow.curry, IteratedArrow.uncurry,
    FieldUpdatePat.match, IteratedProd.patCmp, Option.elim, ↓reduceIte])

theorem addStep {id args} (s : SpecState) (i : Int) (effect : String) (allowed : Allowed ⟨⟩ s .AddEffectHandler)
    (positive : 0 < s.state.effect_local_depth) (head : s.state.effect_head = some i) :
    EffectTransition id effect args s .add_effect_handler_4 (afterAdd s i effect) := by
  simp only [EffectTransition, relationalTransitionSystem, Next, NextAct,
    add_effect_handler_4.ext.derived_eq, add_effect_handler_4.ext.tr]
  refine ⟨allowed, positive, ?_, ?_⟩ <;> reduceFields <;> simp [afterAdd, head]

def afterRaise (s : SpecState) (effect : String) (args : List Int) : SpecState :=
  { last_event := .RaiseEffectEvent { effect := effect, arguments := args }, state := { s.state with
      call_stack := s.state.call_stack ++ [{
        kind := .EffectCall, caller := s.state.curr,
        expected_arguments := args, expected_result := «starstream::UNIT_VALUE», expected_identity := some effect,
        saved_phase := s.state.curr_cid_phase, saved_effect_head := s.state.effect_head,
        saved_effect_depth := s.state.effect_local_depth }]
      curr_cid_phase := .EffectHandlerPending } }

theorem raiseStep {id} (s : SpecState) (effect : String) (args : List Int) (allowed : Allowed ⟨⟩ s .RaiseEffect)
    (valid : «starstream::valid_value» args = true) :
    EffectTransition id effect args s .raise_effect (afterRaise s effect args) := by
  simp only [EffectTransition, relationalTransitionSystem, Next, NextAct, raise_effect.ext.derived_eq, raise_effect.ext.tr]
  exact ⟨allowed, valid, rfl⟩

def afterSkip (s : SpecState) (i : Int) : SpecState :=
  { last_event := .SkipEffectHandlerEvent, state := { s.state with
      effect_head := (Quint.List.nth s.state.effect_arena i).parent } }

theorem skipStep {id observed args} (s : SpecState) (i : Int) (effect : String) (allowed : Allowed ⟨⟩ s .SkipEffectHandler)
    (kind : («utils::last» s.state.call_stack).kind = .EffectCall)
    (identity : («utils::last» s.state.call_stack).expected_identity = some effect)
    (head : s.state.effect_head = some i) (absent : effect ∉ (Quint.List.nth s.state.effect_arena i).effects) :
    EffectTransition id observed args s .skip_effect_handler_7 (afterSkip s i) := by
  simp only [EffectTransition, relationalTransitionSystem, Next, NextAct,
    skip_effect_handler_7.ext.derived_eq, skip_effect_handler_7.ext.tr]
  refine ⟨allowed, kind, ?_, ?_, ?_, ?_⟩ <;> reduceFields <;> simp only [identity, head]
  · exact absent
  · rfl

def afterEnter (s : SpecState) (i id : Int) (effect : String) (args : List Int) : SpecState :=
  let scope := Quint.List.nth s.state.effect_arena i
  { last_event := .EnterEffectHandlerEvent { frame_id := id, effect := effect, arguments := args },
    state := { s.state with
      curr := scope.owner, effect_head := scope.parent, effect_local_depth := 0, curr_cid_phase := .EffectHandlerExecuting } }

theorem enterStep (s : SpecState) (i id : Int) (effect : String) (args : List Int)
    (allowed : Allowed ⟨⟩ s .EnterEffectHandler) (valid : «starstream::valid_value» args = true)
    (kind : («utils::last» s.state.call_stack).kind = .EffectCall)
    (identity : («utils::last» s.state.call_stack).expected_identity = some effect)
    (arguments : («utils::last» s.state.call_stack).expected_arguments = args)
    (head : s.state.effect_head = some i) (member : effect ∈ (Quint.List.nth s.state.effect_arena i).effects)
    (frame : (Quint.List.nth s.state.effect_arena i).frame_id = id) :
    EffectTransition id effect args s .enter_effect_handler_10 (afterEnter s i id effect args) := by
  simp only [EffectTransition, relationalTransitionSystem, Next, NextAct,
    enter_effect_handler_10.ext.derived_eq, enter_effect_handler_10.ext.tr]
  refine ⟨allowed, valid, kind, identity, arguments, ?_, ?_, ?_, ?_⟩ <;> reduceFields <;> simp only [head]
  · exact member
  · exact frame
  · rfl

end TraceRefinement
