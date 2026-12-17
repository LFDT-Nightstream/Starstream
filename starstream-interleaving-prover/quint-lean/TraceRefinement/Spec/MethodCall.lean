import TraceRefinement.Spec.CallStack

open Veil lean_bridge

namespace TraceRefinement

/-- A method call enters the resolved UTXO with a program frame for the coordinator. -/
def afterCallMethod (s : SpecState) (resource : Int) (method : String) (arguments : List Int) : SpecState :=
  let target := resolved s resource
  { last_event := .CallMethodEvent { resource, method, arguments }, state := { s.state with
      curr := target
      curr_cid_phase := .CallEnterPending
      effect_local_depth := 0
      instance_stack := s.state.instance_stack ++ [target]
      call_stack := s.state.call_stack ++ [{
        kind := .ProgramCall, caller := s.state.curr,
        expected_arguments := arguments, expected_result := «starstream::UNIT_VALUE»,
        expected_identity := some method, saved_phase := s.state.curr_cid_phase,
        saved_effect_head := s.state.effect_head, saved_effect_depth := s.state.effect_local_depth }] } }

theorem callMethodStep {events : EventSet} (s : SpecState) (resource : Int) (method : String) (arguments : List Int)
    (allowed : Allowed s .CallMethod) (valid : «starstream::valid_value» arguments = true)
    (coord : «starstream::is_coord» s.state.curr = true)
    (bound : handleKey s resource ∈ s.state.resource_resolver)
    (enabled : method ∈ Quint.Map.get s.state.enabled_methods (resolved s resource))
    (idle : resolved s resource ∉ s.state.instance_stack)
    (live : Quint.Map.get s.state.utxo_lifecycle (resolved s resource) = .Live)
    (available : (.CallMethodEvent { resource, method, arguments } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_call_method (afterCallMethod s resource method arguments) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_method.ext.derived_eq,
    take_call_method.ext.tr]
  refine ⟨.CallMethodEvent { resource, method, arguments }, available, rfl, allowed, valid,
    coord, ?_, enabled, fun h => idle ((inInstanceSet _ _).mp h), live, rfl⟩
  simpa [handleKey, FieldRepresentation.get, getFrom] using bound

/-- Methods never receive resource arguments. -/
def enterMethodEvent (method : String) (arguments : List Int) : lean_bridge.Event :=
  .EnterCallEvent { identity := method, arguments, resources := List.replicate 4 { kind := 0, handle := 0 } }

def afterEnterMethod (s : SpecState) (method : String) (arguments : List Int) : SpecState :=
  { last_event := enterMethodEvent method arguments, state := { s.state with
      curr_cid_phase := .Executing
      pending_resources := «starstream::empty_pending_resources» } }

theorem enterMethodStep {events : EventSet} (s : SpecState) (method : String) (arguments : List Int)
    (allowed : Allowed s .EnterCall) (valid : «starstream::valid_value» arguments = true)
    (kind : («utils::last» s.state.call_stack).kind = .ProgramCall)
    (args : («utils::last» s.state.call_stack).expected_arguments = arguments)
    (identity : («utils::last» s.state.call_stack).expected_identity = some method)
    (empty : s.state.pending_resources = «starstream::empty_pending_resources»)
    (available : enterMethodEvent method arguments ∈ events) :
    BridgeStep events s .take_enter_call_resources (afterEnterMethod s method arguments) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_enter_call_resources.ext.derived_eq, take_enter_call_resources.ext.tr]
  refine ⟨enterMethodEvent method arguments, available, rfl, valid, by simp only [enterMethodEvent]; decide, allowed, kind, args, identity, ?_, ?_⟩
  · simp only [FieldRepresentation.get, getFrom, id, empty, enterMethodEvent]
    intro i hi
    simp at hi
    obtain rfl | rfl | rfl | rfl : i = 0 ∨ i = 1 ∨ i = 2 ∨ i = 3 := by omega
    all_goals exact ⟨rfl, fun h => (h rfl).elim⟩
  · simp only [FieldRepresentation.get, getFrom, id, empty]; rfl

end TraceRefinement
