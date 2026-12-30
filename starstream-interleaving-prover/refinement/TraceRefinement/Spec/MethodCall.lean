import TraceRefinement.Spec.CallStack

open Starstream

namespace TraceRefinement

/-- A method call enters the resolved UTXO with a program frame for the coordinator. -/
def afterCallMethod (s : SpecState) (resource : Int) (method : EventIdentity) (arguments : List Int) : SpecState :=
  let target := resolved s resource
  { s with
      curr := target
      curr_cid_phase := .CallEnterPending
      effect_local_depth := 0
      instance_stack := s.instance_stack ++ [target]
      call_stack := s.call_stack ++ [{
        kind := .ProgramCall, caller := s.curr,
        expected_arguments := arguments, expected_result := UNIT_VALUE,
        expected_identity := some method, saved_phase := s.curr_cid_phase,
        saved_effect_head := s.effect_head, saved_effect_depth := s.effect_local_depth }] }

end TraceRefinement
