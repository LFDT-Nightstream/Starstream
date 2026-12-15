import TraceRefinement.Statement

open Veil StarstreamCircuit lean_bridge
open NightstreamFPrime.Spec.Nebula.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open NightstreamFPrime.Spec (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

-- Every live arm is `∃ event ∈ events, <constructor test> ∧ … ∧ <next state> = t`.
local macro "recorded" h:ident t:ident : tactic =>
  `(tactic| first
    | exact absurd trivial $h
    | (obtain ⟨x, mem, kind, rest⟩ := $h
       have last : ($t : SpecState).last_event = x := by
         repeat (replace rest := And.right rest)
         rw [← rest]; rfl
       rw [last]
       refine ⟨mem, ?_⟩
       cases x <;> first | trivial | cases kind))

theorem branchRecordsEvent {events : EventSet} {s t : SpecState} {branch : Label events}
    (h : BridgeStep events s branch t) : t.last_event ∈ events ∧ Takes branch t.last_event := by
  cases branch
  case take =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take.ext.derived_eq, take.ext.tr] at h
    recorded h t
  case take_assert_signed_by =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_assert_signed_by.ext.derived_eq, take_assert_signed_by.ext.tr] at h
    recorded h t
  case take_pop_effect_handler_frame_2 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_pop_effect_handler_frame_2.ext.derived_eq, take_pop_effect_handler_frame_2.ext.tr] at h
    recorded h t
  case take_pop_effect_handler_frame_3 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_pop_effect_handler_frame_3.ext.derived_eq, take_pop_effect_handler_frame_3.ext.tr] at h
    recorded h t
  case take_push_effect_handler_frame =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_push_effect_handler_frame.ext.derived_eq, take_push_effect_handler_frame.ext.tr] at h
    recorded h t
  case take_add_effect_handler_5 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_add_effect_handler_5.ext.derived_eq, take_add_effect_handler_5.ext.tr] at h
    recorded h t
  case take_add_effect_handler_6 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_add_effect_handler_6.ext.derived_eq, take_add_effect_handler_6.ext.tr] at h
    recorded h t
  case take_raise_effect =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_raise_effect.ext.derived_eq, take_raise_effect.ext.tr] at h
    recorded h t
  case take_skip_effect_handler_8 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_8.ext.derived_eq, take_skip_effect_handler_8.ext.tr] at h
    recorded h t
  case take_skip_effect_handler_9 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_9.ext.derived_eq, take_skip_effect_handler_9.ext.tr] at h
    recorded h t
  case take_skip_effect_handler_10 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_10.ext.derived_eq, take_skip_effect_handler_10.ext.tr] at h
    recorded h t
  case take_enter_effect_handler_11 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_effect_handler_11.ext.derived_eq, take_enter_effect_handler_11.ext.tr] at h
    recorded h t
  case take_enter_effect_handler_12 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_effect_handler_12.ext.derived_eq, take_enter_effect_handler_12.ext.tr] at h
    recorded h t
  case take_exit_effect_handler =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_exit_effect_handler.ext.derived_eq, take_exit_effect_handler.ext.tr] at h
    recorded h t
  case take_resume_effect =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_resume_effect.ext.derived_eq, take_resume_effect.ext.tr] at h
    recorded h t
  case take_receive_call_result =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_receive_call_result.ext.derived_eq, take_receive_call_result.ext.tr] at h
    recorded h t
  case take_return_ =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_return_.ext.derived_eq, take_return_.ext.tr] at h
    recorded h t
  case take_set_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_set_storage.ext.derived_eq, take_set_storage.ext.tr] at h
    recorded h t
  case take_set_token_storage_18 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_set_token_storage_18.ext.derived_eq, take_set_token_storage_18.ext.tr] at h
    recorded h t
  case take_set_token_storage_19 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_set_token_storage_19.ext.derived_eq, take_set_token_storage_19.ext.tr] at h
    recorded h t
  case take_preload_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_preload_method.ext.derived_eq, take_preload_method.ext.tr] at h
    recorded h t
  case take_begin_execution_resources_21 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_begin_execution_resources_21.ext.derived_eq, take_begin_execution_resources_21.ext.tr] at h
    recorded h t
  case take_begin_execution_resources_22 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_begin_execution_resources_22.ext.derived_eq, take_begin_execution_resources_22.ext.tr] at h
    recorded h t
  case take_call_coordinator_resources =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_coordinator_resources.ext.derived_eq, take_call_coordinator_resources.ext.tr] at h
    recorded h t
  case take_call_constructor =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_constructor.ext.derived_eq, take_call_constructor.ext.tr] at h
    recorded h t
  case take_enter_mint_25 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_mint_25.ext.derived_eq, take_enter_mint_25.ext.tr] at h
    recorded h t
  case take_enter_mint_26 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_mint_26.ext.derived_eq, take_enter_mint_26.ext.tr] at h
    recorded h t
  case take_enter_constructor =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_constructor.ext.derived_eq, take_enter_constructor.ext.tr] at h
    recorded h t
  case take_yield_begin =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_yield_begin.ext.derived_eq, take_yield_begin.ext.tr] at h
    recorded h t
  case take_register_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_register_method.ext.derived_eq, take_register_method.ext.tr] at h
    recorded h t
  case take_receive_new_resource_handle =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_receive_new_resource_handle.ext.derived_eq, take_receive_new_resource_handle.ext.tr] at h
    recorded h t
  case take_call_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_method.ext.derived_eq, take_call_method.ext.tr] at h
    recorded h t
  case take_has_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_has_method.ext.derived_eq, take_has_method.ext.tr] at h
    recorded h t
  case take_upcast =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_upcast.ext.derived_eq, take_upcast.ext.tr] at h
    recorded h t
  case take_attach_34 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_attach_34.ext.derived_eq, take_attach_34.ext.tr] at h
    recorded h t
  case take_attach_35 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_attach_35.ext.derived_eq, take_attach_35.ext.tr] at h
    recorded h t
  case take_enter_attach_36 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_attach_36.ext.derived_eq, take_enter_attach_36.ext.tr] at h
    recorded h t
  case take_enter_attach_37 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_attach_37.ext.derived_eq, take_enter_attach_37.ext.tr] at h
    recorded h t
  case take_enter_call_resources =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_call_resources.ext.derived_eq, take_enter_call_resources.ext.tr] at h
    recorded h t
  case take_get_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_get_storage.ext.derived_eq, take_get_storage.ext.tr] at h
    recorded h t
  case take_get_token_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_get_token_storage.ext.derived_eq, take_get_token_storage.ext.tr] at h
    recorded h t
  case take_read_abi =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_read_abi.ext.derived_eq, take_read_abi.ext.tr] at h
    recorded h t
  case take_skip_consumed =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_consumed.ext.derived_eq, take_skip_consumed.ext.tr] at h
    recorded h t
  case take_finalize_coordinator =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_finalize_coordinator.ext.derived_eq, take_finalize_coordinator.ext.tr] at h
    recorded h t
  case take_finish_transaction =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_finish_transaction.ext.derived_eq, take_finish_transaction.ext.tr] at h
    recorded h t
  case take_transaction_complete =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_transaction_complete.ext.derived_eq, take_transaction_complete.ext.tr] at h
    recorded h t
  case take_execution_complete =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_execution_complete.ext.derived_eq, take_execution_complete.ext.tr] at h
    recorded h t

end TraceRefinement.Proof
