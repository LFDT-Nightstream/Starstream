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
         iterate 12 (try (replace rest := And.right rest))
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

end TraceRefinement.Proof
