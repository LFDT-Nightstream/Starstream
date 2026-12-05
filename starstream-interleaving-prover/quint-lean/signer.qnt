module signer_probe {
  import starstream.* from "../../starstream-interleaving-spec/spec/starstream"

  // Record the observed operand so the Lean transition identifies the exact event.
  type Event = Start | AssertSignedByEvent(int) | PopEffectHandlerFrameEvent
  var last_event: Event

  action init = all { state' = new_tx, last_event' = Start }
  action step = any {
    {
      nondet key = state.tx_signers.oneOf()
      all { assert_signed_by(key), last_event' = AssertSignedByEvent(key) }
    },
    all { pop_effect_handler_frame, last_event' = PopEffectHandlerFrameEvent },
  }
}
