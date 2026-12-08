module signer_probe {
  import starstream.* from "../../starstream-interleaving-spec/spec/starstream"

  // Interpret these parameters with the operands decoded from each circuit row.
  const frame_operand: int
  const effect_operand: str
  const argument_operand: StarstreamValue

  type Event = Start | AssertSignedByEvent(int) | PopEffectHandlerFrameEvent
    | PushEffectHandlerFrameEvent(int) | AddEffectHandlerEvent(str)
    | RaiseEffectEvent({ effect: str, arguments: StarstreamValue })
    | SkipEffectHandlerEvent
    | EnterEffectHandlerEvent({ frame_id: int, effect: str, arguments: StarstreamValue })
  var last_event: Event

  action init = all { state' = new_tx, last_event' = Start }
  action step = any {
    {
      nondet key = state.tx_signers.oneOf()
      all { assert_signed_by(key), last_event' = AssertSignedByEvent(key) }
    },
    all { pop_effect_handler_frame, last_event' = PopEffectHandlerFrameEvent },
    all {
      push_effect_handler_frame(frame_operand),
      last_event' = PushEffectHandlerFrameEvent(frame_operand),
    },
    all {
      add_effect_handler(effect_operand),
      last_event' = AddEffectHandlerEvent(effect_operand),
    },
    all {
      raise_effect(effect_operand, argument_operand),
      last_event' = RaiseEffectEvent({ effect: effect_operand, arguments: argument_operand }),
    },
    all { skip_effect_handler, last_event' = SkipEffectHandlerEvent },
    all {
      enter_effect_handler(frame_operand, effect_operand, argument_operand),
      last_event' = EnterEffectHandlerEvent({ frame_id: frame_operand, effect: effect_operand, arguments: argument_operand }),
    },
  }
}
