module lean_bridge {
  import starstream.* from "../../starstream-interleaving-spec/spec/starstream"

  type Event = Start
    | AssertSignedByEvent(int)
    | PopEffectHandlerFrameEvent
    | PushEffectHandlerFrameEvent(int)
    | AddEffectHandlerEvent(str)
    | RaiseEffectEvent({ effect: str, arguments: StarstreamValue })
    | SkipEffectHandlerEvent
    | EnterEffectHandlerEvent({ frame_id: int, effect: str, arguments: StarstreamValue })
    | ExitEffectHandlerEvent(StarstreamValue)
    | ResumeEffectEvent(StarstreamValue)
    | ReceiveCallResultEvent(StarstreamValue)
    | ReturnEvent(StarstreamValue)

  // The circuit trace supplies one set of events for the entire replay.
  const events: Set[Event]
  var last_event: Event

  action init = all { state' = new_tx, last_event' = Start }

  action take(event: Event): bool = all {
    match event {
      | Start => all { false, state' = state }
      | AssertSignedByEvent(k) => assert_signed_by(k)
      | PopEffectHandlerFrameEvent => pop_effect_handler_frame
      | PushEffectHandlerFrameEvent(id) => push_effect_handler_frame(id)
      | AddEffectHandlerEvent(effect) => add_effect_handler(effect)
      | RaiseEffectEvent(e) => raise_effect(e.effect, e.arguments)
      | SkipEffectHandlerEvent => skip_effect_handler
      | EnterEffectHandlerEvent(e) => enter_effect_handler(e.frame_id, e.effect, e.arguments)
      | ExitEffectHandlerEvent(result) => exit_effect_handler({ value: result })
      | ResumeEffectEvent(result) => resume_effect({ value: result })
      | ReceiveCallResultEvent(result) => receive_call_result({ value: result })
      | ReturnEvent(result) => return({ value: result })
    },
    last_event' = event,
  }

  action step = {
    nondet event = events.oneOf()
    take(event)
  }
}
