import StarstreamCircuit.Encoding
import TraceRefinement.Spec.EffectActions
import TraceRefinement.Spec.EffectPath
import TraceRefinement.Bridge.SignerBridge
import TraceRefinement.Bridge.DispatchContext
import TraceRefinement.Bridge.CallFrames
import TraceRefinement.Bridge.Encoding

/-! The definitions the public theorems in `TraceRefinement.lean` are stated with. No proofs.
`Represents` also refers to `DispatchContext`, `CallFrames`, `ArenaLinks`, `LocalScopes`,
`SavedFrames`, `TokenIdle` and `Preloaded`, which are defined next to their lemmas under `Bridge/` and `Spec/`. -/

open Veil StarstreamCircuit lean_bridge
open NightstreamFPrime.Spec.Nebula.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open NightstreamFPrime.Spec (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement

set_option maxRecDepth 8192

/-- Consecutive rows share their intermediate abstract state. -/
inductive Steps (step : circuit.Assignment → SpecState → SpecState → Prop) :
    SpecState → List circuit.Assignment → SpecState → Prop
  | nil (s) : Steps step s [] s
  | cons {s t u w ws} : step w s t → Steps step t ws u → Steps step s (w :: ws) u

def rowEvent (w : circuit.Assignment) : ExecutionRows.Opcode → lean_bridge.Event
  | .assertSignedBy => .AssertSignedByEvent (requestedSigner w)
  | .popEffectHandlerFrame => .PopEffectHandlerFrameEvent
  | .pushEffectHandlerFrame => .PushEffectHandlerFrameEvent (EffectOperands.frameId w)
  | .addEffectHandler => .AddEffectHandlerEvent (EffectOperands.effect w)
  | .raiseEffect => .RaiseEffectEvent { effect := EffectOperands.effect w, arguments := EffectOperands.arguments w }
  | .skipEffectHandler => .SkipEffectHandlerEvent
  | .enterEffectHandler => .EnterEffectHandlerEvent {
      frame_id := EffectOperands.frameId w, effect := EffectOperands.effect w, arguments := EffectOperands.arguments w }
  | .exitEffectHandler => .ExitEffectHandlerEvent (EffectOperands.result w)
  | .resumeEffect => .ResumeEffectEvent (EffectOperands.result w)
  | .receiveCallResult => .ReceiveCallResultEvent (EffectOperands.result w)

def MatchesEvent (w : circuit.Assignment) (event : lean_bridge.Event) : Prop :=
  ∃ op : ExecutionRows.Opcode, circuit.env w op.selector = 1 ∧ rowEvent w op = event

private def supportedOpcodes : List ExecutionRows.Opcode :=
  [.assertSignedBy, .popEffectHandlerFrame, .pushEffectHandlerFrame, .addEffectHandler,
   .raiseEffect, .skipEffectHandler, .enterEffectHandler, .exitEffectHandler, .resumeEffect,
   .receiveCallResult]

/-- The finite alphabet supplied once to the Quint module for the entire segment. -/
def traceEvents (rows : List circuit.Assignment) : EventSet :=
  Quint.Set.ofList (rows.flatMap fun w =>
    (supportedOpcodes.filter fun op => circuit.env w op.selector == 1).map (rowEvent w))

/-- Observe the event recorded by the selected branch of the imported Quint step. -/
def eventSystem (events : EventSet) : RelationalTransitionSystem (Theory events) SpecState lean_bridge.Event where
  assumptions := (relationalTransitionSystem events).assumptions
  init := (relationalTransitionSystem events).init
  tr := fun th s event t => t.last_event = event ∧ ∃ branch, (relationalTransitionSystem events).tr th s branch t

/-- Which event constructor each branch of the imported `take` action consumes. Veil splits
`take` into one label per reachable arm of the Quint actions; the bare `take` label is the
`Start` arm, which never fires. -/
def Takes {events : EventSet} : Label events → lean_bridge.Event → Prop
  | .take_assert_signed_by, .AssertSignedByEvent _ => True
  | .take_pop_effect_handler_frame_2, .PopEffectHandlerFrameEvent => True
  | .take_pop_effect_handler_frame_3, .PopEffectHandlerFrameEvent => True
  | .take_push_effect_handler_frame, .PushEffectHandlerFrameEvent _ => True
  | .take_add_effect_handler_5, .AddEffectHandlerEvent _ => True
  | .take_add_effect_handler_6, .AddEffectHandlerEvent _ => True
  | .take_raise_effect, .RaiseEffectEvent _ => True
  | .take_skip_effect_handler_8, .SkipEffectHandlerEvent => True
  | .take_skip_effect_handler_9, .SkipEffectHandlerEvent => True
  | .take_skip_effect_handler_10, .SkipEffectHandlerEvent => True
  | .take_enter_effect_handler_11, .EnterEffectHandlerEvent _ => True
  | .take_enter_effect_handler_12, .EnterEffectHandlerEvent _ => True
  | .take_exit_effect_handler, .ExitEffectHandlerEvent _ => True
  | .take_resume_effect, .ResumeEffectEvent _ => True
  | .take_receive_call_result, .ReceiveCallResultEvent _ => True
  | _, _ => False

def MatchingStep (events : EventSet) (w : circuit.Assignment) (s t : SpecState) : Prop :=
  MatchesEvent w t.last_event ∧ (eventSystem events).tr ⟨⟩ s t.last_event t

/-- The carried control registers shared by the supported actions. The same layout applies at
both boundaries. Look up each position by its before-column in the export. -/
structure Registers where
  txPhase : Int
  curr : Int
  currPhase : Int
  stackLength : Int
  head : Int
  depth : Int
  arenaLength : Int
  methods : Int
  /-- The value handed from one step to the next: here, a result on its way to its receiver. -/
  pending : List Int

def registers (carried : List F) : Registers :=
  let columns := (circuit.continuity.flatMap (·.links)).map Prod.snd
  let readAt (name : String) (i : Nat) : Int := (carried[columns.idxOf (CircuitRow.column name i)]!).val
  let read (name : String) : Int := readAt name 0
  ⟨read "COL_TX_PHASE_BEFORE", read "COL_CURR_BEFORE", read "COL_CURR_PHASE_BEFORE",
   read "COL_CALL_SP_BEFORE", read "COL_EFFECT_HEAD_BEFORE", read "COL_EFFECT_DEPTH_BEFORE", read "COL_EFFECT_ARENA_LEN_BEFORE",
   read "COL_METHOD_DICTIONARY_LEN_BEFORE", (List.range 4).map (readAt "COL_PENDING_VALUE_BEFORE")⟩

/-- Relates a circuit boundary to a Quint state for signer checks, scope mutations and effect
dispatch, from raise to resume, and for receiving a call result.

Scope metadata describes allocated nodes. For each valid method slot, registration agrees with
set membership, including at future node IDs where the effect is still unregistered. The frame
memories describe every frame of the call stack.

A result on its way to its receiver waits in the pending-value registers, which is what
`result` records: a handler's result until the raiser resumes, a call's until the caller
receives it. -/
structure Represents (registers : Registers) (memory : MemoryState) (s : SpecState) : Prop where
  txPhase : registers.txPhase = txPhaseCode s.state.tx_phase
  curr : registers.curr = coroutineCode s.state.curr
  currPhase : registers.currPhase = phaseCode s.state.curr_cid_phase
  stack : registers.stackLength = Quint.List.length s.state.call_stack
  head : registers.head = headCode s.state.effect_head
  depth : registers.depth = s.state.effect_local_depth
  arenaLength : registers.arenaLength = Quint.List.length s.state.effect_arena
  parents : ∀ (i : Nat) (node : EffectScope), s.state.effect_arena[i]? = some node →
    ∀ v, memory ScopeMemory.parent [(i : Int)+1] = some v → v = headCode node.parent
  links : ArenaLinks s.state.effect_arena s.state.effect_head
  dispatch : DispatchContext registers.methods memory s
  localScopes : s.state.curr_cid_phase ≠ .EffectHandlerPending → LocalScopes s.state.effect_arena s.state.effect_head s.state.effect_local_depth
  token : TokenIdle s
  frames : CallFrames memory s.state.call_stack
  saved : SavedFrames s.state.effect_arena s.state.call_stack
  result : s.state.curr_cid_phase = .EffectResumePending ∨ s.state.curr_cid_phase = .CallResultPending →
    («utils::last» s.state.call_stack).expected_result = registers.pending.map EffectOperands.centered

def Supported (w : circuit.Assignment) : Prop :=
  ∃ op : ExecutionRows.Opcode, circuit.env w op.selector = 1

def witnessScope : EffectScope :=
  { parent := none, owner := .Coord 0, frame_id := 0, effects := Quint.Set.ofList [] }

def witnessState : SpecState :=
  { last_event := .Start, state := { «starstream::new_tx» with
      tx_phase := .Running, effect_arena := [witnessScope], effect_head := some 0, effect_local_depth := 1 } }

def witnessCarried : List F :=
  ((circuit.continuity.flatMap (·.links)).map Prod.snd).map fun c =>
    if c = CircuitRow.column "COL_TX_PHASE_BEFORE" then 1
    else if c = CircuitRow.column "COL_EFFECT_HEAD_BEFORE" then 1
    else if c = CircuitRow.column "COL_EFFECT_DEPTH_BEFORE" then 1
    else if c = CircuitRow.column "COL_EFFECT_ARENA_LEN_BEFORE" then 1
    else if c = CircuitRow.column "COL_METHOD_DICTIONARY_LEN_BEFORE" then 2
    else 0

/-- Two dictionary slots (all-zero and one), padded with zeros. -/
def witnessMemory : MemoryState := fun memory address =>
  if memory = MethodMemory.table ∧ address = [8] then some 1 else some 0

end TraceRefinement
