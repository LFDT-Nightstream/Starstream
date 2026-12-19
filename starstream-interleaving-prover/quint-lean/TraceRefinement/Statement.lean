import StarstreamCircuit.Encoding
import StarstreamCircuit.InitialState
import TraceRefinement.Spec.Storage
import TraceRefinement.Spec.Scopes
import TraceRefinement.Spec.Invariant
import TraceRefinement.Bridge.SignerBridge
import TraceRefinement.Bridge.DispatchContext
import TraceRefinement.Bridge.CallFrames
import TraceRefinement.Bridge.Encoding
import TraceRefinement.Bridge.Resources
import TraceRefinement.Bridge.Tokens
import TraceRefinement.Bridge.AbiMethods
import TraceRefinement.Bridge.MethodMembership

/-! The definitions the public theorems in `TraceRefinement.lean` are stated with. No proofs.
`Represents` also refers to `DispatchContext`, `CallFrames`, `Resources`, `MethodCounts`, `AbiMethods`, `MethodMembership`, `Tokens` and `Preloaded`, which are defined next
to their lemmas under `Bridge/`. `WellFormed` is in `Spec/Invariant.lean`. -/

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)
open ResourceRows (resourceSlots)

namespace TraceRefinement

set_option maxRecDepth 8192

/-- Consecutive rows share their intermediate abstract state. -/
inductive Steps (step : circuit.Assignment → SpecState → SpecState → Prop) :
    SpecState → List circuit.Assignment → SpecState → Prop
  | nil (s) : Steps step s [] s
  | cons {s t u w ws} : step w s t → Steps step t ws u → Steps step s (w :: ws) u

/-- The four resource handles and their packed two-bit kinds, in argument order. -/
def resourceArguments (w : circuit.Assignment) : List Rec_handle_kind :=
  (List.range resourceSlots).map fun i => {
    kind := word w (CircuitRow.column "COL_CALL_RESOURCE_KINDS") / 4 ^ i % 4,
    handle := word w (CircuitRow.column "COL_CALL_HANDLE" i) }

/-- Entry supplies packed IDs directly, before EnterCall binds handles. -/
def entryResourceId (w : circuit.Assignment) (i : Nat) := word w (CircuitRow.column "COL_PENDING_RESOURCES_AFTER" i)

def entryResourceIds (w : circuit.Assignment) := (List.range resourceSlots).map (entryResourceId w)

/-- Transaction-side obligation for the entry row. Each nonzero word is a packed
input ID below the corresponding allocator. -/
structure EntryIds (w : circuit.Assignment) : Prop where
  loaded : ∀ j : Fin resourceSlots,
    let id := entryResourceId w j
    id < 2^32 ∧ (id = 0 ∨
      (∃ i, 0 ≤ i ∧ i < word w (CircuitRow.column "COL_NEXT_UTXO_ID_BEFORE") ∧ id = coroutineCode (.Utxo i)) ∨
      (∃ i, 0 ≤ i ∧ i < word w (CircuitRow.column "COL_NEXT_TOKEN_ID_BEFORE") ∧ id = coroutineCode (.Token i)))

/-- Packed IDs checked against the transaction outside the exported rows. -/
structure TransactionIds (w : circuit.Assignment) : Prop where
  entry : circuit.env w ExecutionRows.Opcode.beginExecution.selector = 1 → EntryIds w
  owner : circuit.env w ExecutionRows.Opcode.getTokenStorage.selector = 1 →
    ∃ i, word w ResourceRows.outputTokenOwner = coroutineCode (.Utxo i)

def ValidTransactionIds (rows : List circuit.Assignment) : Prop :=
  ∀ w ∈ rows, TransactionIds w

def rowEvent (w : circuit.Assignment) : ExecutionRows.Opcode → lean_bridge.Event
  | .finishTransaction => .FinishTransactionEvent
  | .finalizeCoordinator => .FinalizeCoordinatorEvent
  | .readAbi => .ReadAbiEvent (Operands.eventIdentity w)
  | .getTokenStorage => .GetTokenStorageEvent {
      token_type_id := word w ResourceRows.tokenTypeId, storage := Operands.result w }
  | .getStorage => .GetStorageEvent (Operands.result w)
  | .skipConsumed => .SkipConsumedEvent
  | .attach => .AttachEvent { token := word w ResourceRows.handle, destination := word w ResourceRows.secondHandle }
  | .enterAttach => .EnterAttachEvent {
      destination := word w ResourceRows.handle, token_type_id := word w ResourceRows.tokenTypeId }
  | .yieldBegin => .YieldBeginEvent
  | .setStorage =>
      if word w (CircuitRow.column "COL_UTXO_LOAD") = 1 then .SetStorageEvent (Operands.arguments w)
      else .SetTokenStorageEvent { storage := Operands.arguments w, token_type_id := word w ResourceRows.tokenTypeId }
  | .preloadMethod => .PreloadMethodEvent (Operands.eventIdentity w)
  | .registerMethod => .RegisterMethodEvent (Operands.eventIdentity w)
  | .enterCall => .EnterCallEvent {
      identity := Operands.eventIdentity w, arguments := Operands.arguments w,
      resources := resourceArguments w }
  | .beginExecution => .BeginExecutionEvent {
      script := Operands.eventIdentity w, arguments := Operands.arguments w, ids := entryResourceIds w }
  | .callCoordinator => .CallCoordinatorEvent {
      script := Operands.eventIdentity w, arguments := Operands.arguments w,
      resources := resourceArguments w }
  | .callMethod => .CallMethodEvent {
      resource := word w ResourceRows.handle, method := Operands.eventIdentity w, arguments := Operands.arguments w }
  | .hasMethod => .HasMethodEvent {
      resource := word w ResourceRows.handle, method := Operands.eventIdentity w, present := MethodMemory.result w }
  | .upcast => .UpcastEvent { source := word w ResourceRows.secondHandle, result := word w ResourceRows.handle }
  | .assertSignedBy => .AssertSignedByEvent (requestedSigner w)
  | .popEffectHandlerFrame => .PopEffectHandlerFrameEvent
  | .pushEffectHandlerFrame => .PushEffectHandlerFrameEvent (Operands.effectFrameId w)
  | .addEffectHandler => .AddEffectHandlerEvent (Operands.eventIdentity w)
  | .raiseEffect => .RaiseEffectEvent { effect := Operands.eventIdentity w, arguments := Operands.arguments w }
  | .skipEffectHandler => .SkipEffectHandlerEvent
  | .enterEffectHandler => .EnterEffectHandlerEvent {
      frame_id := Operands.effectFrameId w, effect := Operands.eventIdentity w, arguments := Operands.arguments w }
  | .exitEffectHandler => .ExitEffectHandlerEvent (Operands.result w)
  | .resumeEffect => .ResumeEffectEvent (Operands.result w)
  | .receiveNewResourceHandle => .ReceiveNewResourceHandleEvent (word w ResourceRows.handle)
  | .receiveCallResult => .ReceiveCallResultEvent (Operands.result w)
  | .returnCall => .ReturnEvent (Operands.result w)
  | .mint => .CallConstructorEvent {
      minting := true, constructor := Operands.eventIdentity w, arguments := Operands.arguments w }
  | .enterMint => .EnterMintEvent {
      constructor := Operands.eventIdentity w, arguments := Operands.arguments w,
      token_type_id := word w ResourceRows.tokenTypeId }
  | .newUtxo => .CallConstructorEvent {
      minting := false, constructor := Operands.eventIdentity w, arguments := Operands.arguments w }
  | .enterConstructor => .EnterConstructorEvent {
      constructor := Operands.eventIdentity w, arguments := Operands.arguments w }

def MatchesEvent (w : circuit.Assignment) (event : lean_bridge.Event) : Prop :=
  ∃ op : ExecutionRows.Opcode, circuit.env w op.selector = 1 ∧ rowEvent w op = event

def eventOpcodes : List ExecutionRows.Opcode :=
  [.assertSignedBy, .hasMethod, .callMethod, .callCoordinator, .enterCall, .upcast, .attach, .enterAttach, .yieldBegin, .registerMethod,
   .setStorage, .preloadMethod, .beginExecution, .getStorage, .getTokenStorage, .skipConsumed, .readAbi, .finalizeCoordinator, .finishTransaction,
   .popEffectHandlerFrame, .pushEffectHandlerFrame, .addEffectHandler,
   .raiseEffect, .skipEffectHandler, .enterEffectHandler, .exitEffectHandler, .resumeEffect,
   .receiveCallResult, .returnCall, .newUtxo, .enterConstructor, .mint, .enterMint, .receiveNewResourceHandle]

/-- Padding has no Quint event. Keep the other rows in their original order. -/
def eventRows (rows : List circuit.Assignment) :=
  rows.filter fun w => circuit.env w ExecutionRows.paddingSelector != 1

/-- The finite alphabet supplied once to the Quint module for the entire segment. -/
def traceEvents (rows : List circuit.Assignment) : EventSet :=
  Quint.Set.ofList ((eventRows rows).flatMap fun w =>
    (eventOpcodes.filter fun op => circuit.env w op.selector == 1).map (rowEvent w))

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
  | .take_return_, .ReturnEvent _ => True
  | .take_set_storage, .SetStorageEvent _ => True
  | .take_set_token_storage, .SetTokenStorageEvent _ => True
  | .take_preload_method, .PreloadMethodEvent _ => True
  | .take_begin_execution_resources, .BeginExecutionEvent _ => True
  | .take_call_coordinator_resources, .CallCoordinatorEvent _ => True
  | .take_call_constructor, .CallConstructorEvent _ => True
  | .take_enter_mint_23, .EnterMintEvent _ => True
  | .take_enter_mint_24, .EnterMintEvent _ => True
  | .take_enter_constructor, .EnterConstructorEvent _ => True
  | .take_yield_begin, .YieldBeginEvent => True
  | .take_register_method, .RegisterMethodEvent _ => True
  | .take_receive_new_resource_handle, .ReceiveNewResourceHandleEvent _ => True
  | .take_call_method, .CallMethodEvent _ => True
  | .take_has_method, .HasMethodEvent _ => True
  | .take_upcast, .UpcastEvent _ => True
  | .take_attach_32, .AttachEvent _ => True
  | .take_attach_33, .AttachEvent _ => True
  | .take_enter_attach_34, .EnterAttachEvent _ => True
  | .take_enter_attach_35, .EnterAttachEvent _ => True
  | .take_enter_call_resources, .EnterCallEvent _ => True
  | .take_get_storage, .GetStorageEvent _ => True
  | .take_get_token_storage, .GetTokenStorageEvent _ => True
  | .take_read_abi, .ReadAbiEvent _ => True
  | .take_skip_consumed, .SkipConsumedEvent => True
  | .take_finalize_coordinator, .FinalizeCoordinatorEvent => True
  | .take_finish_transaction, .FinishTransactionEvent => True
  | .take_transaction_complete, .TransactionCompleteEvent => True
  | .take_execution_complete, .ExecutionCompleteEvent => True
  | _, _ => False

def MatchingStep (events : EventSet) (w : circuit.Assignment) (s t : SpecState) : Prop :=
  MatchesEvent w t.last_event ∧ (eventSystem events).tr ⟨⟩ s t.last_event t

/-- The carried control registers shared by the actions. The same layout applies at
both boundaries. Look up each position by its before-column in the export. -/
structure Registers where
  txPhase : Int
  lastInputHasAbi : Int
  curr : Int
  currPhase : Int
  stackLength : Int
  head : Int
  depth : Int
  arenaLength : Int
  methods : Int
  /-- The value handed from one step to the next: a result on its way to its receiver, or the
  arguments of a call on their way to the callee. -/
  pending : List Int
  /-- The eight limbs of the identity a call hands to its callee. -/
  pendingIdentity : List Int
  pendingResources : List Int
  nextCoord : Int
  nextUtxo : Int
  instanceDepth : Int
  nextToken : Int
  coordCursor : Int
  outputCursor : Int
  abiRemaining : Int
  abiOrdinal : Int

def Registers.readFrom (readAt : String → Nat → Int) : Registers :=
  let read (name : String) : Int := readAt name 0
  { txPhase := read "COL_TX_PHASE"
    lastInputHasAbi := read "COL_LAST_INPUT_HAS_ABI"
    curr := read "COL_CURR"
    currPhase := read "COL_CURR_PHASE"
    stackLength := read "COL_CALL_SP"
    head := read "COL_EFFECT_HEAD"
    depth := read "COL_EFFECT_DEPTH"
    arenaLength := read "COL_EFFECT_ARENA_LEN"
    methods := read "COL_METHOD_DICTIONARY_LEN"
    pending := (List.range 4).map (readAt "COL_PENDING_VALUE")
    pendingIdentity := (List.range 8).map (readAt "COL_PENDING_METHOD")
    pendingResources := (List.range resourceSlots).map (readAt "COL_PENDING_RESOURCES")
    nextCoord := read "COL_NEXT_COORD_ID"
    nextUtxo := read "COL_NEXT_UTXO_ID"
    instanceDepth := read "COL_INSTANCE_DEPTH"
    nextToken := read "COL_NEXT_TOKEN_ID"
    coordCursor := read "COL_COORD_CURSOR"
    outputCursor := read "COL_OUTPUT_CURSOR"
    abiRemaining := read "COL_ABI_READ_REMAINING"
    abiOrdinal := read "COL_ABI_READ_ORDINAL" }

def registers (carried : List F) : Registers :=
  let columns := (circuit.continuity.flatMap (·.links)).map Prod.snd
  Registers.readFrom fun name i =>
    (carried[columns.idxOf (CircuitRow.column (name ++ "_BEFORE") i)]!).val

/-- The callee sees the arguments and identity saved in the top frame. -/
def PendingCall (registers : Registers) (s : SpecState) : Prop :=
    («utils::last» s.state.call_stack).expected_arguments = registers.pending.map Operands.centered ∧
    («utils::last» s.state.call_stack).expected_identity =
      some (Operands.decodeIdentity fun i => (registers.pendingIdentity[i]!).toNat)

/-- The output cursor scans UTXOs then tokens. A nonzero remainder requires more ABI reads
before the next output can be processed. The coordinator cursor counts from one. -/
def OutputScan (r : Registers) (s : SpecState) : Prop :=
  r.outputCursor = s.state.output_cursor ∧ r.abiRemaining = s.state.abi_read_remaining ∧
    r.abiOrdinal = s.state.abi_read_ordinal ∧ r.coordCursor = s.state.next_coordinator_to_finalize

/-- Relates the registers and memory at a circuit boundary to the Quint state.
The relation covers signer checks, effect scopes and dispatch, calls and returns,
resource handles, token ownership, ABI method counts, order and membership, and the output scan.

Scope metadata describes allocated nodes. For each valid method slot, registration agrees with
set membership, including at future node IDs where the effect is still unregistered. The frame
memories describe every frame of the call stack.

A result on its way to its receiver waits in the pending-value registers, which is what
`result` records: a handler's result until the raiser resumes, a returned call's until the caller
receives it. The pending-value and pending-identity registers carry arguments and
the expected identity to a constructor, UTXO method or coordinator until the callee enters. -/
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
  dispatch : DispatchContext registers.methods memory s
  frames : CallFrames memory s.state.call_stack
  result : s.state.curr_cid_phase = .EffectResumePending ∨ s.state.curr_cid_phase = .CallResultPending →
    («utils::last» s.state.call_stack).expected_result = registers.pending.map Operands.centered
  nextCoord : registers.nextCoord = s.state.next_coordinator_id
  nextUtxo : registers.nextUtxo = s.state.next_utxo_id
  constructorCall : s.state.curr_cid_phase = .CtorEnterPending → PendingCall registers s
  resources : Resources registers.instanceDepth memory s
  methodCounts : MethodCounts memory s
  membership : MethodMembership registers.methods memory s
  tokens : Tokens registers.nextToken memory s
  /-- Methods and coordinators receive a named call and the encoded pending resources.
  An attachment passes the owner to the token. -/
  programCall : s.state.curr_cid_phase = .CallEnterPending →
    match s.state.curr with
    | .Token _ => registers.pending[0]? = some (coroutineCode (Quint.Map.get s.state.token_owners s.state.curr))
    | .Utxo _ | .Coord _ => PendingCall registers s ∧
        registers.pendingResources = s.state.pending_resources.map (fun id => (id.map coroutineCode).getD 0)
  /-- A new input UTXO can follow the previous one only after its first method. -/
  lastInput : registers.txPhase = txPhaseCode .Loading →
    registers.lastInputHasAbi = if lastInputHasAbi s then 1 else 0
  output : OutputScan registers s
  abiMethods : AbiMethods registers.methods memory s

/-! The verifier's initial carried state, from the export, and a mirror of its initial memory image
(`memory.rs`: zero-initialized RAMs with preloaded method dictionary, signer ROMs and input token owners). -/

export EffectDictionary (MethodHash decodeMethod withMethodROM)

/-- Rust's `initial_state`, exported for an empty dictionary. A Rust test checks
that only the dictionary length column depends on the dictionary. -/
def initialCarried (methodCount : Nat) : List F :=
  (((circuit.continuity.flatMap (·.links)).map Prod.snd).zip InitialState.emptyDictionary).map fun p =>
    if p.1 = InitialState.dictionaryLengthColumn then Fin.ofNat _ methodCount else Fin.ofNat _ p.2

/-- The export has one value per carried column, so the `zip` above drops nothing. -/
theorem initialCarried_complete :
    InitialState.emptyDictionary.length = ((circuit.continuity.flatMap (·.links)).map Prod.snd).length := by
  decide

def zeroMemory : MemoryState := fun _ _ => some 0

def initialMemory (methods : List MethodHash) (signers : List UInt64) (owners : List UInt32) : MemoryState :=
  SignerBridge.withSignerROM (withMethodROM (withTokenOwners zeroMemory owners) methods) signers

/-- The Quint transaction state corresponding to the verifier's initial memory preload. -/
def initialTransaction (owners : List UInt32) (signers : List UInt64) : SpecState :=
  { last_event := .Start
    state := «starstream::new_transaction» (owners.map fun o => (o.toNat : Int)) (SignerBridge.signerSet signers) }

/-! The consistency witness is a state of a specification run, not a hand-built one: from
`new_tx`, begin execution, enter the entry script, and open one scope. -/

def witnessBegin : lean_bridge.Event :=
  .BeginExecutionEvent
    { script := "", arguments := «starstream::UNIT_VALUE», ids := List.replicate resourceSlots «starstream::EMPTY_ENTRY_SLOT» }

def witnessEnter : lean_bridge.Event :=
  .EnterCallEvent
    { identity := "", arguments := «starstream::UNIT_VALUE», resources := List.replicate resourceSlots { kind := 0, handle := 0 } }

def witnessFresh : SpecState := { last_event := .Start, state := «starstream::new_tx» }

def witnessBegun : SpecState :=
  { last_event := witnessBegin, state :=
      { «starstream::enter_fresh_coordinator» «starstream::new_tx» "" «starstream::UNIT_VALUE» with
        tx_phase := .Running, pending_resources := «starstream::empty_pending_resources»,
        tx_entry := some {
          script := "", arguments := «starstream::UNIT_VALUE»,
          resource_ids := List.replicate resourceSlots «starstream::EMPTY_ENTRY_SLOT» } } }

def witnessEntered : SpecState :=
  { last_event := witnessEnter, state := { witnessBegun.state with curr_cid_phase := .Executing } }

def witnessScope : EffectScope :=
  { parent := none, owner := .Coord 1, frame_id := 0, effects := Quint.Set.ofList [] }

def witnessState : SpecState := afterPush witnessEntered 0

def witnessCarried : List F :=
  ((circuit.continuity.flatMap (·.links)).map Prod.snd).map fun c =>
    if c = CircuitRow.column "COL_TX_PHASE_BEFORE" then 1
    else if c = CircuitRow.column "COL_COORD_CURSOR_BEFORE" then 1
    else if c = CircuitRow.column "COL_NEXT_COORD_ID_BEFORE" then 2
    else if c = CircuitRow.column "COL_CURR_BEFORE" then 4
    else if c = CircuitRow.column "COL_CALL_SP_BEFORE" then 1
    else if c = CircuitRow.column "COL_EFFECT_HEAD_BEFORE" then 1
    else if c = CircuitRow.column "COL_EFFECT_DEPTH_BEFORE" then 1
    else if c = CircuitRow.column "COL_EFFECT_ARENA_LEN_BEFORE" then 1
    else if c = CircuitRow.column "COL_METHOD_DICTIONARY_LEN_BEFORE" then 2
    else 0

/-- Two dictionary slots (all-zero and one), padded with zeros, and the owner of the one scope.
The entry frame is all zeros: a program call from `Coord 0`, which was executing with no scope. -/
def witnessMemory : MemoryState := fun memory address =>
  if memory = MethodMemory.table ∧ address = [8] then some 1
  else if memory = ScopeMemory.owner ∧ address = [1] then some 4
  else some 0

end TraceRefinement
