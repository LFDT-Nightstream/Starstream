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
import TraceRefinement.Bridge.IoCommitment
import TraceRefinement.Bridge.TraceCommitments

/-! The definitions the public theorems in `TraceRefinement.lean` are stated with. No proofs.
`Represents` also refers to `DispatchContext`, `CallFrames`, `Resources`, `MethodCounts`, `AbiMethods`, `MethodMembership`, `Tokens` and `Preloaded`, which are defined next
to their lemmas under `Bridge/`. `WellFormed` is in `Spec/Invariant.lean`. -/

open StarstreamCircuit Starstream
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
def resourceArguments (w : circuit.Assignment) : List ResourceArgument :=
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

def rowEvent (w : circuit.Assignment) : ExecutionRows.Opcode → Starstream.Event
  | .finishTransaction => .FinishTransaction
  | .finalizeCoordinator => .FinalizeCoordinator
  | .readAbi => .ReadAbi (Operands.eventIdentity w)
  | .getTokenStorage => .GetTokenStorage (word w ResourceRows.tokenTypeId) (Operands.result w)
  | .getStorage => .GetStorage (Operands.result w)
  | .skipConsumed => .SkipConsumed
  | .attach => .Attach (word w ResourceRows.handle) (word w ResourceRows.secondHandle)
  | .enterAttach => .EnterAttach (word w ResourceRows.handle) (word w ResourceRows.tokenTypeId)
  | .yieldBegin => .YieldBegin
  | .setStorage =>
      if word w (CircuitRow.column "COL_UTXO_LOAD") = 1 then .SetStorage (Operands.arguments w)
      else .SetTokenStorage (Operands.arguments w) (word w ResourceRows.tokenTypeId)
  | .preloadMethod => .PreloadMethod (Operands.eventIdentity w)
  | .registerMethod => .RegisterMethod (Operands.eventIdentity w)
  | .enterCall => .EnterCall (Operands.eventIdentity w) (Operands.arguments w) (resourceArguments w)
  | .beginExecution => .BeginExecution (Operands.eventIdentity w) (Operands.arguments w) (entryResourceIds w)
  | .callCoordinator => .CallCoordinator (Operands.eventIdentity w) (Operands.arguments w) (resourceArguments w)
  | .callMethod => .CallMethod (word w ResourceRows.handle) (Operands.eventIdentity w) (Operands.arguments w)
  | .hasMethod => .HasMethod (word w ResourceRows.handle) (Operands.eventIdentity w) (MethodMemory.result w)
  | .upcast => .Upcast (word w ResourceRows.secondHandle) (word w ResourceRows.handle)
  | .assertSignedBy => .AssertSignedBy (requestedSigner w)
  | .popEffectHandlerFrame => .PopEffectHandlerFrame
  | .pushEffectHandlerFrame => .PushEffectHandlerFrame (Operands.effectFrameId w)
  | .addEffectHandler => .AddEffectHandler (Operands.eventIdentity w)
  | .raiseEffect => .RaiseEffect (Operands.eventIdentity w) (Operands.arguments w)
  | .skipEffectHandler => .SkipEffectHandler
  | .enterEffectHandler => .EnterEffectHandler (Operands.effectFrameId w) (Operands.eventIdentity w) (Operands.arguments w)
  | .exitEffectHandler => .ExitEffectHandler (Operands.result w)
  | .resumeEffect => .ResumeEffect (Operands.result w)
  | .receiveNewResourceHandle => .ReceiveNewResourceHandle (word w ResourceRows.handle)
  | .receiveCallResult => .ReceiveCallResult (Operands.result w)
  | .returnCall => .Return (Operands.result w)
  | .mint => .Mint (Operands.eventIdentity w) (Operands.arguments w)
  | .enterMint => .EnterMint (Operands.eventIdentity w) (Operands.arguments w) (word w ResourceRows.tokenTypeId)
  | .newUtxo => .NewUtxo (Operands.eventIdentity w) (Operands.arguments w)
  | .enterConstructor => .EnterConstructor (Operands.eventIdentity w) (Operands.arguments w)

def MatchesEvent (w : circuit.Assignment) (event : Starstream.Event) : Prop :=
  ∃ op : ExecutionRows.Opcode, circuit.env w op.selector = 1 ∧ rowEvent w op = event

/-- Padding has no specification event. Keep the other rows in their original order. -/
def eventRows (rows : List circuit.Assignment) :=
  rows.filter fun w => circuit.env w ExecutionRows.paddingSelector != 1

/-- The selected row determines the input to the executable specification. -/
def MatchingStep (w : circuit.Assignment) (s t : SpecState) : Prop :=
  ∃ e, MatchesEvent w e ∧ Starstream.step s e = some t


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
    (Slots.last s.call_stack).expected_arguments = registers.pending.map Operands.centered ∧
    (Slots.last s.call_stack).expected_identity =
      some (Operands.decodeIdentity fun i => (registers.pendingIdentity[i]!).toNat)

/-- The output cursor scans UTXOs then tokens. A nonzero remainder requires more ABI reads
before the next output can be processed. The coordinator cursor counts from one. -/
def OutputScan (r : Registers) (s : SpecState) : Prop :=
  r.outputCursor = s.output_cursor ∧ r.abiRemaining = s.abi_read_remaining ∧
    r.abiOrdinal = s.abi_read_ordinal ∧ r.coordCursor = s.next_coordinator_to_finalize

/-- Relates the registers and memory at a circuit boundary to the abstract state.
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
  txPhase : registers.txPhase = txPhaseCode s.tx_phase
  curr : registers.curr = coroutineCode s.curr
  currPhase : registers.currPhase = phaseCode s.curr_cid_phase
  stack : registers.stackLength = Slots.length s.call_stack
  head : registers.head = headCode s.effect_head
  depth : registers.depth = s.effect_local_depth
  arenaLength : registers.arenaLength = Slots.length s.effect_arena
  parents : ∀ (i : Nat) (node : EffectScope), s.effect_arena[i]? = some node →
    ∀ v, memory ScopeMemory.parent [(i : Int)+1] = some v → v = headCode node.parent
  dispatch : DispatchContext registers.methods memory s
  frames : CallFrames memory s.call_stack
  result : s.curr_cid_phase = .EffectResumePending ∨ s.curr_cid_phase = .CallResultPending →
    (Slots.last s.call_stack).expected_result = registers.pending.map Operands.centered
  nextCoord : registers.nextCoord = s.next_coordinator_id
  nextUtxo : registers.nextUtxo = s.next_utxo_id
  constructorCall : s.curr_cid_phase = .CtorEnterPending → PendingCall registers s
  resources : Resources registers.instanceDepth memory s
  methodCounts : MethodCounts memory s
  membership : MethodMembership registers.methods memory s
  tokens : Tokens registers.nextToken memory s
  /-- Methods and coordinators receive a named call and the encoded pending resources.
  An attachment passes the owner to the token. -/
  programCall : s.curr_cid_phase = .CallEnterPending →
    match s.curr with
    | .Token _ => registers.pending[0]? = some (coroutineCode (Table.get s.token_owners s.curr))
    | .Utxo _ | .Coord _ => PendingCall registers s ∧
        registers.pendingResources = s.pending_resources.map (fun id => (id.map coroutineCode).getD 0)
  /-- A new input UTXO can follow the previous one only after its first method. -/
  lastInput : registers.txPhase = txPhaseCode .Loading →
    registers.lastInputHasAbi = if lastInputHasAbi s then 1 else 0
  output : OutputScan registers s
  abiMethods : AbiMethods registers.methods memory s

/-! The verifier's initial carried state, from the export, and a mirror of its initial memory image
(`memory.rs`: zero-initialized RAMs with preloaded method dictionary, signer ROMs and input token owners). -/

export EffectDictionary (MethodHash decodeMethod withMethodROM)
export IoRows (Digest Block Compress ImplementsCompression IoRecord rowIoRecord ioDigest zeroDigest foldBlocks)
export GuestEventRows (GuestEvent opGuestEvent opEventOwner rowGuestEntry rowGuestEvent)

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

/-- Hand-written mirror of `transaction_preload` (`src/memory.rs`) on top of Nebula's
zero-initialized ROM and RAM images. Connecting this definition to Nightstream's
`Binding.Initial` and deriving `methods.Nodup` from Rust's strictly sorted dictionary
validation remain outside this file. -/
def initialMemory (methods : List MethodHash) (signers : List UInt64) (owners : List UInt32) : MemoryState :=
  SignerBridge.withSignerROM (withMethodROM (withTokenOwners zeroMemory owners) methods) signers

/-- The abstract transaction state corresponding to the verifier's initial memory preload. -/
def initialTransaction (owners : List UInt32) (signers : List UInt64) : SpecState :=
  new_transaction (owners.map fun o => (o.toNat : Int)) (SignerBridge.signerSet signers)

/-! The consistency witness is a state of a specification run, not a hand-built one: from
`new_tx`, begin execution, enter the entry script, and open one scope. -/

def witnessBegin : Starstream.Event :=
  .BeginExecution "" UNIT_VALUE (List.replicate resourceSlots EMPTY_ENTRY_SLOT)

def witnessEnter : Starstream.Event :=
  .EnterCall "" UNIT_VALUE no_resources

def witnessFresh : SpecState := new_tx

def witnessBegun : SpecState :=
  { enter_fresh_coordinator new_tx "" UNIT_VALUE with
        tx_phase := .Running, pending_resources := empty_pending_resources,
        tx_entry := some {
          script := "", arguments := UNIT_VALUE,
          resource_ids := List.replicate resourceSlots EMPTY_ENTRY_SLOT } }

def witnessEntered : SpecState :=
  { witnessBegun with curr_cid_phase := .Executing }

def witnessScope : EffectScope :=
  { parent := none, owner := .Coord 1, frame_id := 0, effects := (∅ : Std.ExtHashSet _) }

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
