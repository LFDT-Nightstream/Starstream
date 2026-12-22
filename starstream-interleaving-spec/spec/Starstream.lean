import Std

/-!
Executable interleaving specification. The trace supplies one Event per step,
including observed results. A failed guard or undefined lookup rejects the step.
Stacks grow at the end. action_allowed checks the phase before step checks
event-specific guards and applies updates.
Completion checks observe the final state without consuming an event.
-/

namespace Starstream

open Std

abbrev StarstreamValue := List Int
def UNIT_VALUE : StarstreamValue := [0, 0, 0, 0]
def FIELD_MODULUS : Int := 18446744073709551557

abbrev ResourceHandle := Int
/-- Eight limbs in trace order. Rust supplies u32s. Keeping the whole natural
number here lets circuit projections preserve even out-of-range operands. -/
abbrev EventIdentity := Vector Nat 8
instance : Hashable EventIdentity where
  hash id := hash id.toArray

abbrev MethodSelector := EventIdentity
abbrev ConstructorIdentity := EventIdentity
abbrev ScriptIdentity := EventIdentity
abbrev EffectIdentity := EventIdentity

inductive CoroutineId where
  | Coord (index : Int)
  | Utxo (index : Int)
  | Token (index : Int)
  deriving DecidableEq, Hashable, Repr, Inhabited

open CoroutineId

def ENTRY_COORDINATOR := Coord 1

structure ResourceKey where
  holder : CoroutineId
  handle : ResourceHandle
  deriving DecidableEq, Hashable

inductive CurrPhase where
  | CtorEnterPending | CallEnterPending | Executing | ConstructorExecuting
  | Registering | EffectHandlerPending | EffectHandlerExecuting | EffectResumePending
  | CallResultPending | NewResourceHandlePending
  deriving DecidableEq, Repr, Inhabited

inductive CallFrameKind where
  | ProgramCall | ConstructorCall | EffectCall
  deriving DecidableEq, Inhabited

structure EffectScope where
  parent : Option Int
  owner : CoroutineId
  frame_id : Int
  effects : ExtHashSet EffectIdentity
  deriving Inhabited

structure CallFrame where
  kind : CallFrameKind
  caller : CoroutineId
  expected_arguments : StarstreamValue
  expected_result : StarstreamValue
  expected_identity : Option EventIdentity
  saved_phase : CurrPhase
  saved_effect_head : Option Int
  saved_effect_depth : Int
  deriving Inhabited

inductive UtxoLifecycle where
  | Live | Consumed
  deriving DecidableEq, Inhabited

inductive TxPhase where
  | Loading | Running | Finished
  deriving DecidableEq, Repr

structure InputUtxo where
  storage : StarstreamValue
  methods : List MethodSelector
  deriving DecidableEq, Inhabited

structure OutputUtxo where
  utxo : Int
  storage : StarstreamValue
  methods : List MethodSelector
  deriving DecidableEq, Inhabited

structure InputToken where
  owner : Int
  storage : StarstreamValue
  deriving DecidableEq, Inhabited

structure LoadedToken where
  owner : Option Int
  storage : StarstreamValue
  deriving Inhabited

structure OutputToken where
  token : Int
  owner : Int
  storage : StarstreamValue
  deriving DecidableEq, Inhabited

structure ResourceArgument where
  kind : Int
  handle : ResourceHandle
  deriving DecidableEq, Repr, Inhabited

abbrev ResourceArguments := List ResourceArgument

def ID_TAG_STRIDE : Int := 4
def UTXO_TAG : Int := 1
def TOKEN_TAG : Int := 2
def EMPTY_ENTRY_SLOT : Int := 0
def RESOURCE_SLOTS : Nat := 4

def no_resources : ResourceArguments := List.replicate RESOURCE_SLOTS ⟨0, 0⟩
def empty_pending_resources : List (Option CoroutineId) := List.replicate RESOURCE_SLOTS none

def is_u32 (word : Int) : Bool := 0 ≤ word && word < 2^32

def encode_coroutine_id : CoroutineId → Int
  | Coord i => i * ID_TAG_STRIDE
  | Utxo i => i * ID_TAG_STRIDE + UTXO_TAG
  | Token i => i * ID_TAG_STRIDE + TOKEN_TAG

def decode_entry_resource (word : Int) : Option CoroutineId := do
  guard (is_u32 word)
  let tag := word % ID_TAG_STRIDE
  let i := word / ID_TAG_STRIDE
  if tag == UTXO_TAG then some (Utxo i)
  else if tag == TOKEN_TAG then some (Token i)
  else none

def entry_resource_ids (resources : List CoroutineId) : List Int :=
  resources.map encode_coroutine_id ++ List.replicate (RESOURCE_SLOTS - resources.length) EMPTY_ENTRY_SLOT

structure EntryCall where
  script : ScriptIdentity
  arguments : StarstreamValue
  resource_ids : List Int
  deriving DecidableEq

structure TransactionStatement where
  inputs : List InputUtxo
  input_tokens : List InputToken
  entry : EntryCall
  outputs : List OutputUtxo
  output_tokens : List OutputToken
  signers : ExtHashSet Int
  deriving DecidableEq

/-- The field defaults give the initial state. Coord 0 is the transaction context. -/
structure State where
  tx_phase : TxPhase := .Loading
  preloaded_tokens : Int := 0
  tx_entry : Option EntryCall := none
  pending_resources : List (Option CoroutineId) := empty_pending_resources
  tx_signers : ExtHashSet Int := ∅
  input_tokens : List LoadedToken := []
  output_tokens : List OutputToken := []
  tx_inputs : List InputUtxo := []
  tx_outputs : List OutputUtxo := []
  output_cursor : Int := 0
  -- Coordinators are allocated per call; Coord(0) is the transaction context.
  next_coordinator_id : Int := 1
  next_coordinator_to_finalize : Int := 1
  curr : CoroutineId := Coord 0
  call_stack : List CallFrame := []
  effect_arena : List EffectScope := []
  -- During search the head is the cursor and the depth still belongs to the
  -- raiser.
  effect_head : Option Int := none
  -- Scopes pushed by the current invocation and not yet popped; these are the
  -- top nodes of the visible chain. During a pending search this is still the
  -- raiser's count.
  effect_local_depth : Int := 0
  -- Program invocations remain through Receive*. Handler entry leaves this stack alone.
  instance_stack : List CoroutineId := []
  curr_cid_phase : CurrPhase := .Executing
  utxo_lifecycle : ExtHashMap CoroutineId UtxoLifecycle := ∅
  next_token_id : Int := 0
  next_utxo_id : Int := 0
  enabled_methods : ExtHashMap CoroutineId (ExtHashSet MethodSelector) := ∅
  abi_method_count : ExtHashMap CoroutineId Int := ∅
  abi_registrations : ExtHashMap CoroutineId (List MethodSelector) := ∅
  abi_read_remaining : Int := 0
  abi_read_ordinal : Int := 0
  token_type_ids : ExtHashMap CoroutineId Int := ∅
  token_owners : ExtHashMap CoroutineId CoroutineId := ∅
  resource_resolver : ExtHashMap ResourceKey CoroutineId := ∅

inductive Event where
  | SetStorage (storage : StarstreamValue)
  | SetTokenStorage (storage : StarstreamValue) (token_type_id : Int)
  | PreloadMethod (method : MethodSelector)
  | GetStorage (storage : StarstreamValue)
  | GetTokenStorage (token_type_id : Int) (storage : StarstreamValue)
  | ReadAbi (method : MethodSelector)
  | SkipConsumed
  | FinalizeCoordinator
  | FinishTransaction
  | BeginExecution (script : ScriptIdentity) (arguments : StarstreamValue) (ids : List Int)
  | CallCoordinator (script : ScriptIdentity) (arguments : StarstreamValue) (resources : ResourceArguments)
  | NewUtxo (constructor : ConstructorIdentity) (arguments : StarstreamValue)
  | Mint (constructor : ConstructorIdentity) (arguments : StarstreamValue)
  | EnterMint (constructor : ConstructorIdentity) (arguments : StarstreamValue) (token_type_id : Int)
  | EnterConstructor (constructor : ConstructorIdentity) (arguments : StarstreamValue)
  | YieldBegin
  | RegisterMethod (method : MethodSelector)
  | Return (result : StarstreamValue)
  | ReceiveNewResourceHandle (resource : ResourceHandle)
  | CallMethod (resource : ResourceHandle) (method : MethodSelector) (arguments : StarstreamValue)
  | HasMethod (resource : ResourceHandle) (method : MethodSelector) (present : Bool)
  | Upcast (source result : ResourceHandle)
  | Attach (token destination : ResourceHandle)
  | EnterAttach (destination : ResourceHandle) (token_type_id : Int)
  | ReceiveCallResult (result : StarstreamValue)
  | EnterCall (identity : EventIdentity) (arguments : StarstreamValue) (resources : ResourceArguments)
  | PushEffectHandlerFrame (frame_id : Int)
  | AddEffectHandler (effect : EffectIdentity)
  | AssertSignedBy (key : Int)
  | PopEffectHandlerFrame
  | RaiseEffect (effect : EffectIdentity) (arguments : StarstreamValue)
  | SkipEffectHandler
  | EnterEffectHandler (frame_id : Int) (effect : EffectIdentity) (arguments : StarstreamValue)
  | ExitEffectHandler (result : StarstreamValue)
  | ResumeEffect (result : StarstreamValue)
  deriving Repr

def is_utxo : CoroutineId → Bool | Utxo _ => true | _ => false
def is_coord : CoroutineId → Bool | Coord _ => true | _ => false
def is_token : CoroutineId → Bool | Token _ => true | _ => false

def guest_executing (s : State) : Bool :=
  match s.curr_cid_phase with
  | .Executing | .ConstructorExecuting | .Registering | .EffectHandlerExecuting => true
  | _ => false

def execution_finished (s : State) : Bool :=
  s.tx_phase == .Running && s.curr == Coord 0

/-- Guest phase checks depend only on the operation, independently of its operands.
Minting shares the constructor protocol and attachment shares call entry. -/
inductive GuestOp where
  | NewUtxo
  | CallCoordinator
  | CallMethod
  | Attach
  | ReceiveNewResourceHandle
  | EnterConstructor
  | ReceiveCallResult
  | EnterCall
  | Return
  | YieldBegin
  | RegisterMethod
  | RaiseEffect
  | PushEffectHandlerFrame
  | HasMethod
  | Upcast
  | AssertSignedBy
  | AddEffectHandler
  | PopEffectHandlerFrame
  | SkipEffectHandler
  | EnterEffectHandler
  | ExitEffectHandler
  | ResumeEffect
  deriving DecidableEq

def guest_allowed (s : State) (op : GuestOp) : Bool :=
  let phase := s.curr_cid_phase
  let running := s.tx_phase == .Running && s.curr != Coord 0 && !s.call_stack.isEmpty
  let token_allowed := match op with
    | .EnterConstructor | .EnterCall
    | .HasMethod | .Upcast | .AssertSignedBy | .Return => true
    | _ => false
  let guest := running && (!is_token s.curr || token_allowed)
  match op with
  | .NewUtxo | .CallCoordinator | .CallMethod | .Attach =>
    guest && (phase == .Executing || phase == .EffectHandlerExecuting)
  | .ReceiveNewResourceHandle => guest && phase == .NewResourceHandlePending
  | .EnterConstructor => guest && phase == .CtorEnterPending
  | .ReceiveCallResult => guest && phase == .CallResultPending
  | .EnterCall => guest && phase == .CallEnterPending
  | .Return => guest && (phase == .Executing || phase == .ConstructorExecuting || phase == .Registering)
  | .YieldBegin => guest && phase == .Executing
  | .RegisterMethod => guest && (phase == .ConstructorExecuting || phase == .Registering)
  | .RaiseEffect =>
    guest && (phase == .Executing || phase == .ConstructorExecuting || phase == .EffectHandlerExecuting)
  | .PushEffectHandlerFrame | .HasMethod | .Upcast | .AssertSignedBy
  | .AddEffectHandler | .PopEffectHandlerFrame => guest && guest_executing s
  | .SkipEffectHandler | .EnterEffectHandler => guest && phase == .EffectHandlerPending
  | .ExitEffectHandler => guest && phase == .EffectHandlerExecuting
  | .ResumeEffect => guest && phase == .EffectResumePending

def action_allowed (s : State) (event : Event) : Bool :=
  match event with
  | .SetStorage .. | .SetTokenStorage .. | .PreloadMethod .. | .BeginExecution .. =>
    s.tx_phase == .Loading
  | .GetStorage .. | .GetTokenStorage .. | .SkipConsumed | .FinalizeCoordinator | .FinishTransaction =>
    execution_finished s
  | .ReadAbi .. => s.tx_phase == .Running
  | .NewUtxo .. => guest_allowed s .NewUtxo
  | .Mint .. => guest_allowed s .NewUtxo
  | .CallCoordinator .. => guest_allowed s .CallCoordinator
  | .CallMethod .. => guest_allowed s .CallMethod
  | .Attach .. => guest_allowed s .Attach
  | .ReceiveNewResourceHandle .. => guest_allowed s .ReceiveNewResourceHandle
  | .EnterConstructor .. => guest_allowed s .EnterConstructor
  | .EnterMint .. => guest_allowed s .EnterConstructor
  | .ReceiveCallResult .. => guest_allowed s .ReceiveCallResult
  | .EnterCall .. => guest_allowed s .EnterCall
  | .EnterAttach .. => guest_allowed s .EnterCall
  | .Return .. => guest_allowed s .Return
  | .YieldBegin => guest_allowed s .YieldBegin
  | .RegisterMethod .. => guest_allowed s .RegisterMethod
  | .RaiseEffect .. => guest_allowed s .RaiseEffect
  | .PushEffectHandlerFrame .. => guest_allowed s .PushEffectHandlerFrame
  | .HasMethod .. => guest_allowed s .HasMethod
  | .Upcast .. => guest_allowed s .Upcast
  | .AssertSignedBy .. => guest_allowed s .AssertSignedBy
  | .AddEffectHandler .. => guest_allowed s .AddEffectHandler
  | .PopEffectHandlerFrame => guest_allowed s .PopEffectHandlerFrame
  | .SkipEffectHandler => guest_allowed s .SkipEffectHandler
  | .EnterEffectHandler .. => guest_allowed s .EnterEffectHandler
  | .ExitEffectHandler .. => guest_allowed s .ExitEffectHandler
  | .ResumeEffect .. => guest_allowed s .ResumeEffect

def valid_value (value : StarstreamValue) : Bool :=
  value.length == 4 && value.all fun word => 0 ≤ word && word < FIELD_MODULUS

def new_tx : State := {}

def new_transaction (owners : List Int) (signers : ExtHashSet Int) : State :=
  { preloaded_tokens := owners.length
    token_owners := ExtHashMap.ofList (owners.zipIdx.map fun (owner, i) => (Token i, Utxo owner))
    tx_signers := signers }

def transaction_statement (s : State) : Option TransactionStatement := do
  let entry ← s.tx_entry
  let inputs ← s.input_tokens.mapM fun token => do
    pure ({ owner := ← token.owner, storage := token.storage } : InputToken)
  return { entry, inputs := s.tx_inputs, input_tokens := inputs, outputs := s.tx_outputs,
           output_tokens := s.output_tokens, signers := s.tx_signers }

def last_input_has_abi (s : State) : Bool :=
  s.next_utxo_id == 0 ||
    (s.enabled_methods[Utxo (s.next_utxo_id - 1)]?).any fun methods => !methods.isEmpty

def coroutine_local_id : CoroutineId → Int
  | Utxo i | Token i | Coord i => i

def transaction_complete (s : State) : Bool :=
  s.next_token_id == (s.output_tokens.length : Int) &&
  (s.input_tokens.length : Int) == s.preloaded_tokens &&
  (s.input_tokens.all fun token =>
    token.owner.any fun owner => 0 ≤ owner && owner < (s.tx_inputs.length : Int)) &&
  (s.output_tokens.zipIdx.all fun (output, i) =>
    output.token == (i : Int) && valid_value output.storage &&
    s.tx_outputs.any fun u => u.utxo == output.owner) &&
  s.tx_phase == .Finished

def verify_transaction (s : State) (expected : TransactionStatement) : Bool :=
  transaction_complete s && transaction_statement s == some expected

/- Shared updates for loading and guest actions. -/

def allocate_utxo (s : State) : State :=
  let target := Utxo s.next_utxo_id
  { s with
    next_utxo_id := s.next_utxo_id + 1
    utxo_lifecycle := s.utxo_lifecycle.insert target .Live
    enabled_methods := s.enabled_methods.insert target ∅
    abi_method_count := s.abi_method_count.insert target 0
    abi_registrations := s.abi_registrations.insert target [] }

-- Registrations preserve duplicates and order, even though membership is a set.
def append_method (s : State) (target : CoroutineId) (method : MethodSelector) :
    Option State := do
  let count ← s.abi_method_count[target]?
  guard (count < 255)
  let methods ← s.abi_registrations[target]?
  let enabled ← s.enabled_methods[target]?
  return { s with
    abi_method_count := s.abi_method_count.insert target (count + 1)
    abi_registrations := s.abi_registrations.insert target (methods ++ [method])
    enabled_methods := s.enabled_methods.insert target (enabled.insert method) }

def valid_resources (resources : ResourceArguments) : Bool :=
  resources.length == RESOURCE_SLOTS && resources.zipIdx.all fun (arg, i) =>
    is_u32 arg.handle && 0 ≤ arg.kind && arg.kind ≤ 2 &&
    (arg.kind != 0 || arg.handle == 0) &&
    (i == 0 || arg.kind == 0 || resources[i-1]?.any fun prev => prev.kind != 0)

def resource_argument_kind : Option CoroutineId → Int
  | none => 0
  | some (Utxo _) => 1
  | some (Token _) => 2
  | some (Coord _) => -1

def is_loaded_input (s : State) : CoroutineId → Bool
  | Utxo i => i < s.next_utxo_id
  | Token i => i < s.next_token_id
  | Coord _ => false

def forward_resource (s : State) (arg : ResourceArgument) :
    Option (Option CoroutineId) := do
  if arg.kind == 0 then return none
  let id ← s.resource_resolver[ResourceKey.mk s.curr arg.handle]?
  guard (resource_argument_kind (some id) == arg.kind)
  return some id

def bind_resources (s : State) (resources : ResourceArguments) :
    Option (ExtHashMap ResourceKey CoroutineId) := do
  -- Checking the updated map also rejects duplicate nonempty handles in this call.
  resources.zipIdx.foldlM (init := s.resource_resolver) fun bindings (arg, i) => do
    let id ← s.pending_resources[i]?
    guard (arg.kind == resource_argument_kind id)
    match id with
    | none => return bindings
    | some cid =>
      let key : ResourceKey := ⟨s.curr, arg.handle⟩
      guard (key ∉ bindings)
      return bindings.insert key cid

def frame_for (s : State) (kind : CallFrameKind) (identity : Option EventIdentity)
    (arguments : StarstreamValue) : CallFrame :=
  { kind, caller := s.curr, expected_arguments := arguments, expected_result := UNIT_VALUE
    expected_identity := identity, saved_phase := s.curr_cid_phase
    saved_effect_head := s.effect_head, saved_effect_depth := s.effect_local_depth }

def push_instance (s : State) (target : CoroutineId) (frame : CallFrame) : State :=
  { s with
    curr := target
    curr_cid_phase := if frame.kind == .ConstructorCall then .CtorEnterPending else .CallEnterPending
    effect_local_depth := 0
    instance_stack := s.instance_stack ++ [target]
    call_stack := s.call_stack ++ [frame] }

def enter_fresh_coordinator (s : State) (script : ScriptIdentity) (arguments : StarstreamValue) : State :=
  let frame := frame_for s .ProgramCall (some script) arguments
  { push_instance s (Coord s.next_coordinator_id) frame with
    next_coordinator_id := s.next_coordinator_id + 1 }

def call_constructor (s : State) (minting : Bool) (constructor : ConstructorIdentity)
    (arguments : StarstreamValue) : Option State := do
  guard (valid_value arguments && is_coord s.curr)
  let target := if minting then Token s.next_token_id else Utxo s.next_utxo_id
  let allocated := if minting then { s with next_token_id := s.next_token_id + 1 } else allocate_utxo s
  return push_instance allocated target (frame_for s .ConstructorCall (some constructor) arguments)

def check_frame (s : State) (kind : CallFrameKind) (identity : EventIdentity)
    (arguments : StarstreamValue) : Option Unit := do
  guard (valid_value arguments)
  let frame ← s.call_stack.getLast?
  guard (frame.kind == kind && frame.expected_arguments == arguments &&
    frame.expected_identity == some identity)

def pop_instance (s : State) (frame : CallFrame) : Option State := do
  guard (frame.caller == s.curr && !s.instance_stack.isEmpty)
  return { s with
    instance_stack := s.instance_stack.dropLast
    call_stack := s.call_stack.dropLast
    curr_cid_phase := frame.saved_phase }

-- Indices are signed. Check the lower bound before converting to Nat.
def lookup (xs : List α) (i : Int) : Option α := do
  guard (0 ≤ i)
  xs[i.toNat]?

/-- One trace event, with phase and token restrictions shared in action_allowed. -/
def step (s : State) (event : Event) : Option State := do
  guard (action_allowed s event)
  match event with
  | .SetStorage storage =>
    guard (s.next_token_id == 0 && last_input_has_abi s && valid_value storage)
    return { allocate_utxo s with tx_inputs := s.tx_inputs ++ [⟨storage, []⟩] }
  | .SetTokenStorage storage token_type_id =>
    guard (valid_value storage)
    let token := Token s.next_token_id
    let owner := s.token_owners[token]?.map coroutine_local_id
    return { s with
      next_token_id := s.next_token_id + 1
      token_type_ids := s.token_type_ids.insert token token_type_id
      input_tokens := s.input_tokens ++ [⟨owner, storage⟩] }
  | .PreloadMethod method =>
    guard (s.next_token_id == 0 && s.next_utxo_id > 0)
    let i := s.next_utxo_id - 1
    let registered ← append_method s (Utxo i) method
    let input ← s.tx_inputs.getLast?
    guard (i < s.tx_inputs.length)
    return { registered with
      tx_inputs := s.tx_inputs.set i.toNat { input with methods := input.methods ++ [method] } }
  | .GetStorage storage =>
    guard (s.abi_read_remaining == 0 && s.output_cursor < s.next_utxo_id)
    let target := Utxo s.output_cursor
    guard (s.utxo_lifecycle[target]? == some .Live && valid_value storage)
    let count ← s.abi_method_count[target]?
    return { s with
      tx_outputs := s.tx_outputs ++ [⟨s.output_cursor, storage, []⟩]
      output_cursor := s.output_cursor + 1
      abi_read_remaining := count
      abi_read_ordinal := 0 }
  | .GetTokenStorage token_type_id storage =>
    let i := s.output_cursor - s.next_utxo_id
    guard (s.abi_read_remaining == 0 && 0 ≤ i && i < s.next_token_id)
    guard (s.token_type_ids[Token i]? == some token_type_id)
    let .Utxo owner ← s.token_owners[Token i]? | none
    guard (valid_value storage)
    return { s with
      output_tokens := s.output_tokens ++ [⟨i, owner, storage⟩]
      output_cursor := s.output_cursor + 1 }
  | .ReadAbi method =>
    guard (s.abi_read_remaining > 0)
    let methods ← s.abi_registrations[Utxo (s.output_cursor - 1)]?
    guard (lookup methods s.abi_read_ordinal == some method)
    let output ← s.tx_outputs.getLast?
    return { s with
      tx_outputs := s.tx_outputs.dropLast ++ [{ output with methods := output.methods ++ [method] }]
      abi_read_remaining := s.abi_read_remaining - 1
      abi_read_ordinal := s.abi_read_ordinal + 1 }
  | .SkipConsumed =>
    guard (s.abi_read_remaining == 0 && s.output_cursor < s.next_utxo_id)
    guard (s.utxo_lifecycle[Utxo s.output_cursor]? == some .Consumed)
    return { s with output_cursor := s.output_cursor + 1 }
  | .FinalizeCoordinator =>
    guard (s.abi_read_remaining == 0 && s.output_cursor == s.next_utxo_id + s.next_token_id)
    guard (s.next_coordinator_to_finalize < s.next_coordinator_id)
    return { s with next_coordinator_to_finalize := s.next_coordinator_to_finalize + 1 }
  | .FinishTransaction =>
    guard (s.next_coordinator_to_finalize == s.next_coordinator_id)
    guard (s.abi_read_remaining == 0 && s.output_cursor == s.next_utxo_id + s.next_token_id)
    return { s with tx_phase := .Finished }
  | .BeginExecution script arguments ids =>
    guard (valid_value arguments && last_input_has_abi s && ids.length == RESOURCE_SLOTS)
    -- Gaps are checked at EnterCall. Here an empty slot must be exactly zero.
    let pending := ids.map decode_entry_resource
    guard ((ids.zip pending).all fun (word, id) =>
      match id with
      | some resource => is_loaded_input s resource
      | none => word == EMPTY_ENTRY_SLOT)
    return { enter_fresh_coordinator s script arguments with
      tx_entry := some ⟨script, arguments, ids⟩
      pending_resources := pending
      tx_phase := .Running }
  | .CallCoordinator script arguments resources =>
    guard (valid_value arguments && valid_resources resources && is_coord s.curr)
    let ids ← resources.mapM (forward_resource s)
    return { enter_fresh_coordinator s script arguments with pending_resources := ids }
  | .NewUtxo constructor arguments => call_constructor s false constructor arguments
  | .Mint constructor arguments => call_constructor s true constructor arguments
  | .EnterMint constructor arguments token_type_id =>
    guard (is_token s.curr)
    check_frame s .ConstructorCall constructor arguments
    return { s with
      curr_cid_phase := .ConstructorExecuting
      token_type_ids := s.token_type_ids.insert s.curr token_type_id }
  | .EnterConstructor constructor arguments =>
    guard (is_utxo s.curr)
    check_frame s .ConstructorCall constructor arguments
    return { s with curr_cid_phase := .ConstructorExecuting }
  | .YieldBegin =>
    guard (s.effect_local_depth == 0 && is_utxo s.curr)
    return { s with
      abi_method_count := s.abi_method_count.insert s.curr 0
      abi_registrations := s.abi_registrations.insert s.curr []
      curr_cid_phase := .Registering
      enabled_methods := s.enabled_methods.insert s.curr ∅ }
  | .RegisterMethod method =>
    guard (is_utxo s.curr)
    let registered ← append_method s s.curr method
    return { registered with curr_cid_phase := .Registering }
  | .Return result =>
    guard (valid_value result)
    let frame ← s.call_stack.getLast?
    guard (frame.kind == .ProgramCall || frame.kind == .ConstructorCall)
    guard (s.effect_local_depth == 0)
    if frame.kind == .ConstructorCall || is_token s.curr then
      guard (frame.expected_result == result)
    let lifecycle ← if is_utxo s.curr then do
        let methods ← s.enabled_methods[s.curr]?
        pure (s.utxo_lifecycle.insert s.curr (if methods.isEmpty then .Consumed else .Live))
      else pure s.utxo_lifecycle
    return { s with
      curr := frame.caller
      effect_local_depth := frame.saved_effect_depth
      call_stack := s.call_stack.dropLast ++ [{ frame with expected_result := result }]
      utxo_lifecycle := lifecycle
      curr_cid_phase := if frame.kind == .ConstructorCall then .NewResourceHandlePending
                        else .CallResultPending }
  | .ReceiveNewResourceHandle resource =>
    let frame ← s.call_stack.getLast?
    let key : ResourceKey := ⟨s.curr, resource⟩
    guard (key ∉ s.resource_resolver)
    let target ← s.instance_stack.getLast?
    let popped ← pop_instance s frame
    return { popped with resource_resolver := s.resource_resolver.insert key target }
  | .CallMethod resource method arguments =>
    guard (valid_value arguments && is_coord s.curr)
    let target ← s.resource_resolver[ResourceKey.mk s.curr resource]?
    let methods ← s.enabled_methods[target]?
    guard (method ∈ methods)
    guard (target ∉ s.instance_stack)
    guard (s.utxo_lifecycle[target]? == some .Live)
    return push_instance s target (frame_for s .ProgramCall (some method) arguments)
  | .HasMethod resource method present =>
    let target ← s.resource_resolver[ResourceKey.mk s.curr resource]?
    guard (is_utxo target)
    let methods ← s.enabled_methods[target]?
    guard (methods.contains method == present)
    return s
  | .Upcast source result =>
    let target ← s.resource_resolver[ResourceKey.mk s.curr source]?
    let dst : ResourceKey := ⟨s.curr, result⟩
    guard (dst ∉ s.resource_resolver)
    return { s with resource_resolver := s.resource_resolver.insert dst target }
  | .Attach token destination =>
    guard (is_coord s.curr)
    let target ← s.resource_resolver[ResourceKey.mk s.curr token]?
    let owner ← s.resource_resolver[ResourceKey.mk s.curr destination]?
    guard (is_token target && is_utxo owner)
    guard (target ∉ s.token_owners)
    let called := push_instance s target (frame_for s .ProgramCall none UNIT_VALUE)
    return { called with token_owners := s.token_owners.insert target owner }
  | .EnterAttach destination token_type_id =>
    let key : ResourceKey := ⟨s.curr, destination⟩
    guard (is_token s.curr && s.token_type_ids[s.curr]? == some token_type_id)
    guard (key ∉ s.resource_resolver)
    let owner ← s.token_owners[s.curr]?
    return { s with
      curr_cid_phase := .Executing
      resource_resolver := s.resource_resolver.insert key owner }
  | .ReceiveCallResult result =>
    let frame ← s.call_stack.getLast?
    guard (valid_value result && frame.expected_result == result)
    pop_instance s frame
  | .EnterCall identity arguments resources =>
    guard (valid_resources resources)
    check_frame s .ProgramCall identity arguments
    let bindings ← bind_resources s resources
    return { s with
      curr_cid_phase := .Executing
      pending_resources := empty_pending_resources
      resource_resolver := bindings }
  | .PushEffectHandlerFrame frame_id =>
    guard (is_u32 frame_id)
    let scope : EffectScope := ⟨s.effect_head, s.curr, frame_id, ∅⟩
    return { s with
      effect_head := some s.effect_arena.length
      effect_arena := s.effect_arena ++ [scope]
      effect_local_depth := s.effect_local_depth + 1 }
  | .AddEffectHandler effect =>
    guard (s.effect_local_depth > 0)
    let id ← s.effect_head
    let scope ← lookup s.effect_arena id
    let updated := { scope with effects := scope.effects.insert effect }
    return { s with effect_arena := s.effect_arena.set id.toNat updated }
  | .AssertSignedBy key =>
    guard (key ∈ s.tx_signers)
    return s
  | .PopEffectHandlerFrame =>
    guard (s.effect_local_depth > 0)
    let scope ← lookup s.effect_arena (← s.effect_head)
    return { s with effect_head := scope.parent, effect_local_depth := s.effect_local_depth - 1 }
  | .RaiseEffect effect arguments =>
    guard (valid_value arguments)
    let frame := frame_for s .EffectCall (some effect) arguments
    return { s with call_stack := s.call_stack ++ [frame], curr_cid_phase := .EffectHandlerPending }
  | .SkipEffectHandler =>
    let frame ← s.call_stack.getLast?
    guard (frame.kind == .EffectCall)
    let effect ← frame.expected_identity
    let scope ← lookup s.effect_arena (← s.effect_head)
    guard (effect ∉ scope.effects)
    return { s with effect_head := scope.parent }
  | .EnterEffectHandler frame_id effect arguments =>
    check_frame s .EffectCall effect arguments
    let scope ← lookup s.effect_arena (← s.effect_head)
    guard (effect ∈ scope.effects)
    guard (scope.frame_id == frame_id)
    return { s with
      curr := scope.owner
      effect_head := scope.parent
      effect_local_depth := 0
      curr_cid_phase := .EffectHandlerExecuting }
  | .ExitEffectHandler result =>
    let frame ← s.call_stack.getLast?
    guard (valid_value result && frame.kind == .EffectCall && s.effect_local_depth == 0)
    -- The handler keeps the turn until ResumeEffect.
    return { s with
      call_stack := s.call_stack.dropLast ++ [{ frame with expected_result := result }]
      effect_head := frame.saved_effect_head
      effect_local_depth := frame.saved_effect_depth
      curr_cid_phase := .EffectResumePending }
  | .ResumeEffect result =>
    let frame ← s.call_stack.getLast?
    guard (valid_value result && frame.kind == .EffectCall && frame.expected_result == result)
    return { s with
      call_stack := s.call_stack.dropLast
      curr := frame.caller
      curr_cid_phase := frame.saved_phase }

/-- Which coroutine's guest trace contains a specification event. Storage events
belong to the instance being loaded or scanned. Handler entry and resume run in the
coroutine receiving control. Host-only steps have no guest entry. -/
def event_owner (s t : State) : Event → Option CoroutineId
  | .SetStorage .. => some (.Utxo s.next_utxo_id)
  | .SetTokenStorage .. => some (.Token s.next_token_id)
  | .GetStorage .. => some (.Utxo s.output_cursor)
  | .GetTokenStorage .. => some (.Token (s.output_cursor - s.next_utxo_id))
  | .EnterEffectHandler .. | .ResumeEffect .. => some t.curr
  | .BeginExecution .. | .PreloadMethod .. | .SkipEffectHandler | .ReadAbi ..
  | .SkipConsumed | .FinalizeCoordinator | .FinishTransaction => none
  | _ => some s.curr

/-- Replay the full sequence, keeping only events owned by `c` in execution
order. A rejected step invalidates the projection even if it belongs to another
coroutine. A successful prefix need not be a complete transaction. -/
def owned_events (s : State) (events : List Event) (c : CoroutineId) : Option (List Event) :=
  match events with
  | [] => some []
  | e :: rest => do
    let t ← step s e
    let tail ← owned_events t rest c
    return if event_owner s t e = some c then e :: tail else tail

/-- Replay from event index `i`, reporting the first rejected event's zero-based index. -/
def replay_from (s : State) (i : Nat) : List Event → Except Nat State
  | [] => .ok s
  | e :: rest =>
    match step s e with
    | none => .error i
    | some t => replay_from t (i + 1) rest

/-- Replay a prefix without requiring completion. -/
def replay (initial : State) (events : List Event) : Option State :=
  (replay_from initial 0 events).toOption

inductive Verdict where
  | accepted
  | rejectedStep (index : Nat)
  | incomplete
  deriving DecidableEq

/-- With a statement, check the complete transaction. Otherwise check execution only. -/
def verify (expected : Option TransactionStatement) (events : List Event) : Verdict :=
  let initial := match expected with
    | none => new_tx
    | some tx => new_transaction (tx.input_tokens.map (·.owner)) tx.signers
  match replay_from initial 0 events with
  | .error i => .rejectedStep i
  | .ok state =>
    let complete := match expected with
      | none => execution_finished state
      | some tx => verify_transaction state tx
    if complete then .accepted else .incomplete

def verify_execution (events : List Event) : Bool :=
  decide (verify none events = .accepted)

def verify_trace (expected : TransactionStatement) (events : List Event) : Bool :=
  decide (verify (some expected) events = .accepted)

/- Predicates retained from Quint simulation. Tests.lean checks
   abi_method_count_matches_registrations and mutable_effect_scopes_belong_to_current
   on specific traces. The others are currently unchecked. Replay does not enforce
   these predicates. The refinement proves preservation of a separate WellFormed
   invariant that overlaps with some of them. -/

def scope_ids (arena : List EffectScope) (start : Option Int) : Option (List Int) := do
  let mut cursor := start
  let mut ids := []
  for _ in arena do
    let some id := cursor | break
    cursor := (← lookup arena id).parent
    ids := id :: ids
  return ids

def scope_ancestor (arena : List EffectScope) (start : Option Int) (steps : Int) :
    Option (Option Int) := do
  guard (0 ≤ steps)
  let mut cursor := start
  for _ in [:steps.toNat] do
    let some id := cursor | break
    cursor := (← lookup arena id).parent
  return cursor

def scope_id_in_arena (arena : List EffectScope) : Option Int → Bool
  | some i => 0 ≤ i && i < arena.length
  | none => true

def effect_stack (s : State) : Option (List EffectScope) := do
  let ids ← scope_ids s.effect_arena s.effect_head
  ids.mapM (lookup s.effect_arena)

def effect_head_is_visible_chain (s : State) : Bool :=
  s.curr_cid_phase != .EffectHandlerPending

def effect_arena_is_well_formed (s : State) : Bool :=
  (s.effect_arena.zipIdx.all fun (scope, i) =>
    scope.parent.all fun p => 0 ≤ p && p < (i : Int)) &&
  scope_id_in_arena s.effect_arena s.effect_head &&
  s.effect_local_depth ≥ 0 &&
  s.call_stack.all fun frame =>
    scope_id_in_arena s.effect_arena frame.saved_effect_head && frame.saved_effect_depth ≥ 0

def effect_local_depth_fits_chain (s : State) : Bool :=
  !effect_head_is_visible_chain s ||
    (scope_ids s.effect_arena s.effect_head).any fun ids => s.effect_local_depth ≤ ids.length

def mutable_effect_scopes_belong_to_current (s : State) : Bool :=
  !effect_head_is_visible_chain s || s.curr_cid_phase == .EffectResumePending ||
    (effect_stack s).any fun scopes =>
      (scopes.reverse.take s.effect_local_depth.toNat).all fun scope => scope.owner == s.curr

def program_scopes_rest_on_entry_head (s : State) : Bool :=
  let executing := s.curr_cid_phase == .Executing || s.curr_cid_phase == .ConstructorExecuting ||
    s.curr_cid_phase == .Registering
  !executing || s.call_stack.getLast?.all fun frame =>
    frame.kind == .EffectCall ||
    scope_ancestor s.effect_arena s.effect_head s.effect_local_depth == some frame.saved_effect_head

def effect_search_is_saved_ancestor (s : State) : Bool :=
  s.curr_cid_phase != .EffectHandlerPending || s.call_stack.getLast?.any fun frame =>
    frame.kind == .EffectCall && s.effect_head.all fun id =>
      (scope_ids s.effect_arena frame.saved_effect_head).any fun ids => ids.contains id

def executing_handler_has_selected_owner (s : State) : Bool :=
  s.curr_cid_phase != .EffectHandlerExecuting || s.call_stack.getLast?.any fun frame =>
    frame.kind == .EffectCall &&
    (scope_ancestor s.effect_arena s.effect_head s.effect_local_depth).any fun entry_head =>
      (scope_ids s.effect_arena frame.saved_effect_head).any fun ids =>
        ids.any fun id => (lookup s.effect_arena id).any fun scope =>
          scope.parent == entry_head && scope.owner == s.curr

def coordinator_allocated (cid : CoroutineId) (next_id : Int) : Bool :=
  match cid with
  | Coord i => 0 ≤ i && i < next_id
  | _ => true

def coordinator_ids_are_allocated (s : State) : Bool :=
  let allocated := fun cid => coordinator_allocated cid s.next_coordinator_id
  s.next_coordinator_id ≥ 1 && allocated s.curr &&
  s.instance_stack.all allocated && s.call_stack.all fun frame => allocated frame.caller

def coordinator_scan_is_bounded (s : State) : Bool :=
  1 ≤ s.next_coordinator_to_finalize && s.next_coordinator_to_finalize ≤ s.next_coordinator_id

def running_coroutine_is_live (s : State) : Bool :=
  s.curr == Coord 0 || s.instance_stack.contains s.curr

def visible_scope_owners_are_live (s : State) : Bool :=
  (effect_stack s).any fun scopes => scopes.all fun scope => s.instance_stack.contains scope.owner

def coordinator_instances_are_fresh (s : State) : Bool :=
  let coords := s.instance_stack.filter is_coord
  (ExtHashSet.ofList coords).size == coords.length

def coord_stack (s : State) : Bool :=
  !is_utxo s.curr || s.call_stack.length > 1

def all_entries (m : ExtHashMap CoroutineId α) (p : CoroutineId → α → Bool) : Bool :=
  (m.filter fun key value => !p key value).isEmpty

def abi_method_count_matches_registrations (s : State) : Bool :=
  s.abi_method_count.size == s.abi_registrations.size &&
  all_entries s.abi_method_count fun u count =>
    s.abi_registrations[u]?.any fun methods => count == (methods.length : Int) && 0 ≤ count && count ≤ 255

def completed_lifecycle_matches_abi_count (s : State) : Bool :=
  s.tx_phase == .Loading || s.curr != Coord 0 ||
  all_entries s.utxo_lifecycle fun u lifecycle =>
    s.abi_method_count[u]?.any fun count => (lifecycle == .Live) == decide (count > 0)

def consumed_utxos_have_no_methods (s : State) : Bool :=
  all_entries s.utxo_lifecycle fun u lifecycle =>
    lifecycle != .Consumed || s.enabled_methods[u]?.any (·.isEmpty)

end Starstream
