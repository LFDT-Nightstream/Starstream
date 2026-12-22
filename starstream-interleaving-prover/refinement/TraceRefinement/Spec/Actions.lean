import TraceRefinement.Spec.Lookup

open Starstream

namespace TraceRefinement

def constructorEvent (minting : Bool) (ctor : EventIdentity) (args : List Int) : Event :=
  if minting then .Mint ctor args else .NewUtxo ctor args

/-- Start a fresh registration set for the current UTXO. -/
def afterYieldBegin (s : SpecState) : SpecState :=
  { s with
      curr_cid_phase := .Registering
      abi_method_count := Std.ExtHashMap.insert s.abi_method_count s.curr 0
      abi_registrations := Std.ExtHashMap.insert s.abi_registrations s.curr []
      enabled_methods := Std.ExtHashMap.insert s.enabled_methods s.curr ((∅ : Std.ExtHashSet _)) }

/-- The ABI preserves order and duplicates, while method dispatch uses a set. -/
def afterRegisterMethod (s : SpecState) (method : EventIdentity) : SpecState :=
  { s with
      curr_cid_phase := .Registering
      abi_method_count := Table.setBy s.abi_method_count s.curr (· + 1)
      abi_registrations := Table.setBy s.abi_registrations s.curr (· ++ [method])
      enabled_methods := Table.setBy s.enabled_methods s.curr
        (fun prev => Std.ExtHashSet.insert prev method) }

/-- Loading extends the last input's ABI without changing the coroutine phase. -/
def afterPreloadMethod (s : SpecState) (method : EventIdentity) : SpecState :=
  let i := s.next_utxo_id - 1
  { s with
      abi_method_count := Table.setBy s.abi_method_count (.Utxo i) (· + 1)
      abi_registrations := Table.setBy s.abi_registrations (.Utxo i) (· ++ [method])
      tx_inputs := Slots.replaceAt s.tx_inputs i
        { Slots.last s.tx_inputs with methods := (Slots.last s.tx_inputs).methods ++ [method] }
      enabled_methods := Table.setBy s.enabled_methods (.Utxo i)
        (fun prev => Std.ExtHashSet.insert prev method) }

def afterPush (s : SpecState) (id : Int) : SpecState :=
  { s with
      effect_arena := s.effect_arena ++ [{
        parent := s.effect_head, owner := s.curr, frame_id := id, effects := (∅ : Std.ExtHashSet _) }]
      effect_head := some (Slots.length s.effect_arena)
      effect_local_depth := s.effect_local_depth + 1 }

def afterAdd (s : SpecState) (i : Int) (effect : EventIdentity) : SpecState :=
  let scope := Slots.nth s.effect_arena i
  { s with
    effect_arena := Slots.replaceAt s.effect_arena i
      { scope with effects := Std.ExtHashSet.insert scope.effects effect } }

def afterPopScope (s : SpecState) (i : Int) : SpecState :=
  { s with
      effect_head := (Slots.nth s.effect_arena i).parent
      effect_local_depth := s.effect_local_depth - 1 }

def afterRaise (s : SpecState) (effect : EventIdentity) (args : List Int) : SpecState :=
  { s with
      call_stack := s.call_stack ++ [{
        kind := .EffectCall, caller := s.curr,
        expected_arguments := args, expected_result := UNIT_VALUE, expected_identity := some effect,
        saved_phase := s.curr_cid_phase, saved_effect_head := s.effect_head,
        saved_effect_depth := s.effect_local_depth }]
      curr_cid_phase := .EffectHandlerPending }

def constructorTarget (s : SpecState) (minting : Bool) : CoroutineId :=
  if minting then .Token s.next_token_id else .Utxo s.next_utxo_id

/-- Both forms of `call_constructor` allocate an instance and push a constructor frame.
Only a UTXO gets lifecycle and method-registration entries. -/
def afterConstructor (s : SpecState) (minting : Bool) (ctor : EventIdentity) (args : List Int) : SpecState :=
  let target := constructorTarget s minting
  { s with
      next_token_id := if minting then s.next_token_id + 1 else s.next_token_id
      next_utxo_id := if minting then s.next_utxo_id else s.next_utxo_id + 1
      utxo_lifecycle := if minting then s.utxo_lifecycle else Std.ExtHashMap.insert s.utxo_lifecycle target .Live
      enabled_methods := if minting then s.enabled_methods else Std.ExtHashMap.insert s.enabled_methods target ((∅ : Std.ExtHashSet _))
      abi_method_count := if minting then s.abi_method_count else Std.ExtHashMap.insert s.abi_method_count target 0
      abi_registrations := if minting then s.abi_registrations else Std.ExtHashMap.insert s.abi_registrations target []
      curr := target
      effect_local_depth := 0
      instance_stack := s.instance_stack ++ [target]
      call_stack := s.call_stack ++ [{
        kind := .ConstructorCall, caller := s.curr,
        expected_arguments := args, expected_result := UNIT_VALUE, expected_identity := some ctor,
        saved_phase := s.curr_cid_phase, saved_effect_head := s.effect_head,
        saved_effect_depth := s.effect_local_depth }]
      curr_cid_phase := .CtorEnterPending }

/-- The UTXO enters the constructor named by the caller. Only the phase changes. -/
def afterEnterConstructor (s : SpecState) (_ctor : EventIdentity) (_args : List Int) : SpecState :=
  { s with curr_cid_phase := .ConstructorExecuting }

/-- Mint entry records the type ID of the new token. -/
def afterEnterMint (s : SpecState) (_ctor : EventIdentity) (_args : List Int) (tokenTypeId : Int) : SpecState :=
  { s with
      curr_cid_phase := .ConstructorExecuting
      token_type_ids := Std.ExtHashMap.insert s.token_type_ids s.curr tokenTypeId }

def afterSkip (s : SpecState) (i : Int) : SpecState :=
  { s with
      effect_head := (Slots.nth s.effect_arena i).parent }

def afterEnter (s : SpecState) (i _id : Int) (_effect : EventIdentity) (_args : List Int) : SpecState :=
  let scope := Slots.nth s.effect_arena i
  { s with
      curr := scope.owner, effect_head := scope.parent, effect_local_depth := 0, curr_cid_phase := .EffectHandlerExecuting }

def afterExit (s : SpecState) (result : List Int) : SpecState :=
  let frame := Slots.last s.call_stack
  { s with
      call_stack := Slots.replaceAt s.call_stack (Slots.length s.call_stack - 1)
        { frame with expected_result := result }
      effect_head := frame.saved_effect_head
      effect_local_depth := frame.saved_effect_depth
      curr_cid_phase := .EffectResumePending }

def afterResume (s : SpecState) (_result : List Int) : SpecState :=
  let frame := Slots.last s.call_stack
  { s with
      call_stack := Slots.pop s.call_stack
      curr := frame.caller
      curr_cid_phase := frame.saved_phase }

/-- Both receive actions pop the instance and the call frame and restore the saved phase. -/
def afterReceiving (s : SpecState) (curr : CoroutineId)
    (resolver : Std.ExtHashMap ResourceKey CoroutineId) : SpecState :=
  { s with
      instance_stack := Slots.pop s.instance_stack
      call_stack := Slots.pop s.call_stack
      curr := curr, resource_resolver := resolver
      curr_cid_phase := (Slots.last s.call_stack).saved_phase }

def afterReceive (s : SpecState) (_result : List Int) : SpecState :=
  afterReceiving s (Slots.last s.call_stack).caller s.resource_resolver

def handleKey (s : SpecState) (handle : Int) : ResourceKey :=
  { holder := s.curr, handle := handle }

def resolved (s : SpecState) (handle : Int) : CoroutineId :=
  Table.get s.resource_resolver (handleKey s handle)

/-- Claim the token for the destination UTXO and call its attachment callback. -/
def afterAttach (s : SpecState) (token destination : Int) : SpecState :=
  let target := resolved s token
  { s with
      token_owners := Std.ExtHashMap.insert s.token_owners target (resolved s destination)
      curr := target
      curr_cid_phase := .CallEnterPending
      effect_local_depth := 0
      instance_stack := s.instance_stack ++ [target]
      call_stack := s.call_stack ++ [{
        kind := .ProgramCall, caller := s.curr,
        expected_arguments := UNIT_VALUE, expected_result := UNIT_VALUE,
        expected_identity := none, saved_phase := s.curr_cid_phase,
        saved_effect_head := s.effect_head, saved_effect_depth := s.effect_local_depth }] }

/-- The token starts its callback with a local handle for the destination UTXO. -/
def afterEnterAttach (s : SpecState) (destination _tokenType : Int) : SpecState :=
  { s with
      curr_cid_phase := .Executing
      resource_resolver := Std.ExtHashMap.insert s.resource_resolver (handleKey s destination)
        (Table.get s.token_owners s.curr) }

/-- Bind the result handle to the source’s instance and keep the original binding. -/
def afterUpcast (s : SpecState) (source result : Int) : SpecState :=
  { s with
      resource_resolver := Std.ExtHashMap.insert s.resource_resolver (handleKey s result)
        (Table.get s.resource_resolver (handleKey s source)) }

def afterReceiveHandle (s : SpecState) (handle : Int) : SpecState :=
  afterReceiving s s.curr
    (Std.ExtHashMap.insert s.resource_resolver (handleKey s handle) (Slots.last s.instance_stack))

def afterReturn (s : SpecState) (result : List Int) : SpecState :=
  let frame := Slots.last s.call_stack
  { s with
      curr := frame.caller
      effect_local_depth := frame.saved_effect_depth
      call_stack := Slots.replaceAt s.call_stack (Slots.length s.call_stack - 1)
        { frame with expected_result := result }
      utxo_lifecycle :=
        if is_utxo s.curr = true then
          Std.ExtHashMap.insert s.utxo_lifecycle s.curr
            (if Table.get s.enabled_methods s.curr = (∅ : Std.ExtHashSet _) then .Consumed else .Live)
        else s.utxo_lifecycle
      curr_cid_phase := if frame.kind = .ConstructorCall then .NewResourceHandlePending else .CallResultPending }

end TraceRefinement
