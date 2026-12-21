import Starstream

/-!
Specification cases that inspect intermediate states, change the initial memory
independently of the expected statement, or supply values outside Rust's types.
Trace-only cases live in tests/spec/.
-/
open Starstream Event CoroutineId

namespace Tests

private def succeeds (test : Option Unit) : Bool := test.isSome

private def unit := UNIT_VALUE
private def arg : StarstreamValue := [1, 2, 3, 4]
private def result : StarstreamValue := [5, 6, 7, 8]
private def entryId : EventIdentity := Vector.replicate 8 1
private def ctor : EventIdentity := Vector.replicate 8 2
private def methodId : EventIdentity := Vector.replicate 8 3
private def other : EventIdentity := Vector.replicate 8 4
private def A : EventIdentity := Vector.replicate 8 5
private def B : EventIdentity := Vector.replicate 8 6
private def E : EventIdentity := Vector.replicate 8 7
private def F : EventIdentity := Vector.replicate 8 8
private def G : EventIdentity := Vector.replicate 8 9

private def entry := BeginExecution entryId unit [0, 0, 0, 0]
private def init := replay new_tx [entry, EnterCall entryId unit no_resources]
private def construct := [NewUtxo ctor unit, EnterConstructor ctor unit]
private def payment := new_transaction [0] ∅
private def load := [SetStorage unit, PreloadMethod methodId, SetTokenStorage unit 3]
private def enterPayment := [
  BeginExecution entryId unit [1, 2, 0, 0],
  EnterCall entryId unit [⟨1, 7⟩, ⟨2, 8⟩, ⟨0, 0⟩, ⟨0, 0⟩]]
private def enterUtxo := [
  BeginExecution entryId unit [1, 0, 0, 0],
  EnterCall entryId unit [⟨1, 0⟩, ⟨0, 0⟩, ⟨0, 0⟩, ⟨0, 0⟩]]

-- Owner memory is preloaded before the input storage is read.
#guard succeeds do
  guard (payment.token_owners[Token 0]? == some (Utxo 0) && payment.input_tokens.isEmpty)
  let s ← replay payment ([SetStorage unit, PreloadMethod methodId, SetTokenStorage unit 0] ++ enterPayment)
  guard (s.resource_resolver[ResourceKey.mk ENTRY_COORDINATOR 7]? == some (Utxo 0))
  guard (s.resource_resolver[ResourceKey.mk ENTRY_COORDINATOR 8]? == some (Token 0))

-- Attachment binds the owner to a handle local to the callback.
#guard succeeds do
  let s ← replay new_tx ([
    SetTokenStorage unit 3, BeginExecution entryId unit [2, 0, 0, 0],
    EnterCall entryId unit [⟨2, 8⟩, ⟨0, 0⟩, ⟨0, 0⟩, ⟨0, 0⟩]] ++ construct ++ [
    RegisterMethod methodId, Return unit, ReceiveNewResourceHandle 7, Upcast 7 9,
    Attach 8 9, EnterAttach 42 3])
  guard (s.token_owners[Token 0]? == some (Utxo 0))
  guard (s.resource_resolver[ResourceKey.mk (Token 0) 42]? == some (Utxo 0))
  let s ← replay s [Return unit, ReceiveCallResult unit]
  guard (step s (Attach 8 9)).isNone

-- A detached input has no ledger statement.
#guard succeeds do
  let s ← replay new_tx (load ++ enterPayment)
  let [token] := s.input_tokens | none
  guard (token.owner.isNone && token.storage == unit)
  guard (transaction_statement s).isNone

-- The observed IO matches, but one preloaded owner was never loaded.
#guard succeeds do
  let s ← replay payment ([SetStorage unit, PreloadMethod methodId] ++ enterUtxo ++ [
    Return unit, GetStorage unit, ReadAbi methodId, FinalizeCoordinator, FinishTransaction])
  let expected : TransactionStatement := {
    inputs := [⟨unit, [methodId]⟩], outputs := [⟨0, unit, [methodId]⟩]
    entry := ⟨entryId, unit, [1, 0, 0, 0]⟩, input_tokens := [], output_tokens := [], signers := ∅ }
  guard (transaction_statement s == some expected)
  guard (!verify_transaction s expected)

-- Remove the owner before export to exercise the missing-key guard.
#guard succeeds do
  let s ← replay payment (load ++ enterPayment ++ [Return unit, GetStorage unit, ReadAbi methodId])
  guard (step s (GetTokenStorage 3 unit)).isSome
  guard (step { s with token_owners := ∅ } (GetTokenStorage 3 unit)).isNone

private def invoke := [CallMethod 0 methodId unit, EnterCall methodId unit no_resources]

-- ABI counts track repeated registrations through a generation reset.
#guard succeeds do
  guard (abi_method_count_matches_registrations new_tx)
  let s ← step new_tx (SetStorage unit)
  guard (abi_method_count_matches_registrations s)
  let s ← replay s [PreloadMethod methodId, PreloadMethod methodId]
  guard (abi_method_count_matches_registrations s)
  let s ← replay s (enterUtxo ++ invoke ++ [YieldBegin])
  guard (abi_method_count_matches_registrations s)
  let s ← replay s [RegisterMethod other, RegisterMethod other]
  guard (abi_method_count_matches_registrations s)

#guard succeeds do
  let s ← step new_tx (SetStorage unit)
  let s ← replay s (List.replicate 255 (PreloadMethod methodId))
  guard (s.abi_method_count[Utxo 0]? == some 255)
  guard (step s (PreloadMethod methodId)).isNone
  let s ← replay s (enterUtxo ++ invoke ++ [YieldBegin])
  guard (s.abi_method_count[Utxo 0]? == some 0)
  let s ← replay s (List.replicate 255 (RegisterMethod methodId))
  guard (s.abi_method_count[Utxo 0]? == some 255)
  guard (step s (RegisterMethod methodId)).isNone

-- Only canonical field words are valid.
#guard succeeds do
  let s ← init
  let bounds := [0, 1, FIELD_MODULUS - 2, FIELD_MODULUS - 1]
  let t ← replay s [NewUtxo ctor bounds, EnterConstructor ctor bounds, Return unit,
    ReceiveNewResourceHandle 0, Return unit]
  guard (execution_finished t)
  guard (step s (NewUtxo ctor [FIELD_MODULUS, 0, 0, 0])).isNone
  guard (step s (NewUtxo ctor [-1, 0, 0, 0])).isNone

-- The entry frame records the result, but Coord 0 never receives it.
#guard succeeds do
  let value : StarstreamValue := [1, 0, 0, 0]
  let s ← step (← init) (Return value)
  let [frame] := s.call_stack | none
  guard (frame.expected_result == value && execution_finished s)
  let _ ← replay s [FinalizeCoordinator, FinishTransaction]
  let s ← step (← init) (Return unit)
  guard (s.curr == Coord 0 && s.curr_cid_phase == .CallResultPending)
  guard (step s (ReceiveCallResult unit)).isNone

/- Coordinator calls -/

private def call (script : EventIdentity) := CallCoordinator script arg no_resources
private def enter (script : EventIdentity) := EnterCall script arg no_resources
private def received := [Return result, ReceiveCallResult result]

#guard succeeds do
  guard (new_tx.curr == Coord 0 && new_tx.next_coordinator_id == 1)
  let s ← step new_tx (BeginExecution A arg [0, 0, 0, 0])
  guard (s.curr == Coord 1 && s.curr_cid_phase == .CallEnterPending)
  let s ← replay s [enter A, Return unit]
  guard (execution_finished s)
  let _ ← replay s [FinalizeCoordinator, FinishTransaction]
  pure ()

-- Nested and repeated calls to the same script each allocate a fresh instance.
#guard succeeds do
  let s ← replay (← init) [call A, enter A]
  guard (s.curr == Coord 2)
  let s ← replay s [call A, enter A]
  guard (s.curr == Coord 3)
  let s ← replay s received
  guard (s.curr == Coord 2)
  let s ← replay s (received ++ [call A, enter A])
  guard (s.curr == Coord 4)
  let s ← replay s (received ++ [Return unit])
  guard (execution_finished s)
  let s ← replay s (List.replicate 4 FinalizeCoordinator ++ [FinishTransaction])
  guard (transaction_complete s)

private def root := do
  replay (← init) [PushEffectHandlerFrame 1, AddEffectHandler E]

#guard succeeds do
  let s ← replay (← root) [call A, enter A, RaiseEffect E arg, EnterEffectHandler 1 E arg]
  guard (s.curr == Coord 1)
  let s ← replay s ([call B, enter B] ++ received)
  guard (s.curr_cid_phase == .EffectHandlerExecuting)
  let s ← replay s [ExitEffectHandler result, ResumeEffect result]
  guard (s.curr == Coord 2)
  let s ← replay s received
  guard (s.effect_local_depth == 1 && s.effect_head == some 0)
  guard (execution_finished (← replay s [PopEffectHandlerFrame, Return unit]))

-- The handler records entry and exit. The raiser records the resume.
#guard succeeds do
  let s ← root
  let events := [call A, enter A, RaiseEffect E arg, EnterEffectHandler 1 E arg,
    ExitEffectHandler result, ResumeEffect result]
  let [CallCoordinator .., EnterEffectHandler .., ExitEffectHandler ..] ←
    owned_events s events (Coord 1) | none
  let [EnterCall .., RaiseEffect .., ResumeEffect ..] ← owned_events s events (Coord 2) | none
  let [] ← owned_events s events (Coord 3) | none
  guard (owned_events s [call A, Return unit] (Coord 3)).isNone

/- Effect scopes -/

private def raiseE := RaiseEffect E unit
private def raiseF := RaiseEffect F unit
private def handler (id : Int) := EnterEffectHandler id E unit
private def resume := [ExitEffectHandler unit, ResumeEffect unit]
private def two := do
  replay (← root) [PushEffectHandlerFrame 2, AddEffectHandler E]
private def child := do
  replay (← root) (construct ++ [PushEffectHandlerFrame 2, AddEffectHandler F])
private def handlingChild := do
  replay (← child) [raiseE, SkipEffectHandler, handler 1]
private def sameOwner := do
  replay (← two) [raiseE, handler 2]

private def depth (s : State) (n : Nat) : Bool :=
  (effect_stack s).any fun stack => stack.length == n

private def localScope (s : State) (head : Option Int) (count : Int) : Bool :=
  s.effect_head == head && s.effect_local_depth == count

#guard succeeds do
  let s ← replay (← root) [RaiseEffect E arg, EnterEffectHandler 1 E arg]
  guard (depth s 0)
  let s ← replay s [ExitEffectHandler result, ResumeEffect result]
  guard (depth s 1)
  guard (execution_finished (← replay s [PopEffectHandlerFrame, Return unit]))

-- Duplicate registration is idempotent. Search skips the empty inner scope.
#guard succeeds do
  let s ← replay (← root) [AddEffectHandler E, PushEffectHandlerFrame 2, PopEffectHandlerFrame]
  guard (localScope s (some 0) 1 && s.effect_arena.length == 2)
  let args := [FIELD_MODULUS - 1, 1, 0, FIELD_MODULUS - 2]
  let s ← replay s [PushEffectHandlerFrame 3, RaiseEffect E args, SkipEffectHandler]
  guard (localScope s (some 0) 2)
  let s ← step s (EnterEffectHandler 1 E args)
  guard (localScope s none 0)

-- Exiting a handler cannot dispatch again to the outer scope.
#guard succeeds do
  let s ← step (← sameOwner) (ExitEffectHandler unit)
  guard (s.curr_cid_phase == .EffectResumePending && s.effect_head == some 1)
  guard (step s (handler 1)).isNone

-- Recursion repeats the compiled frame ID. Only the dynamic scope chain changes.
#guard succeeds do
  let s ← replay (← root) [PushEffectHandlerFrame 1, AddEffectHandler E, raiseE, handler 1]
  guard (depth s 1)
  let s ← replay s [raiseE, handler 1]
  guard (depth s 0)
  let s ← replay s resume
  guard (s.curr_cid_phase == .EffectHandlerExecuting && depth s 1)
  let s ← replay s resume
  guard (s.curr_cid_phase == .Executing && depth s 2)

-- The handler owns a nested try even while the child is on top of the instance stack.
#guard succeeds do
  let s ← handlingChild
  guard (s.curr == Coord 1 && s.instance_stack.getLast? == some (Utxo 0))
  let s ← replay s [PushEffectHandlerFrame 3, AddEffectHandler F]
  let scope ← (← effect_stack s).getLast?
  guard (scope.owner == Coord 1)
  let s ← replay s [raiseF, EnterEffectHandler 3 F unit]
  guard (s.curr == Coord 1)
  let s ← replay s (resume ++ [PopEffectHandlerFrame] ++ resume)
  guard (s.curr == Utxo 0 && depth s 2)
  let s ← replay s [raiseF, EnterEffectHandler 2 F unit]
  guard (s.curr == Utxo 0)

-- A constructor called from a handler inherits the handler's visible chain.
#guard succeeds do
  let s ← replay (← handlingChild) ([PushEffectHandlerFrame 3, AddEffectHandler F] ++
    construct ++ [raiseF, EnterEffectHandler 3 F unit])
  guard (s.curr == Coord 1)
  let s ← replay s resume
  guard (s.curr == Utxo 1)
  let s ← replay s [Return unit, ReceiveNewResourceHandle 1]
  guard (s.curr == Coord 1 && s.curr_cid_phase == .EffectHandlerExecuting)
  let s ← replay s ([PopEffectHandlerFrame] ++ resume)
  guard (s.curr == Utxo 0)

#guard succeeds do
  let s ← init
  guard (step s (PushEffectHandlerFrame (-1))).isNone
  guard (step s (PushEffectHandlerFrame (2^32))).isNone

#guard succeeds do
  let s ← step (← root) (AddEffectHandler E)
  let scope ← (← effect_stack s).getLast?
  guard (scope.effects == {E})
  let s ← step s (PushEffectHandlerFrame 2)
  guard (localScope s (some 1) 2)
  let s ← step s PopEffectHandlerFrame
  guard (localScope s (some 0) 1)
  let s ← step s PopEffectHandlerFrame
  guard (step s PopEffectHandlerFrame).isNone

-- Popped nodes keep their IDs in the arena and leave the visible chain.
#guard succeeds do
  let s ← replay (← root) [PopEffectHandlerFrame, PushEffectHandlerFrame 2]
  guard (s.effect_head == some 1 && (← s.effect_arena[1]?).parent.isNone)
  guard ((← s.effect_arena[0]?).effects == {E})
  let s ← replay s [raiseE, SkipEffectHandler]
  guard (step s (handler 1)).isNone

-- Same owner, different invocation. Inherited nodes cannot be popped.
#guard succeeds do
  let s ← sameOwner
  guard (localScope s (some 0) 0)
  guard (step s PopEffectHandlerFrame).isNone
  let s ← replay s [PushEffectHandlerFrame 3, AddEffectHandler F]
  guard (s.effect_head == some 2 && (← s.effect_arena[2]?).parent == some 0)
  guard ((← s.effect_arena[1]?).effects == {E})
  let s ← replay s ([PopEffectHandlerFrame] ++ resume)
  guard (localScope s (some 1) 2)
  let s ← step s (AddEffectHandler G)
  guard ((← s.effect_arena[1]?).effects == {E, G})

#guard succeeds do
  let s ← replay (← root) construct
  guard (s.effect_local_depth == 0)
  let s ← replay s [PushEffectHandlerFrame 2, PopEffectHandlerFrame, Return unit,
    ReceiveNewResourceHandle 0]
  guard (localScope s (some 0) 1)
  let _ ← replay s [AddEffectHandler F, PopEffectHandlerFrame]
  pure ()

private def methodInvocation := do
  replay (← root) (construct ++ [RegisterMethod methodId, Return unit, ReceiveNewResourceHandle 0] ++ invoke)

-- A handler cannot reenter the suspended method. Receive makes it callable again.
#guard succeeds do
  let s ← methodInvocation
  guard (s.effect_local_depth == 0)
  let s ← replay s [raiseE, handler 1]
  guard (step s (CallMethod 0 methodId unit)).isNone
  let s ← replay s (resume ++ [Return unit, ReceiveCallResult unit])
  guard (step s (CallMethod 0 methodId unit)).isSome

-- Methods must balance their own scopes before yielding.
#guard succeeds do
  let s ← methodInvocation
  guard (step s (AddEffectHandler F)).isNone
  let s ← step s (PushEffectHandlerFrame 2)
  guard (step s YieldBegin).isNone
  let s ← replay s [PopEffectHandlerFrame, YieldBegin, Return unit, ReceiveCallResult unit]
  guard (localScope s (some 0) 1)
  guard (step s PopEffectHandlerFrame).isSome

-- Search moves the head while preserving the raiser's restoration context.
#guard succeeds do
  let s ← step (← child) raiseE
  guard (localScope s (some 1) 1)
  let s ← step s SkipEffectHandler
  guard (s.effect_head == some 0 && s.curr == Utxo 0)
  let frame ← s.call_stack.getLast?
  guard (frame.saved_effect_head == some 1 && frame.saved_effect_depth == 1)
  let s ← step s (handler 1)
  guard (s.curr == Coord 1 && localScope s none 0)
  let s ← step s (ExitEffectHandler unit)
  guard (s.curr == Coord 1 && s.curr_cid_phase == .EffectResumePending)
  guard (localScope s (some 1) 1 && mutable_effect_scopes_belong_to_current s)
  let s ← step s (ResumeEffect unit)
  guard (s.curr == Utxo 0 && s.curr_cid_phase == .ConstructorExecuting)
  guard (mutable_effect_scopes_belong_to_current s)
  guard ((← step s PopEffectHandlerFrame).effect_head == some 0)

#guard succeeds do
  let s ← replay (← sameOwner) ([PushEffectHandlerFrame 3, AddEffectHandler F,
    raiseF, EnterEffectHandler 3 F unit] ++ resume)
  guard (localScope s (some 2) 1)
  let s ← replay s [PopEffectHandlerFrame, ExitEffectHandler unit]
  guard (localScope s (some 1) 2)
  guard (localScope (← step s (ResumeEffect unit)) (some 1) 2)

end Tests
