import TraceRefinement.Proof.TransactionIds
import TraceRefinement.Proof.Walk
import TraceRefinement.Proof.BranchEvent
import TraceRefinement.Proof.Initial

/-! Track the Quint transaction fields as each row emits an IO record or leaves
the accumulated records unchanged. -/

open Veil StarstreamCircuit lean_bridge IoRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (column word)
open PGLApplication (F)
open SignerBridge (Preloaded)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

structure QuintIo where
  inputs : List InputUtxo
  inputTokens : List (List Int)
  entry : Option EntryCall
  outputs : List OutputUtxo
  outputTokens : List OutputToken
  cursor : Int
  finished : Bool

def emptyQuintIo : QuintIo where
  inputs := []
  inputTokens := []
  entry := none
  outputs := []
  outputTokens := []
  cursor := 0
  finished := false

def quintIoOf (s : SpecState) : QuintIo where
  inputs := s.state.tx_inputs
  inputTokens := s.state.input_tokens.map (·.storage)
  entry := s.state.tx_entry
  outputs := s.state.tx_outputs
  outputTokens := s.state.output_tokens
  cursor := s.state.output_cursor
  finished := s.state.tx_phase == .Finished

def decodeRecordIdentity (m : Fin 8 → F) : String :=
  Operands.decodeIdentity fun i => if h : i < 8 then (m ⟨i, h⟩).val else 0

def decodeEntryIds (ids : Fin 4 → F) : List Int :=
  (List.range 4).map fun i => if h : i < 4 then ((ids ⟨i, h⟩).val : Int) else 0

def stepQuintIo (q : QuintIo) : IoRecord → QuintIo
  | .input cid s =>
    if cid.val % 4 == 1 then
      { q with inputs := q.inputs ++ [{ storage := decodeValue s, methods := [] }] }
    else
      { q with inputTokens := q.inputTokens ++ [decodeValue s] }
  | .inputMethod m =>
    { q with inputs := (q.inputs.modify (q.inputs.length - 1)
        fun last => { last with methods := last.methods ++ [decodeRecordIdentity m] }) }
  | .entry m a ids =>
    { q with entry := some {
        script := decodeRecordIdentity m
        arguments := decodeValue a
        resource_ids := decodeEntryIds ids } }
  | .output cid s _ =>
    { q with
        outputs := q.outputs ++ [{ utxo := ((cid.val / 4 : Nat) : Int), storage := decodeValue s, methods := [] }]
        cursor := q.cursor + 1 }
  | .outputMethod m =>
    { q with outputs := (q.outputs.modify (q.outputs.length - 1)
        fun last => { last with methods := last.methods ++ [decodeRecordIdentity m] }) }
  | .consumed _ _ =>
    { q with cursor := q.cursor + 1 }
  | .outputToken cid owner s _ =>
    { q with
        outputTokens := q.outputTokens ++ [{
          token := ((cid.val / 4 : Nat) : Int)
          owner := ((owner.val / 4 : Nat) : Int)
          storage := decodeValue s }]
        cursor := q.cursor + 1 }
  | .coordinator _ _ => q
  | .finish => { q with finished := true }

structure IoTracked (owners : List UInt32) (signers : List UInt64)
    (s : SpecState) (rs : List IoRecord) : Prop where
  io : quintIoOf s = rs.foldl stepQuintIo emptyQuintIo
  preloaded : s.state.preloaded_tokens = (owners.length : Int)
  signersEq : s.state.tx_signers = SignerBridge.signerSet signers
  loadingOwners : s.state.tx_phase = .Loading →
    s.state.token_owners = (initialTransaction owners signers).state.token_owners ∧
    (s.state.input_tokens.length : Int) = s.state.next_token_id
  tokenOwners : ∀ k (hk : k < s.state.input_tokens.length),
    (s.state.input_tokens[k]'hk).owner =
      if h : k < owners.length then some ((owners[k]'h).toNat : Int) else none
  utxoOutBound : ∀ cid st r, IoRecord.output cid st r ∈ rs → ((cid.val / 4 : Nat) : Int) < s.state.next_utxo_id
  utxoConsBound : ∀ cid r, IoRecord.consumed cid r ∈ rs → ((cid.val / 4 : Nat) : Int) < s.state.next_utxo_id
  tokenOutBound : ∀ cid ow st r, IoRecord.outputToken cid ow st r ∈ rs →
    ((cid.val / 4 : Nat) : Int) < s.state.next_token_id
  finishedScan : s.state.tx_phase = .Finished →
    s.state.output_cursor = s.state.next_utxo_id + s.state.next_token_id

theorem initialTracked (owners : List UInt32) (signers : List UInt64) :
    IoTracked owners signers (initialTransaction owners signers) [] where
  io := rfl
  preloaded := by simp [initialTransaction, «starstream::new_transaction», Quint.List.length]
  signersEq := rfl
  loadingOwners := fun _ => ⟨rfl, rfl⟩
  tokenOwners := fun _ hk => by simp [initialTransaction, «starstream::new_transaction», «starstream::new_tx»] at hk
  utxoOutBound := fun _ _ _ h => by cases h
  utxoConsBound := fun _ _ h => by cases h
  tokenOutBound := fun _ _ _ _ h => by cases h
  finishedScan := fun h => by cases h

private def isBoundaryEvent : lean_bridge.Event → Bool
  | .SetStorageEvent _ | .SetTokenStorageEvent _ | .PreloadMethodEvent _
  | .BeginExecutionEvent _ | .GetStorageEvent _ | .GetTokenStorageEvent _
  | .ReadAbiEvent _ | .SkipConsumedEvent | .FinalizeCoordinatorEvent
  | .FinishTransactionEvent | .TransactionCompleteEvent | .ExecutionCompleteEvent => true
  | _ => false

scoped macro "reduceFields" : tactic =>
  `(tactic| dsimp +instances only [FieldRepresentation.get, FieldRepresentation.setSingle, getFrom,
    setIn, id, CanonicalField.set, IteratedArrow.curry, IteratedArrow.uncurry,
    FieldUpdatePat.match, IteratedProd.patCmp, Option.elim, ↓reduceIte])

local macro "reduceStep" : tactic =>
  `(tactic| dsimp +instances only [FieldRepresentation.get, FieldRepresentation.setSingle, getFrom,
    setIn, id, CanonicalField.set, IteratedArrow.curry, IteratedArrow.uncurry,
    FieldUpdatePat.match, IteratedProd.patCmp, Option.elim, ↓reduceIte] at * <;>
    simp only [↓reduceIte])

local macro "stepMono" : tactic =>
  `(tactic| first
    | exact Int.le_refl _
    | exact Int.le_add_of_nonneg_right (by decide)
    | (split <;> first | exact Int.le_refl _ | exact Int.le_add_of_nonneg_right (by decide)))

local macro "nonBoundaryArm" h:ident t:ident nb:ident takes:ident : tactic =>
  `(tactic| first
    | exact absurd trivial $h
    | (exfalso; cases hev : ($t : SpecState).last_event <;>
        simp only [hev, Takes, isBoundaryEvent] at $takes $nb <;> contradiction)
    | (obtain ⟨x, _, _, rest⟩ := $h
       repeat (replace rest := And.right rest)
       rw [← rest]
       reduceFields
       first
       | (refine ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, ?_, ?_⟩ <;> stepMono)
       | (split <;> (refine ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, ?_, ?_⟩ <;> stepMono))))

private theorem nonBoundaryBridgeStep {events : EventSet} {s t : SpecState} {branch : Label events}
    (h : BridgeStep events s branch t) (nb : isBoundaryEvent t.last_event = false) :
    t.state.tx_phase = s.state.tx_phase ∧
    t.state.preloaded_tokens = s.state.preloaded_tokens ∧
    t.state.tx_signers = s.state.tx_signers ∧
    t.state.tx_inputs = s.state.tx_inputs ∧
    t.state.input_tokens = s.state.input_tokens ∧
    t.state.tx_entry = s.state.tx_entry ∧
    t.state.tx_outputs = s.state.tx_outputs ∧
    t.state.output_tokens = s.state.output_tokens ∧
    t.state.output_cursor = s.state.output_cursor ∧
    s.state.next_utxo_id ≤ t.state.next_utxo_id ∧
    s.state.next_token_id ≤ t.state.next_token_id := by
  have takes : Takes branch t.last_event := (branchRecordsEvent h).2
  cases branch
  case take =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take.ext.derived_eq, take.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_assert_signed_by =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_assert_signed_by.ext.derived_eq, take_assert_signed_by.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_pop_effect_handler_frame_2 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_pop_effect_handler_frame_2.ext.derived_eq, take_pop_effect_handler_frame_2.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_pop_effect_handler_frame_3 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_pop_effect_handler_frame_3.ext.derived_eq, take_pop_effect_handler_frame_3.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_push_effect_handler_frame =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_push_effect_handler_frame.ext.derived_eq, take_push_effect_handler_frame.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_add_effect_handler_5 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_add_effect_handler_5.ext.derived_eq, take_add_effect_handler_5.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_add_effect_handler_6 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_add_effect_handler_6.ext.derived_eq, take_add_effect_handler_6.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_raise_effect =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_raise_effect.ext.derived_eq, take_raise_effect.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_skip_effect_handler_8 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_8.ext.derived_eq, take_skip_effect_handler_8.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_skip_effect_handler_9 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_9.ext.derived_eq, take_skip_effect_handler_9.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_skip_effect_handler_10 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_10.ext.derived_eq, take_skip_effect_handler_10.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_enter_effect_handler_11 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_effect_handler_11.ext.derived_eq, take_enter_effect_handler_11.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_enter_effect_handler_12 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_effect_handler_12.ext.derived_eq, take_enter_effect_handler_12.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_exit_effect_handler =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_exit_effect_handler.ext.derived_eq, take_exit_effect_handler.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_resume_effect =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_resume_effect.ext.derived_eq, take_resume_effect.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_receive_call_result =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_receive_call_result.ext.derived_eq, take_receive_call_result.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_return_ =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_return_.ext.derived_eq, take_return_.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_set_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_set_storage.ext.derived_eq, take_set_storage.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_set_token_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_set_token_storage.ext.derived_eq, take_set_token_storage.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_preload_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_preload_method.ext.derived_eq, take_preload_method.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_begin_execution_resources =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_begin_execution_resources.ext.derived_eq, take_begin_execution_resources.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_call_coordinator_resources =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_coordinator_resources.ext.derived_eq, take_call_coordinator_resources.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_call_constructor =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_constructor.ext.derived_eq, take_call_constructor.ext.tr] at h
    obtain ⟨x, _, kind, rest⟩ := h
    repeat (replace rest := And.right rest)
    rw [← rest]
    reduceFields
    cases x with
    | CallConstructorEvent v =>
      cases v.minting <;> simp only [Bool.false_eq_true, ↓reduceIte] <;>
        (refine ⟨trivial, trivial, trivial, trivial, trivial, trivial, trivial, trivial, trivial, ?_, ?_⟩ <;> stepMono)
    | _ => cases kind
  case take_enter_mint_23 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_mint_23.ext.derived_eq, take_enter_mint_23.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_enter_mint_24 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_mint_24.ext.derived_eq, take_enter_mint_24.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_enter_constructor =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_constructor.ext.derived_eq, take_enter_constructor.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_yield_begin =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_yield_begin.ext.derived_eq, take_yield_begin.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_register_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_register_method.ext.derived_eq, take_register_method.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_receive_new_resource_handle =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_receive_new_resource_handle.ext.derived_eq, take_receive_new_resource_handle.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_call_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_method.ext.derived_eq, take_call_method.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_has_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_has_method.ext.derived_eq, take_has_method.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_upcast =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_upcast.ext.derived_eq, take_upcast.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_attach_32 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_attach_32.ext.derived_eq, take_attach_32.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_attach_33 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_attach_33.ext.derived_eq, take_attach_33.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_enter_attach_34 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_attach_34.ext.derived_eq, take_enter_attach_34.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_enter_attach_35 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_attach_35.ext.derived_eq, take_enter_attach_35.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_enter_call_resources =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_call_resources.ext.derived_eq, take_enter_call_resources.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_get_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_get_storage.ext.derived_eq, take_get_storage.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_get_token_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_get_token_storage.ext.derived_eq, take_get_token_storage.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_read_abi =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_read_abi.ext.derived_eq, take_read_abi.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_skip_consumed =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_consumed.ext.derived_eq, take_skip_consumed.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_finalize_coordinator =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_finalize_coordinator.ext.derived_eq, take_finalize_coordinator.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_finish_transaction =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_finish_transaction.ext.derived_eq, take_finish_transaction.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_transaction_complete =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_transaction_complete.ext.derived_eq, take_transaction_complete.ext.tr] at h
    nonBoundaryArm h t nb takes
  case take_execution_complete =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_execution_complete.ext.derived_eq, take_execution_complete.ext.tr] at h
    nonBoundaryArm h t nb takes

private theorem decodeValue_argFields (w : circuit.Assignment) :
    decodeValue (IoRows.argFields w) = Operands.arguments w := by
  unfold decodeValue Operands.arguments IoRows.argFields word
  apply List.map_congr_left
  intro i hi
  have lt : i < 4 := List.mem_range.mp hi
  simp [lt]

private theorem decodeValue_resultFields (w : circuit.Assignment) :
    decodeValue (IoRows.resultFields w) = Operands.result w := by
  unfold decodeValue Operands.result IoRows.resultFields word
  apply List.map_congr_left
  intro i hi
  have lt : i < 4 := List.mem_range.mp hi
  simp [lt]

private theorem decodeRecordIdentity_methodFields (w : circuit.Assignment) :
    decodeRecordIdentity (IoRows.methodFields w) = Operands.eventIdentity w := by
  unfold decodeRecordIdentity Operands.eventIdentity IoRows.methodFields
  apply Operands.decodeIdentity_congr
  intro i
  simp [i.isLt]

private theorem decodeEntryIds_entryFields (w : circuit.Assignment) :
    decodeEntryIds (IoRows.entryFields w) = entryResourceIds w := by
  unfold decodeEntryIds entryResourceIds entryResourceId IoRows.entryFields word ResourceRows.resourceSlots
  apply List.map_congr_left
  intro i hi
  have lt : i < 4 := List.mem_range.mp hi
  simp [lt]

private theorem initialOwnerLookup (owners : List UInt32) (signers : List UInt64) (k : Nat) :
    (if Quint.Set.mem (.Token (k : Int))
        (Quint.Map.keys (initialTransaction owners signers).state.token_owners) then
      some («starstream::coroutine_local_id»
        (Quint.Map.get (initialTransaction owners signers).state.token_owners (.Token (k : Int))))
    else none) =
      if h : k < owners.length then some ((owners[k]'h).toNat : Int) else none := by
  have tok := Proof.initialRepresented [] signers owners (by decide) List.nodup_nil
  have cell : initialMemory [] signers owners ResourceMemory.tokenOwners [4 * (k : Int) + 2] =
      some (if h : k < owners.length then coroutineCode (.Utxo ((owners[k]'h).toNat : Int)) else 0) := by
    have h1 : ResourceMemory.tokenOwners ≠ SignerROM.presentROM.memoryId := by decide
    have h2 : ResourceMemory.tokenOwners ≠ SignerROM.keyROM.memoryId := by decide
    have h3 : ResourceMemory.tokenOwners ≠ MethodMemory.table := by decide
    have nonneg : 0 ≤ 4 * (k : Int) + 2 := by omega
    have mod2 : (4 * (k : Int) + 2) % 4 = 2 := by omega
    have divEq : ((4 * (k : Int) + 2) / 4).toNat = k := by omega
    unfold initialMemory SignerBridge.withSignerROM withMethodROM withTokenOwners
    simp only [h1, h2, h3, ↓reduceIte, nonneg, mod2, and_self, divEq]
    by_cases hk : k < owners.length
    · rw [List.getElem?_eq_getElem hk]
      simp [hk, coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Utxo]
    · rw [List.getElem?_eq_none (Nat.le_of_not_lt hk)]
      simp [hk]
  obtain ⟨memIff, getEq⟩ := tok.tokens.owners (k : Int) _ cell
  by_cases hk : k < owners.length
  · simp only [hk, ↓reduceDIte] at cell memIff getEq ⊢
    have nz : coroutineCode (.Utxo ((owners[k]'hk).toNat : Int)) ≠ 0 := by
      simp only [coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Utxo]; omega
    have mem : CoroutineId.Token (k : Int) ∈ (initialTransaction owners signers).state.token_owners :=
      memIff.mpr nz
    have inKeys : Quint.Set.mem (.Token (k : Int))
        (Quint.Map.keys (initialTransaction owners signers).state.token_owners) = true :=
      decide_eq_true ((Quint.Map.mem_keys _ _).mpr mem)
    have ownerVal : Quint.Map.get (initialTransaction owners signers).state.token_owners (.Token (k : Int)) =
        .Utxo ((owners[k]'hk).toNat : Int) :=
      coroutineCode_injective (getEq mem).symm
    rw [ite_eq_left inKeys]
    simp [ownerVal, «starstream::coroutine_local_id»]
  · simp only [hk, ↓reduceDIte] at cell memIff ⊢
    have notMem : CoroutineId.Token (k : Int) ∉ (initialTransaction owners signers).state.token_owners :=
      fun m => memIff.mp m rfl
    have notInKeys : Quint.Set.mem (.Token (k : Int))
        (Quint.Map.keys (initialTransaction owners signers).state.token_owners) ≠ true := by
      intro h
      exact notMem ((Quint.Map.mem_keys _ _).mp (of_decide_eq_true h))
    exact ite_eq_right notInKeys

private theorem stepTracked {events : EventSet} {owners : List UInt32} {signers : List UInt64}
    {w : circuit.Assignment} {m f : MemoryState} {s s₁ : SpecState} {rs : List IoRecord}
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s)
    (tracked : IoTracked owners signers s rs)
    (steps : Steps (MatchingStep events) s (eventRows [w]) s₁) :
    IoTracked owners signers s₁ (rs ++ [w].filterMap rowIoRecord) := by
  have covered : ∀ c ∈ ExecutionRows.selectors, c = ExecutionRows.paddingSelector ∨
      c ∈ ExecutionRows.eventOpcodes.map ExecutionRows.Opcode.selector := by decide
  obtain ⟨c, mem, sel⟩ := ExecutionRows.oneHot satisfied
  by_cases pad : c = ExecutionRows.paddingSelector
  · subst c
    have on : circuit.env w ExecutionRows.paddingSelector = 1 := by simpa using sel _ mem
    have evEmpty : eventRows [w] = [] := by simp [eventRows, on]
    rw [evEmpty] at steps
    cases steps
    simp [IoRows.rowIoRecord_padding sel, tracked]
  · have off : circuit.env w ExecutionRows.paddingSelector = 0 := by
      rw [sel _ (by decide), ite_eq_right (Ne.symm pad)]
    have evOne : eventRows [w] = [w] := by simp [eventRows, off]
    rw [evOne] at steps
    cases steps with
    | cons step tail =>
      cases tail
      obtain ⟨op, _, rfl⟩ := List.mem_map.mp ((covered c mem).resolve_left pad)
      have lastEv : s₁.last_event = rowEvent w op := matched_event sel step.1
      obtain ⟨branch, bstep⟩ := step.2.2
      have takes : Takes branch (rowEvent w op) := lastEv ▸ (branchRecordsEvent bstep).2
      by_cases exec : op.isExecution = true
      · have noRec : opIoRecord w op = none := by cases op <;> first | contradiction | rfl
        have filterNil : [w].filterMap rowIoRecord = [] := by
          simp [IoRows.rowIoRecord_selected sel, noRec]
        rw [filterNil, List.append_nil]
        have nb : isBoundaryEvent s₁.last_event = false := by
          rw [lastEv]; cases op <;> first | contradiction | rfl
        obtain ⟨samePhase, samePre, sameSig, sameIn, sameInTok, sameEnt, sameOut, sameOutTok,
          sameCur, leUtxo, leTok⟩ := nonBoundaryBridgeStep bstep nb
        have running : s.state.tx_phase = .Running := by
          have eq := (ExecutionRows.rowRunning sel satisfied exec).1.symm.trans rep.txPhase
          revert eq; cases s.state.tx_phase <;> decide
        refine ⟨?_, samePre.trans tracked.preloaded, sameSig.trans tracked.signersEq, ?_, ?_, ?_, ?_, ?_, ?_⟩
        · exact (by simp [quintIoOf, sameIn, sameInTok, sameEnt, sameOut, sameOutTok, sameCur, samePhase] :
            quintIoOf s₁ = quintIoOf s).trans tracked.io
        · intro hLoad; rw [samePhase, running] at hLoad; cases hLoad
        · intro k hk
          have hk' : k < s.state.input_tokens.length := sameInTok ▸ hk
          simpa [sameInTok] using tracked.tokenOwners k hk'
        · exact fun cid st r hm => lt_of_lt_of_le (tracked.utxoOutBound cid st r hm) leUtxo
        · exact fun cid r hm => lt_of_lt_of_le (tracked.utxoConsBound cid r hm) leUtxo
        · exact fun cid ow st r hm => lt_of_lt_of_le (tracked.tokenOutBound cid ow st r hm) leTok
        · intro hFin; rw [samePhase, running] at hFin; cases hFin
      · rw [List.filterMap_cons, List.filterMap_nil, IoRows.rowIoRecord_selected sel]
        cases op with
        | setStorage =>
          dsimp only [IoRows.opIoRecord]
          rcases StorageRows.kind sel satisfied with ⟨uOn, _⟩ | ⟨uOff, tOn⟩
          · have load1 : word w (column "COL_UTXO_LOAD") = 1 := congrArg (fun x : F => (x.val : Int)) uOn
            rw [rowEvent, ite_eq_left load1] at lastEv takes
            cases branch <;> try exact False.elim takes
            simp only [relationalTransitionSystem, Next, NextAct,
              take_set_storage.ext.derived_eq, take_set_storage.ext.tr] at bstep
            obtain ⟨ev, _, _, loading, _, _, _, eqS⟩ := bstep
            have evEq : ev = .SetStorageEvent (Operands.arguments w) := by
              rw [← eqS] at lastEv; exact lastEv
            cases evEq
            subst eqS
            reduceStep
            have cidEq := utxoLoadBoundary sel satisfied uOn
            have mod1 : (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val % 4 = 1 := by
              unfold word at cidEq; omega
            refine ⟨?_, tracked.preloaded, tracked.signersEq, tracked.loadingOwners,
              tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [loading] at h; cases h⟩
            · rw [List.foldl_append]
              simp [quintIoOf, stepQuintIo, mod1, decodeValue_argFields, ← tracked.io]
            · intro cid st r hm
              rcases List.mem_append.mp hm with hm | hm
              · have := tracked.utxoOutBound cid st r hm; dsimp only; omega
              · simp at hm
            · intro cid r hm
              rcases List.mem_append.mp hm with hm | hm
              · have := tracked.utxoConsBound cid r hm; dsimp only; omega
              · simp at hm
            · intro cid ow st r hm
              rcases List.mem_append.mp hm with hm | hm
              · exact tracked.tokenOutBound cid ow st r hm
              · simp at hm
          · have load0 : word w (column "COL_UTXO_LOAD") ≠ 1 := by
              rw [show word w (column "COL_UTXO_LOAD") = 0 from congrArg (fun x : F => (x.val : Int)) uOff]; decide
            rw [rowEvent, ite_eq_right load0] at lastEv takes
            cases branch <;> try exact False.elim takes
            simp only [relationalTransitionSystem, Next, NextAct,
              take_set_token_storage.ext.derived_eq, take_set_token_storage.ext.tr] at bstep
            obtain ⟨ev, _, _, loading, _, eqS⟩ := bstep
            have evEq : ev = .SetTokenStorageEvent
                { storage := Operands.arguments w, token_type_id := word w ResourceRows.tokenTypeId } := by
              rw [← eqS] at lastEv; exact lastEv
            cases evEq
            subst eqS
            reduceStep
            have cidEq := tokenLoadBoundary sel satisfied tOn
            have mod2 : (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val % 4 = 2 := by
              unfold word at cidEq; omega
            obtain ⟨ownersMap, lenEq⟩ := tracked.loadingOwners loading
            refine ⟨?_, tracked.preloaded, tracked.signersEq, ?_, ?_, ?_, ?_, ?_,
              fun h => by rw [loading] at h; cases h⟩
            · rw [List.foldl_append]
              simp [quintIoOf, stepQuintIo, mod2, decodeValue_argFields, List.map_append, ← tracked.io]
            · intro _
              simp only [List.length_append, List.length_singleton]
              exact ⟨ownersMap, by omega⟩
            · intro k hk
              simp only [List.length_append, List.length_singleton] at hk
              by_cases hlt : k < s.state.input_tokens.length
              · rw [List.getElem_append_left hlt]
                exact tracked.tokenOwners k hlt
              · have keq : k = s.state.input_tokens.length := by omega
                subst keq
                rw [List.getElem_append_right (Nat.le_refl _)]
                simp only [Nat.sub_self, List.getElem_cons_zero]
                rw [← lenEq, ownersMap]
                exact initialOwnerLookup owners signers s.state.input_tokens.length
            · intro cid st r hm
              rcases List.mem_append.mp hm with hm | hm
              · exact tracked.utxoOutBound cid st r hm
              · simp at hm
            · intro cid r hm
              rcases List.mem_append.mp hm with hm | hm
              · exact tracked.utxoConsBound cid r hm
              · simp at hm
            · intro cid ow st r hm
              rcases List.mem_append.mp hm with hm | hm
              · have := tracked.tokenOutBound cid ow st r hm; dsimp only; omega
              · simp at hm
        | preloadMethod =>
          dsimp only [IoRows.opIoRecord]
          rw [rowEvent] at lastEv takes
          cases branch <;> try exact False.elim takes
          simp only [relationalTransitionSystem, Next, NextAct,
            take_preload_method.ext.derived_eq, take_preload_method.ext.tr] at bstep
          obtain ⟨ev, _, _, loading, _, posUtxo, _, eqS⟩ := bstep
          have evEq : ev = .PreloadMethodEvent (Operands.eventIdentity w) := by
            rw [← eqS] at lastEv; exact lastEv
          cases evEq
          subst eqS
          reduceStep
          have inLen : Quint.List.length s.state.tx_inputs = s.state.next_utxo_id :=
            (wf.loading loading).2.1
          have posLen : 0 < s.state.tx_inputs.length := by unfold Quint.List.length at inLen; omega
          have modEq : Quint.List.replaceAt s.state.tx_inputs (s.state.next_utxo_id - 1)
              { «utils::last» s.state.tx_inputs with
                methods := («utils::last» s.state.tx_inputs).methods ++ [Operands.eventIdentity w] } =
              s.state.tx_inputs.modify (s.state.tx_inputs.length - 1)
                (fun last => { last with methods := last.methods ++ [Operands.eventIdentity w] }) := by
            rw [← inLen]
            have idx : ((s.state.tx_inputs.length : Int) - 1).toNat = s.state.tx_inputs.length - 1 := by omega
            simp only [List.modify_eq_set, «utils::last», Quint.List.nth_eq, Quint.List.replaceAt,
              Quint.List.length, ite_eq_right (by omega : ¬ (s.state.tx_inputs.length : Int) - 1 < 0), idx]
          refine ⟨?_, tracked.preloaded, tracked.signersEq, tracked.loadingOwners,
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [loading] at h; cases h⟩
          · rw [List.foldl_append]
            simp [quintIoOf, stepQuintIo, modEq, decodeRecordIdentity_methodFields, ← tracked.io]
          · intro cid st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoOutBound cid st r hm
            · simp at hm
          · intro cid r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoConsBound cid r hm
            · simp at hm
          · intro cid ow st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.tokenOutBound cid ow st r hm
            · simp at hm
        | beginExecution =>
          dsimp only [IoRows.opIoRecord]
          rw [rowEvent] at lastEv takes
          cases branch <;> try exact False.elim takes
          simp only [relationalTransitionSystem, Next, NextAct,
            take_begin_execution_resources.ext.derived_eq, take_begin_execution_resources.ext.tr] at bstep
          obtain ⟨ev, _, _, _, loading, _, _, _, eqS⟩ := bstep
          have evEq : ev = .BeginExecutionEvent
              { script := Operands.eventIdentity w, arguments := Operands.arguments w,
                ids := entryResourceIds w } := by
            rw [← eqS] at lastEv; exact lastEv
          cases evEq
          subst eqS
          reduceStep
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by cases h⟩
          · rw [List.foldl_append]
            simp [quintIoOf, stepQuintIo, «starstream::enter_fresh_coordinator»,
              decodeRecordIdentity_methodFields, decodeValue_argFields, decodeEntryIds_entryFields,
              loading, ← tracked.io]
          · intro cid st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoOutBound cid st r hm
            · simp at hm
          · intro cid r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoConsBound cid r hm
            · simp at hm
          · intro cid ow st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.tokenOutBound cid ow st r hm
            · simp at hm
        | getStorage =>
          dsimp only [IoRows.opIoRecord]
          rw [rowEvent] at lastEv takes
          cases branch <;> try exact False.elim takes
          simp only [relationalTransitionSystem, Next, NextAct,
            take_get_storage.ext.derived_eq, take_get_storage.ext.tr,
            finalization_allowed, execution_finished] at bstep
          obtain ⟨ev, _, _, _, runRoot, ltUtxo, _, _, eqS⟩ := bstep
          have evEq : ev = .GetStorageEvent (Operands.result w) := by
            rw [← eqS] at lastEv; exact lastEv
          cases evEq
          subst eqS
          reduceStep
          have running : s.state.tx_phase = .Running :=
            of_decide_eq_true ((Bool.and_eq_true _ _).mp runRoot).1
          have curEq : word w OutputRows.cursor = s.state.output_cursor := rep.output.1
          have cidEq := (utxoOutputBoundary (.inr rfl) sel satisfied).trans (by rw [curEq])
          have div4 : (((circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val / 4 : Nat) : Int) =
              s.state.output_cursor := by
            have nonneg : 0 ≤ s.state.output_cursor := curEq ▸ Int.natCast_nonneg _
            unfold word at cidEq; omega
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by rw [running] at h; cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [running] at h; cases h⟩
          · rw [List.foldl_append]
            simp [quintIoOf, stepQuintIo, div4, decodeValue_resultFields, running, ← tracked.io]
          · intro cid st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoOutBound cid st r hm
            · simp only [List.mem_singleton, IoRecord.output.injEq] at hm
              rw [hm.1, div4]; exact ltUtxo
          · intro cid r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoConsBound cid r hm
            · simp at hm
          · intro cid ow st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.tokenOutBound cid ow st r hm
            · simp at hm
        | readAbi =>
          dsimp only [IoRows.opIoRecord]
          rw [rowEvent] at lastEv takes
          cases branch <;> try exact False.elim takes
          simp only [relationalTransitionSystem, Next, NextAct,
            take_read_abi.ext.derived_eq, take_read_abi.ext.tr] at bstep
          obtain ⟨ev, _, _, running, posRem, _, eqS⟩ := bstep
          have evEq : ev = .ReadAbiEvent (Operands.eventIdentity w) := by
            rw [← eqS] at lastEv; exact lastEv
          cases evEq
          subst eqS
          reduceStep
          have posOut : 0 < s.state.tx_outputs.length := (wf.abi.pending posRem).2.2.1
          have modEq : Quint.List.replaceAt s.state.tx_outputs
              (Quint.List.length s.state.tx_outputs - 1)
              { «utils::last» s.state.tx_outputs with
                methods := («utils::last» s.state.tx_outputs).methods ++ [Operands.eventIdentity w] } =
              s.state.tx_outputs.modify (s.state.tx_outputs.length - 1)
                (fun last => { last with methods := last.methods ++ [Operands.eventIdentity w] }) := by
            have idx : ((s.state.tx_outputs.length : Int) - 1).toNat = s.state.tx_outputs.length - 1 := by omega
            simp only [List.modify_eq_set, «utils::last», Quint.List.nth_eq, Quint.List.replaceAt,
              Quint.List.length, ite_eq_right (by omega : ¬ (s.state.tx_outputs.length : Int) - 1 < 0), idx]
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by rw [running] at h; cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [running] at h; cases h⟩
          · rw [List.foldl_append]
            simp [quintIoOf, stepQuintIo, modEq, decodeRecordIdentity_methodFields, ← tracked.io]
          · intro cid st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoOutBound cid st r hm
            · simp at hm
          · intro cid r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoConsBound cid r hm
            · simp at hm
          · intro cid ow st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.tokenOutBound cid ow st r hm
            · simp at hm
        | skipConsumed =>
          dsimp only [IoRows.opIoRecord]
          rw [rowEvent] at lastEv takes
          cases branch <;> try exact False.elim takes
          simp only [relationalTransitionSystem, Next, NextAct,
            take_skip_consumed.ext.derived_eq, take_skip_consumed.ext.tr,
            finalization_allowed, execution_finished] at bstep
          obtain ⟨ev, _, _, _, runRoot, ltUtxo, _, eqS⟩ := bstep
          have evEq : ev = .SkipConsumedEvent := by
            rw [← eqS] at lastEv; exact lastEv
          cases evEq
          subst eqS
          reduceStep
          have running : s.state.tx_phase = .Running :=
            of_decide_eq_true ((Bool.and_eq_true _ _).mp runRoot).1
          have curEq : word w OutputRows.cursor = s.state.output_cursor := rep.output.1
          have cidEq := (utxoOutputBoundary (.inl rfl) sel satisfied).trans (by rw [curEq])
          have div4 : (((circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val / 4 : Nat) : Int) =
              s.state.output_cursor := by
            have nonneg : 0 ≤ s.state.output_cursor := curEq ▸ Int.natCast_nonneg _
            unfold word at cidEq; omega
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by rw [running] at h; cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [running] at h; cases h⟩
          · rw [List.foldl_append]
            simp [quintIoOf, stepQuintIo, running, ← tracked.io]
          · intro cid st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoOutBound cid st r hm
            · simp at hm
          · intro cid r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoConsBound cid r hm
            · simp only [List.mem_singleton, IoRecord.consumed.injEq] at hm
              rw [hm.1, div4]; exact ltUtxo
          · intro cid ow st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.tokenOutBound cid ow st r hm
            · simp at hm
        | getTokenStorage =>
          dsimp only [IoRows.opIoRecord]
          rw [rowEvent] at lastEv takes
          cases branch <;> try exact False.elim takes
          simp only [relationalTransitionSystem, Next, NextAct,
            take_get_token_storage.ext.derived_eq, take_get_token_storage.ext.tr,
            finalization_allowed, execution_finished] at bstep
          obtain ⟨ev, _, _, runRoot, _, loI, hiI, _, inKeys, isUtxo, _, eqS⟩ := bstep
          have evEq : ev = .GetTokenStorageEvent
              { token_type_id := word w ResourceRows.tokenTypeId, storage := Operands.result w } := by
            rw [← eqS] at lastEv; exact lastEv
          cases evEq
          subst eqS
          reduceStep
          have running : s.state.tx_phase = .Running :=
            of_decide_eq_true ((Bool.and_eq_true _ _).mp runRoot).1
          have curEq : word w OutputRows.cursor = s.state.output_cursor := rep.output.1
          have utxoEq : word w (column "COL_NEXT_UTXO_ID_BEFORE") = s.state.next_utxo_id := rep.nextUtxo
          have cidEq := (tokenOutputBoundary sel satisfied).trans (by rw [curEq, utxoEq])
          have cidDiv : (((circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val / 4 : Nat) : Int) =
              s.state.output_cursor - s.state.next_utxo_id := by
            unfold word at cidEq; omega
          obtain ⟨_, ownerRead⟩ := ResourceMemory.outputToken sel satisfied replay
          have evOwnerEq : word w (column "COL_EVENT_OWNER") =
              coroutineCode (.Token (s.state.output_cursor - s.state.next_utxo_id)) := by
            have h := (OutputRows.getTokenStorage sel satisfied).2.2.1
            rw [curEq, utxoEq] at h
            exact h
          rw [evOwnerEq] at ownerRead
          have owned : CoroutineId.Token (s.state.output_cursor - s.state.next_utxo_id) ∈ s.state.token_owners :=
            (Quint.Map.mem_keys _ _).mp inKeys
          have ownerCode := (rep.tokens.owners _ _ ownerRead).2 owned
          have ownerDiv : (((circuit.env w ResourceRows.outputTokenOwner).val / 4 : Nat) : Int) =
              «starstream::coroutine_local_id»
                (Quint.Map.get s.state.token_owners (.Token (s.state.output_cursor - s.state.next_utxo_id))) := by
            cases ho : Quint.Map.get s.state.token_owners (.Token (s.state.output_cursor - s.state.next_utxo_id)) with
            | Coord _ | Token _ => rw [ho] at isUtxo; cases isUtxo
            | Utxo j =>
              rw [ho] at ownerCode
              simp only [word, coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Utxo] at ownerCode
              simp only [«starstream::coroutine_local_id»]
              omega
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by rw [running] at h; cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [running] at h; cases h⟩
          · rw [List.foldl_append]
            simp [quintIoOf, stepQuintIo, cidDiv, ownerDiv, decodeValue_resultFields, running, ← tracked.io]
          · intro cid st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoOutBound cid st r hm
            · simp at hm
          · intro cid r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoConsBound cid r hm
            · simp at hm
          · intro cid ow st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.tokenOutBound cid ow st r hm
            · simp only [List.mem_singleton, IoRecord.outputToken.injEq] at hm
              rw [hm.1, cidDiv]; exact hiI
        | finalizeCoordinator =>
          dsimp only [IoRows.opIoRecord]
          rw [rowEvent] at lastEv takes
          cases branch <;> try exact False.elim takes
          simp only [relationalTransitionSystem, Next, NextAct,
            take_finalize_coordinator.ext.derived_eq, take_finalize_coordinator.ext.tr,
            finalization_allowed, execution_finished] at bstep
          obtain ⟨ev, _, _, runRoot, _, _, _, eqS⟩ := bstep
          have evEq : ev = .FinalizeCoordinatorEvent := by
            rw [← eqS] at lastEv; exact lastEv
          cases evEq
          subst eqS
          reduceStep
          have running : s.state.tx_phase = .Running :=
            of_decide_eq_true ((Bool.and_eq_true _ _).mp runRoot).1
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by rw [running] at h; cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [running] at h; cases h⟩
          · rw [List.foldl_append]
            simp [quintIoOf, stepQuintIo, running, ← tracked.io]
          · intro cid st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoOutBound cid st r hm
            · simp at hm
          · intro cid r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoConsBound cid r hm
            · simp at hm
          · intro cid ow st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.tokenOutBound cid ow st r hm
            · simp at hm
        | finishTransaction =>
          dsimp only [IoRows.opIoRecord]
          rw [rowEvent] at lastEv takes
          cases branch <;> try exact False.elim takes
          simp only [relationalTransitionSystem, Next, NextAct,
            take_finish_transaction.ext.derived_eq, take_finish_transaction.ext.tr,
            finalization_allowed, execution_finished] at bstep
          obtain ⟨ev, _, _, _, _, _, scanDone, eqS⟩ := bstep
          have evEq : ev = .FinishTransactionEvent := by
            rw [← eqS] at lastEv; exact lastEv
          cases evEq
          subst eqS
          reduceStep
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun _ => scanDone⟩
          · rw [List.foldl_append]
            simp [quintIoOf, stepQuintIo, ← tracked.io]
          · intro cid st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoOutBound cid st r hm
            · simp at hm
          · intro cid r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.utxoConsBound cid r hm
            · simp at hm
          · intro cid ow st r hm
            rcases List.mem_append.mp hm with hm | hm
            · exact tracked.tokenOutBound cid ow st r hm
            · simp at hm
        | _ => exact absurd rfl exec

private theorem appendSteps {step : circuit.Assignment → SpecState → SpecState → Prop}
    {s t u : SpecState} {xs ys : List circuit.Assignment}
    (left : Steps step s xs t) (right : Steps step t ys u) : Steps step s (xs ++ ys) u := by
  induction left with
  | nil => exact right
  | cons one _ ih => exact .cons one (ih right)

theorem walkTracked {events : EventSet} {owners : List UInt32} {signers : List UInt64}
    (rows : List circuit.Assignment)
    {input output : List F} {m final : MemoryState} {s : SpecState} {rs : List IoRecord}
    (firstRow : rows.head?.map circuit.stateIn = some input)
    (lastRow : rows.getLast?.map circuit.stateOut = some output)
    (chain : rows.IsChain (fun a b => circuit.stateOut a = circuit.stateIn b))
    (replay : Replay m (rows.flatMap circuit.events) final)
    (satisfied : ∀ w ∈ rows, circuit.Sat w)
    (ids : ValidTransactionIds rows)
    (available : ∀ w ∈ eventRows rows, RowAvailable events w)
    (members : ∀ w ∈ rows, circuit.env w SignerROM.assertSignedBySelector = 1 →
      SignerROM.requestedSigner w ∈ s.state.tx_signers)
    (rep : Represents (registers input) m s) (wf : WellFormed s)
    (tracked : IoTracked owners signers s rs) :
    ∃ t, Steps (MatchingStep events) s (eventRows rows) t ∧
      Represents (registers output) final t ∧ WellFormed t ∧
      t.state.tx_signers = s.state.tx_signers ∧
      IoTracked owners signers t (rs ++ rows.filterMap rowIoRecord) := by
  induction rows generalizing input m s rs with
  | nil => simp at firstRow
  | cons w ws ih =>
    simp only [List.head?_cons, Option.map_some, Option.some.injEq] at firstRow
    subst firstRow
    have splitEv : eventRows (w :: ws) = eventRows [w] ++ eventRows ws :=
      List.filter_append [w] ws
    rw [splitEv] at available ⊢
    obtain ⟨mid, replayRow, replayTail⟩ := BoundaryReplay.split (xs := circuit.events w) replay
    obtain ⟨s₁, steps₁, rep₁, wf₁, signers₁⟩ := Proof.walk [w] rfl rfl (List.isChain_singleton w)
      (by simpa using replayRow)
      (fun z hz => by simp only [List.mem_singleton] at hz; rw [hz]; exact satisfied w List.mem_cons_self)
      (fun z hz => by simp only [List.mem_singleton] at hz; rw [hz]; exact ids w List.mem_cons_self)
      (fun z hz => available z (List.mem_append_left _ hz))
      (fun z hz active => by simp only [List.mem_singleton] at hz; rw [hz]; exact members w List.mem_cons_self (hz ▸ active))
      rep wf
    have tracked₁ := stepTracked (satisfied w List.mem_cons_self) replayRow rep wf tracked steps₁
    have splitRec : (w :: ws).filterMap rowIoRecord = [w].filterMap rowIoRecord ++ ws.filterMap rowIoRecord := by
      rw [show w :: ws = [w] ++ ws from rfl, List.filterMap_append]
    rw [splitRec, ← List.append_assoc]
    cases ws with
    | nil =>
      simp only [List.getLast?_singleton, Option.map_some, Option.some.injEq] at lastRow
      subst lastRow
      cases replayTail
      simp only [List.filterMap_nil, List.append_nil]
      exact ⟨s₁, appendSteps steps₁ (.nil s₁), rep₁, wf₁, signers₁, tracked₁⟩
    | cons next tail =>
      have link : circuit.stateOut w = circuit.stateIn next := (List.isChain_cons_cons.mp chain).1
      obtain ⟨t, stepsTail, repEnd, wfEnd, signersEnd, trackedEnd⟩ := ih rfl
        (by simpa using lastRow) (List.isChain_cons_cons.mp chain).2 replayTail
        (fun z hz => satisfied z (List.mem_cons_of_mem _ hz))
        (fun z hz => ids z (List.mem_cons_of_mem _ hz))
        (fun z hz => available z (List.mem_append_right _ hz))
        (fun z hz active => signers₁ ▸ members z (List.mem_cons_of_mem _ hz) active)
        (link ▸ rep₁) wf₁ tracked₁
      exact ⟨t, appendSteps steps₁ stepsTail, repEnd, wfEnd, signersEnd.trans signers₁, trackedEnd⟩

end TraceRefinement.Proof
