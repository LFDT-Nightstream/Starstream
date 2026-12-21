import TraceRefinement.Proof.TransactionIds
import TraceRefinement.Proof.Walk
import TraceRefinement.Proof.Initial

/-! Track the abstract transaction fields as each row emits an IO record or leaves
the accumulated records unchanged. -/

open StarstreamCircuit Starstream IoRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (column word)
open PGLApplication (F)
open SignerBridge (Preloaded)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

structure SpecIo where
  inputs : List InputUtxo
  inputTokens : List (List Int)
  entry : Option EntryCall
  outputs : List OutputUtxo
  outputTokens : List OutputToken
  cursor : Int
  coordCursor : Int
  finished : Bool

def emptySpecIo : SpecIo where
  inputs := []
  inputTokens := []
  entry := none
  outputs := []
  outputTokens := []
  cursor := 0
  coordCursor := 1
  finished := false

def specIoOf (s : SpecState) : SpecIo where
  inputs := s.tx_inputs
  inputTokens := s.input_tokens.map (·.storage)
  entry := s.tx_entry
  outputs := s.tx_outputs
  outputTokens := s.output_tokens
  cursor := s.output_cursor
  coordCursor := s.next_coordinator_to_finalize
  finished := s.tx_phase == .Finished

def decodeRecordIdentity (m : Fin 8 → F) : EventIdentity :=
  Operands.decodeIdentity fun i => if h : i < 8 then (m ⟨i, h⟩).val else 0

def decodeEntryIds (ids : Fin 4 → F) : List Int :=
  (List.range 4).map fun i => if h : i < 4 then ((ids ⟨i, h⟩).val : Int) else 0

def stepSpecIo (q : SpecIo) : IoRecord → SpecIo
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
  | .coordinator _ _ => { q with coordCursor := q.coordCursor + 1 }
  | .finish => { q with finished := true }

structure IoTracked (owners : List UInt32) (signers : List UInt64)
    (s : SpecState) (rs : List IoRecord) : Prop where
  io : specIoOf s = rs.foldl stepSpecIo emptySpecIo
  preloaded : s.preloaded_tokens = (owners.length : Int)
  signersEq : s.tx_signers = SignerBridge.signerSet signers
  loadingOwners : s.tx_phase = .Loading →
    s.token_owners = (initialTransaction owners signers).token_owners ∧
    (s.input_tokens.length : Int) = s.next_token_id
  tokenOwners : ∀ k (hk : k < s.input_tokens.length),
    (s.input_tokens[k]'hk).owner =
      if h : k < owners.length then some ((owners[k]'h).toNat : Int) else none
  utxoOutBound : ∀ cid st r, IoRecord.output cid st r ∈ rs → ((cid.val / 4 : Nat) : Int) < s.next_utxo_id
  utxoConsBound : ∀ cid r, IoRecord.consumed cid r ∈ rs → ((cid.val / 4 : Nat) : Int) < s.next_utxo_id
  tokenOutBound : ∀ cid ow st r, IoRecord.outputToken cid ow st r ∈ rs →
    ((cid.val / 4 : Nat) : Int) < s.next_token_id
  finishedScan : s.tx_phase = .Finished →
    s.output_cursor = s.next_utxo_id + s.next_token_id ∧
    s.next_coordinator_to_finalize = s.next_coordinator_id

theorem initialTracked (owners : List UInt32) (signers : List UInt64) :
    IoTracked owners signers (initialTransaction owners signers) [] where
  io := rfl
  preloaded := by simp [initialTransaction, new_transaction]
  signersEq := rfl
  loadingOwners := fun _ => ⟨rfl, rfl⟩
  tokenOwners := fun _ hk => by simp [initialTransaction, new_transaction] at hk
  utxoOutBound := fun _ _ _ h => by cases h
  utxoConsBound := fun _ _ h => by cases h
  tokenOutBound := fun _ _ _ _ h => by cases h
  finishedScan := fun h => by cases h

private def isBoundaryEvent : Starstream.Event → Bool
  | .SetStorage _ | .SetTokenStorage .. | .PreloadMethod _
  | .BeginExecution .. | .GetStorage _ | .GetTokenStorage ..
  | .ReadAbi _ | .SkipConsumed | .FinalizeCoordinator
  | .FinishTransaction => true
  | _ => false

private theorem nonBoundaryStep {s t : SpecState} {e : Starstream.Event}
    (h : Starstream.step s e = some t) (nb : isBoundaryEvent e = false) :
    t.tx_phase = s.tx_phase ∧
    t.preloaded_tokens = s.preloaded_tokens ∧
    t.tx_signers = s.tx_signers ∧
    t.input_tokens = s.input_tokens ∧
    specIoOf t = specIoOf s ∧
    s.next_utxo_id ≤ t.next_utxo_id ∧
    s.next_token_id ≤ t.next_token_id := by
  cases e <;> try contradiction
  case Return result =>
    have ne := h
    evalStep at ne
    obtain ⟨_, _, _, _, _, _, rfl⟩ := (returnResult ne.2.2.1).mp h
    exact ⟨rfl, rfl, rfl, rfl, rfl, Int.le_refl _, Int.le_refl _⟩
  all_goals
      simp only [Starstream.step, call_constructor, pop_instance, append_method, bind_assoc, pure_bind] at h
      repeat (rw [bind_some] at h; obtain ⟨_, _, h⟩ := h)
      rw [pure_some] at h
      subst t
      refine ⟨rfl, rfl, rfl, rfl, rfl, ?_, ?_⟩ <;>
        first | exact Int.le_refl _ | exact Int.le_add_one (Int.le_refl _)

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
    ((initialTransaction owners signers).token_owners[CoroutineId.Token (k : Int)]?).map coroutine_local_id =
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
    have mem : CoroutineId.Token (k : Int) ∈ (initialTransaction owners signers).token_owners :=
      memIff.mpr nz
    have ownerVal : Table.get (initialTransaction owners signers).token_owners (.Token (k : Int)) =
        .Utxo ((owners[k]'hk).toNat : Int) :=
      coroutineCode_injective (getEq mem).symm
    rw [Table.lookup mem]
    simp [ownerVal, coroutine_local_id]
  · simp only [hk, ↓reduceDIte] at cell memIff ⊢
    have notMem : CoroutineId.Token (k : Int) ∉ (initialTransaction owners signers).token_owners :=
      fun m => memIff.mp m rfl
    simp [notMem]

private theorem stepTracked {owners : List UInt32} {signers : List UInt64}
    {w : circuit.Assignment} {m f : MemoryState} {s s₁ : SpecState} {rs : List IoRecord}
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s)
    (tracked : IoTracked owners signers s rs)
    (steps : Steps MatchingStep s (eventRows [w]) s₁) :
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
      obtain ⟨event, matchesRow, bstep⟩ := step
      rw [matched_event sel matchesRow] at bstep
      by_cases exec : op.isExecution = true
      · have noRec : opIoRecord w op = none := by cases op <;> first | contradiction | rfl
        have filterNil : [w].filterMap rowIoRecord = [] := by
          simp [IoRows.rowIoRecord_selected sel, noRec]
        rw [filterNil, List.append_nil]
        have nb : isBoundaryEvent (rowEvent w op) = false := by
          cases op <;> first | contradiction | rfl
        obtain ⟨samePhase, samePre, sameSig, sameInTok, sameIo, leUtxo, leTok⟩ :=
          nonBoundaryStep bstep nb
        have running : s.tx_phase = .Running := by
          have eq := (ExecutionRows.rowRunning sel satisfied exec).1.symm.trans rep.txPhase
          revert eq; cases s.tx_phase <;> decide
        refine ⟨sameIo.trans tracked.io, samePre.trans tracked.preloaded,
          sameSig.trans tracked.signersEq, ?_, ?_, ?_, ?_, ?_, ?_⟩
        · intro hLoad; rw [samePhase, running] at hLoad; cases hLoad
        · intro k hk
          have hk' : k < s.input_tokens.length := sameInTok ▸ hk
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
            rw [rowEvent, ite_eq_left load1] at bstep
            evalStep at bstep
            simp only [allocate_utxo] at bstep
            obtain ⟨loading, _, _, _, rfl⟩ := bstep
            have cidEq := utxoLoadBoundary sel satisfied uOn
            have mod1 : (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val % 4 = 1 := by
              unfold word at cidEq; omega
            refine ⟨?_, tracked.preloaded, tracked.signersEq, tracked.loadingOwners,
              tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [loading] at h; cases h⟩
            · rw [List.foldl_append]
              simp [specIoOf, stepSpecIo, mod1, decodeValue_argFields, ← tracked.io]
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
            rw [rowEvent, ite_eq_right load0] at bstep
            evalStep at bstep
            obtain ⟨loading, _, rfl⟩ := bstep
            have cidEq := tokenLoadBoundary sel satisfied tOn
            have mod2 : (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val % 4 = 2 := by
              unfold word at cidEq; omega
            obtain ⟨ownersMap, lenEq⟩ := tracked.loadingOwners loading
            refine ⟨?_, tracked.preloaded, tracked.signersEq, ?_, ?_, ?_, ?_, ?_,
              fun h => by rw [loading] at h; cases h⟩
            · rw [List.foldl_append]
              simp [specIoOf, stepSpecIo, mod2, decodeValue_argFields, List.map_append, ← tracked.io]
            · intro _
              simp only [List.length_append, List.length_singleton]
              exact ⟨ownersMap, by omega⟩
            · intro k hk
              simp only [List.length_append, List.length_singleton] at hk
              by_cases hlt : k < s.input_tokens.length
              · rw [List.getElem_append_left hlt]
                exact tracked.tokenOwners k hlt
              · have keq : k = s.input_tokens.length := by omega
                subst keq
                rw [List.getElem_append_right (Nat.le_refl _)]
                simp only [Nat.sub_self, List.getElem_cons_zero]
                rw [← lenEq, ownersMap]
                exact initialOwnerLookup owners signers s.input_tokens.length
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
          rw [rowEvent] at bstep
          evalStep at bstep
          obtain ⟨loading, _, posUtxo, _, _, _, _, _, _, rfl⟩ := bstep
          have inLen : Slots.length s.tx_inputs = s.next_utxo_id :=
            (wf.loading loading).2.1
          have posLen : 0 < s.tx_inputs.length := by unfold Slots.length at inLen; omega
          have modEq : s.tx_inputs.set (s.next_utxo_id - 1).toNat
              { Slots.last s.tx_inputs with
                methods := (Slots.last s.tx_inputs).methods ++ [Operands.eventIdentity w] } =
              s.tx_inputs.modify (s.tx_inputs.length - 1)
                (fun last => { last with methods := last.methods ++ [Operands.eventIdentity w] }) := by
            rw [← inLen]
            have idx : ((s.tx_inputs.length : Int) - 1).toNat = s.tx_inputs.length - 1 := by omega
            simp only [List.modify_eq_set, Slots.last, Slots.nth_eq,
              Slots.length, ite_eq_right (by omega : ¬ (s.tx_inputs.length : Int) - 1 < 0), idx]
          refine ⟨?_, tracked.preloaded, tracked.signersEq, tracked.loadingOwners,
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [loading] at h; cases h⟩
          · rw [List.foldl_append]
            simp at modEq
            simp [specIoOf, stepSpecIo, modEq, decodeRecordIdentity_methodFields, ← tracked.io]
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
          rw [rowEvent] at bstep
          evalStep at bstep
          obtain ⟨loading, _, _, _, _, rfl⟩ := bstep
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by cases h⟩
          · rw [List.foldl_append]
            simp [specIoOf, stepSpecIo, enter_fresh_coordinator, push_instance,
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
          rw [rowEvent] at bstep
          evalStep at bstep
          obtain ⟨running, _, _, ltUtxo, _, _, _, _, rfl⟩ := bstep
          have curEq : word w OutputRows.cursor = s.output_cursor := rep.output.1
          have cidEq := (utxoOutputBoundary (.inr rfl) sel satisfied).trans (by rw [curEq])
          have div4 : (((circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val / 4 : Nat) : Int) =
              s.output_cursor := by
            have nonneg : 0 ≤ s.output_cursor := curEq ▸ Int.natCast_nonneg _
            unfold word at cidEq; omega
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by rw [running] at h; cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [running] at h; cases h⟩
          · rw [List.foldl_append]
            simp [specIoOf, stepSpecIo, div4, decodeValue_resultFields, running, ← tracked.io]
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
          rw [rowEvent] at bstep
          evalStep at bstep
          obtain ⟨running, posRem, _, _, _, _, _, rfl⟩ := bstep
          have posOut : 0 < s.tx_outputs.length := (wf.abi.pending posRem).2.2.1
          have modEq : s.tx_outputs.dropLast ++ [{ Slots.last s.tx_outputs with
                methods := (Slots.last s.tx_outputs).methods ++ [Operands.eventIdentity w] }] =
              s.tx_outputs.modify (s.tx_outputs.length - 1)
                (fun last => { last with methods := last.methods ++ [Operands.eventIdentity w] }) := by
            generalize s.tx_outputs = xs at *
            cases xs using List.reverseRecOn with
            | nil => contradiction
            | append_singleton xs x =>
              simp [Slots.last, Slots.nth_eq, Slots.length, List.modify_eq_set,
                show ¬(xs.length : Int) < 0 by omega]
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by rw [running] at h; cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [running] at h; cases h⟩
          · rw [List.foldl_append]
            simp at modEq
            simp [specIoOf, stepSpecIo, modEq, decodeRecordIdentity_methodFields, ← tracked.io]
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
          rw [rowEvent] at bstep
          evalStep at bstep
          obtain ⟨running, _, _, ltUtxo, _, _, rfl⟩ := bstep
          have curEq : word w OutputRows.cursor = s.output_cursor := rep.output.1
          have cidEq := (utxoOutputBoundary (.inl rfl) sel satisfied).trans (by rw [curEq])
          have div4 : (((circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val / 4 : Nat) : Int) =
              s.output_cursor := by
            have nonneg : 0 ≤ s.output_cursor := curEq ▸ Int.natCast_nonneg _
            unfold word at cidEq; omega
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by rw [running] at h; cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [running] at h; cases h⟩
          · rw [List.foldl_append]
            simp [specIoOf, stepSpecIo, running, ← tracked.io]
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
          rw [rowEvent] at bstep
          evalStep at bstep
          obtain ⟨running, _, _, loI, hiI, _, _, inKeys, rest⟩ := bstep
          split at rest <;> simp only [guard_bind, pure_some, reduceCtorEq] at rest
          rename_i owner howner
          obtain ⟨_, rfl⟩ := rest
          have isUtxo : is_utxo (Table.get s.token_owners (.Token (s.output_cursor - s.next_utxo_id))) = true := by
              rw [howner]; rfl
          have curEq : word w OutputRows.cursor = s.output_cursor := rep.output.1
          have utxoEq : word w (column "COL_NEXT_UTXO_ID_BEFORE") = s.next_utxo_id := rep.nextUtxo
          have cidEq := (tokenOutputBoundary sel satisfied).trans (by rw [curEq, utxoEq])
          have cidDiv : (((circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val / 4 : Nat) : Int) =
              s.output_cursor - s.next_utxo_id := by
            unfold word at cidEq; omega
          obtain ⟨_, ownerRead⟩ := ResourceMemory.outputToken sel satisfied replay
          have evOwnerEq : word w (column "COL_EVENT_OWNER") =
              coroutineCode (.Token (s.output_cursor - s.next_utxo_id)) := by
            have h := (OutputRows.getTokenStorage sel satisfied).2.2.1
            rw [curEq, utxoEq] at h
            exact h
          rw [evOwnerEq] at ownerRead
          have owned : CoroutineId.Token (s.output_cursor - s.next_utxo_id) ∈ s.token_owners :=
            inKeys
          have ownerCode := (rep.tokens.owners _ _ ownerRead).2 owned
          have ownerDiv : (((circuit.env w ResourceRows.outputTokenOwner).val / 4 : Nat) : Int) =
              coroutine_local_id
                (Table.get s.token_owners (.Token (s.output_cursor - s.next_utxo_id))) := by
            cases ho : Table.get s.token_owners (.Token (s.output_cursor - s.next_utxo_id)) with
            | Coord _ | Token _ => rw [ho] at isUtxo; cases isUtxo
            | Utxo j =>
              rw [ho] at ownerCode
              simp only [word, coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Utxo] at ownerCode
              simp only [coroutine_local_id]
              omega
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by rw [running] at h; cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [running] at h; cases h⟩
          · rw [List.foldl_append]
            simp [specIoOf, stepSpecIo, cidDiv, ownerDiv, howner, coroutine_local_id, decodeValue_resultFields, running, ← tracked.io]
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
          rw [rowEvent] at bstep
          evalStep at bstep
          obtain ⟨running, _, _, _, _, rfl⟩ := bstep
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by rw [running] at h; cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun h => by rw [running] at h; cases h⟩
          · rw [List.foldl_append]
            simp [specIoOf, stepSpecIo, running, ← tracked.io]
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
          rw [rowEvent] at bstep
          evalStep at bstep
          obtain ⟨_, _, coordsDone, _, scanDone, rfl⟩ := bstep
          refine ⟨?_, tracked.preloaded, tracked.signersEq, (fun h => by cases h),
            tracked.tokenOwners, ?_, ?_, ?_, fun _ => ⟨scanDone, coordsDone⟩⟩
          · rw [List.foldl_append]
            simp [specIoOf, stepSpecIo, ← tracked.io]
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

theorem walkTracked {owners : List UInt32} {signers : List UInt64}
    (rows : List circuit.Assignment)
    {input output : List F} {m final : MemoryState} {s : SpecState} {rs : List IoRecord}
    (firstRow : rows.head?.map circuit.stateIn = some input)
    (lastRow : rows.getLast?.map circuit.stateOut = some output)
    (chain : rows.IsChain (fun a b => circuit.stateOut a = circuit.stateIn b))
    (replay : Replay m (rows.flatMap circuit.events) final)
    (satisfied : ∀ w ∈ rows, circuit.Sat w)
    (ids : ValidTransactionIds rows)
    (members : ∀ w ∈ rows, circuit.env w SignerROM.assertSignedBySelector = 1 →
      SignerROM.requestedSigner w ∈ s.tx_signers)
    (rep : Represents (registers input) m s) (wf : WellFormed s)
    (tracked : IoTracked owners signers s rs) :
    ∃ t, Steps MatchingStep s (eventRows rows) t ∧
      Represents (registers output) final t ∧ WellFormed t ∧
      t.tx_signers = s.tx_signers ∧
      IoTracked owners signers t (rs ++ rows.filterMap rowIoRecord) := by
  induction rows generalizing input m s rs with
  | nil => simp at firstRow
  | cons w ws ih =>
    simp only [List.head?_cons, Option.map_some, Option.some.injEq] at firstRow
    subst firstRow
    have splitEv : eventRows (w :: ws) = eventRows [w] ++ eventRows ws :=
      List.filter_append [w] ws
    rw [splitEv]
    obtain ⟨mid, replayRow, replayTail⟩ := BoundaryReplay.split (xs := circuit.events w) replay
    obtain ⟨s₁, steps₁, rep₁, wf₁, signers₁⟩ := Proof.walk [w] rfl rfl (List.isChain_singleton w)
      (by simpa using replayRow)
      (fun z hz => by simp only [List.mem_singleton] at hz; rw [hz]; exact satisfied w List.mem_cons_self)
      (fun z hz => by simp only [List.mem_singleton] at hz; rw [hz]; exact ids w List.mem_cons_self)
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
        (fun z hz active => signers₁ ▸ members z (List.mem_cons_of_mem _ hz) active)
        (link ▸ rep₁) wf₁ tracked₁
      exact ⟨t, appendSteps steps₁ stepsTail, repEnd, wfEnd, signersEnd.trans signers₁, trackedEnd⟩

end TraceRefinement.Proof
