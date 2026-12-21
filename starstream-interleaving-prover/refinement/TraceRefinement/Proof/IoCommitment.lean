import TraceRefinement.Proof.IoTracking
import TraceRefinement.Proof.TraceCommitments

/-! Evaluate the verifier records and relate the committed transaction to the specification’s
observed transaction and completion check. -/

open StarstreamCircuit Starstream IoRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (column word)
open PGLApplication (F)
open SignerBridge (Preloaded)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

/-! ### Evaluating `foldl stepSpecIo` on `statementRecords` -/

private theorem decodeRecordIdentity_encodeMethodF (m : MethodHash) :
    decodeRecordIdentity (encodeMethodF m) = EffectDictionary.decodeMethod m := by
  unfold decodeRecordIdentity EffectDictionary.decodeMethod encodeMethodF
  apply Operands.decodeIdentity_congr
  intro i
  have ltMod : (m i).toNat < Params.v1Modulus := by
    have := UInt32.toNat_lt (m i)
    unfold Params.v1Modulus; omega
  simp [i.isLt, Nat.mod_eq_of_lt ltMod]

private theorem decodeEntryIds_encodeEntryIdsF (ids : Fin 4 → UInt32) :
    decodeEntryIds (encodeEntryIdsF ids) =
      (List.range 4).map (fun i => if h : i < 4 then ((ids ⟨i, h⟩).toNat : Int) else 0) := by
  unfold decodeEntryIds encodeEntryIdsF
  apply List.map_congr_left
  intro i hi
  have lt : i < 4 := List.mem_range.mp hi
  have ltMod : (ids ⟨i, lt⟩).toNat < Params.v1Modulus := by
    have := UInt32.toNat_lt (ids ⟨i, lt⟩)
    unfold Params.v1Modulus; omega
  simp [lt, Nat.mod_eq_of_lt ltMod]

private theorem modify_append_last {α : Type} (acc : List α) (x : α) (f : α → α) :
    (acc ++ [x]).modify ((acc ++ [x]).length - 1) f = acc ++ [f x] := by
  simp only [List.length_append, List.length_singleton, Nat.add_sub_cancel]
  induction acc with
  | nil => rfl
  | cons a tl ih =>
    change a :: (tl ++ [x]).modify tl.length f = a :: (tl ++ [f x])
    exact congrArg (a :: ·) ih

private theorem fold_inputMethods (q : SpecIo) (acc : List InputUtxo) (st : List Int)
    (done : List String) (ms : List MethodHash) :
    (ms.map (fun m => IoRecord.inputMethod (encodeMethodF m))).foldl stepSpecIo
      { q with inputs := acc ++ [{ storage := st, methods := done }] } =
    { q with inputs := acc ++ [{ storage := st, methods := done ++ ms.map decodeMethod }] } := by
  induction ms generalizing done with
  | nil => simp
  | cons m tl ih =>
    simp only [List.map_cons, List.foldl_cons, stepSpecIo, modify_append_last,
      decodeRecordIdentity_encodeMethodF]
    simpa [List.append_assoc] using ih (done ++ [decodeMethod m])

private theorem fold_inputUtxos (q : SpecIo) (inputs : List VerifierInputUtxo)
    (bound : inputs.length < 2^32) :
    (inputUtxoRecords inputs).foldl stepSpecIo q =
      { q with inputs := q.inputs ++ inputs.map fun inp =>
          { storage := decodeValue inp.storage, methods := inp.methods.map decodeMethod } } := by
  have step : ∀ k (hk : k ≤ inputs.length),
      ((List.range k).flatMap fun (i : Nat) =>
        match inputs[i]? with
        | some inp =>
          IoRecord.input (packCidF (.Utxo (i : Int))) inp.storage ::
            inp.methods.map (fun m => .inputMethod (encodeMethodF m))
        | none => []).foldl stepSpecIo q =
      { q with inputs := q.inputs ++ (inputs.take k).map fun inp =>
          { storage := decodeValue inp.storage, methods := inp.methods.map decodeMethod } } := by
    intro k hk
    induction k with
    | zero => simp
    | succ k ih =>
      have lt : k < inputs.length := by omega
      have cidVal := packCidF_utxo (i := k) (by omega)
      rw [List.range_succ, List.flatMap_append, List.foldl_append, ih (by omega)]
      simp only [List.flatMap_singleton, List.getElem?_eq_getElem lt, List.foldl_cons]
      have stepHead : stepSpecIo
          { q with inputs := q.inputs ++ (inputs.take k).map fun inp =>
              { storage := decodeValue inp.storage, methods := inp.methods.map decodeMethod } }
          (.input (packCidF (.Utxo (k : Int))) (inputs[k]'lt).storage) =
          { q with inputs := (q.inputs ++ (inputs.take k).map fun inp =>
              { storage := decodeValue inp.storage, methods := inp.methods.map decodeMethod }) ++
              [{ storage := decodeValue (inputs[k]'lt).storage, methods := [] }] } := by
        simp [stepSpecIo, cidVal]
      rw [stepHead, fold_inputMethods]
      rw [List.take_succ_eq_append_getElem lt, List.map_append]
      simp [List.append_assoc]
  have full := step inputs.length (Nat.le_refl _)
  rw [List.take_length] at full
  exact full

private theorem fold_inputTokens (q : SpecIo) (tokens : List VerifierInputToken)
    (bound : tokens.length < 2^32) :
    (inputTokenRecords tokens).foldl stepSpecIo q =
      { q with inputTokens := q.inputTokens ++ tokens.map fun tok => decodeValue tok.storage } := by
  have step : ∀ k (hk : k ≤ tokens.length),
      ((List.range k).filterMap fun (i : Nat) =>
        tokens[i]?.map fun tok => IoRecord.input (packCidF (.Token (i : Int))) tok.storage).foldl
        stepSpecIo q =
      { q with inputTokens := q.inputTokens ++ (tokens.take k).map fun tok => decodeValue tok.storage } := by
    intro k hk
    induction k with
    | zero => simp
    | succ k ih =>
      have lt : k < tokens.length := by omega
      have cidVal := packCidF_token (i := k) (by omega)
      rw [List.range_succ, List.filterMap_append, List.foldl_append, ih (by omega)]
      simp only [List.filterMap_cons, List.filterMap_nil, List.getElem?_eq_getElem lt,
        Option.map_some, List.foldl_cons, List.foldl_nil, stepSpecIo,
        List.take_succ_eq_append_getElem lt, List.map_append, List.map_singleton]
      have modNe : ((packCidF (.Token (k : Int))).val % 4 == 1) = false := by simp [cidVal]
      simp [modNe, List.append_assoc]
  have full := step tokens.length (Nat.le_refl _)
  rw [List.take_length] at full
  exact full

private theorem fold_outputMethods (inp : List InputUtxo) (inTok : List (List Int))
    (ent : Option EntryCall) (acc : List OutputUtxo) (outTok : List OutputToken)
    (cur coord : Int) (fin : Bool) (u : Int) (st : List Int) (done : List String) (ms : List MethodHash) :
    (ms.map (fun m => IoRecord.outputMethod (encodeMethodF m))).foldl stepSpecIo
      { inputs := inp, inputTokens := inTok, entry := ent,
        outputs := acc ++ [{ utxo := u, storage := st, methods := done }],
        outputTokens := outTok, cursor := cur, coordCursor := coord, finished := fin } =
    { inputs := inp, inputTokens := inTok, entry := ent,
      outputs := acc ++ [{ utxo := u, storage := st, methods := done ++ ms.map decodeMethod }],
      outputTokens := outTok, cursor := cur, coordCursor := coord, finished := fin } := by
  induction ms generalizing done with
  | nil => simp
  | cons m tl ih =>
    simp only [List.map_cons, List.foldl_cons, stepSpecIo, modify_append_last,
      decodeRecordIdentity_encodeMethodF]
    simpa [List.append_assoc] using ih (done ++ [decodeMethod m])

private theorem filterMap_sorted_outputs (n : Nat) (outputs : List VerifierOutputUtxo)
    (sorted : outputs.Pairwise (fun a b => a.utxo.toNat < b.utxo.toNat))
    (bounded : ∀ out ∈ outputs, out.utxo.toNat < n) :
    (List.range n).filterMap (fun i => outputs.find? (fun o => o.utxo.toNat == i)) = outputs := by
  induction n generalizing outputs with
  | zero =>
    cases outputs with
    | nil => rfl
    | cons a _ => exact absurd (bounded a List.mem_cons_self) (Nat.not_lt_zero _)
  | succ n ih =>
    rw [List.range_succ, List.filterMap_append]
    induction outputs using List.reverseRecOn with
    | nil =>
      have empty : ∀ k, (List.range k).filterMap (fun _ => (none : Option VerifierOutputUtxo)) = [] := by
        intro k; induction k with | zero => rfl | succ k ihk => simp [List.range_succ, ihk]
      simp [empty]
    | append_singleton init last _ =>
      obtain ⟨initSorted, _, ltLast⟩ := List.pairwise_append.mp sorted
      have initLt : ∀ a ∈ init, a.utxo.toNat < n := by
        intro a ha
        have h1 := ltLast a ha last (List.mem_singleton_self last)
        have h2 := bounded last (List.mem_append_right _ (List.mem_singleton_self last))
        omega
      have initNoneAtN : init.find? (fun o => o.utxo.toNat == n) = none :=
        List.find?_eq_none.mpr fun a ha => by have := initLt a ha; simp; omega
      have lastBound := bounded last (List.mem_append_right _ (List.mem_singleton_self last))
      by_cases hEq : last.utxo.toNat = n
      · have agreeOnRange : (List.range n).filterMap (fun i =>
            (init ++ [last]).find? (fun o => o.utxo.toNat == i)) =
            (List.range n).filterMap (fun i => init.find? (fun o => o.utxo.toNat == i)) := by
          apply List.filterMap_congr
          intro i hi
          have ilt : i < n := List.mem_range.mp hi
          rw [List.find?_append]
          cases init.find? (fun o => o.utxo.toNat == i) with
          | some _ => rfl
          | none =>
            have ne : (last.utxo.toNat == i) = false := by simp [hEq]; omega
            simp [ne]
        rw [agreeOnRange, ih init initSorted initLt]
        rw [List.filterMap_cons, List.filterMap_nil, List.find?_append, initNoneAtN]
        simp [hEq]
      · have allLt : ∀ a ∈ init ++ [last], a.utxo.toNat < n := by
          intro a ha
          rcases List.mem_append.mp ha with ha | ha
          · exact initLt a ha
          · simp only [List.mem_singleton] at ha; subst ha; omega
        have noneAtN : (init ++ [last]).find? (fun o => o.utxo.toNat == n) = none :=
          List.find?_eq_none.mpr fun a ha => by have := allLt a ha; simp; omega
        rw [ih (init ++ [last]) sorted allLt, List.filterMap_cons, List.filterMap_nil, noneAtN]
        simp

private theorem fold_utxoOutputs (q : SpecIo) (outputs : List VerifierOutputUtxo)
    (utxoRoots : List Digest) (bound : utxoRoots.length < 2^32)
    (sorted : outputs.Pairwise (fun a b => a.utxo.toNat < b.utxo.toNat))
    (bounded : ∀ out ∈ outputs, out.utxo.toNat < utxoRoots.length) :
    (utxoOutputRecords outputs utxoRoots).foldl stepSpecIo q =
      { q with
          outputs := q.outputs ++ outputs.map fun out =>
            { utxo := (out.utxo.toNat : Int)
              storage := decodeValue out.storage
              methods := out.methods.map decodeMethod }
          cursor := q.cursor + (utxoRoots.length : Int) } := by
  let toOut (out : VerifierOutputUtxo) : OutputUtxo :=
    { utxo := (out.utxo.toNat : Int)
      storage := decodeValue out.storage
      methods := out.methods.map decodeMethod }
  have step : ∀ k (hk : k ≤ utxoRoots.length),
      ((List.range k).flatMap fun (i : Nat) =>
        match utxoRoots[i]? with
        | some root =>
          match outputs.find? (fun o => o.utxo.toNat == i) with
          | some out =>
            IoRecord.output (packCidF (.Utxo (i : Int))) out.storage root ::
              out.methods.map (fun m => .outputMethod (encodeMethodF m))
          | none => [.consumed (packCidF (.Utxo (i : Int))) root]
        | none => []).foldl stepSpecIo q =
      { q with
          outputs := q.outputs ++ ((List.range k).filterMap
            (fun i => outputs.find? (fun o => o.utxo.toNat == i))).map toOut
          cursor := q.cursor + (k : Int) } := by
    intro k hk
    induction k with
    | zero => simp
    | succ k ih =>
      have lt : k < utxoRoots.length := by omega
      have cidVal := packCidF_utxo (i := k) (by omega)
      have cidDiv : (packCidF (.Utxo (k : Int))).val / 4 = k := by rw [cidVal]; omega
      rw [List.range_succ, List.flatMap_append, List.foldl_append, ih (by omega), List.filterMap_append]
      simp only [List.flatMap_singleton, List.getElem?_eq_getElem lt, List.filterMap_cons,
        List.filterMap_nil]
      cases hf : outputs.find? (fun o => o.utxo.toNat == k) with
      | none =>
        simp only [List.foldl_cons, List.foldl_nil, stepSpecIo, List.append_nil]
        congr 1; omega
      | some out =>
        have outIdx : out.utxo.toNat = k := by
          have := List.find?_some hf; simpa using this
        simp only [List.foldl_cons, stepSpecIo, cidDiv]
        rw [fold_outputMethods]
        simp only [List.map_append, List.map_singleton, toOut, outIdx, List.nil_append, List.append_assoc]
        congr 1; omega
  have full := step utxoRoots.length (Nat.le_refl _)
  rw [filterMap_sorted_outputs utxoRoots.length outputs sorted bounded] at full
  exact full

private theorem fold_tokenOutputs (q : SpecIo) (outputs : List VerifierOutputToken)
    (tokenRoots : List Digest) (lenEq : tokenRoots.length = outputs.length)
    (bound : outputs.length < 2^32)
    (indexed : ∀ i (h : i < outputs.length), (outputs[i]'h).token.toNat = i) :
    (tokenOutputRecords outputs tokenRoots).foldl stepSpecIo q =
      { q with
          outputTokens := q.outputTokens ++ outputs.map fun tok =>
            { token := (tok.token.toNat : Int)
              owner := (tok.owner.toNat : Int)
              storage := decodeValue tok.storage }
          cursor := q.cursor + (outputs.length : Int) } := by
  have step : ∀ k (hk : k ≤ outputs.length),
      ((List.range k).filterMap fun (i : Nat) =>
        match outputs[i]?, tokenRoots[i]? with
        | some out, some root =>
          some (IoRecord.outputToken (packCidF (.Token (out.token.toNat : Int)))
            (packCidF (.Utxo (out.owner.toNat : Int))) out.storage root)
        | _, _ => none).foldl stepSpecIo q =
      { q with
          outputTokens := q.outputTokens ++ (outputs.take k).map fun tok =>
            { token := (tok.token.toNat : Int)
              owner := (tok.owner.toNat : Int)
              storage := decodeValue tok.storage }
          cursor := q.cursor + (k : Int) } := by
    intro k hk
    induction k with
    | zero => simp
    | succ k ih =>
      have lt : k < outputs.length := by omega
      have ltR : k < tokenRoots.length := by omega
      have tokIdx := indexed k lt
      have cidVal := packCidF_token (i := (outputs[k]'lt).token.toNat) (by rw [tokIdx]; omega)
      have owVal := packCidF_utxo (i := (outputs[k]'lt).owner.toNat) (UInt32.toNat_lt _)
      have cidDiv : (packCidF (.Token ((outputs[k]'lt).token.toNat : Int))).val / 4 =
          (outputs[k]'lt).token.toNat := by rw [cidVal]; omega
      have owDiv : (packCidF (.Utxo ((outputs[k]'lt).owner.toNat : Int))).val / 4 =
          (outputs[k]'lt).owner.toNat := by rw [owVal]; omega
      rw [List.range_succ, List.filterMap_append, List.foldl_append, ih (by omega)]
      simp only [List.filterMap_cons, List.filterMap_nil, List.getElem?_eq_getElem lt,
        List.getElem?_eq_getElem ltR, List.foldl_cons, List.foldl_nil, stepSpecIo, cidDiv, owDiv,
        List.take_succ_eq_append_getElem lt, List.map_append, List.map_singleton, List.append_assoc]
      congr 1; omega
  have full := step outputs.length (Nat.le_refl _)
  rw [List.take_length] at full
  exact full

private theorem fold_coordinators (q : SpecIo) (coordRoots : List Digest) :
    (coordinatorRecords coordRoots).foldl stepSpecIo q =
      { q with coordCursor := (coordRoots.length : Int) + q.coordCursor } := by
  unfold coordinatorRecords
  generalize hk : coordRoots.length = n
  have bound : n ≤ coordRoots.length := hk.ge
  clear hk
  induction n with
  | zero => simp
  | succ n ih =>
    have lt : n < coordRoots.length := bound
    rw [List.range_succ, List.filterMap_append, List.foldl_append, ih lt.le]
    simp only [List.filterMap_cons, List.filterMap_nil, List.getElem?_eq_getElem lt,
      Option.map_some, List.foldl_cons, List.foldl_nil, stepSpecIo]
    congr 1; omega

private theorem fold_statementRecords (stmt : VerifierStatement) (roots : VerifierRoots)
    (valid : ValidStatement stmt roots) :
    (statementRecords stmt roots).foldl stepSpecIo emptySpecIo =
      { inputs := (toSpecStatement stmt).inputs
        inputTokens := stmt.inputTokens.map fun tok => decodeValue tok.storage
        entry := some (toSpecStatement stmt).entry
        outputs := (toSpecStatement stmt).outputs
        outputTokens := (toSpecStatement stmt).output_tokens
        cursor := (roots.utxos.length : Int) + (stmt.outputTokens.length : Int)
        coordCursor := (roots.coordinators.length : Int) + 1
        finished := true } := by
  have uInB : stmt.inputs.length < 2^32 := by
    have := valid.inputsLeUtxos; have := valid.utxoBound; omega
  have tInB : stmt.inputTokens.length < 2^32 := by
    have := valid.inputTokensLeOutputs; have := valid.tokenBound; omega
  have uOutB : roots.utxos.length < 2^32 := by have := valid.utxoBound; omega
  have tOutB : stmt.outputTokens.length < 2^32 := by have := valid.tokenBound; omega
  unfold statementRecords
  simp only [List.foldl_append]
  rw [fold_inputUtxos _ _ uInB, fold_inputTokens _ _ tInB]
  simp only [List.foldl_cons, List.foldl_nil, stepSpecIo, decodeRecordIdentity_encodeMethodF,
    decodeEntryIds_encodeEntryIdsF]
  rw [fold_utxoOutputs _ _ _ uOutB valid.outputsSorted valid.outputsBounded,
    fold_tokenOutputs _ _ _ valid.tokenRootsLen tOutB valid.outputTokensIndexed,
    fold_coordinators]
  simp [emptySpecIo, toSpecStatement]

/-! ### Lean `transaction_statement`, `TransactionComplete` and main theorem -/

private theorem validFour (f : Nat → Int)
    (bounds : ∀ i : Fin 4, -FIELD_HALF ≤ f i ∧ f i ≤ FIELD_HALF) :
    valid_value ((List.range 4).map f) = true := by
  change valid_value [f 0, f 1, f 2, f 3] = true
  simp [valid_value]
  exact ⟨bounds 0, bounds 1, bounds 2, bounds 3⟩

private theorem valid_decodeValue (v : Value4) : valid_value (decodeValue v) = true := by
  unfold decodeValue
  apply validFour
  intro i
  split
  · have bound := (v i).isLt
    unfold Operands.centered FIELD_HALF Params.v1Modulus at *
    split <;> omega
  · exact absurd i.isLt ‹_›

private theorem utxoRecord_last_in_statement (stmt : VerifierStatement) (roots : VerifierRoots)
    (pos : 0 < roots.utxos.length) :
    let i := roots.utxos.length - 1
    (∃ st r, IoRecord.output (packCidF (.Utxo (i : Int))) st r ∈ statementRecords stmt roots) ∨
    (∃ r, IoRecord.consumed (packCidF (.Utxo (i : Int))) r ∈ statementRecords stmt roots) := by
  intro i
  have lt : i < roots.utxos.length := by omega
  have inRange : i ∈ List.range roots.utxos.length := List.mem_range.mpr lt
  have inStmt : ∀ r ∈ utxoOutputRecords stmt.outputs roots.utxos, r ∈ statementRecords stmt roots := by
    intro r hr
    unfold statementRecords
    exact List.mem_append_left _ (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ hr)))
  cases hf : stmt.outputs.find? (fun o => o.utxo.toNat == i) with
  | some out =>
    refine .inl ⟨out.storage, roots.utxos[i]'lt, inStmt _ ?_⟩
    unfold utxoOutputRecords
    refine List.mem_flatMap.mpr ⟨i, inRange, ?_⟩
    simp [List.getElem?_eq_getElem lt, hf]
  | none =>
    refine .inr ⟨roots.utxos[i]'lt, inStmt _ ?_⟩
    unfold utxoOutputRecords
    refine List.mem_flatMap.mpr ⟨i, inRange, ?_⟩
    simp [List.getElem?_eq_getElem lt, hf]

private theorem tokenRecord_last_in_statement (stmt : VerifierStatement) (roots : VerifierRoots)
    (valid : ValidStatement stmt roots) (pos : 0 < stmt.outputTokens.length) :
    let k := stmt.outputTokens.length - 1
    ∃ ow st r, IoRecord.outputToken (packCidF (.Token (k : Int))) ow st r ∈ statementRecords stmt roots := by
  intro k
  have lt : k < stmt.outputTokens.length := by omega
  have ltR : k < roots.tokens.length := by have := valid.tokenRootsLen; omega
  have inRange : k ∈ List.range stmt.outputTokens.length := List.mem_range.mpr lt
  have tokIdx := valid.outputTokensIndexed k lt
  refine ⟨packCidF (.Utxo ((stmt.outputTokens[k]'lt).owner.toNat : Int)),
    (stmt.outputTokens[k]'lt).storage, roots.tokens[k]'ltR, ?_⟩
  unfold statementRecords
  apply List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ ?_))
  unfold tokenOutputRecords
  refine List.mem_filterMap.mpr ⟨k, inRange, ?_⟩
  simp [List.getElem?_eq_getElem lt, List.getElem?_eq_getElem ltR, tokIdx]

/-- Once the records agree, refinement and completion use no compression hypotheses. -/
theorem refinementOfRecords {output : List F} {final : MemoryState}
    {rows : List circuit.Assignment}
    (methods : List MethodHash) (stmt : VerifierStatement) (roots : VerifierRoots)
    (small : methods.length < ProtogaLattice.Params.v1Modulus)
    (unique : methods.Nodup)
    (valid : ValidStatement stmt roots)
    (run : circuit.ValidRun (initialCarried methods.length) output
      (initialMemory methods stmt.signers (statementOwners stmt)) final rows)
    (recsEq : rows.filterMap rowIoRecord = statementRecords stmt roots) :
    ValidTransactionIds rows ∧
      ∃ t, Steps MatchingStep
          (initialTransaction (statementOwners stmt) stmt.signers) (eventRows rows) t ∧
        Represents (registers output) final t ∧
        WellFormed t ∧
        Preloaded final t.tx_signers ∧
        RootsComplete roots t ∧
        Starstream.transaction_statement t = some (toSpecStatement stmt) ∧
        TransactionComplete t := by
  have ids := validIdsOfRecords run valid recsEq
  have fresh := Proof.initialFresh (statementOwners stmt) stmt.signers
  have preload := Proof.initialPreloaded methods stmt.signers (statementOwners stmt)
  have rep₀ := Proof.initialRepresented methods stmt.signers (statementOwners stmt) small unique
  obtain ⟨t, steps, repOut, wfOut, signersEnd, tracked⟩ := walkTracked rows run.1 run.2.1 run.2.2.2.1
    (BoundaryReplay.replayRows.mpr run.2.2.2.2)
    (fun w hw => (run.2.2.1 w hw).1) ids
    (fun _ hw active => SignerBridge.signerMember run hw active preload)
    rep₀ (.initial fresh) (initialTracked (statementOwners stmt) stmt.signers)
  rw [List.nil_append, recsEq] at tracked
  have preloadOut := signersEnd ▸
    SignerBridge.preloadPreserved (BoundaryReplay.replayRows.mpr run.2.2.2.2) preload
  have ioEq := tracked.io.trans (fold_statementRecords stmt roots valid)
  have inputsEq : t.tx_inputs = (toSpecStatement stmt).inputs :=
    congrArg SpecIo.inputs ioEq
  have inTokStorages : t.input_tokens.map (·.storage) =
      stmt.inputTokens.map (fun tok => decodeValue tok.storage) :=
    congrArg SpecIo.inputTokens ioEq
  have entryEq : t.tx_entry = some (toSpecStatement stmt).entry :=
    congrArg SpecIo.entry ioEq
  have outputsEq : t.tx_outputs = (toSpecStatement stmt).outputs :=
    congrArg SpecIo.outputs ioEq
  have outTokensEq : t.output_tokens = (toSpecStatement stmt).output_tokens :=
    congrArg SpecIo.outputTokens ioEq
  have cursorEq : t.output_cursor = (roots.utxos.length : Int) + (stmt.outputTokens.length : Int) :=
    congrArg SpecIo.cursor ioEq
  have finBool : (t.tx_phase == .Finished) = true :=
    congrArg SpecIo.finished ioEq
  have phaseFin : t.tx_phase = .Finished := by
    revert finBool; cases t.tx_phase <;> decide
  have inTokLen : t.input_tokens.length = stmt.inputTokens.length := by
    have := congrArg List.length inTokStorages
    simpa using this
  have ownersLen : (statementOwners stmt).length = stmt.inputTokens.length := by
    simp [statementOwners]
  have inputTokensFull : t.input_tokens =
      stmt.inputTokens.map (fun tok =>
        { owner := some (tok.owner.toNat : Int), storage := decodeValue tok.storage }) := by
    apply List.ext_getElem (by simp [inTokLen])
    intro k hk₁ hk₂
    have hkStmt : k < stmt.inputTokens.length := by simpa using hk₂
    have hkOw : k < (statementOwners stmt).length := by rw [ownersLen]; exact hkStmt
    have owK := tracked.tokenOwners k hk₁
    split at owK
    swap
    · exact absurd hkOw ‹_›
    simp only [statementOwners, List.getElem_map] at owK
    have stK : (t.input_tokens[k]'hk₁).storage = decodeValue (stmt.inputTokens[k]'hkStmt).storage := by
      have h := congrArg (fun l => l[k]?) inTokStorages
      simp only [List.getElem?_map, List.getElem?_eq_getElem hk₁, List.getElem?_eq_getElem hkStmt,
        Option.map_some, Option.some.injEq] at h
      exact h
    cases elem : t.input_tokens[k]'hk₁
    simp only [elem] at owK stK
    simp [owK, stK]
  have obsEq : Starstream.transaction_statement t = some (toSpecStatement stmt) := by
    have loaded (xs : List VerifierInputToken) :
        (xs.map (fun tok => ({ owner := some (tok.owner.toNat : Int), storage := decodeValue tok.storage } : LoadedToken))).mapM
          (fun token => do pure ({ owner := ← token.owner, storage := token.storage } : InputToken)) =
        some (xs.map fun tok => { owner := (tok.owner.toNat : Int), storage := decodeValue tok.storage }) := by
      induction xs with
      | nil => rfl
      | cons x tl ih =>
        rw [List.map_cons, List.mapM_cons, ih]
        rfl
    unfold Starstream.transaction_statement
    rw [entryEq, inputTokensFull, inputsEq, outputsEq, outTokensEq, tracked.signersEq]
    simp only [loaded]
    rfl
  have nextUtxoNonneg : 0 ≤ t.next_utxo_id := by
    rw [← repOut.nextUtxo]; exact Int.natCast_nonneg _
  have nextTokNonneg : 0 ≤ t.next_token_id := by
    rw [← repOut.tokens.allocator]; exact Int.natCast_nonneg _
  have utxoGe : (roots.utxos.length : Int) ≤ t.next_utxo_id := by
    by_cases h0 : roots.utxos.length = 0
    · rw [h0]; exact nextUtxoNonneg
    · have pos : 0 < roots.utxos.length := Nat.pos_of_ne_zero h0
      have cidDiv : (packCidF (.Utxo ((roots.utxos.length - 1 : Nat) : Int))).val / 4 =
          roots.utxos.length - 1 := by
        rw [packCidF_utxo (by have := valid.utxoBound; omega)]; omega
      rcases utxoRecord_last_in_statement stmt roots pos with ⟨st, r, hm⟩ | ⟨r, hm⟩
      · have hlt := tracked.utxoOutBound _ _ _ hm
        rw [cidDiv] at hlt; omega
      · have hlt := tracked.utxoConsBound _ _ hm
        rw [cidDiv] at hlt; omega
  have tokGe : (stmt.outputTokens.length : Int) ≤ t.next_token_id := by
    by_cases h0 : stmt.outputTokens.length = 0
    · rw [h0]; exact nextTokNonneg
    · have pos : 0 < stmt.outputTokens.length := Nat.pos_of_ne_zero h0
      have cidDiv : (packCidF (.Token ((stmt.outputTokens.length - 1 : Nat) : Int))).val / 4 =
          stmt.outputTokens.length - 1 := by
        rw [packCidF_token (by have := valid.tokenBound; omega)]; omega
      obtain ⟨ow, st, r, hm⟩ := tokenRecord_last_in_statement stmt roots valid pos
      have hlt := tracked.tokenOutBound _ _ _ _ hm
      rw [cidDiv] at hlt; omega
  obtain ⟨outputsDone, coordsDone⟩ := tracked.finishedScan phaseFin
  have sumEq := outputsDone.symm.trans cursorEq
  have inventory : RootsComplete roots t := {
    utxos := by omega
    tokens := by rw [valid.tokenRootsLen]; omega
    coordinators := (congrArg SpecIo.coordCursor ioEq).symm.trans coordsDone }
  have tokCountEq : t.next_token_id = Slots.length t.output_tokens := by
    rw [outTokensEq]
    simp only [toSpecStatement, Slots.length, List.length_map]
    omega
  have complete : TransactionComplete t := by
    simp only [TransactionComplete, transaction_complete, Bool.and_eq_true, beq_iff_eq,
      List.all_eq_true, List.any_eq_true]
    refine ⟨⟨⟨⟨tokCountEq, ?_⟩, ?_⟩, ?_⟩, phaseFin⟩
    · rw [tracked.preloaded, ownersLen, inTokLen]
    · rw [inputTokensFull, inputsEq]
      intro tok mem
      obtain ⟨v, hv, rfl⟩ := List.mem_map.mp mem
      have bound := valid.inputTokenOwners _ hv
      simp [toSpecStatement, bound]
    · rw [outTokensEq, outputsEq]
      rintro ⟨out, i⟩ mem
      have hit := List.mk_mem_zipIdx_iff_getElem?.mp mem
      simp only [toSpecStatement, List.getElem?_map, Option.map_eq_some_iff] at hit
      obtain ⟨tok, ht, rfl⟩ := hit
      obtain ⟨bound, rfl⟩ := List.getElem?_eq_some_iff.mp ht
      have tokIdx := valid.outputTokensIndexed i bound
      obtain ⟨outUtxo, outMem, owMatch⟩ := valid.outputTokenOwners _ (List.getElem_mem bound)
      refine ⟨⟨by simpa using tokIdx, valid_decodeValue _⟩, ?_⟩
      exact ⟨_, List.mem_map_of_mem outMem, by simp [owMatch]⟩
  exact ⟨ids, t, steps, repOut, wfOut, preloadOut, inventory, obsEq, complete⟩

theorem verifiedTransactionRefinement {compress : Compress} {output : List F} {final : MemoryState}
    {rows : List circuit.Assignment}
    (methods : List MethodHash) (stmt : VerifierStatement) (roots : VerifierRoots)
    (small : methods.length < ProtogaLattice.Params.v1Modulus)
    (unique : methods.Nodup)
    (valid : ValidStatement stmt roots)
    (run : circuit.ValidRun (initialCarried methods.length) output
      (initialMemory methods stmt.signers (statementOwners stmt)) final rows)
    (compressionCorrect : ∀ w ∈ rows, ImplementsCompression compress w)
    (committed : ioDigest output = transactionCommitment compress stmt roots) :
    IoHashBreak compress rows stmt roots ∨
      (ValidTransactionIds rows ∧
        rows.filterMap rowIoRecord = statementRecords stmt roots ∧
        RootsMatch compress rows roots ∧
        ∃ t, Steps MatchingStep
            (initialTransaction (statementOwners stmt) stmt.signers) (eventRows rows) t ∧
          Represents (registers output) final t ∧
          WellFormed t ∧
          Preloaded final t.tx_signers ∧
          RootsComplete roots t ∧
          Starstream.transaction_statement t = some (toSpecStatement stmt) ∧
          TransactionComplete t) := by
  have chainEq := IoRows.runIoChain run compressionCorrect
  rw [initialIo, committed] at chainEq
  rcases records_eq_or_break chainEq.symm with recsEq | brk
  swap
  · exact .inl brk
  right
  obtain ⟨ids, result⟩ := refinementOfRecords methods stmt roots small unique valid run recsEq
  have rootsEq := rootsMatchOfRecords methods stmt roots valid run compressionCorrect recsEq
  exact ⟨ids, recsEq, rootsEq, result⟩

end TraceRefinement.Proof
