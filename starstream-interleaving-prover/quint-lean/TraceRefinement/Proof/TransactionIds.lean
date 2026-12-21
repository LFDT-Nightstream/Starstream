import TraceRefinement.Proof.Basic

/-! Derive the entry IDs and output token owners required by the row proofs from
equality of the trace and statement IO records. -/

open Veil StarstreamCircuit lean_bridge IoRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (column word)
open PGLApplication (F)
open SignerBridge (Preloaded)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

/-! ### Initial carried IO digest and registers -/

private def carriedCols : List Nat := (circuit.continuity.flatMap (·.links)).map Prod.snd
private def carriedPairs : List (Nat × Nat) := carriedCols.zip InitialState.emptyDictionary

private theorem initialCarried_zero_at (n col : Nat)
    (lt : carriedCols.idxOf col < carriedPairs.length)
    (neLen : (carriedPairs[carriedCols.idxOf col]'lt).1 ≠ InitialState.dictionaryLengthColumn)
    (zero : (carriedPairs[carriedCols.idxOf col]'lt).2 = 0) :
    (initialCarried n)[carriedCols.idxOf col]! = 0 := by
  let f (p : Nat × Nat) : F :=
    if p.1 = InitialState.dictionaryLengthColumn then Fin.ofNat _ n else Fin.ofNat _ p.2
  change (carriedPairs.map f)[carriedCols.idxOf col]! = 0
  have ltMap : carriedCols.idxOf col < (carriedPairs.map f).length := by simpa using lt
  rw [getElem!_pos (carriedPairs.map f) (carriedCols.idxOf col) ltMap, List.getElem_map]
  dsimp only [f]
  rw [ite_eq_right (fun h => neLen h), zero]
  rfl

theorem initialIo (n : Nat) : ioDigest (initialCarried n) = IoRows.zeroDigest := by
  funext i
  fin_cases i <;>
    exact initialCarried_zero_at n _ (by decide) (by decide) (by decide)

private theorem initialPhaseZero (n : Nat) : (registers (initialCarried n)).txPhase = 0 := by
  have h := initialCarried_zero_at n (column "COL_TX_PHASE_BEFORE") (by decide) (by decide) (by decide)
  exact congrArg (fun x : F => (x.val : Int)) h

private theorem initialNextUtxoZero (n : Nat) : (registers (initialCarried n)).nextUtxo = 0 := by
  have h := initialCarried_zero_at n (column "COL_NEXT_UTXO_ID_BEFORE") (by decide) (by decide) (by decide)
  exact congrArg (fun x : F => (x.val : Int)) h

private theorem initialNextTokenZero (n : Nat) : (registers (initialCarried n)).nextToken = 0 := by
  have h := initialCarried_zero_at n (column "COL_NEXT_TOKEN_ID_BEFORE") (by decide) (by decide) (by decide)
  exact congrArg (fun x : F => (x.val : Int)) h

/-! ### Boundary coroutine ID constraints and selector inversion -/

section BoundaryHelpers
open RangeRows ExecutionRows

private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

private theorem selected_of_active {op : ExecutionRows.Opcode} {w : circuit.Assignment}
    (satisfied : circuit.Sat w) (on : circuit.env w op.selector = 1) : ExecutionRows.Selected op w := by
  obtain ⟨c, _, sel⟩ := ExecutionRows.oneHot satisfied
  have mem : op.selector ∈ ExecutionRows.selectors := by cases op <;> decide
  have eq := (sel op.selector mem).symm.trans on
  by_cases h : op.selector = c
  · subst h; exact sel
  · rw [ite_eq_right (fun hc => h hc)] at eq; exact absurd eq (by decide)

private theorem mem_eventOpcodes (op : ExecutionRows.Opcode) : op ∈ ExecutionRows.eventOpcodes := by
  cases op <;> decide

private theorem opcode_of_selector {a b : ExecutionRows.Opcode} (same : a.selector = b.selector) : a = b := by
  have inj : ∀ x ∈ ExecutionRows.eventOpcodes, ∀ y ∈ ExecutionRows.eventOpcodes, x.selector = y.selector → x = y := by decide
  exact inj a (mem_eventOpcodes a) b (mem_eventOpcodes b) same

theorem matched_event {w : circuit.Assignment} {op : ExecutionRows.Opcode} {ev : lean_bridge.Event}
    (sel : ExecutionRows.Selected op w) (m : MatchesEvent w ev) : ev = rowEvent w op := by
  obtain ⟨op', on, rfl⟩ := m
  have inSel : op'.selector ∈ ExecutionRows.selectors := by cases op' <;> decide
  rw [sel op'.selector inSel] at on
  by_cases h : op'.selector = op.selector
  · rw [opcode_of_selector h]
  · rw [ite_eq_right (fun hc => h hc)] at on; exact absurd on (by decide)

theorem utxoLoadBoundary {w : circuit.Assignment}
    (sel : ExecutionRows.Selected .setStorage w) (satisfied : circuit.Sat w)
    (on : circuit.env w StorageRows.utxo = 1) :
    word w (column "COL_BOUNDARY_COROUTINE_ID") = 4 * word w (column "COL_NEXT_UTXO_ID_BEFORE") + 1 := by
  have g : (⟨varLC StorageRows.utxo,
      ⟨-1, [(column "COL_BOUNDARY_COROUTINE_ID", 1), (column "COL_NEXT_UTXO_ID_BEFORE", -4)]⟩,
      k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := exported sel satisfied 1 rows1
  have h : (⟨k 1,
      ⟨-1, [(column "COL_BOUNDARY_COROUTINE_ID", 1), (column "COL_NEXT_UTXO_ID_BEFORE", -4)]⟩,
      k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    simpa [Row.holds_bilinear, k, varLC, lc, Lin.eval, on] using g
  simp [Row.holds_bilinear, k, Lin.eval] at h
  have eqn : circuit.env w (column "COL_BOUNDARY_COROUTINE_ID") =
      4 * circuit.env w (column "COL_NEXT_UTXO_ID_BEFORE") + 1 :=
    solveTarget _ _ 1 h
  have bound := nextUtxoBound satisfied
  unfold word
  rw [eqn]
  simp only [Fin.val_add, Fin.val_mul]
  change ((((4 * _) % Params.v1Modulus + 1) % Params.v1Modulus : Nat) : Int) = _
  unfold Params.v1Modulus
  omega

theorem tokenLoadBoundary {w : circuit.Assignment}
    (sel : ExecutionRows.Selected .setStorage w) (satisfied : circuit.Sat w)
    (on : circuit.env w StorageRows.token = 1) :
    word w (column "COL_BOUNDARY_COROUTINE_ID") = 4 * word w (column "COL_NEXT_TOKEN_ID_BEFORE") + 2 :=
  (wordEq (column "COL_EVENT_OWNER") (column "COL_BOUNDARY_COROUTINE_ID")
    (exported sel satisfied 1 rows1)).symm.trans (StorageRows.tokenEventOwner sel satisfied on)

theorem utxoOutputBoundary {op : ExecutionRows.Opcode} {w : circuit.Assignment}
    (which : OutputRows.scansUtxo op) (sel : ExecutionRows.Selected op w) (satisfied : circuit.Sat w) :
    word w (column "COL_BOUNDARY_COROUTINE_ID") = 4 * word w OutputRows.cursor + 1 := by
  have h : (⟨k 1, ⟨-1, [(column "COL_BOUNDARY_COROUTINE_ID", 1), (OutputRows.cursor, -4)]⟩,
      k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases which with rfl | rfl <;> exact exported sel satisfied 1 rows1
  simp [Row.holds_bilinear, k, Lin.eval] at h
  have eqn : circuit.env w (column "COL_BOUNDARY_COROUTINE_ID") =
      4 * circuit.env w OutputRows.cursor + 1 :=
    solveTarget _ _ 1 h
  have ltAlloc := OutputRows.allocated which sel satisfied
  have allocBound := nextUtxoBound satisfied
  unfold word at ltAlloc ⊢
  rw [eqn]
  simp only [Fin.val_add, Fin.val_mul]
  change ((((4 * _) % Params.v1Modulus + 1) % Params.v1Modulus : Nat) : Int) = _
  unfold Params.v1Modulus
  omega

theorem tokenOutputBoundary {w : circuit.Assignment}
    (sel : ExecutionRows.Selected .getTokenStorage w) (satisfied : circuit.Sat w) :
    word w (column "COL_BOUNDARY_COROUTINE_ID") =
      4 * (word w OutputRows.cursor - word w (column "COL_NEXT_UTXO_ID_BEFORE")) + 2 :=
  (wordEq (column "COL_EVENT_OWNER") (column "COL_BOUNDARY_COROUTINE_ID")
    (exported sel satisfied 1 rows1)).symm.trans (OutputRows.getTokenStorage sel satisfied).2.2.1

end BoundaryHelpers

theorem packCidF_utxo {i : Nat} (hi : i < 2^32) :
    (packCidF (.Utxo (i : Int))).val = 4 * i + 1 := by
  unfold packCidF coroutineCode Encoding.packCoroutine Encoding.CoroutineKind.Utxo
  have eq : (4 * (i : Int) + 1).toNat = 4 * i + 1 := by omega
  rw [eq]
  exact Nat.mod_eq_of_lt (by unfold Params.v1Modulus; omega)

theorem packCidF_token {i : Nat} (hi : i < 2^32) :
    (packCidF (.Token (i : Int))).val = 4 * i + 2 := by
  unfold packCidF coroutineCode Encoding.packCoroutine Encoding.CoroutineKind.Token
  have eq : (4 * (i : Int) + 2).toNat = 4 * i + 2 := by omega
  rw [eq]
  exact Nat.mod_eq_of_lt (by unfold Params.v1Modulus; omega)

/-! ### Discharging `ValidTransactionIds` from `statementRecords` -/

private def isEntry : IoRecord → Bool
  | .entry _ _ _ => true
  | _ => false

private def isUtxoInput : IoRecord → Bool
  | .input cid _ => cid.val % 4 == 1
  | _ => false

private def isTokenInput : IoRecord → Bool
  | .input cid _ => cid.val % 4 == 2
  | _ => false

private theorem noEntry_inputUtxos (inputs : List VerifierInputUtxo) :
    ∀ r ∈ inputUtxoRecords inputs, isEntry r = false := by
  intro r hr
  unfold inputUtxoRecords at hr
  obtain ⟨i, _, hmem⟩ := List.mem_flatMap.mp hr
  cases h : inputs[i]? with
  | none => simp [h] at hmem
  | some inp =>
    simp only [h] at hmem
    rcases List.mem_cons.mp hmem with rfl | hm
    · rfl
    · obtain ⟨_, _, rfl⟩ := List.mem_map.mp hm; rfl

private theorem noEntry_inputTokens (tokens : List VerifierInputToken) :
    ∀ r ∈ inputTokenRecords tokens, isEntry r = false := by
  intro r hr
  unfold inputTokenRecords at hr
  obtain ⟨i, _, hmem⟩ := List.mem_filterMap.mp hr
  cases h : tokens[i]? <;> simp [h] at hmem
  subst hmem; rfl

private theorem noEntry_utxoOutputs (outputs : List VerifierOutputUtxo) (roots : List Digest) :
    ∀ r ∈ utxoOutputRecords outputs roots, isEntry r = false := by
  intro r hr
  unfold utxoOutputRecords at hr
  obtain ⟨i, _, hmem⟩ := List.mem_flatMap.mp hr
  cases h : roots[i]? with
  | none => simp [h] at hmem
  | some root =>
    simp only [h] at hmem
    cases hf : outputs.find? (fun o => o.utxo.toNat == i) with
    | none =>
      simp only [hf, List.mem_singleton] at hmem
      subst hmem; rfl
    | some out =>
      simp only [hf] at hmem
      rcases List.mem_cons.mp hmem with rfl | hm
      · rfl
      · obtain ⟨_, _, rfl⟩ := List.mem_map.mp hm; rfl

private theorem noEntry_tokenOutputs (outputs : List VerifierOutputToken) (roots : List Digest) :
    ∀ r ∈ tokenOutputRecords outputs roots, isEntry r = false := by
  intro r hr
  unfold tokenOutputRecords at hr
  obtain ⟨i, _, hmem⟩ := List.mem_filterMap.mp hr
  cases h₁ : outputs[i]? <;> cases h₂ : roots[i]? <;> simp [h₁, h₂] at hmem
  subst hmem; rfl

private theorem noEntry_coordinators (roots : List Digest) :
    ∀ r ∈ coordinatorRecords roots, isEntry r = false := by
  intro r hr
  unfold coordinatorRecords at hr
  obtain ⟨i, _, hmem⟩ := List.mem_filterMap.mp hr
  cases h : roots[i]? <;> simp [h] at hmem
  subst hmem; rfl

private theorem countP_false_of_forall {α : Type} (p : α → Bool) (xs : List α)
    (h : ∀ x ∈ xs, p x = false) : xs.countP p = 0 :=
  List.countP_eq_zero.mpr fun x hx => by simp [h x hx]

private theorem unique_split {α : Type} (p : α → Bool) {l₁ r₁ l₂ r₂ : List α} {x₁ x₂ : α}
    (hl₁ : ∀ a ∈ l₁, p a = false) (hx₁ : p x₁ = true)
    (hl₂ : ∀ a ∈ l₂, p a = false) (hx₂ : p x₂ = true)
    (eq : l₁ ++ x₁ :: r₁ = l₂ ++ x₂ :: r₂) :
    l₁ = l₂ ∧ x₁ = x₂ ∧ r₁ = r₂ := by
  induction l₁ generalizing l₂ with
  | nil =>
    cases l₂ with
    | nil => simpa using eq
    | cons b l₂' =>
      simp only [List.nil_append, List.cons_append, List.cons.injEq] at eq
      have hb := hl₂ b List.mem_cons_self
      rw [← eq.1, hx₁] at hb
      cases hb
  | cons a l₁' ih =>
    cases l₂ with
    | nil =>
      simp only [List.cons_append, List.nil_append, List.cons.injEq] at eq
      have ha := hl₁ a List.mem_cons_self
      rw [eq.1, hx₂] at ha
      cases ha
    | cons b l₂' =>
      simp only [List.cons_append, List.cons.injEq] at eq
      obtain ⟨rfl, rest⟩ := eq
      obtain ⟨rfl, rfl, rfl⟩ := ih (fun z hz => hl₁ z (List.mem_cons_of_mem _ hz))
        (fun z hz => hl₂ z (List.mem_cons_of_mem _ hz)) rest
      exact ⟨rfl, rfl, rfl⟩

private theorem countInputs_utxos (inputs : List VerifierInputUtxo) (bound : inputs.length < 2^32) :
    (inputUtxoRecords inputs).countP isUtxoInput = inputs.length ∧
    (inputUtxoRecords inputs).countP isTokenInput = 0 := by
  have step : ∀ k ≤ inputs.length,
      ((List.range k).flatMap fun (i : Nat) =>
        match inputs[i]? with
        | some inp =>
          IoRecord.input (packCidF (.Utxo (i : Int))) inp.storage ::
            inp.methods.map (fun m => .inputMethod (encodeMethodF m))
        | none => []).countP isUtxoInput = k ∧
      ((List.range k).flatMap fun (i : Nat) =>
        match inputs[i]? with
        | some inp =>
          IoRecord.input (packCidF (.Utxo (i : Int))) inp.storage ::
            inp.methods.map (fun m => .inputMethod (encodeMethodF m))
        | none => []).countP isTokenInput = 0 := by
    intro k hk
    induction k with
    | zero => exact ⟨rfl, rfl⟩
    | succ k ih =>
      obtain ⟨ih₁, ih₂⟩ := ih (by omega)
      have lt : k < inputs.length := by omega
      have cidVal := packCidF_utxo (i := k) (by omega)
      have uTrue : isUtxoInput (.input (packCidF (.Utxo (k : Int))) (inputs[k]'lt).storage) = true := by
        simp [isUtxoInput, cidVal]
      have tFalse : isTokenInput (.input (packCidF (.Utxo (k : Int))) (inputs[k]'lt).storage) = false := by
        simp [isTokenInput, cidVal]
      have mU : ((inputs[k]'lt).methods.map (fun m => IoRecord.inputMethod (encodeMethodF m))).countP isUtxoInput = 0 :=
        countP_false_of_forall _ _ fun r hr => by obtain ⟨_, _, rfl⟩ := List.mem_map.mp hr; rfl
      have mT : ((inputs[k]'lt).methods.map (fun m => IoRecord.inputMethod (encodeMethodF m))).countP isTokenInput = 0 :=
        countP_false_of_forall _ _ fun r hr => by obtain ⟨_, _, rfl⟩ := List.mem_map.mp hr; rfl
      rw [List.range_succ, List.flatMap_append]
      simp [List.countP_append, ih₁, ih₂, List.getElem?_eq_getElem lt, uTrue, tFalse, mU, mT]
  exact step inputs.length (Nat.le_refl _)

private theorem countInputs_tokens (tokens : List VerifierInputToken) (bound : tokens.length < 2^32) :
    (inputTokenRecords tokens).countP isUtxoInput = 0 ∧
    (inputTokenRecords tokens).countP isTokenInput = tokens.length := by
  have step : ∀ k ≤ tokens.length,
      ((List.range k).filterMap fun (i : Nat) =>
        tokens[i]?.map fun tok => IoRecord.input (packCidF (.Token (i : Int))) tok.storage).countP isUtxoInput = 0 ∧
      ((List.range k).filterMap fun (i : Nat) =>
        tokens[i]?.map fun tok => IoRecord.input (packCidF (.Token (i : Int))) tok.storage).countP isTokenInput = k := by
    intro k hk
    induction k with
    | zero => exact ⟨rfl, rfl⟩
    | succ k ih =>
      obtain ⟨ih₁, ih₂⟩ := ih (by omega)
      have lt : k < tokens.length := by omega
      have cidVal := packCidF_token (i := k) (by omega)
      have uFalse : isUtxoInput (.input (packCidF (.Token (k : Int))) (tokens[k]'lt).storage) = false := by
        simp [isUtxoInput, cidVal]
      have tTrue : isTokenInput (.input (packCidF (.Token (k : Int))) (tokens[k]'lt).storage) = true := by
        simp [isTokenInput, cidVal]
      rw [List.range_succ, List.filterMap_append]
      simp [List.countP_append, ih₁, ih₂, List.getElem?_eq_getElem lt, uFalse, tTrue]
  exact step tokens.length (Nat.le_refl _)

private theorem loadingRowCounts {z : circuit.Assignment}
    (satisfied : circuit.Sat z)
    (phaseIn : (registers (circuit.stateIn z)).txPhase = 0)
    (noEntry : ∀ r, rowIoRecord z = some r → isEntry r = false) :
    (registers (circuit.stateOut z)).txPhase = 0 ∧
    (registers (circuit.stateOut z)).nextUtxo =
      (registers (circuit.stateIn z)).nextUtxo + (([z].filterMap rowIoRecord).countP isUtxoInput : Int) ∧
    (registers (circuit.stateOut z)).nextToken =
      (registers (circuit.stateIn z)).nextToken + (([z].filterMap rowIoRecord).countP isTokenInput : Int) := by
  have covered : ∀ c ∈ ExecutionRows.selectors, c = ExecutionRows.paddingSelector ∨
      c ∈ ExecutionRows.eventOpcodes.map ExecutionRows.Opcode.selector := by decide
  obtain ⟨c, mem, sel⟩ := ExecutionRows.oneHot satisfied
  by_cases pad : c = ExecutionRows.paddingSelector
  · subst c
    rw [Padding.carried sel satisfied, List.filterMap_cons, List.filterMap_nil, IoRows.rowIoRecord_padding sel]
    simp [phaseIn]
  · obtain ⟨op, _, rfl⟩ := List.mem_map.mp ((covered c mem).resolve_left pad)
    rw [registersIn] at phaseIn
    change word z (column "COL_TX_PHASE_BEFORE") = 0 at phaseIn
    by_cases exec : op.isExecution = true
    · exfalso
      have run := (ExecutionRows.rowRunning sel satisfied exec).1
      omega
    · rw [registersOut, registersIn]
      change word z (column "COL_TX_PHASE_AFTER") = 0 ∧
        word z (column "COL_NEXT_UTXO_ID_AFTER") = word z (column "COL_NEXT_UTXO_ID_BEFORE") + _ ∧
        word z (column "COL_NEXT_TOKEN_ID_AFTER") = word z (column "COL_NEXT_TOKEN_ID_BEFORE") + _
      cases op with
      | setStorage =>
        rw [List.filterMap_cons, List.filterMap_nil, IoRows.rowIoRecord_selected sel]
        dsimp only [IoRows.opIoRecord]
        have txOut := (StorageRows.loading sel satisfied).2.1.trans phaseIn
        obtain ⟨uStep, tStep⟩ := StorageRows.allocators sel satisfied
        rcases StorageRows.kind sel satisfied with ⟨uOn, tOff⟩ | ⟨uOff, tOn⟩
        · have cidEq := utxoLoadBoundary sel satisfied uOn
          have mod4 : (circuit.env z (column "COL_BOUNDARY_COROUTINE_ID")).val % 4 = 1 := by
            unfold word at cidEq; omega
          have hu : word z StorageRows.utxo = 1 := congrArg (fun x : F => (x.val : Int)) uOn
          have ht : word z StorageRows.token = 0 := congrArg (fun x : F => (x.val : Int)) tOff
          simp [isUtxoInput, isTokenInput, mod4, txOut, uStep, hu, tStep, ht]
        · have cidEq := tokenLoadBoundary sel satisfied tOn
          have mod4 : (circuit.env z (column "COL_BOUNDARY_COROUTINE_ID")).val % 4 = 2 := by
            unfold word at cidEq; omega
          have hu : word z StorageRows.utxo = 0 := congrArg (fun x : F => (x.val : Int)) uOff
          have ht : word z StorageRows.token = 1 := congrArg (fun x : F => (x.val : Int)) tOn
          simp [isUtxoInput, isTokenInput, mod4, txOut, uStep, hu, tStep, ht]
      | preloadMethod =>
        rw [List.filterMap_cons, List.filterMap_nil, IoRows.rowIoRecord_selected sel]
        dsimp only [IoRows.opIoRecord]
        simp only [List.countP_cons, List.countP_nil, isUtxoInput, isTokenInput]
        exact ⟨(MethodMemory.preloadState sel satisfied).2.2.1.trans phaseIn,
          by simpa using ExecutionRows.nextUtxoStable (by decide) sel satisfied,
          by simpa using ExecutionRows.nextTokenStable (by decide) sel satisfied⟩
      | readAbi =>
        rw [List.filterMap_cons, List.filterMap_nil, IoRows.rowIoRecord_selected sel]
        dsimp only [IoRows.opIoRecord]
        simp only [List.countP_cons, List.countP_nil, isUtxoInput, isTokenInput]
        exact ⟨(OutputRows.readState sel satisfied).1.trans phaseIn,
          by simpa using ExecutionRows.nextUtxoStable (by decide) sel satisfied,
          by simpa using ExecutionRows.nextTokenStable (by decide) sel satisfied⟩
      | beginExecution =>
        exfalso
        have bad := noEntry _ (IoRows.rowIoRecord_selected sel)
        cases bad
      | skipConsumed | getStorage | getTokenStorage | finalizeCoordinator | finishTransaction =>
        exfalso
        have run := (OutputRows.state sel satisfied (by decide)).1
        omega
      | _ => exact absurd rfl exec

private theorem loadingPrefixCounts (pre : List circuit.Assignment)
    {input : List F} {w : circuit.Assignment} {post : List circuit.Assignment}
    (firstRow : (pre ++ w :: post).head?.map circuit.stateIn = some input)
    (chain : (pre ++ w :: post).IsChain (fun a b => circuit.stateOut a = circuit.stateIn b))
    (satisfied : ∀ z ∈ pre ++ w :: post, circuit.Sat z)
    (noEntry : ∀ r ∈ pre.filterMap rowIoRecord, isEntry r = false)
    (phaseIn : (registers input).txPhase = 0) :
    (registers (circuit.stateIn w)).txPhase = 0 ∧
    (registers (circuit.stateIn w)).nextUtxo =
      (registers input).nextUtxo + ((pre.filterMap rowIoRecord).countP isUtxoInput : Int) ∧
    (registers (circuit.stateIn w)).nextToken =
      (registers input).nextToken + ((pre.filterMap rowIoRecord).countP isTokenInput : Int) := by
  induction pre generalizing input with
  | nil =>
    simp only [List.nil_append, List.head?_cons, Option.map_some, Option.some.injEq] at firstRow
    subst firstRow
    simp [phaseIn]
  | cons z zs ih =>
    simp only [List.cons_append, List.head?_cons, Option.map_some, Option.some.injEq] at firstRow
    subst firstRow
    have zNoEntry : ∀ r, rowIoRecord z = some r → isEntry r = false := by
      intro r hr
      apply noEntry r
      rw [List.filterMap_cons, hr]
      exact List.mem_cons_self
    obtain ⟨txMid, uMid, tMid⟩ := loadingRowCounts (satisfied z List.mem_cons_self) phaseIn zNoEntry
    have link : circuit.stateOut z = (match zs with | [] => circuit.stateIn w | z' :: _ => circuit.stateIn z') := by
      cases zs <;> exact (List.isChain_cons_cons.mp chain).1
    have headNext : (zs ++ w :: post).head?.map circuit.stateIn = some (circuit.stateOut z) := by
      cases zs <;> simp [link]
    obtain ⟨txEnd, uEnd, tEnd⟩ := ih headNext
      (by cases zs with | nil => exact (List.isChain_cons_cons.mp chain).2 | cons _ _ => exact (List.isChain_cons_cons.mp chain).2)
      (fun y hy => satisfied y (List.mem_cons_of_mem _ hy))
      (fun r hr => noEntry r (by rw [show z :: zs = [z] ++ zs from rfl, List.filterMap_append]; exact List.mem_append_right _ hr))
      txMid
    have splitRecs : ((z :: zs).filterMap rowIoRecord) = ([z].filterMap rowIoRecord) ++ (zs.filterMap rowIoRecord) := by
      rw [show z :: zs = [z] ++ zs from rfl, List.filterMap_append]
    rw [splitRecs, List.countP_append, List.countP_append]
    exact ⟨txEnd, by omega, by omega⟩

private theorem outputToken_in_statement {stmt : VerifierStatement} {roots : VerifierRoots}
    {cid owner : F} {st : Fin 4 → F} {r : Digest}
    (mem : IoRecord.outputToken cid owner st r ∈ statementRecords stmt roots) :
    ∃ out ∈ stmt.outputTokens, owner = packCidF (.Utxo (out.owner.toNat : Int)) := by
  unfold statementRecords at mem
  rcases List.mem_append.mp mem with mem | fin
  swap
  · simp at fin
  rcases List.mem_append.mp mem with mem | coord
  swap
  · unfold coordinatorRecords at coord
    obtain ⟨i, _, hm⟩ := List.mem_filterMap.mp coord
    cases h : roots.coordinators[i]? <;> simp [h] at hm
  rcases List.mem_append.mp mem with mem | tokOut
  · rcases List.mem_append.mp mem with mem | utxoOut
    · rcases List.mem_append.mp mem with mem | ent
      · rcases List.mem_append.mp mem with uIn | tIn
        · unfold inputUtxoRecords at uIn
          obtain ⟨i, _, hm⟩ := List.mem_flatMap.mp uIn
          cases h : stmt.inputs[i]? with
          | none => simp [h] at hm
          | some inp =>
            simp only [h] at hm
            rcases List.mem_cons.mp hm with h₁ | h₂
            · cases h₁
            · obtain ⟨_, _, h₃⟩ := List.mem_map.mp h₂; cases h₃
        · unfold inputTokenRecords at tIn
          obtain ⟨i, _, hm⟩ := List.mem_filterMap.mp tIn
          cases h : stmt.inputTokens[i]? <;> simp [h] at hm
      · simp at ent
    · unfold utxoOutputRecords at utxoOut
      obtain ⟨i, _, hm⟩ := List.mem_flatMap.mp utxoOut
      cases h : roots.utxos[i]? with
      | none => simp [h] at hm
      | some root =>
        simp only [h] at hm
        cases hf : stmt.outputs.find? (fun o => o.utxo.toNat == i) with
        | none => simp [hf] at hm
        | some out =>
          simp only [hf] at hm
          rcases List.mem_cons.mp hm with h₁ | h₂
          · cases h₁
          · obtain ⟨_, _, h₃⟩ := List.mem_map.mp h₂; cases h₃
  · unfold tokenOutputRecords at tokOut
    obtain ⟨i, _, hm⟩ := List.mem_filterMap.mp tokOut
    cases h₁ : stmt.outputTokens[i]? with
    | none => simp [h₁] at hm
    | some out =>
      cases h₂ : roots.tokens[i]? with
      | none => simp [h₁, h₂] at hm
      | some root =>
        simp only [h₁, h₂, Option.some.injEq, IoRecord.outputToken.injEq] at hm
        exact ⟨out, List.mem_of_getElem? h₁, hm.2.1.symm⟩

theorem validIdsOfRecords {n : Nat} {output : List F} {initial final : MemoryState}
    {rows : List circuit.Assignment} {stmt : VerifierStatement} {roots : VerifierRoots}
    (run : circuit.ValidRun (initialCarried n) output initial final rows)
    (valid : ValidStatement stmt roots)
    (recs : rows.filterMap rowIoRecord = statementRecords stmt roots) :
    ValidTransactionIds rows := by
  have satisfied : ∀ z ∈ rows, circuit.Sat z := fun z hz => (run.2.2.1 z hz).1
  intro w hw
  constructor
  · intro on
    have sel : ExecutionRows.Selected .beginExecution w := selected_of_active (satisfied w hw) on
    obtain ⟨pre, post, rfl⟩ := List.mem_iff_append.mp hw
    have wRec : rowIoRecord w = some (.entry (IoRows.methodFields w) (IoRows.argFields w) (IoRows.entryFields w)) :=
      IoRows.rowIoRecord_selected sel
    let preStmt := inputUtxoRecords stmt.inputs ++ inputTokenRecords stmt.inputTokens
    let postStmt := utxoOutputRecords stmt.outputs roots.utxos ++
      tokenOutputRecords stmt.outputTokens roots.tokens ++ coordinatorRecords roots.coordinators ++ [.finish]
    have preNoEntry : ∀ r ∈ preStmt, isEntry r = false := by
      intro r hr
      rcases List.mem_append.mp hr with h | h
      · exact noEntry_inputUtxos _ r h
      · exact noEntry_inputTokens _ r h
    have postNoEntry : ∀ r ∈ postStmt, isEntry r = false := by
      intro r hr
      rcases List.mem_append.mp hr with hr | fin
      · rcases List.mem_append.mp hr with hr | coord
        · rcases List.mem_append.mp hr with uo | to_
          · exact noEntry_utxoOutputs _ _ r uo
          · exact noEntry_tokenOutputs _ _ r to_
        · exact noEntry_coordinators _ r coord
      · simp only [List.mem_singleton] at fin; subst fin; rfl
    have stmtShape : statementRecords stmt roots =
        preStmt ++ IoRecord.entry (encodeMethodF stmt.entry.script) stmt.entry.arguments
          (encodeEntryIdsF stmt.entry.resourceIds) :: postStmt := by
      simp [statementRecords, preStmt, postStmt, List.append_assoc]
    have rowsShape : (pre ++ w :: post).filterMap rowIoRecord =
        pre.filterMap rowIoRecord ++
          IoRecord.entry (IoRows.methodFields w) (IoRows.argFields w) (IoRows.entryFields w) ::
            post.filterMap rowIoRecord := by
      rw [List.filterMap_append, List.filterMap_cons, wRec]
    have eqRecs : pre.filterMap rowIoRecord ++
        IoRecord.entry (IoRows.methodFields w) (IoRows.argFields w) (IoRows.entryFields w) ::
          post.filterMap rowIoRecord =
        preStmt ++ IoRecord.entry (encodeMethodF stmt.entry.script) stmt.entry.arguments
          (encodeEntryIdsF stmt.entry.resourceIds) :: postStmt :=
      rowsShape.symm.trans (recs.trans stmtShape)
    have countEq := congrArg (List.countP isEntry) eqRecs
    simp only [List.countP_append, List.countP_cons, isEntry, ↓reduceIte,
      countP_false_of_forall isEntry preStmt preNoEntry,
      countP_false_of_forall isEntry postStmt postNoEntry] at countEq
    have preZero : (pre.filterMap rowIoRecord).countP isEntry = 0 := by omega
    have preRowNoEntry : ∀ r ∈ pre.filterMap rowIoRecord, isEntry r = false := by
      intro r hr
      by_contra hne
      have ht : isEntry r = true := Bool.eq_true_of_not_eq_false hne
      have pos : 0 < (pre.filterMap rowIoRecord).countP isEntry :=
        List.countP_pos_iff.mpr ⟨r, hr, ht⟩
      omega
    obtain ⟨samePre, sameEntry, _⟩ := unique_split isEntry preRowNoEntry rfl preNoEntry rfl eqRecs
    have idsEq : IoRows.entryFields w = encodeEntryIdsF stmt.entry.resourceIds :=
      (IoRecord.entry.inj sameEntry).2.2
    obtain ⟨_, uCount, tCount⟩ := loadingPrefixCounts pre run.1 run.2.2.2.1 satisfied preRowNoEntry (initialPhaseZero n)
    rw [initialNextUtxoZero, Int.zero_add, samePre, List.countP_append] at uCount
    rw [initialNextTokenZero, Int.zero_add, samePre, List.countP_append] at tCount
    have uBound : stmt.inputs.length < 2^32 := by
      have := valid.inputsLeUtxos; have := valid.utxoBound; omega
    have tBound : stmt.inputTokens.length < 2^32 := by
      have := valid.inputTokensLeOutputs; have := valid.tokenBound; omega
    rw [(countInputs_utxos stmt.inputs uBound).1, (countInputs_tokens stmt.inputTokens tBound).1, Nat.add_zero] at uCount
    rw [(countInputs_utxos stmt.inputs uBound).2, (countInputs_tokens stmt.inputTokens tBound).2, Nat.zero_add] at tCount
    rw [registersIn] at uCount tCount
    change word w (column "COL_NEXT_UTXO_ID_BEFORE") = (stmt.inputs.length : Int) at uCount
    change word w (column "COL_NEXT_TOKEN_ID_BEFORE") = (stmt.inputTokens.length : Int) at tCount
    constructor
    intro j
    have slots4 : ResourceRows.resourceSlots = 4 := by decide
    have j4 : j.val < 4 := slots4 ▸ j.isLt
    have fieldEq : entryResourceId w j.val = ((stmt.entry.resourceIds ⟨j.val, j4⟩).toNat : Int) := by
      unfold entryResourceId
      have h1 : circuit.env w (column "COL_PENDING_RESOURCES_AFTER" j.val) =
          encodeEntryIdsF stmt.entry.resourceIds ⟨j.val, j4⟩ :=
        congrFun idsEq ⟨j.val, j4⟩
      unfold word
      rw [h1]
      unfold encodeEntryIdsF
      have ltMod : (stmt.entry.resourceIds ⟨j.val, j4⟩).toNat < Params.v1Modulus := by
        have := UInt32.toNat_lt (stmt.entry.resourceIds ⟨j.val, j4⟩)
        unfold Params.v1Modulus; omega
      rw [Fin.val_ofNat, Nat.mod_eq_of_lt ltMod]
    refine ⟨?_, ?_⟩
    · rw [fieldEq]
      exact Int.ofNat_lt.mpr (UInt32.toNat_lt _)
    · rw [fieldEq, uCount, tCount]
      rcases valid.entryResources ⟨j.val, j4⟩ with h0 | ⟨i, hi, heq⟩ | ⟨i, hi, heq⟩
      · exact .inl (by omega)
      · exact .inr (.inl ⟨(i : Int), Int.natCast_nonneg i, Int.ofNat_lt.mpr hi, heq⟩)
      · exact .inr (.inr ⟨(i : Int), Int.natCast_nonneg i, Int.ofNat_lt.mpr hi, heq⟩)
  · intro on
    have sel : ExecutionRows.Selected .getTokenStorage w := selected_of_active (satisfied w hw) on
    have wRec := IoRows.rowIoRecord_selected sel
    have inRecs : IoRecord.outputToken (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID"))
        (circuit.env w ResourceRows.outputTokenOwner) (IoRows.resultFields w) (IoRows.outRoot w) ∈
        statementRecords stmt roots := by
      rw [← recs]
      exact List.mem_filterMap.mpr ⟨w, hw, wRec⟩
    obtain ⟨out, _, hOwner⟩ := outputToken_in_statement inRecs
    refine ⟨(out.owner.toNat : Int), ?_⟩
    unfold word
    rw [hOwner, packCidF_utxo (UInt32.toNat_lt out.owner)]
    rfl

end TraceRefinement.Proof
