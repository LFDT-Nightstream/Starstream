import TraceRefinement.Bridge.TraceCommitments
import TraceRefinement.Proof.Basic
import TraceRefinement.Proof.TransactionIds

/-! Replay the per-coroutine trace commitment RAMs across a valid transaction run and
connect every finalized root in `VerifierRoots` to its coroutine's projected guest event subtrace. -/

open Veil StarstreamCircuit lean_bridge IoRows GuestEventRows TraceCommitmentMemory
open scoped ExecutionRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (column word)
open PGLApplication (F TaggedRow)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

private def coroutineOfKind : Fin 3 → Nat → CoroutineId
  | 0, idx => .Coord (idx : Int)
  | 1, idx => .Utxo (idx : Int)
  | 2, idx => .Token (idx : Int)

private theorem coroutineCode_ofKind (kind : Fin 3) (idx : Nat) :
    coroutineCode (coroutineOfKind kind idx) = packedId kind idx := by
  fin_cases kind <;> rfl

/-! ### Initial Zero Preload and Prefix Replay -/

private theorem initialStored (methods : List MethodHash) (signers : List UInt64)
    (owners : List UInt32) :
    ∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
      StoredDigest (initialMemory methods signers owners) (memoryOfKind kind) (idx : Int) zeroDigest := by
  intro kind idx _
  apply StoredDigest.zero
  intro j
  have nePres : memoryOfKind kind ≠ SignerROM.presentROM.memoryId := by fin_cases kind <;> decide
  have neKey : memoryOfKind kind ≠ SignerROM.keyROM.memoryId := by fin_cases kind <;> decide
  have neMethod : memoryOfKind kind ≠ MethodMemory.table := by fin_cases kind <;> decide
  have neOwner : memoryOfKind kind ≠ ResourceMemory.tokenOwners := by fin_cases kind <;> decide
  simp [initialMemory, SignerBridge.withSignerROM, EffectDictionary.withMethodROM,
    withTokenOwners, zeroMemory, nePres, neKey, neMethod, neOwner]

private theorem coroutineCommitment_snoc (compress : Compress) (pref : List circuit.Assignment)
    (w : circuit.Assignment) (kind : Fin 3) (idx : Nat) :
    coroutineCommitment compress (pref ++ [w]) (coroutineOfKind kind idx) =
      match rowGuestEntry w with
      | some (owner, ev) =>
        if owner = packedId kind idx then
          foldBlocks compress (coroutineCommitment compress pref (coroutineOfKind kind idx)) ev.blocks
        else coroutineCommitment compress pref (coroutineOfKind kind idx)
      | none => coroutineCommitment compress pref (coroutineOfKind kind idx) := by
  unfold coroutineCommitment guestCommitment guestEventBlocks coroutineEvents
  rw [List.filterMap_append, List.flatMap_append, foldBlocks, List.foldl_append]
  rw [List.filterMap_cons, List.filterMap_nil]
  unfold guestFilter
  rw [coroutineCode_ofKind]
  cases rowGuestEntry w with
  | none => rfl
  | some pair =>
    obtain ⟨owner, ev⟩ := pair
    by_cases h : owner = packedId kind idx
    · simp only [h, beq_self_eq_true, ↓reduceIte, List.flatMap_cons, List.flatMap_nil,
        List.append_nil, foldBlocks]
    · have hne : (owner == packedId kind idx) = false := beq_eq_false_iff_ne.mpr h
      simp only [h, hne, Bool.false_eq_true, ↓reduceIte, List.flatMap_nil, List.foldl_nil, foldBlocks]

private theorem replayPrefix {compress : Compress} {init mid : MemoryState}
    (pref : List circuit.Assignment)
    (replay : Replay init (pref.flatMap circuit.events) mid)
    (satisfied : ∀ w ∈ pref, circuit.Sat w)
    (comp : ∀ w ∈ pref, ImplementsCompression compress w)
    (initZero : ∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
      StoredDigest init (memoryOfKind kind) (idx : Int) zeroDigest) :
    ∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
      StoredDigest mid (memoryOfKind kind) (idx : Int)
        (coroutineCommitment compress pref (coroutineOfKind kind idx)) := by
  induction pref using List.reverseRecOn generalizing mid with
  | nil =>
    cases replay
    exact initZero
  | append_singleton pref' w ih =>
    rw [List.flatMap_append, List.flatMap_singleton] at replay
    obtain ⟨m, rPref, rRow⟩ := BoundaryReplay.split replay
    have prev := ih rPref
      (fun z hz => satisfied z (List.mem_append_left _ hz))
      (fun z hz => comp z (List.mem_append_left _ hz))
    have step := stepStored
      (satisfied w (List.mem_append_right _ (List.mem_singleton_self w)))
      rRow
      (comp w (List.mem_append_right _ (List.mem_singleton_self w)))
      prev
    intro kind idx hIdx
    rw [coroutineCommitment_snoc]
    exact step kind idx hIdx

/-! ### Post-Scan Monotonicity: No Subsequent Guest Events After Finalization Scan -/

private def PostScan (c : CoroutineId) (r : Registers) : Prop :=
  r.txPhase = Encoding.TxPhase.Finished ∨
    (r.txPhase = Encoding.TxPhase.Running ∧ r.curr = 0 ∧
      match c with
      | .Coord _ => True
      | .Utxo i => i < r.outputCursor
      | .Token k => r.nextUtxo + k < r.outputCursor)

private def kLin (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

private theorem txBeforeLoading {op : ExecutionRows.Opcode} {w : circuit.Assignment}
    (which : op = .setStorage ∨ op = .preloadMethod ∨ op = .beginExecution)
    (sel : ExecutionRows.Selected op w) (satisfied : circuit.Sat w) :
    word w (column "COL_TX_PHASE_BEFORE") = 0 := by
  have h : circuit.env w (column "COL_TX_PHASE_BEFORE") = 0 :=
    ExecutionRows.fixedValue (column "COL_TX_PHASE_BEFORE") 0
      (by rcases which with rfl | rfl | rfl <;> exact exported sel satisfied 0 rows0)
  exact congrArg (fun x : F => (x.val : Int)) h

private theorem readAbiRunning {w : circuit.Assignment}
    (sel : ExecutionRows.Selected .readAbi w) (satisfied : circuit.Sat w) :
    word w (column "COL_TX_PHASE_BEFORE") = 1 := by
  have h : circuit.env w (column "COL_TX_PHASE_BEFORE") = 1 :=
    ExecutionRows.fixedValue (column "COL_TX_PHASE_BEFORE") 1 (exported sel satisfied 0 rows0)
  exact congrArg (fun x : F => (x.val : Int)) h

private theorem rowRegBefore (w : circuit.Assignment) :
    (rowRegisters w "_BEFORE").txPhase = word w (column "COL_TX_PHASE_BEFORE") ∧
    (rowRegisters w "_BEFORE").curr = word w (column "COL_CURR_BEFORE") ∧
    (rowRegisters w "_BEFORE").outputCursor = word w OutputRows.cursor ∧
    (rowRegisters w "_BEFORE").nextUtxo = word w (column "COL_NEXT_UTXO_ID_BEFORE") :=
  ⟨rfl, rfl, rfl, rfl⟩

private theorem rowRegAfter (w : circuit.Assignment) :
    (rowRegisters w "_AFTER").txPhase = word w (column "COL_TX_PHASE_AFTER") ∧
    (rowRegisters w "_AFTER").curr = word w (column "COL_CURR_AFTER") ∧
    (rowRegisters w "_AFTER").outputCursor = word w OutputRows.nextCursor ∧
    (rowRegisters w "_AFTER").nextUtxo = word w (column "COL_NEXT_UTXO_ID_AFTER") :=
  ⟨rfl, rfl, rfl, rfl⟩

private theorem postScan_step {c : CoroutineId} {z : circuit.Assignment}
    (satisfied : circuit.Sat z) (post : PostScan c (rowRegisters z "_BEFORE")) :
    PostScan c (rowRegisters z "_AFTER") ∧
    (∀ owner ev, rowGuestEntry z = some (owner, ev) → owner ≠ coroutineCode c) := by
  obtain ⟨col, hcol, selC⟩ := ExecutionRows.oneHot satisfied
  by_cases isPad : col = ExecutionRows.paddingSelector
  · subst isPad
    have eqReg : rowRegisters z "_AFTER" = rowRegisters z "_BEFORE" := by
      rw [← registersOut, ← registersIn, Padding.carried selC satisfied]
    rw [eqReg, rowGuestEntry_padding selC]
    exact ⟨post, fun _ _ h => by cases h⟩
  · have memEv : ∀ sc ∈ ExecutionRows.selectors, sc ≠ ExecutionRows.paddingSelector →
        ∃ op ∈ ExecutionRows.eventOpcodes, op.selector = sc := by decide
    obtain ⟨op, _, rfl⟩ := memEv col hcol isPad
    have sel : ExecutionRows.Selected op z := selC
    obtain ⟨txB, currB, curB, utxoB⟩ := rowRegBefore z
    obtain ⟨txA, currA, curA, utxoA⟩ := rowRegAfter z
    rcases post with fin | ⟨run, currZero, bound⟩
    · exfalso
      rw [txB] at fin
      by_cases exec : op.isExecution = true
      · have h := (ExecutionRows.rowRunning sel satisfied exec).1
        rw [fin] at h; revert h; decide
      · cases op with
        | setStorage => have h := txBeforeLoading (.inl rfl) sel satisfied; rw [fin] at h; revert h; decide
        | preloadMethod => have h := txBeforeLoading (.inr (.inl rfl)) sel satisfied; rw [fin] at h; revert h; decide
        | beginExecution => have h := txBeforeLoading (.inr (.inr rfl)) sel satisfied; rw [fin] at h; revert h; decide
        | readAbi => have h := readAbiRunning sel satisfied; rw [fin] at h; revert h; decide
        | getStorage => have h := (OutputRows.state sel satisfied (.inl (.inl (.inr rfl)))).1; rw [fin] at h; revert h; decide
        | skipConsumed => have h := (OutputRows.state sel satisfied (.inl (.inl (.inl rfl)))).1; rw [fin] at h; revert h; decide
        | getTokenStorage => have h := (OutputRows.state sel satisfied (.inl (.inr rfl))).1; rw [fin] at h; revert h; decide
        | finalizeCoordinator => have h := (OutputRows.state sel satisfied (.inr (.inl rfl))).1; rw [fin] at h; revert h; decide
        | finishTransaction => have h := (OutputRows.state sel satisfied (.inr (.inr rfl))).1; rw [fin] at h; revert h; decide
        | _ => exact absurd rfl exec
    · rw [txB] at run
      rw [currB] at currZero
      by_cases exec : op.isExecution = true
      · exfalso
        have pos := ExecutionRows.rowCoroutinePositive sel satisfied exec
        omega
      · cases op with
        | setStorage => exfalso; have h := txBeforeLoading (.inl rfl) sel satisfied; rw [run] at h; revert h; decide
        | preloadMethod => exfalso; have h := txBeforeLoading (.inr (.inl rfl)) sel satisfied; rw [run] at h; revert h; decide
        | beginExecution => exfalso; have h := txBeforeLoading (.inr (.inr rfl)) sel satisfied; rw [run] at h; revert h; decide
        | finishTransaction =>
          have st := OutputRows.state sel satisfied (.inr (.inr rfl))
          rw [rowGuestEntry_selected sel]
          exact ⟨.inl (txA.trans st.2.1), fun _ _ h => by simp [opGuestEvent] at h⟩
        | readAbi =>
          have rs := OutputRows.readState sel satisfied
          have cp := ExecutionRows.rowCurrPreserved (by decide) sel satisfied
          have up := ExecutionRows.nextUtxoStable (by decide) sel satisfied
          rw [rowGuestEntry_selected sel]
          refine ⟨.inr ⟨txA.trans (rs.1.trans run), currA.trans (cp.trans currZero), ?_⟩,
            fun _ _ h => by simp [opGuestEvent] at h⟩
          rw [curA, rs.2.2.2.2, utxoA, up]
          cases c <;> simp only [curB, utxoB] at bound ⊢ <;> exact bound
        | finalizeCoordinator =>
          have st := OutputRows.state sel satisfied (.inr (.inl rfl))
          have curEq := (OutputRows.stable (by decide) sel satisfied).1
          have cp := ExecutionRows.rowCurrPreserved (by decide) sel satisfied
          have up := ExecutionRows.nextUtxoStable (by decide) sel satisfied
          rw [rowGuestEntry_selected sel]
          refine ⟨.inr ⟨txA.trans st.2.1, currA.trans (cp.trans currZero), ?_⟩,
            fun _ _ h => by simp [opGuestEvent] at h⟩
          rw [curA, curEq, utxoA, up]
          cases c <;> simp only [curB, utxoB] at bound ⊢ <;> exact bound
        | skipConsumed =>
          have st := OutputRows.state sel satisfied (.inl (.inl (.inl rfl)))
          have adv := OutputRows.advance sel satisfied (.inl (.inl rfl))
          have cp := ExecutionRows.rowCurrPreserved (by decide) sel satisfied
          have up := ExecutionRows.nextUtxoStable (by decide) sel satisfied
          rw [rowGuestEntry_selected sel]
          refine ⟨.inr ⟨txA.trans st.2.1, currA.trans (cp.trans currZero), ?_⟩,
            fun _ _ h => by simp [opGuestEvent] at h⟩
          rw [curA, adv, utxoA, up]
          cases c <;> simp only [curB, utxoB] at bound ⊢ <;> omega
        | getStorage =>
          have st := OutputRows.state sel satisfied (.inl (.inl (.inr rfl)))
          have adv := OutputRows.advance sel satisfied (.inl (.inr rfl))
          have cp := ExecutionRows.rowCurrPreserved (by decide) sel satisfied
          have up := ExecutionRows.nextUtxoStable (by decide) sel satisfied
          have cidRow : (⟨kLin 1, ⟨-1, [(column "COL_BOUNDARY_COROUTINE_ID", 1), (OutputRows.cursor, -4)]⟩,
              kLin 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env z) :=
            exported sel satisfied 1 rows1
          simp [Row.holds_bilinear, kLin, Lin.eval] at cidRow
          have cidField : circuit.env z (column "COL_BOUNDARY_COROUTINE_ID") =
              4 * circuit.env z OutputRows.cursor + 1 := ExecutionRows.solveTarget _ _ 1 cidRow
          have curBound : (circuit.env z OutputRows.cursor).val < 2^32 := by
            let ts := RangeRows.termsFor rows82 "COL_OUTPUT_CURSOR_BEFORE" OutputRows.cursor
            apply RangeRows.bounded z satisfied OutputRows.cursor 32 ts
              (RangeRows.fromChunk _ rfl 82 (chunk := rows82) rfl (by decide))
            · exact fun t ht => RangeRows.fromChunk _ rfl 82 rfl
                ((by decide : ∀ t ∈ ts, RangeRows.bitRow t.1 ∈ rows82.map TaggedRow.row) t ht)
            · decide
          have cidWord : word z (column "COL_BOUNDARY_COROUTINE_ID") = 4 * word z OutputRows.cursor + 1 := by
            unfold word
            rw [cidField]
            simp only [Fin.val_add, Fin.val_mul, show (4 : F).val = 4 by rfl, show (1 : F).val = 1 by rfl]
            unfold Params.v1Modulus; omega
          rw [rowGuestEntry_selected sel]
          refine ⟨.inr ⟨txA.trans st.2.1, currA.trans (cp.trans currZero), ?_⟩, ?_⟩
          · rw [curA, adv, utxoA, up]
            cases c <;> simp only [curB, utxoB] at bound ⊢ <;> omega
          · intro owner ev hEq
            simp only [opGuestEvent, Option.map_some, Option.some.injEq, Prod.mk.injEq] at hEq
            rw [← hEq.1, opEventOwner, cidWord]
            cases c <;>
              simp only [coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Coord,
                Encoding.CoroutineKind.Utxo, Encoding.CoroutineKind.Token, curB] at bound ⊢ <;>
              omega
        | getTokenStorage =>
          have st := OutputRows.state sel satisfied (.inl (.inr rfl))
          have adv := OutputRows.advance sel satisfied (.inr rfl)
          have cp := ExecutionRows.rowCurrPreserved (by decide) sel satisfied
          have up := ExecutionRows.nextUtxoStable (by decide) sel satisfied
          obtain ⟨_, _, ownerWord, _, _⟩ := OutputRows.getTokenStorage sel satisfied
          have bEq : word z ownerCol = word z (column "COL_BOUNDARY_COROUTINE_ID") :=
            ExecutionRows.wordEq _ _ (exported sel satisfied 1 rows1)
          have cidWord : word z (column "COL_BOUNDARY_COROUTINE_ID") =
              4 * (word z OutputRows.cursor - word z (column "COL_NEXT_UTXO_ID_BEFORE")) + 2 :=
            bEq.symm.trans ownerWord
          rw [rowGuestEntry_selected sel]
          refine ⟨.inr ⟨txA.trans st.2.1, currA.trans (cp.trans currZero), ?_⟩, ?_⟩
          · rw [curA, adv, utxoA, up]
            cases c <;> simp only [curB, utxoB] at bound ⊢ <;> omega
          · intro owner ev hEq
            simp only [opGuestEvent, Option.map_some, Option.some.injEq, Prod.mk.injEq] at hEq
            rw [← hEq.1, opEventOwner, cidWord]
            cases c <;>
              simp only [coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Coord,
                Encoding.CoroutineKind.Utxo, Encoding.CoroutineKind.Token, curB, utxoB] at bound ⊢ <;>
              omega
        | _ => exact absurd rfl exec

private theorem noEventsAfterScan {c : CoroutineId} {w : circuit.Assignment}
    (suff : List circuit.Assignment)
    (chain : (w :: suff).IsChain (fun a b => circuit.stateOut a = circuit.stateIn b))
    (satisfied : ∀ z ∈ suff, circuit.Sat z)
    (post : PostScan c (rowRegisters w "_AFTER")) :
    coroutineEvents suff c = [] := by
  induction suff generalizing w with
  | nil => rfl
  | cons z tl ih =>
    have link : rowRegisters w "_AFTER" = rowRegisters z "_BEFORE" := by
      rw [← registersOut, ← registersIn, (List.isChain_cons_cons.mp chain).1]
    rw [link] at post
    obtain ⟨postNext, neOwner⟩ := postScan_step (satisfied z List.mem_cons_self) post
    unfold coroutineEvents
    rw [List.filterMap_cons]
    have headNone : guestFilter c z = none := by
      unfold guestFilter
      cases h : rowGuestEntry z with
      | none => rfl
      | some pair =>
        have ne := neOwner pair.1 pair.2 h
        simp [ne]
    rw [headNone]
    exact ih (List.isChain_cons_cons.mp chain).2 (fun x hx => satisfied x (List.mem_cons_of_mem _ hx)) postNext

private theorem commitment_eq_of_empty_tail (compress : Compress)
    (pref : List circuit.Assignment) (w : circuit.Assignment) (suff : List circuit.Assignment)
    (c : CoroutineId) (empty : coroutineEvents suff c = []) :
    coroutineCommitment compress (pref ++ [w]) c =
      coroutineCommitment compress (pref ++ w :: suff) c := by
  have split : pref ++ w :: suff = (pref ++ [w]) ++ suff := by simp
  rw [split]
  unfold coroutineCommitment
  have evEq : coroutineEvents ((pref ++ [w]) ++ suff) c = coroutineEvents (pref ++ [w]) c := by
    unfold coroutineEvents at empty ⊢
    rw [List.filterMap_append, empty, List.append_nil]
  rw [evEq]

/-! ### Every Emitted Finalization Record Carries the Coroutine's Full Trace Commitment -/

private theorem mem_filterMap_split {α β : Type} {f : α → Option β} {xs : List α} {y : β}
    (h : y ∈ xs.filterMap f) :
    ∃ pref w suff, xs = pref ++ w :: suff ∧ f w = some y := by
  obtain ⟨w, hw, hfw⟩ := List.mem_filterMap.mp h
  obtain ⟨pref, suff, rfl⟩ := List.append_of_mem hw
  exact ⟨pref, w, suff, rfl, hfw⟩

private theorem recordRootsMatch {compress : Compress} {output : List F} {final : MemoryState}
    {rows : List circuit.Assignment}
    (methods : List MethodHash) (signers : List UInt64) (owners : List UInt32)
    (run : circuit.ValidRun (initialCarried methods.length) output
      (initialMemory methods signers owners) final rows)
    (compressionCorrect : ∀ w ∈ rows, ImplementsCompression compress w) :
    (∀ cid st r, IoRecord.output cid st r ∈ rows.filterMap rowIoRecord →
      r = coroutineCommitment compress rows (.Utxo ((cid.val / 4 : Nat) : Int))) ∧
    (∀ cid r, IoRecord.consumed cid r ∈ rows.filterMap rowIoRecord →
      r = coroutineCommitment compress rows (.Utxo ((cid.val / 4 : Nat) : Int))) ∧
    (∀ cid ow st r, IoRecord.outputToken cid ow st r ∈ rows.filterMap rowIoRecord →
      r = coroutineCommitment compress rows (.Token ((cid.val / 4 : Nat) : Int))) ∧
    (∀ cid r, IoRecord.coordinator cid r ∈ rows.filterMap rowIoRecord →
      r = coroutineCommitment compress rows (.Coord ((cid.val / 4 : Nat) : Int))) := by
  have fullReplay := BoundaryReplay.replayRows.mpr run.2.2.2.2
  have atRow : ∀ (pref : List circuit.Assignment) (w : circuit.Assignment) (suff : List circuit.Assignment),
      rows = pref ++ w :: suff →
      circuit.Sat w ∧
      ImplementsCompression compress w ∧
      (w :: suff).IsChain (fun a b => circuit.stateOut a = circuit.stateIn b) ∧
      (∀ z ∈ suff, circuit.Sat z) ∧
      ∃ m f,
        Replay m (circuit.events w) f ∧
        (∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
          StoredDigest m (memoryOfKind kind) (idx : Int)
            (coroutineCommitment compress pref (coroutineOfKind kind idx))) ∧
        (∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
          StoredDigest f (memoryOfKind kind) (idx : Int)
            (coroutineCommitment compress (pref ++ [w]) (coroutineOfKind kind idx))) := by
    intro pref w suff hRows
    have wMem : w ∈ rows := hRows ▸ List.mem_append_right _ List.mem_cons_self
    have satW : circuit.Sat w := (run.2.2.1 w wMem).1
    have compW : ImplementsCompression compress w := compressionCorrect w wMem
    have chainSuff : (w :: suff).IsChain (fun a b => circuit.stateOut a = circuit.stateIn b) := by
      have ch := run.2.2.2.1
      rw [hRows] at ch
      exact ch.right_of_append
    have satSuff : ∀ z ∈ suff, circuit.Sat z := fun z hz =>
      (run.2.2.1 z (hRows ▸ List.mem_append_right _ (List.mem_cons_of_mem _ hz))).1
    have repAll := fullReplay
    rw [hRows, List.flatMap_append, List.flatMap_cons] at repAll
    obtain ⟨m, rPref, rRest⟩ := BoundaryReplay.split repAll
    obtain ⟨f, rRow, _⟩ := BoundaryReplay.split rRest
    have storedM := replayPrefix pref rPref
      (fun z hz => (run.2.2.1 z (hRows ▸ List.mem_append_left _ hz)).1)
      (fun z hz => compressionCorrect z (hRows ▸ List.mem_append_left _ hz))
      (initialStored methods signers owners)
    have storedF : ∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
        StoredDigest f (memoryOfKind kind) (idx : Int)
          (coroutineCommitment compress (pref ++ [w]) (coroutineOfKind kind idx)) := by
      have rPrefW : Replay (initialMemory methods signers owners)
          ((pref ++ [w]).flatMap circuit.events) f := by
        suffices ∀ {es₁ es₂ : List ProtogaLattice.Protocols.Memory.MemoryTrace.Event}
            {m₀ m₁ m₂ : MemoryState},
            Replay m₀ es₁ m₁ → Replay m₁ es₂ m₂ → Replay m₀ (es₁ ++ es₂) m₂ by
          rw [List.flatMap_append, List.flatMap_singleton]
          exact this rPref rRow
        intro es₁ es₂ m₀ m₁ m₂ h₁ h₂
        induction h₁ with
        | nil => exact h₂
        | cons s _ ih => exact .cons s (ih h₂)
      exact replayPrefix (pref ++ [w]) rPrefW
        (fun z hz => by
          rcases List.mem_append.mp hz with hp | hw
          · exact (run.2.2.1 z (hRows ▸ List.mem_append_left _ hp)).1
          · rw [List.mem_singleton.mp hw]; exact satW)
        (fun z hz => by
          rcases List.mem_append.mp hz with hp | hw
          · exact compressionCorrect z (hRows ▸ List.mem_append_left _ hp)
          · rw [List.mem_singleton.mp hw]; exact compW)
        (initialStored methods signers owners)
    exact ⟨satW, compW, chainSuff, satSuff, m, f, rRow, storedM, storedF⟩
  have selOfIo : ∀ {w : circuit.Assignment} {rec : IoRecord},
      circuit.Sat w → rowIoRecord w = some rec →
      ∃ op : ExecutionRows.Opcode, ExecutionRows.Selected op w ∧ opIoRecord w op = some rec := by
    intro w rec satW hRec
    obtain ⟨col, hcol, selC⟩ := ExecutionRows.oneHot satW
    by_cases isPad : col = ExecutionRows.paddingSelector
    · subst isPad; rw [rowIoRecord_padding selC] at hRec; cases hRec
    · have memEv : ∀ sc ∈ ExecutionRows.selectors, sc ≠ ExecutionRows.paddingSelector →
          ∃ op ∈ ExecutionRows.eventOpcodes, op.selector = sc := by decide
      obtain ⟨op, _, rfl⟩ := memEv col hcol isPad
      rw [rowIoRecord_selected selC] at hRec
      exact ⟨op, selC, hRec⟩
  refine ⟨?_, ?_, ?_, ?_⟩
  · intro cid st r hMem
    obtain ⟨pref, w, suff, hRows, hRec⟩ := mem_filterMap_split hMem
    obtain ⟨satW, compW, chainSuff, satSuff, m, f, rRow, storedM, storedF⟩ := atRow pref w suff hRows
    obtain ⟨op, sel, hOp⟩ := selOfIo satW hRec
    cases op <;> simp only [opIoRecord, Option.some.injEq, IoRecord.output.injEq, reduceCtorEq] at hOp
    obtain ⟨rfl, _, rfl⟩ := hOp
    obtain ⟨iLt, cidVal, outSt⟩ := getStorageOut sel satW rRow compW storedM
    have divEq : (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val / 4 =
        (circuit.env w OutputRows.cursor).val := by omega
    rw [divEq]
    have rEq : outRoot w = coroutineCommitment compress (pref ++ [w])
        (.Utxo (((circuit.env w OutputRows.cursor).val : Nat) : Int)) :=
      outSt.unique (storedF 1 (circuit.env w OutputRows.cursor).val iLt)
    have stOut := OutputRows.state sel satW (.inl (.inl (.inr rfl)))
    have adv := OutputRows.advance sel satW (.inl (.inr rfl))
    have cp := ExecutionRows.rowCurrPreserved (by decide) sel satW
    have post : PostScan (.Utxo (((circuit.env w OutputRows.cursor).val : Nat) : Int))
        (rowRegisters w "_AFTER") := by
      obtain ⟨txA, currA, curA, _⟩ := rowRegAfter w
      refine .inr ⟨txA.trans stOut.2.1, currA.trans (cp.trans stOut.2.2.1), ?_⟩
      rw [curA, adv]; unfold word; omega
    rw [rEq, commitment_eq_of_empty_tail compress pref w suff _
      (noEventsAfterScan suff chainSuff satSuff post), ← hRows]
  · intro cid r hMem
    obtain ⟨pref, w, suff, hRows, hRec⟩ := mem_filterMap_split hMem
    obtain ⟨satW, _, chainSuff, satSuff, m, _, rRow, storedM, _⟩ := atRow pref w suff hRows
    obtain ⟨op, sel, hOp⟩ := selOfIo satW hRec
    cases op <;> simp only [opIoRecord, Option.some.injEq, IoRecord.consumed.injEq, reduceCtorEq] at hOp
    obtain ⟨rfl, rfl⟩ := hOp
    obtain ⟨iLt, cidVal, inEq⟩ := skipConsumedRead sel satW rRow storedM
    have divEq : (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val / 4 =
        (circuit.env w OutputRows.cursor).val := by omega
    rw [divEq, inEq]
    dsimp only [coroutineOfKind]
    have noEvW : coroutineCommitment compress pref
        (.Utxo (((circuit.env w OutputRows.cursor).val : Nat) : Int)) =
        coroutineCommitment compress (pref ++ [w])
          (.Utxo (((circuit.env w OutputRows.cursor).val : Nat) : Int)) := by
      have snoc := coroutineCommitment_snoc compress pref w 1 (circuit.env w OutputRows.cursor).val
      rw [rowGuestEntry_selected sel] at snoc
      exact snoc.symm
    have stOut := OutputRows.state sel satW (.inl (.inl (.inl rfl)))
    have adv := OutputRows.advance sel satW (.inl (.inl rfl))
    have cp := ExecutionRows.rowCurrPreserved (by decide) sel satW
    have post : PostScan (.Utxo (((circuit.env w OutputRows.cursor).val : Nat) : Int))
        (rowRegisters w "_AFTER") := by
      obtain ⟨txA, currA, curA, _⟩ := rowRegAfter w
      refine .inr ⟨txA.trans stOut.2.1, currA.trans (cp.trans stOut.2.2.1), ?_⟩
      rw [curA, adv]; unfold word; omega
    rw [noEvW, commitment_eq_of_empty_tail compress pref w suff _
      (noEventsAfterScan suff chainSuff satSuff post), ← hRows]
  · intro cid ow st r hMem
    obtain ⟨pref, w, suff, hRows, hRec⟩ := mem_filterMap_split hMem
    obtain ⟨satW, _, chainSuff, satSuff, _, f, rRow, _, storedF⟩ := atRow pref w suff hRows
    obtain ⟨op, sel, hOp⟩ := selOfIo satW hRec
    cases op <;> simp only [opIoRecord, Option.some.injEq, IoRecord.outputToken.injEq, reduceCtorEq] at hOp
    obtain ⟨rfl, _, _, rfl⟩ := hOp
    obtain ⟨kLt, cidVal, outSt⟩ := getTokenStorageOut sel satW rRow
    let kIdx := (word w OutputRows.cursor - word w (column "COL_NEXT_UTXO_ID_BEFORE")).toNat
    have divEq : (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val / 4 = kIdx := by
      dsimp only [kIdx] at cidVal ⊢; omega
    rw [divEq]
    have rEq : outRoot w = coroutineCommitment compress (pref ++ [w]) (.Token (kIdx : Int)) :=
      outSt.unique (storedF 2 kIdx kLt)
    have stOut := OutputRows.state sel satW (.inl (.inr rfl))
    have adv := OutputRows.advance sel satW (.inr rfl)
    have cp := ExecutionRows.rowCurrPreserved (by decide) sel satW
    have up := ExecutionRows.nextUtxoStable (by decide) sel satW
    obtain ⟨nonneg, _, _, _, _⟩ := OutputRows.getTokenStorage sel satW
    have post : PostScan (.Token (kIdx : Int)) (rowRegisters w "_AFTER") := by
      obtain ⟨txA, currA, curA, utxoA⟩ := rowRegAfter w
      refine .inr ⟨txA.trans stOut.2.1, currA.trans (cp.trans stOut.2.2.1), ?_⟩
      rw [curA, adv, utxoA, up]
      dsimp only [kIdx]; omega
    rw [rEq, commitment_eq_of_empty_tail compress pref w suff _
      (noEventsAfterScan suff chainSuff satSuff post), ← hRows]
  · intro cid r hMem
    obtain ⟨pref, w, suff, hRows, hRec⟩ := mem_filterMap_split hMem
    obtain ⟨satW, _, chainSuff, satSuff, m, _, rRow, storedM, _⟩ := atRow pref w suff hRows
    obtain ⟨op, sel, hOp⟩ := selOfIo satW hRec
    cases op <;> simp only [opIoRecord, Option.some.injEq, IoRecord.coordinator.injEq, reduceCtorEq] at hOp
    obtain ⟨rfl, rfl⟩ := hOp
    obtain ⟨jLt, ownerVal, inEq⟩ := finalizeCoordinatorRead sel satW rRow storedM
    have divEq : (circuit.env w (column "COL_EVENT_OWNER")).val / 4 =
        (circuit.env w OutputRows.coordCursor).val := by
      change (circuit.env w ownerCol).val / 4 = _
      omega
    rw [divEq, inEq]
    dsimp only [coroutineOfKind]
    have noEvW : coroutineCommitment compress pref
        (.Coord (((circuit.env w OutputRows.coordCursor).val : Nat) : Int)) =
        coroutineCommitment compress (pref ++ [w])
          (.Coord (((circuit.env w OutputRows.coordCursor).val : Nat) : Int)) := by
      have snoc := coroutineCommitment_snoc compress pref w 0 (circuit.env w OutputRows.coordCursor).val
      rw [rowGuestEntry_selected sel] at snoc
      exact snoc.symm
    have stOut := OutputRows.state sel satW (.inr (.inl rfl))
    have cp := ExecutionRows.rowCurrPreserved (by decide) sel satW
    have post : PostScan (.Coord (((circuit.env w OutputRows.coordCursor).val : Nat) : Int))
        (rowRegisters w "_AFTER") := by
      obtain ⟨txA, currA, _, _⟩ := rowRegAfter w
      exact .inr ⟨txA.trans stOut.2.1, currA.trans (cp.trans stOut.2.2.1), trivial⟩
    rw [noEvW, commitment_eq_of_empty_tail compress pref w suff _
      (noEventsAfterScan suff chainSuff satSuff post), ← hRows]

/-! ### Connect `statementRecords stmt roots` to `RootsMatch compress rows roots` -/

private theorem mem_statementRecords_utxo (stmt : VerifierStatement) (roots : VerifierRoots)
    (i : Nat) (hi : i < roots.utxos.length) :
    (∃ st, IoRecord.output (packCidF (.Utxo (i : Int))) st (roots.utxos[i]'hi) ∈
      statementRecords stmt roots) ∨
    IoRecord.consumed (packCidF (.Utxo (i : Int))) (roots.utxos[i]'hi) ∈
      statementRecords stmt roots := by
  have inRange : i ∈ List.range roots.utxos.length := List.mem_range.mpr hi
  have inStmt : ∀ r ∈ utxoOutputRecords stmt.outputs roots.utxos,
      r ∈ statementRecords stmt roots := by
    intro r hr
    unfold statementRecords
    exact List.mem_append_left _ (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ hr)))
  cases hf : stmt.outputs.find? (fun o => o.utxo.toNat == i) with
  | some out =>
    refine .inl ⟨out.storage, inStmt _ ?_⟩
    unfold utxoOutputRecords
    refine List.mem_flatMap.mpr ⟨i, inRange, ?_⟩
    simp [List.getElem?_eq_getElem hi, hf]
  | none =>
    refine .inr (inStmt _ ?_)
    unfold utxoOutputRecords
    refine List.mem_flatMap.mpr ⟨i, inRange, ?_⟩
    simp [List.getElem?_eq_getElem hi, hf]

private theorem mem_statementRecords_token (stmt : VerifierStatement) (roots : VerifierRoots)
    (valid : ValidStatement stmt roots) (k : Nat) (hk : k < roots.tokens.length) :
    ∃ ow st, IoRecord.outputToken (packCidF (.Token (k : Int))) ow st (roots.tokens[k]'hk) ∈
      statementRecords stmt roots := by
  have hkOut : k < stmt.outputTokens.length := valid.tokenRootsLen ▸ hk
  have tokIdx := valid.outputTokensIndexed k hkOut
  refine ⟨packCidF (.Utxo ((stmt.outputTokens[k]'hkOut).owner.toNat : Int)),
    (stmt.outputTokens[k]'hkOut).storage, ?_⟩
  have inTok : IoRecord.outputToken (packCidF (.Token (k : Int)))
      (packCidF (.Utxo ((stmt.outputTokens[k]'hkOut).owner.toNat : Int)))
      (stmt.outputTokens[k]'hkOut).storage (roots.tokens[k]'hk) ∈
      tokenOutputRecords stmt.outputTokens roots.tokens := by
    unfold tokenOutputRecords
    apply List.mem_filterMap.mpr
    refine ⟨k, List.mem_range.mpr hkOut, ?_⟩
    simp [List.getElem?_eq_getElem hkOut, List.getElem?_eq_getElem hk, tokIdx]
  unfold statementRecords
  exact List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ inTok))

private theorem mem_statementRecords_coord (stmt : VerifierStatement) (roots : VerifierRoots)
    (j : Nat) (hj : j < roots.coordinators.length) :
    IoRecord.coordinator (packCidF (.Coord ((j : Int) + 1))) (roots.coordinators[j]'hj) ∈
      statementRecords stmt roots := by
  have inCoord : IoRecord.coordinator (packCidF (.Coord ((j : Int) + 1))) (roots.coordinators[j]'hj) ∈
      coordinatorRecords roots.coordinators := by
    unfold coordinatorRecords
    apply List.mem_filterMap.mpr
    refine ⟨j, List.mem_range.mpr hj, ?_⟩
    simp [List.getElem?_eq_getElem hj]
  unfold statementRecords
  exact List.mem_append_left _ (List.mem_append_right _ inCoord)

theorem rootsMatchOfRecords {compress : Compress} {output : List F} {final : MemoryState}
    {rows : List circuit.Assignment}
    (methods : List MethodHash) (stmt : VerifierStatement) (roots : VerifierRoots)
    (valid : ValidStatement stmt roots)
    (run : circuit.ValidRun (initialCarried methods.length) output
      (initialMemory methods stmt.signers (statementOwners stmt)) final rows)
    (compressionCorrect : ∀ w ∈ rows, ImplementsCompression compress w)
    (recordsEq : rows.filterMap rowIoRecord = statementRecords stmt roots) :
    RootsMatch compress rows roots := by
  obtain ⟨utxoOut, utxoCons, tokOut, coordOut⟩ :=
    recordRootsMatch methods stmt.signers (statementOwners stmt) run compressionCorrect
  refine ⟨?_, ?_, ?_⟩
  · intro i hi
    have iBound : i < 2^30 := Nat.lt_of_lt_of_le hi valid.utxoBound
    have cidDiv : (packCidF (.Utxo (i : Int))).val / 4 = i := by
      rw [packCidF_utxo (by omega)]; omega
    rcases mem_statementRecords_utxo stmt roots i hi with ⟨st, hm⟩ | hm
    · rw [← recordsEq] at hm
      simpa [cidDiv] using utxoOut _ _ _ hm
    · rw [← recordsEq] at hm
      simpa [cidDiv] using utxoCons _ _ hm
  · intro k hk
    have kBound : k < 2^30 := by
      have := valid.tokenRootsLen; have := valid.tokenBound; omega
    have cidDiv : (packCidF (.Token (k : Int))).val / 4 = k := by
      rw [packCidF_token (by omega)]; omega
    obtain ⟨ow, st, hm⟩ := mem_statementRecords_token stmt roots valid k hk
    rw [← recordsEq] at hm
    simpa [cidDiv] using tokOut _ _ _ _ hm
  · intro j hj
    have jBound : j + 1 < 2^30 := by
      have := valid.coordBound; omega
    have cidVal : (packCidF (.Coord ((j : Int) + 1))).val = 4 * (j + 1) := by
      unfold packCidF coroutineCode Encoding.packCoroutine Encoding.CoroutineKind.Coord
      have ltMod : 4 * (j + 1) < Params.v1Modulus := by unfold Params.v1Modulus; omega
      have toNatEq : (4 * ((j : Int) + 1) + 0).toNat = 4 * (j + 1) := by omega
      change (4 * ((j : Int) + 1) + 0).toNat % Params.v1Modulus = 4 * (j + 1)
      rw [toNatEq, Nat.mod_eq_of_lt ltMod]
    have cidDiv : (packCidF (.Coord ((j : Int) + 1))).val / 4 = j + 1 := by omega
    have hm := mem_statementRecords_coord stmt roots j hj
    rw [← recordsEq] at hm
    have eq := coordOut _ _ hm
    rw [cidDiv] at eq
    simpa [Nat.cast_add, Nat.cast_one] using eq

end TraceRefinement.Proof
