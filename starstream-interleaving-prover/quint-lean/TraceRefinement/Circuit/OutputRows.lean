import TraceRefinement.Circuit.MethodMemory
import StarstreamCircuit.Encoding

/-! Constraints for the output scan and transaction finalization. -/

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace OutputRows

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

open MethodMemory

def cursor := column "COL_OUTPUT_CURSOR_BEFORE"
def nextCursor := column "COL_OUTPUT_CURSOR_AFTER"
def coordCursor := column "COL_COORD_CURSOR_BEFORE"
def nextCoordCursor := column "COL_COORD_CURSOR_AFTER"
def remaining := column "COL_ABI_READ_REMAINING_BEFORE"
def nextRemaining := column "COL_ABI_READ_REMAINING_AFTER"
def ordinal := column "COL_ABI_READ_ORDINAL_BEFORE"
def nextOrdinal := column "COL_ABI_READ_ORDINAL_AFTER"
private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

def scansUtxo (op : Opcode) := op = .skipConsumed ∨ op = .getStorage
instance (op : Opcode) : Decidable (scansUtxo op) := by unfold scansUtxo; infer_instance

def advancesCursor (op : Opcode) := scansUtxo op ∨ op = .getTokenStorage
instance (op : Opcode) : Decidable (advancesCursor op) := by unfold advancesCursor; infer_instance

def afterOutputs (op : Opcode) := op = .finalizeCoordinator ∨ op = .finishTransaction
instance (op : Opcode) : Decidable (afterOutputs op) := by unfold afterOutputs; infer_instance

def requiresIdleAbi (op : Opcode) := advancesCursor op ∨ afterOutputs op
instance (op : Opcode) : Decidable (requiresIdleAbi op) := by unfold requiresIdleAbi; infer_instance

def outputOpcode (op : Opcode) := requiresIdleAbi op ∨ op = .readAbi
instance (op : Opcode) : Decidable (outputOpcode op) := by unfold outputOpcode; infer_instance

/-- Only FinalizeCoordinator advances the coordinator cursor. -/
theorem coordStable {op w} (other : op ≠ .finalizeCoordinator) (sel : Selected op w) (sat : circuit.Sat w) :
    word w nextCoordCursor = word w coordCursor := by
  have h : (⟨⟨0, [(nextCoordCursor,1),(coordCursor,-1)]⟩, k 1, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> first | contradiction | exact exported sel sat 0 rows0
  apply congrArg (fun x : F => (x.val : Int))
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg] using h

/-- The UTXO and token scan is unchanged during coordinator finalization. -/
theorem stable {op w} (other : ¬(advancesCursor op ∨ op = .readAbi)) (sel : Selected op w) (sat : circuit.Sat w) :
    word w nextCursor = word w cursor ∧ word w nextRemaining = word w remaining ∧
      word w nextOrdinal = word w ordinal := by
  constructor
  · have h : (⟨⟨0, [(nextCursor,1),(cursor,-1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
      cases op <;> first | exact absurd (by decide) other | exact exported sel sat 0 rows0
    apply congrArg (fun x : F => (x.val : Int))
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg] using h
  · constructor <;> apply wordEq <;> cases op <;>
      first | exact absurd (by decide) other | exact exported sel sat 1 rows1

variable {w : circuit.Assignment}

private theorem cursorBound (sat : circuit.Sat w) : (circuit.env w cursor).val < 2^32 := by
  let ts := termsFor rows82 "COL_OUTPUT_CURSOR_BEFORE" cursor
  apply bounded w sat cursor 32 ts (fromChunk _ rfl 82 (chunk := rows82) rfl (by decide))
  · exact fun t ht => fromChunk _ rfl 82 rfl
      ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows82.map TaggedRow.row) t ht)
  · decide

private def rest := column "COL_OUTPUT_REMAINING"

private theorem restBound (sat : circuit.Sat w) : (circuit.env w rest).val < 2^32 := by
  let ts := termsFor rows51 "COL_OUTPUT_REMAINING" rest
  apply bounded w sat rest 32 ts (fromChunk _ rfl 51 (chunk := rows51) rfl (by decide))
  · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows50.map TaggedRow.row ∨ bitRow t.1 ∈ rows51.map TaggedRow.row := by decide
    intro t ht
    rcases bits t ht with h | h
    · exact fromChunk _ rfl 50 rfl h
    · exact fromChunk _ rfl 51 rfl h
  · decide

variable {op : Opcode} (which : scansUtxo op) (sel : Selected op w) (sat : circuit.Sat w)
include which sel sat

omit which sel sat in
private theorem balance (r n i : ZMod Params.v1Modulus)
    (h : 1 + (r + (-n + i)) = 0) : n = r + i + 1 := by linear_combination -h

omit which sel sat in
/-- The remaining count and cursor both fit in 32 bits, so their sum
plus one equals the allocator over the integers. -/
private theorem belowAllocator {w : circuit.Assignment} {n i : Nat}
    (sat : circuit.Sat w) (bound : (circuit.env w i).val < 2^32)
    (h : (⟨k 1, ⟨1, [(rest,1),(n,-1),(i,1)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w)) : word w i < word w n := by
  simp [Row.holds_bilinear, k, Lin.eval] at h
  have eq : circuit.env w n = circuit.env w rest + circuit.env w i + 1 := balance _ _ _ h
  have hi := restBound sat
  unfold word
  rw [eq]
  simp only [Fin.val_add]
  change _ < ((((_ + _) % Params.v1Modulus + 1) % Params.v1Modulus : Nat) : Int)
  unfold Params.v1Modulus
  omega

theorem allocated : word w cursor < word w (column "COL_NEXT_UTXO_ID_BEFORE") :=
  belowAllocator sat (cursorBound sat) (by rcases which with rfl | rfl <;> exact exported sel sat 1 rows1)

omit which in
theorem advance (scan : advancesCursor op) : word w nextCursor = word w cursor + 1 := by
  have h : (⟨⟨-1, [(nextCursor,1),(cursor,-1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    by rcases scan with (rfl | rfl) | rfl <;> exact exported sel sat 0 rows0
  apply incWord (cursorBound sat)
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h

omit which sel sat in
private theorem finishedPhase (sel : Selected .finishTransaction w) (sat : circuit.Sat w) :
    word w (column "COL_TX_PHASE_AFTER") = Encoding.TxPhase.Finished := by
  let phase := column "COL_TX_PHASE_AFTER"
  have h : (⟨k 1, ⟨-1, [(phase,1)]⟩, k 1, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 0 rows0
  have eq : circuit.env w phase = 1 + 1 := by
    simp [Row.holds_bilinear, k, Lin.eval] at h
    apply sub_eq_iff_eq_add.mp
    simpa [sub_eq_add_neg, add_comm] using h
  exact congrArg (fun x : F => (x.val : Int)) eq

omit which in
theorem state (scan : requiresIdleAbi op) :
    word w (column "COL_TX_PHASE_BEFORE") = 1 ∧
    word w (column "COL_TX_PHASE_AFTER") =
      (if op = .finishTransaction then Encoding.TxPhase.Finished else Encoding.TxPhase.Running) ∧
    word w (column "COL_CURR_BEFORE") = 0 ∧ word w remaining = 0 ∧
    word w (column "COL_CURR_PHASE_AFTER") = word w (column "COL_CURR_PHASE_BEFORE") ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  refine ⟨?_, ?_, ?_, ?_, wordEq _ _ ?_, wordEq _ _ ?_, wordEq _ _ ?_⟩
  · exact congrArg (fun x : F => (x.val : Int)) (fixedValue (column "COL_TX_PHASE_BEFORE") 1 (by rcases scan with ((rfl | rfl) | rfl) | (rfl | rfl) <;> exact exported sel sat 0 rows0))
  · rcases scan with ((rfl | rfl) | rfl) | (rfl | rfl)
    all_goals first
      | exact finishedPhase sel sat
      | exact congrArg (fun x : F => (x.val : Int))
          (fixedValue (column "COL_TX_PHASE_AFTER") 1 (exported sel sat 0 rows0))
  · exact congrArg (fun x : F => (x.val : Int)) (fixedValue (column "COL_CURR_BEFORE") 0 (by rcases scan with ((rfl | rfl) | rfl) | (rfl | rfl) <;> exact exported sel sat 0 rows0))
  · exact congrArg (fun x : F => (x.val : Int)) (fixedValue remaining 0 (by rcases scan with ((rfl | rfl) | rfl) | (rfl | rfl) <;> exact exported sel sat 0 rows0))
  · rcases scan with ((rfl | rfl) | rfl) | (rfl | rfl) <;> exact exported sel sat 0 rows0
  · rcases scan with ((rfl | rfl) | rfl) | (rfl | rfl) <;> exact exported sel sat 5 rows5
  · rcases scan with ((rfl | rfl) | rfl) | (rfl | rfl) <;> exact exported sel sat 5 rows5

omit which in
theorem pending (output : outputOpcode op) (i : Fin 4) :
    word w (column "COL_PENDING_VALUE_AFTER" i) = word w (column "COL_PENDING_VALUE_BEFORE" i) := by
  apply wordEq
  rcases output with (((rfl | rfl) | rfl) | (rfl | rfl)) | rfl <;> fin_cases i <;> first | exact exported sel sat 3 rows3 | exact exported sel sat 4 rows4

omit which sel sat in
private theorem sameIndex (cid n i : ZMod Params.v1Modulus)
    (a : -1 + (cid + -(4 * n)) = 0) (b : -1 + (cid + -(4 * i)) = 0) : n = i := by
  have unit : IsUnit (4 : ZMod Params.v1Modulus) := by
    simpa using (ZMod.isUnit_iff_coprime 4 Params.v1Modulus).mpr (by decide)
  apply unit.mul_left_cancel
  linear_combination b - a

/-- The boundary ID packs both the cursor and the ABI count address.
The read observes the incoming cell because the count write is disabled. -/
theorem readCount {m f} (replay : Replay m (circuit.events w) f) :
    m count [word w cursor] = some (word w before) := by
  let cid := column "COL_BOUNDARY_COROUTINE_ID"
  let read := column "COL_ABI_METHOD_COUNT_READ"
  have a : (⟨k 1, ⟨-1, [(cid,1),(addr,-4)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    by rcases which with rfl | rfl <;> exact exported sel sat 1 rows1
  have b : (⟨k 1, ⟨-1, [(cid,1),(cursor,-4)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    by rcases which with rfl | rfl <;> exact exported sel sat 1 rows1
  simp [Row.holds_bilinear, k, Lin.eval] at a b
  have address : word w addr = word w cursor := congrArg (fun x : F => (x.val : Int)) (sameIndex _ _ _ a b)
  have on : EffectPorts.gate w read := by
    have h : (⟨⟨1, [(read,-1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
      by rcases which with rfl | rfl <;> exact exported sel sat 0 rows0
    have eq : circuit.env w read = 1 := by
      apply Eq.symm
      apply sub_eq_zero.mp
      simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg] using h
    exact congrArg (fun x : F => (x.val : Int)) eq
  have off : circuit.memoryWitness w write = 0 := by
    change ((circuit.env w write).val : Int) = 0
    rw [writeGate sel sat, ite_eq_right (by rcases which with rfl | rfl <;> decide)]; rfl
  rw [← address]
  exact (EffectPorts.noWrite replay count write off (by decide)).2 _ _
    (EffectPorts.readEvent (cs := [addr]) (v := before) (on := on) (by decide))

omit which sel sat in
theorem skip (selected : Selected .skipConsumed w) (sat : circuit.Sat w) :
    word w before = 0 ∧ word w nextRemaining = word w remaining ∧ word w nextOrdinal = word w ordinal := by
  refine ⟨?_, wordEq _ _ ?_, wordEq _ _ ?_⟩
  · exact congrArg (fun x : F => (x.val : Int)) (fixedValue before 0 (exported selected sat 1 rows1))
  · exact exported selected sat 1 rows1
  · exact exported selected sat 1 rows1

omit which sel sat in
/-- A surviving output has a nonempty ABI and starts reading it at ordinal zero. -/
theorem getStorage (selected : Selected .getStorage w) (sat : circuit.Sat w) :
    0 < word w before ∧ word w nextRemaining = word w before ∧ word w nextOrdinal = 0 := by
  refine ⟨ExecutionRows.nonzero (inv := column "COL_ABI_METHOD_COUNT_INVERSE") ?_, wordEq _ _ ?_, ?_⟩
  · exact exported selected sat 1 rows1
  · exact exported selected sat 1 rows1
  · exact congrArg (fun x : F => (x.val : Int)) (fixedValue nextOrdinal 0 (exported selected sat 1 rows1))

omit which sel sat in
/-- The byte bounds exclude wraparound in either direction. -/
theorem readCounters (selected : Selected .readAbi w) (sat : circuit.Sat w) :
    0 < word w remaining ∧ word w nextRemaining = word w remaining - 1 ∧
      word w nextOrdinal = word w ordinal + 1 := by
  have remBound : (circuit.env w nextRemaining).val < 2^8 := by
    let ts := termsFor rows74 "COL_ABI_READ_REMAINING_AFTER" nextRemaining
    apply bounded w sat nextRemaining 8 ts (fromChunk _ rfl 74 (chunk := rows74) rfl (by decide))
    · exact fun t ht => fromChunk _ rfl 74 rfl
        ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows74.map TaggedRow.row) t ht)
    · decide
  have ordBound : (circuit.env w ordinal).val < 2^8 := by
    let ts := termsFor rows74 "COL_ABI_READ_ORDINAL_BEFORE" ordinal
    apply bounded w sat ordinal 8 ts (fromChunk _ rfl 74 (chunk := rows74) rfl (by decide))
    · exact fun t ht => fromChunk _ rfl 74 rfl
        ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows74.map TaggedRow.row) t ht)
    · decide
  have dec : word w remaining = word w nextRemaining + 1 := by
    have h : (⟨k 1, ⟨1, [(nextRemaining,1),(remaining,-1)]⟩, k 0, 0⟩ :
        Row Params.v1Modulus).Holds (circuit.env w) := exported selected sat 1 rows1
    apply incWord (by omega)
    apply Eq.symm
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h
  have lo : 0 ≤ word w nextRemaining := Int.natCast_nonneg _
  exact ⟨by omega, by omega, incWord (by omega) (incEq (exported selected sat 1 rows1))⟩

omit which sel sat in
theorem readState (selected : Selected .readAbi w) (sat : circuit.Sat w) :
    word w (column "COL_TX_PHASE_AFTER") = word w (column "COL_TX_PHASE_BEFORE") ∧
    word w (column "COL_CURR_PHASE_AFTER") = word w (column "COL_CURR_PHASE_BEFORE") ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") ∧
    word w nextCursor = word w cursor := by
  refine ⟨wordEq _ _ ?_, wordEq _ _ ?_, wordEq _ _ ?_, wordEq _ _ ?_, ?_⟩
  · exact exported selected sat 0 rows0
  · exact exported selected sat 0 rows0
  · exact exported selected sat 5 rows5
  · exact exported selected sat 5 rows5
  · have h : (⟨⟨0, [(nextCursor,1),(cursor,-1)]⟩, k 1, k 0, 0⟩ :
        Row Params.v1Modulus).Holds (circuit.env w) := exported selected sat 0 rows0
    apply congrArg (fun x : F => (x.val : Int))
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg] using h

private def boundaryId := column "COL_BOUNDARY_COROUTINE_ID"

omit which sel sat in
private theorem boundaryBound (sat : circuit.Sat w) : (circuit.env w boundaryId).val < 2^32 := by
  let ts := termsFor rows50 "COL_BOUNDARY_COROUTINE_ID" boundaryId
  apply bounded w sat boundaryId 32 ts (fromChunk _ rfl 50 (chunk := rows50) rfl (by decide))
  · exact fun t ht => fromChunk _ rfl 50 rfl
      ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows50.map TaggedRow.row) t ht)
  · decide

omit which sel sat in
private theorem tokenIdEq (cid i u : ZMod Params.v1Modulus)
    (h : -2 + (cid + (-(4*i) + 4*u)) = 0) : cid + 4*u = 4*i + 2 := by
  linear_combination h

omit which sel sat in
private theorem tokenRestEq (r n u i : ZMod Params.v1Modulus)
    (h : 1 + (r + (-n + (-u + i))) = 0) : r + i + 1 = n + u := by
  linear_combination h

omit which sel sat in
/-- Token indices restart at zero after the UTXO scan. The packed ID rules
out a negative index and the remaining count bounds it from above. -/
theorem getTokenStorage (selected : Selected .getTokenStorage w) (sat : circuit.Sat w) :
    let i := word w cursor - word w (column "COL_NEXT_UTXO_ID_BEFORE")
    0 ≤ i ∧ i < word w (column "COL_NEXT_TOKEN_ID_BEFORE") ∧
      word w (column "COL_EVENT_OWNER") = 4 * i + 2 ∧
      word w nextRemaining = word w remaining ∧ word w nextOrdinal = word w ordinal := by
  let u := column "COL_NEXT_UTXO_ID_BEFORE"
  let n := column "COL_NEXT_TOKEN_ID_BEFORE"
  have owner := wordEq (w := w) (column "COL_EVENT_OWNER") boundaryId (exported selected sat 1 rows1)
  have a : (⟨k 1, ⟨-2, [(boundaryId,1),(cursor,-4),(u,4)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported selected sat 1 rows1
  have b : (⟨k 1, ⟨1, [(rest,1),(n,-1),(u,-1),(cursor,1)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported selected sat 1 rows1
  simp [Row.holds_bilinear, k, Lin.eval] at a b
  have idEq : circuit.env w boundaryId + 4 * circuit.env w u = 4 * circuit.env w cursor + 2 :=
    tokenIdEq _ _ _ a
  have restEq : circuit.env w rest + circuit.env w cursor + 1 = circuit.env w n + circuit.env w u :=
    tokenRestEq _ _ _ _ b
  have x := congrArg (fun v : F => v.val) idEq
  have y := congrArg (fun v : F => v.val) restEq
  simp only [Fin.val_add, Fin.val_mul] at x y
  change (_ + (4 * _) % Params.v1Modulus) % Params.v1Modulus =
    ((4 * _) % Params.v1Modulus + 2) % Params.v1Modulus at x
  change ((_ + _) % Params.v1Modulus + 1) % Params.v1Modulus = _ at y
  dsimp only [u, n] at x y
  have hu := nextUtxoBound sat
  have hn := nextTokenBound sat
  have hc := cursorBound sat
  have hr := restBound sat
  have hb := boundaryBound sat
  simp (disch := unfold Params.v1Modulus; omega) only [Nat.mod_eq_of_lt] at x y
  rw [owner]
  refine ⟨?_, ?_, ?_, wordEq _ _ (exported selected sat 1 rows1), wordEq _ _ (exported selected sat 1 rows1)⟩ <;>
    unfold word <;> omega

omit which sel sat in
private theorem coordBound (sat : circuit.Sat w) : (circuit.env w coordCursor).val < 2^32 := by
  let ts := termsFor rows84 "COL_COORD_CURSOR_BEFORE" coordCursor
  apply bounded w sat coordCursor 32 ts (fromChunk _ rfl 84 (chunk := rows84) rfl (by decide))
  · exact fun t ht => fromChunk _ rfl 84 rfl
      ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows84.map TaggedRow.row) t ht)
  · decide

omit which in
/-- Finalizing a coordinator and finishing the transaction both require a complete output scan. -/
theorem outputsComplete (last : afterOutputs op) :
    word w cursor = word w (column "COL_NEXT_UTXO_ID_BEFORE") + word w (column "COL_NEXT_TOKEN_ID_BEFORE") := by
  let u := column "COL_NEXT_UTXO_ID_BEFORE"
  let n := column "COL_NEXT_TOKEN_ID_BEFORE"
  have h : (⟨k 1, ⟨0, [(cursor,1),(u,-1),(n,-1)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases last with rfl | rfl <;> exact exported sel sat 1 rows1
  have eq : circuit.env w cursor = circuit.env w u + circuit.env w n := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h
  have hu := nextUtxoBound sat
  have hn := nextTokenBound sat
  unfold word
  rw [eq, Fin.val_add]
  dsimp only [u, n]
  unfold Params.v1Modulus
  omega

omit which sel sat in
theorem finalizeCoordinator (selected : Selected .finalizeCoordinator w) (sat : circuit.Sat w) :
    word w coordCursor < word w (column "COL_NEXT_COORD_ID_BEFORE") ∧
    word w nextCoordCursor = word w coordCursor + 1 := by
  have bound := coordBound sat
  refine ⟨belowAllocator sat bound (exported selected sat 0 rows0), incWord bound ?_⟩
  have h : (⟨⟨-1, [(nextCoordCursor,1),(coordCursor,-1)]⟩, k 1, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported selected sat 0 rows0
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h

omit which sel sat in
theorem coordinatorsComplete (selected : Selected .finishTransaction w) (sat : circuit.Sat w) :
    word w coordCursor = word w (column "COL_NEXT_COORD_ID_BEFORE") :=
  wordEq _ _ (exported selected sat 1 rows1)

end OutputRows
