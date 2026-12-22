import TraceRefinement.Circuit.GuestEventRows

/-! Canonical 32-bit limb packing for `COL_IN` and `COL_OUT`, kind-gated memory selection,
and 8-limb stride-8 port replay for the three per-coroutine trace commitment RAMs.
Independent of the specification. -/

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows IoRows GuestEventRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace TraceCommitmentMemory

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

private def idOf (name : String) (present : (circuit.memories.lookup name).isSome := by decide) : Nat :=
  ((circuit.memories.lookup name).get present).memoryId

def tokenMemory := idOf "token_trace_commitments"
def utxoMemory := idOf "utxo_trace_commitments"
def coordMemory := idOf "coord_trace_commitments"

def memoryOfKind : Fin 3 → Nat
  | 0 => coordMemory
  | 1 => utxoMemory
  | 2 => tokenMemory

def packedId (kind : Fin 3) (idx : Nat) : Int :=
  4 * (idx : Int) + (kind.val : Int)

def inLimb (i : Nat) := column "COL_IN_WORDS" i
def outLimb (i : Nat) := column "COL_OUT_WORDS" i
def ownerCol := column "COL_EVENT_OWNER"
def stride (i : Nat) := column "COL_EVENT_OWNER_STRIDE_8" i

def eventActive := column "COL_EVENT_ACTIVE"
def tokenGate := column "COL_TOKEN_EVENT"
def utxoGate := column "COL_UTXO_EVENT"
def coordGate := column "COL_COORD_EVENT"

def gateOfKind : Fin 3 → Nat
  | 0 => coordGate
  | 1 => utxoGate
  | 2 => tokenGate

/-- Eight 32-bit cells at `[8 * idx + 0] .. [8 * idx + 7]` in memory `id` pack to `d`. -/
def StoredDigest (m : MemoryState) (id : Nat) (idx : Int) (d : Digest) : Prop :=
  ∃ limbs : Fin 8 → Int,
    (∀ j : Fin 8, m id [8 * idx + (j.val : Int)] = some (limbs j)) ∧
    ∀ i : Fin 4, ((d i).val : Int) = limbs ⟨2 * i.val, by omega⟩ + 2^32 * limbs ⟨2 * i.val + 1, by omega⟩

theorem StoredDigest.unique {m : MemoryState} {id : Nat} {idx : Int} {d₁ d₂ : Digest}
    (h₁ : StoredDigest m id idx d₁) (h₂ : StoredDigest m id idx d₂) : d₁ = d₂ := by
  obtain ⟨l₁, c₁, p₁⟩ := h₁
  obtain ⟨l₂, c₂, p₂⟩ := h₂
  have sameLimb : ∀ j : Fin 8, l₁ j = l₂ j := fun j =>
    Option.some.inj ((c₁ j).symm.trans (c₂ j))
  funext i
  apply Fin.ext
  apply Int.ofNat_inj.mp
  rw [p₁ i, p₂ i, sameLimb, sameLimb]

theorem StoredDigest.zero {m : MemoryState} {id : Nat} {idx : Int}
    (cells : ∀ j : Fin 8, m id [8 * idx + (j.val : Int)] = some 0) :
    StoredDigest m id idx zeroDigest :=
  ⟨fun _ => 0, cells, fun _ => rfl⟩

theorem StoredDigest.keep_at {m f : MemoryState} {id : Nat} {idx : Int} {d : Digest}
    (stored : StoredDigest m id idx d)
    (same : ∀ j : Fin 8, f id [8 * idx + (j.val : Int)] = m id [8 * idx + (j.val : Int)]) :
    StoredDigest f id idx d := by
  obtain ⟨limbs, cells, pack⟩ := stored
  exact ⟨limbs, fun j => (same j).trans (cells j), pack⟩

theorem StoredDigest.keep_mem {m f : MemoryState} {id : Nat} {idx : Int} {d : Digest}
    (stored : StoredDigest m id idx d) (same : f id = m id) :
    StoredDigest f id idx d :=
  stored.keep_at fun _ => congrFun same _

/-! ### Canonical 32-bit Limb Packing for `COL_IN` and `COL_OUT` -/

private def inChunk (i : Fin 8) := [rows92, rows93, rows94, rows95][i.val / 2]!
private def inBits (i : Fin 8) := [rows91, rows92, rows93, rows94][i.val / 2]!

private theorem inLimbBound {w} (sat : circuit.Sat w) (i : Fin 8) :
    (circuit.env w (inLimb i)).val < 2^32 := by
  let ts := termsFor (inChunk i) "COL_IN_WORDS" (inLimb i)
  apply bounded w sat _ _ ts
  · have member : ∀ j : Fin 8, (⟨lc (termsFor (inChunk j) "COL_IN_WORDS" (inLimb j)),
        varLC one, varLC (inLimb j), 0⟩ : Row Params.v1Modulus) ∈ (inChunk j).map TaggedRow.row := by decide
    exact fromChunk _ rfl (92 + i.val / 2) (chunk := inChunk i) (by fin_cases i <;> rfl) (member i)
  · have member : ∀ j : Fin 8, ∀ t ∈ termsFor (inChunk j) "COL_IN_WORDS" (inLimb j),
        bitRow t.1 ∈ (inChunk j).map TaggedRow.row ∨
        bitRow t.1 ∈ (inBits j).map TaggedRow.row := by decide
    intro t ht
    rcases member i t ht with h | h
    · exact fromChunk _ rfl (92 + i.val / 2) (chunk := inChunk i) (by fin_cases i <;> rfl) h
    · exact fromChunk _ rfl (91 + i.val / 2) (chunk := inBits i) (by fin_cases i <;> rfl) h
  · have weights : ∀ j : Fin 8, ((termsFor (inChunk j) "COL_IN_WORDS" (inLimb j)).map
        (fun t => t.2.val)).sum < 2^32 := by decide
    exact weights i

private def outChunk (i : Fin 8) := [rows96, rows97, rows98, rows99][i.val / 2]!
private def outBits (i : Fin 8) := [rows95, rows96, rows97, rows98][i.val / 2]!

private theorem outLimbBound {w} (sat : circuit.Sat w) (i : Fin 8) :
    (circuit.env w (outLimb i)).val < 2^32 := by
  let ts := termsFor (outChunk i) "COL_OUT_WORDS" (outLimb i)
  apply bounded w sat _ _ ts
  · have member : ∀ j : Fin 8, (⟨lc (termsFor (outChunk j) "COL_OUT_WORDS" (outLimb j)),
        varLC one, varLC (outLimb j), 0⟩ : Row Params.v1Modulus) ∈ (outChunk j).map TaggedRow.row := by decide
    exact fromChunk _ rfl (96 + i.val / 2) (chunk := outChunk i) (by fin_cases i <;> rfl) (member i)
  · have member : ∀ j : Fin 8, ∀ t ∈ termsFor (outChunk j) "COL_OUT_WORDS" (outLimb j),
        bitRow t.1 ∈ (outChunk j).map TaggedRow.row ∨
        bitRow t.1 ∈ (outBits j).map TaggedRow.row := by decide
    intro t ht
    rcases member i t ht with h | h
    · exact fromChunk _ rfl (96 + i.val / 2) (chunk := outChunk i) (by fin_cases i <;> rfl) h
    · exact fromChunk _ rfl (95 + i.val / 2) (chunk := outBits i) (by fin_cases i <;> rfl) h
  · have weights : ∀ j : Fin 8, ((termsFor (outChunk j) "COL_OUT_WORDS" (outLimb j)).map
        (fun t => t.2.val)).sum < 2^32 := by decide
    exact weights i

private def maxFlag (k : Nat) := column "COL_CANONICAL_HIGH_MAX" k
private def highInv (k : Nat) := column "COL_CANONICAL_HIGH_INV" k
private def lowShifted (k : Nat) := column "COL_CANONICAL_LOW_SHIFTED" k

private def shiftChunkIdx (k : Fin 8) : Nat := [100, 101, 101, 102, 102, 103, 103, 104][k.val]!
private def shiftBitsIdx (k : Fin 8) : Nat := [99, 100, 100, 101, 101, 102, 102, 103][k.val]!
private def shiftChunk (k : Fin 8) := [rows100, rows101, rows101, rows102, rows102, rows103, rows103, rows104][k.val]!
private def shiftBits (k : Fin 8) := [rows99, rows100, rows100, rows101, rows101, rows102, rows102, rows103][k.val]!

private theorem lowShiftedBound {w} (sat : circuit.Sat w) (k : Fin 8) :
    (circuit.env w (lowShifted k)).val < 2^32 := by
  let ts := termsFor (shiftChunk k) "COL_CANONICAL_LOW_SHIFTED" (lowShifted k)
  apply bounded w sat _ _ ts
  · have member : ∀ j : Fin 8, (⟨lc (termsFor (shiftChunk j) "COL_CANONICAL_LOW_SHIFTED" (lowShifted j)),
        varLC one, varLC (lowShifted j), 0⟩ : Row Params.v1Modulus) ∈ (shiftChunk j).map TaggedRow.row := by decide
    exact fromChunk _ rfl (shiftChunkIdx k) (chunk := shiftChunk k) (by fin_cases k <;> rfl) (member k)
  · have member : ∀ j : Fin 8, ∀ t ∈ termsFor (shiftChunk j) "COL_CANONICAL_LOW_SHIFTED" (lowShifted j),
        bitRow t.1 ∈ (shiftChunk j).map TaggedRow.row ∨
        bitRow t.1 ∈ (shiftBits j).map TaggedRow.row := by decide
    intro t ht
    rcases member k t ht with h | h
    · exact fromChunk _ rfl (shiftChunkIdx k) (chunk := shiftChunk k) (by fin_cases k <;> rfl) h
    · exact fromChunk _ rfl (shiftBitsIdx k) (chunk := shiftBits k) (by fin_cases k <;> rfl) h
  · have weights : ∀ j : Fin 8, ((termsFor (shiftChunk j) "COL_CANONICAL_LOW_SHIFTED" (lowShifted j)).map
        (fun t => t.2.val)).sum < 2^32 := by decide
    exact weights k

private theorem fromFiveOrSix {r : Row Params.v1Modulus}
    (h : r ∈ (rows5 ++ rows6).map TaggedRow.row) : r ∈ rows := by
  rw [List.map_append] at h
  rcases List.mem_append.mp h with h | h
  · exact fromChunk _ rfl 5 rfl h
  · exact fromChunk _ rfl 6 rfl h

private theorem packField {w} (sat : circuit.Sat w) (fieldCol loCol hiCol : Nat) (k : Fin 8)
    (loBound : (circuit.env w loCol).val < 2^32)
    (hiBound : (circuit.env w hiCol).val < 2^32)
    (packMem : (⟨lc [(fieldCol, 1), (loCol, -1), (hiCol, -4294967296)], varLC one, lc [], 0⟩ :
      Row Params.v1Modulus) ∈ (rows5 ++ rows6).map TaggedRow.row)
    (zeroMem : (⟨lc [(hiCol, 1), (one, -4294967295)], varLC (highInv k),
      lc [(one, 1), (maxFlag k, -1)], 0⟩ :
      Row Params.v1Modulus) ∈ (rows5 ++ rows6).map TaggedRow.row)
    (shiftMem : (⟨lc [(lowShifted k, 1), (loCol, -1), (maxFlag k, -59)], varLC one, lc [], 0⟩ :
      Row Params.v1Modulus) ∈ (rows5 ++ rows6).map TaggedRow.row) :
    word w fieldCol = word w loCol + 2^32 * word w hiCol := by
  have oneEq : circuit.env w one = 1 := sat.1
  have packH := sat.2 _ (fromFiveOrSix packMem)
  have flagH := sat.2 _ (fromFiveOrSix zeroMem)
  have lowH := sat.2 _ (fromFiveOrSix shiftMem)
  have sum : circuit.env w (lowShifted k) = circuit.env w loCol + 59 * circuit.env w (maxFlag k) := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, lc, varLC, Lin.eval, oneEq, sub_eq_add_neg, add_assoc, add_comm,
      add_left_comm] using lowH
  simp [Row.holds_bilinear, varLC, lc, Lin.eval, oneEq] at flagH
  have room := lowShiftedBound sat k
  have last : (circuit.env w hiCol).val = 4294967295 →
      (circuit.env w loCol).val + 59 < 4294967296 := by
    intro eq
    have hv : circuit.env w hiCol = 4294967295 := Fin.ext eq
    rw [hv] at flagH
    have on : circuit.env w (maxFlag k) = 1 := by
      apply Eq.symm
      apply sub_eq_zero.mp
      simpa [sub_eq_add_neg] using flagH.symm
    rw [on, mul_one] at sum
    rw [sum] at room
    change ((circuit.env w loCol).val + 59) % Params.v1Modulus < _ at room
    unfold Params.v1Modulus at room
    omega
  have noWrap : word w loCol + 2^32 * word w hiCol < 18446744073709551557 := by
    unfold word; omega
  have eq : circuit.env w fieldCol = circuit.env w loCol + 4294967296 * circuit.env w hiCol := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, lc, varLC, Lin.eval, oneEq, sub_eq_add_neg, add_assoc, add_comm,
      add_left_comm] using packH
  unfold word at *
  rw [eq]
  simp only [Fin.val_add, Fin.val_mul]
  change (((_ + 4294967296 * _ % Params.v1Modulus) % Params.v1Modulus : Nat) : Int) = _
  unfold Params.v1Modulus
  omega

theorem inRootPack {w} (sat : circuit.Sat w) (i : Fin 4) :
    ((inRoot w i).val : Int) = word w (inLimb (2 * i.val)) + 2^32 * word w (inLimb (2 * i.val + 1)) := by
  have packM : ∀ j : Fin 4, (⟨lc [(column "COL_IN" j.val, 1), (inLimb (2 * j.val), -1),
      (inLimb (2 * j.val + 1), -4294967296)], varLC one, lc [], 0⟩ :
      Row Params.v1Modulus) ∈ (rows5 ++ rows6).map TaggedRow.row := by decide
  have zeroM : ∀ j : Fin 4, (⟨lc [(inLimb (2 * j.val + 1), 1), (one, -4294967295)],
      varLC (highInv j.val), lc [(one, 1), (maxFlag j.val, -1)], 0⟩ :
      Row Params.v1Modulus) ∈ (rows5 ++ rows6).map TaggedRow.row := by decide
  have shiftM : ∀ j : Fin 4, (⟨lc [(lowShifted j.val, 1), (inLimb (2 * j.val), -1),
      (maxFlag j.val, -59)], varLC one, lc [], 0⟩ :
      Row Params.v1Modulus) ∈ (rows5 ++ rows6).map TaggedRow.row := by decide
  have ih := i.isLt
  exact packField sat (column "COL_IN" i.val) (inLimb (2 * i.val)) (inLimb (2 * i.val + 1))
    ⟨i.val, by omega⟩
    (inLimbBound sat ⟨2 * i.val, by omega⟩) (inLimbBound sat ⟨2 * i.val + 1, by omega⟩)
    (packM i) (zeroM i) (shiftM i)

theorem outRootPack {w} (sat : circuit.Sat w) (i : Fin 4) :
    ((outRoot w i).val : Int) = word w (outLimb (2 * i.val)) + 2^32 * word w (outLimb (2 * i.val + 1)) := by
  have packM : ∀ j : Fin 4, (⟨lc [(column "COL_OUT" j.val, 1), (outLimb (2 * j.val), -1),
      (outLimb (2 * j.val + 1), -4294967296)], varLC one, lc [], 0⟩ :
      Row Params.v1Modulus) ∈ (rows5 ++ rows6).map TaggedRow.row := by decide
  have zeroM : ∀ j : Fin 4, (⟨lc [(outLimb (2 * j.val + 1), 1), (one, -4294967295)],
      varLC (highInv (4 + j.val)), lc [(one, 1), (maxFlag (4 + j.val), -1)], 0⟩ :
      Row Params.v1Modulus) ∈ (rows5 ++ rows6).map TaggedRow.row := by decide
  have shiftM : ∀ j : Fin 4, (⟨lc [(lowShifted (4 + j.val), 1), (outLimb (2 * j.val), -1),
      (maxFlag (4 + j.val), -59)], varLC one, lc [], 0⟩ :
      Row Params.v1Modulus) ∈ (rows5 ++ rows6).map TaggedRow.row := by decide
  have ih := i.isLt
  exact packField sat (column "COL_OUT" i.val) (outLimb (2 * i.val)) (outLimb (2 * i.val + 1))
    ⟨4 + i.val, by omega⟩
    (outLimbBound sat ⟨2 * i.val, by omega⟩) (outLimbBound sat ⟨2 * i.val + 1, by omega⟩)
    (packM i) (zeroM i) (shiftM i)

theorem stored_inRoot {m : MemoryState} {id : Nat} {idx : Int} {w : circuit.Assignment}
    (sat : circuit.Sat w)
    (cells : ∀ j : Fin 8, m id [8 * idx + (j.val : Int)] = some (word w (inLimb j.val))) :
    StoredDigest m id idx (inRoot w) :=
  ⟨fun j => word w (inLimb j.val), cells, inRootPack sat⟩

theorem stored_outRoot {f : MemoryState} {id : Nat} {idx : Int} {w : circuit.Assignment}
    (sat : circuit.Sat w)
    (cells : ∀ j : Fin 8, f id [8 * idx + (j.val : Int)] = some (word w (outLimb j.val))) :
    StoredDigest f id idx (outRoot w) :=
  ⟨fun j => word w (outLimb j.val), cells, outRootPack sat⟩

/-! ### Owner Packing, Stride-8 Addresses, and Kind Gates -/

private def ownerTerms := termsFor rows50 "COL_EVENT_OWNER" ownerCol
private def ownerLo := ownerTerms[0]!.1
private def ownerHi := ownerTerms[1]!.1

private theorem ownerBitsMem : ∀ t ∈ ownerTerms,
    bitRow t.1 ∈ (rows49 ++ rows50).map TaggedRow.row := by decide

private theorem fromOwnerBits {r : Row Params.v1Modulus}
    (h : r ∈ (rows49 ++ rows50).map TaggedRow.row) : r ∈ rows := by
  rw [List.map_append] at h
  rcases List.mem_append.mp h with h | h
  · exact fromChunk _ rfl 49 rfl h
  · exact fromChunk _ rfl 50 rfl h

theorem ownerBound {w} (sat : circuit.Sat w) : (circuit.env w ownerCol).val < 2^32 := by
  apply bounded w sat ownerCol 32 ownerTerms (fromChunk _ rfl 50 (chunk := rows50) rfl (by decide))
  · exact fun t ht => fromOwnerBits (ownerBitsMem t ht)
  · decide

private theorem ownerDecomp {w} (sat : circuit.Sat w) :
    (circuit.env w ownerLo = 0 ∨ circuit.env w ownerLo = 1) ∧
    (circuit.env w ownerHi = 0 ∨ circuit.env w ownerHi = 1) ∧
    (circuit.env w ownerCol).val =
      (circuit.env w ownerLo).val + 2 * (circuit.env w ownerHi).val +
        4 * ((circuit.env w ownerCol).val / 4) := by
  have bt (t) (ht : t ∈ ownerTerms) := bit_of_row w sat t.1 (fromOwnerBits (ownerBitsMem t ht))
  have mem : (⟨lc ownerTerms, varLC one, varLC ownerCol, 0⟩ : Row Params.v1Modulus) ∈
      rows50.map TaggedRow.row := by decide
  obtain ⟨lo, hi, q, eq⟩ := packedKind (loBit := ownerLo) (hiBit := ownerHi) ownerTerms bt
    (by decide) (by decide) (by decide) sat (sat.2 _ (fromChunk _ rfl 50 rfl mem))
  have loLe : (circuit.env w ownerLo).val ≤ 1 := by rcases lo with h | h <;> rw [h] <;> decide
  have hiLe : (circuit.env w ownerHi).val ≤ 1 := by rcases hi with h | h <;> rw [h] <;> decide
  have qEq : (circuit.env w ownerCol).val / 4 = q := by omega
  exact ⟨lo, hi, by rw [qEq]; exact eq⟩

private def strideRow (j : Fin 8) : Row Params.v1Modulus :=
  ⟨lc [(ownerCol, 2), (ownerLo, -2), (ownerHi, -4), (one, Fin.ofNat Params.v1Modulus j.val), (stride j, -1)],
    varLC one, lc [], 0⟩

private theorem solveStride (lo hi q j s : ZMod Params.v1Modulus)
    (h : 2 * (lo + 2 * hi + 4 * q) + (-(2 * lo) + (-(4 * hi) + (j + -s))) = 0) :
    s = 8 * q + j := by
  linear_combination -h

theorem strideEq {w} (sat : circuit.Sat w) (j : Fin 8) :
    word w (stride j) = 8 * (((circuit.env w ownerCol).val / 4 : Nat) : Int) + (j.val : Int) := by
  have member : ∀ k : Fin 8, strideRow k ∈ rows2.map TaggedRow.row := by decide
  have h := sat.2 _ (fromChunk _ rfl 2 rfl (member j))
  have oneEq : circuit.env w one = 1 := sat.1
  simp [strideRow, Row.holds_bilinear, lc, varLC, Lin.eval, oneEq] at h
  obtain ⟨lo, hi, decomp⟩ := ownerDecomp sat
  have bound := ownerBound sat
  let q : Nat := (circuit.env w ownerCol).val / 4
  have qBound : q < 2^30 := by dsimp only [q]; omega
  have loLe : (circuit.env w ownerLo).val ≤ 1 := by rcases lo with h | h <;> rw [h] <;> decide
  have hiLe : (circuit.env w ownerHi).val ≤ 1 := by rcases hi with h | h <;> rw [h] <;> decide
  have ownerField : circuit.env w ownerCol =
      circuit.env w ownerLo + 2 * circuit.env w ownerHi + 4 * Fin.ofNat Params.v1Modulus q := by
    apply Fin.ext
    simp only [Fin.val_add, Fin.val_mul, show (2 : F).val = 2 by rfl, show (4 : F).val = 4 by rfl]
    change (circuit.env w ownerCol).val =
      (((circuit.env w ownerLo).val + (2 * (circuit.env w ownerHi).val) % Params.v1Modulus) % Params.v1Modulus +
        (4 * (q % Params.v1Modulus)) % Params.v1Modulus) % Params.v1Modulus
    unfold Params.v1Modulus
    dsimp only [q] at qBound ⊢
    omega
  have strideField : circuit.env w (stride j) =
      8 * Fin.ofNat Params.v1Modulus q + Fin.ofNat Params.v1Modulus j.val := by
    rw [ownerField] at h
    exact solveStride _ _ _ _ _ h
  have hj := j.isLt
  unfold word
  rw [strideField]
  simp only [Fin.val_add, Fin.val_mul]
  change ((((8 * (q % Params.v1Modulus)) % Params.v1Modulus + j.val % Params.v1Modulus) %
    Params.v1Modulus : Nat) : Int) = 8 * (q : Int) + (j.val : Int)
  unfold Params.v1Modulus
  omega

private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

def hasGuestEvent : Opcode → Bool
  | .beginExecution | .skipEffectHandler | .preloadMethod | .readAbi
  | .skipConsumed | .finalizeCoordinator | .finishTransaction => false
  | _ => true

theorem opGuestEvent_isSome (w : circuit.Assignment) (op : Opcode) :
    (opGuestEvent w op).isSome = hasGuestEvent op := by
  cases op <;> rfl

theorem eventActiveVal {op : Opcode} {w : circuit.Assignment}
    (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w eventActive = if (opGuestEvent w op).isSome then 1 else 0 := by
  rw [opGuestEvent_isSome]
  let v : F := if hasGuestEvent op then 1 else 0
  have h : (⟨⟨v, [(eventActive, -1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 0 rows0
  apply Eq.symm
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, v] using h

private theorem gateProductRows {w} (sat : circuit.Sat w) :
    circuit.env w eventActive * circuit.env w ownerHi = circuit.env w tokenGate ∧
    circuit.env w eventActive * circuit.env w ownerLo = circuit.env w utxoGate ∧
    circuit.env w eventActive * (1 - circuit.env w ownerLo - circuit.env w ownerHi) =
      circuit.env w coordGate := by
  have oneEq : circuit.env w one = 1 := sat.1
  have rTok : (⟨varLC eventActive, varLC ownerHi, varLC tokenGate, 0⟩ :
      Row Params.v1Modulus) ∈ rows2.map TaggedRow.row := by decide
  have rUtxo : (⟨varLC eventActive, varLC ownerLo, varLC utxoGate, 0⟩ :
      Row Params.v1Modulus) ∈ rows2.map TaggedRow.row := by decide
  have rCoord : (⟨varLC eventActive, lc [(one, 1), (ownerLo, -1), (ownerHi, -1)], varLC coordGate, 0⟩ :
      Row Params.v1Modulus) ∈ rows2.map TaggedRow.row := by decide
  have h1 := sat.2 _ (fromChunk _ rfl 2 rfl rTok)
  have h2 := sat.2 _ (fromChunk _ rfl 2 rfl rUtxo)
  have h3 := sat.2 _ (fromChunk _ rfl 2 rfl rCoord)
  refine ⟨?_, ?_, ?_⟩
  · simpa [Row.holds_bilinear, varLC, lc, Lin.eval] using h1
  · simpa [Row.holds_bilinear, varLC, lc, Lin.eval] using h2
  · simpa [Row.holds_bilinear, varLC, lc, Lin.eval, oneEq, sub_eq_add_neg, add_assoc] using h3

theorem gatesOff_of_inactive {w} (sat : circuit.Sat w) (off : circuit.env w eventActive = 0) :
    ∀ kind : Fin 3, circuit.env w (gateOfKind kind) = 0 := by
  obtain ⟨hTok, hUtxo, hCoord⟩ := gateProductRows sat
  rw [off, zero_mul] at hTok hUtxo hCoord
  intro kind
  fin_cases kind
  · exact hCoord.symm
  · exact hUtxo.symm
  · exact hTok.symm

/-- On an active guest-event row, `COL_EVENT_OWNER` packs a unique `(kind : Fin 3, idx < 2^30)`
and activates strictly that kind's trace-commitment gate. -/
theorem activeOwnerKind {w} (sat : circuit.Sat w) (on : circuit.env w eventActive = 1) :
    ∃ (kind : Fin 3) (idx : Nat),
      idx = (circuit.env w ownerCol).val / 4 ∧
      idx < 2^30 ∧
      word w ownerCol = packedId kind idx ∧
      ∀ k : Fin 3, circuit.env w (gateOfKind k) = if k = kind then 1 else 0 := by
  obtain ⟨lo, hi, decomp⟩ := ownerDecomp sat
  obtain ⟨hTok, hUtxo, hCoord⟩ := gateProductRows sat
  rw [on, one_mul] at hTok hUtxo hCoord
  have coordBit : circuit.env w coordGate = 0 ∨ circuit.env w coordGate = 1 :=
    bit_of_row w sat coordGate (fromChunk _ rfl 50 rfl (by decide))
  have bound := ownerBound sat
  let idx := (circuit.env w ownerCol).val / 4
  have idxLt : idx < 2^30 := by dsimp only [idx]; omega
  rcases lo with lo0 | lo1 <;> rcases hi with hi0 | hi1
  · refine ⟨0, idx, rfl, idxLt, ?_, ?_⟩
    · unfold word packedId
      rw [decomp, lo0, hi0]
      change (((0 + 2 * 0 + 4 * idx : Nat) : Int) = 4 * (idx : Int) + 0)
      omega
    · intro k; fin_cases k <;> simp [gateOfKind, ← hCoord, ← hUtxo, ← hTok, lo0, hi0]
  · refine ⟨2, idx, rfl, idxLt, ?_, ?_⟩
    · unfold word packedId
      rw [decomp, lo0, hi1]
      change (((0 + 2 * 1 + 4 * idx : Nat) : Int) = 4 * (idx : Int) + 2)
      omega
    · intro k; fin_cases k <;> simp [gateOfKind, ← hCoord, ← hUtxo, ← hTok, lo0, hi1]
  · refine ⟨1, idx, rfl, idxLt, ?_, ?_⟩
    · unfold word packedId
      rw [decomp, lo1, hi0]
      change (((1 + 2 * 0 + 4 * idx : Nat) : Int) = 4 * (idx : Int) + 1)
      omega
    · intro k; fin_cases k <;> simp [gateOfKind, ← hCoord, ← hUtxo, ← hTok, lo1, hi0]
  · exfalso
    rw [lo1, hi1] at hCoord
    rcases coordBit with c0 | c0 <;> rw [c0] at hCoord <;> revert hCoord <;> decide

/-! ### 8-Port Checked Write & Read Replay on Trace Commitment RAMs -/

private def writes (id : Nat) : Event → Bool
  | .read .. => false
  | .write m .. => m == id

private theorem project {m es f} (replay : Replay m es f) (id : Nat)
    {start : MemoryState} (eq : start id = m id) :
    ∃ stop, Replay start (es.filter (writes id)) stop ∧ stop id = f id := by
  induction replay generalizing start with
  | nil => exact ⟨_, .nil _, eq⟩
  | @cons m mid f e es step tail ih =>
    cases step with
    | read => exact ih eq
    | @write memory addr v prior checked =>
      by_cases same : memory = id
      · subst memory
        have check : priorMatches start id addr prior := by
          cases prior <;> simp_all only [priorMatches]
        obtain ⟨stop, run, final⟩ := ih (start := update start id addr v) (by funext a; simp [update, eq])
        simp only [List.filter_cons, writes, beq_self_eq_true, ↓reduceIte]
        exact ⟨stop, .cons (.write check) run, final⟩
      · simp only [List.filter_cons, writes, beq_iff_eq, same, ↓reduceIte]
        exact ih (start := start) (by funext a; simp [update, Ne.symm same, eq])

private def writePorts (id : Nat) (cat : List MemorySpec) :=
  cat.flatMap fun m => if m.memoryId = id then m.ports.filter fun p =>
    match p.portKind with | .write _ => true | .read => false
  else []

private def emit (id : Nat) (w : Witness Params.v1Modulus) (p : PortSpec) :=
  match portEvent id w p with | some e => [e] | none => []

private theorem filterWrites (id : Nat) (w : Witness Params.v1Modulus) (cat : List MemorySpec) :
    (eventsForRow cat w).filter (writes id) = (writePorts id cat).flatMap (emit id w) := by
  have ports (mid : Nat) (ps : List PortSpec) :
      (ps.flatMap (emit mid w)).filter (writes id) =
        (if mid = id then ps.filter (fun p => match p.portKind with | .write _ => true | .read => false)
         else []).flatMap (emit id w) := by
    induction ps with
    | nil => simp
    | cons p ps ih =>
      rw [List.flatMap_cons, List.filter_append, ih]
      by_cases h : mid = id <;> cases hk : p.portKind <;> by_cases on : active w p.activation <;>
        simp [emit, portEvent, hk, h, on, writes]
  induction cat with
  | nil => rfl
  | cons m ms ih =>
    change ((m.ports.flatMap (emit m.memoryId w) ++ eventsForRow ms w).filter _) = _
    rw [List.filter_append, ports, ih]
    simp only [writePorts, List.flatMap_cons, List.flatMap_append]

private def limbPort (kind : Fin 3) (j : Fin 8) : PortSpec :=
  EffectPorts.writePort [stride j.val] (outLimb j.val) (gateOfKind kind) (some (inLimb j.val))

private theorem catalogWritePorts (kind : Fin 3) :
    writePorts (memoryOfKind kind) circuit.catalog = (List.finRange 8).map (limbPort kind) := by
  fin_cases kind <;> rfl

private theorem replayLimbWrites {id : Nat} {base : Int} {before after : Fin 8 → Int}
    {js : List (Fin 8)} (nodup : js.Nodup) {m stop : MemoryState}
    (run : Replay m (js.map fun j => .write id [base + (j.val : Int)] (after j) (some (before j))) stop) :
    (∀ j ∈ js, m id [base + (j.val : Int)] = some (before j)) ∧
    (∀ a, (∀ j ∈ js, a ≠ [base + (j.val : Int)]) → stop id a = m id a) ∧
    (∀ j ∈ js, stop id [base + (j.val : Int)] = some (after j)) := by
  induction js generalizing m with
  | nil =>
    cases run
    exact ⟨(fun _ h => by cases h), (fun _ _ => rfl), (fun _ h => by cases h)⟩
  | cons j tl ih =>
    obtain ⟨notMem, tlNodup⟩ := List.nodup_cons.mp nodup
    cases run with
    | cons step tail =>
      cases step with
      | write checked =>
        obtain ⟨priors, frame, posts⟩ := ih tlNodup tail
        have neAddr : ∀ k ∈ tl, ([base + (k.val : Int)] : Address) ≠ [base + (j.val : Int)] := by
          intro k hk eq
          have kj : k = j := Fin.ext (by simp at eq; omega)
          exact notMem (kj ▸ hk)
        refine ⟨?_, ?_, ?_⟩
        · intro k hk
          rcases List.mem_cons.mp hk with hkj | htl
          · subst hkj; exact checked
          · have h := priors k htl
            simpa [update, neAddr k htl] using h
        · intro a ha
          rw [frame a (fun k hk => ha k (List.mem_cons_of_mem _ hk))]
          simp [update, ha j List.mem_cons_self]
        · intro k hk
          rcases List.mem_cons.mp hk with hkj | htl
          · subst hkj
            rw [frame [base + (k.val : Int)] (fun k' hk' => (neAddr k' hk').symm)]
            simp [update]
          · exact posts k htl

theorem activeKindReplay {w m f} (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (kind : Fin 3)
    (on : circuit.env w (gateOfKind kind) = 1) :
    let idx : Int := (((circuit.env w ownerCol).val / 4 : Nat) : Int)
    StoredDigest m (memoryOfKind kind) idx (inRoot w) ∧
    StoredDigest f (memoryOfKind kind) idx (outRoot w) ∧
    ∀ other : Int, other ≠ idx →
      ∀ j : Fin 8, f (memoryOfKind kind) [8 * other + (j.val : Int)] =
        m (memoryOfKind kind) [8 * other + (j.val : Int)] := by
  intro idx
  have gateOn : circuit.memoryWitness w (gateOfKind kind) = 1 := by
    change ((circuit.env w (gateOfKind kind)).val : Int) = 1
    rw [on]; rfl
  obtain ⟨stop, run, stopEq⟩ := project replay (memoryOfKind kind) (start := m) rfl
  change Replay m ((eventsForRow circuit.catalog (circuit.memoryWitness w)).filter _) stop at run
  rw [filterWrites, catalogWritePorts kind, List.flatMap_map] at run
  have emitEq : ((List.finRange 8).flatMap fun j =>
      emit (memoryOfKind kind) (circuit.memoryWitness w) (limbPort kind j)) =
      (List.finRange 8).map fun j =>
        Event.write (memoryOfKind kind) [8 * idx + (j.val : Int)]
          (word w (outLimb j.val)) (some (word w (inLimb j.val))) := by
    suffices ∀ js : List (Fin 8),
        (js.flatMap fun j => emit (memoryOfKind kind) (circuit.memoryWitness w) (limbPort kind j)) =
        js.map fun j => Event.write (memoryOfKind kind) [8 * idx + (j.val : Int)]
          (word w (outLimb j.val)) (some (word w (inLimb j.val))) from this (List.finRange 8)
    intro js
    induction js with
    | nil => rfl
    | cons j tl ih =>
      rw [List.flatMap_cons, List.map_cons, ih]
      have addrEq := strideEq sat j
      simp [emit, limbPort, EffectPorts.writePort, portEvent, active, gateOn]
      exact ⟨addrEq, rfl, rfl⟩
  rw [emitEq] at run
  obtain ⟨priors, frame, posts⟩ := replayLimbWrites (List.nodup_finRange 8) run
  refine ⟨stored_inRoot sat (fun j => priors j (List.mem_finRange j)),
    stored_outRoot sat (fun j => ?_), ?_⟩
  · rw [← stopEq]; exact posts j (List.mem_finRange j)
  · intro other hne j
    rw [← stopEq]
    apply frame
    intro j' _ eq
    simp only [List.cons.injEq, and_true] at eq
    have := j.isLt
    have := j'.isLt
    omega

theorem inactiveKindStable {w m f} (replay : Replay m (circuit.events w) f) (kind : Fin 3)
    (off : circuit.env w (gateOfKind kind) = 0) :
    f (memoryOfKind kind) = m (memoryOfKind kind) ∧
    ∀ a v, Event.read (memoryOfKind kind) a v ∈ circuit.events w →
      m (memoryOfKind kind) a = some v := by
  have gateOff : circuit.memoryWitness w (gateOfKind kind) = 0 := by
    change ((circuit.env w (gateOfKind kind)).val : Int) = 0
    rw [off]; rfl
  exact EffectPorts.noWrite replay (memoryOfKind kind) (gateOfKind kind) gateOff
    (by fin_cases kind <;> decide)

/-! ### Per-Row Trace Root Transition and Finalization Reads -/

/-- One row's effect on all `3 × 2^30` per-coroutine trace commitments. -/
theorem stepStored {compress : Compress} {w : circuit.Assignment} {m f : MemoryState}
    {roots : Fin 3 → Nat → Digest}
    (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (comp : ImplementsCompression compress w)
    (stored : ∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
      StoredDigest m (memoryOfKind kind) (idx : Int) (roots kind idx)) :
    ∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
      StoredDigest f (memoryOfKind kind) (idx : Int)
        (match rowGuestEntry w with
         | some (owner, ev) =>
           if owner = packedId kind idx then foldBlocks compress (roots kind idx) ev.blocks
           else roots kind idx
         | none => roots kind idx) := by
  obtain ⟨c, hc, selC⟩ := oneHot sat
  by_cases isPad : c = paddingSelector
  · subst isPad
    rw [rowGuestEntry_padding selC, Padding.memory selC sat replay]
    exact stored
  · have memEv : ∀ col ∈ selectors, col ≠ paddingSelector → ∃ op ∈ eventOpcodes, op.selector = col := by
      decide
    obtain ⟨op, _, rfl⟩ := memEv c hc isPad
    have sel : Selected op w := selC
    rw [rowGuestEntry_selected sel]
    cases hEv : opGuestEvent w op with
    | none =>
      have actOff : circuit.env w eventActive = 0 := by
        rw [eventActiveVal sel sat, hEv]; rfl
      intro kind idx hIdx
      exact (stored kind idx hIdx).keep_mem (inactiveKindStable replay kind (gatesOff_of_inactive sat actOff kind)).1
    | some ev =>
      have hasEv : (opGuestEvent w op).isSome = true := by simp [hEv]
      have actOn : circuit.env w eventActive = 1 := by
        rw [eventActiveVal sel sat, hasEv]; rfl
      obtain ⟨actKind, actIdx, actIdxEq, actIdxLt, ownerPacked, gates⟩ := activeOwnerKind sat actOn
      have ownerEq : opEventOwner w op = packedId actKind actIdx :=
        (opEventOwner_eq hasEv sel sat).symm.trans ownerPacked
      have stepOut : outRoot w = foldBlocks compress (inRoot w) ev.blocks := by
        have h := opGuestStep sel sat comp
        rwa [hEv] at h
      obtain ⟨inStored, outStored, frameOther⟩ :=
        activeKindReplay sat replay actKind (by rw [gates actKind]; simp)
      rw [← actIdxEq] at inStored outStored frameOther
      have inEq : inRoot w = roots actKind actIdx :=
        inStored.unique (stored actKind actIdx actIdxLt)
      intro kind idx hIdx
      simp only [Option.map_some, ownerEq]
      by_cases hSame : packedId actKind actIdx = packedId kind idx
      · have kindEq : actKind = kind := by
          apply Fin.ext
          have := actKind.isLt; have := kind.isLt
          unfold packedId at hSame; omega
        have idxEq : actIdx = idx := by
          have := actKind.isLt; have := kind.isLt
          unfold packedId at hSame; omega
        subst kindEq; subst idxEq
        simp only [↓reduceIte]
        rwa [← inEq, ← stepOut]
      · simp only [hSame, ↓reduceIte]
        by_cases hKind : kind = actKind
        · subst hKind
          have neIdx : (idx : Int) ≠ (actIdx : Int) := fun h => hSame (by rw [Int.ofNat_inj.mp h])
          exact (stored kind idx hIdx).keep_at (frameOther (idx : Int) neIdx)
        · have off := gates kind
          simp only [hKind, ↓reduceIte] at off
          exact (stored kind idx hIdx).keep_mem (inactiveKindStable replay kind off).1

theorem skipConsumedRead {w : circuit.Assignment} {m f : MemoryState}
    {roots : Fin 3 → Nat → Digest}
    (sel : Selected .skipConsumed w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (stored : ∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
      StoredDigest m (memoryOfKind kind) (idx : Int) (roots kind idx)) :
    let i := (circuit.env w OutputRows.cursor).val
    i < 2^30 ∧
    (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val = 4 * i + 1 ∧
    inRoot w = roots 1 i := by
  intro i
  have ownerEq : word w ownerCol = word w (column "COL_BOUNDARY_COROUTINE_ID") :=
    wordEq _ _ (exported sel sat 1 rows1)
  have cidRow : (⟨k 1, ⟨-1, [(column "COL_BOUNDARY_COROUTINE_ID", 1), (OutputRows.cursor, -4)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 1 rows1
  simp [Row.holds_bilinear, k, Lin.eval] at cidRow
  have cidField : circuit.env w (column "COL_BOUNDARY_COROUTINE_ID") =
      4 * circuit.env w OutputRows.cursor + 1 := solveTarget _ _ 1 cidRow
  have ownBound := ownerBound sat
  have curBound : (circuit.env w OutputRows.cursor).val < 2^32 := by
    let ts := termsFor rows82 "COL_OUTPUT_CURSOR_BEFORE" OutputRows.cursor
    apply bounded w sat OutputRows.cursor 32 ts (fromChunk _ rfl 82 (chunk := rows82) rfl (by decide))
    · exact fun t ht => fromChunk _ rfl 82 rfl
        ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows82.map TaggedRow.row) t ht)
    · decide
  have cidVal : (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val = 4 * i + 1 := by
    rw [cidField]
    simp only [Fin.val_add, Fin.val_mul]
    change (((4 * i) % Params.v1Modulus + 1) % Params.v1Modulus) = 4 * i + 1
    dsimp only [i] at curBound ⊢
    unfold Params.v1Modulus at *; omega
  have ownerVal : (circuit.env w ownerCol).val = 4 * i + 1 := by
    have := Int.ofNat_inj.mp ownerEq
    omega
  have iLt : i < 2^30 := by omega
  have divEq : (circuit.env w ownerCol).val / 4 = i := by omega
  have actOff : circuit.env w eventActive = 0 := by
    rw [eventActiveVal sel sat]; rfl
  have utxoOff := gatesOff_of_inactive sat actOff 1
  have read := (inactiveKindStable replay 1 utxoOff).2
  have ports : ∀ j : Fin 8,
      EffectPorts.hasRead utxoMemory [stride j.val] (inLimb j.val) Opcode.skipConsumed.selector = true := by
    decide
  have cells : ∀ j : Fin 8,
      m utxoMemory [8 * (i : Int) + (j.val : Int)] = some (word w (inLimb j.val)) := by
    intro j
    have h := read _ _ (EffectPorts.readEvent (ports j) (EffectPorts.on sel))
    have addrEq := strideEq sat j
    rw [divEq] at addrEq
    simpa [memoryOfKind, addrEq] using h
  exact ⟨iLt, cidVal, (stored_inRoot sat cells).unique (stored 1 i iLt)⟩

theorem finalizeCoordinatorRead {w : circuit.Assignment} {m f : MemoryState}
    {roots : Fin 3 → Nat → Digest}
    (sel : Selected .finalizeCoordinator w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (stored : ∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
      StoredDigest m (memoryOfKind kind) (idx : Int) (roots kind idx)) :
    let j := (circuit.env w OutputRows.coordCursor).val
    j < 2^30 ∧
    (circuit.env w ownerCol).val = 4 * j ∧
    inRoot w = roots 0 j := by
  intro j
  have ownerRow : (⟨k 1, ⟨0, [(ownerCol, 1), (OutputRows.coordCursor, -4)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 0 rows0
  have ownerField : circuit.env w ownerCol = 4 * circuit.env w OutputRows.coordCursor := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg] using ownerRow
  have ownBound := ownerBound sat
  have coordBound : (circuit.env w OutputRows.coordCursor).val < 2^32 := by
    let ts := termsFor rows84 "COL_COORD_CURSOR_BEFORE" OutputRows.coordCursor
    apply bounded w sat OutputRows.coordCursor 32 ts (fromChunk _ rfl 84 (chunk := rows84) rfl (by decide))
    · exact fun t ht => fromChunk _ rfl 84 rfl
        ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows84.map TaggedRow.row) t ht)
    · decide
  have ownerVal : (circuit.env w ownerCol).val = 4 * j := by
    rw [ownerField, Fin.val_mul]
    change (4 * j) % Params.v1Modulus = 4 * j
    dsimp only [j] at coordBound ⊢
    unfold Params.v1Modulus at *; omega
  have jLt : j < 2^30 := by omega
  have divEq : (circuit.env w ownerCol).val / 4 = j := by omega
  have actOff : circuit.env w eventActive = 0 := by
    rw [eventActiveVal sel sat]; rfl
  have coordOff := gatesOff_of_inactive sat actOff 0
  have read := (inactiveKindStable replay 0 coordOff).2
  have ports : ∀ l : Fin 8,
      EffectPorts.hasRead coordMemory [stride l.val] (inLimb l.val) Opcode.finalizeCoordinator.selector = true := by
    decide
  have cells : ∀ l : Fin 8,
      m coordMemory [8 * (j : Int) + (l.val : Int)] = some (word w (inLimb l.val)) := by
    intro l
    have h := read _ _ (EffectPorts.readEvent (ports l) (EffectPorts.on sel))
    have addrEq := strideEq sat l
    rw [divEq] at addrEq
    simpa [memoryOfKind, addrEq] using h
  exact ⟨jLt, ownerVal, (stored_inRoot sat cells).unique (stored 0 j jLt)⟩

theorem getStorageOut {compress : Compress} {w : circuit.Assignment} {m f : MemoryState}
    {roots : Fin 3 → Nat → Digest}
    (sel : Selected .getStorage w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (comp : ImplementsCompression compress w)
    (stored : ∀ (kind : Fin 3) (idx : Nat), idx < 2^30 →
      StoredDigest m (memoryOfKind kind) (idx : Int) (roots kind idx)) :
    let i := (circuit.env w OutputRows.cursor).val
    i < 2^30 ∧
    (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val = 4 * i + 1 ∧
    StoredDigest f utxoMemory (i : Int) (outRoot w) := by
  intro i
  have ownerEq : word w ownerCol = word w (column "COL_BOUNDARY_COROUTINE_ID") :=
    wordEq _ _ (exported sel sat 1 rows1)
  have cidRow : (⟨k 1, ⟨-1, [(column "COL_BOUNDARY_COROUTINE_ID", 1), (OutputRows.cursor, -4)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 1 rows1
  simp [Row.holds_bilinear, k, Lin.eval] at cidRow
  have cidField : circuit.env w (column "COL_BOUNDARY_COROUTINE_ID") =
      4 * circuit.env w OutputRows.cursor + 1 := solveTarget _ _ 1 cidRow
  have ownBound := ownerBound sat
  have curBound : (circuit.env w OutputRows.cursor).val < 2^32 := by
    let ts := termsFor rows82 "COL_OUTPUT_CURSOR_BEFORE" OutputRows.cursor
    apply bounded w sat OutputRows.cursor 32 ts (fromChunk _ rfl 82 (chunk := rows82) rfl (by decide))
    · exact fun t ht => fromChunk _ rfl 82 rfl
        ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows82.map TaggedRow.row) t ht)
    · decide
  have cidVal : (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val = 4 * i + 1 := by
    rw [cidField]
    simp only [Fin.val_add, Fin.val_mul]
    change (((4 * i) % Params.v1Modulus + 1) % Params.v1Modulus) = 4 * i + 1
    dsimp only [i] at curBound ⊢
    unfold Params.v1Modulus at *; omega
  have ownerVal : (circuit.env w ownerCol).val = 4 * i + 1 := by
    have := Int.ofNat_inj.mp ownerEq
    omega
  have iLt : i < 2^30 := by omega
  have next := stepStored sat replay comp stored 1 i iLt
  rw [rowGuestEntry_selected sel] at next
  simp only [opGuestEvent, Option.map_some, opEventOwner, word, cidVal, packedId] at next
  have eqPacked : (4 * (i : Int) + 1 : Int) = 4 * (i : Int) + 1 := rfl
  have actOn : circuit.env w eventActive = 1 := by rw [eventActiveVal sel sat]; rfl
  obtain ⟨actKind, actIdx, actIdxEq, _, ownerPacked, gates⟩ := activeOwnerKind sat actOn
  have kindOne : actKind = 1 := by
    apply Fin.ext
    have := actKind.isLt
    unfold word packedId at ownerPacked
    omega
  subst kindOne
  obtain ⟨_, outStored, _⟩ := activeKindReplay sat replay 1 (by rw [gates 1]; simp)
  have divEq : (circuit.env w ownerCol).val / 4 = i := by omega
  rw [divEq] at outStored
  exact ⟨iLt, cidVal, outStored⟩

theorem getTokenStorageOut {w : circuit.Assignment} {m f : MemoryState}
    (sel : Selected .getTokenStorage w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    let kIdx := (word w OutputRows.cursor - word w (column "COL_NEXT_UTXO_ID_BEFORE")).toNat
    kIdx < 2^30 ∧
    (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val = 4 * kIdx + 2 ∧
    StoredDigest f tokenMemory (kIdx : Int) (outRoot w) := by
  intro kIdx
  obtain ⟨nonneg, _, ownerEq, _, _⟩ := OutputRows.getTokenStorage sel sat
  have bEq : word w ownerCol = word w (column "COL_BOUNDARY_COROUTINE_ID") :=
    wordEq _ _ (exported sel sat 1 rows1)
  have ownBound := ownerBound sat
  have ownerVal : (circuit.env w ownerCol).val = 4 * kIdx + 2 := by
    change word w ownerCol = 4 * (word w OutputRows.cursor - word w (column "COL_NEXT_UTXO_ID_BEFORE")) + 2 at ownerEq
    dsimp only [kIdx]
    unfold word at nonneg ownerEq ⊢
    omega
  have cidVal : (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")).val = 4 * kIdx + 2 := by
    unfold word at bEq
    omega
  have kLt : kIdx < 2^30 := by omega
  have actOn : circuit.env w eventActive = 1 := by rw [eventActiveVal sel sat]; rfl
  obtain ⟨actKind, _, _, _, ownerPacked, gates⟩ := activeOwnerKind sat actOn
  have kindTwo : actKind = 2 := by
    apply Fin.ext
    have := actKind.isLt
    unfold word packedId at ownerPacked
    omega
  subst kindTwo
  obtain ⟨_, outStored, _⟩ := activeKindReplay sat replay 2 (by rw [gates 2]; simp)
  have divEq : (circuit.env w ownerCol).val / 4 = kIdx := by omega
  rw [divEq] at outStored
  exact ⟨kLt, cidVal, outStored⟩

end TraceCommitmentMemory
