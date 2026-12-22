import TraceRefinement.Spec.Lookup
import TraceRefinement.Circuit.SignerROM

open StarstreamCircuit SignerROM ProtogaLattice.Protocols.Memory.MemoryTrace

namespace SignerBridge

/-- Representation relation on the initial signer ROMs. A populated slot stores
the low and high words of one member of the transaction's abstract signer set. -/
def Preloaded (initial : MemoryState) (signers : Std.ExtHashSet Int) : Prop :=
  ∀ i, initial presentROM.memoryId [i] = some 1 → ∃ k ∈ signers,
    initial keyROM.memoryId [2 * i] = some (k % 2^32) ∧ initial keyROM.memoryId [2 * i + 1] = some (k / 2^32)

theorem signerMember {input output initial final ws w}
    (run : circuit.ValidRun input output initial final ws) (member : w ∈ ws)
    (selected : circuit.env w assertSignedBySelector = 1) {signers}
    (preload : Preloaded initial signers) : requestedSigner w ∈ signers := by
  obtain ⟨present, lo, hi⟩ := initialReads run member selected
  obtain ⟨k, hk, lowWord, highWord⟩ := preload _ present
  have low := Option.some.inj (lo.symm.trans lowWord)
  have high := Option.some.inj (hi.symm.trans highWord)
  have h : requestedSigner w = k := by unfold requestedSigner; omega
  exact h ▸ hk

/-- The two signer ROMs of a transaction with keys enumerated in slot order,
zero-padded outside the populated entries to match Nebula's ROM image.
All other memories come from the transaction's remaining preload. -/
def withSignerROM (rest : MemoryState) (keys : List UInt64) : MemoryState :=
  fun m a => match a with
    | [n] =>
      if m = presentROM.memoryId then
        if 0 ≤ n ∧ n.toNat < keys.length then some 1 else some 0
      else if m = keyROM.memoryId then
        if 0 ≤ n then
          match keys[(n / 2).toNat]? with
          | some k => some (if n % 2 = 0 then (k.toNat : Int) % 2^32 else (k.toNat : Int) / 2^32)
          | none => some 0
        else some 0
      else rest m a
    | _ => if m = presentROM.memoryId ∨ m = keyROM.memoryId then some 0 else rest m a

def signerSet (keys : List UInt64) : Std.ExtHashSet Int :=
  Std.ExtHashSet.ofList (keys.map fun k => (k.toNat : Int))

theorem preload_signers (rest : MemoryState) (keys : List UInt64) :
    Preloaded (withSignerROM rest keys) (signerSet keys) := by
  intro i present
  simp [withSignerROM] at present
  obtain ⟨nonneg, bound⟩ := present
  refine ⟨(keys[i.toNat].toNat : Int), ?_, ?_, ?_⟩
  · simp only [signerSet, Std.ExtHashSet.mem_ofList, List.contains_iff_mem]
    exact List.mem_map.mpr ⟨_, List.getElem_mem _, rfl⟩
  all_goals
    have distinct : keyROM.memoryId ≠ presentROM.memoryId := by decide
    simp [withSignerROM, distinct, show 0 ≤ 2*i by omega,
      show 0 ≤ 2*i+1 by omega, show (2*i+1)/2 = i by omega,
      show (2*i+1)%2 = 1 by omega, List.getElem?_eq_getElem bound]

theorem preloadPreserved {initial final : MemoryState} {ws : List circuit.Assignment} {signers}
    (replay : Replay initial (ws.flatMap circuit.events) final) (h : Preloaded initial signers) :
    Preloaded final signers := by
  unfold Preloaded at *
  rwa [SignerROM.preserved replay presentROM.memoryId (Or.inr rfl),
    SignerROM.preserved replay keyROM.memoryId (Or.inl rfl)]

/-- info: 'SignerBridge.preload_signers' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms preload_signers

end SignerBridge
