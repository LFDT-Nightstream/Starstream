import SignerAddress
import SavedPhase

open NightstreamFPrime.Application StarstreamCircuit

namespace StarstreamCircuit

-- Keep the inventory exhaustive as the Rust layout changes.
private def covered (f : Family) : Prop :=
  match f.width with
  | .implied bits => bits = 32 ∧ ∀ i : Fin f.count,
      circuit.column? "COL_SIGNER_KEY_ADDR" i = some (f.start + i)
  | .repairable bits => bits = 4 ∧ ∀ i : Fin f.count, f.start + i = SavedPhase.column
  | .memoryRepairable => False
  | _ => True

private instance (f : Family) : Decidable (covered f) := by
  unfold covered
  split <;> infer_instance

set_option maxRecDepth 4096 in
theorem rangeObligations : circuit.RangeObligations := by
  have inventory : ∀ f ∈ circuit.families, covered f := by decide
  intro f member i hi w sat
  have h := inventory f member
  unfold covered at h
  cases width : f.width <;> simp [width] at h ⊢
  · obtain ⟨rfl, limbs⟩ := h
    exact SignerAddress.implied w sat i _ (limbs ⟨i, hi⟩)
  · obtain ⟨rfl, cols⟩ := h
    rw [cols ⟨i, hi⟩]
    exact SavedPhase.repairable w sat

end StarstreamCircuit
