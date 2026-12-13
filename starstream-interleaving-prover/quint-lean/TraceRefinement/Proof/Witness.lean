import TraceRefinement.Statement

open Veil StarstreamCircuit lean_bridge
open NightstreamFPrime.Spec.Nebula.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open NightstreamFPrime.Spec (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

private def witnessName (key : Int) : String :=
  EffectOperands.identity fun i => if key = 1 ∧ i = 0 then 1 else 0

private theorem witnessNode {i : Nat} {node : EffectScope}
    (lookup : witnessState.state.effect_arena[i]? = some node) : i = 0 ∧ node = witnessScope := by
  have bound := (List.getElem?_eq_some_iff.mp lookup).choose
  have first : i = 0 := by simp [witnessState] at bound; omega
  subst i
  exact ⟨rfl, (Option.some.inj lookup).symm⟩

theorem representsZeroInitialized : Represents (registers witnessCarried) witnessMemory witnessState where
  txPhase := by decide
  curr := by decide
  currPhase := by decide
  stack := by decide
  head := by decide
  depth := by decide
  arenaLength := by decide
  parents := by
    intro i node lookup v cell
    obtain ⟨rfl, rfl⟩ := witnessNode lookup
    simp +decide [witnessMemory] at cell
    simp [← cell, witnessScope, headCode]
  dispatch := by
    rw [show (registers witnessCarried).methods = 2 by decide]
    refine ⟨witnessName, ⟨?_, ?_⟩, ⟨?_, ?_⟩, ?_⟩
    · intro a b la ha lb hb same
      have apart : witnessName 0 ≠ witnessName 1 := by decide
      have ca : a = 0 ∨ a = 1 := by omega
      have cb : b = 0 ∨ b = 1 := by omega
      rcases ca with rfl | rfl <;> rcases cb with rfl | rfl
      · rfl
      · exact absurd same apart
      · exact absurd same.symm apart
      · rfl
    · intro key limbs lo hi cells
      apply EffectOperands.identity_congr
      intro i
      have cell := cells i
      have bound := i.isLt
      have ck : key = 0 ∨ key = 1 := by omega
      rcases ck with rfl | rfl <;> simp [witnessMemory] at cell ⊢ <;> split at cell <;> simp_all <;> omega
    · intro i node lookup
      obtain ⟨rfl, rfl⟩ := witnessNode lookup
      constructor <;> intro v cell <;> simp +decide [witnessMemory] at cell <;> subst v <;> decide
    · intro i slot v lo hi cell
      simp +decide [witnessMemory] at cell
      subst v
      simp only [registeredAt]
      constructor
      · intro h; cases h
      · rintro ⟨node, lookup, member⟩
        obtain ⟨rfl, rfl⟩ := witnessNode lookup
        simp [witnessScope] at member
    · intro pending
      exact absurd pending (by decide)
  frames := fun i frame lookup => by
    rw [show witnessState.state.call_stack = [] from rfl] at lookup
    cases lookup
  result := fun waiting => by rcases waiting with h | h <;> exact absurd h (by decide)

theorem witnessWellFormed : WellFormed witnessState where
  links := by
    constructor
    · intro i visible
      have : i = 0 := (Option.some.inj visible).symm
      subst i; decide
    · intro node member i parent
      have : node = witnessScope := by simpa [witnessState] using member
      subst node; cases parent
  localScopes := fun _ => .push (head := 0) witnessScope rfl (.base _ _)
  token := by
    intro i token
    rw [show witnessState.state.curr = .Coord 0 from rfl] at token
    cases token
  saved := fun frame member => by
    rw [show witnessState.state.call_stack = [] from rfl] at member
    cases member
  enabled := by
    refine ⟨?_, ?_, ?_⟩
    · intro i h; cases h
    · intro frame member; cases member
    · intro node member
      have : node = witnessScope := by simpa [witnessState] using member
      subst node; intro i h; cases h
  instances := ⟨Nat.zero_le _, fun h => by cases h⟩
  anchored := by
    refine ⟨?_, ?_, ?_, ?_, ?_⟩ <;> rw [show witnessState.state.call_stack = [] from rfl]
    · exact List.isChain_nil
    · intro _ _ top member; cases member
    · intro _ top member; cases member
    · intro frame member; cases member
    · intro _ frame member; cases member

end TraceRefinement.Proof
