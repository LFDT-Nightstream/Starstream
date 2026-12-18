import TraceRefinement.Statement

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

private def witnessName (key : Int) : String :=
  Operands.decodeIdentity fun i => if key = 1 ∧ i = 0 then 1 else 0

private theorem witnessNode {i : Nat} {node : EffectScope}
    (lookup : witnessState.state.effect_arena[i]? = some node) : i = 0 ∧ node = witnessScope := by
  have bound := (List.getElem?_eq_some_iff.mp lookup).choose
  have first : i = 0 := by
    rw [show witnessState.state.effect_arena.length = 1 from rfl] at bound; omega
  subst i
  exact ⟨rfl, (Option.some.inj lookup).symm⟩

private theorem witnessFrame {i : Nat} {frame : CallFrame}
    (lookup : witnessState.state.call_stack[i]? = some frame) :
    i = 0 ∧ frame =
      { kind := .ProgramCall, caller := .Coord 0, saved_phase := .Executing, saved_effect_head := none,
        saved_effect_depth := 0, expected_identity := some "", expected_arguments := «starstream::UNIT_VALUE»
        expected_result := «starstream::UNIT_VALUE» } := by
  have bound := (List.getElem?_eq_some_iff.mp lookup).choose
  have first : i = 0 := by
    rw [show witnessState.state.call_stack.length = 1 from rfl] at bound; omega
  subst i
  exact ⟨rfl, (Option.some.inj lookup).symm⟩

private theorem beginStep :
    BridgeStep (Quint.Set.ofList [witnessBegin]) witnessFresh .take_begin_execution_resources witnessBegun := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_begin_execution_resources.ext.derived_eq, take_begin_execution_resources.ext.tr]
  exact ⟨witnessBegin, by decide, rfl, by decide, rfl, by decide, by decide, by decide, rfl⟩

private theorem enterCallStep :
    BridgeStep (Quint.Set.ofList [witnessEnter]) witnessBegun .take_enter_call_resources witnessEntered := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_enter_call_resources.ext.derived_eq, take_enter_call_resources.ext.tr]
  exact ⟨witnessEnter, by decide, rfl, by decide, by decide, by decide, rfl, rfl, rfl, by decide, rfl⟩

/-- The witness is a state of a specification run: `begin_execution`, `enter_call` and
`push_effect_handler_frame` from `new_tx`. -/
theorem witnessReachable : Reachable witnessState :=
  .step (.step (.step (.fresh ⟨rfl, .inl rfl⟩) beginStep) enterCallStep)
    (pushStep (events := Quint.Set.ofList [.PushEffectHandlerFrameEvent 0]) witnessEntered 0
      (by decide) (by decide) (by decide))

/-- A supported opcode is allowed in the witness state, so the entry conditions hold somewhere a
row can run. -/
theorem witnessAllowed : Allowed witnessState .PushEffectHandlerFrame := by decide

private theorem witnessDictionary : EffectDictionary.Dictionary witnessName witnessMemory 2 := by
  constructor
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
    apply Operands.decodeIdentity_congr
    intro i
    have cell := cells i
    have bound := i.isLt
    have ck : key = 0 ∨ key = 1 := by omega
    rcases ck with rfl | rfl <;> simp +decide [witnessMemory] at cell ⊢ <;> split at cell <;> simp_all <;> omega

theorem witnessRepresented : Represents (registers witnessCarried) witnessMemory witnessState where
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
    refine ⟨witnessName, witnessDictionary, ⟨?_, ?_⟩, ?_⟩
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
    obtain ⟨rfl, rfl⟩ := witnessFrame lookup
    constructor <;> intro v cell <;> simp +decide [witnessMemory] at cell <;> subst v <;> decide
  result := fun waiting => by rcases waiting with h | h <;> exact absurd h (by decide)
  nextCoord := by decide
  nextUtxo := by decide
  constructorCall := fun entering => absurd entering (by decide)
  resources := by
    refine ⟨fun _ => by decide, ?_, ?_, ?_, fun _ => by decide⟩
    · intro i c pos lookup
      have bound := (List.getElem?_eq_some_iff.mp lookup).choose
      rw [show witnessState.state.instance_stack.length = 1 by decide] at bound
      omega
    · intro key v cell
      simp +decide [witnessMemory] at cell
      subst v
      have empty : witnessState.state.resource_resolver = Quint.Map.empty := by rfl
      simp [empty, Quint.Map.empty]
    · intro i mem
      change CoroutineId.Utxo i ∈ [CoroutineId.Coord 1] at mem
      simp at mem
  methodCounts := by
    intro i v cell
    simp +decide [witnessMemory] at cell
    have empty : witnessState.state.abi_method_count = Quint.Map.empty := by rfl
    simp [empty, Quint.Map.empty, ← cell]
  membership := by
    rw [show (registers witnessCarried).methods = 2 by decide]
    refine ⟨witnessName, witnessDictionary, ?_, ?_, ?_⟩
    · intro i g gen _
      simp +decide [witnessMemory] at gen
      exact gen.symm
    · intro i k v _ _ cell _
      simp +decide [witnessMemory] at cell
      exact cell.symm
    · intro i g gen k lo hi v cell
      simp +decide [witnessMemory] at gen cell
      have empty : witnessState.state.enabled_methods = Quint.Map.empty := by rfl
      simp [empty, Quint.Map.empty, ← gen, ← cell]
  tokens := by
    refine ⟨by decide, ?_, ?_⟩
    · intro c member
      rw [show witnessState.state.token_type_ids = Quint.Map.empty by rfl] at member
      simp [Quint.Map.empty] at member
    · intro i v cell
      simp +decide [witnessMemory] at cell
      subst v
      have empty : witnessState.state.token_owners = Quint.Map.empty := by rfl
      simp [empty, Quint.Map.empty]
  abiMethods := by
    rw [show (registers witnessCarried).methods = 2 by decide]
    refine ⟨witnessName, witnessDictionary, ?_⟩
    intro _ mem
    rw [show witnessState.state.abi_registrations = Quint.Map.empty by rfl] at mem
    simp [Quint.Map.empty] at mem
  output := ⟨by decide, by decide, by decide, by decide⟩
  lastInput := fun loading => absurd loading (by decide)
  programCall := fun entering => absurd entering (by decide)

end TraceRefinement.Proof
