import TraceRefinement.Circuit.ResourceMemory
import TraceRefinement.Bridge.Encoding

open StarstreamCircuit lean_bridge CircuitRow ExecutionRows ResourceRows
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay update)

namespace TraceRefinement

/-- Only initialized token types have meaning. Zero is a valid token type ID. -/
def TokenTypeIds (m : MemoryState) (tokenTypes : Quint.Map CoroutineId Int) : Prop :=
  ∀ c ∈ tokenTypes, ∀ v, m ResourceMemory.tokenTypeIds [coroutineCode c] = some v →
    v = Quint.Map.get tokenTypes c

/-- Zero means detached. A readable nonzero cell records the owner's packed ID. -/
def TokenOwners (m : MemoryState) (owners : Quint.Map CoroutineId CoroutineId) : Prop :=
  ∀ i v, m ResourceMemory.tokenOwners [coroutineCode (.Token i)] = some v →
    (.Token i ∈ owners ↔ v ≠ 0) ∧
    (.Token i ∈ owners → v = coroutineCode (Quint.Map.get owners (.Token i)))

structure Tokens (next : Int) (m : MemoryState) (s : SpecState) : Prop where
  allocator : next = s.state.next_token_id
  tokenTypes : TokenTypeIds m s.state.token_type_ids
  owners : TokenOwners m s.state.token_owners

theorem Tokens.keep {op w m f s} {t : SpecState}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (other : op ≠ .mint ∧ op ≠ .enterMint ∧ op ≠ .attach) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (same : t.state.next_token_id = s.state.next_token_id)
    (unchanged : t.state.token_type_ids = s.state.token_type_ids)
    (owners : t.state.token_owners = s.state.token_owners) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f t := by
  refine ⟨(nextTokenStable other.1 sel satisfied).trans (tokens.allocator.trans same.symm), ?_, ?_⟩
  · unfold TokenTypeIds
    rw [unchanged, ResourceMemory.tokenTypesStable other.2.1 sel satisfied replay]
    exact tokens.tokenTypes
  · unfold TokenOwners
    rw [owners, ResourceMemory.ownersStable other.2.2 sel replay]
    exact tokens.owners

theorem Tokens.allocate {minting w m f s}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected (constructorCall minting) w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (ctor args) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterConstructor s minting ctor args) := by
  constructor
  · cases minting
    · exact (nextTokenStable (by decide) sel satisfied).trans tokens.allocator
    · exact (mintAllocates sel satisfied).trans (congrArg (·+1) tokens.allocator)
  · unfold TokenTypeIds
    rw [ResourceMemory.tokenTypesStable (by cases minting <;> decide) sel satisfied replay]
    exact tokens.tokenTypes
  · change TokenOwners f s.state.token_owners
    unfold TokenOwners
    rw [ResourceMemory.ownersStable (by cases minting <;> decide) sel replay]
    exact tokens.owners

theorem Tokens.enterMint {w m f s}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected .enterMint w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.state.curr) (ctor args) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterEnterMint s ctor args (word w tokenTypeId)) := by
  refine ⟨(nextTokenStable (by decide) sel satisfied).trans tokens.allocator, ?_, ?_⟩
  · change TokenTypeIds f (Quint.Map.put s.state.token_type_ids s.state.curr (word w tokenTypeId))
    intro c member v cell
    rw [ResourceMemory.writeTokenType sel satisfied replay, curr] at cell
    by_cases same : c = s.state.curr
    · subst c
      simpa using cell.symm
    · have ne : coroutineCode c ≠ coroutineCode s.state.curr := fun eq => same (coroutineCode_injective eq)
      rw [Quint.Map.get_put_of_ne _ (Ne.symm same)]
      exact tokens.tokenTypes c ((Quint.Map.mem_put ..).mp member |>.resolve_left same) v (by simpa [ne] using cell)
  · change TokenOwners f s.state.token_owners
    unfold TokenOwners
    rw [ResourceMemory.ownersStable (by decide) sel replay]
    exact tokens.owners

/-- The owner port checks detachment and writes the resolved UTXO at the token's address. -/
theorem Tokens.attach {w m f s} (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected .attach w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    {token destination i j : Int} (target : word w callTarget = coroutineCode (resolved s token))
    (owner : word w secondValue = coroutineCode (resolved s destination))
    (isToken : resolved s token = .Token i) (isUtxo : resolved s destination = .Utxo j) :
    resolved s token ∉ s.state.token_owners ∧
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterAttach s token destination) := by
  obtain ⟨zero, write⟩ := ResourceMemory.claim sel satisfied replay
  rw [target, isToken] at zero write
  rw [owner, isUtxo] at write
  refine ⟨?_, (nextTokenStable (by decide) sel satisfied).trans tokens.allocator, ?_, ?_⟩
  · rw [isToken]
    exact fun mem => (tokens.owners _ _ zero).1.mp mem rfl
  · change TokenTypeIds f s.state.token_type_ids
    unfold TokenTypeIds
    rw [ResourceMemory.tokenTypesStable (by decide) sel satisfied replay]
    exact tokens.tokenTypes
  · change TokenOwners f (Quint.Map.put s.state.token_owners (resolved s token) (resolved s destination))
    rw [isToken, isUtxo]
    intro k v cell
    rw [write] at cell
    by_cases same : k = i
    · subst k
      simp [update] at cell
      have live : coroutineCode (.Utxo j) ≠ 0 := by change 4 * j + 1 ≠ 0; omega
      subst v
      simp [live]
    · have ne : coroutineCode (.Token k) ≠ coroutineCode (.Token i) :=
        fun eq => same (CoroutineId.Token.inj (coroutineCode_injective eq))
      simp [update, ne] at cell
      simpa [same, Quint.Map.get_put, Ne.symm same] using tokens.owners k v cell

end TraceRefinement
