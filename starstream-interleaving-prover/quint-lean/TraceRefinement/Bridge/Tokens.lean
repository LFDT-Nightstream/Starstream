import TraceRefinement.Circuit.ResourceMemory
import TraceRefinement.Bridge.Encoding

open StarstreamCircuit lean_bridge CircuitRow ExecutionRows ResourceRows
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)

namespace TraceRefinement

/-- Only initialized token types have meaning. Zero is a valid token type ID. -/
def TokenTypeIds (m : MemoryState) (tokenTypes : Quint.Map CoroutineId Int) : Prop :=
  ∀ c ∈ tokenTypes, ∀ v, m ResourceMemory.tokenTypeIds [coroutineCode c] = some v →
    v = Quint.Map.get tokenTypes c

structure Tokens (next : Int) (m : MemoryState) (s : SpecState) : Prop where
  allocator : next = s.state.next_token_id
  tokenTypes : TokenTypeIds m s.state.token_type_ids

theorem Tokens.keep {op w m f s} {t : SpecState}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (other : op ≠ .mint ∧ op ≠ .enterMint) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (same : t.state.next_token_id = s.state.next_token_id)
    (unchanged : t.state.token_type_ids = s.state.token_type_ids) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f t := by
  refine ⟨(nextTokenStable other.1 sel satisfied).trans (tokens.allocator.trans same.symm), ?_⟩
  unfold TokenTypeIds
  rw [unchanged, ResourceMemory.tokenTypesStable other.2 sel satisfied replay]
  exact tokens.tokenTypes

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

theorem Tokens.enterMint {w m f s}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected .enterMint w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.state.curr) (ctor args) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterEnterMint s ctor args (word w tokenTypeId)) := by
  refine ⟨(nextTokenStable (by decide) sel satisfied).trans tokens.allocator, ?_⟩
  change TokenTypeIds f (Quint.Map.put s.state.token_type_ids s.state.curr (word w tokenTypeId))
  intro c member v cell
  rw [ResourceMemory.writeTokenType sel satisfied replay, curr] at cell
  by_cases same : c = s.state.curr
  · subst c
    simpa using cell.symm
  · have ne : coroutineCode c ≠ coroutineCode s.state.curr := fun eq => same (coroutineCode_injective eq)
    rw [Quint.Map.get_put_of_ne _ (Ne.symm same)]
    exact tokens.tokenTypes c ((Quint.Map.mem_put ..).mp member |>.resolve_left same) v (by simpa [ne] using cell)

end TraceRefinement
