import TraceRefinement.Circuit.ResourceMemory
import TraceRefinement.Bridge.Encoding

open StarstreamCircuit lean_bridge CircuitRow ExecutionRows ResourceRows
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)

namespace TraceRefinement

/-- Only initialized interfaces have meaning. Zero is a valid interface ID. -/
def TokenInterfaces (m : MemoryState) (interfaces : Quint.Map CoroutineId Int) : Prop :=
  ∀ c ∈ interfaces, ∀ v, m ResourceMemory.tokenInterface [coroutineCode c] = some v →
    v = Quint.Map.get interfaces c

structure Tokens (next : Int) (m : MemoryState) (s : SpecState) : Prop where
  allocator : next = s.state.next_token_id
  interfaces : TokenInterfaces m s.state.token_interfaces

theorem Tokens.keep {op w m f s} {t : SpecState}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (other : op ≠ .mint ∧ op ≠ .enterMint) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (same : t.state.next_token_id = s.state.next_token_id)
    (unchanged : t.state.token_interfaces = s.state.token_interfaces) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f t := by
  refine ⟨(nextTokenStable other.1 sel satisfied).trans (tokens.allocator.trans same.symm), ?_⟩
  unfold TokenInterfaces
  rw [unchanged, ResourceMemory.interfacesStable other.2 sel satisfied replay]
  exact tokens.interfaces

theorem Tokens.allocate {minting w m f s}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected (constructorCall minting) w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (ctor args) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterConstructor s minting ctor args) := by
  constructor
  · cases minting
    · exact (nextTokenStable (by decide) sel satisfied).trans tokens.allocator
    · exact (mintAllocates sel satisfied).trans (congrArg (·+1) tokens.allocator)
  · unfold TokenInterfaces
    rw [ResourceMemory.interfacesStable (by cases minting <;> decide) sel satisfied replay]
    exact tokens.interfaces

theorem Tokens.enterMint {w m f s}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected .enterMint w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.state.curr) (ctor args) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterEnterMint s ctor args (word w interfaceId)) := by
  refine ⟨(nextTokenStable (by decide) sel satisfied).trans tokens.allocator, ?_⟩
  change TokenInterfaces f (Quint.Map.put s.state.token_interfaces s.state.curr (word w interfaceId))
  intro c member v cell
  rw [ResourceMemory.writeInterface sel satisfied replay, curr] at cell
  by_cases same : c = s.state.curr
  · subst c
    simpa using cell.symm
  · have ne : coroutineCode c ≠ coroutineCode s.state.curr := fun eq => same (coroutineCode_injective eq)
    rw [Quint.Map.get_put_of_ne _ (Ne.symm same)]
    exact tokens.interfaces c ((Quint.Map.mem_put ..).mp member |>.resolve_left same) v (by simpa [ne] using cell)

end TraceRefinement
