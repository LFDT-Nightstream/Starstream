import TraceRefinement.Circuit.ResourceRows
import TraceRefinement.Circuit.ReplayFrame

/-! Padding preserves the entire carried state and the replayed memory. -/

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace Padding

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

variable {w : circuit.Assignment} (sel : SelectedColumn paddingSelector w) (sat : circuit.Sat w)
include sel sat

/-- Check every exported continuity link, including the transaction digest. -/
theorem carried : circuit.stateOut w = circuit.stateIn w := by
  have on : circuit.env w paddingSelector = 1 := by
    simpa using sel paddingSelector (by decide)
  have links : ∀ p ∈ circuit.continuity.flatMap ContinuityGroup.links,
      (⟨varLC paddingSelector, lc [(p.1,1),(p.2,-1)], lc [], 0⟩ : Row Params.v1Modulus) ∈
        rows0.map TaggedRow.row := by decide
  apply List.map_congr_left
  intro p hp
  have h := sat.2 _ (fromChunk _ rfl 0 rfl (links p hp))
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, varLC, lc, Lin.eval, on, sub_eq_add_neg] using h

private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

private def flags := [column "COL_METHOD_APPEND", column "COL_ABI_METHOD_COUNT_WRITE",
  column "COL_CALL_STACK_PUSH", column "COL_INSTANCE_PUSH", column "COL_INSTANCE_POP",
  column "COL_RESOURCE_RESOLVER_WRITE", column "COL_TOKEN_TYPE_ID_WRITE"]

private theorem flagsOff : ∀ c ∈ flags, circuit.env w c = 0 := by
  have token := (loadBitsOff sat (exported sel sat 1 rows1)).2
  have neg (c : Nat) (h : (⟨lc [(c,-1)], k 1, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w)) : circuit.env w c = 0 := by
    simpa [Row.holds_bilinear, lc, k, Lin.eval] using h
  have pos (c : Nat) (h : (⟨varLC c, k 1, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w)) : circuit.env w c = 0 := by
    simpa [Row.holds_bilinear, varLC, lc, k, Lin.eval] using h
  intro c hc
  simp only [flags, List.mem_cons, List.not_mem_nil, or_false] at hc
  rcases hc with rfl | rfl | rfl | rfl | rfl | rfl | rfl
  · exact neg _ (exported sel sat 0 rows0)
  · exact neg _ (exported sel sat 0 rows0)
  · exact neg _ (exported sel sat 2 rows2)
  · exact neg _ (exported sel sat 3 rows3)
  · exact pos _ (exported sel sat 3 rows3)
  · exact pos _ (exported sel sat 1 rows1)
  · have h : (⟨lc [(column "COL_TOKEN_TYPE_ID_WRITE",1),(column "COL_TOKEN_LOAD",-1)], k 1, k 0, 0⟩ :
        Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 1 rows1
    simpa [Row.holds_bilinear, lc, k, Lin.eval, token] using h

private def commitments := [column "COL_TOKEN_EVENT", column "COL_UTXO_EVENT", column "COL_COORD_EVENT"]

private theorem commitmentsOff : ∀ c ∈ commitments, circuit.env w c = 0 := by
  let active := column "COL_EVENT_ACTIVE"
  have h : (⟨lc [(active,-1)], k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 0 rows0
  have off : circuit.env w active = 0 := by simpa [Row.holds_bilinear, lc, k, Lin.eval] using h
  have gates : ∀ c ∈ commitments, ∃ r ∈ rows2.map TaggedRow.row,
      r.a = varLC active ∧ r.c = varLC c ∧ r.s = 0 := by decide
  intro c hc
  obtain ⟨⟨a,b,d,s⟩, mem, rfl, rfl, rfl⟩ := gates c hc
  have eq := sat.2 _ (fromChunk _ rfl 2 rfl mem)
  symm
  simpa [Row.holds_bilinear, varLC, lc, Lin.eval, off] using eq

private def handles := (List.range ResourceRows.resourceSlots).map (fun i => column "COL_CALL_HANDLE_WRITE" i)

private theorem handlesOff : ∀ c ∈ handles, circuit.env w c = 0 := by
  have off : circuit.env w Opcode.enterCall.selector = 0 := by
    rw [sel _ (by decide), ite_eq_right (by decide)]
  have gates : ∀ c ∈ handles, ∃ r ∈ rows4.map TaggedRow.row,
      r.b = varLC Opcode.enterCall.selector ∧ r.c = varLC c ∧ r.s = 0 := by decide
  intro c hc
  obtain ⟨⟨a,b,d,s⟩, mem, rfl, rfl, rfl⟩ := gates c hc
  have eq := sat.2 _ (fromChunk _ rfl 4 rfl mem)
  symm
  simpa [Row.holds_bilinear, varLC, lc, Lin.eval, off] using eq

/-- Every write port is disabled, including the trace commitment ports. -/
theorem memory {m f} (replay : Replay m (circuit.events w) f) : f = m := by
  let off := selectors.erase paddingSelector ++ flags ++ commitments ++ handles
  have zero : ∀ c ∈ off, circuit.memoryWitness w c = 0 := by
    intro c hc
    have eq : circuit.env w c = 0 := by
      simp only [off, List.mem_append] at hc
      rcases hc with ((h | h) | h) | h
      · have other : ∀ x ∈ selectors.erase paddingSelector, x ≠ paddingSelector := by decide
        rw [sel c (List.mem_of_mem_erase h), ite_eq_right (other c h)]
      · exact flagsOff sel sat c h
      · exact commitmentsOff sel sat c h
      · exact handlesOff sel sat c h
    change ((circuit.env w c).val : Int) = 0
    rw [eq]; rfl
  have quiet : ∀ m ∈ circuit.catalog, ∀ p ∈ m.ports, ReplayFrame.quiet off p = true := by decide
  funext id
  exact (ReplayFrame.unwritten replay (ReplayFrame.rowKeeps id w off zero (fun m hm _ => quiet m hm))).1

end Padding
