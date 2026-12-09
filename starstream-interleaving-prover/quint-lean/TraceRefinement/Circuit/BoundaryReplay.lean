import TraceRefinement.Circuit.ExecutionRows
import TraceRefinement.Circuit.ReplayFrame

open StarstreamCircuit CircuitRow NightstreamFPrime.Application NightstreamFPrime.Spec
open NightstreamFPrime.Spec.Nebula.MemoryTrace

namespace BoundaryReplay

set_option maxRecDepth 8192

theorem split {xs ys : List Event} {m f : MemoryState} (h : Replay m (xs ++ ys) f) :
    ∃ mid, Replay m xs mid ∧ Replay mid ys f := by
  induction xs generalizing m with
  | nil => exact ⟨m, .nil _, h⟩
  | cons x xs ih =>
    cases h with
    | cons step tail =>
      obtain ⟨mid, l, r⟩ := ih tail
      exact ⟨mid, .cons step l, r⟩

theorem replayRows {m f : MemoryState} {rows : List circuit.Assignment} :
    Replay m (rows.flatMap circuit.events) f ↔
    Replay m (eventsForTrace circuit.catalog (rows.map circuit.memoryWitness)) f := by
  rw [eventsForTrace, List.flatMap_map]
  rfl

/-- Recover the actual memory cuts and accepted sub-run for a nonempty segment. -/
theorem slice {input output initial final} (prior : List circuit.Assignment) (w : circuit.Assignment)
    (tail later : List circuit.Assignment)
    (run : circuit.ValidRun input output initial final (prior ++ (w :: tail) ++ later)) :
    ∃ m f, Replay initial (prior.flatMap circuit.events) m ∧
      circuit.ValidRun (circuit.stateIn w) (circuit.stateOut ((w :: tail).getLast (by simp))) m f (w :: tail) ∧
      Replay f (later.flatMap circuit.events) final := by
  have replay := replayRows.mpr run.2.2.2.2
  rw [List.flatMap_append, List.flatMap_append, List.append_assoc] at replay
  obtain ⟨m, before, rest⟩ := split (xs := prior.flatMap circuit.events) replay
  obtain ⟨f, segment, after⟩ := split (xs := (w :: tail).flatMap circuit.events) rest
  refine ⟨m, f, before, ⟨rfl, ?_, ?_, ?_, replayRows.mp segment⟩, after⟩
  · rw [List.getLast?_eq_some_getLast]; rfl
  · intro z hz
    exact run.2.2.1 z (List.mem_append_left _ (List.mem_append_right _ hz))
  · exact run.2.2.2.1.left_of_append.right_of_append

private def pushSelector := column "COL_SEL_PUSH_EFFECT_HANDLER_FRAME"
private def parentRead := column "COL_EFFECT_SCOPE_READ"
private def headBefore := column "COL_EFFECT_HEAD_BEFORE"
private def headAfter := column "COL_EFFECT_HEAD_AFTER"

-- Only a handler-frame push writes the parent memory.
private theorem rowKeepsParent {op w} (sel : ExecutionRows.Selected op w) (other : op ≠ .pushEffectHandlerFrame) :
    ∀ e ∈ circuit.events w, ReplayFrame.Keeps ScopeMemory.parent e := by
  have inactive : circuit.env w pushSelector = 0 := by
    have other : pushSelector ≠ op.selector := by cases op <;> first | contradiction | decide
    simpa [other] using sel pushSelector (by decide)
  apply ReplayFrame.rowKeeps _ w [pushSelector] _ (by decide)
  intro c hc
  rw [List.mem_singleton.mp hc]
  change ((circuit.env w pushSelector).val : Int) = 0
  rw [inactive]; rfl

theorem parentUnwritten {op w m f} (sel : ExecutionRows.Selected op w)
    (other : op ≠ .pushEffectHandlerFrame) (replay : Replay m (circuit.events w) f) : f ScopeMemory.parent = m ScopeMemory.parent :=
  (ReplayFrame.unwritten replay (rowKeepsParent sel other)).1

theorem parentPreserved {op w m f} (sel : ExecutionRows.GuestSelected op w) (other : op ≠ .pushEffectHandlerFrame)
    (replay : Replay m (circuit.events w) f) : f ScopeMemory.parent = m ScopeMemory.parent :=
  parentUnwritten sel (by cases op <;> first | contradiction | decide) replay

theorem popReadsParent {w m f} (sel : ExecutionRows.GuestSelected .popEffectHandlerFrame w)
    (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    m ScopeMemory.parent [word w (column "COL_EFFECT_HEAD_BEFORE")] = some (word w (column "COL_EFFECT_HEAD_AFTER")) := by
  apply (ReplayFrame.unwritten replay (rowKeepsParent sel (by decide))).2
  let port : PortSpec := ⟨[headBefore], headAfter, .read, .when parentRead⟩
  let parent : MemorySpec := ⟨ScopeMemory.parent, .ram,
    [⟨[column "COL_EFFECT_ARENA_LEN_AFTER"], headBefore, .write none, .when pushSelector⟩, port]⟩
  have hm : ("effect_scope_parent", parent) ∈ circuit.memories := by
    have entry : circuit.memories.lookup "effect_scope_parent" = some parent := rfl
    obtain ⟨before, after, entries, _⟩ := List.lookup_eq_some_iff.mp entry
    simp [entries]
  apply List.mem_flatMap.mpr
  refine ⟨parent, List.mem_map_of_mem hm, List.mem_flatMap.mpr ⟨port, by simp [parent], ?_⟩⟩
  have gate : circuit.memoryWitness w parentRead = 1 := by
    change ((circuit.env w parentRead).val : Int) = 1
    rw [show circuit.env w parentRead = 1 from ExecutionRows.parentPort sel sat]; rfl
  have event : portEvent parent.memoryId (circuit.memoryWitness w) port =
      some (.read ScopeMemory.parent [word w headBefore] (word w headAfter)) := by
    simp only [parent, port, portEvent, active, gate, beq_self_eq_true, ite_true, List.map_cons, List.map_nil]
    rfl
  rw [event]
  exact List.mem_cons_self

end BoundaryReplay
