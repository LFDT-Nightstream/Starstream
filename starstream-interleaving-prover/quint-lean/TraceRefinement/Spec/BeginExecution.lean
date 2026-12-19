import TraceRefinement.Spec.ResourceTypes
import TraceRefinement.Spec.Storage

open lean_bridge

namespace TraceRefinement

def afterBeginExecution (s : SpecState) (script : String) (arguments ids : List Int) : SpecState :=
  { last_event := .BeginExecutionEvent { script, arguments, ids }
    state := { «starstream::enter_fresh_coordinator» s.state script arguments with
      tx_phase := .Running
      tx_entry := some { script, arguments, resource_ids := ids }
      pending_resources := ids.map «starstream::decode_entry_resource» } }

def loadedEntry (s : SpecState) (id : Int) : Prop :=
  (match «starstream::decode_entry_resource» id with
   | some resource => is_loaded_input (χ := FieldAbstractType ∅) resource (Theory.mk (events := ∅)) s
   | none => decide (id = «starstream::EMPTY_ENTRY_SLOT»)) = true

theorem beginExecutionStep {events : EventSet} (s : SpecState) (script : String) (arguments ids : List Int)
    (valid : «starstream::valid_value» arguments = true) (loading : s.state.tx_phase = .Loading)
    (abi : lastInputHasAbi s = true) (size : Quint.List.length ids = «starstream::RESOURCE_SLOTS»)
    (loaded : ∀ id ∈ ids, loadedEntry s id)
    (available : (.BeginExecutionEvent { script, arguments, ids } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_begin_execution_resources (afterBeginExecution s script arguments ids) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_begin_execution_resources.ext.derived_eq, take_begin_execution_resources.ext.tr]
  refine ⟨.BeginExecutionEvent { script, arguments, ids }, available, rfl, valid, loading, abi, size, ?_, ?_⟩
  · intro i hi
    obtain ⟨lo, lt⟩ := (Quint.List.mem_indices i ids).mp hi
    have bound : i.toNat < ids.length := by unfold Quint.List.length at lt; omega
    change (match Quint.List.nth (Quint.List.foldl ids [] (fun slots word =>
        slots ++ [«starstream::decode_entry_resource» word])) i with
      | some resource => is_loaded_input (χ := FieldAbstractType ∅) resource (Theory.mk (events := ∅)) s
      | none => decide (Quint.List.nth ids i = «starstream::EMPTY_ENTRY_SLOT»)) = true
    rw [appendMap, List.nil_append]
    simp only [Quint.List.nth_eq, ite_eq_right (by omega : ¬ i < 0), List.getElem?_map,
      List.getElem?_eq_getElem bound, Option.map_some]
    exact loaded _ (List.getElem_mem bound)
  · have eq := appendMap ids «starstream::decode_entry_resource» []
    rw [List.nil_append] at eq
    unfold afterBeginExecution
    rw [← eq]
    rfl

end TraceRefinement
