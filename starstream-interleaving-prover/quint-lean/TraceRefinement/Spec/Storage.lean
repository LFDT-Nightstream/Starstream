import TraceRefinement.Spec.Actions

open lean_bridge

namespace TraceRefinement

abbrev lastInputHasAbi (s : SpecState) :=
  last_input_has_abi (χ := FieldAbstractType ∅) (Theory.mk (events := ∅)) s

def afterSetStorage (s : SpecState) (storage : List Int) : SpecState :=
  let target := CoroutineId.Utxo s.state.next_utxo_id
  { last_event := .SetStorageEvent storage, state := { s.state with
      next_utxo_id := s.state.next_utxo_id + 1
      utxo_lifecycle := Quint.Map.put s.state.utxo_lifecycle target .Live
      enabled_methods := Quint.Map.put s.state.enabled_methods target (Quint.Set.ofList [])
      abi_method_count := Quint.Map.put s.state.abi_method_count target 0
      abi_registrations := Quint.Map.put s.state.abi_registrations target []
      tx_inputs := s.state.tx_inputs ++ [{ storage, methods := [] }] } }

theorem setStorageStep {events : EventSet} (s : SpecState) (storage : List Int)
    (loading : s.state.tx_phase = .Loading) (tokens : s.state.next_token_id = 0)
    (abi : lastInputHasAbi s = true) (valid : «starstream::valid_value» storage = true)
    (available : lean_bridge.Event.SetStorageEvent storage ∈ events) :
    BridgeStep events s .take_set_storage (afterSetStorage s storage) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_set_storage.ext.derived_eq,
    take_set_storage.ext.tr]
  exact ⟨.SetStorageEvent storage, available, rfl, loading, tokens, abi, valid, rfl⟩

def afterSetTokenStorage (s : SpecState) (storage : List Int) (tokenType : Int) : SpecState :=
  let token := CoroutineId.Token s.state.next_token_id
  let owner := if Quint.Set.mem token (Quint.Map.keys s.state.token_owners) then
      some («starstream::coroutine_local_id» (Quint.Map.get s.state.token_owners token)) else none
  { last_event := .SetTokenStorageEvent { storage, token_type_id := tokenType }, state := { s.state with
      next_token_id := s.state.next_token_id + 1
      token_type_ids := Quint.Map.put s.state.token_type_ids token tokenType
      input_tokens := s.state.input_tokens ++ [{ storage, owner }] } }

theorem setTokenStorageStep {events : EventSet} (s : SpecState) (storage : List Int) (tokenType : Int)
    (loading : s.state.tx_phase = .Loading) (valid : «starstream::valid_value» storage = true)
    (available : lean_bridge.Event.SetTokenStorageEvent { storage, token_type_id := tokenType } ∈ events) :
    BridgeStep events s .take_set_token_storage (afterSetTokenStorage s storage tokenType) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_set_token_storage.ext.derived_eq,
    take_set_token_storage.ext.tr]
  exact ⟨.SetTokenStorageEvent { storage, token_type_id := tokenType }, available, rfl, loading, valid, rfl⟩

private theorem abiState (s : SpecState) : lastInputHasAbi s =
    (decide (s.state.next_utxo_id = 0) ||
      !«utils::is_empty_set» (Quint.Map.get s.state.enabled_methods (.Utxo (s.state.next_utxo_id - 1)))) := rfl

theorem abiAfterLoad (s : SpecState) (storage : List Int) (nonneg : 0 ≤ s.state.next_utxo_id) :
    lastInputHasAbi (afterSetStorage s storage) = false := by
  rw [abiState]
  simp [afterSetStorage, show s.state.next_utxo_id + 1 ≠ 0 by omega, «utils::is_empty_set», Quint.Set.size, Quint.Set.ofList]

theorem abiAfterPreload (s : SpecState) (method : String) :
    lastInputHasAbi (afterPreloadMethod s method) = true := by
  let xs := Quint.Map.get s.state.enabled_methods (.Utxo (s.state.next_utxo_id - 1))
  have mem : method ∈ «utils::insert» xs method := by
    simp [«utils::insert», Quint.Set.union, Quint.Set.ofList]
  have ne : («utils::insert» xs method).size ≠ 0 := by
    intro h
    rw [← Std.ExtTreeSet.eq_empty_iff_size_eq_zero] at h
    simp [h] at mem
  rw [abiState]
  simp [afterPreloadMethod, Quint.Map.setBy, «utils::is_empty_set», Quint.Set.size, xs] at ne ⊢
  grind

end TraceRefinement
