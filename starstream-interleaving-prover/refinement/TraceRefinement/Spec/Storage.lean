import TraceRefinement.Spec.Actions

open Starstream

namespace TraceRefinement

abbrev lastInputHasAbi := last_input_has_abi

def afterSetStorage (s : SpecState) (storage : List Int) : SpecState :=
  let target := CoroutineId.Utxo s.next_utxo_id
  { s with
      next_utxo_id := s.next_utxo_id + 1
      utxo_lifecycle := Std.ExtHashMap.insert s.utxo_lifecycle target .Live
      enabled_methods := Std.ExtHashMap.insert s.enabled_methods target ((∅ : Std.ExtHashSet _))
      abi_method_count := Std.ExtHashMap.insert s.abi_method_count target 0
      abi_registrations := Std.ExtHashMap.insert s.abi_registrations target []
      tx_inputs := s.tx_inputs ++ [{ storage, methods := [] }] }

def afterSetTokenStorage (s : SpecState) (storage : List Int) (tokenType : Int) : SpecState :=
  let token := CoroutineId.Token s.next_token_id
  let owner := if token ∈ s.token_owners then
      some (coroutine_local_id (Table.get s.token_owners token)) else none
  { s with
      next_token_id := s.next_token_id + 1
      token_type_ids := Std.ExtHashMap.insert s.token_type_ids token tokenType
      input_tokens := s.input_tokens ++ [{ storage, owner }] }

theorem abiState (s : SpecState) : lastInputHasAbi s =
    ((s.next_utxo_id == 0) ||
      !Std.ExtHashSet.isEmpty (Table.get s.enabled_methods (.Utxo (s.next_utxo_id - 1)))) := by
  unfold lastInputHasAbi last_input_has_abi
  by_cases h : CoroutineId.Utxo (s.next_utxo_id - 1) ∈ s.enabled_methods
  · simp [Table.lookup h]
  · simp [h, Table.get, Std.ExtHashMap.getD_eq_fallback h]
    simp [show (default : Std.ExtHashSet EventIdentity) = ∅ by rfl]

theorem abiAfterLoad (s : SpecState) (storage : List Int) (nonneg : 0 ≤ s.next_utxo_id) :
    lastInputHasAbi (afterSetStorage s storage) = false := by
  rw [abiState]
  simp [afterSetStorage, show s.next_utxo_id + 1 ≠ 0 by omega]

theorem abiAfterPreload (s : SpecState) (method : EventIdentity) :
    lastInputHasAbi (afterPreloadMethod s method) = true := by
  rw [abiState]
  simp [afterPreloadMethod, Table.setBy]

end TraceRefinement
