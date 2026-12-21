import TraceRefinement.Spec.Actions

open Veil lean_bridge

namespace TraceRefinement

def entrySlots := Quint.List.range 0 «starstream::RESOURCE_SLOTS»

def entryKey (s : SpecState) (args : List Rec_handle_kind) (i : Int) :=
  handleKey s (Quint.List.nth args i).handle

def entryId (s : SpecState) (i : Int) := Quint.List.nth s.state.pending_resources i

def bindSlot (key : Int → ResourceKey) (ids : Int → Option CoroutineId)
    (bindings : Quint.Map ResourceKey CoroutineId) (i : Int) :=
  match ids i with
  | none => bindings
  | some c => Quint.Map.put bindings (key i) c

/-- Every supplied handle is fresh in the callee and distinct from the other supplied handles. -/
def FreshHandles (bindings : Quint.Map ResourceKey CoroutineId) (key : Int → ResourceKey)
    (ids : Int → Option CoroutineId) (slots : List Int) : Prop :=
  ∀ i ∈ slots, ids i ≠ none → key i ∉ bindings ∧
    ∀ j ∈ slots, ids j ≠ none → key j = key i → j = i

def afterEnterCall (s : SpecState) (identity : String) (arguments : List Int)
    (resources : List Rec_handle_kind) : SpecState :=
  { last_event := .EnterCallEvent { identity, arguments, resources }
    state := { s.state with
      curr_cid_phase := .Executing
      pending_resources := «starstream::empty_pending_resources»
      resource_resolver := entrySlots.foldl (bindSlot (entryKey s resources) (entryId s)) s.state.resource_resolver } }

theorem enterCallStep {events : EventSet} (s : SpecState) (identity : String) (arguments : List Int)
    (resources : List Rec_handle_kind) (allowed : Allowed s .EnterCall)
    (valid : «starstream::valid_value» arguments = true) (shape : «starstream::valid_resources» resources = true)
    (kind : («utils::last» s.state.call_stack).kind = .ProgramCall)
    (args : («utils::last» s.state.call_stack).expected_arguments = arguments)
    (name : («utils::last» s.state.call_stack).expected_identity = some identity)
    (slots : ∀ i ∈ Quint.List.indices resources, i ∈ entrySlots)
    (tags : ∀ i ∈ entrySlots, (Quint.List.nth resources i).kind = «starstream::resource_argument_kind» (entryId s i))
    (fresh : FreshHandles s.state.resource_resolver (entryKey s resources) (entryId s) entrySlots)
    (available : (.EnterCallEvent { identity, arguments, resources } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_enter_call_resources (afterEnterCall s identity arguments resources) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_enter_call_resources.ext.derived_eq, take_enter_call_resources.ext.tr]
  refine ⟨.EnterCallEvent { identity, arguments, resources }, available, rfl, valid, shape, allowed, kind,
    args, name, ?_, rfl⟩
  have used (i) (hi : i ∈ Quint.List.indices resources) (h : (Quint.List.nth resources i).kind ≠ 0) :
      entryId s i ≠ none := by
    intro empty
    apply h
    rw [tags i (slots i hi), empty]
    rfl
  intro i hi
  refine ⟨tags i (slots i hi), ?_⟩
  intro active
  obtain ⟨free, unique⟩ := fresh i (slots i hi) (used i hi active)
  refine ⟨?_, ?_⟩
  · simpa [entryKey, handleKey, FieldRepresentation.get, getFrom] using free
  · intro j hj
    by_cases zero : (Quint.List.nth resources j).kind = 0
    · exact Or.inl (Or.inr zero)
    by_cases same : (Quint.List.nth resources j).handle = (Quint.List.nth resources i).handle
    · exact Or.inl (Or.inl (unique j (slots j hj) (used j hj zero) (congrArg (handleKey s) same)))
    exact Or.inr same

end TraceRefinement
