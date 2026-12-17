import TraceRefinement.Spec.Actions

open Veil lean_bridge

namespace TraceRefinement

/-- Each nonempty argument names a resource held by the caller with the indicated kind. -/
def HeldArgument (s : SpecState) (arg : Rec_handle_kind) : Prop :=
  arg.kind ≠ 0 → handleKey s arg.handle ∈ s.state.resource_resolver ∧
    «starstream::resource_argument_kind» (some (resolved s arg.handle)) = arg.kind

def forwardedId (s : SpecState) (arg : Rec_handle_kind) : Option CoroutineId :=
  if arg.kind = 0 then none else some (resolved s arg.handle)

def afterCallCoordinator (s : SpecState) (script : String) (arguments : List Int)
    (resources : List Rec_handle_kind) : SpecState :=
  { last_event := .CallCoordinatorEvent { script, arguments, resources }
    state := { «starstream::enter_fresh_coordinator» s.state script arguments with
      pending_resources := resources.map (forwardedId s) } }

private theorem forward (s : SpecState) (args : List Rec_handle_kind) (acc : List (Option CoroutineId)) :
    Quint.List.foldl args acc (fun ids arg => ids ++ [forwardedId s arg]) = acc ++ args.map (forwardedId s) := by
  induction args generalizing acc with
  | nil => simp [Quint.List.foldl]
  | cons a args ih =>
    change Quint.List.foldl args (acc ++ [forwardedId s a]) _ = _
    rw [ih]
    simp

theorem callCoordinatorStep {events : EventSet} (s : SpecState) (script : String) (arguments : List Int)
    (resources : List Rec_handle_kind)
    (allowed : Allowed s .CallCoordinator) (valid : «starstream::valid_value» arguments = true)
    (shape : «starstream::valid_resources» resources = true)
    (coord : «starstream::is_coord» s.state.curr = true)
    (held : ∀ i ∈ Quint.List.indices resources, HeldArgument s (Quint.List.nth resources i))
    (available : (.CallCoordinatorEvent { script, arguments, resources } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_call_coordinator_resources (afterCallCoordinator s script arguments resources) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_call_coordinator_resources.ext.derived_eq, take_call_coordinator_resources.ext.tr]
  refine ⟨.CallCoordinatorEvent { script, arguments, resources }, available, rfl, valid, shape, allowed, coord, ?_, ?_⟩
  · intro i hi
    by_cases zero : (Quint.List.nth resources i).kind = 0
    · exact Or.inl zero
    right
    obtain ⟨bound, kind⟩ := held i hi zero
    simpa [has_resource, FieldRepresentation.get, getFrom, handleKey, resolved] using And.intro bound kind
  · have eq := forward s resources []
    rw [List.nil_append] at eq
    unfold afterCallCoordinator
    rw [← eq]
    rfl

end TraceRefinement
