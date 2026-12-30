import TraceRefinement.Spec.Actions

open Starstream

namespace TraceRefinement

def entrySlots := (List.range RESOURCE_SLOTS).map (fun i : Nat => (i : Int))

def entryKey (s : SpecState) (args : List ResourceArgument) (i : Int) :=
  handleKey s (Slots.nth args i).handle

def entryId (s : SpecState) (i : Int) := Slots.nth s.pending_resources i

def bindSlot (key : Int → ResourceKey) (ids : Int → Option CoroutineId)
    (bindings : Std.ExtHashMap ResourceKey CoroutineId) (i : Int) :=
  match ids i with
  | none => bindings
  | some c => Std.ExtHashMap.insert bindings (key i) c

/-- Every supplied handle is fresh in the callee and distinct from the other supplied handles. -/
def FreshHandles (bindings : Std.ExtHashMap ResourceKey CoroutineId) (key : Int → ResourceKey)
    (ids : Int → Option CoroutineId) (slots : List Int) : Prop :=
  ∀ i ∈ slots, ids i ≠ none → key i ∉ bindings ∧
    ∀ j ∈ slots, ids j ≠ none → key j = key i → j = i

def afterEnterCall (s : SpecState) (_identity : EventIdentity) (_arguments : List Int)
    (resources : List ResourceArgument) : SpecState :=
  { s with
      curr_cid_phase := .Executing
      pending_resources := empty_pending_resources
      resource_resolver := entrySlots.foldl (bindSlot (entryKey s resources) (entryId s)) s.resource_resolver }

end TraceRefinement
