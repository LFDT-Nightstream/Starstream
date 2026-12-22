import TraceRefinement.Spec.ResourceTypes
import TraceRefinement.Spec.Storage

open Starstream

namespace TraceRefinement

def afterBeginExecution (s : SpecState) (script : EventIdentity) (arguments ids : List Int) : SpecState :=
  { enter_fresh_coordinator s script arguments with
      tx_phase := .Running
      tx_entry := some { script, arguments, resource_ids := ids }
      pending_resources := ids.map decode_entry_resource }

def loadedEntry (s : SpecState) (id : Int) : Prop :=
  (match decode_entry_resource id with
   | some resource => is_loaded_input s resource
   | none => decide (id = EMPTY_ENTRY_SLOT)) = true

end TraceRefinement
