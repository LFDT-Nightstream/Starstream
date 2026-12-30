import TraceRefinement.Spec.ResourceTypes

open Starstream

namespace TraceRefinement

/-- Each nonempty argument names a resource held by the caller with the indicated kind. -/
def HeldArgument (s : SpecState) (arg : ResourceArgument) : Prop :=
  arg.kind ≠ 0 → handleKey s arg.handle ∈ s.resource_resolver ∧
    resource_argument_kind (some (resolved s arg.handle)) = arg.kind

def forwardedId (s : SpecState) (arg : ResourceArgument) : Option CoroutineId :=
  if arg.kind = 0 then none else some (resolved s arg.handle)

def afterCallCoordinator (s : SpecState) (script : EventIdentity) (arguments : List Int)
    (resources : List ResourceArgument) : SpecState :=
  { enter_fresh_coordinator s script arguments with
      pending_resources := resources.map (forwardedId s) }

end TraceRefinement
