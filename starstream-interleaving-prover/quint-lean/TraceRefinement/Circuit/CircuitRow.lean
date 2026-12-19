import StarstreamCircuit

open StarstreamCircuit

namespace CircuitRow

def column (name : String) (i := 0) := (circuit.column? name i).get!

def word (w : circuit.Assignment) (c : Nat) : Int := (circuit.env w c).val

end CircuitRow

/-- Memory ids looked up by their exported names, so proofs name the memory they talk about. -/
private def idOf (name : String) (present : (circuit.memories.lookup name).isSome := by decide) : Nat :=
  ((circuit.memories.lookup name).get present).memoryId

namespace ScopeMemory

def parent := idOf "effect_scope_parent"
def owner := idOf "effect_scope_owner"
def frameId := idOf "effect_scope_frame_id"
def registered := idOf "effect_registered"

end ScopeMemory

namespace CallStackMemory

def caller := idOf "call_stack_caller"
def effectArgument := idOf "call_stack_effect_argument"
def effectIndex := idOf "call_stack_effect_index"
def isEffect := idOf "call_stack_is_effect"
def constructor := idOf "call_stack_constructor"
def savedPhase := idOf "call_stack_saved_phase"
def savedHead := idOf "call_stack_saved_effect_head"
def savedDepth := idOf "call_stack_saved_effect_depth"

end CallStackMemory

namespace MethodMemory

def table := idOf "method_table"
def count := idOf "abi_method_count"
def byOrdinal := idOf "abi_method_by_ordinal"
def generation := idOf "abi_generation"
def membership := idOf "method_membership"

end MethodMemory

namespace ResourceMemory

def instances := idOf "instance_stack"
def activeInstances := idOf "active_instance"
def tokenOwners := idOf "token_owner"
def tokenTypeIds := idOf "token_type_id"
def resolver := idOf "resource_resolver"

end ResourceMemory
