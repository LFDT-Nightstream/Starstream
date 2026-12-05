import StarstreamCircuit

open StarstreamCircuit

namespace CircuitRow

def column (name : String) (i := 0) := (circuit.column? name i).get!

def word (w : circuit.Assignment) (c : Nat) : Int := (circuit.env w c).val

end CircuitRow
