import StarstreamCircuit.VerifierFixtures
import TraceRefinement.Bridge.IoCommitment

/-! Compare the Lean mirror with the transaction verifier on Rust's exported inputs.
The generated literals take their types here so the circuit project can build without Quint. -/

open StarstreamCircuit.VerifierFixtures TraceRefinement IoRows

namespace VerifierFixtures

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

structure Fixture where
  name : String
  statement : VerifierStatement
  roots : VerifierRoots
  /-- Rust rejects the statement or supplies the padded blocks and Quint literal. -/
  expected : Option (List (List Nat) × lean_bridge.TransactionStatement)

def fixtures : List Fixture := verifierVectors Quint.Set.ofList

-- Derive the decision procedure from the actual fields, including any added later.
mk_iff_of_inductive_prop TraceRefinement.ValidStatement valid_iff

def accepted (f : Fixture) : Bool :=
  @decide (ValidStatement f.statement f.roots) (decidable_of_iff' _ (valid_iff _ _))

def blocks (f : Fixture) : List (List Nat) :=
  ((statementRecords f.statement f.roots).flatMap IoRecord.blocks).map fun b =>
    List.ofFn fun i => (b i).val

example : (fixtures.filter fun f => accepted f != f.expected.isSome).map (·.name) = [] := by decide

example : (fixtures.filter fun f => f.expected.any fun e => blocks f != e.1).map (·.name) = [] := by
  decide

example : fixtures.filterMap (fun f => f.expected.map (fun _ => toQuintStatement f.statement)) =
    fixtures.filterMap (fun f => f.expected.map Prod.snd) := by rfl

end VerifierFixtures
