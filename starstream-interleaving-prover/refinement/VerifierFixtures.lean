import StarstreamCircuit.VerifierFixtures
import TraceRefinement.Bridge.IoCommitment
import TraceRefinement.Circuit.GuestEventRows

/-! Compare the Lean mirrors with the transaction verifier and guest event encoder
on Rust's exported inputs. The generated literals take their types here so the circuit
project can build independently of the specification. -/

open StarstreamCircuit.VerifierFixtures TraceRefinement IoRows GuestEventRows

namespace VerifierFixtures

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

structure Fixture where
  name : String
  statement : VerifierStatement
  roots : VerifierRoots
  /-- Rust rejects the statement or supplies the padded blocks and Lean literal. -/
  expected : Option (List (List Nat) × Starstream.TransactionStatement)

def fixtures : List Fixture := verifierVectors Std.ExtHashSet.ofList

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

example : fixtures.filterMap (fun f => f.expected.map (fun _ => toSpecStatement f.statement)) =
    fixtures.filterMap (fun f => f.expected.map Prod.snd) := by rfl

def guestFixtures : List (String × GuestEvent × List (List Nat)) :=
  guestEventVectors

def guestBlocks (ev : GuestEvent) : List (List Nat) :=
  ev.blocks.map fun b => List.ofFn fun i => (b i).val

example : (guestFixtures.filter fun (_, ev, expected) => guestBlocks ev != expected).map Prod.fst = [] := by
  decide

end VerifierFixtures
