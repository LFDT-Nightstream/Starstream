import TraceRefinement.Circuit.ExecutionRows

/-! Instance depth and the write gates of the holder-local resource resolver. -/

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows
open ProtogaLattice ProtogaLattice.Exec.Circuit

namespace ResourceRows

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

def instanceDepthBefore := column "COL_INSTANCE_DEPTH_BEFORE"
def instanceDepthAfter := column "COL_INSTANCE_DEPTH_AFTER"
def push := column "COL_INSTANCE_PUSH"
private def pop := column "COL_INSTANCE_POP"
def bindHandle := column "COL_RESOURCE_RESOLVER_WRITE"
def holder := column "COL_RESOURCE_RESOLVER_ADDR_CID"
def handle := column "COL_RESOURCE_RESOLVER_ADDR_HANDLE"
def value := column "COL_RESOURCE_RESOLVER_VALUE"
def unbound := column "COL_UNBOUND_VALUE"
def argumentWrite (i : Nat) := column "COL_CALL_HANDLE_WRITE" i

private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

/-- The opcodes that push a new instance onto the instance stack. -/
def instantiates (op : Opcode) := op = .newUtxo ∨ op = .mint
instance (op : Opcode) : Decidable (instantiates op) := by unfold instantiates; infer_instance

theorem pushGate {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w push = if instantiates op then 1 else 0 := by
  let v : F := if instantiates op then 1 else 0
  have h : (⟨⟨v, [(push,-1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 3 rows3
  apply Eq.symm
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, v] using h

def pops (op : Opcode) := op = .receiveCallResult ∨ op = .receiveNewResourceHandle
instance (op : Opcode) : Decidable (pops op) := by unfold pops; infer_instance

private theorem popGate {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w pop = if pops op then 1 else 0 := by
  have h : (⟨⟨-(if pops op then 1 else 0), [(pop,1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 3 rows3
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, add_comm] using h

/-- Opcodes that bind a handle through the primary resolver write port. -/
def binds (op : Opcode) := op = .receiveNewResourceHandle ∨ op = .upcast
instance (op : Opcode) : Decidable (binds op) := by unfold binds; infer_instance

theorem resolverGate {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w bindHandle = if binds op then 1 else 0 := by
  have h : (⟨⟨-(if binds op then 1 else 0), [(bindHandle,1)]⟩, k 1, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 1 rows1
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, add_comm] using h

def secondHandle := column "COL_RESOURCE_RESOLVER_SECOND_ADDR_HANDLE"
def secondValue := column "COL_RESOLVER_SECOND_VALUE"
def secondRead := column "COL_RESOLVER_SECOND_READ"

/-- Upcast reads its source through the second resolver port. -/
theorem upcastRead {w} (sel : Selected .upcast w) (sat : circuit.Sat w) :
    circuit.env w secondRead = 1 := by
  have h : (⟨⟨-1, [(secondRead,1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 1 rows1
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, add_comm] using h

/-- The current holder receives the same packed ID that the source read returns. -/
theorem upcastBinding {w} (sel : Selected .upcast w) (sat : circuit.Sat w) :
    word w holder = word w (column "COL_CURR_BEFORE") ∧ word w value = word w secondValue := by
  constructor <;> apply ExecutionRows.wordEq <;> exact exported sel sat 1 rows1

/-- The inverse constraint forces the source and result handles to differ. -/
theorem upcastDistinct {w} (sel : Selected .upcast w) (sat : circuit.Sat w) :
    word w secondHandle ≠ word w handle := by
  have h : (⟨lc [(handle,1),(secondHandle,-1)], varLC (column "COL_UPCAST_HANDLE_DIFF_INVERSE"),
      k 1, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 1 rows1
  intro same
  have eq : circuit.env w secondHandle = circuit.env w handle := Fin.ext (Int.ofNat_inj.mp same)
  simp [Row.holds_bilinear, lc, Lin.eval, k, eq] at h
  exact (by decide : Params.v1Modulus ≠ 1) h

private def secondTerms := termsFor rows48 "COL_RESOLVER_SECOND_VALUE" secondValue
private def secondBit (i : Nat) := secondTerms[i]!.1

/-- The source has exactly one kind bit set, so it cannot be the unbound sentinel. -/
theorem upcastBound {w} (sel : Selected .upcast w) (sat : circuit.Sat w) :
    word w secondValue ≠ 0 := by
  have h : (⟨k 1, ⟨-1, [(secondBit 0,1),(secondBit 1,1)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 1 rows1
  have bits (t) (ht : t ∈ secondTerms) := bit_of_row w sat t.1
    (fromChunk _ rfl 48 rfl ((by decide : ∀ t ∈ secondTerms, bitRow t.1 ∈ rows48.map TaggedRow.row) t ht))
  have mem : (⟨lc secondTerms, varLC one, varLC secondValue, 0⟩ : Row Params.v1Modulus) ∈
      rows48.map TaggedRow.row := by decide
  have eq := sat.2 _ (fromChunk _ rfl 48 rfl mem)
  simp [Row.holds_bilinear, lc, varLC, Lin.eval, show circuit.env w one = 1 from sat.1] at eq
  have sum := bitSum (circuit.env w) secondTerms bits (by decide)
  rw [eq] at sum
  have parts : secondTerms = (secondBit 0,1) :: (secondBit 1,2) :: secondTerms.drop 2 := by decide
  rw [parts] at sum
  simp only [List.map_cons, List.sum_cons, show (1 : F).val = 1 by rfl, show (2 : F).val = 2 by rfl] at sum
  intro zero
  unfold word at zero
  have lo : circuit.env w (secondBit 0) = 0 := Fin.ext (by change _ = 0; omega)
  have hi : circuit.env w (secondBit 1) = 0 := Fin.ext (by change _ = 0; omega)
  simp [Row.holds_bilinear, k, Lin.eval, lo, hi] at h
  exact (by decide : Params.v1Modulus ≠ 1) h

theorem unboundZero {w} (sat : circuit.Sat w) : word w unbound = 0 := by
  have h := sat.2 _ (fromChunk _ rfl 0 (chunk := rows0) rfl
    (by decide : (⟨varLC unbound, varLC one, k 0, 0⟩ : Row Params.v1Modulus) ∈ rows0.map TaggedRow.row))
  have eq : circuit.env w unbound = 0 := by
    simpa [Row.holds_bilinear, varLC, lc, Lin.eval, k, show circuit.env w one = 1 from sat.1] using h
  unfold word; rw [eq]; rfl

/-- Only EnterCall can write through the four resource argument ports. -/
theorem argumentOff {op w} (sel : Selected op w) (sat : circuit.Sat w) (i : Fin 4) :
    circuit.memoryWitness w (argumentWrite i) = 0 := by
  let enter := column "COL_SEL_ENTER_CALL"
  let bits := termsFor rows43 "COL_CALL_RESOURCE_KINDS" (column "COL_CALL_RESOURCE_KINDS")
  let active := lc [(bits[2*i.val]!.1,1),(bits[2*i.val+1]!.1,1)]
  have h : (⟨active, varLC enter, varLC (argumentWrite i), 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    apply sat.2
    apply fromChunk _ rfl 4 (chunk := rows4) rfl
    unfold active; fin_cases i <;> decide
  have off : circuit.env w enter = 0 := by
    rw [sel enter (by decide)]; cases op <;> decide
  have eq : circuit.env w (argumentWrite i) = 0 := by
    symm
    simpa [Row.holds_bilinear, varLC, lc, Lin.eval, off] using h
  change ((circuit.env w (argumentWrite i)).val : Int) = 0
  rw [eq]; rfl

/-- Both depth registers are range checked. This excludes popping the entry coordinator
(depth zero) as well as wrapping on a push. -/
theorem depth {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    word w instanceDepthAfter = word w instanceDepthBefore + (if instantiates op then 1 else 0) - (if pops op then 1 else 0) := by
  have h := sat.2 _ (fromChunk _ rfl 3 (chunk := rows3) rfl
    (by decide : (⟨lc [(instanceDepthAfter,1),(instanceDepthBefore,-1),(push,-1),(pop,1)], varLC one, k 0, 0⟩ :
      Row Params.v1Modulus) ∈ rows3.map TaggedRow.row))
  have eq : circuit.env w instanceDepthAfter + circuit.env w pop = circuit.env w instanceDepthBefore + circuit.env w push := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, Lin.eval, k, lc, varLC, show circuit.env w one = 1 from sat.1, sub_eq_add_neg, add_comm, add_assoc,
      add_left_comm] using h
  have b : (circuit.env w instanceDepthBefore).val < 2^32 := by
    let ts := termsFor rows52 "COL_INSTANCE_DEPTH_BEFORE" instanceDepthBefore
    apply bounded w sat instanceDepthBefore 32 ts (fromChunk _ rfl 52 (chunk := rows52) rfl (by decide))
    · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows52.map TaggedRow.row := by decide
      exact fun t ht => fromChunk _ rfl 52 rfl (bits t ht)
    · decide
  have a : (circuit.env w instanceDepthAfter).val < 2^32 := by
    let ts := termsFor rows53 "COL_INSTANCE_DEPTH_AFTER" instanceDepthAfter
    apply bounded w sat instanceDepthAfter 32 ts (fromChunk _ rfl 53 (chunk := rows53) rfl (by decide))
    · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows52.map TaggedRow.row ∨ bitRow t.1 ∈ rows53.map TaggedRow.row := by decide
      intro t ht
      rcases bits t ht with h | h
      · exact fromChunk _ rfl 52 rfl h
      · exact fromChunk _ rfl 53 rfl h
    · decide
  rw [pushGate sel sat, popGate sel sat] at eq
  have vals := congrArg Fin.val eq
  unfold word
  split_ifs at * <;> simp only [Fin.val_add, Fin.val_zero, show (1 : F).val = 1 by rfl,
    Params.v1Modulus] at vals <;> omega

def tokenTypeWrite := column "COL_TOKEN_TYPE_ID_WRITE"
def tokenTypeId := column "COL_TOKEN_TYPE_ID"

/-- Storage loads are inactive during execution. Only mint entry sets the token type ID. -/
theorem tokenTypeGate {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w tokenTypeWrite = if op = .enterMint then 1 else 0 := by
  have h : (⟨⟨-(if op = .enterMint then 1 else 0), [(tokenTypeWrite,1),(column "COL_TOKEN_LOAD",-1)]⟩,
      k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 1 rows1
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, add_comm, (loadsOff sel sat).2] using h

end ResourceRows
